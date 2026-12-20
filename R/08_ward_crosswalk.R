# 08_ward_crosswalk.R
# Ward-level extension (for the alderman / dashboard).
#
# 1. Reassign every request to a CURRENT (2023-) ward from its coordinates.
#    Chicago redistricted in 2023, so the WARD field in older requests may use
#    the 2015 map; point-in-polygon on the 2023 map gives one consistent map.
# 2. Allocate tract population and SVM to wards. Tracts do not nest in wards,
#    so each tract's population is split by the share of its land area falling
#    in each ward (areal interpolation; assumes population is spread evenly
#    within a tract). Ward SVM = population-weighted mean of tract SVM.
#
# Inputs : data-raw/Boundaries_-_Wards__2023-__20261219.csv,
#          data-raw/Boundaries_-_Census_Tracts_-_2020_20261207.csv,
#          data-raw/us-svm-2-tract-filtered.csv, data/requests.rds (or raw rds)
# Outputs: data/ward_shapes.rds, data/ward_svm.rds, data/requests_ward.rds,
#          output/tables/ward_reassignment_check.csv

suppressPackageStartupMessages({
  library(tidyverse)
  library(lubridate)
  library(sf)
  library(here)
})
sf_use_s2(FALSE)
PROJ <- 3435   # Illinois State Plane East (ft) for areas / intersections

# Community-area names in the city file are upper case; fix title-casing quirks
tidy_ca_name <- function(x) {
  x <- str_to_title(x)
  recode(x, "Ohare" = "O'Hare", "Mckinley Park" = "McKinley Park")
}

# ---- Ward polygons -----------------------------------------------------------
ward_file <- list.files(here("data-raw"), pattern = "^Boundaries_-_Wards", full.names = TRUE)[1]
wards <- read_csv(ward_file, show_col_types = FALSE) %>%
  st_as_sf(wkt = "the_geom", crs = 4326) %>%
  transmute(ward = as.integer(Ward)) %>%
  st_make_valid()
stopifnot(nrow(wards) == 50)
saveRDS(wards, here("data", "ward_shapes.rds"))

# ---- 1. Requests -> 2023 wards ----------------------------------------------
# data/requests.rds is written by fetch_new_data.R (raw + newly pulled
# requests). If it does not exist yet, fall back to the original extract.
req_file <- here("data", "requests.rds")
if (!file.exists(req_file)) req_file <- here("data-raw", "chicago_rodents_2022_2026.rds")
req <- readRDS(req_file)

req_geo <- req %>%
  filter(!is.na(LATITUDE), !is.na(LONGITUDE)) %>%
  st_as_sf(coords = c("LONGITUDE", "LATITUDE"), crs = 4326, remove = FALSE) %>%
  st_join(wards, join = st_within) %>%
  st_drop_geometry()

check <- req_geo %>%
  mutate(year = year(CREATED_DATE_PARSED),
         period = if_else(CREATED_DATE_PARSED < as.POSIXct("2023-05-15", tz = "UTC"),
                          "before 2023-05-15 (old map in effect)",
                          "after 2023-05-15 (new map)")) %>%
  group_by(period) %>%
  summarise(n = n(),
            outside_city_polygons = sum(is.na(ward)),
            pct_field_matches_2023_map = round(100 * mean(WARD == ward, na.rm = TRUE), 1),
            .groups = "drop")
cat("Ward field vs. point-in-polygon on the 2023 map:\n"); print(check)
write_csv(check, here("output", "tables", "ward_reassignment_check.csv"))

requests_ward <- req_geo %>% filter(!is.na(ward))
saveRDS(requests_ward, here("data", "requests_ward.rds"))
cat(sprintf("Requests with a 2023 ward: %d of %d (%.2f%% dropped: no coordinates or outside wards)\n",
            nrow(requests_ward), nrow(req), 100 * (1 - nrow(requests_ward) / nrow(req))))

# ---- 2. Tract population and SVM -> wards ------------------------------------
tracts <- read_csv(here("data-raw", "Boundaries_-_Census_Tracts_-_2020_20261207.csv"),
                   show_col_types = FALSE) %>%
  st_as_sf(wkt = "the_geom", crs = 4326) %>%
  select(TRACT_FULL, COMMAREA, CA_NAME = COMMUNITY_AREA) %>%
  left_join(read_csv(here("data-raw", "us-svm-2-tract-filtered.csv"), show_col_types = FALSE),
            by = c("TRACT_FULL" = "area_code")) %>%
  filter(!is.na(svm)) %>%
  st_make_valid() %>%
  st_transform(PROJ)

pieces <- suppressWarnings(st_intersection(tracts, st_transform(wards, PROJ))) %>%
  mutate(piece_area = as.numeric(st_area(.))) %>%
  st_drop_geometry() %>%
  # Shares are normalized within tract so lakefront tracts (whose polygons
  # extend into the lake, beyond the ward map) keep 100% of their population
  group_by(TRACT_FULL) %>%
  mutate(share = piece_area / sum(piece_area)) %>%
  ungroup() %>%
  mutate(pop_alloc = population_15_plus * share)

score_cols <- c("svm", "demographics_score", "economics_score", "education_score",
                "physical_infrastructure_score", "health_score")
ward_svm <- pieces %>%
  filter(pop_alloc > 0) %>%
  group_by(ward) %>%
  summarise(pop15 = sum(pop_alloc),
            n_tract_pieces = n(),
            across(all_of(score_cols), ~ weighted.mean(.x, pop_alloc, na.rm = TRUE)),
            .groups = "drop") %>%
  mutate(across(all_of(score_cols), ~ as.numeric(scale(.x)), .names = "{.col}_z"))

stopifnot(nrow(ward_svm) == 50)
cat(sprintf("Ward population (15+): total %s, range %s - %s\n",
            scales::comma(sum(ward_svm$pop15)),
            scales::comma(min(ward_svm$pop15)), scales::comma(max(ward_svm$pop15))))
cat(sprintf("Population preserved by interpolation: %.1f%%\n",
            100 * sum(ward_svm$pop15) / sum(tracts$population_15_plus)))
saveRDS(ward_svm, here("data", "ward_svm.rds"))
write_csv(ward_svm, here("output", "tables", "ward_svm.csv"))

# ---- 3. Which community areas make up each ward? --------------------------------
# Wards and community areas do not nest: most wards span several community
# areas. Share = fraction of the ward's residents (15+) living in each area.
# Eight tracts have no community area in the city's file; fill them with the
# assignments made in 01_svm_crosswalk.R (saved in output/tables).
fix_file <- here("output", "tables", "unassigned_tract_fixes.csv")
fixes <- if (file.exists(fix_file)) read_csv(fix_file, show_col_types = FALSE) %>%
  select(TRACT_FULL, COMMAREA_fix) else tibble(TRACT_FULL = numeric(), COMMAREA_fix = numeric())
ca_lookup <- read_csv(here("data-raw", "Boundaries_-_Census_Tracts_-_2020_20261207.csv"),
                      col_select = c(COMMAREA, COMMUNITY_AREA), show_col_types = FALSE) %>%
  filter(!is.na(COMMAREA)) %>% distinct(COMMAREA, .keep_all = TRUE) %>%
  transmute(COMMAREA, ca_name = tidy_ca_name(COMMUNITY_AREA))

ward_ca <- pieces %>%
  left_join(fixes, by = "TRACT_FULL") %>%
  mutate(COMMAREA = coalesce(COMMAREA, COMMAREA_fix)) %>%
  filter(!is.na(COMMAREA), pop_alloc > 0) %>%
  group_by(ward, COMMAREA) %>%
  summarise(pop = sum(pop_alloc), .groups = "drop") %>%
  group_by(ward) %>% mutate(share = pop / sum(pop)) %>% ungroup() %>%
  left_join(ca_lookup, by = "COMMAREA") %>%
  arrange(ward, desc(share))
saveRDS(ward_ca, here("data", "ward_ca.rds"))
write_csv(ward_ca, here("output", "tables", "ward_community_areas.csv"))

n_ca <- ward_ca %>% filter(share >= 0.05) %>% count(ward)
cat(sprintf("Community areas per ward (>= 5%% of residents): median %d, range %d-%d; ",
            median(n_ca$n), min(n_ca$n), max(n_ca$n)),
    sprintf("%d of 50 wards are >= 90%% one community area\n",
            sum(tapply(ward_ca$share, ward_ca$ward, max) >= 0.9)))