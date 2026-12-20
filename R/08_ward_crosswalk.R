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
  select(TRACT_FULL) %>%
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
