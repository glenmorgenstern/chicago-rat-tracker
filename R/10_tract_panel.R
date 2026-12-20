# 10_tract_panel.R
# EXPERIMENTAL tract-level extension (does not touch the dashboard).
# Builds a census-tract x month panel and the spatial structure needed for
# spatial models.
#
#  * Requests -> 2020 census tracts by point-in-polygon on their coordinates.
#  * Population (15+) and SVM come straight from the tract-level SVM file
#    (no crosswalk needed at this level).
#  * Tracts without an SVM score/population (O'Hare and Midway airports,
#    one Grand Boulevard tract) are dropped; their share of requests is reported.
#  * Land area is kept as a covariate: per-capita offsets misbehave in tracts
#    that are mostly parkland, rail yards or industry.
#  * Queen-contiguity neighbors (shared border or corner) for spatial models.
#  * Tract -> ward request counts by month, used to allocate tract forecasts
#    to wards (tracts do not nest in wards).
#
# Inputs : data/requests_ward.rds (from 08), data-raw tract boundaries + SVM,
#          output/tables/unassigned_tract_fixes.csv (from 01)
# Outputs: data/tract_panel.rds, data/tract_nb.rds, data/tract_ward_counts.rds,
#          data/tract_shapes.rds, output/tables/tract_panel_qc.csv

suppressPackageStartupMessages({
  library(tidyverse)
  library(lubridate)
  library(sf)
  library(spdep)
  library(here)
})
sf_use_s2(FALSE)

req <- readRDS(here("data", "requests_ward.rds"))   # has 2023 ward from 08

tracts <- read_csv(here("data-raw", "Boundaries_-_Census_Tracts_-_2020_20261207.csv"),
                   show_col_types = FALSE) %>%
  st_as_sf(wkt = "the_geom", crs = 4326) %>%
  select(TRACT_FULL, COMMAREA) %>%
  st_make_valid()

# Fill the 8 tracts that lack a community area (same fixes as 01)
fix_file <- here("output", "tables", "unassigned_tract_fixes.csv")
if (file.exists(fix_file)) {
  fixes <- read_csv(fix_file, show_col_types = FALSE) %>% select(TRACT_FULL, COMMAREA_fix)
  tracts <- tracts %>% left_join(fixes, by = "TRACT_FULL") %>%
    mutate(COMMAREA = coalesce(COMMAREA, COMMAREA_fix)) %>% select(-COMMAREA_fix)
}

svm <- read_csv(here("data-raw", "us-svm-2-tract-filtered.csv"), show_col_types = FALSE) %>%
  select(TRACT_FULL = area_code, pop15 = population_15_plus, svm,
         economics_score, physical_infrastructure_score)

tract_info <- tracts %>%
  mutate(area_sqmi = as.numeric(st_area(st_transform(., 3435))) / 27878400) %>%
  left_join(svm, by = "TRACT_FULL") %>%
  filter(!is.na(svm), pop15 > 0)

# ---- Requests -> tracts ------------------------------------------------------
req_t <- req %>%
  st_as_sf(coords = c("LONGITUDE", "LATITUDE"), crs = 4326, remove = FALSE) %>%
  st_join(tracts %>% select(TRACT_FULL), join = st_within) %>%
  st_drop_geometry() %>%
  mutate(month_start = floor_date(as.Date(CREATED_DATE_PARSED), "month"))

# Last complete month (same rule as 09)
last_obs   <- as.Date(max(req$CREATED_DATE_PARSED))
last_month <- floor_date(last_obs, "month")
if (last_obs < ceiling_date(last_obs, "month") - days(1)) last_month <- last_month %m-% months(1)
START      <- as.Date("2022-01-01")
months_all <- seq(START, last_month, by = "month")
req_t      <- req_t %>% filter(month_start >= START, month_start <= last_month)

qc <- tibble(
  requests            = nrow(req_t),
  in_no_tract         = sum(is.na(req_t$TRACT_FULL)),
  in_dropped_tracts   = sum(!is.na(req_t$TRACT_FULL) & !req_t$TRACT_FULL %in% tract_info$TRACT_FULL),
  tracts_modeled      = nrow(tract_info),
  pct_requests_modeled = 100 * mean(req_t$TRACT_FULL %in% tract_info$TRACT_FULL)
)
print(qc); write_csv(qc, here("output", "tables", "tract_panel_qc.csv"))

# ---- Tract x month panel -------------------------------------------------------
T0 <- mean(range(seq_along(months_all)))
tract_panel <- req_t %>%
  filter(TRACT_FULL %in% tract_info$TRACT_FULL) %>%
  count(TRACT_FULL, month_start, name = "y") %>%
  complete(TRACT_FULL = tract_info$TRACT_FULL, month_start = months_all,
           fill = list(y = 0L)) %>%
  left_join(st_drop_geometry(tract_info), by = "TRACT_FULL") %>%
  mutate(
    time      = (interval(START, month_start) %/% months(1) + 1 - T0) / 12,
    cal_month = factor(month(month_start, label = TRUE), ordered = FALSE),
    log_pop   = log(pop15),
    # people per square mile; low density flags parks/industrial tracts
    log_density = log(pop15 / area_sqmi),
    tract     = factor(TRACT_FULL),
    ca        = factor(COMMAREA)
  ) %>%
  arrange(TRACT_FULL, month_start)

# Standardize tract-level covariates across tracts (one row per tract)
tz <- tract_panel %>% distinct(TRACT_FULL, svm, log_density) %>%
  mutate(svm_z = as.numeric(scale(svm)), log_density_z = as.numeric(scale(log_density)))
tract_panel <- tract_panel %>%
  left_join(tz %>% select(TRACT_FULL, svm_z, log_density_z), by = "TRACT_FULL")

cat(sprintf("Tract panel: %d tracts x %d months = %s rows; %.1f%% zero cells; mean %.1f\n",
            n_distinct(tract_panel$tract), length(months_all), scales::comma(nrow(tract_panel)),
            100 * mean(tract_panel$y == 0), mean(tract_panel$y)))
saveRDS(tract_panel, here("data", "tract_panel.rds"))

# ---- Spatial neighbors (queen contiguity) --------------------------------------
shp <- tract_info %>% arrange(TRACT_FULL)
nb  <- poly2nb(shp, queen = TRUE, row.names = as.character(shp$TRACT_FULL))
attr(nb, "region.id") <- as.character(shp$TRACT_FULL)
cat("Neighbors per tract: median", median(card(nb)), "| tracts with none:", sum(card(nb) == 0), "\n")
saveRDS(nb, here("data", "tract_nb.rds"))
saveRDS(shp, here("data", "tract_shapes.rds"))

# ---- Tract -> ward request counts (for allocating forecasts to wards) ----------
tract_ward_counts <- req_t %>%
  filter(TRACT_FULL %in% tract_info$TRACT_FULL, !is.na(ward)) %>%
  count(TRACT_FULL, ward, month_start)
saveRDS(tract_ward_counts, here("data", "tract_ward_counts.rds"))
saveRDS(list(last_month = last_month, START = START, T0 = T0),
        here("data", "tract_meta.rds"))
