# 23_changes.R
# "What changed this month", citywide and by ward.
#
# Saves a small snapshot of this month's results to data/snapshots/ (committed by
# the monthly workflow), then compares with the most recent earlier snapshot.
# Some comparisons need only the raw data and work immediately; the rest need last
# month's snapshot, so they appear from the second month onward.
#
# Per ward (and citywide):
#   - last month's requests vs. the same month a year earlier            (immediate)
#   - last month's requests vs. what we forecast for it                  (needs snapshot)
#   - hotspots: new, emerging, improving (from R/22), with an example    (immediate)
#   - survey list: tracts added, dropped, moved up or down a tier       (needs snapshot)
#   - possible under-reporting flag: newly flagged / no longer flagged   (needs snapshot)
#   - open requests now vs. last month                                    (needs snapshot)
#
# Inputs : data/requests_ward.rds, data/dashboard_meta.rds, data/ward_forecast.rds,
#          data/survey_list.rds, data/ward_reporting.rds, data/backlog_ward.rds, data/hotspots.rds
# Outputs: data/snapshots/snapshot-YYYY-MM.rds, data/changes.rds

suppressPackageStartupMessages({ library(tidyverse); library(lubridate); library(here) })
snap_dir <- here("data", "snapshots"); dir.create(snap_dir, recursive = TRUE, showWarnings = FALSE)
lm <- readRDS(here("data", "dashboard_meta.rds"))$last_month

req <- readRDS(here("data", "requests_ward.rds")) %>%
  mutate(month = floor_date(as.Date(CREATED_DATE_PARSED), "month"))
fc  <- readRDS(here("data", "ward_forecast.rds"))
sv  <- readRDS(here("data", "survey_list.rds"))
wr  <- if (file.exists(here("data", "ward_reporting.rds"))) readRDS(here("data", "ward_reporting.rds")) else tibble(ward = 1:50, flagged = FALSE)
bl  <- readRDS(here("data", "backlog_ward.rds"))
hs  <- readRDS(here("data", "hotspots.rds"))

# ---- this month's snapshot -----------------------------------------------------------------
next_month <- lm %m+% months(1)
snapshot <- list(
  month = lm,
  forecast_next = fc$ward %>% filter(month_start == next_month) %>% select(ward, mean, lo80, hi80),
  forecast_next_city = fc$city %>% filter(month_start == next_month) %>% select(mean, lo80, hi80),
  survey = sv %>% transmute(TRACT_FULL, tract_no, ca_name, ward, priority = as.character(priority)),
  flagged = wr$ward[wr$flagged],
  open = bl %>% select(ward, open),
  hotspot_keys = hs %>% select(key, status))
saveRDS(snapshot, file.path(snap_dir, sprintf("snapshot-%s.rds", format(lm, "%Y-%m"))))

prev_files <- list.files(snap_dir, pattern = "^snapshot-\\d{4}-\\d{2}\\.rds$", full.names = TRUE)
prev_files <- prev_files[sub("^snapshot-(\\d{4}-\\d{2})\\.rds$", "\\1", basename(prev_files)) < format(lm, "%Y-%m")]
prev <- if (length(prev_files)) readRDS(sort(prev_files, decreasing = TRUE)[1]) else NULL
# only compare with a snapshot from the month just before (otherwise it isn't "last month")
if (!is.null(prev) && prev$month != lm %m-% months(1)) prev <- NULL

# ---- immediate comparisons --------------------------------------------------------------------
month_counts <- function(m) req %>% filter(month == m) %>% count(ward, name = "n")
lastm <- tibble(ward = 1:50) %>%
  left_join(month_counts(lm) %>% rename(last_month = n), by = "ward") %>%
  left_join(month_counts(lm %m-% months(12)) %>% rename(year_ago = n), by = "ward") %>%
  mutate(across(c(last_month, year_ago), ~ replace_na(.x, 0L)))
hs_counts <- hs %>% count(ward, status) %>% pivot_wider(names_from = status, values_from = n, values_fill = 0)
for (s in c("New", "Emerging", "Persistent", "Improving")) if (!s %in% names(hs_counts)) hs_counts[[s]] <- 0L
example <- function(st) hs %>% filter(status == st) %>% group_by(ward) %>%
  slice_max(if (st == "Improving") -requests_last12 else requests_last3, n = 1, with_ties = FALSE) %>%
  ungroup() %>% select(ward, location)

# ---- comparisons that need last month's snapshot -----------------------------------------------
if (!is.null(prev)) {
  vs_fc <- prev$forecast_next %>% transmute(ward, fc_mean = mean, fc_lo = lo80, fc_hi = hi80)
  rank_of <- function(p) match(p, c("Survey first", "Survey next", "Watch list"))
  sv_diff <- full_join(prev$survey %>% select(TRACT_FULL, ward_prev = ward, pr_prev = priority),
                       snapshot$survey %>% select(TRACT_FULL, tract_no, ca_name, ward, pr_now = priority),
                       by = "TRACT_FULL") %>%
    mutate(ward = coalesce(ward, ward_prev),
           change = case_when(is.na(pr_prev) ~ "added", is.na(pr_now) ~ "dropped",
                              rank_of(pr_now) < rank_of(pr_prev) ~ "moved up",
                              rank_of(pr_now) > rank_of(pr_prev) ~ "moved down", TRUE ~ NA_character_)) %>%
    filter(!is.na(change))
  sv_counts <- sv_diff %>% count(ward, change) %>% pivot_wider(names_from = change, values_from = n, values_fill = 0)
  flag_change <- tibble(ward = 1:50) %>%
    mutate(flag_change = case_when(ward %in% snapshot$flagged & !ward %in% prev$flagged ~ "newly flagged",
                                   !ward %in% snapshot$flagged & ward %in% prev$flagged ~ "no longer flagged",
                                   TRUE ~ NA_character_))
  open_prev <- prev$open %>% rename(open_prev = open)
} else {
  vs_fc <- tibble(ward = integer(), fc_mean = numeric(), fc_lo = numeric(), fc_hi = numeric())
  sv_diff <- tibble(); sv_counts <- tibble(ward = integer())
  flag_change <- tibble(ward = 1:50, flag_change = NA_character_)
  open_prev <- tibble(ward = integer(), open_prev = integer())
}

ward_changes <- lastm %>%
  left_join(vs_fc, by = "ward") %>%
  left_join(hs_counts, by = "ward") %>%
  left_join(example("New") %>% rename(example_new = location), by = "ward") %>%
  left_join(example("Emerging") %>% rename(example_emerging = location), by = "ward") %>%
  left_join(example("Improving") %>% rename(example_improving = location), by = "ward") %>%
  left_join(sv_counts, by = "ward") %>% left_join(flag_change, by = "ward") %>%
  left_join(bl %>% select(ward, open), by = "ward") %>% left_join(open_prev, by = "ward") %>%
  mutate(across(any_of(c("New", "Emerging", "Persistent", "Improving", "added", "dropped",
                         "moved up", "moved down")), ~ replace_na(.x, 0L)))
for (s in c("added", "dropped", "moved up", "moved down")) if (!s %in% names(ward_changes)) ward_changes[[s]] <- 0L

city <- list(
  last_month = sum(lastm$last_month), year_ago = sum(lastm$year_ago),
  forecast = if (!is.null(prev)) prev$forecast_next_city else NULL,
  hotspots = table(hs$status),
  survey = if (nrow(sv_diff)) count(sv_diff, change) else NULL,
  newly_flagged = if (!is.null(prev)) setdiff(snapshot$flagged, prev$flagged) else integer(0),
  unflagged = if (!is.null(prev)) setdiff(prev$flagged, snapshot$flagged) else integer(0))

changes <- list(month = lm, has_previous = !is.null(prev), ward = ward_changes, city = city,
                survey_detail = sv_diff)
saveRDS(changes, here("data", "changes.rds"))
cat(sprintf("Changes for %s: %s; %d requests (vs. %d a year earlier); hotspots %s\n",
            format(lm, "%B %Y"),
            if (is.null(prev)) "first snapshot, month-to-month comparisons start next month" else "compared with last month",
            city$last_month, city$year_ago,
            paste(sprintf("%d %s", as.integer(city$hotspots), names(city$hotspots)), collapse = ", ")))
