# 19_survey_list.R
# Proactive survey list: census tracts worth a crew survey BEFORE complaints
# arrive, in the spirit of the Inspector General's 2026 audit (proactive
# surveys of rat activity and root causes instead of complaint-only baiting).
#
# Deliberately transparent: every row lists its reasons, so a ward office or crew
# leader can see why a tract is on the list and overrule it with local knowledge.
# Points (maximum 7):
#   2  High expected demand : 12-month forecast in the top 10% of tracts
#   2  Chronic locations    : contains 2 or more spots with requests in 12+ of the last 24 months
#   1  Rising               : up at least 20% AND at least 10 requests vs. the 12 months before
#   1  Forecast to rise     : forecast for the next 12 months at least 10% above the last 12
#   1  Possible under-reporting: the tract's ward is flagged by R/21 (a high bar:
#      low reporting rate with 95% confidence, consistent over time, corroborated
#      by restaurant inspectors, with minimum data). It can never list a tract alone.
# Tiers: 5+ points = "Survey first", 4 = "Survey next", 3 = TIER3_LABEL.
# Cap: at most CAP_SHARE of all tracts are listed. If more qualify, the lowest
# tier is trimmed first, keeping tracts with more points, then higher forecasts.
# Within a tier, tracts are ordered by points, then 12-month forecast.
#
# Each listed tract carries its chronic locations (addresses where available)
# as concrete survey stops.
#
# Inputs : data/tract_summary.rds (14), data/chronic.rds (18), data/tract_shapes.rds (10)
# Outputs: data/survey_list.rds, data/survey_stops.rds,
#          dashboard/ward-reports/survey-list.csv (published with the site)

suppressPackageStartupMessages({ library(tidyverse); library(sf); library(here) })
TIER3_LABEL <- "Watch list"
TIERS     <- c("Survey first", "Survey next", TIER3_LABEL)
CUTOFFS   <- c(5, 4, 3)       # minimum points for each tier
CAP_SHARE <- 0.10             # list at most this share of all tracts
sf_use_s2(FALSE)

ts    <- readRDS(here("data", "tract_summary.rds"))
wr_file <- here("data", "ward_reporting.rds")
flagged_wards <- if (file.exists(wr_file)) with(readRDS(wr_file), ward[flagged]) else integer(0)
chron <- readRDS(here("data", "chronic.rds"))
shp   <- readRDS(here("data", "tract_shapes.rds"))

# chronic locations -> tracts (by the location's center point)
stops <- chron %>%
  st_as_sf(coords = c("lon", "lat"), crs = 4326, remove = FALSE) %>%
  st_join(shp %>% select(TRACT_FULL), join = st_within) %>%
  st_drop_geometry() %>%
  filter(!is.na(TRACT_FULL)) %>%
  mutate(stop = ifelse(is.na(address), sprintf("Near %.4f, %.4f", lat, lon), address)) %>%
  arrange(TRACT_FULL, desc(months_with_requests))

top10 <- quantile(ts$next12, 0.90, na.rm = TRUE)
cap   <- floor(CAP_SHARE * nrow(ts))
scored <- ts %>%
  left_join(stops %>% count(TRACT_FULL, name = "n_chronic"), by = "TRACT_FULL") %>%
  mutate(n_chronic = replace_na(n_chronic, 0L),
         growth   = if_else(prev12 > 0, last12 / prev12 - 1, NA_real_),
         r_high   = next12 >= top10,
         r_chron  = n_chronic >= 2,
         r_rising = coalesce(growth >= 0.20 & change >= 10, FALSE),
         r_expect = next12 >= 1.10 * last12,
         r_under  = ward %in% flagged_wards,
         points   = 2 * r_high + 2 * r_chron + r_rising + r_expect + r_under,
         tier     = case_when(points >= CUTOFFS[1] ~ 1L, points >= CUTOFFS[2] ~ 2L,
                              points >= CUTOFFS[3] ~ 3L, TRUE ~ NA_integer_),
         reasons  = pmap_chr(list(r_high, r_rising, growth, r_expect, n_chronic, r_under),
                             function(h, r, g, e, n, u) paste(c(
                               if (h) "high expected demand (top 10% of forecasts)",
                               if (r) sprintf("up %.0f%% over the past year", 100 * g),
                               if (e) "forecast to rise at least 10%",
                               if (n >= 2) sprintf("%d chronic locations", n),
                               if (u) "in a ward where requests may understate rodent activity"),
                               collapse = "; ")))
qualifying <- sum(!is.na(scored$tier))
survey <- scored %>%
  filter(!is.na(tier)) %>%
  arrange(tier, desc(points), desc(next12)) %>%
  slice_head(n = cap) %>%                       # the 10% cap; trims the lowest tier first
  mutate(priority = factor(TIERS[tier], levels = TIERS)) %>%
  group_by(ward) %>% mutate(rank_in_ward = row_number()) %>% ungroup()
attr(survey, "cap") <- list(cap = cap, qualifying = qualifying, tracts = nrow(ts))

survey_stops <- stops %>% filter(TRACT_FULL %in% survey$TRACT_FULL) %>%
  select(TRACT_FULL, ward, stop, months_with_requests, requests, last_request, map_url, streetview_url)

saveRDS(survey, here("data", "survey_list.rds"))
saveRDS(survey_stops, here("data", "survey_stops.rds"))

# Downloadable list for crews: one row per tract, survey stops joined
dir.create(here("dashboard", "ward-reports"), showWarnings = FALSE)
csv <- survey %>%
  left_join(survey_stops %>% group_by(TRACT_FULL) %>%
              summarise(survey_stops = paste(stop, collapse = " | "), .groups = "drop"),
            by = "TRACT_FULL") %>%
  transmute(ward, priority, tract = tract_no, community_area = ca_name,
            forecast_next_12_months = round(next12), last_12_months = last12,
            prior_12_months = prev12, reasons, chronic_locations = n_chronic,
            survey_stops = replace_na(survey_stops, ""))
write_csv(csv, here("dashboard", "ward-reports", "survey-list.csv"))

cat(sprintf("Survey list: %d of %d qualifying tracts listed (cap %d = %.0f%% of %d): %d '%s', %d '%s', %d '%s'; %d survey stops; flagged wards: %s\n",
            nrow(survey), qualifying, cap, 100 * CAP_SHARE, nrow(ts),
            sum(survey$priority == TIERS[1]), TIERS[1], sum(survey$priority == TIERS[2]), TIERS[2],
            sum(survey$priority == TIERS[3]), TIERS[3], nrow(survey_stops),
            if (length(flagged_wards)) paste(flagged_wards, collapse = ", ") else "none"))
