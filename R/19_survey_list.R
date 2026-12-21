# 19_survey_list.R
# Proactive survey list: census tracts worth a crew survey BEFORE complaints
# arrive, in the spirit of the Inspector General's 2026 audit (proactive
# surveys of rat activity and root causes instead of complaint-only baiting).
#
# Deliberately transparent: a tract earns one point for each reason below,
# and every row lists its reasons, so a ward office or crew leader can see
# why a tract is on the list and overrule it with local knowledge.
#   1. High expected demand : 12-month forecast in the top 20% of tracts
#   2. Rising               : more requests in the last 12 months than the 12 before
#   3. Expected to rise     : forecast for the next 12 months above the last 12
#   4. Chronic location(s)  : contains a spot with requests in 12+ of the last 24 months
# Priority: 3-4 points = "Survey first", 2 = "Survey next", else not listed.
# Within a priority level, tracts are ordered by their 12-month forecast.
#
# Each listed tract carries its chronic locations (addresses where available)
# as concrete survey stops.
#
# Inputs : data/tract_summary.rds (14), data/chronic.rds (18), data/tract_shapes.rds (10)
# Outputs: data/survey_list.rds, data/survey_stops.rds,
#          dashboard/ward-reports/survey-list.csv (published with the site)

suppressPackageStartupMessages({ library(tidyverse); library(sf); library(here) })
sf_use_s2(FALSE)

ts    <- readRDS(here("data", "tract_summary.rds"))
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

top20 <- quantile(ts$next12, 0.80, na.rm = TRUE)
survey <- ts %>%
  left_join(stops %>% count(TRACT_FULL, name = "n_chronic"), by = "TRACT_FULL") %>%
  mutate(n_chronic = replace_na(n_chronic, 0L),
         r_high   = next12 >= top20,
         r_rising = last12 > prev12,
         r_expect = next12 > last12,
         r_chron  = n_chronic > 0,
         points   = r_high + r_rising + r_expect + r_chron,
         priority = case_when(points >= 3 ~ "Survey first", points == 2 ~ "Survey next",
                              TRUE ~ NA_character_),
         reasons  = pmap_chr(list(r_high, r_rising, r_expect, r_chron, n_chronic),
                             function(h, r, e, c, n) paste(c(
                               if (h) "high expected demand",
                               if (r) "rising over the past year",
                               if (e) "forecast to rise",
                               if (c) sprintf("%d chronic location%s", n, if (n > 1) "s" else "")),
                               collapse = "; "))) %>%
  filter(!is.na(priority)) %>%
  mutate(priority = factor(priority, levels = c("Survey first", "Survey next"))) %>%
  arrange(priority, desc(next12)) %>%
  group_by(ward) %>% mutate(rank_in_ward = row_number()) %>% ungroup()

survey_stops <- stops %>% filter(TRACT_FULL %in% survey$TRACT_FULL) %>%
  select(TRACT_FULL, ward, stop, months_with_requests, requests, last_request, map_url)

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

cat(sprintf("Survey list: %d tracts (%d 'survey first', %d 'survey next'), %d survey stops\n",
            nrow(survey), sum(survey$priority == "Survey first"),
            sum(survey$priority == "Survey next"), nrow(survey_stops)))
