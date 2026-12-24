# 22_hotspot_tracker.R
# Tracks how rodent hotspots change, using the same ~330 ft cells as the chronic
# locations (R/18). Every location gets at most one status:
#
#   Persistent : chronic now AND a year ago
#   New        : chronic now, not a year ago
#   Improving  : chronic a year ago, but requests in 3 or fewer of the last 12 months
#   Emerging   : not chronic, but 6+ requests in the last 3 months, far above the
#                same 3 months in the previous two years (Poisson test, p < 0.001)
# ("Chronic" = requests in at least 12 of the 24 months ending that month.)
#
# Inputs : data/requests_ward.rds (08), data/dashboard_meta.rds (09)
# Outputs: data/hotspots.rds (one row per location with a status),
#          output/tables/hotspot_changes.csv

suppressPackageStartupMessages({ library(tidyverse); library(lubridate); library(here) })
source(here("R", "map_links.R"))     # Google Maps / Street View link helpers
DLAT <- 0.0009; DLON <- 0.0012          # same cells as R/18
CHRONIC_MONTHS <- 12
EMERGING_MIN <- 6; EMERGING_P <- 0.001

lm  <- readRDS(here("data", "dashboard_meta.rds"))$last_month
req <- readRDS(here("data", "requests_ward.rds")) %>%
  filter(!is.na(LATITUDE)) %>%
  mutate(month = floor_date(as.Date(CREATED_DATE_PARSED), "month"),
         gx = floor(LONGITUDE / DLON), gy = floor(LATITUDE / DLAT))
if (!"STREET_ADDRESS" %in% names(req)) req$STREET_ADDRESS <- NA_character_

months_in <- function(from_excl, to_incl) req %>% filter(month > from_excl, month <= to_incl)
chronic_at <- function(end) months_in(end %m-% months(24), end) %>%
  group_by(gx, gy) %>% summarise(mo = n_distinct(month), .groups = "drop") %>%
  filter(mo >= CHRONIC_MONTHS)

now    <- chronic_at(lm)
before <- chronic_at(lm %m-% months(12))
last12 <- months_in(lm %m-% months(12), lm) %>% group_by(gx, gy) %>%
  summarise(months_last12 = n_distinct(month), requests_last12 = n(), .groups = "drop")
last3  <- months_in(lm %m-% months(3), lm) %>% count(gx, gy, name = "requests_last3")
prior3 <- req %>%
  filter((month > lm %m-% months(15) & month <= lm %m-% months(12)) |
         (month > lm %m-% months(27) & month <= lm %m-% months(24))) %>%
  count(gx, gy, name = "prior_two_years") %>% mutate(baseline_last3 = prior_two_years / 2)

status <- bind_rows(
  now %>% semi_join(before, by = c("gx", "gy")) %>% transmute(gx, gy, status = "Persistent"),
  now %>% anti_join(before, by = c("gx", "gy")) %>% transmute(gx, gy, status = "New"),
  before %>% anti_join(now, by = c("gx", "gy")) %>%
    left_join(last12, by = c("gx", "gy")) %>% mutate(months_last12 = replace_na(months_last12, 0L)) %>%
    filter(months_last12 <= 3) %>% transmute(gx, gy, status = "Improving"),
  last3 %>% anti_join(now, by = c("gx", "gy")) %>%
    left_join(prior3, by = c("gx", "gy")) %>%
    mutate(baseline_last3 = replace_na(baseline_last3, 0),
           p = ppois(requests_last3 - 1, pmax(baseline_last3, 0.5), lower.tail = FALSE)) %>%
    filter(requests_last3 >= EMERGING_MIN, p < EMERGING_P) %>% transmute(gx, gy, status = "Emerging"))

# monthly requests over the last 24 months at each location, oldest first (for the sparklines)
months24 <- seq(lm %m-% months(23), lm, by = "month")
monthly <- req %>% filter(month >= min(months24), month <= lm) %>%
  semi_join(status, by = c("gx", "gy")) %>% count(gx, gy, month) %>%
  complete(nesting(gx, gy), month = months24, fill = list(n = 0L)) %>%
  arrange(gx, gy, month) %>% group_by(gx, gy) %>%
  summarise(monthly_24 = paste(n, collapse = ","), .groups = "drop")

# label each location: ward, most frequent address, center, last request (all-time data)
labels <- req %>% semi_join(status, by = c("gx", "gy")) %>% group_by(gx, gy) %>%
  summarise(ward = as.integer(names(which.max(table(ward)))),
            address = { a <- STREET_ADDRESS[!is.na(STREET_ADDRESS)]
                        if (length(a)) names(which.max(table(a))) else NA_character_ },
            lat = mean(LATITUDE), lon = mean(LONGITUDE),
            # Street View point: where requests at the most common address were geocoded
            # (on the street frontage), rather than the middle of the cell
            sv_lat = { a <- STREET_ADDRESS; top <- names(which.max(table(a)))
                       if (length(top)) median(LATITUDE[a %in% top]) else median(LATITUDE) },
            sv_lon = { a <- STREET_ADDRESS; top <- names(which.max(table(a)))
                       if (length(top)) median(LONGITUDE[a %in% top]) else median(LONGITUDE) },
            last_request = max(as.Date(CREATED_DATE_PARSED)), .groups = "drop")

hotspots <- status %>%
  left_join(labels, by = c("gx", "gy")) %>% left_join(monthly, by = c("gx", "gy")) %>%
  left_join(now %>% select(gx, gy, months_last24 = mo), by = c("gx", "gy")) %>%
  left_join(last12, by = c("gx", "gy")) %>% left_join(last3, by = c("gx", "gy")) %>%
  left_join(prior3 %>% select(gx, gy, baseline_last3), by = c("gx", "gy")) %>%
  mutate(across(c(months_last12, requests_last12, requests_last3), ~ replace_na(.x, 0L)),
         baseline_last3 = replace_na(baseline_last3, 0),
         status = factor(status, levels = c("New", "Emerging", "Persistent", "Improving")),
         location = ifelse(is.na(address), sprintf("Near %.4f, %.4f", lat, lon), address),
         map_url = gmaps_url(address, lat, lon), streetview_url = streetview_url(sv_lat, sv_lon),
         key = paste(gx, gy)) %>%
  arrange(status, ward, desc(requests_last12))
# census tract of each hotspot (for tract popups on the map)
suppressPackageStartupMessages(library(sf)); sf_use_s2(FALSE)
hotspots <- hotspots %>%
  st_as_sf(coords = c("lon", "lat"), crs = 4326, remove = FALSE) %>%
  st_join(readRDS(here("data", "tract_shapes.rds")) %>% select(TRACT_FULL), join = st_within) %>%
  st_drop_geometry() %>% distinct(key, .keep_all = TRUE)
saveRDS(hotspots, here("data", "hotspots.rds"))
write_csv(hotspots %>% select(status, ward, location, months_last24, months_last12, requests_last12,
                              requests_last3, baseline_last3, last_request, lat, lon),
          here("output", "tables", "hotspot_changes.csv"))
cat("Hotspots:", paste(sprintf("%d %s", as.integer(table(hotspots$status)), levels(hotspots$status)), collapse = ", "), "\n")
