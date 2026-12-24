# 18_backlog_chronic.R
# Two operational lists by ward, for ward offices and crew leaders.
#
# OPEN BACKLOG: requests still open as of the latest data pull, with their age.
#   (The dashboard updates monthly, so this is a snapshot as of the pull date.)
#
# CHRONIC LOCATIONS: small areas (about 330 ft x 330 ft, roughly a block face
#   and its alley) with rodent requests in many separate months. Repeated
#   requests in the same spot month after month suggest baiting alone is not
#   fixing the problem (what the Inspector General's audit calls
#   "rat harvesting"), so these are candidates for a root-cause visit:
#   garbage carts, alley conditions, vacant lots, sewers.
#   Chronic = requests in at least CHRONIC_MONTHS of the last 24 complete months.
#
# Addresses: the original extract has no street address. 00_fetch_new_data.R
# now pulls STREET_ADDRESS for new requests, and R/00b_backfill_addresses.R
# fills in older ones (run once). Where addresses exist, each location is
# labeled with its most frequent address; otherwise with a map link only.
#
# Inputs : data/requests_ward.rds (08), data/dashboard_meta.rds (09),
#          data/ward_ca.rds (08)
# Outputs: data/backlog_ward.rds, data/backlog_open.rds, data/chronic.rds,
#          output/tables/backlog_ward.csv, output/tables/chronic_locations.csv

suppressPackageStartupMessages({ library(tidyverse); library(lubridate); library(here) })
source(here("R", "map_links.R"))     # Google Maps / Street View link helpers

CHRONIC_MONTHS <- 12
DLAT <- 0.0009; DLON <- 0.0012        # about 330 ft x 330 ft in Chicago

req  <- readRDS(here("data", "requests_ward.rds"))
lm   <- readRDS(here("data", "dashboard_meta.rds"))$last_month
pull <- max(req$CREATED_DATE_PARSED)
if (!"STREET_ADDRESS" %in% names(req)) req$STREET_ADDRESS <- NA_character_

# ---- Open backlog ---------------------------------------------------------------
open <- req %>% filter(STATUS == "Open") %>%
  mutate(age_days = as.numeric(difftime(pull, CREATED_DATE_PARSED, units = "days")))
backlog_ward <- tibble(ward = 1:50) %>%
  left_join(open %>% group_by(ward) %>%
              summarise(open = n(), median_age = median(age_days),
                        over_14 = sum(age_days > 14), oldest = max(age_days), .groups = "drop"),
            by = "ward") %>%
  mutate(open = replace_na(open, 0L), over_14 = replace_na(over_14, 0L))
attr(backlog_ward, "as_of") <- as.Date(pull)
saveRDS(backlog_ward, here("data", "backlog_ward.rds"))
saveRDS(open %>% select(SR_NUMBER, ward, CREATED_DATE_PARSED, age_days, LATITUDE, LONGITUDE,
                        STREET_ADDRESS), here("data", "backlog_open.rds"))
write_csv(backlog_ward, here("output", "tables", "backlog_ward.csv"))
cat(sprintf("Open requests as of %s: %d (median age %.1f days; %d older than 14 days)\n",
            format(as.Date(pull)), nrow(open), median(open$age_days), sum(open$age_days > 14)))

# ---- Chronic locations ------------------------------------------------------------
start <- lm %m-% months(23)
cells <- req %>%
  mutate(month_start = floor_date(as.Date(CREATED_DATE_PARSED), "month")) %>%
  filter(month_start >= start, month_start <= lm, !is.na(LATITUDE)) %>%
  mutate(gx = floor(LONGITUDE / DLON), gy = floor(LATITUDE / DLAT))

chronic <- cells %>%
  group_by(gx, gy) %>%
  summarise(months_with_requests = n_distinct(month_start),
            requests = n(),
            last12 = sum(month_start > lm %m-% months(12)),
            ward = as.integer(names(which.max(table(ward)))),
            address = { a <- STREET_ADDRESS[!is.na(STREET_ADDRESS)]
                        if (length(a)) names(which.max(table(a))) else NA_character_ },
            lat = mean(LATITUDE), lon = mean(LONGITUDE),
            # Street View point: where requests at the most common address were geocoded
            # (on the street frontage), rather than the middle of the cell
            sv_lat = { a <- STREET_ADDRESS; top <- names(which.max(table(a)))
                       if (length(top)) median(LATITUDE[a %in% top]) else median(LATITUDE) },
            sv_lon = { a <- STREET_ADDRESS; top <- names(which.max(table(a)))
                       if (length(top)) median(LONGITUDE[a %in% top]) else median(LONGITUDE) },
            last_request = max(as.Date(CREATED_DATE_PARSED)),
            .groups = "drop") %>%
  filter(months_with_requests >= CHRONIC_MONTHS) %>%
  arrange(ward, desc(months_with_requests), desc(requests)) %>%
  group_by(ward) %>% mutate(rank_in_ward = row_number()) %>% ungroup() %>%
  mutate(map_url = gmaps_url(address, lat, lon), streetview_url = streetview_url(sv_lat, sv_lon))
attr(chronic, "window") <- c(start, lm)
saveRDS(chronic, here("data", "chronic.rds"))
write_csv(chronic, here("output", "tables", "chronic_locations.csv"))
cat(sprintf("Chronic locations (requests in %d+ of the last 24 months): %d citywide; most in Ward %d (%d)\n",
            CHRONIC_MONTHS, nrow(chronic),
            as.integer(names(which.max(table(chronic$ward)))), max(table(chronic$ward))))
