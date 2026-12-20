# 15_trends.R
# Year-over-year trend tables for the dashboard's Trends tab, by ward and by
# community area. Both compare like-for-like seasons:
#   12-month: last 12 complete months vs the 12 months before
#   3-month : last 3 complete months vs the same 3 months a year earlier
#
# Inputs : data/requests_ward.rds (08), data/ward_ca.rds (08), data/dashboard_meta.rds (09),
#          data-raw tract file (community-area names)
# Outputs: data/trends_ward.rds, data/trends_ca.rds, output/tables/trends_*.csv

suppressPackageStartupMessages({ library(tidyverse); library(lubridate); library(here) })

req  <- readRDS(here("data", "requests_ward.rds")) %>%
  mutate(month_start = floor_date(as.Date(CREATED_DATE_PARSED), "month"))
lm   <- readRDS(here("data", "dashboard_meta.rds"))$last_month
in_w <- function(m, end, k) m > end %m-% months(k) & m <= end   # k months ending at `end`

counts <- function(df, key) {
  df %>% group_by({{ key }}) %>%
    summarise(last12 = sum(in_w(month_start, lm, 12)),
              prev12 = sum(in_w(month_start, lm %m-% months(12), 12)),
              last3  = sum(in_w(month_start, lm, 3)),
              prev3  = sum(in_w(month_start, lm %m-% months(12), 3)),
              .groups = "drop") %>%
    mutate(yoy12 = 100 * (last12 / prev12 - 1),
           yoy3  = 100 * (last3 / prev3 - 1))
}

ca_names <- read_csv(here("data-raw", "Boundaries_-_Census_Tracts_-_2020_20261207.csv"),
                     col_select = c(COMMAREA, COMMUNITY_AREA), show_col_types = FALSE) %>%
  filter(!is.na(COMMAREA)) %>% distinct(COMMAREA, .keep_all = TRUE) %>%
  transmute(ca_name = recode(str_to_title(COMMUNITY_AREA),
                             "Ohare" = "O'Hare", "Mckinley Park" = "McKinley Park"),
            COMMUNITY_AREA = as.numeric(COMMAREA))

# short list: areas with >= 10% of the ward's residents, at most 3
ward_ca <- readRDS(here("data", "ward_ca.rds")) %>% filter(share >= 0.10) %>%
  group_by(ward) %>% summarise(community_areas = paste(head(ca_name, 3), collapse = ", "))
trends_ward <- counts(req, ward) %>% left_join(ward_ca, by = "ward")
trends_ca   <- counts(filter(req, !is.na(COMMUNITY_AREA)), COMMUNITY_AREA) %>%
  left_join(ca_names, by = "COMMUNITY_AREA")

periods <- list(last12 = c(lm %m-% months(11), lm), last3 = c(lm %m-% months(2), lm))
saveRDS(trends_ward, here("data", "trends_ward.rds"))
saveRDS(trends_ca, here("data", "trends_ca.rds"))
saveRDS(periods, here("data", "trends_periods.rds"))
write_csv(trends_ward, here("output", "tables", "trends_ward.csv"))
write_csv(trends_ca, here("output", "tables", "trends_ca.csv"))
cat(sprintf("Trends through %s: %d of 50 wards and %d of 77 community areas up year over year\n",
            format(lm, "%b %Y"), sum(trends_ward$yoy12 > 0), sum(trends_ca$yoy12 > 0)))
