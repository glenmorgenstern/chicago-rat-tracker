# 14_tract_forecast.R
# Tract-level forecasts and leaderboards for the dashboard's Tracts tab.
#
# Model: the tract model with independent community-area-month shocks
# ("T_iid" in the rolling backtest, R/13): negative binomial, month effects,
# time x SVM, log population density, offset(log pop 15+), correlated tract
# intercepts and slopes, plus a shock shared by all tracts in a community area
# in a given month. In the rolling backtest it beat the ward model on accuracy
# in 5 of 7 forecast windows. At the TRACT level its 80% ranges covered about
# 85% of outcomes, so tract ranges are shown as simulated (no widening).
# (Summed to wards they are too narrow; see TRACT_RESULTS.md. This script does
# not produce ward totals.)
#
# Leaderboards:
#   - tracts: change in requests, last 12 months vs the 12 months before
#   - wards: number and share of tracts with more requests in the last 12
#     months than the 12 before. Tracts are assigned to the ward holding most
#     of their requests (tracts do not nest in wards).
#
# Inputs : data/tract_panel.rds, data/tract_shapes.rds, data/tract_ward_counts.rds,
#          data/tract_meta.rds, data-raw tract file
# Outputs: data/tract_forecast.rds, data/tract_summary.rds, data/ward_tract_board.rds,
#          output/tables/tract_summary.csv, output/tables/ward_tract_board.csv

source(here::here("R", "tract_helpers.R"))
suppressPackageStartupMessages(library(sf))
sf_use_s2(FALSE)
set.seed(35800)

tp   <- load_tract_panel()
meta <- readRDS(here("data", "tract_meta.rds"))
twc  <- readRDS(here("data", "tract_ward_counts.rds"))
shp  <- readRDS(here("data", "tract_shapes.rds"))
last_month <- meta$last_month

# ---- Fit on all data and forecast 12 months ---------------------------------------
t0 <- Sys.time()
m <- glmmTMB(f_iid, family = nbinom2, data = tp)
saveRDS(m, here("output", "models", "tract_T_iid_full.rds"))
cat(sprintf("Fitted tract model in %.0fs (community-area-month shock SD %.3f)\n",
            as.numeric(Sys.time() - t0, units = "secs"),
            attr(VarCorr(m)$cond$ca_month, "stddev")[1]))

fc_months <- seq(last_month %m+% months(1), by = "month", length.out = 12)
tract_info <- tp %>% distinct(TRACT_FULL, tract, ca, pop15, svm_z, log_density_z, log_pop)
newd <- expand_grid(tract_info, month_start = fc_months) %>%
  mutate(time = (interval(meta$START, month_start) %/% months(1) + 1 - meta$T0) / 12,
         cal_month = factor(month(month_start, label = TRUE), ordered = FALSE,
                            levels = levels(tp$cal_month))) %>%
  arrange(month_start, tract)
dr <- sim_tract(m, newd, shocks = "iid", re_unc = FALSE)

# 12-month totals per tract (sum each draw over months)
tot <- t(rowsum(t(dr), group = as.character(newd$TRACT_FULL)))   # draws x tracts
tract_fc <- tibble(TRACT_FULL = as.numeric(colnames(tot)),
                   next12     = apply(tot, 2, median),
                   next12_lo  = apply(tot, 2, quantile, 0.10),
                   next12_hi  = apply(tot, 2, quantile, 0.90))

# ---- Recent history --------------------------------------------------------------------
win <- function(from, to) tp %>% filter(month_start > from, month_start <= to) %>%
  group_by(TRACT_FULL) %>% summarise(n = sum(y), .groups = "drop")
last12 <- win(last_month %m-% months(12), last_month) %>% rename(last12 = n)
prev12 <- win(last_month %m-% months(24), last_month %m-% months(12)) %>% rename(prev12 = n)

# ---- Labels: tract number, community area, majority ward ----------------------------------
ca_names <- read_csv(here("data-raw", "Boundaries_-_Census_Tracts_-_2020_20261207.csv"),
                     col_select = c(COMMAREA, COMMUNITY_AREA), show_col_types = FALSE) %>%
  filter(!is.na(COMMAREA)) %>% distinct(COMMAREA, .keep_all = TRUE) %>%
  transmute(ca = factor(COMMAREA),
            ca_name = recode(str_to_title(COMMUNITY_AREA),
                             "Ohare" = "O'Hare", "Mckinley Park" = "McKinley Park"))
tract_ward <- twc %>% group_by(TRACT_FULL, ward) %>% summarise(n = sum(n), .groups = "drop") %>%
  group_by(TRACT_FULL) %>% mutate(share = n / sum(n)) %>%
  summarise(ward = ward[which.max(n)], ward_share = max(share),
            other_wards = paste(sort(ward[ward != ward[which.max(n)] & share >= 0.10]),
                                collapse = ", "), .groups = "drop")

tract_summary <- tract_info %>%
  select(TRACT_FULL, ca, pop15) %>%
  left_join(ca_names, by = "ca") %>%
  left_join(tract_ward, by = "TRACT_FULL") %>%
  left_join(last12, by = "TRACT_FULL") %>% left_join(prev12, by = "TRACT_FULL") %>%
  left_join(tract_fc, by = "TRACT_FULL") %>%
  mutate(across(c(last12, prev12), ~ replace_na(.x, 0L)),
         # census tract number as people see it, e.g. 17031070102 -> "701.02"
         tract_no  = sub("\\.00$", "", formatC(as.numeric(substr(TRACT_FULL, 6, 11)) / 100,
                                               format = "f", digits = 2)),
         change    = last12 - prev12,
         pct_change = if_else(prev12 > 0, 100 * change / prev12, NA_real_),
         increasing = last12 > prev12,
         rate_next12 = 1000 * next12 / pop15,
         low_pop   = pop15 < 500)
saveRDS(tract_summary, here("data", "tract_summary.rds"))
write_csv(tract_summary, here("output", "tables", "tract_summary.csv"))

# ---- Ward leaderboard: tracts with increasing requests --------------------------------------
ward_board <- tract_summary %>%
  group_by(ward) %>%
  summarise(tracts = n(),
            tracts_up = sum(increasing),
            share_up = 100 * mean(increasing),
            last12 = sum(last12), prev12 = sum(prev12), .groups = "drop") %>%
  mutate(pct_change = 100 * (last12 / prev12 - 1)) %>%
  arrange(desc(tracts_up), desc(share_up))
saveRDS(ward_board, here("data", "ward_tract_board.rds"))
write_csv(ward_board, here("output", "tables", "ward_tract_board.csv"))

cat(sprintf("Tracts with more requests than the prior year: %d of %d\n",
            sum(tract_summary$increasing), nrow(tract_summary)))
print(head(ward_board, 5))
