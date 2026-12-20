# 09_ward_forecast.R
# Ward-level model, backtest, and 12-month-ahead forecasts for the dashboard.
#
# Model (same structure as M5 in the report, with ward in place of community
# area):  NB2,  log mu = log(pop15) + b0 + u0w + (b1 + u1w) t + b2 S + b3 S t
#         + month effects,   (u0w, u1w) ~ bivariate normal.
# AR(1) is omitted for forecasting: with rho ~ 0.6 its effect fades within a
# few months and it adds little to a 12-month seasonal forecast.
#
# Everything is driven by the data's own date range, so the script works
# unchanged after fetch_new_data.R appends new months.
#
# Inputs : data/requests_ward.rds, data/ward_svm.rds
# Outputs: data/ward_panel.rds, data/ward_forecast.rds, data/ward_summary.rds,
#          output/tables/ward_backtest.csv, output/tables/ward_forecast.csv

suppressPackageStartupMessages({
  library(tidyverse)
  library(lubridate)
  library(glmmTMB)
  library(here)
})
set.seed(35800)

req      <- readRDS(here("data", "requests_ward.rds"))
ward_svm <- readRDS(here("data", "ward_svm.rds"))

# ---- Panel through the last COMPLETE month ------------------------------------
last_obs   <- as.Date(max(req$CREATED_DATE_PARSED))
last_month <- floor_date(last_obs, "month")
if (last_obs < ceiling_date(last_obs, "month") - days(1)) last_month <- last_month %m-% months(1)
START      <- as.Date("2022-01-01")
months_all <- seq(START, last_month, by = "month")
T0         <- mean(range(seq_along(months_all)))      # centering constant

make_time <- function(m) (interval(START, m) %/% months(1) + 1 - T0) / 12

ward_panel <- req %>%
  mutate(month_start = floor_date(as.Date(CREATED_DATE_PARSED), "month")) %>%
  filter(month_start <= last_month) %>%
  count(ward, month_start, name = "y") %>%
  complete(ward = 1:50, month_start = months_all, fill = list(y = 0L)) %>%
  left_join(ward_svm %>% select(ward, pop15, svm, svm_z), by = "ward") %>%
  mutate(time = make_time(month_start),
         cal_month = factor(month(month_start, label = TRUE), ordered = FALSE),
         log_pop = log(pop15),
         ward_f = factor(ward))
saveRDS(ward_panel, here("data", "ward_panel.rds"))
cat(sprintf("Ward panel: %d wards x %d months (%s to %s), %s requests\n",
            50, length(months_all), format(START, "%b %Y"), format(last_month, "%b %Y"),
            scales::comma(sum(ward_panel$y))))

f_rs  <- y ~ time * svm_z + cal_month + offset(log_pop) + (1 + time | ward_f)
f_glm <- y ~ time + cal_month + offset(log_pop)

# Predictive draws: NB sampling noise + uncertainty in the fixed effects
# (random effects held at their predicted values). Returns a draws matrix.
sim_draws <- function(m, newdata, n = 2000) {
  X    <- model.matrix(lme4::nobars(f_rs)[-2], newdata)          # fixed-effect design
  stopifnot(identical(colnames(X), names(fixef(m)$cond)))
  beta <- MASS::mvrnorm(n, fixef(m)$cond, vcov(m)$cond)
  re   <- ranef(m)$cond$ward_f
  u    <- re[as.character(newdata$ward_f), , drop = FALSE]
  eta_re <- u[, 1] + u[, 2] * newdata$time
  eta  <- sweep(beta %*% t(X), 2, eta_re + newdata$log_pop, "+")
  mu   <- exp(eta)
  matrix(rnbinom(length(mu), size = sigma(m), mu = mu), nrow = n)
}

# ---- Backtest: hold out the most recent 12 months ----------------------------
cut   <- last_month %m-% months(11)
train <- filter(ward_panel, month_start <  cut)
test  <- filter(ward_panel, month_start >= cut)
m_glm_bt <- glmmTMB(f_glm, family = nbinom2, data = train)
m_rs_bt  <- glmmTMB(f_rs,  family = nbinom2, data = train)
dr_bt    <- sim_draws(m_rs_bt, test)
bt <- test %>%
  mutate(pred_glm = predict(m_glm_bt, test, type = "response"),
         pred_rs  = predict(m_rs_bt,  test, type = "response"),
         lo80 = apply(dr_bt, 2, quantile, 0.10),
         hi80 = apply(dr_bt, 2, quantile, 0.90))
backtest <- tibble(
  holdout       = paste(format(cut, "%b %Y"), "-", format(last_month, "%b %Y")),
  MAE_no_RE     = mean(abs(bt$y - bt$pred_glm)),
  MAE_ward_RE   = mean(abs(bt$y - bt$pred_rs)),
  RMSE_ward_RE  = sqrt(mean((bt$y - bt$pred_rs)^2)),
  coverage_80   = mean(bt$y >= bt$lo80 & bt$y <= bt$hi80),
  citywide_err_pct = 100 * (sum(bt$pred_rs) - sum(bt$y)) / sum(bt$y)
)
cat("\nBacktest (ward level):\n"); print(backtest)
write_csv(backtest, here("output", "tables", "ward_backtest.csv"))
saveRDS(backtest, here("data", "ward_backtest.rds"))

# ---- Final fit on all data and 12-month forecast -----------------------------
m_rs <- glmmTMB(f_rs, family = nbinom2, data = ward_panel)
saveRDS(m_rs, here("output", "models", "ward_M5.rds"))

fc_months <- seq(last_month %m+% months(1), by = "month", length.out = 12)
newd <- expand_grid(ward = 1:50, month_start = fc_months) %>%
  left_join(ward_svm %>% select(ward, pop15, svm_z), by = "ward") %>%
  mutate(time = make_time(month_start),
         cal_month = factor(month(month_start, label = TRUE), ordered = FALSE,
                            levels = levels(ward_panel$cal_month)),
         log_pop = log(pop15), ward_f = factor(ward, levels = levels(ward_panel$ward_f)))
dr <- sim_draws(m_rs, newd)
ward_forecast <- newd %>%
  mutate(mean = predict(m_rs, newd, type = "response"),
         lo80 = apply(dr, 2, quantile, 0.10),
         hi80 = apply(dr, 2, quantile, 0.90)) %>%
  select(ward, month_start, mean, lo80, hi80)

# 12-month totals per ward with 80% ranges (sum each ward's draws over months)
ward_tot <- map_dfr(1:50, function(w) {
  tot <- rowSums(dr[, newd$ward == w, drop = FALSE])
  tibble(ward = w, next12_lo80 = unname(quantile(tot, 0.10)),
         next12_hi80 = unname(quantile(tot, 0.90)))
})

# Citywide forecast with intervals (sum the ward draws month by month)
city_fc <- map_dfr(seq_along(fc_months), function(k) {
  idx <- which(newd$month_start == fc_months[k])
  tot <- rowSums(dr[, idx])
  tibble(month_start = fc_months[k], mean = sum(ward_forecast$mean[idx]),
         lo80 = quantile(tot, 0.10), hi80 = quantile(tot, 0.90))
})
saveRDS(list(ward = ward_forecast, city = city_fc), here("data", "ward_forecast.rds"))
write_csv(ward_forecast, here("output", "tables", "ward_forecast.csv"))

# ---- Ward summary table for maps -----------------------------------------------
re  <- ranef(m_rs)$cond$ward_f
fe  <- fixef(m_rs)$cond
last12 <- ward_panel %>% filter(month_start > last_month %m-% months(12))
prev12 <- ward_panel %>% filter(month_start <= last_month %m-% months(12),
                                month_start >  last_month %m-% months(24))

resp <- req %>%
  filter(STATUS == "Completed", !is.na(CLOSED_DATE),
         as.Date(CREATED_DATE_PARSED) > last_month %m-% months(12)) %>%
  mutate(days = as.numeric(difftime(mdy_hms(CLOSED_DATE, tz = "UTC"),
                                    CREATED_DATE_PARSED, units = "days"))) %>%
  filter(days >= 0) %>%
  group_by(ward) %>%
  summarise(median_days_to_close = median(days),
            pct_closed_7d = 100 * mean(days <= 7), .groups = "drop")

ward_summary <- ward_svm %>%
  select(ward, pop15, svm) %>%
  left_join(last12 %>% group_by(ward) %>% summarise(last12 = sum(y)), by = "ward") %>%
  left_join(prev12 %>% group_by(ward) %>% summarise(prev12 = sum(y)), by = "ward") %>%
  left_join(ward_forecast %>% group_by(ward) %>% summarise(next12 = sum(mean)), by = "ward") %>%
  left_join(ward_tot, by = "ward") %>%
  left_join(resp, by = "ward") %>%
  mutate(
    rate_last12   = 1000 * last12 / pop15,
    rate_next12   = 1000 * next12 / pop15,
    pct_change_yoy = 100 * (last12 / prev12 - 1),
    trend_pct_yr  = 100 * (exp(fe["time"] + fe["time:svm_z"] *
                                 ward_svm$svm_z[match(ward, ward_svm$ward)] +
                                 re[as.character(ward), "time"]) - 1),
    trend_rank    = rank(-trend_pct_yr)
  )
saveRDS(ward_summary, here("data", "ward_summary.rds"))
write_csv(ward_summary, here("output", "tables", "ward_summary.csv"))
saveRDS(list(last_month = last_month, built = Sys.time()), here("data", "dashboard_meta.rds"))

cat("\nForecast window:", format(min(fc_months), "%b %Y"), "-", format(max(fc_months), "%b %Y"), "\n")
cat("Citywide next-12-month forecast:", scales::comma(round(sum(city_fc$mean))), "\n")
print(ward_summary %>% filter(ward %in% c(2, 43)) %>%
        select(ward, last12, next12, rate_last12, trend_pct_yr, trend_rank, median_days_to_close))

# ---- Hotspot grid: ~1,000 ft cells, last 12 months vs. the 12 months before ----
DLAT <- 0.0027; DLON <- 0.0036        # about 985 ft x 980 ft (~300 m) in Chicago,
# roughly 1.5 city blocks on a side
# Community-area names from the city's tract file (number -> name)
ca_names <- read_csv(here("data-raw", "Boundaries_-_Census_Tracts_-_2020_20261207.csv"),
                     col_select = c(COMMAREA, COMMUNITY_AREA), show_col_types = FALSE) %>%
  filter(!is.na(COMMAREA)) %>%
  distinct(COMMAREA, .keep_all = TRUE) %>%
  transmute(ca_name = recode(str_to_title(COMMUNITY_AREA),
                             "Ohare" = "O'Hare", "Mckinley Park" = "McKinley Park"),
            COMMUNITY_AREA = as.numeric(COMMAREA))

# Label each cell with the ward and community area holding most of its requests
cell_labels <- req %>%
  mutate(gy = floor(LATITUDE / DLAT), gx = floor(LONGITUDE / DLON)) %>%
  group_by(gx, gy) %>%
  summarise(ward_cell = as.integer(names(which.max(table(ward)))),
            ca_cell   = suppressWarnings(as.numeric(names(which.max(table(COMMUNITY_AREA))))),
            .groups = "drop") %>%
  left_join(ca_names, by = c("ca_cell" = "COMMUNITY_AREA"))

grid <- req %>%
  mutate(month_start = floor_date(as.Date(CREATED_DATE_PARSED), "month"),
         window = case_when(month_start >  last_month %m-% months(12) &
                              month_start <= last_month ~ "last12",
                            month_start >  last_month %m-% months(24) &
                              month_start <= last_month %m-% months(12) ~ "prev12")) %>%
  filter(!is.na(window)) %>%
  mutate(gy = floor(LATITUDE / DLAT), gx = floor(LONGITUDE / DLON)) %>%
  count(gx, gy, window) %>%
  pivot_wider(names_from = window, values_from = n, values_fill = 0) %>%
  mutate(lat1 = gy * DLAT, lat2 = lat1 + DLAT, lng1 = gx * DLON, lng2 = lng1 + DLON,
         change = last12 - prev12) %>%
  left_join(cell_labels, by = c("gx", "gy"))
saveRDS(grid, here("data", "hotspot_grid.rds"))
cat("Hotspot grid cells:", nrow(grid), "\n")