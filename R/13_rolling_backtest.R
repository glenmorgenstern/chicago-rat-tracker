# 13_rolling_backtest.R
# EXPERIMENTAL: rolling-origin backtest of the tract space-time models against
# the dashboard ward model. A new 12-month forecast starts every 3 months; each
# model is refit on all data before the forecast start.
#
# Models:  W_dashboard   ward model behind the dashboard
#          T_iid         tract model, independent community-area-month shocks
#          T_ar1         tract model, AR(1) community-area shocks, + tract RE
#                        uncertainty in the simulation (best candidate from 12)
# Scored at the ward-month level, overall and by forecast horizon. For each
# origin we also compute a FORWARD calibration: widen/narrow the ranges by the
# factor that would have given 80% coverage on the earlier origins whose test
# windows had fully finished by then (what you could actually do in production).
#
# Usage: Rscript R/13_rolling_backtest.R fit            (fits whatever is missing,
#                                                       stops cleanly after ~4 min)
#        Rscript R/13_rolling_backtest.R score          (simulates + scores origins
#                                                       not yet scored)
#        Rscript R/13_rolling_backtest.R summarize
# Run each mode repeatedly until it reports nothing left to do.
# Outputs: output/models/roll_*.rds, output/tables/rolling_*.csv, output/figures/rolling_*.png

source(here::here("R", "tract_helpers.R"))
set.seed(35800)
mdir <- here("output", "models"); tdir <- here("output", "tables")
meta <- readRDS(here("data", "tract_meta.rds"))
twc  <- readRDS(here("data", "tract_ward_counts.rds"))

# Forecast starts: every 3 months, latest one whose 12-month window is complete,
# going back 2.5 years (7 origins)
last_start <- meta$last_month %m-% months(11)
starts <- rev(seq(last_start, by = "-3 months", length.out = 7))
tag_of <- function(d) format(d, "%Y%m")

mode <- commandArgs(trailingOnly = TRUE)[1]
if (is.na(mode)) mode <- "summarize"
budget_end <- Sys.time() + 230   # stop launching new work after ~4 minutes

# ---- fit ----------------------------------------------------------------------------
if (mode == "fit") {
  tp <- load_tract_panel(); wp <- load_ward_panel(meta)
  todo <- 0
  for (s in as.list(starts)) {
    for (nm in c("W_dashboard", "T_iid", "T_ar1")) {
      f <- file.path(mdir, sprintf("roll_%s_%s.rds", nm, tag_of(s)))
      if (file.exists(f)) next
      todo <- todo + 1
      if (Sys.time() > budget_end) next
      t0 <- Sys.time()
      m <- switch(nm,
        W_dashboard = glmmTMB(f_ward, family = nbinom2, data = filter(wp, month_start < s)),
        T_iid = glmmTMB(f_iid, family = nbinom2, data = filter(tp, month_start < s)),
        T_ar1 = glmmTMB(f_ar1, family = nbinom2,
                        data = filter(tp, month_start < s) %>% mutate(month_f = droplevels(month_f))))
      saveRDS(m, f); todo <- todo - 1
      cat(sprintf("fitted %s %s in %.0fs\n", nm, tag_of(s), as.numeric(Sys.time() - t0, units = "secs")))
    }
  }
  cat("fits remaining:", todo, "\n")
}

# ---- score ----------------------------------------------------------------------------
if (mode == "score") {
  tp <- load_tract_panel(); wp <- load_ward_panel(meta)
  left <- 0
  for (s in as.list(starts)) {
    f <- file.path(mdir, sprintf("roll_scores_%s.rds", tag_of(s)))
    if (file.exists(f)) next
    left <- left + 1
    if (Sys.time() > budget_end) next
    e  <- s %m+% months(11)
    te <- tp %>% filter(month_start >= s, month_start <= e) %>% arrange(month_start, tract)
    te_w <- wp %>% filter(month_start >= s, month_start <= e) %>% arrange(month_start, ward)
    A  <- allocation_matrix(te, te_w, twc, s)
    base <- te_w %>% transmute(origin = s, ward, month_start, y,
                               horizon = interval(s, month_start) %/% months(1) + 1)
    out <- list()
    m <- readRDS(file.path(mdir, sprintf("roll_W_dashboard_%s.rds", tag_of(s))))
    out$W_dashboard <- bind_cols(base, draw_summary(sim_ward(m, te_w))) %>% mutate(model = "W_dashboard")
    m <- readRDS(file.path(mdir, sprintf("roll_T_iid_%s.rds", tag_of(s))))
    out$T_iid <- bind_cols(base, draw_summary(sim_tract(m, te, "iid") %*% A)) %>% mutate(model = "T_iid")
    m <- readRDS(file.path(mdir, sprintf("roll_T_ar1_%s.rds", tag_of(s))))
    out$T_ar1 <- bind_cols(base, draw_summary(sim_tract(m, te, "ar1", re_unc = TRUE) %*% A)) %>%
      mutate(model = "T_ar1")
    v <- VarCorr(m)$cond$ca
    pars <- tibble(origin = s, ar1_sd = attr(v, "stddev")[1], ar1_rho = attr(v, "correlation")[1, 2])
    saveRDS(list(pred = bind_rows(out), pars = pars), f); left <- left - 1
    cat("scored origin", tag_of(s), "\n")
  }
  cat("origins remaining:", left, "\n")
}

# ---- summarize -------------------------------------------------------------------------
if (mode == "summarize") {
  res  <- map(as.list(starts), ~ readRDS(file.path(mdir, sprintf("roll_scores_%s.rds", tag_of(.x)))))
  pred <- map_dfr(res, "pred"); pars <- map_dfr(res, "pars")

  # Forward calibration on the LOG scale of the predictive range: width factor c
  # that gives 80% coverage on origins whose windows ended before this origin.
  cover_c <- function(d, c) {
    lo <- d$med - c * (d$med - d$lo); hi <- d$med + c * (d$hi - d$med)
    mean(d$y >= lo & d$y <= hi)
  }
  cal <- pred %>% group_by(model, origin) %>% group_modify(function(d, key) {
    prior <- pred %>% filter(model == key$model, origin %m+% months(11) < key$origin)
    if (nrow(prior) == 0) return(tibble(c = NA_real_))
    c <- uniroot(function(c) cover_c(prior, c) - 0.80, c(0.2, 5), extendInt = "yes")$root
    tibble(c = c)
  }) %>% ungroup()
  pred <- pred %>% left_join(cal, by = c("model", "origin")) %>%
    mutate(lo_cal = med - c * (med - lo), hi_cal = med + c * (hi - med))

  by_origin <- pred %>% group_by(model, origin) %>%
    summarise(MAE = mean(abs(y - med)), RMSE = sqrt(mean((y - med)^2)),
              coverage_80 = mean(y >= lo & y <= hi), width_80 = mean(hi - lo),
              cal_factor = first(c),
              cal_coverage_80 = mean(y >= lo_cal & y <= hi_cal),
              cal_width_80 = mean(hi_cal - lo_cal),
              citywide_err_pct = 100 * (sum(mean) - sum(y)) / sum(y), .groups = "drop") %>%
    left_join(pars %>% mutate(model = "T_ar1"), by = c("model", "origin"))
  overall <- by_origin %>% group_by(model) %>%
    summarise(origins = n(), MAE = mean(MAE), RMSE = mean(RMSE),
              coverage_min = min(coverage_80), coverage_max = max(coverage_80),
              coverage_80 = mean(coverage_80), width_80 = mean(width_80),
              cal_coverage_80 = mean(cal_coverage_80, na.rm = TRUE),
              cal_width_80 = mean(cal_width_80, na.rm = TRUE),
              wins_MAE = NA, .groups = "drop")
  # head-to-head: in how many origins does each model beat the dashboard on MAE?
  h2h <- by_origin %>% select(model, origin, MAE) %>%
    pivot_wider(names_from = model, values_from = MAE)
  overall$wins_MAE <- c(W_dashboard = NA,
                        T_iid = sum(h2h$T_iid < h2h$W_dashboard),
                        T_ar1 = sum(h2h$T_ar1 < h2h$W_dashboard))[overall$model]
  by_h <- pred %>% mutate(h_band = cut(horizon, c(0, 3, 6, 9, 12),
                                       labels = c("1-3", "4-6", "7-9", "10-12"))) %>%
    group_by(model, h_band) %>%
    summarise(MAE = mean(abs(y - med)), coverage_80 = mean(y >= lo & y <= hi),
              width_80 = mean(hi - lo), .groups = "drop")

  # Calibration factor for the production tract forecasts (R/14): the factor
  # that gives 80% ward-month coverage over ALL completed backtest forecasts
  # of the iid-shock tract model. Re-run this script occasionally to refresh it.
  d_iid <- pred %>% filter(model == "T_iid")
  c_all <- uniroot(function(c) cover_c(d_iid, c) - 0.80, c(0.2, 5), extendInt = "yes")$root
  write_csv(tibble(model = "T_iid", widen_factor = c_all, n_forecasts = n_distinct(d_iid$origin),
                   computed = Sys.Date()),
            file.path(tdir, "tract_calibration.csv"))
  cat(sprintf("Calibration factor for production tract forecasts: %.3f\n", c_all))

  write_csv(by_origin, file.path(tdir, "rolling_by_origin.csv"))
  write_csv(overall, file.path(tdir, "rolling_overall.csv"))
  write_csv(by_h, file.path(tdir, "rolling_by_horizon.csv"))
  r3 <- function(x) mutate(x, across(where(is.numeric), ~ round(.x, 3)))
  print(r3(overall), width = 200); print(r3(by_origin), n = Inf, width = 200); print(r3(by_h), n = Inf)

  p <- by_origin %>% ggplot(aes(origin, coverage_80, color = model)) +
    geom_hline(yintercept = 0.8, linetype = "dashed") + geom_line() + geom_point() +
    scale_y_continuous(labels = scales::percent, limits = c(0.4, 1)) +
    labs(x = "Forecast start", y = "Ward-month coverage of 80% range", color = NULL,
         title = "Rolling backtest: interval coverage by forecast start") + theme_minimal()
  ggsave(here("output", "figures", "rolling_coverage.png"), p, width = 7, height = 4, dpi = 200, bg = "white")
  p2 <- by_origin %>% ggplot(aes(origin, MAE, color = model)) + geom_line() + geom_point() +
    labs(x = "Forecast start", y = "Ward-month MAE (requests)", color = NULL,
         title = "Rolling backtest: forecast error by forecast start") + theme_minimal()
  ggsave(here("output", "figures", "rolling_mae.png"), p2, width = 7, height = 4, dpi = 200, bg = "white")
}
