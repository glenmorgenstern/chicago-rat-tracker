# 12_tract_intervals.R
# EXPERIMENTAL: fixing the too-narrow ward-level forecast ranges of the tract
# space-time model from 11_tract_backtest.R (68% coverage of an 80% range).
#
# Three candidate fixes, tested on the same two 12-month test windows:
#   1. Random-effect uncertainty: draw each tract's level and trend from their
#      conditional distribution instead of holding them at their estimates.
#   2. Persistent shocks: replace independent community-area-month shocks with
#      an AR(1) process within each community area. Forecasts start from the
#      last estimated shock and simulate it forward, so a neighborhood running
#      above trend tends to stay above trend, and uncertainty fans out with
#      the horizon.
#   3. Empirical calibration: widen (or narrow) the simulated ward-level
#      distribution around its median by a factor chosen on the OTHER test
#      window (cross-calibration, so the coverage reported is out of sample).
#
# Usage: Rscript R/12_tract_intervals.R fit 1   (fit AR(1) model, origin 1; ~90s)
#        Rscript R/12_tract_intervals.R fit 2
#        Rscript R/12_tract_intervals.R score      (simulate + score all variants)
# Requires the cached T_spacetime_*.rds fits from 11_tract_backtest.R.
#
# Outputs: output/models/T_ar1_*.rds, output/tables/tract_interval_scores.csv

suppressPackageStartupMessages({
  library(tidyverse)
  library(lubridate)
  library(glmmTMB)
  library(here)
})
set.seed(35800)
N_DRAWS <- 1000

tp   <- readRDS(here("data", "tract_panel.rds"))
twc  <- readRDS(here("data", "tract_ward_counts.rds"))
meta <- readRDS(here("data", "tract_meta.rds"))
req  <- readRDS(here("data", "requests_ward.rds"))
mdir <- here("output", "models"); tdir <- here("output", "tables")

tp <- tp %>% mutate(tract    = factor(TRACT_FULL),
                    ca_month = factor(paste(ca, format(month_start, "%Y-%m"))),
                    month_f  = factor(format(month_start, "%Y-%m")))

f_fixed <- y ~ cal_month + time * svm_z + log_density_z + offset(log_pop)
f_ar1   <- y ~ cal_month + time * svm_z + log_density_z + offset(log_pop) +
  (1 + time | tract) + ar1(month_f + 0 | ca)

origin_window <- function(k) {
  test_end   <- meta$last_month %m-% months(12 * (k - 1))
  test_start <- test_end %m-% months(11)
  list(start = test_start, end = test_end, tag = format(test_start, "%Y%m"))
}

# ---- Mode: fit ------------------------------------------------------------------
args <- commandArgs(trailingOnly = TRUE)
if (length(args) && args[1] == "fit") {
  w  <- origin_window(as.integer(args[2]))
  f  <- file.path(mdir, paste0("T_ar1_", w$tag, ".rds"))
  tr <- tp %>% filter(month_start < w$start) %>% mutate(month_f = droplevels(month_f))
  t0 <- Sys.time()
  m  <- glmmTMB(f_ar1, family = nbinom2, data = tr)
  v  <- VarCorr(m)$cond$ca
  cat(sprintf("Fitted T_ar1_%s in %.0fs: shock SD %.3f, rho %.3f, NB theta %.2f\n", w$tag,
              as.numeric(Sys.time() - t0, units = "secs"), attr(v, "stddev")[1],
              attr(v, "correlation")[1, 2], sigma(m)))
  saveRDS(m, f)
  quit(save = "no")
}

# ---- Simulation -------------------------------------------------------------------
# shocks = "iid"  : fresh independent community-area-month shocks (11's model)
#          "ar1"  : AR(1) shocks simulated forward from the last estimated state
# re_unc = TRUE   : draw tract levels/trends from their conditional distribution
sim_tract <- function(m, newdata, shocks = c("iid", "ar1"), re_unc = FALSE, n = N_DRAWS) {
  shocks <- match.arg(shocks)
  X  <- model.matrix(f_fixed[-2], newdata)
  stopifnot(identical(colnames(X), names(fixef(m)$cond)))
  B  <- MASS::mvrnorm(n, fixef(m)$cond, vcov(m)$cond)
  eta <- B %*% t(X)

  # tract levels and trends
  rt  <- ranef(m, condVar = re_unc)$cond$tract
  idx <- match(as.character(newdata$tract), rownames(rt))
  if (!re_unc) {
    eta <- sweep(eta, 2, rt[idx, 1] + rt[idx, 2] * newdata$time, "+")
  } else {
    cv <- attr(rt, "condVar")                         # 2 x 2 x n_tracts
    # some glmmTMB versions return only the variances (off-diagonals NA):
    # treat the intercept-slope conditional covariance as 0 in that case
    cv[is.na(cv)] <- 0
    ut <- unique(idx)
    for (j in ut) {                                   # one draw set per tract
      u    <- MASS::mvrnorm(n, as.numeric(rt[j, ]), cv[, , j])
      cols <- which(idx == j)
      eta[, cols] <- eta[, cols] + u[, 1] + outer(u[, 2], newdata$time[cols])
    }
  }

  # community-area shocks
  ca_key <- as.character(newdata$ca)
  months <- sort(unique(newdata$month_start))
  h      <- match(newdata$month_start, months)        # forecast horizon 1..12
  cas    <- unique(ca_key)
  if (shocks == "iid") {
    sd_st <- attr(VarCorr(m)$cond$ca_month, "stddev")[1]
    S <- array(rnorm(n * length(cas) * length(months), 0, sd_st),
               dim = c(n, length(cas), length(months)))
  } else {
    v   <- VarCorr(m)$cond$ca
    sd  <- attr(v, "stddev")[1]; rho <- attr(v, "correlation")[1, 2]
    rc  <- ranef(m)$cond$ca                           # areas x training months
    s0  <- rc[cas, ncol(rc)]                          # last estimated shock
    S   <- array(0, dim = c(n, length(cas), length(months)))
    prev <- matrix(s0, n, length(cas), byrow = TRUE)
    for (t in seq_along(months)) {
      prev <- rho * prev + matrix(rnorm(n * length(cas), 0, sd * sqrt(1 - rho^2)), n)
      S[, , t] <- prev
    }
  }
  ci  <- match(ca_key, cas)
  for (t in seq_along(months)) {
    cols <- which(h == t)
    eta[, cols] <- eta[, cols] + S[, ci[cols], t]
  }
  eta <- sweep(eta, 2, newdata$log_pop, "+")
  matrix(rnbinom(length(eta), size = sigma(m), mu = exp(eta)), nrow = n)
}

score <- function(truth, draws) {
  med <- apply(draws, 2, median)
  lo  <- apply(draws, 2, quantile, 0.10); hi <- apply(draws, 2, quantile, 0.90)
  tibble(MAE = mean(abs(truth - med)), RMSE = sqrt(mean((truth - med)^2)),
         coverage_80 = mean(truth >= lo & truth <= hi), mean_width_80 = mean(hi - lo))
}
widen <- function(draws, c) {           # scale spread around the median
  med <- apply(draws, 2, median)
  sweep(sweep(draws, 2, med) * c, 2, med, "+")
}
coverage_at <- function(truth, draws, c) {
  d <- widen(draws, c)
  mean(truth >= apply(d, 2, quantile, 0.10) & truth <= apply(d, 2, quantile, 0.90))
}

# ---- Mode: score ---------------------------------------------------------------------
ward_truth <- req %>%
  mutate(month_start = floor_date(as.Date(CREATED_DATE_PARSED), "month")) %>%
  count(ward, month_start, name = "y")

variants <- tribble(
  ~variant,                        ~model,        ~shocks, ~re_unc,
  "iid shocks (11, as before)",    "T_spacetime", "iid",   FALSE,
  "iid shocks + RE uncertainty",   "T_spacetime", "iid",   TRUE,
  "AR(1) shocks",                  "T_ar1",       "ar1",   FALSE,
  "AR(1) shocks + RE uncertainty", "T_ar1",       "ar1",   TRUE
)

all_scores <- list(); ward_draws <- list()
for (k in 1:2) {
  w  <- origin_window(k)
  te <- tp %>% filter(month_start >= w$start, month_start <= w$end) %>%
    arrange(month_start, tract)
  te_w <- expand_grid(month_start = sort(unique(te$month_start)), ward = 1:50) %>%
    left_join(ward_truth, by = c("ward", "month_start")) %>% mutate(y = replace_na(y, 0L))
  alloc <- twc %>% filter(month_start < w$start) %>%
    group_by(TRACT_FULL, ward) %>% summarise(n = sum(n), .groups = "drop") %>%
    group_by(TRACT_FULL) %>% mutate(share = n / sum(n)) %>% ungroup()
  A <- matrix(0, nrow(te), nrow(te_w))
  key_w <- setNames(seq_len(nrow(te_w)), paste(te_w$ward, te_w$month_start))
  al <- te %>% mutate(row = row_number()) %>% select(row, TRACT_FULL, month_start) %>%
    inner_join(alloc, by = "TRACT_FULL", relationship = "many-to-many") %>%
    mutate(col = key_w[paste(ward, month_start)])
  A[cbind(al$row, al$col)] <- al$share

  for (i in seq_len(nrow(variants))) {
    v <- variants[i, ]
    m <- readRDS(file.path(mdir, paste0(v$model, "_", w$tag, ".rds")))
    t0 <- Sys.time()
    dr <- sim_tract(m, te, shocks = v$shocks, re_unc = v$re_unc)
    dw <- dr %*% A
    ward_draws[[paste(k, v$variant)]] <- list(truth = te_w$y, draws = dw)
    all_scores[[paste(k, v$variant)]] <- bind_rows(
      score(te$y, dr) %>% mutate(level = "tract-month"),
      score(te_w$y, dw) %>% mutate(level = "ward-month")) %>%
      mutate(window = paste(format(w$start, "%b %Y"), "-", format(w$end, "%b %Y")),
             variant = v$variant, .before = 1)
    cat(sprintf("  window %d, %-32s done in %.0fs\n", k, v$variant,
                as.numeric(Sys.time() - t0, units = "secs")))
  }
}
scores <- bind_rows(all_scores)

# ---- Cross-calibration (fix 3) -----------------------------------------------------------
# For each variant: pick the widening factor that gives 80% ward coverage on one
# window, apply it to the other window, report the out-of-sample coverage.
cal <- map_dfr(variants$variant, function(vn) {
  map_dfr(1:2, function(k) {
    other <- ward_draws[[paste(3 - k, vn)]]; this <- ward_draws[[paste(k, vn)]]
    c_hat <- uniroot(function(c) coverage_at(other$truth, other$draws, c) - 0.80,
                     c(0.3, 4), extendInt = "yes", tol = 0.01)$root
    s <- score(this$truth, widen(this$draws, c_hat))
    tibble(variant = vn, window = scores$window[scores$variant == vn][2 * k - 1],
           widen_factor = c_hat, calibrated_coverage_80 = s$coverage_80,
           calibrated_width_80 = s$mean_width_80)
  })
})

out <- scores %>% filter(level == "ward-month") %>%
  left_join(cal, by = c("variant", "window"))
write_csv(scores, file.path(tdir, "tract_interval_scores_all.csv"))
write_csv(out, file.path(tdir, "tract_interval_scores.csv"))
print(out %>% select(-level) %>% mutate(across(where(is.numeric), ~ round(.x, 3))),
      n = Inf, width = 200)
cat("\nTract-month coverage:\n")
print(scores %>% filter(level == "tract-month") %>% select(window, variant, coverage_80, mean_width_80),
      n = Inf)
