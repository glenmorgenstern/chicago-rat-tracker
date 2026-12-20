# 11_tract_backtest.R
# EXPERIMENTAL: do tract-level models, with and without spatial structure,
# forecast WARD totals better than the current ward-level dashboard model?
#
# Tract models (negative binomial GAMs via mgcv::bam; all include month
# effects, time x SVM, log population density, and offset(log pop 15+)):
#   T_iid     tract random intercepts + random slopes on time (independent)
#   T_nested  + community-area random intercepts + slopes (tracts in areas)
#   T_spatial + spatially structured intercepts AND slopes: an intrinsic CAR /
#             Markov random field over queen neighbors (BYM-style: iid + spatial)
# Ward benchmarks:
#   W_dashboard  the model behind the dashboard (glmmTMB, correlated ward
#                intercept + slope; intervals = NB noise + fixed-effect
#                uncertainty only, exactly as on the dashboard)
#   W_gam        the same ward structure in mgcv, so its intervals include
#                random-effect uncertainty like the tract models (fair comparison)
#
# Rolling origin: two non-overlapping 12-month test windows. For each, fit on
# everything before the window, forecast all 12 months, and score at the ward
# level. Tract forecasts are allocated to wards by each tract's share of
# training-period requests in each ward, summing simulated draws (not means)
# so ward intervals are coherent.
#
# Spatial diagnostics (Moran's I, queen weights):
#   - in the iid model's tract random intercepts and slopes (is there spatial
#     structure the iid model ignores?)
#   - in each model's tract-level forecast errors over the test window
#     (does leftover spatial clustering remain?)
#   - month-by-month in training Pearson residuals (transient spatial
#     clustering, e.g. outbreaks spreading between neighbors)
#
# Usage: Rscript R/11_tract_backtest.R [origin_index]   (1, 2, or omitted = all)
# Fits are cached in output/models/; delete them to refit.
#
# Inputs : data/tract_panel.rds, data/tract_nb.rds, data/tract_ward_counts.rds,
#          data/tract_meta.rds, data/requests_ward.rds, data/ward_svm.rds
# Outputs: output/tables/tract_backtest_*.csv, output/figures/tract_*.png

suppressPackageStartupMessages({
  library(tidyverse)
  library(lubridate)
  library(mgcv)
  library(glmmTMB)
  library(spdep)
  library(here)
})
set.seed(35800)
N_DRAWS <- 1000

tp   <- readRDS(here("data", "tract_panel.rds"))
nb   <- readRDS(here("data", "tract_nb.rds"))
twc  <- readRDS(here("data", "tract_ward_counts.rds"))
meta <- readRDS(here("data", "tract_meta.rds"))
req  <- readRDS(here("data", "requests_ward.rds"))
wsvm <- readRDS(here("data", "ward_svm.rds"))
mdir <- here("output", "models"); tdir <- here("output", "tables")
fig  <- function(n) here("output", "figures", n)

ids <- attr(nb, "region.id"); names(nb) <- ids
lw  <- nb2listw(nb, style = "W")
tp <- tp %>% mutate(
  tract    = factor(TRACT_FULL, levels = ids),
  tract_t  = tract,          # separate copies so each smooth has its own name
  tract_s  = tract,
  tract_st = tract,
  ca_t     = ca,
  ca_month = factor(paste(ca, format(month_start, "%Y-%m"))))

# ---- Ward panel (benchmarks and truth) ----------------------------------------
make_time <- function(m) (interval(meta$START, m) %/% months(1) + 1 - meta$T0) / 12
ward_panel <- req %>%
  mutate(month_start = floor_date(as.Date(CREATED_DATE_PARSED), "month")) %>%
  filter(month_start >= meta$START, month_start <= meta$last_month) %>%
  count(ward, month_start, name = "y") %>%
  complete(ward = 1:50, month_start = seq(meta$START, meta$last_month, by = "month"),
           fill = list(y = 0L)) %>%
  left_join(wsvm %>% select(ward, pop15, svm_z), by = "ward") %>%
  mutate(time = make_time(month_start),
         cal_month = factor(month(month_start, label = TRUE), ordered = FALSE),
         log_pop = log(pop15), ward_f = factor(ward), ward_t = ward_f)

fit_or_load <- function(name, expr) {
  f <- file.path(mdir, paste0(name, ".rds"))
  if (file.exists(f)) return(readRDS(f))
  t0 <- Sys.time(); m <- eval.parent(substitute(expr))
  cat(sprintf("    fitted %s in %.0fs\n", name, as.numeric(Sys.time() - t0, units = "secs")))
  saveRDS(m, f); m
}

# ---- Model formulas -------------------------------------------------------------
fixed <- "y ~ cal_month + time * svm_z + log_density_z + offset(log_pop)"
K_MRF <- 200   # reduced-rank MRF basis; increase if compute allows
f_tract <- list(
  T_iid = paste(fixed, "+ s(tract, bs = 're') + s(tract_t, time, bs = 're')"),
  T_nested = paste(fixed, "+ s(tract, bs = 're') + s(tract_t, time, bs = 're')",
                   "+ s(ca, bs = 're') + s(ca_t, time, bs = 're')"),
  T_spatial = paste(fixed, "+ s(tract, bs = 're') + s(tract_t, time, bs = 're')",
                    "+ s(tract_s, bs = 'mrf', xt = list(nb = nb), k = K_MRF)",
                    "+ s(tract_st, by = time, bs = 'mrf', xt = list(nb = nb), k = K_MRF)")
)
# Space-time interaction: a shock shared by all tracts in a community area in
# a given month (Knorr-Held type I at the community-area level). Unknown for
# future months, so forecasts draw fresh shocks from its estimated variance.
# Fit with glmmTMB: mgcv was too slow with ~3,700 area-month levels.
f_spacetime <- y ~ cal_month + time * svm_z + log_density_z + offset(log_pop) +
  (1 + time | tract) + (1 | ca_month)
f_wgam <- y ~ cal_month + time * svm_z + offset(log_pop) +
  s(ward_f, bs = "re") + s(ward_t, time, bs = "re")
f_wtmb <- y ~ time * svm_z + cal_month + offset(log_pop) + (1 + time | ward_f)

# ---- Simulation helpers -----------------------------------------------------------
# mgcv: posterior draws of all coefficients (fixed + random, Bayesian Vp),
# then NB sampling noise. Returns draws x rows matrix.
sim_gam <- function(m, newdata, n = N_DRAWS) {
  Xp   <- predict(m, newdata, type = "lpmatrix")
  off  <- attr(Xp, "model.offset"); if (is.null(off)) off <- newdata$log_pop
  B    <- MASS::mvrnorm(n, coef(m), vcov(m, unconditional = FALSE))
  eta  <- sweep(B %*% t(Xp), 2, off, "+")
  matrix(rnbinom(length(eta), size = m$family$getTheta(TRUE), mu = exp(eta)), nrow = n)
}
# glmmTMB space-time tract model: fixed-effect draws + tract BLUPs + FRESH
# community-area-month shocks (shared by all tracts in an area that month)
sim_spacetime <- function(m, newdata, n = N_DRAWS) {
  X    <- model.matrix(lme4::nobars(f_spacetime)[-2], newdata)
  stopifnot(identical(colnames(X), names(fixef(m)$cond)))
  B    <- MASS::mvrnorm(n, fixef(m)$cond, vcov(m)$cond)
  re   <- ranef(m)$cond$tract[as.character(newdata$tract), , drop = FALSE]
  eta  <- sweep(B %*% t(X), 2, re[, 1] + re[, 2] * newdata$time + newdata$log_pop, "+")
  sd_st <- attr(VarCorr(m)$cond$ca_month, "stddev")[1]
  key  <- paste(newdata$ca, newdata$month_start); ukey <- unique(key)
  eta  <- eta + matrix(rnorm(n * length(ukey), 0, sd_st), nrow = n)[, match(key, ukey)]
  matrix(rnbinom(length(eta), size = sigma(m), mu = exp(eta)), nrow = n)
}
# glmmTMB ward model, as on the dashboard (random effects held at BLUPs)
sim_tmb <- function(m, newdata, n = N_DRAWS) {
  X    <- model.matrix(lme4::nobars(f_wtmb)[-2], newdata)
  B    <- MASS::mvrnorm(n, fixef(m)$cond, vcov(m)$cond)
  re   <- ranef(m)$cond$ward_f[as.character(newdata$ward_f), , drop = FALSE]
  eta  <- sweep(B %*% t(X), 2, re[, 1] + re[, 2] * newdata$time + newdata$log_pop, "+")
  matrix(rnbinom(length(eta), size = sigma(m), mu = exp(eta)), nrow = n)
}

score <- function(truth, draws, label, level) {
  pm <- apply(draws, 2, median)     # point forecast = predictive median
  lo <- apply(draws, 2, quantile, 0.10); hi <- apply(draws, 2, quantile, 0.90)
  tibble(model = label, level = level,
         MAE = mean(abs(truth - pm)), RMSE = sqrt(mean((truth - pm)^2)),
         coverage_80 = mean(truth >= lo & truth <= hi),
         mean_width_80 = mean(hi - lo),
         total_err_pct = 100 * (sum(colMeans(draws)) - sum(truth)) / sum(truth))
}

moran <- function(x) {
  mt <- moran.test(x, lw, zero.policy = TRUE)
  c(I = unname(mt$estimate[1]), p = mt$p.value)
}

# ---- One rolling origin ------------------------------------------------------------
run_origin <- function(k) {
  test_end   <- meta$last_month %m-% months(12 * (k - 1))
  test_start <- test_end %m-% months(11)
  tag <- format(test_start, "%Y%m")
  cat(sprintf("\n== Origin %d: train < %s, test %s - %s ==\n", k,
              format(test_start, "%b %Y"), format(test_start, "%b %Y"), format(test_end, "%b %Y")))

  tr_t <- filter(tp, month_start < test_start)
  te_t <- filter(tp, month_start >= test_start, month_start <= test_end)
  tr_w <- filter(ward_panel, month_start < test_start)
  te_w <- filter(ward_panel, month_start >= test_start, month_start <= test_end) %>%
    arrange(month_start, ward)

  # Allocation: share of each tract's training requests falling in each ward
  alloc <- twc %>% filter(month_start < test_start) %>%
    group_by(TRACT_FULL, ward) %>% summarise(n = sum(n), .groups = "drop") %>%
    group_by(TRACT_FULL) %>% mutate(share = n / sum(n)) %>% ungroup()
  # tracts with no training requests: put them in the ward holding most of them later
  missing <- setdiff(ids, as.character(alloc$TRACT_FULL))
  if (length(missing)) {
    extra <- twc %>% filter(as.character(TRACT_FULL) %in% missing) %>%
      count(TRACT_FULL, ward, wt = n) %>% group_by(TRACT_FULL) %>%
      slice_max(n, n = 1, with_ties = FALSE) %>% mutate(share = 1) %>% ungroup()
    alloc <- bind_rows(alloc, extra)
  }
  # Sparse-ish allocation matrix: (tract-month rows of te_t) -> (ward-month rows of te_w)
  te_t <- te_t %>% arrange(month_start, tract)
  A <- matrix(0, nrow(te_t), nrow(te_w))
  wm_index <- setNames(seq_len(nrow(te_w)), paste(te_w$ward, te_w$month_start))
  al <- te_t %>% mutate(row = row_number()) %>%
    select(row, TRACT_FULL, month_start) %>%
    inner_join(alloc %>% select(TRACT_FULL, ward, share), by = "TRACT_FULL",
               relationship = "many-to-many") %>%
    mutate(col = wm_index[paste(ward, month_start)])
  A[cbind(al$row, al$col)] <- al$share

  res <- list(); errs <- list()
  for (nm in c(names(f_tract), "T_spacetime")) {
    # cache each model's scored results so long runs can resume in pieces
    cache <- file.path(mdir, paste0("scores_", nm, "_", tag, ".rds"))
    if (file.exists(cache)) {
      cc <- readRDS(cache); res <- c(res, cc$res); errs[[nm]] <- cc$err; next
    }
    res_nm <- list()
    if (nm == "T_spacetime") {
      m  <- fit_or_load(paste0(nm, "_", tag),
                        glmmTMB(f_spacetime, family = nbinom2, data = tr_t))
      dr <- sim_spacetime(m, te_t)
    } else {
      m  <- fit_or_load(paste0(nm, "_", tag),
                        bam(as.formula(f_tract[[nm]]), family = nb(), data = tr_t,
                            discrete = TRUE, method = "fREML"))
      dr <- sim_gam(m, te_t)
    }
    res_nm[[paste(nm, "tract")]] <- score(te_t$y, dr, nm, "tract-month")
    res_nm[[paste(nm, "ward")]]  <- score(te_w$y, dr %*% A, nm, "ward-month")
    # spatial clustering of forecast errors (tract totals over the window)
    e <- tibble(tract = te_t$tract, err = te_t$y - colMeans(dr)) %>%
      group_by(tract) %>% summarise(err = sum(err)) %>%
      right_join(tibble(tract = factor(ids, levels = ids)), by = "tract") %>%
      mutate(err = replace_na(err, 0)) %>% arrange(tract)
    errs[[nm]] <- c(model = nm, moran(e$err))
    if (k == 1 && nm %in% c("T_iid", "T_spacetime")) {
      rr <- tibble(tract = tr_t$tract, month_start = tr_t$month_start,
                   r = residuals(m, type = "pearson"))
      mm <- rr %>% group_by(month_start) %>% group_modify(function(g, ...) {
        g <- g %>% arrange(tract); x <- moran(g$r)
        tibble(I = x["I"], p = x["p"]) }) %>% ungroup()
      cat(sprintf("  %s training residuals, month by month: mean Moran's I %.3f; %d of %d months p < 0.05\n",
                  nm, mean(mm$I), sum(mm$p < 0.05), nrow(mm)))
      write_csv(mm, file.path(tdir, paste0("tract_monthly_moran_", nm, ".csv")))
    }
    if (nm == "T_iid" && k == 1) {
      re_int <- coef(m)[grep("^s\\(tract\\)", names(coef(m)))]
      re_slp <- coef(m)[grep("^s\\(time,tract_t\\)", names(coef(m)))]
      cat("  Moran's I of iid tract intercepts:",
          paste(round(moran(re_int), 4), collapse = ", p = "), "\n")
      cat("  Moran's I of iid tract slopes:    ",
          paste(round(moran(re_slp), 4), collapse = ", p = "), "\n")
      saveRDS(list(intercepts = moran(re_int), slopes = moran(re_slp)),
              here("data", "tract_iid_re_moran.rds"))
    }
    saveRDS(list(res = res_nm, err = errs[[nm]]), cache)
    res <- c(res, res_nm)
    rm(m, dr); gc(verbose = FALSE)
  }
  wg <- fit_or_load(paste0("W_gam_", tag),
                    bam(f_wgam, family = nb(), data = tr_w, discrete = TRUE, method = "fREML"))
  res[["W_gam"]] <- score(te_w$y, sim_gam(wg, te_w), "W_gam", "ward-month")
  wt <- fit_or_load(paste0("W_dashboard_", tag),
                    glmmTMB(f_wtmb, family = nbinom2, data = tr_w))
  res[["W_dashboard"]] <- score(te_w$y, sim_tmb(wt, te_w), "W_dashboard", "ward-month")

  list(scores = bind_rows(res) %>% mutate(test_window = paste(format(test_start, "%b %Y"), "-",
                                                              format(test_end, "%b %Y")),
                                          .before = 1),
       moran_err = bind_rows(lapply(errs, function(x) as_tibble(as.list(x)))) %>%
         mutate(test_window = format(test_start, "%b %Y"), .before = 1))
}

args <- commandArgs(trailingOnly = TRUE)
origins <- if (length(args)) as.integer(args) else 1:2
for (k in origins) {
  out <- run_origin(k)
  tag <- k
  write_csv(out$scores, file.path(tdir, sprintf("tract_backtest_scores_origin%d.csv", k)))
  write_csv(out$moran_err, file.path(tdir, sprintf("tract_backtest_moran_origin%d.csv", k)))
  print(out$scores %>% mutate(across(where(is.numeric), ~ round(.x, 3))), n = Inf, width = 200)
  print(out$moran_err)
}
