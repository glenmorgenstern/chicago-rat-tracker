# tract_helpers.R -- shared functions for the experimental tract scripts (13+).
# Sourced, not run on its own.

suppressPackageStartupMessages({
  library(tidyverse); library(lubridate); library(glmmTMB); library(here)
})

f_fixed_tract <- y ~ cal_month + time * svm_z + log_density_z + offset(log_pop)
f_iid   <- update(f_fixed_tract, . ~ . + (1 + time | tract) + (1 | ca_month))
f_ar1   <- update(f_fixed_tract, . ~ . + (1 + time | tract) + ar1(month_f + 0 | ca))
f_ward  <- y ~ time * svm_z + cal_month + offset(log_pop) + (1 + time | ward_f)

load_tract_panel <- function() {
  readRDS(here("data", "tract_panel.rds")) %>%
    mutate(tract    = factor(TRACT_FULL),
           ca_month = factor(paste(ca, format(month_start, "%Y-%m"))),
           month_f  = factor(format(month_start, "%Y-%m")))
}

load_ward_panel <- function(meta) {
  req  <- readRDS(here("data", "requests_ward.rds"))
  wsvm <- readRDS(here("data", "ward_svm.rds"))
  make_time <- function(m) (interval(meta$START, m) %/% months(1) + 1 - meta$T0) / 12
  req %>%
    mutate(month_start = floor_date(as.Date(CREATED_DATE_PARSED), "month")) %>%
    filter(month_start >= meta$START, month_start <= meta$last_month) %>%
    count(ward, month_start, name = "y") %>%
    complete(ward = 1:50, month_start = seq(meta$START, meta$last_month, by = "month"),
             fill = list(y = 0L)) %>%
    left_join(wsvm %>% select(ward, pop15, svm_z), by = "ward") %>%
    mutate(time = make_time(month_start),
           cal_month = factor(month(month_start, label = TRUE), ordered = FALSE),
           log_pop = log(pop15), ward_f = factor(ward))
}

# Tract-month rows (te, sorted by month then tract) -> ward-month rows (te_w)
allocation_matrix <- function(te, te_w, twc, train_end) {
  alloc <- twc %>% filter(month_start < train_end) %>%
    group_by(TRACT_FULL, ward) %>% summarise(n = sum(n), .groups = "drop") %>%
    group_by(TRACT_FULL) %>% mutate(share = n / sum(n)) %>% ungroup()
  A <- matrix(0, nrow(te), nrow(te_w))
  key_w <- setNames(seq_len(nrow(te_w)), paste(te_w$ward, te_w$month_start))
  al <- te %>% mutate(row = row_number()) %>% select(row, TRACT_FULL, month_start) %>%
    inner_join(alloc, by = "TRACT_FULL", relationship = "many-to-many") %>%
    mutate(col = key_w[paste(ward, month_start)])
  A[cbind(al$row, al$col)] <- al$share
  A
}

# Tract simulation. shocks: "iid" (fresh area-month shocks) or "ar1" (simulated
# forward from the last estimated shock). re_unc: draw tract levels/trends.
sim_tract <- function(m, newdata, shocks = c("iid", "ar1"), re_unc = FALSE, n = 1000) {
  shocks <- match.arg(shocks)
  X <- model.matrix(f_fixed_tract[-2], newdata)
  stopifnot(identical(colnames(X), names(fixef(m)$cond)))
  eta <- MASS::mvrnorm(n, fixef(m)$cond, vcov(m)$cond) %*% t(X)
  rt  <- ranef(m, condVar = re_unc)$cond$tract
  idx <- match(as.character(newdata$tract), rownames(rt))
  if (!re_unc) {
    eta <- sweep(eta, 2, rt[idx, 1] + rt[idx, 2] * newdata$time, "+")
  } else {
    cv <- attr(rt, "condVar"); cv[is.na(cv)] <- 0
    for (j in unique(idx)) {
      u <- MASS::mvrnorm(n, as.numeric(rt[j, ]), cv[, , j]); cols <- which(idx == j)
      eta[, cols] <- eta[, cols] + u[, 1] + outer(u[, 2], newdata$time[cols])
    }
  }
  months <- sort(unique(newdata$month_start)); h <- match(newdata$month_start, months)
  cas <- unique(as.character(newdata$ca)); ci <- match(as.character(newdata$ca), cas)
  S <- array(0, dim = c(n, length(cas), length(months)))
  if (shocks == "iid") {
    sd_st <- attr(VarCorr(m)$cond$ca_month, "stddev")[1]
    S[] <- rnorm(length(S), 0, sd_st)
  } else {
    v <- VarCorr(m)$cond$ca; sd <- attr(v, "stddev")[1]; rho <- attr(v, "correlation")[1, 2]
    rc <- ranef(m, condVar = re_unc)$cond$ca
    prev <- matrix(rc[cas, ncol(rc)], n, length(cas), byrow = TRUE)
    if (re_unc) {
      # the latest shock is itself estimated: start each draw from its
      # conditional distribution (this matters most at short horizons)
      cv <- attr(rc, "condVar"); last <- ncol(rc)
      sd0 <- sqrt(cv[last, last, match(cas, rownames(rc))])
      prev <- prev + matrix(rnorm(n * length(cas)), n) %*% diag(sd0, length(cas))
    }
    for (t in seq_along(months)) {
      prev <- rho * prev + matrix(rnorm(n * length(cas), 0, sd * sqrt(1 - rho^2)), n)
      S[, , t] <- prev
    }
  }
  for (t in seq_along(months)) { cols <- which(h == t); eta[, cols] <- eta[, cols] + S[, ci[cols], t] }
  eta <- sweep(eta, 2, newdata$log_pop, "+")
  matrix(rnbinom(length(eta), size = sigma(m), mu = exp(eta)), nrow = n)
}

# Dashboard ward model simulation (as on the dashboard)
sim_ward <- function(m, newdata, n = 1000) {
  X  <- model.matrix(lme4::nobars(f_ward)[-2], newdata)
  B  <- MASS::mvrnorm(n, fixef(m)$cond, vcov(m)$cond)
  re <- ranef(m)$cond$ward_f[as.character(newdata$ward_f), , drop = FALSE]
  eta <- sweep(B %*% t(X), 2, re[, 1] + re[, 2] * newdata$time + newdata$log_pop, "+")
  matrix(rnbinom(length(eta), size = sigma(m), mu = exp(eta)), nrow = n)
}

# Summaries of a draws matrix: median, 10th and 90th percentiles per column
draw_summary <- function(draws) {
  q <- apply(draws, 2, quantile, c(0.10, 0.50, 0.90))
  tibble(lo = q[1, ], med = q[2, ], hi = q[3, ], mean = colMeans(draws))
}
