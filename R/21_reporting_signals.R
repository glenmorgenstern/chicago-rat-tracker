# 21_reporting_signals.R
# Ward-level "possible under-reporting" flag, used only as one reason in the
# proactive survey list (R/19). No numbers from here are shown as adjustments.
#
# A ward is flagged only if it passes ALL of these, every month:
#   1. Confidently low reporting rate: the upper end of its 95% range is below
#      0.9 times the typical (population-weighted) rate.
#   2. Consistently low: its reporting rate is below typical in BOTH halves of
#      the estimation window, estimated separately.
#   3. Corroborated by inspectors: rodent evidence in routine restaurant
#      inspections is above the citywide rate.
#   4. Enough data: at least MIN_DUPS duplicates in the window, MIN_DUPS_HALF in
#      each half, and MIN_EVIDENCE restaurant inspections with rodent evidence.
#
# Reporting rate (duplicate method; Liu, Bhandaram & Garg, Nature Computational
# Science, 2024): while a rodent request is open, other residents may report the
# same problem, and the 311 system flags those as duplicates. Duplicates per
# request ~ negative binomial with mean = rate x days open, with year effects,
# an effect for requests filed by an alderman's office (staff filing on
# residents' behalf, which collects far fewer duplicates), and a random effect
# per ward (2023 ward map, assigned from coordinates).
#
# Rolling window: the most recent WINDOW_MONTHS complete months, split into an
# older and a newer half of equal length. Both move forward every month, so the
# test keeps working in future years without hard-coded dates.
#
# Inputs : data-raw/signals/ (R/00c), data/requests_ward.rds (08), data/ward_shapes.rds,
#          data/ward_svm.rds, data/dashboard_meta.rds
# Outputs: data/ward_reporting.rds, output/tables/ward_reporting.csv,
#          output/tables/reporting_validation.csv
# If the signal files are missing, no ward is flagged and the survey list simply
# uses its four 311-based reasons.

suppressPackageStartupMessages({
  library(tidyverse); library(lubridate); library(sf); library(glmmTMB); library(here)
})
sf_use_s2(FALSE)

WINDOW_MONTHS <- 48      # estimation window (two halves of 24 months)
BAR           <- 0.9     # upper end of the 95% range must be below this
MIN_DUPS      <- 50      # duplicates in the window
MIN_DUPS_HALF <- 15      # duplicates in each half
MIN_EVIDENCE  <- 25      # routine restaurant inspections with rodent evidence

sig  <- here("data-raw", "signals")
out_rds <- here("data", "ward_reporting.rds")
need <- file.path(sig, c("food_inspections_all.rds", "food_inspections_rodent.rds", "rodent_311_duplicates.rds"))
if (!all(file.exists(need))) {
  message("21_reporting_signals: signal files not found; no wards flagged this run")
  saveRDS(tibble(ward = 1:50, flagged = FALSE), out_rds)
} else {

meta  <- readRDS(here("data", "dashboard_meta.rds"))
win_end   <- meta$last_month
win_start <- win_end %m-% months(WINDOW_MONTHS - 1)
mid       <- win_start %m+% months(WINDOW_MONTHS / 2)          # first month of the newer half
fmt_m <- function(d) format(d, "%b %Y")
halves <- list(older = c(win_start, mid %m-% months(1)), newer = c(mid, win_end))

# ---- requests (parents) with duplicates and days open -------------------------------------
rw <- readRDS(here("data", "requests_ward.rds"))
dups <- readRDS(file.path(sig, "rodent_311_duplicates.rds")) %>% count(parent_sr_number, name = "n_dup")
par <- rw %>%
  mutate(month = floor_date(as.Date(CREATED_DATE_PARSED), "month")) %>%
  filter(STATUS == "Completed", month >= win_start, month <= win_end) %>%
  mutate(open_days = as.numeric(difftime(mdy_hms(CLOSED_DATE, tz = "UTC"), CREATED_DATE_PARSED, units = "days"))) %>%
  filter(!is.na(open_days), open_days >= 0) %>%
  left_join(dups, by = c("SR_NUMBER" = "parent_sr_number")) %>%
  mutate(n_dup = replace_na(n_dup, 0L), expo = pmax(open_days, 1 / 24),
         ward_f = factor(ward), yr = factor(year(month)),
         ald = as.integer(ORIGIN %in% "Alderman's Office"),
         half = if_else(month < mid, "older", "newer"))

fit <- function(d) glmmTMB(n_dup ~ yr + ald + offset(log(expo)) + (1 | ward_f), family = nbinom2, data = d)
ward_effects <- function(m, cond = FALSE) {
  r <- ranef(m, condVar = cond)$cond$ward_f
  tibble(ward = as.integer(rownames(r)), b = r[, 1],
         se = if (cond) sqrt(as.numeric(attr(r, "condVar"))) else NA_real_)
}
m_all <- fit(par)
est <- ward_effects(m_all, cond = TRUE)
e_old <- ward_effects(fit(filter(par, half == "older"))) %>% select(ward, b_older = b)
e_new <- ward_effects(fit(filter(par, half == "newer"))) %>% select(ward, b_newer = b)
counts <- par %>% group_by(ward) %>%
  summarise(requests = n(), dups = sum(n_dup),
            dups_older = sum(n_dup[half == "older"]), dups_newer = sum(n_dup[half == "newer"]), .groups = "drop")

# ---- routine restaurant inspections in the same window, by ward -----------------------------
EV <- paste0("(MICE|MOUSE|RODENT|\\bRATS?\\b)[^.]{0,40}(DROPPING|FECES|EXCRETA|ACTIVITY|BURROW|GNAW|NEST)",
             "|(DROPPING|FECES|EXCRETA|BURROW)[^.]{0,60}(MICE|MOUSE|RODENT|\\bRATS?\\b)",
             "|(LIVE|DEAD) (MICE|MOUSE|RATS?\\b)")
fr <- readRDS(file.path(sig, "food_inspections_rodent.rds")) %>% distinct(inspection_id, .keep_all = TRUE) %>%
  mutate(item38 = toupper(coalesce(str_extract(violations, "38\\. INSECTS, RODENTS[^|]*"), "")),
         ev = str_detect(item38, EV))
wards <- readRDS(here("data", "ward_shapes.rds"))
food <- readRDS(file.path(sig, "food_inspections_all.rds")) %>%
  filter(inspection_type == "Canvass") %>% distinct(inspection_id, .keep_all = TRUE) %>%
  mutate(d = as.Date(ymd_hms(inspection_date, truncated = 3)), lat = as.numeric(latitude), lon = as.numeric(longitude)) %>%
  filter(!is.na(d), d >= win_start, d < win_end %m+% months(1), !is.na(lat), !is.na(lon)) %>%
  left_join(fr %>% select(inspection_id, ev), by = "inspection_id") %>% mutate(ev = coalesce(ev, FALSE)) %>%
  st_as_sf(coords = c("lon", "lat"), crs = 4326) %>% st_join(wards, join = st_within) %>%
  st_drop_geometry() %>% filter(!is.na(ward))
city_ev <- mean(food$ev)
food_w <- food %>% group_by(ward) %>%
  summarise(routine_inspections = n(), rodent_evidence = sum(ev), .groups = "drop") %>%
  mutate(evidence_per_100 = 100 * (rodent_evidence + 20 * city_ev) / (routine_inspections + 20))  # mild shrinkage

# ---- combine and apply the tests ------------------------------------------------------------------
pop <- readRDS(here("data", "ward_svm.rds")) %>% select(ward, pop15, svm)
ward_reporting <- tibble(ward = 1:50) %>%
  left_join(est, by = "ward") %>% left_join(e_old, by = "ward") %>% left_join(e_new, by = "ward") %>%
  left_join(counts, by = "ward") %>% left_join(food_w, by = "ward") %>% left_join(pop, by = "ward") %>%
  mutate(
    across(c(dups, dups_older, dups_newer, rodent_evidence), ~ replace_na(.x, 0L)),
    reporting_rate = exp(b) / weighted.mean(exp(b), pop15, na.rm = TRUE),
    rr_lo95 = reporting_rate * exp(-1.96 * se), rr_hi95 = reporting_rate * exp(1.96 * se),
    t1_confident  = rr_hi95 < BAR,
    t2_consistent = b_older < 0 & b_newer < 0,
    t3_inspectors = evidence_per_100 > 100 * city_ev,
    t4_enough     = dups >= MIN_DUPS & dups_older >= MIN_DUPS_HALF & dups_newer >= MIN_DUPS_HALF &
                    rodent_evidence >= MIN_EVIDENCE,
    flagged = coalesce(t1_confident & t2_consistent & t3_inspectors & t4_enough, FALSE))
attr(ward_reporting, "window") <- list(start = win_start, end = win_end, halves = halves,
                                       city_evidence_per_100 = 100 * city_ev, bar = BAR,
                                       minimums = c(dups = MIN_DUPS, dups_half = MIN_DUPS_HALF, evidence = MIN_EVIDENCE))
saveRDS(ward_reporting, out_rds)
write_csv(ward_reporting %>% select(-b, -se, -b_older, -b_newer), here("output", "tables", "ward_reporting.csv"))

# ---- validation (ward level) -------------------------------------------------------------------------
sp <- function(x, y, label) {
  ok <- is.finite(x) & is.finite(y)
  ct <- suppressWarnings(cor.test(x[ok], y[ok], method = "spearman", exact = FALSE))
  tibble(check = label, spearman_rho = unname(round(ct$estimate, 2)), p_value = signif(ct$p.value, 2), wards = sum(ok))
}
v <- ward_reporting
val <- bind_rows(
  sp(v$b_older, v$b_newer, sprintf("Reporting rate, %s-%s vs. %s-%s (stability)",
                                   fmt_m(halves$older[1]), fmt_m(halves$older[2]), fmt_m(halves$newer[1]), fmt_m(halves$newer[2]))),
  sp(v$b, -v$svm, "Reporting rate vs. low social vulnerability"),
  sp(v$b, log(v$requests / v$pop15) - log(v$evidence_per_100), "Reporting rate vs. requests per unit of inspector-found evidence"),
  sp(v$evidence_per_100, v$svm, "Inspector-found evidence vs. social vulnerability"))
write_csv(val, here("output", "tables", "reporting_validation.csv"))

cat(sprintf("Reporting flag (%s to %s): %d of 50 wards flagged%s\n", fmt_m(win_start), fmt_m(win_end),
            sum(ward_reporting$flagged),
            if (any(ward_reporting$flagged)) paste0(" (Ward ", paste(ward_reporting$ward[ward_reporting$flagged], collapse = ", "), ")") else ""))
print(val, width = 200)
}
