# 21_reporting_signals.R
# "Requests, not rats": two signals that do not depend on residents reporting,
# and an estimate of how readily each community area reports.
#
# 1. RODENTS FOUND BY INSPECTORS. Share of routine ("Canvass") restaurant
#    inspections since 2022 whose violation 38 notes record rodent evidence
#    (droppings, live or dead rodents, burrows, gnawing). Routine inspections
#    are scheduled by risk, not by complaints, so they are the least biased
#    sample available. Mostly mice; rat-specific evidence is counted separately.
#
# 2. REPORTING RATE, from duplicate 311 reports (Liu, Bhandaram & Garg,
#    Nature Computational Science, 2024). While a rodent request is open, more
#    residents may report the same problem; the city flags those as duplicates
#    of the first request. If residents of an area report readily, open
#    problems collect duplicates faster. Model: duplicates per request ~
#    Poisson(rate x days open), with a random effect per community area and
#    year effects; the area effect is its relative reporting rate (1 = typical).
#    This needs no ground truth, but assumes duplicate flagging works the same
#    way everywhere.
#
# 3. REPORTING-ADJUSTED REQUESTS = requests per 1,000 residents / relative
#    reporting rate: roughly, what request rates would look like if every area
#    reported equally readily.
#
# Validation (written to output/tables/reporting_validation.csv): community-area
# rank correlations between the reporting rate and (a) the same estimate from
# 2011-2018 data, (b) social vulnerability, (c) requests per unit of inspector-
# found rodent evidence, (d) the share of 2011-2018 requests where crews found rats.
#
# Inputs : data-raw/signals/*.rds (R/00c_fetch_signals.R), data/requests.rds,
#          data/tract_panel.rds, data/tract_shapes.rds, data/dashboard_meta.rds
# Outputs: data/ca_signals.rds, data/ca_shapes.rds, output/tables/ca_signals.csv,
#          output/tables/reporting_validation.csv
# If the signal files are missing, the script says so and exits without error;
# the dashboard then simply leaves out these layers.

suppressPackageStartupMessages({
  library(tidyverse); library(lubridate); library(sf); library(glmmTMB); library(here)
})
sf_use_s2(FALSE)
sig <- here("data-raw", "signals")
need <- file.path(sig, c("food_inspections_all.rds", "food_inspections_rodent.rds", "rodent_311_duplicates.rds"))
if (!all(file.exists(need))) {
  message("21_reporting_signals: signal files not found in data-raw/signals; skipping (dashboard layers omitted)")
  if (file.exists(here("data", "ca_signals.rds"))) file.remove(here("data", "ca_signals.rds"))
} else {

meta <- readRDS(here("data", "dashboard_meta.rds"))
tp   <- readRDS(here("data", "tract_panel.rds"))
tshp <- readRDS(here("data", "tract_shapes.rds"))
tract_ca <- tp %>% distinct(TRACT_FULL, ca) %>% mutate(ca = as.integer(as.character(ca)))
ca_names <- read_csv(here("data-raw", "Boundaries_-_Census_Tracts_-_2020_20261207.csv"),
                     col_select = c(COMMAREA, COMMUNITY_AREA), show_col_types = FALSE) %>%
  filter(!is.na(COMMAREA)) %>% distinct(COMMAREA, .keep_all = TRUE) %>%
  transmute(ca = as.integer(COMMAREA),
            ca_name = recode(str_to_title(COMMUNITY_AREA), "Ohare" = "O'Hare", "Mckinley Park" = "McKinley Park"))
to_ca <- function(df) df %>%
  mutate(.lat = as.numeric(latitude), .lon = as.numeric(longitude)) %>% filter(!is.na(.lat), !is.na(.lon)) %>%
  st_as_sf(coords = c(".lon", ".lat"), crs = 4326) %>%
  st_join(tshp %>% select(TRACT_FULL), join = st_within) %>% st_drop_geometry() %>%
  left_join(tract_ca, by = "TRACT_FULL") %>% filter(!is.na(ca))

# ---- 1. Rodent evidence in routine restaurant inspections ------------------------------
EV  <- paste0("(MICE|MOUSE|RODENT|\\bRATS?\\b)[^.]{0,40}(DROPPING|FECES|EXCRETA|ACTIVITY|BURROW|GNAW|NEST)",
              "|(DROPPING|FECES|EXCRETA|BURROW)[^.]{0,60}(MICE|MOUSE|RODENT|\\bRATS?\\b)",
              "|(LIVE|DEAD) (MICE|MOUSE|RATS?\\b)")
EVR <- paste0("\\bRATS?\\b[^.]{0,40}(DROPPING|FECES|BURROW|ACTIVITY)|(DROPPING|FECES|BURROW)[^.]{0,60}\\bRATS?\\b",
              "|(LIVE|DEAD) RATS?\\b")
fr <- readRDS(file.path(sig, "food_inspections_rodent.rds")) %>% distinct(inspection_id, .keep_all = TRUE) %>%
  mutate(item38 = toupper(coalesce(str_extract(violations, "38\\. INSECTS, RODENTS[^|]*"), "")),
         ev = str_detect(item38, EV), ev_rat = str_detect(item38, EVR))
fa <- readRDS(file.path(sig, "food_inspections_all.rds")) %>%
  filter(inspection_type == "Canvass") %>% distinct(inspection_id, .keep_all = TRUE) %>%
  left_join(fr %>% select(inspection_id, ev, ev_rat), by = "inspection_id") %>%
  mutate(ev = coalesce(ev, FALSE), ev_rat = coalesce(ev_rat, FALSE))
food <- to_ca(fa) %>% group_by(ca) %>%
  summarise(routine_inspections = n(), rodent_evidence = sum(ev), rat_evidence = sum(ev_rat), .groups = "drop")
# shrink small areas toward the citywide rate (beta-binomial style, 20 pseudo-inspections)
city_rate <- sum(food$rodent_evidence) / sum(food$routine_inspections)
food <- food %>% mutate(evidence_per_100 = 100 * (rodent_evidence + 20 * city_rate) / (routine_inspections + 20))

# ---- 2. Reporting rate from duplicates --------------------------------------------------
req <- readRDS(here("data", "requests.rds"))
par <- req %>% filter(!is.na(COMMUNITY_AREA), STATUS == "Completed") %>%
  mutate(open_days = as.numeric(difftime(mdy_hms(CLOSED_DATE, tz = "UTC"), CREATED_DATE_PARSED, units = "days"))) %>%
  filter(!is.na(open_days), open_days >= 0) %>%
  left_join(readRDS(file.path(sig, "rodent_311_duplicates.rds")) %>% count(parent_sr_number, name = "n_dup"),
            by = c("SR_NUMBER" = "parent_sr_number")) %>%
  mutate(n_dup = replace_na(n_dup, 0L), expo = pmax(open_days, 1 / 24),
         ca = factor(as.integer(COMMUNITY_AREA)), yr = factor(year(CREATED_DATE_PARSED)))
m <- glmmTMB(n_dup ~ yr + offset(log(expo)) + (1 | ca), family = poisson, data = par)
re <- ranef(m, condVar = TRUE)$cond$ca
cv <- attr(re, "condVar")
prop <- tibble(ca = as.integer(rownames(re)), log_rate = re[, 1], se = sqrt(as.numeric(cv)))

# ---- 3. Combine -----------------------------------------------------------------------------
pop <- tp %>% distinct(TRACT_FULL, ca, pop15, svm) %>% mutate(ca = as.integer(as.character(ca))) %>%
  group_by(ca) %>% summarise(svm = weighted.mean(svm, pop15), pop15 = sum(pop15), .groups = "drop")
last12 <- req %>% mutate(m = floor_date(as.Date(CREATED_DATE_PARSED), "month")) %>%
  filter(m > meta$last_month %m-% months(12), m <= meta$last_month) %>%
  count(ca = as.integer(COMMUNITY_AREA), name = "requests_last12")
ca_signals <- ca_names %>%
  left_join(pop, by = "ca") %>% left_join(last12, by = "ca") %>%
  left_join(food, by = "ca") %>% left_join(prop, by = "ca") %>%
  mutate(
    # relative reporting rate, population-weighted mean = 1
    reporting_rate = exp(log_rate) / weighted.mean(exp(log_rate), pop15, na.rm = TRUE),
    rr_lo = reporting_rate * exp(-1.645 * se), rr_hi = reporting_rate * exp(1.645 * se),  # 90% interval
    rate_per_1k = 1000 * requests_last12 / pop15,
    adjusted_per_1k = rate_per_1k / reporting_rate,
    reporting_label = case_when(rr_hi < 1 ~ "Reports less readily than typical",
                                rr_lo > 1 ~ "Reports more readily than typical",
                                TRUE ~ "About typical"))
saveRDS(ca_signals, here("data", "ca_signals.rds"))
write_csv(ca_signals, here("output", "tables", "ca_signals.csv"))

# community-area outlines for the map (dissolved from tracts)
ca_shapes <- tshp %>% left_join(tract_ca, by = "TRACT_FULL") %>% filter(!is.na(ca)) %>%
  group_by(ca) %>% summarise(.groups = "drop") %>%
  st_transform(3435) %>% st_simplify(dTolerance = 40, preserveTopology = TRUE) %>% st_transform(4326)
saveRDS(ca_shapes, here("data", "ca_shapes.rds"))

# ---- 4. Validation ----------------------------------------------------------------------------
sp <- function(x, y, label) {
  ok <- is.finite(x) & is.finite(y)
  ct <- suppressWarnings(cor.test(x[ok], y[ok], method = "spearman", exact = FALSE))
  tibble(check = label, spearman_rho = unname(round(ct$estimate, 2)), p_value = signif(ct$p.value, 2), areas = sum(ok))
}
val <- bind_rows(
  sp(ca_signals$log_rate, -ca_signals$svm, "Reporting rate vs. social vulnerability (expect +: less vulnerable areas report more)"),
  sp(ca_signals$log_rate, log(ca_signals$rate_per_1k) - log(ca_signals$evidence_per_100),
     "Reporting rate vs. requests per unit of inspector-found evidence (expect +)"),
  sp(ca_signals$evidence_per_100, ca_signals$svm, "Inspector-found evidence vs. social vulnerability"),
  sp(ca_signals$rate_per_1k, ca_signals$svm, "Requests per 1,000 vs. social vulnerability"),
  sp(ca_signals$adjusted_per_1k, ca_signals$svm, "Reporting-adjusted requests vs. social vulnerability")
)
hist_file <- file.path(sig, "rodent_baiting_2011_2018.rds")
if (file.exists(hist_file)) {
  b <- readRDS(hist_file) %>%
    mutate(yr = substr(creation_date, 1, 4), ca = as.integer(community_area),
           rats = as.numeric(number_of_premises_with_rats),
           open_days = as.numeric(difftime(ymd_hms(completion_date, truncated = 3),
                                           ymd_hms(creation_date, truncated = 3), units = "days"))) %>%
    filter(yr %in% 2011:2018, ca %in% 1:77)
  hist_prop <- b %>% group_by(ca) %>%
    summarise(dups = sum(status == "Completed - Dup"),
              expo = sum(pmax(open_days[status == "Completed"], 1 / 24), na.rm = TRUE), .groups = "drop") %>%
    mutate(log_rate_hist = log(dups / expo))
  hit <- b %>% filter(status == "Completed", !is.na(rats)) %>%
    mutate(found = as.integer(rats > 0), caf = factor(ca), yrf = factor(yr))
  mh <- glmmTMB(found ~ yrf + (1 | caf), family = binomial, data = hit)
  hit_re <- ranef(mh)$cond$caf %>% rownames_to_column("ca") %>% transmute(ca = as.integer(ca), found_rats = `(Intercept)`)
  vh <- ca_signals %>% left_join(hist_prop, by = "ca") %>% left_join(hit_re, by = "ca")
  val <- bind_rows(val,
    sp(vh$log_rate, vh$log_rate_hist, "Reporting rate 2022+ vs. same estimate from 2011-2018 (expect +: stable)"),
    sp(vh$log_rate_hist, vh$found_rats, "2011-2018 reporting rate vs. share of requests where crews found rats (expect -)"))
  write_csv(vh %>% select(ca, log_rate_hist, found_rats), here("output", "tables", "reporting_validation_hist.csv"))
} else if (file.exists(here("output", "tables", "reporting_validation.csv"))) {
  old <- read_csv(here("output", "tables", "reporting_validation.csv"), show_col_types = FALSE)
  val <- bind_rows(val, old %>% filter(str_detect(check, "2011-2018")))   # keep the last historical checks
}
write_csv(val, here("output", "tables", "reporting_validation.csv"))
cat(sprintf("Reporting signals: %d routine inspections (%d with rodent evidence); reporting rates for %d areas (%d report less readily than typical)\n",
            sum(food$routine_inspections), sum(food$rodent_evidence), sum(!is.na(ca_signals$reporting_rate)),
            sum(ca_signals$reporting_label == "Reports less readily than typical", na.rm = TRUE)))
print(val, width = 200)
}
