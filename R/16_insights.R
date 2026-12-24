# 16_insights.R
# Key insights for the dashboard's Summary page, refreshed every month.
#
# 1. Compute a small set of FACTS from the dashboard's own tables (no modeling).
# 2. Always write a plain template summary from those facts.
# 3. If an Anthropic API key is available (env var ANTHROPIC_API_KEY, stored as
#    a GitHub Actions secret), ask Claude to turn the same facts into a short
#    readable briefing. The model only sees the facts; every number in its reply
#    is checked against them, and if anything does not match (or the call fails)
#    the template summary is used instead.
#
# Cost: one short request per month (a few thousand tokens), roughly a cent.
# Model can be changed with env var INSIGHTS_MODEL (default claude-sonnet-5-5).
#
# Inputs : data/trends_ward.rds, data/trends_ca.rds, data/trends_periods.rds (15),
#          data/ward_summary.rds, data/ward_forecast.rds, data/ward_backtest.rds,
#          data/dashboard_meta.rds (09), data/tract_summary.rds,
#          data/ward_tract_board.rds (14)
# Output : data/insights.rds

suppressPackageStartupMessages({
  library(tidyverse); library(lubridate); library(jsonlite); library(httr2); library(here)
})

tw   <- readRDS(here("data", "trends_ward.rds"))
tc   <- readRDS(here("data", "trends_ca.rds"))
per  <- readRDS(here("data", "trends_periods.rds"))
ws   <- readRDS(here("data", "ward_summary.rds"))
fc   <- readRDS(here("data", "ward_forecast.rds"))
bt   <- readRDS(here("data", "ward_backtest.rds"))
meta <- readRDS(here("data", "dashboard_meta.rds"))
ts   <- readRDS(here("data", "tract_summary.rds"))
wb   <- readRDS(here("data", "ward_tract_board.rds"))
chg  <- if (file.exists(here("data", "changes.rds"))) readRDS(here("data", "changes.rds")) else NULL   # R/23

r1 <- function(x) round(x, 1)
mon <- function(d) format(d, "%B %Y")

# ---- 1. Facts ---------------------------------------------------------------------
city <- tw %>% summarise(across(c(last12, prev12, last3, prev3), sum)) %>%
  mutate(yoy12 = r1(100 * (last12 / prev12 - 1)), yoy3 = r1(100 * (last3 / prev3 - 1)))
next_month <- fc$city %>% slice(1)
fc12 <- fc$city %>% summarise(mean = sum(mean), lo = sum(lo80), hi = sum(hi80))

# volume gates match the Trends tab's "leaders"
top_w12 <- tw %>% filter(prev12 >= 100) %>% slice_max(yoy12, n = 3) %>%
  transmute(ward, community_areas, yoy12 = r1(yoy12), last12, prev12)
top_w3  <- tw %>% filter(prev3 >= 25) %>% slice_max(yoy3, n = 3) %>%
  transmute(ward, community_areas, yoy3 = r1(yoy3), last3, prev3)
down_w12 <- tw %>% filter(prev12 >= 100) %>% slice_min(yoy12, n = 3) %>%
  transmute(ward, community_areas, yoy12 = r1(yoy12))
accel <- tw %>% filter(prev12 >= 100, prev3 >= 25, yoy3 > 0, yoy3 > yoy12 + 10) %>%
  slice_max(yoy3 - yoy12, n = 3) %>% transmute(ward, yoy12 = r1(yoy12), yoy3 = r1(yoy3))
cooling <- tw %>% filter(prev12 >= 100, prev3 >= 25, yoy12 > 0, yoy3 < 0) %>%
  transmute(ward, yoy12 = r1(yoy12), yoy3 = r1(yoy3))
top_ca12 <- tc %>% filter(prev12 >= 100) %>% slice_max(yoy12, n = 3) %>%
  transmute(community_area = ca_name, yoy12 = r1(yoy12), last12, prev12)
busiest <- ws %>% slice_max(last12, n = 3) %>% transmute(ward, last12)
tracts_up <- sum(ts$increasing)
top_tracts <- ts %>% slice_max(change, n = 3) %>%
  transmute(tract = tract_no, community_area = ca_name, ward, last12, prev12, change)
board <- wb %>% slice_max(tracts_up, n = 3) %>% transmute(ward, tracts_up, tracts)

facts <- list(
  data_through = mon(meta$last_month),
  last_12_months = sprintf("%s to %s", mon(per$last12[1]), mon(per$last12[2])),
  last_3_months  = sprintf("%s to %s", mon(per$last3[1]), mon(per$last3[2])),
  citywide = list(requests_last_12_months = city$last12, requests_prior_12_months = city$prev12,
                  change_12_month_pct = city$yoy12,
                  requests_last_3_months = city$last3, requests_same_3_months_last_year = city$prev3,
                  change_3_month_pct = city$yoy3,
                  wards_up_12_month = sum(tw$yoy12 > 0), community_areas_up_12_month = sum(tc$yoy12 > 0)),
  forecast = list(next_12_months_total = round(fc12$mean), range_80_low = round(fc12$lo),
                  range_80_high = round(fc12$hi),
                  next_month = mon(next_month$month_start), next_month_forecast = round(next_month$mean),
                  backtest_avg_miss_per_ward_month = r1(bt$MAE_ward_RE)),
  wards_largest_12_month_increase = top_w12,
  wards_largest_3_month_increase  = top_w3,
  wards_largest_12_month_decrease = down_w12,
  wards_accelerating = accel,      # 3-month change well above 12-month change
  wards_cooling = cooling,         # up over 12 months, down over the last 3
  community_areas_largest_12_month_increase = top_ca12,
  busiest_wards_last_12_months = busiest,
  tracts = list(tracts_up = tracts_up, tracts_total = nrow(ts), largest_increases = top_tracts),
  wards_most_tracts_up = board
)

# ---- 2. Template summary (always available) -------------------------------------------------
pct <- function(x) sprintf("%+.1f%%", x)
lst <- function(d, f) paste(pmap_chr(d, f), collapse = "; ")
template <- list(
  headline = sprintf("Citywide, rodent requests over the last 12 months (%s) were %.1f%% %s the 12 months before, and %.1f%% %s over the last 3 months than a year earlier.",
                     facts$last_12_months, abs(city$yoy12), if (city$yoy12 >= 0) "above" else "below",
                     abs(city$yoy3), if (city$yoy3 >= 0) "higher" else "lower"),
  # each bullet: a lead-in line plus one sub-line per ward or tract
  bullets = list(
    # what changed this month (R/23): hotspots always; list and flag changes once a prior month exists
    if (!is.null(chg)) {
      hs <- chg$city$hotspots; g <- function(k) if (k %in% names(hs)) as.integer(hs[[k]]) else 0L
      items <- c(
        sprintf("%s: %s requests, %s than %s (%s)", format(chg$month, "%B %Y"), scales::comma(chg$city$last_month),
                if (chg$city$last_month >= chg$city$year_ago) "more" else "fewer",
                format(chg$month %m-% months(12), "%B %Y"), scales::comma(chg$city$year_ago)),
        if (!is.null(chg$city$forecast))
          sprintf("We had forecast %s for the month (80%% range %s to %s)", scales::comma(round(chg$city$forecast$mean)),
                  scales::comma(round(chg$city$forecast$lo80)), scales::comma(round(chg$city$forecast$hi80))),
        sprintf("Hotspots: %d new, %d emerging, %d improving (see Trends, Hotspot changes)", g("New"), g("Emerging"), g("Improving")),
        if (!is.null(chg$city$survey)) {
          sc <- setNames(chg$city$survey$n, chg$city$survey$change); v <- function(k) if (k %in% names(sc)) sc[[k]] else 0L
          sprintf("Survey list: %d added, %d dropped, %d moved up, %d moved down", v("added"), v("dropped"), v("moved up"), v("moved down"))
        },
        if (length(chg$city$newly_flagged)) sprintf("Newly flagged for possible under-reporting: Ward %s", paste(chg$city$newly_flagged, collapse = ", ")),
        if (length(chg$city$unflagged)) sprintf("No longer flagged: Ward %s", paste(chg$city$unflagged, collapse = ", ")),
        if (!chg$has_previous) "Comparisons with last month's survey list and forecasts start next month")
      list(text = "What changed this month:", items = items)
    },
    list(text = "Largest 12-month increases:",
         items = pmap_chr(top_w12, function(ward, community_areas, yoy12, last12, prev12)
           sprintf("Ward %d (%s): %s, from %s to %s requests", ward, community_areas, pct(yoy12),
                   scales::comma(prev12), scales::comma(last12)))),
    list(text = "Largest 3-month increases, compared with the same 3 months a year earlier:",
         items = pmap_chr(top_w3, function(ward, community_areas, yoy3, last3, prev3)
           sprintf("Ward %d (%s): %s, from %s to %s requests", ward, community_areas, pct(yoy3),
                   scales::comma(prev3), scales::comma(last3)))),
    if (nrow(accel)) list(text = "Picking up recently (3-month change well above the 12-month change):",
         items = pmap_chr(accel, function(ward, yoy12, yoy3)
           sprintf("Ward %d (%s): %s over 12 months, %s over the last 3", ward,
                   tw$community_areas[tw$ward == ward], pct(yoy12), pct(yoy3)))),
    list(text = sprintf("%d of %d census tracts had more requests than a year earlier. Wards with the most rising tracts:",
                        tracts_up, nrow(ts)),
         items = pmap_chr(board, function(ward, tracts_up, tracts)
           sprintf("Ward %d (%s): %d of %d tracts", ward, tw$community_areas[tw$ward == ward],
                   tracts_up, tracts))),
    list(text = "Biggest tract increases:",
         items = pmap_chr(top_tracts, function(tract, community_area, ward, last12, prev12, change)
           sprintf("Tract %s in %s (Ward %d): from %s to %s requests", tract, community_area, ward,
                   scales::comma(prev12), scales::comma(last12)))),
    list(text = sprintf("Forecast for the next 12 months: about %s requests citywide (80%% range %s to %s), compared with %s in the last 12.",
                        scales::comma(fc12$mean), scales::comma(fc12$lo), scales::comma(fc12$hi),
                        scales::comma(city$last12)),
         items = character(0))
  ) %>% compact()
)

# ---- 3. Optional AI briefing ---------------------------------------------------------------
numbers_in <- function(x) {
  as.numeric(gsub(",", "", unlist(str_extract_all(x, "-?\\d[\\d,]*\\.?\\d*"))))
}
fact_numbers <- function(f) {
  v <- numbers_in(toJSON(f, auto_unbox = TRUE))
  unique(c(v, abs(v), round(v), round(abs(v)), round(v, 1), round(abs(v), 1)))
}
check_numbers <- function(text, f) {
  ok_vals <- fact_numbers(f)
  found   <- numbers_in(text)
  # allow small integers (e.g. "3 months", "top 5") and years
  bad <- found[!(found %in% ok_vals | (found >= 0 & found <= 12 & found == round(found)) |
                   (found >= 2020 & found <= 2035))]
  list(ok = length(bad) == 0, bad = bad)
}

ai <- NULL
key <- Sys.getenv("ANTHROPIC_API_KEY")
if (nzchar(key)) {
  model <- Sys.getenv("INSIGHTS_MODEL", "claude-sonnet-5-5")
  system_prompt <- paste(
    "You write the monthly summary for the Chicago Rat Tracker, a public dashboard of",
    "311 rodent baiting requests read by aldermen's staff and city analysts.",
    "Use ONLY the facts in the JSON you are given. Every number you write must appear in it",
    "(you may round to fewer decimals or drop a minus sign when you say 'down'). Do not",
    "compute new numbers, do not guess at causes, and do not mention data that is not given.",
    "These are requests, not counts of rats; say so once, briefly. Neutral, plain language.",
    "Format: one headline sentence on its own line, then 3 to 5 lines that each start with",
    "'- ', each one sentence. No other text, no markdown headings, no bold.")
  res <- tryCatch({
    resp <- request("https://api.anthropic.com/v1/messages") |>
      req_headers(`x-api-key` = key, `anthropic-version` = "2023-06-01",
                  `content-type` = "application/json") |>
      req_body_json(list(
        model = model, max_tokens = 700, system = system_prompt,
        messages = list(list(role = "user", content = paste(
          "Facts for this month's summary:", toJSON(facts, auto_unbox = TRUE, pretty = TRUE)))))) |>
      req_retry(max_tries = 3) |> req_timeout(60) |> req_perform()
    body <- resp_body_json(resp)
    paste(vapply(body$content, function(b) if (identical(b$type, "text")) b$text else "", ""),
          collapse = "")
  }, error = function(e) { message("AI summary skipped: ", conditionMessage(e)); NULL })

  if (!is.null(res) && nzchar(res)) {
    lines <- str_trim(str_split(res, "\n")[[1]]); lines <- lines[nzchar(lines)]
    chk <- check_numbers(res, facts)
    is_b <- startsWith(lines, "- ")
    if (chk$ok && sum(!is_b) >= 1 && sum(is_b) >= 2) {
      ai <- list(headline = lines[!is_b][1],
                 bullets = lapply(sub("^- ", "", lines[is_b]),
                                  function(t) list(text = t, items = character(0))),
                 model = model)
      cat("AI summary accepted (", model, ")\n", sep = "")
    } else {
      message("AI summary rejected (numbers not in facts: ",
              paste(chk$bad, collapse = ", "), "); using template")
    }
  }
} else {
  cat("No ANTHROPIC_API_KEY set: using the template summary\n")
}

insights <- list(
  source  = if (is.null(ai)) "template" else "ai",
  model   = ai$model,
  headline = if (is.null(ai)) template$headline else ai$headline,
  bullets  = if (is.null(ai)) template$bullets else ai$bullets,
  facts = facts, built = Sys.time()
)
saveRDS(insights, here("data", "insights.rds"))
cat(insights$headline, "\n")
for (b in insights$bullets) { cat("-", b$text, "\n"); if (length(b$items)) cat(paste0("    * ", b$items), sep = "\n") }
