# 17_ward_reports.R
# (1) A printable one-page report for each of the 50 wards.
# (2) The compact data behind the dashboard's address lookup.
#
# Reports are written to dashboard/ward-reports/ward-<n>.html (one
# self-contained file each, charts embedded). run_dashboard.R copies them
# into the published site after Quarto renders, so they live at
#   https://<site>/ward-reports/ward-43.html
# Each page prints to a single US Letter sheet ("Print / Save as PDF").
#
# Inputs : outputs of 08, 09, 14, 15 (data/*.rds)
# Outputs: dashboard/ward-reports/*.html, data/lookup.json

suppressPackageStartupMessages({
  library(tidyverse); library(lubridate); library(sf); library(jsonlite)
  library(base64enc); library(htmltools); library(here)
})
sf_use_s2(FALSE)

meta   <- readRDS(here("data", "dashboard_meta.rds"))
ws     <- readRDS(here("data", "ward_summary.rds"))
wp     <- readRDS(here("data", "ward_panel.rds"))
wf     <- readRDS(here("data", "ward_forecast.rds"))
tw     <- readRDS(here("data", "trends_ward.rds"))
per    <- readRDS(here("data", "trends_periods.rds"))
ts     <- readRDS(here("data", "tract_summary.rds"))
wca    <- readRDS(here("data", "ward_ca.rds"))
wshp   <- readRDS(here("data", "ward_shapes.rds"))
tshp   <- readRDS(here("data", "tract_shapes.rds"))
req    <- readRDS(here("data", "requests_ward.rds"))
blog   <- readRDS(here("data", "backlog_ward.rds"))     # from 18
chron  <- readRDS(here("data", "chronic.rds"))          # from 18
survey <- readRDS(here("data", "survey_list.rds"))      # from 19
tiers  <- levels(survey$priority)
wrep   <- if (file.exists(here("data", "ward_reporting.rds"))) readRDS(here("data", "ward_reporting.rds")) else NULL
flagged_wards <- if (is.null(wrep)) integer(0) else wrep$ward[wrep$flagged]
blog_asof <- attr(blog, "as_of")
chg    <- if (file.exists(here("data", "changes.rds"))) readRDS(here("data", "changes.rds")) else NULL   # from 23

INK <- "#1B2A3A"; BLUE <- "#41B6E6"; DEEP <- "#1F6F94"; RED <- "#E4002B"; RED_TXT <- "#C8102E"
source(here("R", "site_config.R"))
SITE <- site$url
contact_line <- if (nzchar(site$contact_email))
  sprintf(' Questions or corrections: <a href="mailto:%s">%s</a>.', site$contact_email, site$contact_email) else ""
lm   <- meta$last_month
fmt  <- scales::label_comma(accuracy = 1)
mon  <- function(d) format(d, "%B %Y")
out_dir <- here("dashboard", "ward-reports"); dir.create(out_dir, showWarnings = FALSE)
CH_FIT <- 5   # chronic locations that fit on the one-page report; more go to a second page
# remove last month's second pages (a ward may no longer need one)
invisible(file.remove(list.files(out_dir, pattern = "^ward-\\d+-locations\\.html$", full.names = TRUE)))

png64 <- function(p, w, h) {
  f <- tempfile(fileext = ".png")
  ggsave(f, p, width = w, height = h, dpi = 200, bg = "white")
  paste0("data:image/png;base64,", base64encode(f))
}

# citywide context for comparisons
ranks <- ws %>% transmute(ward, rate_rank = rank(-rate_last12, ties.method = "min"))
typical_days <- median(ws$median_days_to_close, na.rm = TRUE)
tshp_s <- tshp %>% st_transform(3435) %>% st_simplify(dTolerance = 20) %>% st_transform(4326) %>%
  left_join(ts %>% select(TRACT_FULL, ward, change, tract_no), by = "TRACT_FULL")

report_css <- "
@import url('https://fonts.googleapis.com/css2?family=Public+Sans:wght@400;600;700;800&display=swap');
:root { --ink:#1B2A3A; --muted:#51606F; --rule:#D5DCE3; --blue:#41B6E6; --red:#C8102E; }
* { box-sizing: border-box; }
body { font-family: 'Public Sans', system-ui, sans-serif; color: var(--ink); margin: 0;
       background: #F3F6F8; }
.page { width: 8.5in; min-height: 11in; margin: 24px auto; background: #fff; padding: 0.5in 0.55in;
        box-shadow: 0 1px 4px rgba(0,0,0,.08); }
header { border-bottom: 3px solid var(--blue); box-shadow: 0 4px 0 0 #fff, 0 7px 0 0 var(--blue);
         padding-bottom: 8px; margin-bottom: 16px; display: flex; justify-content: space-between;
         align-items: flex-end; }
h1 { font-size: 26px; margin: 0; font-weight: 800; letter-spacing: -0.01em; }
.sub { color: var(--muted); font-size: 12.5px; margin-top: 2px; }
.brand { font-size: 12px; color: var(--muted); text-align: right; }
.stats { display: grid; grid-template-columns: repeat(4, 1fr); gap: 10px; margin-bottom: 14px; }
.stat { border: 1px solid var(--rule); border-radius: 4px; padding: 8px 10px; }
.stat .v { font-size: 21px; font-weight: 800; line-height: 1.15; }
.stat .l { font-size: 11px; color: var(--muted); line-height: 1.35; margin-top: 2px; }
.up { color: var(--red); }
.row { display: grid; grid-template-columns: 1.35fr 1fr; gap: 14px; align-items: start; }
h2 { font-size: 13px; text-transform: none; margin: 4px 0 6px; font-weight: 700; }
img { width: 100%; display: block; }
table { width: 100%; border-collapse: collapse; font-size: 11.5px; }
th, td { text-align: left; padding: 4px 6px; border-bottom: 1px solid var(--rule); }
a { color: #1F6F94; }
a.sv { font-size: 10px; color: #51606F; margin-left: 6px; }
@media print { a.sv { display: none; } }
th { font-weight: 700; } td.n, th.n { text-align: right; font-variant-numeric: tabular-nums; }
.changed { font-size: 11.5px; line-height: 1.45; margin: -4px 0 12px; padding: 6px 10px;
           background: #EAF6FC; border-left: 3px solid #41B6E6; border-radius: 3px; }
.fine { font-size: 10.5px; color: var(--muted); line-height: 1.45; margin-top: 12px; }
.toolbar { width: 8.5in; margin: 16px auto 0; display: flex; gap: 10px; }
.toolbar a, .toolbar button { font: inherit; font-size: 14px; padding: 6px 12px; border: 1px solid var(--rule);
  border-radius: 4px; background: #fff; color: var(--ink); text-decoration: none; cursor: pointer; }
.toolbar button { background: #1F6F94; color: #fff; border-color: #1F6F94; }
a:focus-visible, button:focus-visible { outline: 3px solid #E4002B; outline-offset: 2px; }
@media screen and (max-width: 700px) {   /* phones: single column; print is unchanged */
  .toolbar { width: auto; padding: 0 12px; flex-wrap: wrap; }
  .page { width: auto; min-height: auto; margin: 12px 0; padding: 16px; }
  header { flex-direction: column; align-items: flex-start; gap: 6px; }
  .brand { text-align: left; }
  .stats { grid-template-columns: 1fr 1fr; }
  .row { grid-template-columns: 1fr !important; }
  table { font-size: 12.5px; }
}
@media print { body { background: #fff; } .toolbar { display: none; }
  .page { margin: 0; box-shadow: none; width: auto; min-height: auto; padding: 0.3in 0.35in; zoom: 0.92; }
  @page { size: letter; margin: 0.25in; } }
"

for (w in 1:50) {
  s   <- ws %>% filter(ward == w); t <- tw %>% filter(ward == w)
  rk  <- ranks$rate_rank[ranks$ward == w]
  areas <- wca %>% filter(ward == w, share >= 0.05) %>%
    mutate(lbl = sprintf("%s (%.0f%%)", ca_name, 100 * share)) %>% pull(lbl) %>% paste(collapse = ", ")
  wt  <- ts %>% filter(ward == w)

  # chart: history + forecast
  h <- wp %>% filter(ward == w); f <- wf$ward %>% filter(ward == w)
  p1 <- ggplot() +
    geom_ribbon(data = f, aes(month_start, ymin = lo80, ymax = hi80), fill = BLUE, alpha = 0.25) +
    geom_line(data = h, aes(month_start, y), color = INK, linewidth = 0.6) +
    geom_line(data = f, aes(month_start, mean), color = DEEP, linewidth = 0.9, linetype = "22") +
    geom_vline(xintercept = min(f$month_start), color = "gray60", linewidth = 0.3) +
    scale_y_continuous(limits = c(0, NA), expand = expansion(c(0, 0.05))) +
    scale_x_date(date_breaks = "1 year", date_labels = "%Y", expand = expansion(mult = c(0.01, 0.04))) +
    labs(x = NULL, y = "Requests per month") +
    theme_minimal(base_size = 9) + theme(panel.grid.minor = element_blank())
  # map: the ward's tracts by change vs prior year
  wpoly <- wshp %>% filter(ward == w)
  tt <- tshp_s %>% filter(ward == w)
  lim <- max(10, quantile(abs(ts$change), 0.98))
  p2 <- ggplot() +
    geom_sf(data = tt, aes(fill = pmax(pmin(change, lim), -lim)), color = "white", linewidth = 0.2) +
    geom_sf(data = wpoly, fill = NA, color = INK, linewidth = 0.6) +
    scale_fill_gradient2(low = DEEP, mid = "#F7F7F7", high = RED, limits = c(-lim, lim),
                         name = "Change in\nrequests") +
    theme_void(base_size = 8) + theme(legend.position = "right")

  sv <- survey %>% filter(ward == w) %>% slice_head(n = 5)
  n_sv_first <- sum(survey$ward == w & survey$priority == tiers[1])
  flag_note <- if (w %in% flagged_wards) paste(
    '<p class="fine" style="margin-top:4px"><b>Note:</b> rodent requests here may understate rodent activity:',
    'several independent signals suggest residents report less readily than in most wards, so tracts here get',
    'one extra point on the survey list.</p>') else ""
  rows <- if (nrow(sv) == 0) '<tr><td colspan="4">No tracts on the survey list.</td></tr>' else
    paste0(sprintf('<tr><td>%s</td><td>%s</td><td class="%s">%s</td><td class="n">%s</td></tr>',
                   sv$tract_no, htmlEscape(sv$ca_name),
                   ifelse(sv$priority == tiers[1], "up", ""), sv$priority, fmt(sv$next12)),
           collapse = "")

  ch <- chron %>% filter(ward == w) %>% slice_head(n = CH_FIT)
  ch_rows <- if (nrow(ch) == 0) '<tr><td colspan="3">No location had requests in 12 or more of the last 24 months.</td></tr>' else
    paste0(sprintf('<tr><td><a href="%s">%s</a></td><td class="n">%d of 24</td><td class="n">%d</td></tr>',
                   ch$map_url,
                   ifelse(is.na(ch$address), sprintf("Near %.4f, %.4f", ch$lat, ch$lon), htmlEscape(ch$address)),
                   ch$months_with_requests, ch$requests), collapse = "")
  n_chronic <- sum(chron$ward == w)
  more_link <- if (n_chronic > CH_FIT) sprintf(
    '<p class="fine" style="margin-top:4px"><a href="ward-%d-locations.html"><b>See all %d chronic locations</b></a> (separate page).</p>',
    w, n_chronic) else ""
  # ---- what changed this month (R/23) ----
  changed_html <- ""
  if (!is.null(chg)) {
    cw <- chg$ward %>% filter(ward == w)
    parts <- c(
      sprintf("%s requests in %s (%s in %s)", fmt(cw$last_month), format(chg$month, "%B"),
              fmt(cw$year_ago), format(chg$month %m-% months(12), "%B %Y")),
      if (!is.na(cw$fc_mean)) sprintf("we had forecast %s (range %s to %s)", fmt(cw$fc_mean), fmt(cw$fc_lo), fmt(cw$fc_hi)),
      sprintf("hotspots: %d new, %d emerging, %d improving", cw$New, cw$Emerging, cw$Improving),
      if (cw$New > 0 && !is.na(cw$example_new)) sprintf("newest at %s", htmlEscape(str_to_title(cw$example_new))),
      if (chg$has_previous && (cw$added + cw$dropped + cw$`moved up` + cw$`moved down`) > 0)
        sprintf("survey list: %d added, %d dropped, %d moved up, %d moved down", cw$added, cw$dropped, cw$`moved up`, cw$`moved down`),
      if (!is.na(cw$flag_change)) cw$flag_change,
      if (!is.na(cw$open_prev)) sprintf("open requests %d (%d last month)", cw$open, cw$open_prev))
    changed_html <- sprintf('<p class="changed"><b>What changed in %s:</b> %s.</p>',
                            format(chg$month, "%B %Y"), paste(parts, collapse = "; "))
  }
  cls <- function(x) if (isTRUE(x > 0)) "up" else ""
  stat <- function(v, l, cl = "") sprintf('<div class="stat"><div class="v %s">%s</div><div class="l">%s</div></div>', cl, v, l)
  stats <- paste0(
    stat(fmt(t$last12), sprintf("requests, %s to %s<br>%s vs. the 12 months before",
                                format(per$last12[1], "%b %Y"), format(per$last12[2], "%b %Y"),
                                sprintf('<span class="%s">%+.1f%%</span>', cls(t$yoy12), t$yoy12))),
    stat(fmt(t$last3), sprintf("requests, %s to %s<br>%s vs. the same months last year",
                               format(per$last3[1], "%b"), format(per$last3[2], "%b %Y"),
                               sprintf('<span class="%s">%+.1f%%</span>', cls(t$yoy3), t$yoy3))),
    stat(sprintf("%.1f", s$rate_last12), sprintf("requests per 1,000 residents (15+), last 12 months<br>rank %d of 50 wards", rk)),
    stat(fmt(s$next12), sprintf("requests forecast for the next 12 months<br>80%% range %s to %s",
                                fmt(s$next12_lo80), fmt(s$next12_hi80))),
    stat(sprintf("%.1f", s$median_days_to_close), sprintf("median days to close a request<br>typical ward: %.1f", typical_days)),
    stat(sprintf("%.0f%%", s$pct_closed_7d), "of completed requests closed within 7 days (the city's target)"),
    stat(sprintf("%d of %d", sum(wt$increasing), nrow(wt)), "census tracts with more requests than a year earlier"),
    { b <- blog %>% filter(ward == w)
      stat(fmt(b$open), sprintf("requests still open as of %s<br>%d open longer than 14 days",
                                format(blog_asof, "%b %d"), b$over_14)) }
  )

  short_areas <- wca %>% filter(ward == w, share >= 0.10) %>% slice_head(n = 3) %>% pull(ca_name) %>%
    paste(collapse = ", ")
  page_title <- sprintf("Ward %d (%s): rodent requests and forecast | %s", w, short_areas, site$title)
  page_desc  <- sprintf(paste("Ward %d (%s): %s rodent requests in the last 12 months (%+.1f%% vs. the year before),",
                              "a 12-month forecast, chronic locations, and a proactive survey list. Updated monthly through %s."),
                        w, short_areas, fmt(t$last12), t$yoy12, mon(lm))
  html <- sprintf('<!doctype html><html lang="en"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>%s</title>
%s
<style>%s</style></head><body>
<div class="toolbar"><a href="../index.html">Back to the dashboard</a>
<button onclick="window.print()">Print / Save as PDF</button></div>
<main class="page">
<header><div><h1>Ward %d: rodent requests</h1>
<div class="sub">%s</div><div class="sub">Data through %s</div></div>
<div class="brand"><b>Chicago Rat Tracker</b><br>%s</div></header>
<section class="stats">%s</section>
%s
<section class="row">
<div><h2>Monthly requests, with 12-month forecast (dotted) and 80%% range</h2><img alt="Monthly rodent requests in Ward %d since January 2022 with a 12-month forecast" src="%s"></div>
<div><h2>Census tracts: change vs. prior 12 months</h2><img alt="Map of census tracts in Ward %d shaded by change in requests" src="%s"></div>
</section>
<section class="row" style="grid-template-columns:1fr 1fr">
<div><h2>Proactive survey list: %d tracts to survey first</h2>
<table><thead><tr><th>Tract</th><th>Community area</th><th>Priority</th><th class="n">Forecast, next 12 mo</th></tr></thead>
<tbody>%s</tbody></table>
<p class="fine" style="margin-top:4px">Worth surveying before complaints arrive. Reasons and survey stops: dashboard, Wards tab.</p>%s</div>
<div><h2>Chronic locations: %d in this ward</h2>
<table><thead><tr><th>Location (opens map)</th><th class="n">Months with requests</th><th class="n">Requests</th></tr></thead>
<tbody>%s</tbody></table>
%s<p class="fine" style="margin-top:4px">Spots ~330 ft across with requests in 12+ of the last 24 months: check carts, alleys, vacant lots, sewers.</p></div>
</section>
<p class="fine">These are 311 rodent baiting and rat complaint requests, not counts of rats: areas where residents report more often show more requests.
Requests are assigned to the 2023 ward map from their coordinates. Tracts are shown in the ward that holds most of their requests.
Forecast ranges show likely values but are not guarantees. Full methods: %sabout.html. %s%s</p>
</main></body></html>',
    page_title, head_tags(page_title, page_desc, sprintf("ward-reports/ward-%d.html", w), root = "../"),
    report_css, w, htmlEscape(areas), mon(lm), SITE, stats, changed_html,
    w, png64(p1, 4.6, 2.2), w, png64(p2, 3.2, 2.45), n_sv_first, rows, flag_note, n_chronic, ch_rows, more_link, SITE,
    htmlEscape(site$disclaimer), contact_line)
  writeLines(html, file.path(out_dir, sprintf("ward-%d.html", w)))

  # ---- second page: every chronic location, only when they don't all fit ----
  if (n_chronic > CH_FIT) {
    all_ch <- chron %>% filter(ward == w)
    all_rows <- paste0(sprintf(
      '<tr><td>%d</td><td><a href="%s">%s</a> <a href="%s" class="sv">Street View</a></td><td class="n">%d of 24</td><td class="n">%d</td><td class="n">%d</td><td>%s</td></tr>',
      seq_len(nrow(all_ch)), all_ch$map_url,
      ifelse(is.na(all_ch$address), sprintf("Near %.4f, %.4f", all_ch$lat, all_ch$lon), htmlEscape(all_ch$address)),
      all_ch$streetview_url, all_ch$months_with_requests, all_ch$requests, all_ch$last12, format(all_ch$last_request, "%b %d, %Y")),
      collapse = "")
    loc_title <- sprintf("Ward %d (%s): all chronic rodent locations | %s", w, short_areas, site$title)
    loc_desc  <- sprintf("All %d locations in Ward %d (%s) with rodent requests in 12 or more of the last 24 months, with addresses and map links. Updated monthly.",
                         n_chronic, w, short_areas)
    loc_html <- sprintf('<!doctype html><html lang="en"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>%s</title>
%s
<style>%s .page { min-height: auto; } td:first-child { color: #51606F; }</style></head><body>
<div class="toolbar"><a href="ward-%d.html">Back to the Ward %d report</a>
<button onclick="window.print()">Print / Save as PDF</button></div>
<main class="page">
<header><div><h1>Ward %d: all chronic locations</h1>
<div class="sub">%s</div><div class="sub">%d locations. Data through %s</div></div>
<div class="brand"><b>Chicago Rat Tracker</b><br>%s</div></header>
<p class="fine" style="margin-top:0">Spots about 330 ft across with rodent requests in at least 12 of the last 24 months, sorted by months with requests. Repeated requests in one place suggest baiting alone is not solving the problem there: check garbage carts, alley conditions, vacant lots, and sewers. Each location opens in Google Maps; Street View shows the alley or block.</p>
<table><thead><tr><th>#</th><th>Location</th><th class="n">Months with requests</th><th class="n">Requests, 24 mo</th><th class="n">Last 12 mo</th><th>Last request</th></tr></thead>
<tbody>%s</tbody></table>
<p class="fine">These are 311 rodent requests, not counts of rats. %s%s</p>
</main></body></html>',
      loc_title, head_tags(loc_title, loc_desc, sprintf("ward-reports/ward-%d-locations.html", w), root = "../"),
      report_css, w, w, w, htmlEscape(areas), n_chronic, mon(lm), SITE, all_rows,
      htmlEscape(site$disclaimer), contact_line)
    writeLines(loc_html, file.path(out_dir, sprintf("ward-%d-locations.html", w)))
  }
}
cat("Wrote 50 ward reports to dashboard/ward-reports/\n")

# ---- Address lookup data ------------------------------------------------------------
geo_json <- function(x, keep) {
  f <- tempfile(fileext = ".geojson")
  st_write(x %>% select(all_of(keep)), f, driver = "GeoJSON", quiet = TRUE,
           layer_options = c("COORDINATE_PRECISION=5", "RFC7946=YES"))
  fromJSON(f, simplifyVector = FALSE)
}
w_geo <- geo_json(wshp %>% st_transform(3435) %>% st_simplify(dTolerance = 15) %>% st_transform(4326), "ward")
t_geo <- geo_json(tshp %>% st_transform(3435) %>% st_simplify(dTolerance = 25) %>% st_transform(4326) %>%
                    mutate(id = as.character(TRACT_FULL)), "id")

ward_stats <- tw %>% left_join(ws %>% select(ward, rate_last12, next12, next12_lo80, next12_hi80,
                                             median_days_to_close), by = "ward") %>%
  left_join(ranks, by = "ward") %>%
  transmute(ward, areas = community_areas, last12, prev12, yoy12 = round(yoy12, 1),
            last3, prev3, yoy3 = round(yoy3, 1), rate = round(rate_last12, 1), rank = rate_rank,
            next12 = round(next12), lo = round(next12_lo80), hi = round(next12_hi80),
            days = round(median_days_to_close, 1))
tract_stats <- ts %>% transmute(id = as.character(TRACT_FULL), tract_no, ca = ca_name, ward,
                                last12, prev12, next12 = round(next12),
                                lo = round(next12_lo), hi = round(next12_hi))
# request locations, packed as small integers (1e-4 degrees, about 10 m) to keep the page light:
# latitude = 41.6 + lat / 10000, longitude = -88 + lon / 10000
pts <- function(from, to) {
  d <- req %>% filter(CREATED_DATE_PARSED >= as.POSIXct(from),
                      CREATED_DATE_PARSED < as.POSIXct(to %m+% months(1)))
  list(lat = as.integer(round((d$LATITUDE - 41.6) * 1e4)),
       lon = as.integer(round((d$LONGITUDE + 88) * 1e4)))
}
lookup <- list(
  last3_label = sprintf("%s to %s", format(per$last3[1], "%b"), format(per$last3[2], "%b %Y")),
  wards = w_geo, tracts = t_geo,
  ward_stats = ward_stats, tract_stats = tract_stats,
  pts_now  = pts(per$last3[1], per$last3[2]),
  pts_prev = pts(per$last3[1] %m-% months(12), per$last3[2] %m-% months(12)))
write(toJSON(lookup, auto_unbox = TRUE, digits = NA, dataframe = "rows"), here("data", "lookup.json"))
cat(sprintf("Wrote data/lookup.json (%.0f KB)\n", file.size(here("data", "lookup.json")) / 1024))
