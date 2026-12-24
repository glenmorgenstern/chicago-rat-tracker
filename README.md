# Chicago Rat Tracker

**Live dashboard: https://glenmorgenstern.github.io/chicago-rat-tracker/**

Monthly ward-level maps and 12-month forecasts of 311 rodent baiting and rat complaint requests across Chicago's 50 wards. The dashboard rebuilds itself on the 3rd of each month from the City of Chicago Data Portal.

Built by Glen Morgenstern and Lienne Childs, growing out of our STAT 35800 (Statistical Applications) final project at the University of Chicago.

## What's on the dashboard

- **Overview:** key insights for the month, address lookup, and the citywide 12-month forecast.
- **Map:** one map with layers for wards (requests, forecast, getting worse fastest, days to close), census tracts (change vs. last year, forecast, survey priority), block-level hotspots, and chronic locations.
- **Wards:** the 12-month forecast for any ward, a table of all 50 wards, a proactive survey list of census tracts to survey before complaints arrive (Survey first, Survey next, Watch list) (with reasons, survey stops, and a CSV download), and links to printable one-page ward reports (`ward-reports/ward-<n>.html`) with each ward's open backlog and chronic locations.
- **Trends:** year-over-year tables by ward, community area, and census tract, and wards ranked by rising tracts.
- **Hotspot changes and "what changed":** chronic locations tracked as new, emerging, persistent, or improving (Map overlay; Trends > Hotspot changes), and a monthly "what changed" summary on the Overview and in each ward report. Monthly snapshots in `data/snapshots/` make the month-to-month comparisons possible.
- **Possible under-reporting flag:** wards where several independent signals suggest requests understate rodent activity get one extra point on the proactive survey list. See `SIGNALS_RESULTS.md`.
- **About** (the info button): methods and caveats in plain language.

**These are requests, not rats.** A ward can have more requests because residents report more often, not only because it has more rats. Use the figures alongside inspection data and crew knowledge.

## How it works

1. `R/00_fetch_new_data.R` pulls new rodent requests from the Data Portal API and appends them to `data/requests.rds`. It re-pulls the last 90 days each time so recently closed requests get their updated status.
2. `R/08_ward_crosswalk.R` assigns every request to the 2023 ward map from its coordinates (about 16% of pre-redistricting requests carry a different ward in the city's own field) and allocates census-tract population and social vulnerability to wards by land area.
3. `R/09_ward_forecast.R` fits a negative binomial mixed-effects model (seasonal month effects, a citywide trend, and a level and trend for each ward, with population as an offset), backtests it on the most recent 12 months, and produces 12-month forecasts.
4. `R/10_tract_panel.R` and `R/14_tract_forecast.R` build the census-tract panel and fit a tract model (a level and trend per tract plus a monthly shock shared within each community area) for the Tracts tab. `R/15_trends.R` builds the year-over-year tables.
5. `dashboard/index.qmd` renders the dashboard with Quarto.
6. `.github/workflows/update-dashboard.yml` runs all of the above monthly with GitHub Actions, commits the updated data, and publishes to GitHub Pages.

## The original analysis

The STAT 35800 project modeled monthly requests across Chicago's 77 community areas from January 2022 to October 2026. Main findings:

- Random intercepts and slopes by community area roughly halved out-of-sample forecast error compared with models without them.
- Social vulnerability did not explain differences in request levels, but more vulnerable areas saw faster declines in requests over time.
- Lincoln Park's requests rose about 4% per year while most areas fell, but its trend ranked around 16th of 77, so it was not an outlier.

Scripts `R/01` through `R/07` reproduce that analysis (`run_all.R` runs them in order). Results are summarized in `RESULTS.md`, with figures and tables in `output/`.

| Script | What it does |
|---|---|
| 01_svm_crosswalk.R | Tract SVM to 77 community areas (population-weighted, age 15+) |
| 02_build_panel.R | Balanced 77 x 58 area-month panel |
| 03_maps.R | Choropleths, SVM scatter, Lincoln Park zoom-in |
| 04_models.R | Nested model sequence M0-M6, BIC, mixture chi-square LRTs, SVM domains |
| 05_lincoln_park.R | Lincoln Park trend rankings, interrupted time series, sensitivity checks |
| 06_forecast_diagnostics.R | Residual autocorrelation; out-of-sample forecast comparison |
| 07_ar1_sensitivity.R | AR(1) versions of the final models |

## Data sources

- [311 Service Requests](https://data.cityofchicago.org/Service-Requests/311-Service-Requests/v6vf-nfxy), City of Chicago Data Portal, filtered to rodent request types with duplicates removed
- Boundaries - Census Tracts - 2020, and Boundaries - Wards (2023-), City of Chicago Data Portal
- Social Vulnerability Metric (SVM Atlas), tract level, based on the 2019-2023 American Community Survey

## Repository layout

```
R/                 analysis (01-07), dashboard pipeline (00, 08-10, 14, 15), and
                   experimental tract backtests (11-13; see TRACT_RESULTS.md)
dashboard/         Quarto dashboard source
data-raw/          original inputs, never modified by code
data/requests.rds  running request file, updated monthly by the workflow
output/            figures and tables
run_all.R          reproduces the STAT 35800 analysis
run_dashboard.R    fetches new data and rebuilds the dashboard
```

## Running it locally

Requires R 4.3 or later, [Quarto](https://quarto.org), and these packages:

```r
install.packages(c("tidyverse", "lubridate", "sf", "glmmTMB", "lme4", "httr2", "here",
                   "leaflet", "plotly", "DT", "htmlwidgets", "hexbin", "patchwork", "spdep"))
```

Open `STAT35800.Rproj`, then run `source("run_dashboard.R")`. Set `Sys.setenv(SKIP_FETCH = "1")` first to rebuild from existing data without calling the API. The dashboard is written to `dashboard/_site/index.html`.

Pull before you start working: the workflow commits new data every month.

## Public website settings

`R/site_config.R` holds the public settings: the site address, an optional contact email, the Google Search Console verification code, and an optional GoatCounter code for visitor counts. Every run rebuilds the page descriptions, link previews, favicon, `sitemap.xml`, and `robots.txt` from it (`R/20_site_meta.R`).

**Custom domain (when ready):** buy the domain (turn on auto-renew), add the DNS records from GitHub's "Managing a custom domain for your GitHub Pages site" guide, then Settings > Pages > Custom domain, and tick Enforce HTTPS. Change `url` in `R/site_config.R` to the new address. The github.io address keeps working and redirects.

**Google Search Console:** add the site as a URL-prefix property, choose the HTML tag verification method, paste its `content` value into `google_site_verification`, commit, run the workflow, then click Verify and submit `sitemap.xml`.

## Maintenance

- **Street addresses (one time):** run `source("R/00b_backfill_addresses.R")` once, then commit `data/requests.rds`, so chronic locations are labeled with addresses. New requests get addresses automatically.

- **If a monthly run fails,** the previous dashboard stays online. Open the failed run on the Actions tab and click "Re-run jobs"; if it fails again, the log shows the error.
- **AI summary (optional):** add an Anthropic API key as the repository secret `ANTHROPIC_API_KEY`. Each month `R/16_insights.R` sends Claude only the computed facts, checks every number in the reply against them, and falls back to the template summary if anything doesn't match or the call fails. Cost is about a cent a month.
- **API token (optional):** a free Data Portal app token stored as the repository secret `SOCRATA_APP_TOKEN` avoids rate limits.
- **Basemap:** maps use Esri World Gray Canvas tiles, which need no key. CARTO tiles now require an API key.
