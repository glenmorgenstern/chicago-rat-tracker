# Chicago Rat Tracker

**Live dashboard: https://glenmorgenstern.github.io/chicago-rat-tracker/**

Monthly ward-level maps and 12-month forecasts of 311 rodent baiting and rat complaint requests across Chicago's 50 wards. The dashboard rebuilds itself on the 3rd of each month from the City of Chicago Data Portal.

Built by Glen Morgenstern and Lienne Childs, growing out of our STAT 35800 (Statistical Applications) final project at the University of Chicago.

## What's on the dashboard

- **Address lookup and ward reports:** type a Chicago address on the Summary page to see its ward, community area, census tract, and nearby requests, with a link to a printable one-page report for that ward (`ward-reports/ward-<n>.html`).
- **Summary:** key insights for the month, generated automatically from the dashboard's numbers (written by Claude if an API key is configured, otherwise from a template).
- **Wards:** map of forecast and recent request rates per 1,000 residents, modeled trend, and median days to close, with a sortable table of all 50 wards.
- **Forecasts:** monthly history and 12-month forecast with an 80% range for any ward and citywide, plus a backtest of forecast accuracy.
- **Hotspots:** squares about 1,000 ft on a side showing where requests rose or fell versus the previous year.
- **Tracts:** forecasts for 786 census tracts, a tract leaderboard of the biggest year-over-year changes, and a ward leaderboard counting tracts with more requests than a year ago.
- **Trends:** year-over-year tables by ward and community area for the last 12 and last 3 months.
- **About:** methods and caveats in plain language.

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

## Maintenance

- **If a monthly run fails,** the previous dashboard stays online. Open the failed run on the Actions tab and click "Re-run jobs"; if it fails again, the log shows the error.
- **AI summary (optional):** add an Anthropic API key as the repository secret `ANTHROPIC_API_KEY`. Each month `R/16_insights.R` sends Claude only the computed facts, checks every number in the reply against them, and falls back to the template summary if anything doesn't match or the call fails. Cost is about a cent a month.
- **API token (optional):** a free Data Portal app token stored as the repository secret `SOCRATA_APP_TOKEN` avoids rate limits.
- **Basemap:** maps use Esri World Gray Canvas tiles, which need no key. CARTO tiles now require an API key.
