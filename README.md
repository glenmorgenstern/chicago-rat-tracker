# Rats! Modeling Chicago 311 rodent-baiting requests
STAT 35800 final project, Lienne Childs and Glen Morgenstern.

## Layout
```
data-raw/   inputs (311 extract, tract SVM, 2020 tract boundaries) - not edited by code
data/       derived data (ca_svm.rds, ca_shapes.rds, panel.rds) - regenerated
R/          numbered scripts, run in order
output/     figures/, tables/ (commit these), models/ (cached fits, git-ignored)
run_all.R   runs everything
```

## Scripts
| Script | What it does |
|---|---|
| 01_svm_crosswalk.R | Tract SVM to 77 community areas (pop-weighted, 15+); dissolves tracts into CA polygons |
| 02_build_panel.R | Balanced 77 x 58 area-month panel, offset, SVM, LP flag, no-Alderman counts |
| 03_maps.R | Per-capita and SVM choropleths, % change map, SVM scatter, Lincoln Park zoom-in |
| 04_models.R | M0-M6 sequence, BIC, chi-bar-square LRTs, variance explained, SVM domains |
| 05_lincoln_park.R | BLUP ranking, placebo ranking of area trends, ITS level shifts, Alderman sensitivity |
| 06_forecast_diagnostics.R | Residual autocorrelation; train 2022-25 / test Jan-Oct 2026 forecasts |
| 07_ar1_sensitivity.R | M4/M5 with AR(1) within-area errors |

## Requirements
R >= 4.3; packages: tidyverse, lubridate, glmmTMB, MASS, sf, patchwork, hexbin, here.
Open the project from the repo root (the `.here` file anchors paths).

## Working together
Each person owns different scripts to avoid merge conflicts. Pull before you start,
commit small, and do not commit `output/models/` (fits are cached locally and rebuilt by `run_all.R`).

## Chicago Rat Tracker: ward dashboard (monthly auto-update)
| File | What it does |
|---|---|
| R/00_fetch_new_data.R | Pulls new rodent requests from the Chicago Data Portal API and appends them to `data/requests.rds` (re-pulls the last 90 days to catch status changes) |
| R/08_ward_crosswalk.R | Assigns every request to a 2023 ward from its coordinates; allocates tract population and SVM to wards by land area |
| R/09_ward_forecast.R | Ward-month panel, 12-month backtest, 12-month forecast with 80% ranges, ward summary, hotspot grid |
| dashboard/index.qmd | Quarto dashboard: ward map, forecasts, hotspots, methods |
| run_dashboard.R | Runs the three scripts and renders the dashboard (`SKIP_FETCH=1` to skip the API call) |
| .github/workflows/update-dashboard.yml | Runs `run_dashboard.R` on the 3rd of each month and publishes to GitHub Pages |

### One-time setup on GitHub
1. Push the repo, including `data/requests.rds`.
2. Settings > Pages > Source: **GitHub Actions**.
3. Optional: get a free app token on the Chicago Data Portal (sign in > Developer Settings), then add it under Settings > Secrets and variables > Actions as `SOCRATA_APP_TOKEN`.
4. Actions tab > "Update Chicago Rat Tracker" > **Run workflow** for the first build. The dashboard URL appears in the run summary (usually `https://<user>.github.io/STAT35800/`).

### Before the first real run
Check the filters in `R/00_fetch_new_data.R` (request type and duplicate flag) against the cleaning you used for the original extract. Then run `Rscript run_dashboard.R` locally once and compare the new months to the old ones.
