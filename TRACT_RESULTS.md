# Tract-level spatial models: experimental results

Scripts: `R/10_tract_panel.R` (panel + spatial structure), `R/11_tract_backtest.R` (models + backtest).
Nothing here touches the dashboard. Run `Rscript R/10_tract_panel.R`, then
`Rscript R/11_tract_backtest.R 1` and `Rscript R/11_tract_backtest.R 2` (one per test window;
fits are cached in `output/models/`, and the script resumes if interrupted).
Extra packages: `mgcv` (ships with R), `spdep`.

## Data
786 census tracts x 58 months (Jan 2022 - Oct 2026); 99.8% of requests fall in a modeled tract.
15.7% zero tract-months, mean 4.8 requests. Queen neighbors: median 7 per tract.

## Spatial correlation is strong
| What | Moran's I | p |
|---|---|---|
| Tract random intercepts (levels), iid model | 0.56 | ~0 |
| Tract random slopes (trends), iid model | 0.12 | ~0 |
| Monthly training residuals, iid model | mean 0.08 | p < 0.05 in 35 of 46 months |
| Monthly training residuals, space-time model | mean -0.01 | p < 0.05 in 3 of 46 months (chance) |

Levels and trends cluster, and so do month-to-month shocks. A shared shock for each
community area in each month removes the residual space-time clustering.

## Backtest: forecasts scored at the ward-month level
Two non-overlapping 12-month test windows (Nov 2024 - Oct 2025 and Nov 2025 - Oct 2026);
tract forecasts summed to wards by each tract's share of training requests in each ward.
Point forecast = predictive median. Averages over both windows:

| Model | MAE | RMSE | 80% coverage | 80% width | Citywide error* |
|---|---|---|---|---|---|
| Dashboard ward model (W_dashboard) | 16.3 | 26.7 | 80% | 51 | +1.7% |
| Ward model, mgcv (W_gam) | 16.3 | 26.2 | 78% | 47 | +1.0% |
| Tract, iid (T_iid) | 16.0 | 26.2 | 60% | 32 | +5.4% |
| Tract, nested in community areas | 16.3 | 27.0 | 60% | 32 | +5.4% |
| Tract, spatial MRF (BYM-style levels + trends) | 16.6 | 27.6 | 60% | 32 | +5.5% |
| **Tract, space-time (T_spacetime)** | **15.6** | **24.8** | 68% | 38 | +3.3% |

*Mean of simulated draws. Plug-in point forecasts for T_spacetime: +0.3% and +2.6%
citywide in the two windows, comparable to the dashboard model (+0.5%, +2.9%).

T_spacetime is the best point forecaster in BOTH windows (MAE -4%, RMSE -7% vs the dashboard).

## Interpretation
1. Static spatial smoothing (the MRF) does not help: with ~4 years per tract, each
   tract's level is already well estimated. Spatially smoothed TRENDS made forecast
   errors more clustered in the 2024-25 window (they extrapolate regional trends too far).
2. Without shared shocks, summed tract forecasts are badly overconfident at the ward
   level (60% coverage of an 80% interval): tract deviations are correlated in space
   and time, so they do not cancel when summed.
3. The space-time term fixes most of that and improves accuracy. Its ward intervals are
   still too narrow (68%) because the simulation holds each tract's own level and trend
   at their estimates. Next step: include tract random-effect uncertainty, or calibrate
   the intervals empirically against the backtest.
4. Forecast errors still cluster in space (Moran's I 0.06 and 0.28 by window), so regional
   departures from trend remain the main unexplained structure.

## Recommendation
Promising as an ADDITION: tract-level forecasts from T_spacetime, summed to wards, are
slightly more accurate than the current model. Before putting them on the dashboard:
fix interval calibration (point 3), then consider a tract-level forecast map.

## ZIP codes: not recommended as a modeling unit
- Resolution: 59 ZIPs, about the same as 50 wards, so no gain in detail; 8 ZIPs have
  fewer than 100 requests (edge ZIPs mostly outside the city).
- The ZIP field is missing for 24% of requests, and missingness depends on how people
  report (83% missing from the mobile app vs about 8% by phone or web) and swings by
  year (10% in 2022, 40% in 2023). Modeling on that field would bake in reporting artifacts.
- ZIPs are mail routes, not neighborhoods: they cross city limits and change.
- Better use: a presentation layer ("enter your ZIP"), by assigning requests to ZIP
  boundaries from coordinates or summing tract forecasts to ZIPs with the Census
  tract-to-ZCTA relationship file.

## Fixing the narrow ranges (`R/12_tract_intervals.R`)
Run: `Rscript R/12_tract_intervals.R fit 1`, `... fit 2` (about 90 s each), then `... score`.

Ward-month results, both test windows (2025-26 / 2024-25):

| Variant | MAE | RMSE | 80% coverage | 80% width |
|---|---|---|---|---|
| Dashboard ward model | 15.1 / 17.5 | 23.3 / 30.1 | 82% / 80% | 50 / 51 |
| Space-time, iid shocks (from 11) | 14.3 / 16.8 | 21.9 / 27.7 | 70% / 67% | 38 / 39 |
| + tract RE uncertainty | 14.3 / 16.9 | 22.1 / 28.0 | 73% / 68% | 40 / 41 |
| AR(1) shocks | 14.2 / 15.7 | 21.4 / 22.8 | 72% / 80% | 40 / 58 |
| **AR(1) shocks + RE uncertainty** | **14.2 / 16.1** | **21.3 / 23.2** | 74% / 81% | 41 / 61 |

Cross-calibrated (widening factor chosen on the other window): iid-shock model
reaches 82% / 78% coverage at width 50 / 49; AR(1) models 72-74% / 85-86%.

Findings:
1. Tract random-effect uncertainty helps only a little (+1 to +3 points of coverage):
   tract-level errors are mostly independent, so they largely cancel in ward totals.
2. The main missing piece was PERSISTENCE. Neighborhood shocks carry over from month to
   month (AR(1) correlation 0.58 in one window, 0.97 in the other). Starting forecasts
   from the latest estimated shock and letting it decay also improves accuracy: RMSE
   -17% and MAE -7% vs the dashboard model, averaged over both windows, with similar
   average interval width (51 vs 51) and average coverage of 77%.
3. The AR(1) parameters differ a lot between windows (shock SD 0.23 vs 0.64), so
   interval width is unstable and two windows are too few to calibrate reliably.
   Empirical calibration works well for the simpler iid-shock model.

Recommendation: AR(1) shocks + RE uncertainty is the best candidate. Before adding it
to the dashboard, backtest on more forecast origins (e.g. every 3 months) to check that
coverage holds and to calibrate if needed.

## Rolling backtest (`R/13_rolling_backtest.R`, shared code in `R/tract_helpers.R`)
Seven 12-month forecasts, one starting every 3 months from May 2024 to Nov 2025, each
refit on all earlier data. Scored per ward-month. Run `fit`, `score`, then `summarize`
(repeat `fit`/`score` until they report nothing remaining; each pass stops after ~4 min).

| Model | MAE | RMSE | 80% coverage (range over origins) | Width | Beats dashboard MAE |
|---|---|---|---|---|---|
| Dashboard ward model | 16.8 | 28.4 | 80% (78-82%) | 51 | - |
| Tract, iid shocks | 16.2 | 26.6 | 68% (63-72%) | 39 | 5 of 7 |
| Tract, iid shocks, forward-calibrated | 16.2 | 26.6 | **84%** | 53 | 5 of 7 |
| Tract, AR(1) shocks + uncertainty | 16.3 | **25.2** | 77% (73-82%) | 53 | 6 of 7 |

Forward calibration = widen each origin's ranges by the factor that would have produced
80% coverage on earlier forecasts whose 12 months had fully finished (usable in practice).

By horizon (AR(1) model): coverage 76% at 1-3 months ahead, 78% at 10-12 months.
Drawing the latest neighborhood shock from its uncertainty raised short-horizon
coverage from 73% to 76%.

### What the rolling backtest adds
1. Both tract models beat the dashboard model on accuracy in most forecast windows:
   about 3-4% lower MAE, 7-11% lower RMSE. Gains are consistent but modest.
2. The AR(1) model is fragile with short training data. For the three 2024 forecast starts
   (2.3-2.8 years of history) it estimated near-random-walk shocks (rho 0.97, SD 0.64),
   carried a recent high month forward, and overpredicted citywide totals by 12-22%. With
   3+ years of history (2025 starts) its estimates settle (rho about 0.6, SD about 0.23) and
   overprediction drops to 1-5%.
3. The iid-shock model is stable across all windows, and simple forward calibration
   brings its ranges to the target at the same width as the dashboard's.

### Recommendation
For a dashboard ADDITION now: the tract iid-shock model with forward-calibrated ranges.
It is more accurate than the current model, honestly calibrated, and stable. Revisit the
AR(1) model as more history accumulates (or constrain rho / add community-area trends),
since it has the best RMSE once trained on 3+ years.
Note: simulated means of the tract models still run 1-5% above citywide totals in the 2025
windows; use the median as the point forecast, as these scores do.
