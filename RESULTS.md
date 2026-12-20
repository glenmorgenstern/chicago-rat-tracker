# Results summary (run of 2026-12-07)

All numbers come from `output/tables/`. Rate ratios (RR) are per-capita because every model uses `offset(log(pop15))`. Time is measured in years and centered at the panel midpoint.

## Data and crosswalk
- The panel has 77 areas × 58 months = 4,466 area-months and 221,024 requests (Jan 2022 – Oct 2026). Only 59 cells are zero. The monthly mean is 49.5 and the variance is 2,317.
- The city file has 789 Chicago 2020 tracts, and 786 matched an SVM score. Three have no score (the O'Hare and Midway airport tracts and one Grand Boulevard tract). 41 tracts are missing some items, and none are suppressed.
- **8 populated South Side tracts have a blank community area in the city's tract file.** Each was assigned to the community area holding the majority of 311 requests geocoded inside it; in every case that majority is 98–100%. See `unassigned_tract_fixes.csv`.
- Community-area SVM is the population-weighted mean (age 15+) of tract scores. It ranges from −1.46 to 1.52. Lincoln Park is −1.38, the 2nd least vulnerable area.

## Social vulnerability (professor's suggestion)
- **SVM does not explain levels.** Spearman ρ between SVM and per-capita request rate is −0.12. In M3, the SVM rate ratio is 0.97 (95% CI 0.84–1.13, p = 0.70), and SVM explains **0.2%** of between-area intercept variance (σ_int = 0.667 → 0.666).
- **SVM does predict trends.** The SVM × time rate ratio is 0.979 per SD per year (p = 0.030), so more vulnerable areas are declining faster. This interaction explains 7.4% of random-slope variance. It holds with AR(1) errors (p = 0.014; LRT p = 0.016). BIC is roughly indifferent: M4 is preferred over M5 by 3.8 points, and M4_ar1 over M5_ar1 by 3. AIC and LRT favor including it. Report both criteria.
- **Domains, exploratory.** Each domain was fit one at a time in the random-intercept model. Education has a rate ratio of 1.17 (p = 0.038, Bonferroni-adjusted p = 0.19). The other domains are null, and none survives correction.
- **Interpretation.** 311 counts reflect rats × willingness to report. The null level effect plus a modest trend effect fits a story where reporting behavior and infestation offset each other across the vulnerability gradient. Make this a discussion point.

## Model sequence (feedback: use BIC, or mixture χ² for variance components)
| Model | Adds | BIC | ΔBIC |
|---|---|---|---|
| M0 | Poisson GLM | 99,354 | 65,572 |
| M1 | NB GLM | 40,154 | 6,372 |
| M2 | + random intercept | 34,092 | 310 |
| M3 | + SVM | 34,100 | 318 |
| M4 | + random slope | **33,782** | 0 |
| M5 | + SVM × time | 33,786 | 3.8 |
| M6 | + LP, LP × time | 33,802 | 20.4 |
| M5_ar1 | M5 + AR(1) within area | **33,413** | (−373 vs M5) |

- The Poisson Pearson dispersion is 19.4, so a negative binomial model is clearly needed.
- The random intercept test (mixture 0.5χ²₀ + 0.5χ²₁) gives LR = 6,070 and p ≈ 0.
- The random slope test (mixture 0.5χ²₁ + 0.5χ²₂) gives LR = 335 and p ≈ 1e−73.
- The citywide trend is a rate ratio of 0.966 per year (−3.4%/yr, p < 0.001). Area slopes have SD 0.078, with intercept–slope correlation −0.16.
- M5 Pearson residuals have lag-1 autocorrelation ≈ 0.20. The AR(1) model estimates ρ = 0.59 and improves BIC by 373. Its fixed effects are essentially unchanged (`ar1_comparison.csv`). **Recommend M5_ar1 as the final model** and present M5 as the main interpretable fit.

## Lincoln Park
- In M6, LP × time has a rate ratio of 1.03 (p = 0.72). Lincoln Park is a single unit, so in a random-slopes model this coefficient is identified only relative to the random-slope distribution; its SE (0.085) is roughly σ_slope. Explain this in the report. It is why the ranking analyses below are the real test.

| Analysis | LP value | LP rank of 77 | Rank-based p |
|---|---|---|---|
| A1: BLUP slope deviation net of SVM×time (M5) | +0.026 | 32 | 0.42 |
| A2: M5 total implied trend | +3.5%/yr | 14 | 0.18 |
| B: Unpooled area trend (placebo) | +3.8%/yr | 16 | 0.21 |
| C: ITS level shift from Jan 2023 | +2.6% | 35 | 0.45 |
| C: ITS level shift from Apr 2026 | +7.0% | 40 | 0.52 |
| D: Unpooled trend, no Alderman requests | +3.3%/yr | 23 | 0.30 |

- **Conclusion.** Lincoln Park really is rising (+3.8%/yr) while the median area falls (−3.2%/yr). However, 27 of 77 areas have positive trends, and LP sits in the top fifth but is not an outlier. There is no detectable jump after the 2023 or spring-2026 break dates. The EDA contrast (+23% vs −10%) is LP against the city average, and it disappears once LP is compared with the distribution of individual areas.
- The fastest-rising areas are O'Hare (+27%/yr, small population), Hyde Park, East Side, Lincoln Square, and Beverly.
- The zoom-in map shows a new 2026 hotspot at the southwest edge of Lincoln Park. If the operation's location is known, a sub-area or point-level analysis is a natural "future work" item.

## Forecasting (train 2022–2025, test Jan–Oct 2026)
| Model | MAE | RMSE | Area-total MAPE | Citywide error |
|---|---|---|---|---|
| Poisson GLM | 21.8 | 32.2 | 90.8% | −4.3% |
| NB GLM | 21.7 | 32.2 | 89.4% | −5.7% |
| NB random intercept | 11.7 | 18.9 | 20.5% | −6.4% |
| + SVM | 11.7 | 18.9 | 20.5% | −6.4% |
| + random slope | 10.5 | 16.2 | 21.1% | −4.5% |
| + SVM × time | 10.5 | 16.3 | 21.0% | −4.3% |

Random effects roughly halve the forecast error. Random slopes improve it further, and SVM adds essentially nothing to prediction.

## Still to do
- Write-up, and choose which figures go in the body (aim for about 6) versus the appendix.
- Optional: extend the date range back to Dec 2018 from your raw export. Edit the start date and month grid in `02_build_panel.R`, and revisit the 2022-vs-2026 comparison in `03_maps.R`. Add a COVID-2020 indicator if you do.
- Optional: AR(1) version of the forecast comparison.
