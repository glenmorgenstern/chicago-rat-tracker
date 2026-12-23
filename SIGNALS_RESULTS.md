# Second signals and reporting rates (`R/21_reporting_signals.R`)

Data: `R/00c_fetch_signals.R` (one-time full pull; the monthly update refreshes the
restaurant inspections and 311 duplicates). Results by community area are in
`output/tables/ca_signals.csv`; the checks below are in `output/tables/reporting_validation.csv`.

## What the data contain (2022 onward unless noted)
- 41,776 routine ("Canvass") restaurant inspections; 1,796 (4.3%) recorded rodent evidence
  in violation 38 notes, mostly mice; 305 mention rats specifically.
- 225,909 completed 311 rodent requests, which collected 7,399 duplicate reports while open
  (median time open: 5 days).
- 2011-2018: 319,187 requests from the old 311 system, with crew-recorded findings.

## Reporting rate (duplicate method, Liu, Bhandaram & Garg 2024)
Community areas differ substantially in how readily residents report: the area effects have
a standard deviation of 0.31 on the log scale (roughly +/-35%). Estimates run from 0.56 times
the typical rate (Chicago Lawn) to 1.9 times (Douglas). 24 of 77 areas report less readily
than typical with 90% confidence; Lincoln Park reports about 1.4 times as readily.

## How the reporting rate is estimated
For every completed rodent request since 2022 (the "first report" of a problem), count the
duplicates the 311 system attached to it while it was open, and the days it was open.
Model: duplicates_i ~ Poisson(lambda_area x days_open_i), with log(lambda_area) = year effect +
community-area random effect (glmmTMB). The area effect, rescaled so the population-weighted
average is 1, is the relative reporting rate. Random effects shrink areas with little data
toward the citywide average; the 90% ranges come from each effect's conditional variance.
Adjusted requests = requests per resident / relative reporting rate.

Assumptions and limits:
- The city flags duplicates the same way in every area and for every way of reporting.
- First reports arrive at the same rate as later duplicates (the core assumption of the method).
- Dividing by the reporting rate is exact only when most problems go unreported. If problems
  usually get reported anyway, the adjustment overcorrects, so treat the adjusted numbers as an
  upper-end correction.

The 2011-2018 data are used ONLY to check the estimate, never to compute it. Different 311 system
(replaced in December 2018), no link from a duplicate to its original request (so its exposure is
approximated by total days open per area), and a decade of neighborhood change. Community areas,
not wards, are compared because their boundaries have not changed.

## Validation (Spearman correlations across the 77 community areas)
| Check | rho | p |
|---|---|---|
| Reporting rate 2022+ vs. the same estimate from 2011-2018 | +0.36 | 0.001 |
| Reporting rate vs. low social vulnerability | +0.40 | <0.001 |
| Reporting rate vs. requests per unit of inspector-found evidence | +0.31 | 0.006 |
| 2011-2018 reporting rate vs. share of requests where crews found rats | +0.07 | 0.54 |

Three of four checks support the estimate: it is stable over a decade, it is lower in more
vulnerable areas (as prior research predicts), and areas that report more readily file more
requests for each rodent finding by inspectors. The crew-findings check did not: crews
recorded rats at most premises they visited everywhere (67-85% of requests by year), so that
field barely distinguishes areas.

## The headline
Rodent evidence in routine restaurant inspections rises steeply with social vulnerability
(rho +0.75), while 311 requests per resident do not (rho -0.13). Adjusting requests for
reporting rates removes most of that gap. This is consistent with under-reporting in more
vulnerable areas. Caveat: restaurant evidence also reflects restaurant conditions, which may
themselves vary with neighborhood income, so it is a second signal, not ground truth.

## Not yet done
- The survey list and forecasts still use unadjusted requests. A natural next step is an
  optional "under-reported area" reason in the survey list.
- Building violations (5,387 rodent-related since 2022) are pulled but not used: 86% come
  from complaint-driven inspections, so they mostly repeat the complaint signal.
