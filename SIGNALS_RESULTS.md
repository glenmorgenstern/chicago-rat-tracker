# Possible under-reporting flag (`R/21_reporting_signals.R`)

The only place this enters the dashboard is the proactive survey list: a tract in a flagged
ward gets one extra point. It never changes request counts or forecasts, and it can never put
a tract on the list by itself. Results: `output/tables/ward_reporting.csv`; checks:
`output/tables/reporting_validation.csv`.

## The tests (all must pass; recomputed every month)
Window: the most recent 48 complete months, split into an older and a newer 24-month half.
Both move forward each month, so nothing is tied to specific years.

1. Confidently low reporting rate: the upper end of the ward's 95% range is below 0.9 times typical.
2. Consistently low: below typical in both halves, estimated separately.
3. Corroborated by inspectors: rodent evidence in routine restaurant inspections above the citywide rate.
4. Enough data: at least 50 duplicates in the window, 15 in each half, and 25 inspections with rodent evidence.

## How the reporting rate is estimated
For each completed rodent request, count the duplicates the 311 system attached to it while it was
open, and the days it was open. Duplicates ~ negative binomial(mean = rate x days open), with year
effects, an effect for requests filed by an alderman's office (these collect about 3x fewer
duplicates than online or app reports), and a random effect per ward (2023 map, by coordinates).
Method: Liu, Bhandaram & Garg, Nature Computational Science (2024).
Why negative binomial: duplicate counts are overdispersed (Poisson dispersion 2.4); the ranking of
areas is the same (r = 0.99) but Poisson intervals were too narrow.

## This month (window Dec 2022 - Nov 2026)
Flagged: Wards 11, 17, 21. Wards 15, 16, and 18 passed tests 1-3 but did not have enough
duplicates (minimum data rule).

| Check (50 wards) | rho |
|---|---|
| Older half vs. newer half (stability) | +0.65 |
| Reporting rate vs. low social vulnerability | +0.66 |
| Reporting rate vs. requests per inspector finding | +0.27 |
| Inspector-found evidence vs. social vulnerability | +0.84 |

## Why wards, not community areas or tracts
Wards have more data per unit (median about 126 duplicates), which makes estimates more stable over
time than community areas, and they match how aldermen work. Tracts average about 9 duplicates in
five years, too few; tracts take the flag of the ward that holds most of their requests.

## Limits
Assumes the city flags duplicates the same way everywhere and that first reports and duplicates
arrive at the same rate. Restaurant evidence reflects restaurant conditions as well as the
neighborhood, and is mostly mice. The 2011-2018 data is no longer used.
