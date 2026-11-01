# CCUI v2 real-time fixed-baseline series

Generated: 2026-11-01 17:12:57 UTC

## Construction

Calibration window: **2014-10-01 through 2019-10-01** (quarter-start dates; 2014Q4–2019Q4).

Within that fixed window, z-score the mean job-loss expectation, mean job-finding expectation, and short-term inflation uncertainty separately. Form household risk as `0.4 z(loss) - 0.4 z(finding) + 0.2 z(inflation uncertainty)`, then standardize that composite over the same window. Standardize the natural log of quarterly Canadian EPU over the same window. The model-input scale is `0.5 household_risk_z + 0.5 epu_z`; the display scale is `100 + 10 × model-input scale` (100 is the baseline-period mean and 10 points represent one composite-z unit).

The survey component is already quarterly. Monthly EPU is averaged only for complete quarters; quarterly EPU data are aligned to quarter-start dates. Sample standard deviations (`n - 1`) are used throughout.

## Baseline calibration statistics

| Component | Baseline observations | Mean | Sample SD |
|---|---:|---:|---:|
| Mean job-loss expectation | 21 | 8.48174603 | 5.33894825 |
| Mean job-finding expectation | 21 | 47.30111111 | 7.32578773 |
| Inflation uncertainty | 21 | 1.86619048 | 0.07800488 |
| Weighted household-risk composite | 21 | 0.00000000 | 0.54154082 |
| Log EPU | 21 | 5.52971363 | 0.27863844 |

## Caveats

This is a fixed-baseline index built from the latest processed survey and EPU files, not a fully vintage-clean historical real-time reconstruction. The household/labour survey begins in 2014Q4, so the fixed calibration is short. The 0–100 presentation scale is not bounded and can be below 0 or above 100. Scenario inputs use the unbounded composite-z scale; avoid interpreting the display score as a probability.
