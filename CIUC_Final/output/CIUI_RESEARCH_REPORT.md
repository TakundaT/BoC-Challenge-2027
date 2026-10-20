# Canadian Investment Uncertainty Index - Run Report

**Generated:** 2026-10-18 20:06 EDT
**R environment:** R version 4.6.1 (2026-06-24)
**Latest complete index quarter:** 2026Q2
**Observed index score:** 98.77 / 100
**Standardized index for regressions:** 6.5799 reference SD
**Change since prior complete quarter:** 0.88 score points
**Historical interpretation:** Very elevated (above +2 reference SD)

> Model specification: equal-weight Canadian Economic Policy Uncertainty
> and Canada World Uncertainty Index. This is a working EPU-WUI proxy;
> the originally proposed Canadian VIXI/BLP-based index is NOT available.
> Figures have presentation-style titles; that does not imply VIXI was acquired.

## 1. What the number means

The 0-100 reading places combined uncertainty in a fixed historical reference
scale. 50 is the transformed baseline composite mean; around 66.08 and 79.14
correspond to +1 and +2 fixed-baseline composite standard deviations.
Values are **not probabilities**, **not percent of firms uncertain**,
**not predicted investment declines**, and not a causal estimate.
The separate `ciui_z` is the preferred regression input, not the 0-100 display score.

## 2. The latest quarter: every calculation step

1. Take three valid monthly Canadian EPU readings and average: **748.88655**. Months observed: 3.
2. Take `ln(EPU quarter mean)`: **6.61859**.
3. Standardize log EPU on 2004Q1-2019Q4: **2.70417**.
4. Take quarterly Canada WUI: **1.902009**.
5. Transform `ln(1+WUI)`: **1.06540**.
6. Standardize the log WUI on 2004Q1-2019Q4: **8.10032**.
7. EPU contribution = 0.5 x z(EPU) = **1.35208**; WUI contribution = 0.5 x z(WUI) = **4.05016**.
8. Raw composite = sum of contributions = **5.40224**.
9. Divide by fixed baseline composite SD (0.821026) = **6.57987** reference SD.
10. Display score = `100/(1 + exp(-CIUI_z / 1.5))` = **98.771** / 100.
11. Exact point attribution from 50 (two-input Shapley): EPU **13.677** points; WUI **35.094** points. These sum with 50 to the final score.
12. Historical rank versus the 64 baseline quarters: **100.0** percentile (empirical rank, NOT probability).

## 3. Recent observations (reported input levels and transformed values)

| Quarter | EPU | WUI | EPU_z | WUI_z | CIUI_z | CIUI_0_100 |
|---|---|---|---|---|---|---|
| 2024Q3 | 255.908 | 0.199 | 0.897 | 0.313 | 0.737 | 62.042 |
| 2024Q4 | 435.518 | 0.276 | 1.792 | 0.864 | 1.617 | 74.616 |
| 2025Q1 | 1273.911 | 0.679 | 3.598 | 3.280 | 4.189 | 94.228 |
| 2025Q2 | 1220.175 | 0.916 | 3.526 | 4.444 | 4.854 | 96.216 |
| 2025Q3 | 936.431 | 1.366 | 3.080 | 6.303 | 5.714 | 97.832 |
| 2025Q4 | 841.972 | 1.383 | 2.901 | 6.365 | 5.643 | 97.729 |
| 2026Q1 | 876.875 | 1.415 | 2.970 | 6.481 | 5.755 | 97.889 |
| 2026Q2 | 748.887 | 1.902 | 2.704 | 8.100 | 6.580 | 98.771 |

## 4. Source frequency, changes and uses

| Input | Frequency | Role | Status |
|---|---|---|---|
| Canadian EPU | Monthly to quarterly | 50% of index | Workbook frozen |
| Canada WUI | Quarterly | 50% of index | FRED_SNAPSHOT_FROZEN_WITH_NEW_UNREVIEWED_QUARTERS |
| Canadian VIXI | Daily - not obtained | Future core component | Unavailable |
| BLP subjective uncertainty | Monthly - not obtained | Future extended component | Unavailable |
| BOS investment intentions | Quarterly | External validation | Workbook frozen |
| Real investment growth | Quarterly | Validation outcome | Workbook frozen |
| Team CCUI | Quarterly | Peer index comparison | Bundled/team snapshot |

Detailed source lineage: `output/tables/ciui_data_sources_and_transformations.csv`.
The full observation-by-observation math is in
`output/tables/ciui_quarterly_score_decomposition.csv`.
Exact baseline means/SDs and the scaling divisor:
`output/tables/ciui_final_model_parameters.csv`.
Annual score summaries and the ten highest/lowest quarters:
`output/tables/ciui_annual_summary.csv`, `ciui_top_ten_quarters.csv`
and `ciui_bottom_ten_quarters.csv`.

### Data management safeguards

- EPU: all three distinct months must be positive and unflagged; quarantine
  prevents unverified September 2026 from entering Q3 2026.
- WUI: 64 complete training quarters required; quarterly values cannot be negative.
- Both transformations use **fixed sample mean and sample SD** from 2004Q1-2019Q4.
- WUI source is the dated FRED research snapshot unless an explicitly approved
  replacement is supplied. Online downloads are staged; source revisions audited.
- BOS and investment histories are **current-vintage workbook extracts**.
- There is no automatic imputation, hidden source substitution or reweighting.
- No data are extrapolated into the current incomplete or missing quarter.

## 5. Historical validation (descriptive)

- Prototype vs BOS investment intentions: r=0.04, n=90
- Prototype vs investment growth: r=-0.09, n=90
- Prototype vs intellectual property investment: r=0.03, n=90

Additional analyses are in `output/tables`: component correlations, 8-quarter
rolling correlations, historical mean-shift candidates, lead correlations,
weight sensitivity and expanding-window pseudo-out-of-sample metrics.
Breakpoints selected by BIC are not significance tests.
The forecast exercise uses current-vintage data and is not a
release-calendar-correct real-time backtest.

## 6. How to use this in the team's investment equation

Use `data/processed/CIUI_FOR_TEAM.csv` and join on the `quarter` column.
Use `ciui_z` or `ciui_z_lag1`, **not** the 0-100 presentation score.
For an explanatory contemporaneous regression use `ciui_z` only if release
timing is defensible. For forecasting prefer lagged, actually published inputs.
The teammate's older uncertainty regressor was `EPU/100`; replacing it with
CIUI standardized units requires **re-estimating the coefficient and the model**.
A one-unit difference in CIUI_z is one reference-period SD, not one percent.
Avoid summing CIUI with CCUI or inserting 0-100 display scores into equations
without re-estimation and a clear rationale.

## 7. Graphs, presentation and comparison

All figures are generated anew in `output/figures/`.
Use `output/tables/figure_manifest.csv` to locate them.
CCUI's 0-100 min-max scale and CIUI's fixed logistic scale are not numerically
interchangeable. The common-baseline comparison chart re-standardizes both
only for comparing trends; it does NOT redefine the published CIUI or CCUI.

## 8. Unresolved limitations

- The Canadian S&P/TSX 60 VIXI index is missing from the licensed local inputs;
  the original Canadian financial-market core specification cannot yet run.
- A public BLP subjective-uncertainty aggregate has not been identified.
- WUI and EPU are both text-based, so their combination may overweight narrative
  uncertainty instead of firms' perceived investment uncertainty.
- WUI includes zero in the 2008 financial-crisis period; interpretation
  requires careful historical validation.
- WUI packaged snapshot is **unreviewed**; check provenance/license before
  public distribution of the dataset and presentation.
- EPU quarter may be revised by the publisher; source and calibration vintages
  must be versioned if data are replaced.
- The empirical relation to future investment is weak in preliminary analysis;
  do not use this score as a calibrated investment forecast.
- Investment outcomes and BOS results can be published after their reference
  period; the files do not contain a historical real-time release calendar.

## 9. Audit and reproducibility

Workbook reproduction checks passed: 11/11.
Accepted index observations: 90.
WUI source status: `FRED_SNAPSHOT_FROZEN_WITH_NEW_UNREVIEWED_QUARTERS`.
Source hashes: `output/tables/source_snapshot_hashes.csv`.
Release checks: `output/tables/ciui_release_checks.csv`.
Staged online source changes: `output/tables/staged_source_update_audit.csv`.
New downloads do not automatically replace frozen EPU or BOS data.
Main script: `source('run_pipeline.R')`; tests: `source('tests/test_ciui_full.R')`.

