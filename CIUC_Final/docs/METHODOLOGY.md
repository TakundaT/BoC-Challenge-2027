# CIUI methods — draft for faculty and team review

## Concept
Uncertainty is **dispersion / unpredictability** around investment-relevant decisions. Observed investment growth, credit availability, business sentiment, and investment intentions are valuable outcomes or confounders; they do **not automatically measure uncertainty**.

## Available prototype — EPU
The Canada monthly Economic Policy Uncertainty series is averaged within a quarter **only if all three monthly observations are present and positive**. Let `EPU_q` be the average. The prototype is

`EPU_z(q) = [log(EPU_q) - mean_2004Q1:2019Q4(log(EPU))] / sd_2004Q1:2019Q4(log(EPU))`.

Use sample SD, so each quarter is measured relative to a **fixed 64-quarter baseline**. These scores are **not** 0–100; a high score means higher-than-baseline news-based policy uncertainty, not a specific investment outcome.

## External robustness comparison — US VIX
Daily US VIX close/level observations are averaged across each quarter, retaining a quarter if positive observations cover all three months and at least 30 trading dates. `USVIX_z` uses the fixed 2004Q1–2019Q4 log training window. Comparison forms:

`External_equal(q) = 0.5 EPU_z(q) + 0.5 USVIX_z(q)`

`External_EPU75(q) = 0.75 EPU_z(q) + 0.25 USVIX_z(q)`.

**Both are external comparisons, not the Canadian CIUI.**

## Intended core and extended index (not yet computed)
- **Core**: `0.5 * z_log_EPU + 0.5 * z_log_Canadian_VIXI`.
- **Extended candidate**: `1/3 * z_log_EPU + 1/3 * z_log_Canadian_VIXI + 1/3 * z_BLP_within_firm_SD`.

Use **one approved, contiguous overlapping calibration window within each composite**; do not use 2004–2019 to normalize a VIXI history starting in 2017 or BLP starting in 2021. Training windows in `data/config_candidate_calibration.csv` are intentionally empty and unapproved. Candidate code refuses to construct a composite until they are authorized and actual data exist. Choice of which window, minimum history and weighting scheme must be settled before interpreting scores.

## Data frequency
- Canadian EPU monthly → complete three-month quarterly mean.
- US VIX daily → within-quarter mean with coverage safeguards (see code; not a full trading-calendar test).
- BOS survey and Statistics Canada investment outcomes quarterly → aligned `YYYYQ#`; no imputation.
- Real investment growth = `100 * [log(real_level_q) - log(real_level_{q-1})]`, on the full macro history so the first model quarter has a valid prior quarter if reported.

## Research diagnostics
1. Lag correlations: `cor(EPU_z(t), investment_growth(t+h))` for h = 0,1,2,4. Positive h means investment growth **occurs later**, not the index predicts in a real-time sense.
2. Twelve-quarter rolling correlations use at least eight paired valid observations.
3. A single-break exploratory mean split **minimizes within-regime sum of squares**, with >=12 observed quarters on either side. It is a candidate for follow-up, **not** Bai-Perron testing or proof of significant breaks.
4. CCUI comparison aligns time period only; CCUI is 0–100 while EPU_z is unbounded, so plotted magnitudes must not be compared directly without a justified common transformation.

## Bias and data vintages
Current-vintage workbook extracts are not reconstructable real-time data; neither quarter labels nor observation availability imply exact public release dates. The sample's end date, source revisions, retrospective backtests of VIXI and BLP availability may affect interpretation. Any out-of-sample forecasting study must separately define a realistic forecast information set and estimation windows.

## Primary references
- Canada EPU: https://www.policyuncertainty.com/canada_monthly.html
- FRED redistributor: https://fred.stlouisfed.org/series/CANEPUINDXM
- Bank of Canada BOS & Valet: https://www.bankofcanada.ca/publications/bos/business-outlook-survey-data/ and https://www.bankofcanada.ca/valet/docs
- BLP survey research: https://www.bankofcanada.ca/2022/06/staff-discussion-paper-2022-14/
- Subjective uncertainty: https://www.bankofcanada.ca/2025/11/staff-discussion-paper-2025-15/
- VIXI methodology: https://www.spglobal.com/spdji/en/documents/methodologies/methodology-sp-tsx-derivatives-indices.pdf

For variable-level provenance, see `docs/workbook_source_ledger.csv` exported directly from the CIUI research workbook.


## Version 0.3 — new quarterly Canadian World Uncertainty experiment

The original guarded Canadian VIXI and BLP specifications above **remain unchanged**. To make the available data analytically useful while collecting the preferred sources, we added **a separate, explicitly experimental model**, not a replacement for the official intended CIUI.

FRED [WUICAN](https://fred.stlouisfed.org/series/WUICAN) reports quarterly Canada World Uncertainty Index observations. A dated FRED data-table snapshot from July 31, 2026 is included for 2004Q1–2026Q2, **unreviewed and subject to confirmation against the official download**. Live historical series can also be downloaded and validated for a complete **2004Q1–2019Q4 (64 quarters)** period. Use the **natural log(1 + WUICAN)** to handle possible zero values, while preserving sign and allowing strictly nonnegative input. Let

`WUI_z(t) = (log(1+WUICAN_t) - mean_train(log(1+WUICAN))) / sd_train(log(1+WUICAN))`.

`C_exp_raw(t) = 0.50*EPU_z(t) + 0.50*WUI_z(t)`.

`C_exp_std(t) = C_exp_raw(t) / sd_train(C_exp_raw)`.

`C_exp_100(t) = 100*plogis(C_exp_std(t)/1.5)`, where `plogis` is the fixed logistic function and 1.5 is a preselected display-width parameter that avoids the heavy saturation of a Gaussian-CDF score in recent high-WUI years. This bounded mapping assigns 50 to the baseline centre, ~66.1 to +1 training SD and ~79.1 to +2 training SD. It is **not** an empirical percentile or recession probability. The primary statistical series remains the continuous standardized index `C_exp_std`. Varying 1.5 would change displayed values but not ordering; the divisor must be fixed and documented in publications. Changes in historical source data can still revise scores even with a fixed training window; release a locked source/parameter vintage before publication.

Why WUI? It adds country-specific discussion of uncertainty beyond policy news, but **both WUI and EPU are text-based**; their information overlap must be examined (generated component correlations). Neither directly measures dispersion in Canadian investment decisions. Investment-growth variables and BOS are only independent validation outcomes.

The 50/50 experiment has 40/60 and 60/40 sensitivity alternatives, each renormalized by **its own** fixed training composite SD. Therefore weighting affects relative variation and possibly quarter rankings. The original EPU-only and US VIX comparison are preserved as separate series.

The online refresh downloads WUICAN into `data/incoming/wuican_fred_new.csv`, leaving it marked **UNREVIEWED**. Public monthly EPU downloads are also staged; they do not overwrite the reviewed `data/raw/epu_monthly.csv`, and the September 2026 quarantine is respected. An approved Canadian VIXI/BLP index remains blocked until genuine source observations and faculty-approved common calibration are provided.

### Validation and time direction

Quarterly correlations refer to aligned observations. At horizon `h`, the code correlates uncertainty at `t` with investment growth at `t+h`. The expanding-window pseudo-out-of-sample comparison is evaluated **only for origins from 2020Q1 onward**, after completion of the fixed 2004–2019 calibration period, to avoid look-ahead via baseline parameters. It trains on historical current-vintage pairs `(X_t, Y_{t+1})` available before the forecast origin and compares `Y_{t+1} ~ Y_t` to `Y_{t+1} ~ Y_t + X_t`. This **does not** reconstruct the historical release-information set, nor establish causality.

Mean-shift candidate analysis minimizes global segment sum of squares and chooses the number of partitions via BIC, with 15% trim and at least 12 observed periods per segment, up to four breaks (as in the CCUI style). Its dates are exploratory and not significance-tested Bai–Perron structural breaks.

### Reference
- World Uncertainty Index for Canada: https://fred.stlouisfed.org/series/WUICAN
- Canadian EPU: https://fred.stlouisfed.org/series/CANEPUINDXM
- BoC firm sales subjective uncertainty: https://www.bankofcanada.ca/2025/11/staff-discussion-paper-2025-15/
