# Canadian Investment Uncertainty Index (CIUI)

**CIUC_Final — self-contained R research model / team handoff**  
Run folder name requested by the team: `CIUC_Final`; name of the economic measure: **CIUI**.

## Run it in RStudio (no R packages required)

1. Unzip `CIUC_Final.zip`.
2. Double-click `CIUC_Final.Rproj`.
3. In the RStudio Console, type:

```r
source("run_final.R")
```

The command runs the complete **offline** research workflow, builds the charts and CSVs, creates a new explanatory report, and executes reproducibility tests. Open:

**`output/RUN_README.md` — generated fresh each successful execution.**

When run alongside this repository, the CCUI comparison uses the active
`../CCUI/data/processed/ccui_index.csv` if present; otherwise it falls back to
the bundled reference snapshot. Existing CCUI comparison tables and figures
may therefore reflect an older CCUI version. Regenerate them before presenting
comparisons with CCUI v2. The CCUI is a comparator, not an input to the CIUI
index itself. Running the workflow overwrites its generated outputs.

For an optional online download **staging** step:

```r
source("run_all.R")
source("tests/test_ciui_full.R")
```

`run_all.R` tries to download FRED WUICAN, Canadian EPU, and BoC BOS observations, writing them into `data/incoming/`. It does **not** silently overwrite the vetted raw EPU or BOS extracts. New WUI quarters can be appended only if historical revisions pass source checks, and are explicitly labeled unreviewed.

**The offline run does not need an API key or an internet connection.** Public downloads may fail because of network restrictions or changed source schemas; this does not invalidate the frozen run.

## What is the index?

The current runnable model measures **investment-relevant Canadian economic uncertainty** using two Canadian series: the monthly Canada Economic Policy Uncertainty index (EPU), and the quarterly World Uncertainty Index for Canada (WUICAN).

Its ingredients and weighting are:

| Variable | Role | Source frequency | Preparation | Weight |
|---|---|---|---|---|
| Canadian EPU `CANEPUINDXM` | Index component | Monthly | Complete 3-month quarterly average; natural log; fixed reference z-score | 50% |
| Canada WUI `WUICAN` | Index component | Quarterly | `ln(1 + WUI)`; fixed reference z-score | 50% |
| BoC BOS Investment Intentions | Validation | Quarterly | Original BOS balance, not included in the index | 0% |
| Statistics Canada business capital investment | Validation outcome | Quarterly | Real investment quarterly log growth | 0% |
| Teammate CCUI | Relative-timing comparison | Quarterly | Parallel plots; optional common-period z-rebasing | 0% |
| US VIX | External comparator | Daily to quarterly | Quarterly mean / log for external comparison | 0% |

**Critical limit:** The original proposed composite using **Canadian VIXI** is *not available* until the Canadian VIXI historical series and calibration are approved. The extended version requiring a Bank of Canada **BLP subjective-uncertainty aggregate** is also not available. The present EPU-WUI version is a **fully computed research proxy**, *not* a claimed VIXI/BLP official index. Chart titles are intentionally clean; source and identification caveats are in this README and run report.

### Formula (fixed 2004Q1–2019Q4 reference)

Let the 64 baseline quarters be \(B\):

\[
E_t = \frac{EPU_{m1,t}+EPU_{m2,t}+EPU_{m3,t}}{3},\quad
e_t=\ln(E_t),\quad w_t=\ln(1+WUICAN_t)
\]

\[
z^E_t = \frac{e_t - \bar e_B}{s_B(e)},\quad
z^W_t = \frac{w_t - \bar w_B}{s_B(w)}
\]

\[
r_t = 0.5z^E_t+0.5z^W_t,\quad
CIUI^{z}_t = \frac{r_t}{s_B(r)}
\]

\[
CIUI^{display}_t = \frac{100}{1+\exp(-CIUI^z_t/1.5)}
\]

`CIUI^z` is the **regression-ready** continuous variable in reference standard deviation units. `CIUI^display` is the **presentation value (0–100)**, not a probability. The fixed 1.5 divisor makes the display less saturated than a normal-CDF transformation for very large observations. This display scale is *not* CCUI's full-sample min–max transformation.

| Display score | Approximate interpretation |
|---|---|
| 50 | Centre of fixed 2004–2019 reference |
| 66.08 | +1 reference SD |
| 79.14 | +2 reference SD |
| 33.92 | -1 reference SD |
| 20.86 | -2 reference SD |

The indicator combines **text-based uncertainty measures**. No validated investment-specific causal effect has been established. The 50/50 weights are a transparent starting assumption, tested with 40/60 and 60/40 sensitivity scenarios.

## What appears after each run

```text
CIUC_Final/
├── CIUC_Final.Rproj
├── run_final.R                 <- preferred one-command offline full test
├── run_pipeline.R              <- build figures/reports; tests separately
├── run_all.R                   <- stage fresh downloads then run
├── scripts/                    <- collection, transformation, analysis, plots, report
├── tests/test_ciui_full.R      <- calculation, availability and output tests
├── data/
│   ├── raw/                    <- frozen research sources, not overwritten
│   ├── incoming/               <- optional new raw downloads, unapproved
│   ├── reference/              <- independent numeric benchmark and CCUI snapshot
│   └── processed/
│       ├── CIUI_FOR_TEAM.csv   <- one row per quarter, equation ready
│       └── ciui_research_series.csv
├── output/
│   ├── RUN_README.md           <- auto-generated readable summary, every run
│   ├── CIUI_RESEARCH_REPORT.md <- detailed auto-generated methodology and outputs
│   ├── TEST_STATUS.txt         <- appears only after successful automated tests
│   ├── figures/                <- 15 presentation-style PNGs (when inputs exist)
│   └── tables/                 <- diagnostics, source lineage, score math
└── docs/
    ├── METHODS_AND_LIMITATIONS.md
    ├── FIGURES_AND_INTERPRETATION.md
    ├── SOURCE_REGISTER_FINAL.csv
    └── FACULTY_REVIEW_CHECKLIST.md
```

### Your three most important files

**1. `output/figures/01_CIUI_index.png`** — polished headline chart.

**2. `data/processed/CIUI_FOR_TEAM.csv`** — quarterly export with `ciui_z`, `ciui_z_lag1`, `ciui_z_lag2`, and `ciui_score_0_100`. The lagged z variables are model-ready predictors **after** release-timing review.

**3. `output/RUN_README.md`** — generated on each run and explains *every single number used in the latest score*, the last eight quarterly observations, original source frequency, statistical checks, caveats, and how to integrate the output.

### All figures

The code produces the following where data are sufficient:

| Filename | Contents |
|---|---|
| `01_CIUI_index.png` | Main 0-100 uncertainty index |
| `02_CIUI_components.png` | Standardized EPU vs WUI |
| `03_CIUI_contributions.png` | Raw standardized weighted components |
| `04_CIUI_vs_CCUI.png` | CCUI and CIUI in separate panels |
| `05_CIUI_CCUI_common_baseline.png` | CCUI/CIUI on a common visual z-reference |
| `06_CIUI_investment_growth.png` | CIUI and Canadian real investment growth |
| `07_CIUI_BOS_investment_intentions.png` | CIUI and BoC business investment intentions |
| `08_CIUI_correlations.png` | Correlations with survey and investment outcomes |
| `09_CIUI_rolling_correlation.png` | 8-quarter rolling EPU/WUI correlation |
| `10_CIUI_weight_sensitivity.png` | 40/60 vs 50/50 vs 60/40 weighting |
| `11_CIUI_structural_breaks.png` | BIC-selected mean-shift candidates |
| `12_CIUI_next_quarter_investment.png` | Descriptive next-quarter association |
| `13_CIUI_pseudo_oos_forecast.png` | Expanding-window historical benchmark |
| `14_CIUI_selected_historical_periods.png` | Historical context markers |
| `15_CIUI_source_coverage.png` | Data completeness and missing series |

Plots have no "experimental" headline. The underlying research-version definition is present in the run report, captions, and file metadata.

### Data and statistical audit tables

`output/tables/ciui_quarterly_score_decomposition.csv`: quarterly raw EPU/WUI inputs, quarterly EPU month count, logs, fixed z-scores, both 50% contributions, raw composite, fixed composite SD, standardized CIUI, logistic 0–100 score, Shapley point contributions, and historical percentile rank.

`output/tables/ciui_data_sources_and_transformations.csv`: every source's frequency, downloaded/staged file, aggregation rule, transformation, weight, role, coverage, URL and vintage note.

Other tables cover CCUI alignment and correlations, weight sensitivity, forecast error (RMSE/MAE), break candidates, regression bridge, workbook replication tests, and QA release checks.

## Integrating with the team's investment equations

The teammate's Equation 2 uses an **EPU/100** uncertainty regressor. To test the new model, join the CIUI export on `quarter`, then replace the regressor with `ciui_z` or an appropriately lagged version. **Re-estimate the coefficient and all regression parameters.** Do not insert 98.77 where the equation previously used EPU/100 and keep the previous coefficient: the units are completely different.

`ciui_z` is by design centred at zero with unit standard deviation over 2004Q1–2019Q4, which is easier to interpret in regression. Forecasting models should use actually available releases and appropriate lags; this repository has current-vintage, not historical real-time, survey and investment data.

The CCUI also has an 0–100 score but different normalization; **do not subtract or average the raw CCUI and CIUI scores**. Their common-reference plot is intended for comparing turning points only.

## What has and has not been independently tested

- Input EPU and WUI numerical references from the source research workbook and dated FRED WUI snapshot have been checked independently outside R.
- The included R tests cover EPU calculations, WUI calculations, baseline statistics, the weighting formula, point decomposition, index boundedness, missing-data safeguards, plots and team file outputs.
- **R is not installed in the artifact-building environment.** Accordingly the new full R graphics/reporting modules have been statically reviewed but **must be executed in RStudio before a faculty/public presentation**. `source("run_final.R")` produces a success marker only after those tests pass.

## Reliable primary source links

- EPU (Baker/Bloom/Davis): https://fred.stlouisfed.org/series/CANEPUINDXM
- WUICAN (Ahir/Bloom/Furceri): https://fred.stlouisfed.org/series/WUICAN
- Bank of Canada BOS: https://www.bankofcanada.ca/publications/bos/business-outlook-survey-data/
- Bank of Canada Valet documentation: https://www.bankofcanada.ca/valet/docs
- Statistics Canada expenditure-based quarterly GDP components: https://www150.statcan.gc.ca/t1/tbl1/en/tv.action?pid=3610010401
- Statistics Canada quarterly capital formation: https://www150.statcan.gc.ca/t1/tbl1/en/tv.action?pid=3610010801
- S&P/TSX 60 VIXI methodology: https://www.spglobal.com/spdji/en/documents/methodologies/methodology-sp-tsx-derivatives-indices.pdf
- BLP subjective uncertainty research: https://www.bankofcanada.ca/2025/11/staff-discussion-paper-2025-15/

**Research release policy:** do not circulate the WUI series or repackage licensed VIXI data publicly without checking their source rights and citation requirements. Record new data vintages and have a team member approve any changed baseline data.

## Publishing within your existing team repository

On a new GitHub branch, copy the entire `CIUC_Final/` folder beside `CCUI/`, without modifying any teammates' scripts. Run and test the project locally; commit scripts/docs/test changes and allowed source data; avoid committing confidential microdata. Request review via a pull request. A deployment workflow template is under `docs/ciui-refresh-workflow.yml`; move it to the **repository root** `.github/workflows/` only with team agreement.

For methodology discussion or faculty review, start with `docs/METHODS_AND_LIMITATIONS.md`.
