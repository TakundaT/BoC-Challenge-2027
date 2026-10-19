# Build validation and honest execution status — October 18, 2026

## Completed checks in this environment

1. **Team preservation:** all 32 non-AppleDouble files under the uploaded original `CCUI/` directory have identical SHA-256 digests in the integrated repository. All teammate Equation 2 model scripts remain untouched.
2. **Source completeness:** 90 contiguous quarterly WUICAN observations copied from FRED's 2026-07-31 historical table (2004Q1–2026Q2). Calibration has 64 complete quarters (2004Q1–2019Q4). The snapshot is marked *unreviewed, manually transcribed from the indexed official data table*.
3. **EPU replication:** independent Python reconstruction from 501 monthly workbook values with September 2026 quarantined reproduces all 90 accepted quarterly EPU averages, maximum absolute difference from reference ~`1.1e-13`.
4. **Formula independent replication:** WUICAN `log1p` baseline mean `0.1457219808`, sample SD `0.1135364506`; EPU/WUI raw 50/50 composite training SD `0.8210259315`. The 2026Q2 experimental composite has standardized score `6.579869` and logistic 0–100 display `98.770971`.
5. **Static code check:** R scripts passed a lightweight delimiter/string/comment balance scan; this is **not equivalent to parsing or running R**.
6. **Original team integration:** the `03_equation_2.R` script explicitly defines its uncertainty regressor as quarterly Canadian EPU divided by 100. New CIUI R bridge exports an aligned replacement series but does **not** change the teammate's equation.

## Not executed here

**R/Rscript are not installed in the authoring environment.** The R pipeline, plots, GitHub Actions job, and external live FRED download have **not** been executed in R here. You must run:

```r
source("run_pipeline.R")
source("tests/test_ciui_full.R")
```

in RStudio to verify real execution (and optionally run `source("run_all.R")` for online source staging). If an error appears, preserve the full RStudio Console output and correct it before declaring the CIUI repository production-ready.

The preflight math and datasets are reproducible independent checks, **not an assertion that every R script has passed runtime tests**.

## Research limitations

Source: https://fred.stlouisfed.org/data/WUICAN (FRED source table; source date 2026-07-31). Online WUI updates are sourced from https://fred.stlouisfed.org/graph/fredgraph.csv?id=WUICAN and compared against the archived historical snapshot.

- Experimental EPU/WUI is a **country-specific text uncertainty index**, not a final firm-level investment uncertainty index.
- The WUI 2008Q4 value is zero and composite may underrepresent the financial crisis.
- Canadian VIXI data/license and BLP firm uncertainty aggregates are still missing.
- The extra 0–100 logistic display uses arbitrary but transparent fixed divisor 1.5; standardized values are primary analysis data.
- Historical release vintages and causal identification are absent. Publishing forecasts requires a separate live information-set backtest and faculty review.
