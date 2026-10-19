# CIUI RUNBOOK — How to run, read, and share the R results

## First-time setup (no coding experience required)

1. Install R and RStudio.
2. Extract the ZIP so the team repository has `CCUI/` and `CIUI/` as siblings.
3. Double-click `CIUI/CIUI.Rproj`.
4. In the RStudio **Console** (bottom-left or bottom), paste:

   ```r
   source("run_all.R")
   ```

5. If the console ends with "CIUI ... COMPLETE" and reports are generated, run:

   ```r
   source("tests/test_ciui_full.R")
   ```

6. Open `output/CIUI_RESEARCH_REPORT.md` and the PNGs in `output/figures/`.
   **Do not paste a generated research score into a faculty report without its model label.**

**No internet?** Use `source("run_pipeline.R")`. The EPU-only benchmark **and the WUICAN research composite** work from the bundled dated FRED table snapshot. Newer WUI observations require internet/manual download. If neither the snapshot nor a downloaded source is available, the WUI composite is left missing.

**FRED blocked on your campus?** Visit https://fred.stlouisfed.org/series/WUICAN, download the CSV, then:

```r
source("scripts/00_helpers.R")
source("scripts/07_wui.R")
stage_wuican_csv("C:/Users/YOU/Downloads/WUICAN.csv") # Windows example
source("run_pipeline.R")
```

On a Mac, use an absolute path such as `/Users/YOU/Downloads/WUICAN.csv`. Do not upload restricted datasets to a public GitHub repository.

## How to interpret a result

The output contains **separate, explicitly labeled series**:

| Column in ciui_research_series.csv | Meaning |
|---|---|
| `epu_only_z` | EPU policy uncertainty relative to fixed 2004–2019 training mean/SD |
| `epu_reference_0_100` | Bounded fixed-base logistic score for EPU only |
| `wui_can_z` | Canadian WUI uncertainty standardized by same 64-quarter period |
| `ciui_epu_wui_raw` | **Experimental** 0.5 EPU z + 0.5 WUI z (unscaled) |
| `ciui_epu_wui_std` | Experimental composite standardized to 1 training-period SD |
| `ciui_epu_wui_0_100` | **Experimental** 0–100 fixed-base logistic reference score |
| `ciui_wui_epu40_0_100` | 40% EPU + 60% WUI robustness comparison |
| `ciui_wui_epu60_0_100` | 60% EPU + 40% WUI robustness comparison |
| `ciui_canadian_core_z` | Official proposed Canadian VIXI core; `NA` pending evidence |
| `ciui_canadian_extended_z` | BLP-extended proposed index; `NA` pending evidence |

**Example (illustration, NOT a measured result):** a 50/50 experimental score of 79.14 corresponds to a composite *two baseline standard deviations above* the historical centre, under the fixed logistic display mapping. It does **not** mean "79% uncertainty", "79% probability of recession", or "investment will fall 79%". It measures how elevated two text-based indicators are relative to the 2004–2019 benchmark.

- Score **50**: at the fixed baseline reference centre.
- Score **66.08**: +1 historical composite standard deviation.
- Score **33.92**: -1 historical composite standard deviation.
- Score **79.14**: +2 composite reference standard deviations.

This uses `100*plogis(standardized_composite/1.5)`, a fixed logistic display mapping, not an empirical percentile. Its divisor 1.5 is a documented convention that preserves recent-quarter variation. A score difference from CCUI is **not** meaningful because CCUI min-max normalizes differently. Compare **quarterly movements, dates of spikes, and associations** instead.

## How do we know it captures investment-related uncertainty?

The scripts automatically generate:

1. **Construction validity:** EPU and WUI data completeness, source status, reference-window standardization and sensitivity to weights.
2. **Convergent validity:** How EPU, WUI, US VIX (external only), and CCUI co-move. Excessively high EPU–WUI correlation can signal redundant information rather than independent coverage.
3. **Economic relevance:** Correlation with Statistics Canada tangible investment growth, IP investment, capital formation, and BOS investment intentions. These are *validation data*, not index ingredients.
4. **Timing:** Index at t versus realized investment growth at t+1/t+2/t+4 (descriptive).
5. **Stability:** Rolling eight-quarter correlations and BIC-selected candidate mean shifts (not formal significance tests).
6. **Predictive benchmark:** A simple expanding-window current-vintage next-quarter investment-growth fit, **starting in 2020Q1 to avoid future calibration leakage**: AR(1) benchmark versus AR(1) + the research uncertainty score. Compare RMSE/MAE, including excluding 2020–2021. **Not a historical release-aware real-time forecasting exercise**.
7. **Robustness:** EPU/WUI weight variants 40/60, 50/50, 60/40.
8. **Connection to your team's investment equation:** Exports `output/tables/ciui_equation2_bridge.csv` to compare its original EPU/100 uncertainty variable with standardized EPU and the experimental index. See `docs/EQUATION2_INTEGRATION.md`. Re-estimation is required.

### Important faculty questions to resolve

- Does EPU + WUI actually measure **investment** uncertainty, or just general Canadian uncertainty?
- Should financial market VIXI be included from its 2017 history, with a shorter common baseline?
- Can researchers share a safe BLP subjective uncertainty aggregate from 2021 onward?
- Do predictive associations persist when controlling for rates, financial conditions, output growth, and COVID volatility?
- What rules will freeze reviewed WUI historical inputs/parameters for published revisions?

## Automated update / GitHub Actions

`run_all.R` fetches public FRED WUI and stages FRED EPU. The repository also contains a 2004Q1–2026Q2 **UNREVIEWED** July 31, 2026 FRED WUI table snapshot, so internet is not essential for the first research run. EPU is **not automatically incorporated**, so the verified reference remains stable pending human source review. WUI, if successfully downloaded, becomes available to the explicitly experimental model.

For the team repo:
- `.github/workflows/ciui-refresh.yml` can be run from GitHub's **Actions** tab using **Run workflow**.
- It also runs each Monday at 13:00 UTC when GitHub Actions and scheduling are enabled.
- The job installs R, tries source refresh, runs the pipeline, executes tests, and uploads a downloadable artifact containing reports, PNGs, and CSVs.
- The workflow **does not commit unreviewed CSVs to the repo**. A team member should review source provenance and then incorporate vetted changes via a pull request.

**If you are adding CIUI-only ZIP** to the team repository, copy `CIUI/docs/ciui-refresh-workflow.yml` into the repository root `.github/workflows/ciui-refresh.yml`; GitHub will not run workflows stored directly inside CIUI/docs.

## Common errors

- `cannot open file 'scripts/00_helpers.R'`: open the `CIUI.Rproj` project (or run from repo root).
- `WUICAN...failed`: internet or source blocked. Continue offline or download the WUICAN CSV manually.
- `baseline ... incomplete`: historical WUICAN downloaded incorrectly; compare against original FRED quarterly data.
- `replication discrepancy`: do not ignore. Check that frozen EPU/VIX inputs were not overwritten.
- `There is no package called jsonlite`: only needed for optional Bank of Canada BOS Valet download; run `install.packages("jsonlite")` once.
- `png` device failure: configure your graphics device; on managed systems run RStudio locally or use GitHub Actions.
- `quarterly ... future`: no incomplete current quarter is scored.
- `VIXI ... unavailable`: expected until valid genuine Canadian series and calibration approval are obtained.
