# Integrating CIUI with the team's existing Equation 2 (real business investment)

**Important discovery from the uploaded team repository:** `03_equation_2.R` already includes an uncertainty variable in the real-business-investment model. Its declared equation is:

\[
\Delta \ln I_t =
g_0+g_1\Delta \ln Y_{t-1}
-g_2(r_{t-1}-r^*_{t-1})
-g_3 UNC_t-g_4T_t^{US}
+g_5\Delta \ln P_t^{oil}
+g_6\Delta \ln I_{t-1}+\varepsilon_t
\]

In this team script, `UNC_t` is the **quarterly Canadian EPU mean divided by 100**. That is a source indicator, *not* the intended composite CIUI.

## The CIUI project creates an equation-ready dataset

After:

```r
source("run_pipeline.R")
```

open:

`output/tables/ciui_equation2_bridge.csv`

The file aligns every quarter as `YYYYQ#` and as `2004 Q1` for the team's `zoo::as.yearqtr` convention.

| Column | Use |
|---|---|
| `unc_original_epu_div100` | Reproduces the units of the teammate's existing Eq2 uncertainty term |
| `unc_epu_standardized` | Comparable standardized-EPU benchmark |
| `unc_epu_lag1_z` | EPU lagged by one quarter |
| `unc_experimental_50_50_standardized` | Experimental Canadian EPU+WUI index in reference SD units |
| `unc_experimental_lag1_z` | One-quarter-lagged experimental index |
| `unc_experimental_display_0_100` | Presentation only: bounded logistic score |
| `unc_proposed_canadian_vixi_core_z` | Original intended Canadian CIUI, unavailable until VIXI reviewed |
| `tangible_investment_growth_qoq_percent` | Independent outcome, not an ingredient of CIUI |

### Example for someone already running the teammate's 03_equation_2.R

This is a **join illustration**, not a complete replacement for their established regression. Run the team's script as they normally do to create `eq2_raw`, then:

```r
library(zoo)     # already used by 03_equation_2.R
library(dplyr)   # already used by 03_equation_2.R

ciui_bridge <- read.csv("CIUI/output/tables/ciui_equation2_bridge.csv")
ciui_bridge$quarter <- zoo::as.yearqtr(ciui_bridge$equation2_yearqtr)

eq2_with_ciui <- eq2_raw %>%
  left_join(
    ciui_bridge[, c("quarter", "unc_original_epu_div100",
                    "unc_experimental_50_50_standardized",
                    "unc_experimental_lag1_z")],
    by = "quarter"
  )
```

If working from the `CIUI/` folder, the bridge path is `output/tables/ciui_equation2_bridge.csv` (without leading `CIUI/`).

**Do not simply replace `unc` in the equation and keep its old `g3` estimate.** The original `unc = EPU/100` has units of 100 EPU index points, whereas the experimental composite uses a standardized reference SD. You must **refit** the same Eq2 model under identical training and holdout samples, then compare adjusted R² / out-of-sample RMSE / MAE and residual behaviour.

We recommend comparing at least four specifications:

1. Existing `UNC_t = EPU_t/100` (teammate baseline).
2. `UNC_t = EPU_z(t)` (isolates the effect of units/transformation).
3. `UNC_t = CIUI_exp_std(t)` (does WUI add information beyond EPU alone?).
4. `UNC_{t-1} = CIUI_exp_std(t-1)` (more conservative information timing; still release dates not modeled).

Use the same sample across specifications to avoid confusing data coverage with gains from the index. Since the existing equation contains policy and trade controls, improvements over a simple pairwise correlation may differ. Interpret coefficients associationally unless identification is justified.

**Research caution:** The source WUICAN table reports zero in 2008Q4, so the EPU/WUI combination may diminish a financially important uncertainty episode. This is a reason to prioritize actual Canadian VIXI before finalizing investment-specific weights.

### Interpretation of coefficient

If Eq2 uses \(\Delta\ln I_t\) (decimal log change) and the coefficient on `unc_experimental_50_50_standardized` is \(g_3\), a one-unit rise in that standardized predictor is one *reference-period composite SD*, not 1%. Its linear-prediction effect is \(-g_3\) log points of investment growth, conditional on the other model variables. Conversion to percent depends on the dependent-variable scale and whether the model uses `100 * diff(log(I))`; read the exact regression step before interpreting the magnitude.

The CIUI project does **not** edit the teammate's model automatically. It exports the bridge for faculty/team review and reuse.
