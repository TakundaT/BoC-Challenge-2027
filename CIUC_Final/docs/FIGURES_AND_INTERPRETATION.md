# CIUI Presentation, Graph Interpretation and Faculty Talking Points

## The simplest explanation

> Our working CIUI is a quarterly uncertainty indicator constructed from Canadian economic policy uncertainty and the Canada World Uncertainty Index. Both are placed on a fixed 2004–2019 statistical scale and combined 50/50. The resulting index reports relative changes in uncertainty. It is not a probability and does not claim that uncertainty caused a change in investment.

**Important:** the Canadian VIXI and firm-level BLP sources originally proposed remain unavailable; this study is an EPU–WUI specification. Mention that verbally and on the methodology slide; clean chart titles do not alter that identification.

## Which figure to use in your slides

- **Headline:** `01_CIUI_index.png` displays change over 2004–2026, using fixed 0–100 reference.
- **How it works:** `02_CIUI_components.png` and `03_CIUI_contributions.png` show input transformation and weight.
- **Against consumers:** `04_CIUI_vs_CCUI.png` compares shape in separate panels; `05_CIUI_CCUI_common_baseline.png` rebases both series solely for comparability of deviations.
- **Validation:** `06_CIUI_investment_growth.png`, `07_CIUI_BOS_investment_intentions.png`, and `12_CIUI_next_quarter_investment.png`. Report correlations and sample size, not causal claims.
- **Robustness:** `09_CIUI_rolling_correlation.png`, `10_CIUI_weight_sensitivity.png`, and `11_CIUI_structural_breaks.png`.
- **Explanatory/historical:** `14_CIUI_selected_historical_periods.png`, contextual years do not mean those events caused the index.
- **Modeling diagnostics:** `13_CIUI_pseudo_oos_forecast.png`, report forecast RMSE/MAE tables and current-vintage caveat.
- **Data transparency:** `15_CIUI_source_coverage.png`.

## How to read a headline score

- **50:** fixed reference centre (not "50% uncertainty")
- **66.08:** +1 reference standard deviation
- **79.14:** +2 reference standard deviations
- **~98.77 in 2026Q2:** extremely far above reference according to this model, dominated by the WUI component. It is **not** a 98.77% chance of recession or a prediction that investment will shrink.
- **Historical-rank percentile** in table is based on 64 reference quarters and is separate from the fixed logistic score.
- CCUI latest ~79.5 in 2026Q2 uses sample min/max, not the same scaling. Compare timing, *not point gaps*.

## Score-point attribution (2026Q2 independent reference)

| Term | Value | Meaning |
|---|---:|---|
| EPU quarterly mean | ~748.89 | Mean of three monthly EPU readings |
| WUI | ~1.9020 | Canadian quarterly WUI level |
| EPU z-score | ~2.704 | Historical SD above average log EPU |
| WUI z-score | ~8.100 | Historical SD above average log(1+WUI) |
| Raw 50/50 composite | ~5.402 | Average of the two component z-scores |
| CIUI standardized | ~6.580 | Composite divided by baseline composite SD |
| Headline score | **~98.77** | Fixed logistic 0–100 transformation |
| Point attribution from 50 | EPU +~13.68; WUI +~35.09 | Sum: 50 + 13.68 + 35.09 ~ 98.77 |

All values above are from **independent arithmetic on the initial source snapshot**, not from execution of the new R plotting scripts. Running `run_final.R` generates the precise values and source status again.

## What the statistical findings cannot say

- A positive or negative Pearson correlation is not proof of economic causality or model predictiveness.
- Current-vintage expanding-window forecast backtests do not reproduce historical real-time information sets.
- BIC mean-shift selections are descriptive boundaries, not statistical significance.
- The original CCUI and EPU/WUI composite both include EPU, so similarity is partly mechanical.
- The original 2008 WUI zero makes that financial crisis difficult to recover using the WUI input, a motivation for sourcing Canadian financial volatility and firm responses rather than changing historical source observations.

## Inserting the value in Equation 2

Join `CIUI_FOR_TEAM.csv` on `quarter` and use **`ciui_z` (or `ciui_z_lag1`)**, not `ciui_score_0_100`. Re-estimate the regression coefficient for the new regressor. The original `EPU/100` coefficient is not transferable; the units differ. You can compare RMSE, MAE, coefficient standard errors, model fit and robustness **on identical samples and information sets** after your modeling teammates integrate it.

## Suggested presentation section

1. Motivation: confidence vs uncertainty, why measure separately.
2. Inputs: Canadian EPU and Canada WUI; why investment outcomes are excluded.
3. Formula: logs, historical z-scores, transparent 50/50 weights.
4. Headline index: chart 01, latest date, latest complete quarter and score.
5. Validation: graphs 06/07/12, correlations and sample size, limitations.
6. Robustness: graph 10 and 09, source revisions, historical 2008 concern.
7. Integration with team's investment equation: model needs re-estimation.
8. Limitations/future: Canadian VIXI, BLP, historical vintages, faculty weighting review.
