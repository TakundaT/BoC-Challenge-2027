# CCUI and CIUI: Progress Update and Plain-Language Guide to the Tests

**Date:** 2026-10-25
**Replaces nothing.** The original `CCUI/CCUI_SUMMARY.md` is unchanged. This file adds what we have learned since, written for readers with an undergraduate economics background.

---

## 1. Where things stand

- **CCUI** (Canadian Consumer Uncertainty Index) measures household uncertainty. It has several versions (see section 2).
- **CIUI** (Canadian Investment Uncertainty Index) measures firm and investment uncertainty. It is a working proxy built from Canadian EPU and the Canada World Uncertainty Index (WUI), 50/50. The originally planned VIX-based and BLP-survey components were not available.
- **Models so far are single-equation OLS regressions** (Equations 1A to 7), not a VAR or VARX system. Any scenario work built on them is a *conditional projection*, not an impulse-response exercise from a VARX.
- **Current use:** the indices serve as *scenario drivers* for the risks section, not as precise predictors.

## 2. The index versions, in plain terms

| Version | What it is | Best used for |
|---|---|---|
| `unc_ccui_original` | Earlier build, older CSCE source/transform path | Reference only |
| `unc_ccui_v2` | 50/50 mix of the household survey (CSCE) and policy uncertainty (EPU) | Main regression reporting |
| `unc_ccui_realtime` | Standardised against a fixed pre-2020 window (2014Q4 to 2019Q4) | Scenario interpretation |
| EPU only | Policy-uncertainty news index alone | Benchmark / robustness |
| CIUI | 50/50 EPU and WUI, standardised on 2004 to 2019 | Investment-channel robustness only |

**Why a "fixed baseline" matters.** If you standardise using the full sample, adding a new quarter changes every past value. A fixed baseline freezes the mean and standard deviation, so today's reading means the same thing next year. The cost: after a big shock, the index can sit many standard deviations above zero (the CIUI is currently about +6.6 reference SD).

## 3. The tests we ran, and what they mean

### Significance and p-values
A **p-value** answers: *if the true effect were zero, how often would we see an estimate this large by chance?* A small p-value (conventionally below 0.05) is evidence the effect is not zero. A large one does **not** prove there is no effect. It means the data cannot distinguish an effect from noise. This matters for us because the samples are short.

### OLS vs Newey-West (HAC) standard errors
OLS standard errors assume the regression errors are independent and have constant variance. Quarterly macro data often break both assumptions: errors are correlated over time (autocorrelation) and their spread changes (heteroskedasticity). **Newey-West (HAC)** standard errors correct for this. When diagnostics fail, we report HAC. HAC fixes the *uncertainty estimate*. It does **not** fix causality problems.

### Diagnostic tests
- **Breusch-Godfrey (BG):** tests for autocorrelation in the residuals.
- **Breusch-Pagan (BP):** tests for changing error variance.
- **VIF (variance inflation factor):** flags regressors that move together (above 10 is a concern), which makes individual coefficients unstable.
- **ADF (Augmented Dickey-Fuller):** tests for a unit root, i.e. whether a series wanders (non-stationary) rather than returning to a mean. Regressing non-stationary series on each other can give misleading results, so uncertainty is sometimes used in **first differences** instead of levels.

### Levels vs changes
Using the index in **levels** asks "does being at a high level of uncertainty matter?" Using **changes** asks "does a *rise* in uncertainty matter?" Changes are safer statistically when the level is non-stationary, but they throw away some information.

### AIC and dAIC
**AIC** scores a model on fit *and* complexity (lower is better). **dAIC vs no uncertainty** compares a model with the uncertainty variable against the same model without it. A **positive dAIC means adding uncertainty made the model worse by this measure**. In our weight grid, dAIC was positive throughout, so uncertainty did not improve fit.

### Structural breaks
A **structural break** is a point where the relationship (or the mean of a series) shifts. We use a BIC-based mean-shift search for the CIUI and course-style break tests elsewhere. **BIC-selected breakpoints are descriptive, not significance tests.**

### Pseudo out-of-sample forecasting
We fit a model on data up to time *t*, forecast *t+1*, then roll forward. This checks whether a variable helps *predict*, not just fit in-sample. It is "pseudo" because we use current-vintage (revised) data rather than what was published at the time.

### Correlation
Pearson *r* ranges from -1 to 1 and measures linear co-movement. It does not show causation or size of effect. **CIUI vs investment growth: r = -0.09** (n = 90), which is essentially no linear relationship.

## 4. What we found

- **Direction:** CCUI coefficients in the consumption equation tend to have the expected sign (higher uncertainty, lower consumption growth in levels).
- **Strength:** mostly **not statistically significant**. One Newey-West p-value in a differenced specification dips below 0.05, but this does not hold across specifications, so we treat it as fragile.
- **Weights:** results change little across CCUI weightings. CSCE-heavier weights do modestly better in changes. That is a sensitivity note, not a reason to switch the main index.
- **Fit:** adding uncertainty does not improve AIC.
- **CIUI:** descriptive correlations with investment outcomes are near zero, and its own report warns against using it as a calibrated forecast variable.
- **Sample size:** the CCUI-based equations have roughly 46 to 47 usable quarters. Small samples mean wide uncertainty, so "not significant" partly reflects low statistical power.

## 5. How to read this honestly

The evidence supports **"uncertainty plausibly weighs on spending, but we cannot pin down how much."** It does not support **"uncertainty reliably predicts consumption or inflation."**

Practical consequences:
1. Use the indices as **scenario drivers** (baseline, easing, stress) with explicit ranges.
2. Show **uncertainty bands**. The width of the band is part of the finding.
3. Label methods accurately: scenario-conditioned projections from OLS equations, **not** a VARX.
4. Do not add CCUI and CIUI together or insert the 0-100 display scores into equations without re-estimating the model.

## 6. Limitations to keep in view

- Short effective samples; low power.
- Endogeneity: uncertainty and the economy influence each other, and HAC does not solve that.
- Current-vintage data, not a true real-time release calendar.
- CIUI components are both text-based and may overweight news narrative. Its WUI snapshot is flagged as unreviewed.
- Fixed-baseline indices can sit far outside their calibration range after large shocks, so scenario sizes should be anchored to historical episodes.

## 7. In progress

- Realtime CCUI v2 (fixed pre-2020 baseline) and a scenario engine producing baseline / easing / stress paths with uncertainty bands, being built on the `CCUI-v2` branch.

## 8. Glossary

| Term | Meaning |
|---|---|
| CSCE | Canadian Survey of Consumer Expectations (Bank of Canada) |
| EPU | Economic Policy Uncertainty index (news-based) |
| WUI | World Uncertainty Index (text-based) |
| HAC | Heteroskedasticity- and autocorrelation-consistent standard errors |
| VARX | Vector autoregression with exogenous variables (not yet implemented here) |
| IRF | Impulse response function: the path of a variable after a one-time shock |
| SD / z-score | Standard deviations from the baseline mean |
