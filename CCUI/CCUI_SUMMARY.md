# Canadian Consumer Uncertainty Index (CCUI) — Progress Summary

## Overview
We have built a quarterly Canadian Consumer Uncertainty Index (CCUI) spanning 2014–2026 by combining two data sources: the Bank of Canada's Survey of Consumer Expectations (CSCE) and the Economic Policy Uncertainty (EPU) index. The index ranges from 0–100 and is designed to measure broad consumer uncertainty.

## Methodology

**Data sources:**
- **Household risk subindex** (50% weight): `0.4·z(lose_job_avg) − 0.4·z(find_job_avg) + 0.2·z(inflation_uncertainty_short)` from the BoC's quarterly SCE panel (job loss/finding expectations averaged over the Y/P/S series), scaled 0–100 as `household_risk_index`.
- **Economic Policy Uncertainty (50% weight)**: News-based index of policy uncertainty in Canada, log-transformed and standardized to reduce recent outliers.

**Construction:**
1. Standardize each component to mean 0, std dev 1 (z-scores).
2. Compute weighted average: CCUI_raw = 0.50·HouseholdRisk_z + 0.50·EPU_z (both z-scored over the same full sample).
3. Rescale to 0–100 using the sample min and max.

## Business Uncertainty Index (CIUI)

`CCUI/scripts/build_ciui.py` builds a comparable business-side index from the BOS and EPU. Its baseline business-risk subindex is `0.4·z(INVESTMACHEQUIPHIGHER + INVESTMACHEQUIPLOWER) − 0.4·z(BOS_INVESTMENT_MAGNITUDE) + 0.2·z(BELOW1 + ABOVE3)`, then CIUI is the 50/50 combination of z-scored business risk and log EPU, rescaled to 0–100. The optional `use_invest_machequip=True` variant substitutes `INVESTMACHEQUIP` for `BOS_INVESTMENT_MAGNITUDE` as the investment-optimism input.

**Weight justification:** EPU draws on five sources (three US-owned), but it is given equal weight to the survey: the CCUI is a 50/50 CSCE + EPU combination, so it is correlated with plain EPU (r ≈ 0.87 in levels).

## Data Quality & Findings

**Coverage:** 47 quarters from 2014Q4 to 2026Q2, no missing values.

**Key peaks:**
- **2020Q2 (COVID-19):** CCUI = 100, CSCE = 100. The reference peak for consumer uncertainty.
- **2025Q4–2026Q1 (Tariff era):** CCUI ≈ 89–91, CSCE ≈ 60–71. EPU remains elevated despite lower survey readings, suggesting policy/inflation uncertainty persists outside the survey's focus.

**Component correlations:**
- CSCE and EPU: r = 0.49 (moderate; EPU adds policy signal)

**Recent trend:** The latest reading (2026Q2) is 81.9, down from the 2025Q1 peak but still in the upper range of the 12-year history, indicating persistent uncertainty.

## Current Status & Next Steps

**Completed:**
- ✅ Data pipeline (import, clean, aggregate survey components, merge with external indices)
- ✅ Index construction and weighting
- ✅ Visualization with inflation overlay
- ✅ Preliminary validation (no missing values, correlations positive as expected)

**In progress:**
- 🔄 **Structural break analysis:** Identify quarters where the index or component relationships shifted (e.g., pre-COVID vs. tariff era)
- 🔄 **Rolling correlations:** Track when components stopped moving together

**Planned:**
1. **Verification:** Compare CCUI against other uncertainty measures (VIX, financial conditions indices, confidence surveys) to confirm it tracks known crises.
2. **Sensitivity analysis:** Test weight ranges (40/30/30, 60/20/20) to ensure rankings are robust.
3. **Nowcasting:** Assess whether the index leads or lags policy moves and market downturns.
4. **Documentation:** Finalize methodology note with data sources, calculation steps, and limitations.

## Limitations & Caveats

- **Sample revisions:** Z-scores and the 0–100 rescale use the full sample's mean and max, so adding new quarters revises all past values.
- **Survey aggregation:** The four CSCE components are unweighted averages; BoC releases them separately, so we have no official guidance on their relative importance.
- **EPU timing:** The 2025 EPU spike is persistent (6 quarters), not a single outlier. Log-transformation reduced but did not eliminate it, reflecting genuine tariff-era policy uncertainty.

## Deliverables

- `CCUI/scripts/build_ccui.py`: Index construction
- `CCUI/scripts/build_ciui.py`: BOS/EPU business uncertainty index construction
- `CCUI/scripts/visualize_ccui.py`: Plot with inflation overlay
- `CCUI/data/processed/ccui_index.csv`: Quarterly index values with component details
- `CCUI/output/figures/ccui_index.png`: Visualization

## Questions for Faculty Input

1. Should we weight the survey more heavily, or does 50/50 feel reasonable given the data quality?
2. Are there other Canadian uncertainty measures you'd recommend for validation?
3. Should the index fix the base period (e.g., 2019Q4 = 100) to avoid revision issues, or keep it as a relative 0–100 scale?
