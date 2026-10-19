# Independent EPU–WUI research preflight (not an R execution)

**Prepared:** 2026-10-18. **Status:** independent Python arithmetic verification of the formulas and the packaged source-table data. The R scripts must still be executed in RStudio/CI (R is unavailable in the authoring environment).

## Sources and coverage

- Canadian EPU: 2004Q1–2026Q2 accepted in the workbook; September 2026 quarantined. EPU source: https://fred.stlouisfed.org/series/CANEPUINDXM
- Canadian WUICAN: **90 contiguous quarterly observations, 2004Q1–2026Q2**, copied directly from the FRED WUICAN source data table at https://fred.stlouisfed.org/data/WUICAN (its snapshot was reported updated **2026-07-31**). FRED main series now reports newer observations; the code fetches those when online. Archived source values are **UNREVIEWED until independently compared with a fresh original CSV**.
- Source filename: `data/raw/external_candidates/wuican_fred_table_2026-07-31_unreviewed.csv`.
- Valid calibration: 64 complete quarters, 2004Q1–2019Q4.

## Independent formula verification

The provided workbook's EPU baseline log mean = **5.01149441796**, sample SD = **0.59430208059**.

WUI baseline `log1p(WUICAN)` mean = **0.14572198079**, sample SD = **0.11353645059**.

EPU/WUI 50:50 raw composite calibration-period sample SD = **0.82102593146**.

Composite standardized = `(.5*EPU_z + .5*WUI_z)/0.82102593146`.

0–100 display score = `100*plogis(standardized/1.5)`.

**Most recent quarter supported by *both* accepted EPU and the packaged WUI source:** **2026Q2**.

| Quantity (2026Q2) | Independent check |
|---|---:|
| EPU z | 2.704169 |
| WUICAN raw | 1.902009 |
| WUI log1p z | 8.100317 |
| EPU/WUI composite raw | 5.402243 |
| Composite standardized | 6.579869 |
| Logistic display score | **98.771 / 100** |
| EPU-only logistic reference score | 85.849 / 100 |
| Quarterly tangible business investment log growth | +2.898% |

The score near 99 **does not mean** 99% uncertainty, 99% recession probability, or a predicted 99% investment loss. It says both current *text-based* uncertainty signals are exceptionally high relative to 2004–2019 under this fixed display mapping.

## Preliminary diagnostic red flags

- EPU/WUI Pearson correlation across 90 quarters: **r = 0.601**.
- Correlation between experimental standardized composite and **contemporaneous tangible business investment growth**: **r = −0.091** across 90 quarters.
- Correlation with tangible investment growth **one quarter later**: **r = −0.126** (89 quarterly pairs).
- Correlation with CCUI: **r = 0.582** over 47 common quarterly observations. **Do not compare score levels**, because CCUI uses a different 0–100 formula.
- 2008Q4 WUICAN is **0.0000** despite severe financial turmoil. The experimental composite scores about **48.73/100** in 2008Q4 while EPU-only is **68.40/100**. WUI may fail to capture some important uncertainty episodes.
- In 2020Q2, WUICAN = **0.1380**, and the experimental composite score is about **69.44**, versus EPU-only **80.91**.

**Research implication:** This *runs* as a Canadian text-based uncertainty experiment, but initial data do **not** establish it as an investment-specific uncertainty measure. We still need genuine Canadian VIXI/BLP inputs, better economic validation with controls, and faculty review before publication as the CIUI.

## Comparison checks before submission

- Re-run `source("tests/test_ciui_full.R")` in RStudio.
- Compare the newly downloaded official WUICAN CSV with this manually transcribed source table. Automatic refresh compares history at 0.001 tolerance and refuses material historical changes without review.
- Check precise WUICAN publication timing, EPU monthly release, and cross-sectional survey disclosure before claiming live nowcasts.
