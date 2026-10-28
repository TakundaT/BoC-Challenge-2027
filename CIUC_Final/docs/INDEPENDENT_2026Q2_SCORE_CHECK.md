# CIUI Score Walkthrough — 2026Q2 Snapshot (Independent Numerical Reference)

**This page is a preview for cross-checking only.** It was independently calculated
from the bundled Canadian EPU and Canada WUI research extracts, **not** emitted by
an RStudio run. A successful `source("run_final.R")` will create the
full current-quarter report at `output/RUN_README.md`.

| Calculation step | Snapshot result | Meaning |
|---|---:|---|
| Raw Canadian EPU quarterly mean | 748.886550 | Mean of 3 valid monthly values |
| Raw Canadian WUI quarterly value | 1.902009 | Published Canada WUI |
| EPU fixed-base z-score | 2.704169 | Transformed EPU above baseline |
| WUI fixed-base z-score | 8.100317 | Transformed WUI above baseline |
| Weighted EPU component | 1.352084 | 0.5 * EPU_z |
| Weighted WUI component | 4.050159 | 0.5 * WUI_z |
| Weighted raw composite | 5.402243 | Weighted component sum |
| Baseline raw-composite SD | 0.821026 | 64-quarter baseline dispersion |
| Standardized composite | 6.579869 | Recommended variable for regression |
| Display index (0-100) | 98.770971 | 100 * plogis(composite_z / 1.5) |
| EPU contribution in display points | 13.676686 | Shapley attribution from 50 |
| WUI contribution in display points | 35.094284 | Shapley attribution from 50 |

**Reconciliation:** 50 + 13.67669 + 35.09428 = 98.77097.

**Meaning:** 98.77 is a very high relative uncertainty score
on this EPU-WUI fixed-reference model. It is not a 98.77% likelihood of
a negative investment outcome. The WUI portion contributes more to the
large current index reading than EPU.

**Methodological scope:** Full intended EPU+Canadian VIXI and BLP variants
have not been assembled from complete licensed/historical data.
