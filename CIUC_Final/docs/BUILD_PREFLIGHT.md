# CIUC_Final: Independent Build Preflight

- Reviewed snapshot: source workbook EPU + Canada WUI, quarterly observations.
- Frozen accepted EPU-WUI overlap: **90** quarters, 2004Q1-2026Q2.
- Fixed calibration: **64** quarters, 2004Q1-2019Q4.
- WUI source: FRED dataset updated 2026-07-31 (as documented in the packaged snapshot).
- EPU September 2026 is quarantined in input quality flags.
- 2026Q2 raw quarterly EPU: **748.88654990**.
- 2026Q2 quarterly WUI: **1.90200900**.
- 2026Q2 standardized combined CIUI: **6.579868910**.
- 2026Q2 display score: **98.770970945**.
- Maximum absolute difference versus 90-quarter independent reference: **4.84e-11**.
- Score-point reconciliation: **50 + 13.676686 + 35.094284 = 98.770971**.
- CCUI team comparison snapshot: **47** rows from 2014Q4 through 2026Q2.
- All required R modules exist; static comment/string-delimiter/bracket consistency checked.
- **Execution limitation:** R/Rscript binaries are not installed here. The new R plotting/reporting code was not run end-to-end in this environment. `source("run_final.R")` is required to validate R behavior and PNG rendering on your machine before public presentation.
- Input data rights/revision metadata and 2026Q3 EPU source anomaly require faculty/team review.
