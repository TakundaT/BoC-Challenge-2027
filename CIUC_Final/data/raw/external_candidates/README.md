# External Canada uncertainty research source (UNREVIEWED)

`wuican_fred_table_2026-07-31_unreviewed.csv` is a 2004Q1–2026Q2 dated historical table snapshot transcribed from https://fred.stlouisfed.org/data/WUICAN (World Uncertainty Index for Canada, Ahir, Bloom and Furceri, distributed by FRED). FRED displays a source-table "Last Updated" timestamp of 2026-07-31 for these observations. **The dataset must be checked against a directly downloaded official CSV before publication.**

The file has 90 contiguous quarters and includes zeros; code deliberately uses `log(1 + WUI)` rather than `log(WUI)`. The source is a RESEARCH CANDIDATE, not the proposed Canadian VIXI or BLP component.

Data priority: `wuican_quarterly_approved.csv` (if manually reviewed and supplied) > locked historical snapshot + vetted-compatible newly downloaded quarters > snapshot alone > staged download. The `run_all.R` refresh checks source vintage revisions, preserving historic observations rather than silently replacing them.

When the research team reviews official WUICAN historical data, it can create `wuican_quarterly_approved.csv` with `quarter,value` and record its approved date/license/parameter vintage.
