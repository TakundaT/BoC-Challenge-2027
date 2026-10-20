> **New v0.3 source:** `data/raw/external_candidates/wuican_fred_table_2026-07-31_unreviewed.csv` (FRED WUICAN quarterly 2004Q1–2026Q2). See [`SOURCE_CATALOG.csv`](SOURCE_CATALOG.csv) and [`INDEPENDENT_WUI_PREFLIGHT.md`](INDEPENDENT_WUI_PREFLIGHT.md).

# Source data, file ownership and collection protocol

## Local frozen extracts bundled with the project

| File | Source | Frequency/coverage | Research role |
|---|---|---|---|
| `data/raw/epu_monthly.csv` | CIUI research workbook `Monthly` sheet; ultimately EPU / FRED | Monthly 1985–Sep 2026 (last flagged) | Prototype uncertainty input |
| `data/raw/epu_quality_flags.csv` | Research workbook source audit | September 2026 flagged | No provisional monthly EPU in verified output |
| `data/raw/us_vix_daily.csv` | Workbook `Daily Weekly` sheet | Daily 1990–2026 snapshot | **External only**, not Canadian volatility |
| `data/raw/bos_workbook_quarterly.csv` | Workbook `BOS Q` sheet (originally BoC Valet) | Quarterly, selection of variables | Validation/context |
| `data/raw/macro_workbook_quarterly.csv` | Workbook `Macro Q` sheet (originally Statistics Canada) | Quarterly from 1961 | Investment/GDP outcomes |
| `data/reference/quarterly_workbook_snapshot.csv` | Workbook `Quarterly Build` | 2004Q1–2026Q3 | Replication checks |
| `data/reference/workbook_quarterly_extended.csv` | Workbook `Quarterly Build` | Snapshot | Additional inspection |
| `docs/workbook_source_ledger.csv` | Workbook `Source Ledger` | 48 documented entries | Attribution and research provenance |

These are *workbook exports*, not first-hand retrieval in this code execution. See original source ledger for detailed release caveats, licensing and external URLs. No claim of historical real-time as-of publication status is made.

## Candidate component files

- `data/raw/canadian_vixi_quarterly.csv`: header only; no observations.
- `data/raw/blp_subjective_uncertainty_quarterly.csv`: header only; no observations.

They deliberately contain **no fictitious values**.

## Optional retrieval (staging only)

```r
source("scripts/01_collect_sources.R")
refresh_epu_fred()     # FRED CANEPUINDXM; writes data/incoming/epu_fred_new.csv
# install.packages("jsonlite") # one-time, optional for BoC JSON
refresh_bos_valet()    # BoC Valet public Business Outlook Survey group
```

The optional FRED function pulls `https://fred.stlouisfed.org/graph/fredgraph.csv?id=CANEPUINDXM` and the BOS function uses `https://www.bankofcanada.ca/valet/observations/group/Business_Outlook_Survey/json`. Public BoC Valet API documentation: <https://www.bankofcanada.ca/valet/docs>. It requires no API key; consult provider terms.

New downloads **do not** replace frozen files. Compare release timing, column definitions, dates, missingness, normalization params, and licensing with your faculty/coder before promotion. The BOS endpoint's output is **not** the BLP subjective probability-distribution data.

## Quarterly definition and temporal availability

All final observations use `YYYYQ#`. Monthly EPU quarter requires 3 separate months. US daily market series quarter requires >=30 positive daily rows spread across all three months. These criteria prevent most incomplete quarters but do not validate against an exchange holiday calendar.

Data end at the most recently completed quarter relative to when the pipeline runs; if a source has not updated, that quarter is retained with `NA`, not forward filled. Snapshots remain current-vintage data for the research archive.

## GitHub safety

Never commit tokens, authentication files, institutional data with restrictive licenses, or unreviewed incoming feeds. If a raw source has redistribution restrictions, keep only a documented collection script and local path template in the shared repository. Team must review rights before publishing.
