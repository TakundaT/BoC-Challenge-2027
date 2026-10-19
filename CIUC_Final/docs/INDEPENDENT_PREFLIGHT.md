> **Archived v0.2 EPU-only preflight.** For the new EPU/WUI v0.3 source and formula checks, see [`INDEPENDENT_WUI_PREFLIGHT.md`](INDEPENDENT_WUI_PREFLIGHT.md).

# Independent numeric preflight (Python) — NOT an R execution test

Prepared from the frozen CSV extracts, prior to handing the CIUI R project to the team.
**The actual R script requires a first run on a machine with R installed.**

## Source inventory
- Canada EPU monthly: 501 rows (September 2026 quarantined).
- US VIX daily: 9486 rows, 191 blank daily values excluded.
- BOS quarterly research extract: 116 rows.
- Macro quarterly research extract: 262 rows.
- Frozen quarterly reference: 91 rows.

## Fixed 2004Q1–2019Q4 baseline (64 quarters)
- Mean `log(quarterly EPU)`: `5.011494417963808`
- Sample SD `log(quarterly EPU)`: `0.594302080587027`
- Mean `log(quarterly US VIX)`: `2.837531258854332`
- Sample SD `log(quarterly US VIX)`: `0.335522296855486`

## Reproduction versus workbook
- EPU mean maximum absolute error: `5.7e-14`
- EPU z maximum absolute error: `3.0e-15`
- US VIX mean maximum absolute error: `1.5e-14`
- EPU + US VIX comparison maximum absolute error: `< 2e-15`
- Investment levels: exact match for 90 checked quarters.
- Investment quarterly growth maximum absolute error: `1.56e-13` percentage points.
- Coverage 2004Q1–2026Q3: 91 skeleton quarters; EPU complete 90; BOS investment intentions valid 90; real investment growth valid 90.

## Descriptive research statistics (NOT regressions or causal findings)
- EPU_z(t) versus same-quarter real nonresidential tangible investment growth: `r = -0.207` (n=90).
- EPU_z(t) versus one-quarter-later growth: `r = -0.144` (n=89).
- EPU_z(t) versus two-quarters-later growth: `r = -0.099` (n=88).
- EPU_z(t) versus four-quarters-later growth: `r = -0.003` (n=86).
- CCUI 0–100 versus EPU-only z over overlapping 47 quarters: `r = 0.740` (descriptive, no normalization of scales required for correlation).

These statistics should not be presented as the Canadian CIUI's final properties, nor as evidence of real-time forecastability.

**Status:** Independent CSV/math replication passed. Actual R runtime tests and dataset redistribution review are still pending.
