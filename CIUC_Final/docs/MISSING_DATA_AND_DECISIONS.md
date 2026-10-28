> **2026-10-18 update:** A dated 2004Q1–2026Q2 FRED WUICAN research snapshot is now bundled. The essential **Canadian VIXI and BLP uncertainty** data remain missing. See [`INDEPENDENT_WUI_PREFLIGHT.md`](INDEPENDENT_WUI_PREFLIGHT.md).

# Missing CIUI inputs — practical research backlog

**Priority 1 — Canadian VIXI history (blocks core CIUI)**

- Candidate index: S&P/TSX 60 VIX (VIXI / .VIXI), volatility implied by XIU options, not US CBOE VIX and not the older Canadian VIXC.
- The workbook's verified source notes indicate index launch **2021-04-26**, with published/backtested history from **2017-01-04** (base date 2017-01-03). Backtested/prelaunch status must be documented separately.
- Source description/methodology: <https://www.spglobal.com/spdji/en/indices/indicators/sp-tsx-60-vix-index/> and <https://www.spglobal.com/spdji/en/documents/methodologies/methodology-sp-tsx-derivatives-indices.pdf>.
- **Action:** Ask your faculty supervisor / library / market-data provider for daily *official* index-level history and redistribution permissions, or find an authorized license. Verify index ticker, coverage, calendar, values, and backtested dates.
- Do not substitute legacy VIXC or US VIX; don't scrape paywalled data or fabricate observations.
- After review, aggregate daily observations to quarterly means and save validated output as `data/raw/canadian_vixi_quarterly.csv` with **exact columns** `quarter,vixi_mean` (e.g. `2021Q2,15.3` is a **format example only**, not a real observation). Remove this example before entering verified values.
- Decide on a common, fixed calibration period with EPU that has enough valid quarters, and seek faculty approval. Do not use the EPU-only 2004–2019 baseline for VIXI.

**Priority 2 — Bank of Canada BLP within-firm uncertainty (blocks extended CIUI)**

- BLP is a **monthly survey started in May 2021**; a research paper measures firm-level subjective uncertainty as dispersion of probabilistic sales forecasts.
- Bank of Canada papers: <https://www.bankofcanada.ca/2022/06/staff-discussion-paper-2022-14/> and <https://www.bankofcanada.ca/2025/11/staff-discussion-paper-2025-15/>.
- **Action:** Ask authors or survey-data custodians whether a publicly usable quarterly historical series of respondents' **within-firm standard deviations** or approved aggregated uncertainty is available; document weighting and minimum response counts.
- The published BOS investment intentions or credit balances **cannot be labeled BLP subjective uncertainty**. Don't invent a BLP score from public BOS.
- After verification, provide `data/raw/blp_subjective_uncertainty_quarterly.csv` with exact columns `quarter,blp_sd`. Choose unit, aggregation and common calibration window before using it.

**Priority 3 — calibration and methodology approvals**

- `data/config_candidate_calibration.csv` must contain one contiguous overlap window for each composite (core and extended) and `review_status=APPROVED`. It defaults to `PENDING_FACULTY_APPROVAL`. The run will remain incomplete until the source and approval gate is satisfied.
- Evaluate candidate weights (`50/50`, `60/40`, `40/60`; equal thirds for extended), time coverage and source independence.
- Decide index presentation: unbounded z-score (best for reproducible comparison), fixed-reference scale centered at 100 (unbounded), or sample 0–100 (historically revises as sample changes). Document differences versus CCUI.

**Priority 4 — validation, current data and real-time comparability**

- Monthly EPU: review the flagged **September 2026** release anomaly. Only clear quarantine after checking originator/redistributor current download and timing.
- Implement an independently verified official feed for VIXI once rights and access are secured; optional FRED and BOS staging functions exist now in `scripts/01_collect_sources.R`.
- Create **historical vintages** or verified release-calendar masks before reporting genuine pseudo/real-time predictive performance.
- For quarterly investment outcomes, preserve Statistics Canada national accounts definitions, chained-dollar nonadditivity, and publication dates.
- Test correlation with BOS intentions, investment growth, output, and CCUI; keep them OUTSIDE index ingredients until a conceptual justification exists.
- Graduate from a descriptive one-break scan to formal break / rolling model analysis if faculty wants hypothesis testing.
- Document provider licenses and decide whether the repository can be public.

**What to ask faculty now:** Can we access VIXI history through our institution? Can BLP researchers provide an aggregated subjective uncertainty time series? What common fixed baseline/weighting would they approve? Should the current deliverable be titled "EPU prototype" pending the full index?

## Source request email template

> Subject: Research data access request — Canadian investment uncertainty index  
>  
> We are building a quarterly Canadian Investment Uncertainty Index as part of a Bank of Canada research project. We seek a historical, properly sourced time series for [VIXI index levels / Business Leaders' Pulse within-firm subjective uncertainty] for academic use. Could you advise whether an approved downloadable history or an aggregated research series is available, and what conditions govern use or republication? We will cite the data source and distinguish published from backtested observations. Thank you.
