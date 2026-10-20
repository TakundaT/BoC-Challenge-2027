> **v0.3 additions:** Check the bundled WUICAN table against original FRED CSV, experimental 50/50 EPU/WUI formula and logistic scale divisor 1.5, and ensure Eq2 comparisons are re-estimated. R runtime test must pass.

# Research handoff — review checklist

- [ ] Run R `source("run_pipeline.R")` successfully on a teammate's computer.
- [ ] Run R `source("tests/test_ciui.R")` (base R only).
- [ ] Confirm `output/tables/replication_checks.csv` all pass (EPU, US VIX, investment levels and growth).
- [ ] Compare logged/calibrated EPU with frozen quarterly workbook.
- [ ] Verify September 2026 EPU release anomaly with primary source; leave quarantined until verified.
- [ ] Check whether all included snapshot datasets can be redistributed within the team, then publicly if needed.
- [ ] Verify Canadian VIXI index identity, history/backtest status, usage license, and acquisition plan.
- [ ] Verify access to BLP within-firm uncertainty distribution/standard deviations; don't substitute BOS intentions.
- [ ] Choose defensible overlapping training periods and sensitivity weights for a full Canadian CIUI.
- [ ] Define the published CIUI scale (unbounded standardized / anchored vs 0–100).
- [ ] Document real-time availability/vintages before claiming forecasting power.
- [ ] Review additional descriptive analysis for look-ahead, selective breaks, false causality.
- [ ] Verify that CCUI original scripts/data remain untouched by the CIUI changes.

### Key priorities for coder teammates
1. Run the project in R 4.x and report any version-specific errors.
2. Add reproducible primary-source download and validation once rights are established.
3. Replace workbook exports with reviewed source-specific ingestion modules.
4. Add formal weight sensitivity, stationary/structural-break tests, versioned release pipeline.
5. Keep CIUI's publication-ready series out of the repo until all core data and methodology are approved.
