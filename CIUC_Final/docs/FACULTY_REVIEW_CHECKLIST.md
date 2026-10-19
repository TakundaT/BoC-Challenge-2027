# Faculty and Code-Review Sign-Off Checklist

Check off after reviewing a successful `run_final.R` execution.

- [ ] Entire `run_final.R` command succeeded and produced `output/TEST_STATUS.txt`.
- [ ] `output/tables/ciui_release_checks.csv` has no critical `FAIL`.
- [ ] `output/tables/replication_checks.csv` reproduces workbook references.
- [ ] `output/tables/wui_independent_checks.csv` reproduces dated WUI reference.
- [ ] All plot PNG files in `output/tables/figure_manifest.csv` are present, legible and have no clipped titles/legends.
- [ ] The latest completed quarter and exact source vintage are displayed in `output/RUN_README.md`.
- [ ] Source rights confirmed for included WUI data before public GitHub release.
- [ ] FRED EPU September 2026 quarantine status revisited with release metadata **after** month end.
- [ ] BOS and Statistics Canada extract definitions match official series and seasonal adjustment/accounting concepts.
- [ ] CCUI comparison from the actual team's latest dataset, not merely the bundled snapshot.
- [ ] 2008 WUI zero and unusually high 2025–26 readings discussed; no ad hoc adjustments.
- [ ] Alternative weights/correlation changes reviewed; weight selection documented.
- [ ] Results are presented as *EPU/WUI working CIUI specification*, not approved VIXI/BLP version.
- [ ] Investment relation and next-quarter fits interpreted as descriptive without causal overclaims.
- [ ] If used in Equation 2, re-estimate all parameters, check no duplicate EPU regressor and use appropriate lags.
- [ ] No private, licensed, or non-releasable firm survey data committed to a public repository.
- [ ] Presentation charts use consistent main titles and axes; limitations on methodology slide.
- [ ] Any newly approved data or recalibration increments a methodology/version label.
