# CCUI v2 uncertainty scenarios

Run from the repository root with the R packages already used by `04_equation_3.R`:

```sh
Rscript analysis/risk_scenarios/run_all_risk_scenarios.R
```

The wrapper rebuilds the fixed-baseline index, runs the existing Equation 3 workflow, and then generates the scenario outputs. The Equation 3 step uses the script's existing Statistics Canada and FRED inputs, so its standard R dependencies and data access are required.

For separate steps, run `build_ccui_v2_realtime.R`, then `04_equation_3.R`, then `run_uncertainty_scenarios.R`. The Eq. 3 workflow exports the v2 model coefficients, latest model controls, and Newey–West covariance only when the new index CSV exists; otherwise its existing outputs are unchanged.

Generated files are written to `output/risk_scenarios/`:

- `ccui_v2_realtime_series.csv` and `ccui_v2_realtime_metadata.md`
- `scenario_paths.csv` and `fig_uncertainty_scenarios.png`
- `scenario_assumptions.md`
- Eq. 3 coefficient, covariance, and model-input CSVs used by the scenario runner

The scenario engine uses first-differenced CCUI in the repo's single-equation Eq. 3 consumption-growth model. It holds non-uncertainty controls at their latest fitted values, applies six-quarter geometric shock paths (decay 0.75), and simulates coefficient uncertainty from the HAC covariance when available. It is not a VARX, impulse response, causal estimate, or unconditional forecast.

## Inflation scenarios (Option A: lagged CCUI in Eq. 6)

```
Rscript analysis/risk_scenarios/run_inflation_uncertainty_scenarios.R
```

Adds `ccui_v2_realtime_z` (lagged one quarter) to the Eq. 6 inflation equation for headline CPI and CPI-trim
(`pi_headline`/`pi`, `pi_trim` columns of `data/eq6_quarterly.csv`), then writes 6-quarter baseline/easing/stress
paths, delta-from-baseline figures and `inflation_ccui_model_summary.md` to `output/risk_scenarios/`.
A measure with missing inputs is skipped and reported as a blocker in the summary.
