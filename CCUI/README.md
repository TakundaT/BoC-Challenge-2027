# Canadian Consumer Uncertainty Index (CCUI)

The active Python builders construct CCUI v2 from the Bank of Canada's
consumer survey and the Canadian Economic Policy Uncertainty (EPU) index.
Run the commands below from the **repository root**, not the `CCUI` folder.

## Setup and run

```bash
python -m venv .venv
source .venv/bin/activate     # Windows: .venv\Scripts\activate
python -m pip install -r CCUI/requirements.txt

python CCUI/scripts/build_ccuiv2.py
python CCUI/scripts/build_ccui_adjusted.py
python CCUI/scripts/visualize_ccui.py
python CCUI/scripts/compare_old_new_ccui.py
python CCUI/scripts/audit_ccui_construction.py
python CCUI/scripts/evaluate_ccui_consumption_forecast.py
python -m pytest CCUI/tests/test_ccui.py CCUI/tests/test_evaluate_ccui_consumption_forecast.py
```

These commands use the existing inputs under `CCUI/data/raw/` and overwrite
their corresponding processed CSVs, figures, and tables. In particular,
`visualize_ccui.py` also rebuilds the full-sample index. Review or back up
outputs before running them. The comparison script's "old" series is a
reconstruction using 50% survey and 50% EPU, **not** the historical v1
index, which included Google Trends. Its output labels should not be read as
an exact comparison against historical v1.

Historical v1 inputs, scripts and outputs are preserved under
[`archive/v1/`](archive/v1/README.md); the archived scripts are not
self-contained and should not be run as-is. Other existing figures and
forecast results may also predate v2; check their provenance before presenting
them as v2 results.

## Core index formula
The survey side of the CCUI is a household income risk subindex (`scripts/build_ccuiv2.py`), built from CES columns
`CES_C2_UNCERTAINTY_SHORT_TERM`, `CES_C4A_LOSE_JOB_Y/P/S` and `CES_C4A_FIND_JOB_Y/P/S`
(renamed in `scripts/data_cleaning.py` to `inflation_uncertainty_short`, `lose_job_y/p/s`, `find_job_y/p/s`;
`CES_C3_NEXT_12`/`CES_C3_PAST_12` are carried along as `wage_growth_next_12/past_12` if present):
```
lose_job_avg = mean(lose_job_y, lose_job_p, lose_job_s)      # skipna
find_job_avg = mean(find_job_y, find_job_p, find_job_s)      # skipna
household_risk_raw   = 0.4*z(lose_job_avg) - 0.4*z(find_job_avg) + 0.2*z(inflation_uncertainty_short)
household_risk_index = minmax_100(household_risk_raw)
CCUI_raw = 0.50*z(household_risk_raw) + 0.50*epu_z
CCUI     = minmax_100(CCUI_raw)
```
Outputs in `data/processed/`: `csce_components.csv` (raw/aggregate/standardized components, `household_risk_raw`,
`household_risk_index`) and `ccui_index.csv` (`date, household_risk_raw, household_risk_index, household_risk_z,
epu_z, ccui_raw, ccui`). A missing required CES column raises an error listing it.
EPU is log-transformed before standardization. The full-sample index is
min-max scaled using the full sample, so it is descriptive, not real-time.

## Real-time-style series

`build_ccui_adjusted.py` produces expanding-window and fixed-baseline series
in `data/processed/`. The fixed baseline is 2014Q4–2019Q4, and both series
use a 100 + 10 × composite-z scale rather than full-sample min-max scaling.
The available dates assume publication 75 days after quarter-end for the
survey and 15 days for EPU; these are **placeholders**, not verified release
dates. For example, 2026Q3 is marked available on December 14, 2026 under
those assumptions. The inputs are current-vintage data, not archived historical
vintages, so these files do not reconstruct what was actually known in real
time. Fixed-baseline values can also change when source data are revised.

## Consumption forecast evaluation

After generating the v2 full-sample and real-time index files, run from the repository root:

```bash
python CCUI/scripts/evaluate_ccui_consumption_forecast.py
```

The evaluation compares expanding-window and fixed-baseline household-risk CCUI v2
against a consumption-only baseline at one, two and four quarters, on common
forecast dates. It assumes a one-quarter CCUI publication lag and scores forecasts
only after the fixed calibration period. The full-sample v2 index is used only in
descriptive regressions because its scaling uses the full sample.

Results and figures are saved under `CCUI/output/tables/` and `CCUI/output/figures/`
with `ccui_v2_consumption_` prefixes. Some comparisons may have too few observations.
This is a current-vintage pseudo-out-of-sample exercise, not a reconstruction of
historical data releases or revisions; the publication lag is an assumption.

## Other analyses

The separate `CIUC_Final` workflow reads the active `ccui_index.csv` for
comparisons when available. Previously generated CCUI comparisons there may
therefore reflect v1 and must be regenerated before presenting them as v2.
This does not change the separate CIUI index itself.

The optional risk-scenario workflow from the v2 branch has not yet been
integrated with this branch's Equation 3. In particular,
`visualize_ccui_v2_realtime.py` expects a scenario-series CSV that is not
produced by the commands above. Do not treat existing scenario outputs as a
validated run of the current Equation 3.
