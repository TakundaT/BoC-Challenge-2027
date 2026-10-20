# Canadian Consumer Uncertainty Index (CCUI)

This project is set up for VS Code and can be run in either Python or R. I recommend Python for a smoother VS Code workflow and easier file handling for beginners.

## Recommended workflow
- Open the repo in VS Code
- Open the `CCUI` folder as the project root
- Create a virtual environment
- Install dependencies from `requirements.txt`
- Run the Python scripts in order

## Project structure
```
CCUI/
├── README.md
├── requirements.txt
├── data/
│   ├── raw/
│   │   └── sample_ccui_data.csv
│   └── processed/
├── scripts/
│   ├── 00_setup.py
│   ├── 01_data_import.py
│   ├── 02_data_cleaning.py
│   ├── 03_ccui_calculation.py
│   ├── 04_visualization.py
│   └── 05_run_pipeline.py
├── tests/
│   └── test_ccui.py
├── output/
│   ├── figures/
│   └── tables/
└── notebooks/
    └── exploratory_analysis.ipynb
```

## Core index formula
The survey side of the CCUI is a household income risk subindex (`scripts/build_ccui.py`), built from CES columns
`CES_C2_UNCERTAINTY_SHORT_TERM`, `CES_C4A_LOSE_JOB_Y/P/S` and `CES_C4A_FIND_JOB_Y/P/S`
(renamed in `scripts/data_cleaning.py` to `inflation_uncertainty_short`, `lose_job_y/p/s`, `find_job_y/p/s`;
`CES_C3_NEXT_12`/`CES_C3_PAST_12` are carried along as `wage_growth_next_12/past_12` if present):
```
lose_job_avg = mean(lose_job_y, lose_job_p, lose_job_s)      # skipna
find_job_avg = mean(find_job_y, find_job_p, find_job_s)      # skipna
household_risk_raw   = 0.4*z(lose_job_avg) - 0.4*z(find_job_avg) + 0.2*z(inflation_uncertainty_short)
household_risk_index = minmax_100(household_risk_raw)
CCUI_raw = 0.50*z(household_risk_raw) + 0.25*epu_z + 0.25*search_attention_z
CCUI     = minmax_100(CCUI_raw)
```
Outputs in `data/processed/`: `csce_components.csv` (raw/aggregate/standardized components, `household_risk_raw`,
`household_risk_index`) and `ccui_index.csv` (`date, household_risk_raw, household_risk_index, household_risk_z,
epu_z, search_attention_z, ccui_raw, ccui`). A missing required CES column raises an error listing it.

## VS Code setup
1. Open the repo in VS Code.
2. Open a terminal in the project root.
3. Create a virtual environment:
   ```bash
   python -m venv .venv
   ```
4. Activate it:
   - Windows: `.venv\Scripts\activate`
   - Mac/Linux: `source .venv/bin/activate`
5. Install requirements:
   ```bash
   pip install -r CCUI/requirements.txt
   ```
6. Run the pipeline:
   ```bash
   python CCUI/scripts/05_run_pipeline.py
   ```

## Data files
The project includes a sample CSV to let you test the pipeline quickly:
- `CCUI/data/raw/sample_ccui_data.csv`

This is only a placeholder dataset. Later you will replace it with real data from:
- Bank of Canada Consumer Expectations Survey
- Conference Board confidence series
- inflation forecast disagreement data
- Google Trends / sentiment anxiety measure

## Notes for beginners
- We standardize the component series before weighting so each variable is comparable.
- The index is scaled to a 0-100 range for easier interpretation.
- The script structure is intentionally simple and modular for learning and extension.
