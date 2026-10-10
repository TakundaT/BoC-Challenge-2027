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
```
CCUI(t) = 0.30 * InflationUncertainty
       + 0.25 * JobLossExpectations
       + 0.20 * ConsumerConfidenceRisk
       + 0.15 * ForecastDisagreement
       + 0.10 * Anxiety
```

Where `ConsumerConfidenceRisk` is the inverse of consumer confidence after standardization.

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
