from pathlib import Path

import numpy as np
import pandas as pd

RAW_DIR = Path("CCUI/data/raw")
PROCESSED_DIR = Path("CCUI/data/processed")

EPU_FILE = RAW_DIR / "epu_index.csv"
TRENDS_FILE = RAW_DIR / "google_trends_recession_inflation_layoffs_mortgage_rates_cost_of_living.csv"

# --- Household income risk subindex (survey side) ----------------------------
LOSE_JOB_COLS = ["lose_job_y", "lose_job_p", "lose_job_s"]
FIND_JOB_COLS = ["find_job_y", "find_job_p", "find_job_s"]
INFL_UNCERTAINTY_COL = "inflation_uncertainty_short"
REQUIRED_RISK_COLS = [INFL_UNCERTAINTY_COL] + LOSE_JOB_COLS + FIND_JOB_COLS
WAGE_COLS = ["wage_growth_next_12", "wage_growth_past_12"]

# household_risk_raw = 0.4*lose_job_z - 0.4*find_job_z + 0.2*infl_uncertainty_z
HOUSEHOLD_RISK_WEIGHTS = {
    "lose_job_z": 0.4,
    "find_job_z": -0.4,
    "infl_uncertainty_z": 0.2,
}

# --- CCUI components ----------------------------------------------------------
CCUI_Z_COLS = [
    "household_risk_z",
    "epu_z",
    "search_attention_z",
]
CCUI_WEIGHTS = {
    "household_risk_z": 0.50,
    "epu_z": 0.25,
    "search_attention_z": 0.25,
}
assert abs(sum(CCUI_WEIGHTS.values()) - 1.0) < 1e-9, "CCUI weights must sum to 1"


def zscore(series: pd.Series) -> pd.Series:
    """Standardize a series using z-score (mean=0, std=1)."""
    s = pd.to_numeric(series, errors="coerce")
    std = s.std(ddof=1)
    if std == 0 or np.isnan(std):
        return pd.Series(0.0, index=s.index)
    return (s - s.mean()) / std


def minmax_100(series: pd.Series) -> pd.Series:
    """Rescale a series to 0-100 (min -> 0, max -> 100)."""
    min_val, max_val = series.min(), series.max()
    if max_val == min_val:
        return pd.Series(50.0, index=series.index)
    return 100 * (series - min_val) / (max_val - min_val)


def load_epu(path: Path = EPU_FILE) -> pd.DataFrame:
    df = pd.read_csv(path, parse_dates=["date"])
    return df[["date", "epu_index"]]


def load_trends(path: Path = TRENDS_FILE) -> pd.DataFrame:
    return pd.read_csv(path, parse_dates=["date"])


def add_labor_risk_aggregates(df: pd.DataFrame) -> pd.DataFrame:
    """Add lose_job_avg and find_job_avg (mean of the Y/P/S series, skipna)."""
    out = df.copy()
    out["lose_job_avg"] = out[LOSE_JOB_COLS].mean(axis=1, skipna=True)
    out["find_job_avg"] = out[FIND_JOB_COLS].mean(axis=1, skipna=True)
    return out


def build_csce_components(survey_df: pd.DataFrame) -> pd.DataFrame:
    """
    Product 1: the CSCE household risk components (raw survey series, aggregates,
    standardized sub-components, household_risk_raw and household_risk_index 0-100).
    """
    missing = [c for c in ["date"] + REQUIRED_RISK_COLS if c not in survey_df.columns]
    if missing:
        raise ValueError(f"Missing required survey columns for household risk index: {missing}")

    keep = ["date"] + REQUIRED_RISK_COLS + [c for c in WAGE_COLS if c in survey_df.columns]
    out = survey_df[keep].sort_values("date").reset_index(drop=True)
    out = add_labor_risk_aggregates(out)

    out["lose_job_z"] = zscore(out["lose_job_avg"])
    out["find_job_z"] = zscore(out["find_job_avg"])
    out["infl_uncertainty_z"] = zscore(out[INFL_UNCERTAINTY_COL])

    out["household_risk_raw"] = sum(w * out[col] for col, w in HOUSEHOLD_RISK_WEIGHTS.items())
    out["household_risk_index"] = minmax_100(out["household_risk_raw"])
    return out


def build_ccui(
    survey_df: pd.DataFrame,
    epu_df: pd.DataFrame,
    trends_df: pd.DataFrame,
) -> pd.DataFrame:
    """
    Product 2: the CCUI. Combines three components on quarter-start date
    (left join on the survey dates), each standardized, weighted by relevance:
      1. Household risk (sub-index from the survey)
      2. EPU
      3. Search attention (average of Google Trends keyword z-scores)
    """
    out = build_csce_components(survey_df)
    out["date"] = pd.to_datetime(out["date"])

    out = out.merge(epu_df, on="date", how="left")
    keyword_cols = [c for c in trends_df.columns if c != "date"]
    out = out.merge(trends_df, on="date", how="left")

    unmatched = out[["epu_index"] + keyword_cols].isna().any(axis=1)
    if unmatched.any():
        print(f"WARNING: no EPU/trends match for dates: {out.loc[unmatched, 'date'].dt.date.tolist()}")

    # Component 1: household risk, standardized so it sits on the same scale as the others
    out["household_risk_z"] = zscore(out["household_risk_raw"])

    # Component 2: EPU (higher = more uncertainty)
    out["epu_z"] = zscore(np.log(out["epu_index"]))

    # Component 3: search attention, average of keyword z-scores treated as ONE component
    keyword_z = pd.concat([zscore(out[k]) for k in keyword_cols], axis=1)
    out["search_attention_z"] = keyword_z.mean(axis=1)

    # Weighting across the three CCUI components
    out["ccui_raw"] = sum(w * out[col] for col, w in CCUI_WEIGHTS.items())
    out["ccui"] = minmax_100(out["ccui_raw"])

    return out


def save_outputs(csce_components: pd.DataFrame, ccui: pd.DataFrame) -> None:
    PROCESSED_DIR.mkdir(parents=True, exist_ok=True)

    csce_path = PROCESSED_DIR / "csce_components.csv"
    csce_components.to_csv(csce_path, index=False)
    print(f"CSCE components saved to {csce_path}")

    index_path = PROCESSED_DIR / "ccui_index.csv"
    cols = ["date", "household_risk_raw", "household_risk_index"] + CCUI_Z_COLS + ["ccui_raw", "ccui"]
    ccui[cols].to_csv(index_path, index=False)
    print(f"CCUI index saved to {index_path}")


if __name__ == "__main__":
    from data_cleaning import clean_data, extract_aggregate_variables
    from data_import import load_data

    raw = load_data()
    cleaned = clean_data(extract_aggregate_variables(raw))

    csce_components = build_csce_components(cleaned)
    ccui = build_ccui(cleaned, load_epu(), load_trends())
    save_outputs(csce_components, ccui)

    print(ccui[["date", "household_risk_index", "ccui"]].head())
    print(ccui[["date", "household_risk_index", "ccui"]].tail())
    print(f"\nLatest household risk index: {ccui['household_risk_index'].iloc[-1]:.2f}")
    print(f"Latest CCUI: {ccui['ccui'].iloc[-1]:.2f}")
