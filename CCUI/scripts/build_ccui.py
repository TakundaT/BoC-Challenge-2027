from pathlib import Path

import numpy as np
import pandas as pd

RAW_DIR = Path("CCUI/data/raw")
PROCESSED_DIR = Path("CCUI/data/processed")

EPU_FILE = RAW_DIR / "epu_index.csv"
TRENDS_FILE = RAW_DIR / "google_trends_recession_inflation_layoffs_mortgage_rates_cost_of_living.csv"

SURVEY_COLS = [
    "inflation_uncertainty",
    "job_loss_expectation",
    "income_expectation",
    "financial_outlook",
]

# +1: higher value = more uncertainty, -1: higher value = less uncertainty
SURVEY_SIGNS = {
    "inflation_uncertainty": 1,
    "job_loss_expectation": 1,
    "income_expectation": -1,
    "financial_outlook": -1,
}

Z_COLS = [
    "inflation_uncertainty_z",
    "job_loss_expectation_z",
    "income_expectation_z",
    "financial_outlook_z",
    "epu_z",
    "search_attention_z",
]


def zscore(series: pd.Series) -> pd.Series:
    """Standardize a series using z-score (mean=0, std=1)."""
    s = pd.to_numeric(series, errors="coerce")
    std = s.std(ddof=1)
    if std == 0 or np.isnan(std):
        return pd.Series(0.0, index=s.index)
    return (s - s.mean()) / std


def load_epu(path: Path = EPU_FILE) -> pd.DataFrame:
    df = pd.read_csv(path, parse_dates=["date"])
    return df[["date", "epu_index"]]


def load_trends(path: Path = TRENDS_FILE) -> pd.DataFrame:
    df = pd.read_csv(path, parse_dates=["date"])
    return df


def build_survey_components(survey_df: pd.DataFrame) -> pd.DataFrame:
    """Product 1: the cleaned survey series (raw values, no standardization)."""
    missing = [c for c in ["date"] + SURVEY_COLS if c not in survey_df.columns]
    if missing:
        raise ValueError(f"Missing required survey columns: {missing}")
    return survey_df[["date"] + SURVEY_COLS].sort_values("date").reset_index(drop=True)


def build_ccui(
    survey_df: pd.DataFrame,
    epu_df: pd.DataFrame,
    trends_df: pd.DataFrame,
) -> pd.DataFrame:
    """
    Product 2: the index. Merges survey + EPU + Google Trends on quarter-start
    date (left join on the survey dates), standardizes each component, and
    averages them with equal weights.
    """
    out = build_survey_components(survey_df)
    out["date"] = pd.to_datetime(out["date"])

    out = out.merge(epu_df, on="date", how="left")
    keyword_cols = [c for c in trends_df.columns if c != "date"]
    out = out.merge(trends_df, on="date", how="left")

    unmatched = out[["epu_index"] + keyword_cols].isna().any(axis=1)
    if unmatched.any():
        print(f"WARNING: no EPU/trends match for dates: {out.loc[unmatched, 'date'].dt.date.tolist()}")

    # Survey components
    for col, sign in SURVEY_SIGNS.items():
        out[f"{col}_z"] = sign * zscore(out[col])

    # EPU: higher = more uncertainty
    out["epu_z"] = zscore(out["epu_index"])

    # Search attention: average of keyword z-scores, treated as ONE component
    keyword_z = pd.concat([zscore(out[k]) for k in keyword_cols], axis=1)
    out["search_attention_z"] = keyword_z.mean(axis=1)

    # Equal weights across the six components
    out["ccui_raw"] = out[Z_COLS].mean(axis=1)

    min_val, max_val = out["ccui_raw"].min(), out["ccui_raw"].max()
    if max_val == min_val:
        out["ccui"] = 50.0
    else:
        out["ccui"] = 100 * (out["ccui_raw"] - min_val) / (max_val - min_val)

    return out


def save_outputs(survey_components: pd.DataFrame, ccui: pd.DataFrame) -> None:
    PROCESSED_DIR.mkdir(parents=True, exist_ok=True)

    survey_path = PROCESSED_DIR / "survey_components.csv"
    survey_components.to_csv(survey_path, index=False)
    print(f"Survey components saved to {survey_path}")

    index_path = PROCESSED_DIR / "ccui_index.csv"
    ccui[["date"] + Z_COLS + ["ccui_raw", "ccui"]].to_csv(index_path, index=False)
    print(f"CCUI index saved to {index_path}")


if __name__ == "__main__":
    from data_cleaning import clean_data, extract_aggregate_variables
    from data_import import load_data

    raw = load_data()
    cleaned = clean_data(extract_aggregate_variables(raw))

    survey_components = build_survey_components(cleaned)
    ccui = build_ccui(cleaned, load_epu(), load_trends())
    save_outputs(survey_components, ccui)

    print(ccui[["date", "ccui_raw", "ccui"]].head())
    print(ccui[["date", "ccui_raw", "ccui"]].tail())
    print(f"\nLatest CCUI: {ccui['ccui'].iloc[-1]:.2f}")