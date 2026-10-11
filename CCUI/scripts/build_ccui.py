from pathlib import Path

import numpy as np
import pandas as pd

RAW_DIR = Path("CCUI/data/raw")
PROCESSED_DIR = Path("CCUI/data/processed")

EPU_FILE = RAW_DIR / "epu_index.csv"
TRENDS_FILE = RAW_DIR / "google_trends_recession_inflation_layoffs_mortgage_rates_cost_of_living.csv"

# --- CSCE Uncertainty Indicator (sub-index built from the survey) -------------
CSCE_COLS = [
    "inflation_uncertainty",
    "job_loss_expectation",
    "income_expectation",
    "financial_outlook",
]

# +1: higher value = more uncertainty, -1: higher value = less uncertainty
CSCE_SIGNS = {
    "inflation_uncertainty": 1,
    "job_loss_expectation": 1,
    "income_expectation": -1,
    "financial_outlook": -1,
}

CSCE_Z_COLS = [f"{c}_z" for c in CSCE_COLS]

# --- CCUI components ----------------------------------------------------------
CCUI_Z_COLS = [
    "csce_z",
    "epu_z",
    "search_attention_z",
]
CCUI_WEIGHTS = {
    "csce_z": 0.50,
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


def build_csce_components(survey_df: pd.DataFrame) -> pd.DataFrame:
    """Product 1: the cleaned CSCE survey series (raw values, no standardization)."""
    missing = [c for c in ["date"] + CSCE_COLS if c not in survey_df.columns]
    if missing:
        raise ValueError(f"Missing required survey columns: {missing}")
    return survey_df[["date"] + CSCE_COLS].sort_values("date").reset_index(drop=True)


def build_csce_indicator(csce_df: pd.DataFrame) -> pd.DataFrame:
    """
    Build the CSCE Uncertainty Indicator from the four survey series.
    Adds standardized (sign-adjusted) components, csce_raw and csce_indicator (0-100).
    """
    out = csce_df.copy()
    for col, sign in CSCE_SIGNS.items():
        out[f"{col}_z"] = sign * zscore(out[col])

    out["csce_raw"] = out[CSCE_Z_COLS].mean(axis=1)
    out["csce_indicator"] = minmax_100(out["csce_raw"])
    return out


def build_ccui(
    survey_df: pd.DataFrame,
    epu_df: pd.DataFrame,
    trends_df: pd.DataFrame,
) -> pd.DataFrame:
    """
    Product 2: the CCUI. Combines three components on quarter-start date
    (left join on the survey dates), each standardized, with equal weights:
      1. CSCE Uncertainty Indicator (sub-index from the survey)
      2. EPU
      3. Search attention (average of Google Trends keyword z-scores)
    """
    out = build_csce_indicator(build_csce_components(survey_df))
    out["date"] = pd.to_datetime(out["date"])

    out = out.merge(epu_df, on="date", how="left")
    keyword_cols = [c for c in trends_df.columns if c != "date"]
    out = out.merge(trends_df, on="date", how="left")

    unmatched = out[["epu_index"] + keyword_cols].isna().any(axis=1)
    if unmatched.any():
        print(f"WARNING: no EPU/trends match for dates: {out.loc[unmatched, 'date'].dt.date.tolist()}")

    # Component 1: CSCE sub-index, standardized so it sits on the same scale as the others
    out["csce_z"] = zscore(out["csce_raw"])

    # Component 2: EPU (higher = more uncertainty)
    out["epu_z"] = zscore(np.log(out["epu_index"]))

    # Component 3: search attention, average of keyword z-scores treated as ONE component
    keyword_z = pd.concat([zscore(out[k]) for k in keyword_cols], axis=1)
    out["search_attention_z"] = keyword_z.mean(axis=1)

    # Equal weights across the three CCUI components
    out["ccui_raw"] = sum(w * out[col] for col, w in CCUI_WEIGHTS.items())
    out["ccui"] = minmax_100(out["ccui_raw"])

    return out


def save_outputs(csce_components: pd.DataFrame, ccui: pd.DataFrame) -> None:
    PROCESSED_DIR.mkdir(parents=True, exist_ok=True)

    csce_path = PROCESSED_DIR / "csce_components.csv"
    csce_components.to_csv(csce_path, index=False)
    print(f"CSCE components saved to {csce_path}")

    index_path = PROCESSED_DIR / "ccui_index.csv"
    cols = ["date"] + CSCE_Z_COLS + ["csce_raw", "csce_indicator"] + CCUI_Z_COLS + ["ccui_raw", "ccui"]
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

    print(ccui[["date", "csce_indicator", "ccui"]].head())
    print(ccui[["date", "csce_indicator", "ccui"]].tail())
    print(f"\nLatest CSCE Uncertainty Indicator: {ccui['csce_indicator'].iloc[-1]:.2f}")
    print(f"Latest CCUI: {ccui['ccui'].iloc[-1]:.2f}")