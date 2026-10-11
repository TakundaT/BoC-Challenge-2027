import numpy as np
import pandas as pd


def zscore(series: pd.Series) -> pd.Series:
    """Standardize a series using z-score (mean=0, std=1)."""
    s = pd.to_numeric(series, errors="coerce")
    std = s.std(ddof=1)
    if std == 0 or np.isnan(std):
        return pd.Series(0.0, index=s.index)
    return (s - s.mean()) / std


def build_ccui(df: pd.DataFrame) -> pd.DataFrame:
    """
    Build the CCUI using the aggregate BoC survey series.

    Real columns used:
    - date
    - inflation_uncertainty
    - job_loss_expectation
    - income_expectation (sign: inverted, higher income expectations = lower uncertainty)
    - financial_outlook (sign: inverted, better outlook = lower uncertainty)
    """
    required = [
        "date",
        "inflation_uncertainty",
        "job_loss_expectation",
        "income_expectation",
        "financial_outlook",
    ]

    missing = [col for col in required if col not in df.columns]
    if missing:
        raise ValueError(f"Missing required columns for CCUI: {missing}")

    out = df[required].copy().sort_values("date").reset_index(drop=True)

    # Standardize components
    out["inflation_uncertainty_z"] = zscore(out["inflation_uncertainty"])
    out["job_loss_expectation_z"] = zscore(out["job_loss_expectation"])
    
    # Invert income and financial outlook so higher values = lower uncertainty
    out["income_expectation_z"] = -zscore(out["income_expectation"])
    out["financial_outlook_z"] = -zscore(out["financial_outlook"])

    out["ccui_raw"] = (
        0.25 * out["inflation_uncertainty_z"]
        + 0.25 * out["job_loss_expectation_z"]
        + 0.25 * out["income_expectation_z"]
        + 0.25 * out["financial_outlook_z"]
    )

    min_val = out["ccui_raw"].min()
    max_val = out["ccui_raw"].max()

    if max_val == min_val:
        out["ccui"] = 50.0
    else:
        out["ccui"] = 100 * (out["ccui_raw"] - min_val) / (max_val - min_val)

    return out


if __name__ == "__main__":
    from data_cleaning import clean_data, extract_aggregate_variables
    from data_import import load_data

    raw = load_data()
    selected = extract_aggregate_variables(raw)
    cleaned = clean_data(selected)
    ccui = build_ccui(cleaned)

    print(ccui[["date", "ccui_raw", "ccui"]].head())
    print(ccui[["date", "ccui_raw", "ccui"]].tail())
    print(f"\nLatest CCUI: {ccui['ccui'].iloc[-1]:.2f}")
