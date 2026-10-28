from pathlib import Path

import numpy as np
import pandas as pd

RAW_DIR = Path("CCUI/data/raw")
PROCESSED_DIR = Path("CCUI/data/processed")

EPU_FILE = RAW_DIR / "epu_index.csv"
BOS_FILE = (
    Path(__file__).resolve().parents[2]
    / "CIUC_Final/data/raw/Business_Outlook_Survey-ed-2026-07-01.csv"
)

INVESTMENT_DISAGREEMENT_COLS = [
    "INVESTMACHEQUIPHIGHER",
    "INVESTMACHEQUIPLOWER",
]
INVESTMENT_OPTIMISM_COL = "BOS_INVESTMENT_MAGNITUDE"
INVESTMENT_OPTIMISM_SENSITIVITY_COL = "INVESTMACHEQUIP"
INFLATION_UNCERTAINTY_COLS = ["BELOW1", "ABOVE3"]

CIUI_Z_COLS = [
    "business_risk_z",
    "epu_z",
]
CIUI_WEIGHTS = {
    "business_risk_z": 0.50,
    "epu_z": 0.50,
}
assert abs(sum(CIUI_WEIGHTS.values()) - 1.0) < 1e-9, "CIUI weights must sum to 1"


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


def build_business_risk_components(
    survey_df: pd.DataFrame,
    use_invest_machequip: bool = False,
) -> pd.DataFrame:
    """Build BOS risk components; optionally use INVESTMACHEQUIP for optimism."""
    optimism_col = (
        INVESTMENT_OPTIMISM_SENSITIVITY_COL
        if use_invest_machequip
        else INVESTMENT_OPTIMISM_COL
    )
    required_cols = (
        ["date"]
        + INVESTMENT_DISAGREEMENT_COLS
        + INFLATION_UNCERTAINTY_COLS
        + [optimism_col]
    )
    missing = [col for col in required_cols if col not in survey_df.columns]
    if missing:
        raise ValueError(f"Missing required BOS columns for business risk index: {missing}")

    out = survey_df[required_cols].copy().sort_values("date").reset_index(drop=True)
    out = out.dropna(subset=required_cols[1:]).reset_index(drop=True)
    out["invest_disagreement"] = out[INVESTMENT_DISAGREEMENT_COLS].sum(axis=1, min_count=2)
    out["investment_optimism"] = out[optimism_col]
    out["inflation_uncertainty_proxy"] = out[INFLATION_UNCERTAINTY_COLS].sum(
        axis=1, min_count=2
    )

    out["invest_disagreement_z"] = zscore(out["invest_disagreement"])
    out["investment_optimism_z"] = zscore(out["investment_optimism"])
    out["inflation_uncertainty_proxy_z"] = zscore(out["inflation_uncertainty_proxy"])
    out["business_risk_raw"] = (
        0.4 * out["invest_disagreement_z"]
        - 0.4 * out["investment_optimism_z"]
        + 0.2 * out["inflation_uncertainty_proxy_z"]
    )
    out["business_risk_index"] = minmax_100(out["business_risk_raw"])
    return out


def build_ciui(
    survey_df: pd.DataFrame,
    epu_df: pd.DataFrame,
    use_invest_machequip: bool = False,
) -> pd.DataFrame:
    """Combine the BOS business-risk subindex and EPU with equal weights."""
    out = build_business_risk_components(survey_df, use_invest_machequip)
    out["date"] = pd.to_datetime(out["date"])
    out = out.merge(epu_df, on="date", how="left")

    unmatched = out["epu_index"].isna()
    if unmatched.any():
        print(f"WARNING: no EPU match for dates: {out.loc[unmatched, 'date'].dt.date.tolist()}")

    out["business_risk_z"] = zscore(out["business_risk_raw"])
    out["epu_z"] = zscore(np.log(out["epu_index"]))
    out["ciui_raw"] = sum(w * out[col] for col, w in CIUI_WEIGHTS.items())
    out["ciui"] = minmax_100(out["ciui_raw"])
    return out


def save_outputs(components: pd.DataFrame, ciui: pd.DataFrame) -> None:
    PROCESSED_DIR.mkdir(parents=True, exist_ok=True)

    components_path = PROCESSED_DIR / "ciui_components.csv"
    components.to_csv(components_path, index=False)
    print(f"CIUI components saved to {components_path}")

    index_path = PROCESSED_DIR / "ciui_index.csv"
    cols = [
        "date",
        "business_risk_raw",
        "business_risk_index",
        *CIUI_Z_COLS,
        "ciui_raw",
        "ciui",
    ]
    ciui[cols].to_csv(index_path, index=False)
    print(f"CIUI index saved to {index_path}")


if __name__ == "__main__":
    from data_cleaning import clean_data, extract_aggregate_variables
    from data_import import load_data

    raw = load_data(file_name=str(BOS_FILE))
    cleaned = clean_data(extract_aggregate_variables(raw))

    components = build_business_risk_components(cleaned)
    ciui = build_ciui(cleaned, load_epu())
    save_outputs(components, ciui)

    print(ciui[["date", "business_risk_index", "ciui"]].head())
    print(ciui[["date", "business_risk_index", "ciui"]].tail())
    print(f"\nLatest business risk index: {ciui['business_risk_index'].iloc[-1]:.2f}")
    print(f"Latest CIUI: {ciui['ciui'].iloc[-1]:.2f}")
