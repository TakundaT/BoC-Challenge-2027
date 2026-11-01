"""
Real-time (fixed-baseline) CIUI v2.

Same inputs and weights as build_ciui.py; only the standardization differs
(mirrors build_ccui_adjusted.py, fixed mode):
  1. Every z-score uses a FIXED baseline period, so history is never revised
     when new quarters arrive (no look-ahead).
  2. No full-sample min-max rescale. Index = 100 + 10 * z, where 100 = mean
     of the baseline period and 10 points = 1 baseline SD.

Baseline is 2016Q2-2019Q4 (15 quarters): BOS_INVESTMENT_MAGNITUDE starts 2016Q2.
build_ciui.py is left untouched.

Output: CCUI/data/processed/ciui_realtime_fixedbase.csv
Run from the repo root:  python CCUI/scripts/build_ciui_realtime.py
"""
import sys
from pathlib import Path

import numpy as np
import pandas as pd

sys.path.insert(0, str(Path(__file__).resolve().parent))
from build_ciui import (  # noqa: E402
    BOS_FILE,
    CIUI_WEIGHTS,
    INFLATION_UNCERTAINTY_COLS,
    INVESTMENT_DISAGREEMENT_COLS,
    INVESTMENT_OPTIMISM_COL,
    INVESTMENT_OPTIMISM_SENSITIVITY_COL,
    PROCESSED_DIR,
    load_epu,
)

BASE_START = "2016-04-01"        # 2016Q2 (quarter-start dates)
BASE_END = "2019-10-01"          # 2019Q4
BASE_LEVEL, BASE_SCALE = 100.0, 10.0


def fixed_base_z(s: pd.Series, start: str = BASE_START, end: str = BASE_END) -> pd.Series:
    """z-score against the fixed baseline period; s must be indexed by date."""
    s = pd.to_numeric(s, errors="coerce")
    base = s.loc[start:end].dropna()
    sd = base.std(ddof=1)
    if len(base) < 2 or not sd or np.isnan(sd):
        raise ValueError("Baseline period has too few observations to standardize.")
    return (s - base.mean()) / sd


def build_ciui_realtime(
    survey_df: pd.DataFrame,
    epu_df: pd.DataFrame,
    use_invest_machequip: bool = False,
) -> pd.DataFrame:
    optimism_col = (
        INVESTMENT_OPTIMISM_SENSITIVITY_COL if use_invest_machequip else INVESTMENT_OPTIMISM_COL
    )
    cols = ["date"] + INVESTMENT_DISAGREEMENT_COLS + INFLATION_UNCERTAINTY_COLS + [optimism_col]
    missing = [c for c in cols if c not in survey_df.columns]
    if missing:
        raise ValueError(f"Missing required BOS columns: {missing}")

    df = survey_df[cols].copy()
    df["date"] = pd.to_datetime(df["date"])
    df = df.sort_values("date").set_index("date")

    dropped = df.index[df.isna().any(axis=1)]
    df = df.dropna()
    if len(dropped):
        print(f"[ciui-rt] dropped quarters with a blank input: "
              f"{[f'{d.year}Q{d.quarter}' for d in dropped if d >= pd.Timestamp(BASE_START)]}")

    out = pd.DataFrame(index=df.index)
    out["invest_disagreement"] = df[INVESTMENT_DISAGREEMENT_COLS].sum(axis=1, min_count=2)
    out["investment_optimism"] = df[optimism_col]
    out["inflation_uncertainty_proxy"] = df[INFLATION_UNCERTAINTY_COLS].sum(axis=1, min_count=2)

    out["invest_disagreement_z"] = fixed_base_z(out["invest_disagreement"])
    out["investment_optimism_z"] = fixed_base_z(out["investment_optimism"])
    out["inflation_uncertainty_proxy_z"] = fixed_base_z(out["inflation_uncertainty_proxy"])
    out["business_risk_raw"] = (
        0.4 * out["invest_disagreement_z"]
        - 0.4 * out["investment_optimism_z"]
        + 0.2 * out["inflation_uncertainty_proxy_z"]
    )
    out["business_risk_z"] = fixed_base_z(out["business_risk_raw"])

    epu = epu_df.copy()
    epu["date"] = pd.to_datetime(epu["date"])
    out = out.join(epu.set_index("date")["epu_index"], how="left")
    unmatched = out["epu_index"].isna()
    if unmatched.any():
        print(f"[ciui-rt] WARNING: no EPU for {out.index[unmatched].date.tolist()}")
    out["epu_z"] = fixed_base_z(np.log(out["epu_index"]))

    out["ciui_raw"] = sum(w * out[c] for c, w in CIUI_WEIGHTS.items())
    out["ciui"] = BASE_LEVEL + BASE_SCALE * out["ciui_raw"]
    return out.reset_index()


def save_outputs(df: pd.DataFrame) -> Path:
    PROCESSED_DIR.mkdir(parents=True, exist_ok=True)
    path = PROCESSED_DIR / "ciui_realtime_fixedbase.csv"
    cols = ["date", "business_risk_raw", "business_risk_z", "epu_z", "ciui_raw", "ciui"]
    df[cols].to_csv(path, index=False)
    return path


if __name__ == "__main__":
    from data_cleaning import clean_data, extract_aggregate_variables
    from data_import import load_data

    raw = load_data(file_name=str(BOS_FILE))
    cleaned = clean_data(extract_aggregate_variables(raw))
    result = build_ciui_realtime(cleaned, load_epu())
    print(f"Saved {save_outputs(result)}")
    print(f"Baseline {BASE_START[:7]} to {BASE_END[:7]}; index = {BASE_LEVEL:.0f} + {BASE_SCALE:.0f} * z")
    print(result[["date", "business_risk_z", "epu_z", "ciui_raw", "ciui"]].tail(6).round(2).to_string(index=False))
