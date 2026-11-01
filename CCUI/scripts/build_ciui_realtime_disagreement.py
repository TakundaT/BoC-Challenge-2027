"""
Real-time CIUI v2 with a price/wage-disagreement inflation input.

Identical to build_ciui_realtime.py (same fixed 2016Q2-2019Q4 baseline, weights
0.4 / -0.4 / 0.2 inside business risk, 50/50 with EPU, index = 100 + 10 * z)
except for the inflation slot. The original input is the share of firms expecting
2-year CPI below 1% or above 3% (BELOW1 + ABOVE3), which measures a level shift in
expectations. Here the slot is the average of three BOS disagreement measures,
each the share of firms expecting a higher OR lower rate of change than last year:
  - input prices   (INPUTSGREATER + INPUTSLESSER)
  - output prices  (OUTPUTSGREATER + OUTPUTSLESSER)
  - wage costs     (COSTSHIGHER + COSTSLOWER)
This is closer in concept to the CCUI's inflation-uncertainty input.

build_ciui_realtime.py is left untouched so the original series can be reproduced.

Output: CCUI/data/processed/ciui_realtime_disagreement.csv
Run from the repo root:  python CCUI/scripts/build_ciui_realtime_disagreement.py
"""
import sys
from pathlib import Path

import numpy as np
import pandas as pd

sys.path.insert(0, str(Path(__file__).resolve().parent))
from build_ciui import (  # noqa: E402
    BOS_FILE,
    CIUI_WEIGHTS,
    INVESTMENT_DISAGREEMENT_COLS,
    INVESTMENT_OPTIMISM_COL,
    INVESTMENT_OPTIMISM_SENSITIVITY_COL,
    PROCESSED_DIR,
    load_epu,
)
from build_ciui_realtime import (  # noqa: E402
    BASE_END,
    BASE_LEVEL,
    BASE_SCALE,
    BASE_START,
    fixed_base_z,
)

PRICE_DISAGREEMENT_PAIRS = [
    ("INPUTSGREATER", "INPUTSLESSER"),
    ("OUTPUTSGREATER", "OUTPUTSLESSER"),
    ("COSTSHIGHER", "COSTSLOWER"),
]
PRICE_DISAGREEMENT_COLS = [c for pair in PRICE_DISAGREEMENT_PAIRS for c in pair]


def build_ciui_realtime_disagreement(
    survey_df: pd.DataFrame,
    epu_df: pd.DataFrame,
    use_invest_machequip: bool = False,
) -> pd.DataFrame:
    optimism_col = (
        INVESTMENT_OPTIMISM_SENSITIVITY_COL if use_invest_machequip else INVESTMENT_OPTIMISM_COL
    )
    cols = ["date"] + INVESTMENT_DISAGREEMENT_COLS + PRICE_DISAGREEMENT_COLS + [optimism_col]
    missing = [c for c in cols if c not in survey_df.columns]
    if missing:
        raise ValueError(f"Missing required BOS columns: {missing}")

    df = survey_df[cols].copy()
    df["date"] = pd.to_datetime(df["date"])
    df = df.sort_values("date").set_index("date")
    df = df.apply(pd.to_numeric, errors="coerce")

    dropped = df.index[df.isna().any(axis=1)]
    df = df.dropna()
    if len(dropped):
        print(f"[ciui-rt-disagree] dropped quarters with a blank input: "
              f"{[f'{d.year}Q{d.quarter}' for d in dropped if d >= pd.Timestamp(BASE_START)]}")

    out = pd.DataFrame(index=df.index)
    out["invest_disagreement"] = df[INVESTMENT_DISAGREEMENT_COLS].sum(axis=1, min_count=2)
    out["investment_optimism"] = df[optimism_col]
    out["inflation_uncertainty_proxy"] = pd.concat(
        [df[a] + df[b] for a, b in PRICE_DISAGREEMENT_PAIRS], axis=1
    ).mean(axis=1)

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
        print(f"[ciui-rt-disagree] WARNING: no EPU for {out.index[unmatched].date.tolist()}")
    out["epu_z"] = fixed_base_z(np.log(out["epu_index"]))

    out["ciui_raw"] = sum(w * out[c] for c, w in CIUI_WEIGHTS.items())
    out["ciui"] = BASE_LEVEL + BASE_SCALE * out["ciui_raw"]
    return out.reset_index()


def save_outputs(df: pd.DataFrame) -> Path:
    PROCESSED_DIR.mkdir(parents=True, exist_ok=True)
    path = PROCESSED_DIR / "ciui_realtime_disagreement.csv"
    cols = ["date", "business_risk_raw", "business_risk_z", "epu_z", "ciui_raw", "ciui"]
    df[cols].to_csv(path, index=False)
    return path


if __name__ == "__main__":
    from data_import import load_data

    raw = load_data(file_name=str(BOS_FILE))
    result = build_ciui_realtime_disagreement(raw, load_epu())
    print(f"Saved {save_outputs(result)}")
    print(f"Baseline {BASE_START[:7]} to {BASE_END[:7]}; index = {BASE_LEVEL:.0f} + {BASE_SCALE:.0f} * z")
    print(result[["date", "business_risk_z", "epu_z", "ciui_raw", "ciui"]].tail(6).round(2).to_string(index=False))
