import numpy as np
import pandas as pd


def zscore(series: pd.Series) -> pd.Series:
    s = pd.to_numeric(series, errors="coerce")
    if s.std(ddof=1) == 0 or np.isnan(s.std(ddof=1)):
        return pd.Series(0, index=s.index)
    return (s - s.mean()) / s.std(ddof=1)


def compute_ccui(df: pd.DataFrame) -> pd.DataFrame:
    out = df.copy()

    out["inflation_uncertainty_std"] = zscore(out["inflation_uncertainty"])
    out["job_loss_expectations_std"] = zscore(out["job_loss_expectations"])
    out["consumer_confidence_std"] = zscore(out["consumer_confidence"])
    out["forecast_disagreement_std"] = zscore(out["forecast_disagreement"])
    out["anxiety_std"] = zscore(out["anxiety"])

    # Invert confidence so higher confidence lowers uncertainty
    out["consumer_confidence_risk"] = -out["consumer_confidence_std"]

    out["ccui_raw"] = (
        0.30 * out["inflation_uncertainty_std"]
        + 0.25 * out["job_loss_expectations_std"]
        + 0.20 * out["consumer_confidence_risk"]
        + 0.15 * out["forecast_disagreement_std"]
        + 0.10 * out["anxiety_std"]
    )

    min_val = out["ccui_raw"].min()
    max_val = out["ccui_raw"].max()

    if max_val == min_val:
        out["ccui_index"] = 50.0
    else:
        out["ccui_index"] = 100 * (out["ccui_raw"] - min_val) / (max_val - min_val)

    return out


if __name__ == "__main__":
    from 01_data_import import load_data
    from 02_data_cleaning import clean_data

    df = clean_data(load_data())
    result = compute_ccui(df)
    print(result[["date", "ccui_raw", "ccui_index"]].head())
