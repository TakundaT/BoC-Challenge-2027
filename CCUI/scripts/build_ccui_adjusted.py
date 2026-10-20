"""
Real-time (vintage-consistent) CCUI.

Fixes three issues in build_ccui.py:
  1. Look-ahead bias: z-scores use only data available up to each quarter
     (expanding window), or a FIXED baseline period (never revised).
  2. Revisions: no full-sample min-max rescale. Index = 100 + 10 * z,
     with 100 = mean of the baseline period.
  3. Publication lags: every row carries an `available_date`.
"""
from pathlib import Path

import numpy as np
import pandas as pd

from build_ccui import (
    CCUI_WEIGHTS,
    HOUSEHOLD_RISK_WEIGHTS,
    PROCESSED_DIR,
    build_csce_components,
    load_epu,
    load_trends,
)

# --- Settings -----------------------------------------------------------------
MIN_OBS = 8                      # quarters needed before an expanding z-score is reported
BASE_START = "2014-10-01"        # fixed baseline period (quarter-start dates)
BASE_END = "2019-10-01"          # 2019Q4
BASE_LEVEL, BASE_SCALE = 100.0, 10.0   # baseline mean = 100, 1 baseline SD = 10 points

# Days after QUARTER END that each source becomes available.
# PLACEHOLDERS: replace with the actual release calendars.
LAG_DAYS = {
    "csce": 75,     # collected in q, released in q+1
    "epu": 15,      # last month of the quarter is published shortly after month-end
    "trends": 7,    # Google Trends is near real-time
}


# --- Standardizers (series indexed by quarter-start date) ---------------------
def expanding_z(s: pd.Series, min_obs: int = MIN_OBS) -> pd.Series:
    """z_t uses only observations up to and including t."""
    s = pd.to_numeric(s, errors="coerce")
    mu = s.expanding(min_periods=min_obs).mean()
    sd = s.expanding(min_periods=min_obs).std(ddof=1)
    return (s - mu) / sd.replace(0, np.nan)


def fixed_base_z(s: pd.Series, start: str = BASE_START, end: str = BASE_END) -> pd.Series:
    """z-score against a fixed baseline period; values are never revised."""
    s = pd.to_numeric(s, errors="coerce")
    base = s.loc[start:end]
    sd = base.std(ddof=1)
    if sd == 0 or np.isnan(sd):
        return pd.Series(np.nan, index=s.index)
    return (s - base.mean()) / sd


SCALERS = {"expanding": expanding_z, "fixed": fixed_base_z}


# --- Frequency alignment ------------------------------------------------------
def to_quarterly(df: pd.DataFrame, cols: list[str]) -> pd.DataFrame:
    """
    Convert to quarter-start dates. If the data is monthly, average within each
    quarter and keep COMPLETE quarters only (3 of 3 months). If it's already
    quarterly, just normalize the dates.
    """
    d = df.copy()
    d["date"] = pd.to_datetime(d["date"])
    d = d.sort_values("date").set_index("date")

    median_gap = d.index.to_series().diff().dt.days.median()
    if median_gap is not None and median_gap > 60:          # already quarterly
        d.index = d.index.to_period("Q").to_timestamp()      # quarter-start
        return d[cols]

    g = d[cols].resample("QS")
    out = g.mean()
    counts = g[cols[0]].count()
    return out[counts == 3]


# --- Build --------------------------------------------------------------------
def build_realtime_ccui(
    survey_df: pd.DataFrame,
    epu_df: pd.DataFrame,
    trends_df: pd.DataFrame,
    mode: str = "expanding",
) -> pd.DataFrame:
    z = SCALERS[mode]

    # Household risk: standardized labor/inflation components -> weighted sum -> z again
    csce = build_csce_components(survey_df).copy()
    csce["date"] = pd.to_datetime(csce["date"])
    csce = csce.set_index("date")
    csce["lose_job_z"] = z(csce["lose_job_avg"])
    csce["find_job_z"] = z(csce["find_job_avg"])
    csce["infl_uncertainty_z"] = z(csce["inflation_uncertainty_short"])
    csce["household_risk_raw"] = sum(w * csce[c] for c, w in HOUSEHOLD_RISK_WEIGHTS.items())
    out = csce.copy()
    out["household_risk_z"] = z(out["household_risk_raw"])

    # EPU: quarterly mean of monthly data (complete quarters only), then log
    epu_q = to_quarterly(epu_df, ["epu_index"])
    out = out.join(epu_q, how="left")
    out["epu_z"] = z(np.log(out["epu_index"]))

    # Search: z-score each keyword, average into ONE component
    keyword_cols = [c for c in trends_df.columns if c != "date"]
    trends_q = to_quarterly(trends_df, keyword_cols)
    out = out.join(trends_q, how="left")
    out["search_attention_z"] = pd.concat([z(out[k]) for k in keyword_cols], axis=1).mean(axis=1)

    unmatched = out[["epu_index"] + keyword_cols].isna().any(axis=1)
    if unmatched.any():
        print(f"WARNING: missing EPU/trends for: {out.index[unmatched].date.tolist()}")

    # Composite (same 50/25/25 weights); no min-max rescale
    out["ccui_raw"] = sum(w * out[c] for c, w in CCUI_WEIGHTS.items())
    out["ccui"] = BASE_LEVEL + BASE_SCALE * out["ccui_raw"]

    # Availability dates
    q_end = out.index + pd.offsets.QuarterEnd(0)
    for name, lag in LAG_DAYS.items():
        out[f"{name}_available"] = q_end + pd.Timedelta(days=lag)
    out["available_date"] = out[[f"{n}_available" for n in LAG_DAYS]].max(axis=1)

    out["mode"] = mode
    return out.reset_index()


def vintage(ccui: pd.DataFrame, as_of: str) -> pd.DataFrame:
    """What a forecaster would actually have seen on `as_of`."""
    return ccui[ccui["available_date"] <= pd.Timestamp(as_of)]


def save_realtime(ccui_exp: pd.DataFrame, ccui_fix: pd.DataFrame) -> None:
    PROCESSED_DIR.mkdir(parents=True, exist_ok=True)
    cols = ["date", "household_risk_z", "epu_z", "search_attention_z", "ccui", "available_date"]
    ccui_exp[cols].to_csv(PROCESSED_DIR / "ccui_realtime_expanding.csv", index=False)
    ccui_fix[cols].to_csv(PROCESSED_DIR / "ccui_realtime_fixedbase.csv", index=False)
    print(f"Saved real-time CCUI files to {PROCESSED_DIR}")


if __name__ == "__main__":
    from data_cleaning import clean_data, extract_aggregate_variables
    from data_import import load_data

    raw = load_data()
    cleaned = clean_data(extract_aggregate_variables(raw))

    epu, trends = load_epu(), load_trends()
    exp = build_realtime_ccui(cleaned, epu, trends, mode="expanding")
    fix = build_realtime_ccui(cleaned, epu, trends, mode="fixed")
    save_realtime(exp, fix)

    print(exp[["date", "ccui", "available_date"]].dropna().tail())
    print(fix[["date", "ccui", "available_date"]].dropna().tail())
