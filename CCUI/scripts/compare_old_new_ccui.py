"""
Compare the OLD CCUI (v1: four CSCE series averaged, 50% weight) with the NEW CCUI
(v2: household risk subindex from job loss/finding probabilities + inflation uncertainty).

The old index is rebuilt here from the raw CES data with the original definition,
so nothing depends on stale files in CCUI/data/processed.

  Old survey side : mean of sign-adjusted z-scores of
                    CES_C2_UNCERTAINTY_SHORT_TERM (+), CES_C4_LOSE_JOB (+),
                    CES_C5_INCOME (-), CES_C15_FUTURE (-)
  New survey side : 0.4*z(lose_job_avg) - 0.4*z(find_job_avg) + 0.2*z(infl_uncertainty)
  Both CCUIs      : 0.50 survey + 0.25 log-EPU z + 0.25 search-attention z

Outputs
  CCUI/data/processed/ccui_old_vs_new.csv
  CCUI/output/tables/old_vs_new_correlations.csv
  CCUI/output/tables/old_vs_new_lead_lag.csv
  CCUI/output/figures/ccui_old_vs_new.png
  CCUI/output/figures/ccui_old_vs_new_scatter.png

Run from the repo root:  python CCUI/scripts/compare_old_new_ccui.py
"""
from pathlib import Path

import matplotlib.dates as mdates
import matplotlib.pyplot as plt
import numpy as np
import pandas as pd

from build_ccui import build_ccui, load_epu, load_trends, minmax_100, zscore
from data_cleaning import clean_data, extract_aggregate_variables
from data_import import load_data
from visualize_ccui import (
    COVID,
    FIG_DIR,
    TABLE_DIR,
    _covid_mask,
    _finish,
    _format_dates,
    _shade_covid,
    build_macro_frame,
    lead_lag_table,
    load_consumption,
    load_inflation,
    plot_correlation_matrix,
)

PROCESSED_DIR = Path("CCUI/data/processed")

# --- Old (v1) definition --------------------------------------------------------
OLD_MAPPING = {
    "CES_C2_UNCERTAINTY_SHORT_TERM": "inflation_uncertainty",
    "CES_C4_LOSE_JOB": "job_loss_expectation",
    "CES_C5_INCOME": "income_expectation",
    "CES_C15_FUTURE": "financial_outlook",
}
OLD_SIGNS = {
    "inflation_uncertainty": 1,
    "job_loss_expectation": 1,
    "income_expectation": -1,
    "financial_outlook": -1,
}
OLD_WEIGHTS = {"csce_z": 0.50, "epu_z": 0.25, "search_attention_z": 0.25}


def build_old_ccui(raw: pd.DataFrame, epu_df: pd.DataFrame, trends_df: pd.DataFrame) -> pd.DataFrame:
    """Rebuild the v1 CCUI from the raw CES table."""
    missing = [c for c in OLD_MAPPING if c not in raw.columns]
    if missing:
        raise ValueError(f"Raw CES data is missing columns needed for the old index: {missing}")

    df = raw[["date"] + list(OLD_MAPPING)].rename(columns=OLD_MAPPING).copy()
    df["date"] = pd.to_datetime(df["date"], errors="coerce")
    df = df.dropna(subset=["date"]).sort_values("date").reset_index(drop=True)
    for c in OLD_SIGNS:
        df[c] = pd.to_numeric(df[c], errors="coerce")
    df = df.dropna(subset=list(OLD_SIGNS), how="all").reset_index(drop=True)

    for c, sign in OLD_SIGNS.items():
        df[f"{c}_z_old"] = sign * zscore(df[c])
    z_cols = [f"{c}_z_old" for c in OLD_SIGNS]
    df["csce_raw_old"] = df[z_cols].mean(axis=1)
    df["csce_indicator_old"] = minmax_100(df["csce_raw_old"])

    df = df.merge(epu_df, on="date", how="left")
    keyword_cols = [c for c in trends_df.columns if c != "date"]
    df = df.merge(trends_df, on="date", how="left")

    df["csce_z"] = zscore(df["csce_raw_old"])
    df["epu_z"] = zscore(np.log(df["epu_index"]))
    df["search_attention_z"] = pd.concat([zscore(df[k]) for k in keyword_cols], axis=1).mean(axis=1)

    df["ccui_raw_old"] = sum(w * df[c] for c, w in OLD_WEIGHTS.items())
    df["ccui_old"] = minmax_100(df["ccui_raw_old"])
    return df


def merge_old_new(old: pd.DataFrame, new: pd.DataFrame) -> pd.DataFrame:
    keep_old = ["date", "csce_raw_old", "csce_indicator_old", "ccui_raw_old", "ccui_old"] + \
               [f"{c}_z_old" for c in OLD_SIGNS]
    keep_new = ["date", "household_risk_raw", "household_risk_index", "household_risk_z",
                "lose_job_z", "find_job_z", "infl_uncertainty_z", "epu_z",
                "search_attention_z", "ccui_raw", "ccui"]
    out = new[keep_new].rename(columns={"ccui": "ccui_new", "ccui_raw": "ccui_raw_new"})
    out = out.merge(old[keep_old], on="date", how="inner")
    return out.sort_values("date").reset_index(drop=True)


# --- Correlations -----------------------------------------------------------------
def compare_correlations(cmp: pd.DataFrame) -> pd.DataFrame:
    """Key old-vs-new correlations in levels, first differences and ex-COVID."""
    pairs = [
        ("ccui_old", "ccui_new"),
        ("csce_indicator_old", "household_risk_index"),
        ("csce_raw_old", "household_risk_raw"),
        ("csce_raw_old", "epu_z"),
        ("household_risk_raw", "epu_z"),
        ("csce_raw_old", "search_attention_z"),
        ("household_risk_raw", "search_attention_z"),
        # old components vs new components
        ("inflation_uncertainty_z_old", "infl_uncertainty_z"),
        ("job_loss_expectation_z_old", "lose_job_z"),
        ("job_loss_expectation_z_old", "find_job_z"),
    ]
    covid = _covid_mask(cmp["date"])
    rows = []
    for a, b in pairs:
        if a not in cmp.columns or b not in cmp.columns:
            continue
        rows.append({
            "series_a": a,
            "series_b": b,
            "levels": cmp[a].corr(cmp[b]),
            "levels_ex_covid": cmp.loc[~covid, a].corr(cmp.loc[~covid, b]),
            "first_diff": cmp[a].diff().corr(cmp[b].diff()),
        })
    return pd.DataFrame(rows)


# --- Plots ------------------------------------------------------------------------
def plot_old_vs_new(cmp: pd.DataFrame, output_dir: str | None = str(FIG_DIR)) -> None:
    fig, (ax1, ax2, ax3) = plt.subplots(3, 1, figsize=(14, 12), sharex=True)

    ax1.plot(cmp["date"], cmp["ccui_old"], color="#7f7f7f", linewidth=2.2, label="CCUI v1 (old)")
    ax1.plot(cmp["date"], cmp["ccui_new"], color="#1f77b4", linewidth=2.2, label="CCUI v2 (household risk)")
    ax1.set_ylabel("Index (0-100)", fontweight="bold")
    ax1.set_title("Full CCUI: old vs new", fontweight="bold")
    ax1.legend(loc="upper left", fontsize=9)

    ax2.plot(cmp["date"], cmp["csce_indicator_old"], color="#7f7f7f", linewidth=2.0,
             label="Old CSCE indicator (4 series)")
    ax2.plot(cmp["date"], cmp["household_risk_index"], color="#ff7f0e", linewidth=2.0,
             label="New household risk index")
    ax2.set_ylabel("Index (0-100)", fontweight="bold")
    ax2.set_title("Survey side only", fontweight="bold")
    ax2.legend(loc="upper left", fontsize=9)

    ax3.plot(cmp["date"], cmp["csce_raw_old"], color="#7f7f7f", linewidth=1.8, label="Old survey side (z)")
    ax3.plot(cmp["date"], cmp["household_risk_raw"], color="#ff7f0e", linewidth=1.8, label="New survey side (z)")
    ax3.plot(cmp["date"], cmp["epu_z"], color="#9467bd", linewidth=1.5, linestyle=":", label="EPU (log, z)")
    ax3.axhline(0, color="black", linewidth=0.7)
    ax3.set_ylabel("z-score units", fontweight="bold")
    ax3.set_title("Survey sides vs EPU (standardized)", fontweight="bold")
    ax3.legend(loc="upper left", fontsize=9)
    ax3.set_xlabel("Date", fontweight="bold")

    for ax in (ax1, ax2, ax3):
        _shade_covid(ax)
        ax.grid(True, alpha=0.3)
        _format_dates(ax)
    plt.setp(ax3.xaxis.get_majorticklabels(), rotation=45)
    fig.suptitle("CCUI v1 vs v2 (grey = COVID window)", fontsize=14, fontweight="bold")
    _finish(fig, output_dir, "ccui_old_vs_new.png")


def plot_scatter(cmp: pd.DataFrame, output_dir: str | None = str(FIG_DIR)) -> None:
    fig, axes = plt.subplots(1, 2, figsize=(13, 6))
    covid = _covid_mask(cmp["date"])
    for ax, (x, y, title) in zip(axes, [
        ("csce_indicator_old", "household_risk_index", "Survey side: old vs new"),
        ("ccui_old", "ccui_new", "Full CCUI: old vs new"),
    ]):
        ax.scatter(cmp.loc[~covid, x], cmp.loc[~covid, y], alpha=0.8, label="Other quarters")
        ax.scatter(cmp.loc[covid, x], cmp.loc[covid, y], color="red", label="2020 Q1-Q2")
        r = cmp[x].corr(cmp[y])
        ax.set_title(f"{title} (r = {r:.2f})", fontweight="bold")
        ax.set_xlabel(x)
        ax.set_ylabel(y)
        ax.grid(True, alpha=0.3)
        ax.legend(fontsize=8)
    _finish(fig, output_dir, "ccui_old_vs_new_scatter.png")


if __name__ == "__main__":
    TABLE_DIR.mkdir(parents=True, exist_ok=True)
    PROCESSED_DIR.mkdir(parents=True, exist_ok=True)

    raw = load_data()
    epu, trends = load_epu(), load_trends()

    new = build_ccui(clean_data(extract_aggregate_variables(raw)), epu, trends)
    old = build_old_ccui(raw, epu, trends)
    cmp = merge_old_new(old, new)
    cmp.to_csv(PROCESSED_DIR / "ccui_old_vs_new.csv", index=False)
    print(f"\nComparison sample: {len(cmp)} quarters, "
          f"{cmp['date'].min().date()} to {cmp['date'].max().date()}")

    corr = compare_correlations(cmp)
    corr.to_csv(TABLE_DIR / "old_vs_new_correlations.csv", index=False)
    print("\nOld vs new correlations:")
    print(corr.round(2).to_string(index=False))

    plot_old_vs_new(cmp)
    plot_scatter(cmp)

    # Correlation heatmap of the survey-side pieces, old and new
    heat_cols = ["csce_raw_old", "inflation_uncertainty_z_old", "job_loss_expectation_z_old",
                 "income_expectation_z_old", "financial_outlook_z_old",
                 "household_risk_raw", "lose_job_z", "find_job_z", "infl_uncertainty_z",
                 "epu_z", "search_attention_z"]
    heat_cols = [c for c in heat_cols if c in cmp.columns]
    plot_correlation_matrix(cmp[heat_cols].corr(), "Old vs new survey components",
                            str(FIG_DIR), "ccui_old_vs_new_correlations.png")

    # How do old and new line up with inflation and consumption growth?
    try:
        macro = build_macro_frame(cmp.rename(columns={"ccui_new": "ccui_v2", "ccui_old": "ccui_v1"}),
                                  load_inflation(), load_consumption())
        ll = lead_lag_table(
            macro,
            indicators=["ccui_v1", "ccui_v2", "csce_raw_old", "household_risk_raw"],
            targets=["inflation", "cons_growth_qq"],
            max_lag=4,
            exclude_covid=True,
        )
        ll.to_csv(TABLE_DIR / "old_vs_new_lead_lag.csv", index=False)
        print("\nLead/lag correlations (indicator leads target by k quarters, ex-COVID targets):")
        print(ll.pivot_table(index=["indicator", "target"], columns="lead_quarters",
                             values="corr").round(2))
    except Exception as e:
        print(f"Warning: skipped inflation/consumption lead-lag comparison: {e}")
