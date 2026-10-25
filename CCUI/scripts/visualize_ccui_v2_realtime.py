"""
Plot the CCUI v2 real-time series against CPI inflation, real household
consumption growth and (if available) inflation expectations.

Input:
  output/risk_scenarios/ccui_v2_realtime_series.csv
  CCUI/data/raw/CPIStatsCan.csv                     (via visualize_ccui.load_inflation)
  CCUI/data/raw/HouseholdConsumptionStatsCan.csv    (via visualize_realitime_vs_original.load_consumption)
  Inflation expectations: BoC CES survey (see EXPECTATION_CANDIDATES below)

Run from the repo root:  python CCUI/scripts/visualize_ccui_v2_realtime.py
"""
import sys
from pathlib import Path

import matplotlib.dates as mdates
import matplotlib.pyplot as plt
import pandas as pd

sys.path.insert(0, str(Path(__file__).resolve().parent))
from visualize_ccui import load_inflation                                   # noqa: E402
from visualize_realitime_vs_original import (                               # noqa: E402
    COVID, load_consumption, shade_covid, lead_lag_table, zscore,
)

V2_FILE = Path("output/risk_scenarios/ccui_v2_realtime_series.csv")
FIG_DIR = Path("CCUI/output/figures")

# Columns that may hold inflation expectations in the survey data (first match wins).
# CES_C2_UNCERTAINTY_SHORT_TERM (inflation uncertainty) is the fallback.
EXPECTATION_CANDIDATES = [
    "inflation_expectation", "inflation_expectations", "CES_C1_EXPECTATION_SHORT_TERM",
    "CES_C2_EXPECTATION_SHORT_TERM", "inflation_uncertainty", "CES_C2_UNCERTAINTY_SHORT_TERM",
]


def load_v2() -> pd.DataFrame:
    df = pd.read_csv(V2_FILE, parse_dates=["date"])
    return df[["date", "ccui_v2_realtime_z", "ccui_v2_realtime_0_100",
               "household_risk_z", "epu_z"]].sort_values("date")


def load_expectations() -> tuple[pd.DataFrame | None, str]:
    """Quarterly-average inflation expectations from the survey; None if unavailable."""
    try:
        from data_import import load_data
        raw = load_data()
    except Exception as e:  # noqa: BLE001
        print(f"[warn] could not load survey data ({e}); skipping expectations")
        return None, ""
    col = next((c for c in EXPECTATION_CANDIDATES if c in raw.columns), None)
    if col is None:
        print("[warn] no inflation expectations column found; skipping")
        return None, ""
    s = raw[["date", col]].copy()
    s["date"] = pd.to_datetime(s["date"])
    s[col] = pd.to_numeric(s[col], errors="coerce")
    q = s.set_index("date")[col].resample("QS").mean().dropna()
    return pd.DataFrame({"date": q.index, "expectations": q.values}), col


def _twin(ax, x, y, color, label, ls="-"):
    t = ax.twinx()
    t.plot(x, y, lw=2, color=color, ls=ls, label=label)
    t.set_ylabel(label, fontsize=10, fontweight="bold", color=color)
    t.tick_params(axis="y", labelcolor=color)
    t.grid(False)
    h1, l1 = ax.get_legend_handles_labels()
    h2, l2 = t.get_legend_handles_labels()
    ax.legend(h1 + h2, l1 + l2, loc="upper left", fontsize=9)


def plot(v2, infl, cons, exp, exp_col, output_dir: Path = FIG_DIR) -> None:
    df = v2.merge(infl, on="date", how="left").merge(cons, on="date", how="left")
    if exp is not None:
        df = df.merge(exp, on="date", how="left")

    n = 4 if exp is not None else 3
    fig, axes = plt.subplots(n, 1, figsize=(14, 3.8 * n), sharex=True)
    blue = "#1f77b4"

    # Panel 1: components of v2
    ax = axes[0]
    ax.plot(df["date"], df["ccui_v2_realtime_z"], lw=2.6, color=blue, label="CCUI v2 real-time (z)")
    ax.plot(df["date"], df["household_risk_z"], lw=1.5, ls="--", color="#ff7f0e", label="Household risk (z)")
    ax.plot(df["date"], df["epu_z"], lw=1.5, ls="-.", color="#2ca02c", label="EPU (z)")
    ax.axhline(0, color="black", lw=0.8)
    shade_covid(ax)
    ax.set_ylabel("z-score", fontsize=10, fontweight="bold")
    ax.set_title("CCUI v2 real-time and its components", fontsize=12, fontweight="bold")
    ax.legend(loc="upper left", fontsize=9)
    ax.grid(True, alpha=0.3)

    # Panel 2: vs inflation
    ax = axes[1]
    ax.plot(df["date"], df["ccui_v2_realtime_0_100"], lw=2.4, color=blue, label="CCUI v2 real-time (0-100 scale)")
    shade_covid(ax)
    ax.set_ylabel("CCUI v2", fontsize=10, fontweight="bold")
    ax.set_title("CCUI v2 real-time vs CPI inflation", fontsize=12, fontweight="bold")
    ax.grid(True, alpha=0.3)
    _twin(ax, df["date"], df["inflation"], "#d62728", "YoY CPI inflation (%)", "-.")

    # Panel 3: vs consumption
    ax = axes[2]
    g = df.dropna(subset=["growth_qoq_ann"])
    ax.bar(g["date"], g["growth_qoq_ann"], width=70, color="#9ecae1",
           label="Real consumption growth, q/q annualized (%)")
    ax.plot(df["date"], df["growth_yoy"], lw=2, color="#08519c", label="Real consumption growth, y/y (%)")
    ax.axhline(0, color="black", lw=0.8)
    shade_covid(ax)
    ax.set_ylabel("Growth (%)", fontsize=10, fontweight="bold")
    ax.set_title("CCUI v2 real-time vs household consumption growth", fontsize=12, fontweight="bold")
    ax.grid(True, alpha=0.3)
    _twin(ax, df["date"], df["ccui_v2_realtime_0_100"], blue, "CCUI v2 real-time (rhs)")

    # Panel 4: vs inflation expectations
    if exp is not None:
        ax = axes[3]
        ax.plot(df["date"], df["expectations"], lw=2, color="#9467bd", label=f"Survey: {exp_col}")
        shade_covid(ax)
        ax.set_ylabel(exp_col, fontsize=10, fontweight="bold")
        ax.set_title("CCUI v2 real-time vs inflation expectations", fontsize=12, fontweight="bold")
        ax.grid(True, alpha=0.3)
        _twin(ax, df["date"], df["ccui_v2_realtime_0_100"], blue, "CCUI v2 real-time (rhs)")

    axes[-1].set_xlabel("Date", fontsize=10, fontweight="bold")
    axes[-1].xaxis.set_major_locator(mdates.YearLocator(1))
    axes[-1].xaxis.set_major_formatter(mdates.DateFormatter("%Y"))
    plt.setp(axes[-1].xaxis.get_majorticklabels(), rotation=45)

    plt.tight_layout()
    output_dir.mkdir(parents=True, exist_ok=True)
    path = output_dir / "ccui_v2_realtime_vs_macro.png"
    plt.savefig(path, dpi=300, bbox_inches="tight")
    print(f"Plot saved to {path}")
    plt.close(fig)


if __name__ == "__main__":
    v2 = load_v2()
    infl = load_inflation()
    cons = load_consumption()
    exp, exp_col = load_expectations()

    plot(v2, infl, cons, exp, exp_col)

    merged = v2.merge(infl, on="date").merge(cons, on="date")
    print("\nCorr(change in CCUI v2 at t, q/q annualized consumption growth at t+k), ex-COVID:")
    print(lead_lag_table(merged, "ccui_v2_realtime_z", "growth_qoq_ann").round(3).to_string(index=False))

    cols = ["ccui_v2_realtime_z", "inflation", "growth_yoy"]
    m = v2.merge(infl, on="date", how="left").merge(cons, on="date", how="left")
    if exp is not None:
        m = m.merge(exp, on="date", how="left")
        cols.append("expectations")
    print("\nContemporaneous correlations (ex-COVID):")
    print(m[~m["date"].between(*COVID)][cols].corr().round(3))
