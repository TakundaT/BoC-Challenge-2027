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

plt.rcParams.update({
    "font.size": 14,
    "axes.titlesize": 18,
    "axes.labelsize": 15,
    "xtick.labelsize": 13,
    "ytick.labelsize": 13,
    "legend.fontsize": 13,
    "figure.titlesize": 20,
})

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
    t.set_ylabel(label, fontsize=15, fontweight="bold", color=color)
    t.tick_params(axis="y", labelcolor=color)
    t.grid(False)
    h1, l1 = ax.get_legend_handles_labels()
    h2, l2 = t.get_legend_handles_labels()
    ax.legend(h1 + h2, l1 + l2, loc="upper left", fontsize=13)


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
    ax.set_ylabel("z-score", fontsize=15, fontweight="bold")
    ax.set_title("CCUI v2 real-time and its components", fontsize=18, fontweight="bold")
    ax.legend(loc="upper left", fontsize=13)
    ax.grid(True, alpha=0.3)

    # Panel 2: vs inflation
    ax = axes[1]
    ax.plot(df["date"], df["ccui_v2_realtime_0_100"], lw=2.4, color=blue, label="CCUI v2 real-time (0-100 scale)")
    shade_covid(ax)
    ax.set_ylabel("CCUI v2", fontsize=15, fontweight="bold")
    ax.set_title("CCUI v2 real-time vs CPI inflation", fontsize=18, fontweight="bold")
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
    ax.set_ylabel("Growth (%)", fontsize=15, fontweight="bold")
    ax.set_title("CCUI v2 real-time vs household consumption growth", fontsize=18, fontweight="bold")
    ax.grid(True, alpha=0.3)
    _twin(ax, df["date"], df["ccui_v2_realtime_0_100"], blue, "CCUI v2 real-time (rhs)")

    # Panel 4: vs inflation expectations
    if exp is not None:
        ax = axes[3]
        ax.plot(df["date"], df["expectations"], lw=2, color="#9467bd", label=f"Survey: {exp_col}")
        shade_covid(ax)
        ax.set_ylabel(exp_col, fontsize=15, fontweight="bold")
        ax.set_title("CCUI v2 real-time vs inflation expectations", fontsize=18, fontweight="bold")
        ax.grid(True, alpha=0.3)
        _twin(ax, df["date"], df["ccui_v2_realtime_0_100"], blue, "CCUI v2 real-time (rhs)")

    axes[-1].set_xlabel("Date", fontsize=15, fontweight="bold")
    axes[-1].xaxis.set_major_locator(mdates.YearLocator(1))
    axes[-1].xaxis.set_major_formatter(mdates.DateFormatter("%Y"))
    plt.setp(axes[-1].xaxis.get_majorticklabels(), rotation=45)

    plt.tight_layout()
    output_dir.mkdir(parents=True, exist_ok=True)
    path = output_dir / "ccui_v2_realtime_vs_macro.png"
    plt.savefig(path, dpi=300, bbox_inches="tight")
    print(f"Plot saved to {path}")
    plt.close(fig)

import re
from visualize_realitime_vs_original import CONSUMPTION_FILE

def _qdate(label):
    s = str(label).strip()
    m = re.search(r"(\d{4})\D*Q([1-4])", s, re.I)          # 2014-Q1, 2014Q1
    if m:
        return pd.Timestamp(int(m[1]), 3 * (int(m[2]) - 1) + 1, 1)
    m = re.fullmatch(r"(\d{4})-(\d{2})(-\d{2})?", s)        # 2014-03 / 2014-01-01
    if m:
        return pd.Timestamp(int(m[1]), 3 * ((int(m[2]) - 1) // 3) + 1, 1)
    return pd.NaT

def load_consumption_robust(path=CONSUMPTION_FILE):
    df = pd.read_csv(path, encoding="utf-8-sig", low_memory=False)
    print("Columns:", list(df.columns))
    print("REF_DATE sample:", df["REF_DATE"].unique()[:5])

    def narrow(d, col, pred, label):
        out = d[d[col].astype(str).map(pred)]
        if out.empty:
            print(f"[warn] filter '{label}' on {col} matched nothing; skipping. "
                  f"Values: {d[col].astype(str).unique()[:8]}")
            return d
        return out

    for col in df.columns:
        if col in ("REF_DATE", "VALUE"):
            continue
        vals = df[col].astype(str)
        if col == "GEO":
            df = narrow(df, col, lambda v: "canada" in v.lower(), "Canada")
        elif "price" in col.lower():
            df = narrow(df, col, lambda v: "chained" in v.lower(), "chained")
        elif "seasonal" in col.lower():
            df = narrow(df, col, lambda v: "seasonally adjusted" in v.lower(), "SA")
        elif vals.str.lower().str.startswith("household final consumption expenditure").any():
            df = narrow(df, col, lambda v: v.strip().lower().startswith(
                "household final consumption expenditure"), "HFCE")

    s = pd.Series(pd.to_numeric(df["VALUE"], errors="coerce").values,
                  index=df["REF_DATE"].map(_qdate))
    s = s[s.index.notna()].dropna()
    s = s[~s.index.duplicated()].sort_index()
    print(f"Consumption rows kept: {len(s)}")
    out = pd.DataFrame({"consumption": s})
    out["growth_qoq_ann"] = ((out["consumption"] / out["consumption"].shift(1)) ** 4 - 1) * 100
    out["growth_yoy"] = out["consumption"].pct_change(4) * 100
    out.index.name = "date"
    return out.reset_index()

if __name__ == "__main__":
    v2 = load_v2()
    infl = load_inflation()
    cons = load_consumption_robust()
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
