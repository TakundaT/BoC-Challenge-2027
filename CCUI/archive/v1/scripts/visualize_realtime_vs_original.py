"""
Compare the original (full-sample) CCUI with the real-time versions
(expanding-window and fixed-base), and overlay real household consumption growth.

Inputs (produced earlier / downloaded):
  CCUI/data/processed/ccui_index.csv                  (build_ccui.py)
  CCUI/data/processed/ccui_realtime_expanding.csv     (build_ccui_realtime.py)
  CCUI/data/processed/ccui_realtime_fixedbase.csv     (build_ccui_realtime.py)
  CCUI/data/raw/<Householdconsumption.csv>                    (StatCan table 36-10-0124-01)


"""
import re
from pathlib import Path

import matplotlib.dates as mdates
import matplotlib.pyplot as plt
import numpy as np
import pandas as pd
import csv

plt.rcParams.update({
    "font.size": 14,
    "axes.titlesize": 18,
    "axes.labelsize": 15,
    "xtick.labelsize": 13,
    "ytick.labelsize": 13,
    "legend.fontsize": 13,
    "figure.titlesize": 20,
})

PROCESSED_DIR = Path("CCUI/data/processed")
RAW_DIR = Path("CCUI/data/raw")
FIG_DIR = Path("CCUI/output/figures")

ORIGINAL_FILE = PROCESSED_DIR / "ccui_index.csv"
EXPANDING_FILE = PROCESSED_DIR / "ccui_realtime_expanding.csv"
FIXED_FILE = PROCESSED_DIR / "ccui_realtime_fixedbase.csv"
CONSUMPTION_FILE = RAW_DIR / "Householdconsumption.csv"

# Series to use from the StatCan table (adjust if the labels differ in your download)
CONSUMPTION_CATEGORY = "Household final consumption expenditure"
CONSUMPTION_PRICES = "Chained"      # real (volume) series; substring match on the Prices column
BASE_LEVEL, BASE_SCALE = 100.0, 10.0  # must match build_ccui_realtime.py

COVID = (pd.Timestamp("2020-01-01"), pd.Timestamp("2020-07-01"))


# --- Loaders ------------------------------------------------------------------
def load_ccui_versions() -> pd.DataFrame:
    """Merge original, expanding and fixed-base CCUI on date."""
    orig = pd.read_csv(ORIGINAL_FILE, parse_dates=["date"])[["date", "ccui"]]
    orig = orig.rename(columns={"ccui": "ccui_original"})

    exp = pd.read_csv(EXPANDING_FILE, parse_dates=["date", "available_date"])
    exp = exp[["date", "ccui", "available_date"]].rename(columns={"ccui": "ccui_expanding"})

    fix = pd.read_csv(FIXED_FILE, parse_dates=["date"])[["date", "ccui"]]
    fix = fix.rename(columns={"ccui": "ccui_fixed"})

    df = orig.merge(exp, on="date", how="outer").merge(fix, on="date", how="outer")
    return df.sort_values("date").reset_index(drop=True)


def _parse_quarter_label(label: str) -> pd.Timestamp:
    """Handle '2014-01-01', '2014Q1', '2014 Q1', 'First quarter 2014', etc."""
    s = str(label).strip()
    try:
        return pd.Timestamp(s).to_period("Q").to_timestamp()
    except Exception:
        pass
    m = re.search(r"(\d{4})\s*Q([1-4])", s) or re.search(r"Q([1-4])\s*(\d{4})", s)
    if m:
        a, b = m.groups()
        year, q = (int(a), int(b)) if len(a) == 4 else (int(b), int(a))
        return pd.Timestamp(year=year, month=3 * (q - 1) + 1, day=1)
    words = {"first": 1, "second": 2, "third": 3, "fourth": 4}
    m = re.search(r"(first|second|third|fourth)\s+quarter\s+(\d{4})", s, re.I)
    if m:
        return pd.Timestamp(year=int(m.group(2)), month=3 * (words[m.group(1).lower()] - 1) + 1, day=1)
    return pd.NaT


def load_consumption(path: Path = CONSUMPTION_FILE) -> pd.DataFrame:
    """
    Load the StatCan quarterly consumption CSV and return:
      - date
      - consumption
      - growth_qoq_ann (%)
      - growth_yoy (%)

    This file is in a wide layout:
      - metadata rows first
      - a row beginning with 'Estimates' containing quarter labels
      - a row beginning with 'Household final consumption expenditure'
    """
    with open(path, newline="", encoding="utf-8-sig") as f:
        rows = [r for r in csv.reader(f) if r]

    header = next((r for r in rows if r[0].strip().lower() == "estimates"), None)
    target = next(
        (r for r in rows if r[0].strip() == "Household final consumption expenditure"),
        None,
    )

    if header is None:
        raise ValueError("Could not find the 'Estimates' header row in the consumption CSV.")
    if target is None:
        raise ValueError("Could not find 'Household final consumption expenditure' in the consumption CSV.")

    dates = []
    values = []

    for label, val in zip(header[1:], target[1:]):
        label = str(label).strip()
        if not label:
            continue

        m = re.match(r"Q([1-4])\s+(\d{4})", label, flags=re.I)
        if not m:
            continue

        quarter = int(m.group(1))
        year = int(m.group(2))
        dates.append(pd.Timestamp(year=year, month=3 * (quarter - 1) + 1, day=1))
        values.append(pd.to_numeric(str(val).replace(",", ""), errors="coerce"))

    series = pd.Series(values, index=pd.DatetimeIndex(dates)).dropna().sort_index()

    out = pd.DataFrame({"date": series.index, "consumption": series.values})
    out["growth_qoq_ann"] = ((out["consumption"] / out["consumption"].shift(1)) ** 4 - 1) * 100
    out["growth_yoy"] = out["consumption"].pct_change(4) * 100
    return out

# --- Helpers ------------------------------------------------------------------
def zscore(s: pd.Series) -> pd.Series:
    return (s - s.mean()) / s.std(ddof=1)


def shade_covid(ax) -> None:
    ax.axvspan(*COVID, color="grey", alpha=0.15, label="COVID-19 (2020Q1-Q3)")


def lead_lag_table(df: pd.DataFrame, ccui_col: str, growth_col: str, max_lag: int = 4) -> pd.DataFrame:
    """
    Correlation of the CCUI *change* at t with consumption growth at t+k.
    Excludes COVID quarters. Descriptive only (small sample, no controls).
    """
    d = df[~df["date"].between(*COVID)].copy()
    x = d[ccui_col].diff()
    rows = []
    for k in range(0, max_lag + 1):
        y = d[growth_col].shift(-k)
        pair = pd.concat([x, y], axis=1).dropna()
        rows.append({"k (quarters ahead)": k, "corr": pair.corr().iloc[0, 1], "n": len(pair)})
    return pd.DataFrame(rows)


# --- Plot ---------------------------------------------------------------------
def plot_realtime_vs_original(ccui: pd.DataFrame, cons: pd.DataFrame, output_dir: Path = FIG_DIR) -> None:
    df = ccui.merge(cons, on="date", how="left")

    # Put everything on a comparable scale for the top panel (display only)
    comp = df.dropna(subset=["ccui_original"]).copy()
    comp["Original (full-sample z)"] = zscore(comp["ccui_original"])
    comp["Real-time, expanding (z)"] = (comp["ccui_expanding"] - BASE_LEVEL) / BASE_SCALE
    comp["Real-time, fixed base (z)"] = (comp["ccui_fixed"] - BASE_LEVEL) / BASE_SCALE

    fig, (ax1, ax2, ax3) = plt.subplots(3, 1, figsize=(14, 13), sharex=True)

    # Panel 1: the three versions, same scale
    ax1.plot(comp["date"], comp["Original (full-sample z)"], lw=2.5, color="#1f77b4", label="Original (full-sample z)")
    ax1.plot(comp["date"], comp["Real-time, expanding (z)"], lw=2, ls="--", color="#ff7f0e", label="Real-time, expanding window")
    ax1.plot(comp["date"], comp["Real-time, fixed base (z)"], lw=2, ls="-.", color="#2ca02c", label="Real-time, fixed base (2014Q4-2019Q4)")
    ax1.axhline(0, color="black", lw=0.8)
    shade_covid(ax1)
    ax1.set_ylabel("Standardized units", fontsize=15, fontweight="bold")
    ax1.set_title("CCUI: original vs real-time versions", fontsize=18, fontweight="bold")
    ax1.legend(loc="upper left", fontsize=13)
    ax1.grid(True, alpha=0.3)

    # Panel 2: gap between original and real-time (the look-ahead / revision effect)
    gap_exp = comp["Original (full-sample z)"] - comp["Real-time, expanding (z)"]
    gap_fix = comp["Original (full-sample z)"] - comp["Real-time, fixed base (z)"]
    ax2.plot(comp["date"], gap_exp, lw=1.8, color="#ff7f0e", label="Original - expanding")
    ax2.plot(comp["date"], gap_fix, lw=1.8, color="#2ca02c", label="Original - fixed base")
    ax2.axhline(0, color="black", lw=0.8)
    shade_covid(ax2)
    ax2.set_ylabel("Difference (z units)", fontsize=15, fontweight="bold")
    ax2.set_title("Gap between original and real-time CCUI", fontsize=18, fontweight="bold")
    ax2.legend(loc="upper left", fontsize=13)
    ax2.grid(True, alpha=0.3)

    # Panel 3: consumption growth with the real-time CCUI on a second axis
    g = df.dropna(subset=["growth_qoq_ann"])
    ax3.bar(g["date"], g["growth_qoq_ann"], width=70, color="#9ecae1", label="Real consumption growth, q/q annualized (%)")
    ax3.plot(df["date"], df["growth_yoy"], lw=2, color="#08519c", label="Real consumption growth, y/y (%)")
    ax3.axhline(0, color="black", lw=0.8)
    shade_covid(ax3)
    ax3.set_ylabel("Growth (%)", fontsize=15, fontweight="bold")
    ax3.grid(True, alpha=0.3)

    ax3b = ax3.twinx()
    ax3b.plot(df["date"], df["ccui_expanding"], lw=2.2, color="#d62728", label="CCUI, real-time expanding (rhs)")
    ax3b.set_ylabel("CCUI (100 = baseline mean)", fontsize=15, fontweight="bold", color="#d62728")
    ax3b.tick_params(axis="y", labelcolor="#d62728")
    ax3b.grid(False)

    h1, l1 = ax3.get_legend_handles_labels()
    h2, l2 = ax3b.get_legend_handles_labels()
    ax3.legend(h1 + h2, l1 + l2, loc="lower left", fontsize=13)
    ax3.set_title("Real-time CCUI and household consumption growth", fontsize=18, fontweight="bold")
    ax3.set_xlabel("Date", fontsize=15, fontweight="bold")
    ax3.xaxis.set_major_locator(mdates.YearLocator(2))
    ax3.xaxis.set_major_formatter(mdates.DateFormatter("%Y"))
    plt.setp(ax3.xaxis.get_majorticklabels(), rotation=45)

    plt.tight_layout()
    output_dir.mkdir(parents=True, exist_ok=True)
    path = output_dir / "ccui_realtime_vs_original.png"
    plt.savefig(path, dpi=300, bbox_inches="tight")
    print(f"Plot saved to {path}")
    plt.close(fig)


if __name__ == "__main__":
    ccui = load_ccui_versions()
    cons = load_consumption()
    print(f"CCUI quarters: {ccui['date'].min().date()} to {ccui['date'].max().date()}")
    print(f"Consumption quarters: {cons['date'].min().date()} to {cons['date'].max().date()}")

    plot_realtime_vs_original(ccui, cons)

    merged = ccui.merge(cons, on="date", how="inner")
    print("\nCorr(change in real-time CCUI at t, q/q annualized consumption growth at t+k), ex-COVID:")
    print(lead_lag_table(merged, "ccui_expanding", "growth_qoq_ann").round(3).to_string(index=False))

    print("\nCorrelation between versions (overlapping quarters):")
    print(ccui[["ccui_original", "ccui_expanding", "ccui_fixed"]].dropna().corr().round(3))
