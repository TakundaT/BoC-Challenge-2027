import csv
import re
from pathlib import Path

import matplotlib.dates as mdates
import matplotlib.pyplot as plt
import numpy as np
import pandas as pd

RAW_DIR = Path("CCUI/data/raw")
FIG_DIR = Path("CCUI/output/figures")
TABLE_DIR = Path("CCUI/output/tables")

CONSUMPTION_FILE = RAW_DIR / "Householdconsumption.csv"
CONSUMPTION_LABEL = "Household final consumption expenditure"

# COVID window, 2020 Q2 to 2022 Q2, as quarter-start dates (the data's native labels)
COVID = (pd.Timestamp("2020-04-01"), pd.Timestamp("2022-04-01"))

# Weights used in build_ccui.HOUSEHOLD_RISK_WEIGHTS (kept in sync for the contribution plot)
RISK_WEIGHTS = {"lose_job_z": 0.4, "find_job_z": -0.4, "infl_uncertainty_z": 0.2}
RISK_LABELS = {
    "lose_job_z": "Job loss probability (+0.4)",
    "find_job_z": "Job finding probability (-0.4)",
    "infl_uncertainty_z": "Inflation uncertainty, 1y (+0.2)",
}


# --- Helpers ------------------------------------------------------------------
def _finish(fig, output_dir: str | None, filename: str) -> None:
    fig.tight_layout()
    if output_dir:
        path = Path(output_dir) / filename
        path.parent.mkdir(parents=True, exist_ok=True)
        fig.savefig(path, dpi=300, bbox_inches="tight")
        print(f"Plot saved to {path}")
        plt.close(fig)
    else:
        plt.show()


def _qend(df: pd.DataFrame) -> pd.DataFrame:
    """Copy with quarter-start dates relabelled to quarter-end, for plotting only."""
    out = df.copy()
    out["date"] = pd.to_datetime(out["date"]) + pd.offsets.QuarterEnd(0)
    return out


def covid_span() -> tuple[pd.Timestamp, pd.Timestamp]:
    """COVID window as plotted: start of 2020 Q2 to end of 2022 Q2."""
    return COVID[0], COVID[1] + pd.offsets.QuarterEnd(0)


def _shade_covid(ax) -> None:
    ax.axvspan(*covid_span(), color="grey", alpha=0.15, lw=0)


def _format_dates(ax) -> None:
    ax.xaxis.set_major_locator(mdates.YearLocator(2))
    ax.xaxis.set_major_formatter(mdates.DateFormatter("%Y"))


def _covid_mask(dates: pd.Series) -> pd.Series:
    return (dates >= COVID[0]) & (dates <= COVID[1])


def _stacked_bars(ax, dates, contribs: dict, width: float = 70) -> None:
    """Stacked bars that handle mixed positive/negative contributions."""
    pos = np.zeros(len(dates))
    neg = np.zeros(len(dates))
    for label, vals in contribs.items():
        v = np.nan_to_num(np.asarray(vals, dtype=float))
        bottom = np.where(v >= 0, pos, neg)
        ax.bar(dates, v, width=width, bottom=bottom, label=label, alpha=0.85)
        pos = pos + np.where(v >= 0, v, 0)
        neg = neg + np.where(v < 0, v, 0)


# --- Loaders ------------------------------------------------------------------
def load_inflation(path: str = "CCUI/data/raw/CPIStatsCan.csv") -> pd.DataFrame:
    """
    Load Statistics Canada CPI (table 18-10-0004-01, wide format) and return
    quarterly year-over-year inflation (%) with quarter-start dates.

    Steps: find the month header row and the "All-items" row by label,
    compute 12-month % change on the monthly series, then average to quarters.
    """
    with open(path, newline="", encoding="utf-8-sig") as f:
        rows = list(csv.reader(f))

    header = next((r for r in rows if r and r[0].startswith("Products and product groups")), None)
    all_items = next((r for r in rows if r and r[0].strip().lower().startswith("all-items")
                      and "excluding" not in r[0].lower()), None)
    if header is None or all_items is None:
        raise ValueError("Could not find the month header row or the 'All-items' row in the CPI file")

    dates = pd.to_datetime(header[1:], format="%B %Y", errors="coerce")
    values = pd.to_numeric(pd.Series(all_items[1:]), errors="coerce")

    n = min(len(dates), len(values))
    cpi = pd.Series(values.values[:n], index=dates[:n]).dropna()
    cpi = cpi[cpi.index.notna()].sort_index()

    yoy = cpi.pct_change(12) * 100  # needs 12 prior months, so the first 12 are NaN
    quarterly = yoy.dropna().resample("QS").mean()

    return pd.DataFrame({"date": quarterly.index, "inflation": quarterly.values})


def load_consumption(path: Path = CONSUMPTION_FILE) -> pd.DataFrame:
    """
    Load StatCan table 36-10-0124-01 (real household consumption, 2017 constant $,
    seasonally adjusted at quarterly rates, wide format).

    Returns quarter-start dates with the level, q/q % growth and y/y % growth.
    """
    with open(path, newline="", encoding="utf-8-sig") as f:
        rows = list(csv.reader(f))

    header = next((r for r in rows if r and r[0].strip() == "Estimates"), None)
    row = next((r for r in rows if r and r[0].strip() == CONSUMPTION_LABEL), None)
    if header is None or row is None:
        raise ValueError("Could not find the 'Estimates' header or the household consumption row")

    def parse_q(label: str):
        m = re.search(r"Q([1-4])\s*(\d{4})", label)
        if not m:
            return pd.NaT
        return pd.Timestamp(year=int(m.group(2)), month=3 * (int(m.group(1)) - 1) + 1, day=1)

    dates = [parse_q(h) for h in header[1:]]
    values = pd.to_numeric(pd.Series([v.replace(",", "") for v in row[1:]]), errors="coerce")
    n = min(len(dates), len(values))

    s = pd.Series(values.values[:n], index=pd.DatetimeIndex(dates[:n])).dropna()
    s = s[s.index.notna()].sort_index()

    return pd.DataFrame({
        "date": s.index,
        "consumption": s.values,
        "cons_growth_qq": (s.pct_change() * 100).values,
        "cons_growth_yoy": (s.pct_change(4) * 100).values,
    })


def build_macro_frame(ccui: pd.DataFrame, inflation: pd.DataFrame | None,
                      consumption: pd.DataFrame | None) -> pd.DataFrame:
    """Merge the CCUI output with inflation and consumption growth on date."""
    out = ccui.copy()
    out["date"] = pd.to_datetime(out["date"])
    if inflation is not None:
        out = out.merge(inflation, on="date", how="left")
    if consumption is not None:
        out = out.merge(consumption[["date", "cons_growth_qq", "cons_growth_yoy"]],
                        on="date", how="left")
    return out


# --- Plot 1: CCUI vs inflation + household risk components --------------------
def plot_ccui_and_components(df: pd.DataFrame, inflation_df: pd.DataFrame | None = None,
                              output_dir: str | None = None) -> None:
    """
    Plot the CCUI alongside the household risk index and inflation (top),
    and the household risk components (bottom).

    Args:
        df: DataFrame from build_ccui() with columns date, ccui, household_risk_index,
            lose_job_avg, find_job_avg, inflation_uncertainty_short
        inflation_df: Optional DataFrame with columns date and inflation (YoY %)
        output_dir: Directory to save the plot. If None, displays but doesn't save.
    """
    df = _qend(df)
    if inflation_df is not None:
        inflation_df = _qend(inflation_df)
    fig, (ax1, ax2) = plt.subplots(2, 1, figsize=(14, 9))

    ax1.plot(df["date"], df["ccui"], linewidth=2.5, color="#1f77b4", label="CCUI")
    ax1.fill_between(df["date"], df["ccui"].min(), df["ccui"], alpha=0.2, color="#1f77b4")
    ax1.plot(df["date"], df["household_risk_index"], linewidth=1.8, color="#ff7f0e",
             linestyle="--", label="Household Risk Index")

    if inflation_df is not None:
        ax1_twin = ax1.twinx()
        ax1_twin.plot(inflation_df["date"], inflation_df["inflation"], linewidth=2.0,
                      color="#d62728", linestyle="-.", label="YoY Inflation (%)")
        ax1_twin.set_ylabel("YoY Inflation (%)", fontsize=11, fontweight="bold", color="#d62728")
        ax1_twin.tick_params(axis="y", labelcolor="#d62728")
        ax1_twin.grid(False)

        lines1, labels1 = ax1.get_legend_handles_labels()
        lines2, labels2 = ax1_twin.get_legend_handles_labels()
        ax1.legend(lines1 + lines2, labels1 + labels2, loc="upper left", fontsize=10)
    else:
        ax1.legend(loc="upper left", fontsize=10)

    ax1.set_ylabel("Index (0-100)", fontsize=11, fontweight="bold")
    ax1.set_title("Canadian Consumer Uncertainty Index (CCUI) vs Inflation", fontsize=13, fontweight="bold")
    ax1.grid(True, alpha=0.3)
    ax1.set_ylim([0, 100])

    ax2.plot(df["date"], df["lose_job_avg"], label="Job Loss Probability (avg Y/P/S)", linewidth=1.5)
    ax2.plot(df["date"], df["find_job_avg"], label="Job Finding Probability (avg Y/P/S)", linewidth=1.5)
    ax2.plot(df["date"], df["inflation_uncertainty_short"], label="Inflation Uncertainty (short term)", linewidth=1.5)

    ax2.set_xlabel("Date", fontsize=11, fontweight="bold")
    ax2.set_ylabel("Component Value", fontsize=11, fontweight="bold")
    ax2.set_title("Household Risk Components (BoC Survey of Consumer Expectations)",
                  fontsize=13, fontweight="bold")
    ax2.legend(loc="best", fontsize=9)
    ax2.grid(True, alpha=0.3)
    _format_dates(ax2)
    plt.setp(ax2.xaxis.get_majorticklabels(), rotation=45)

    _finish(fig, output_dir, "ccui_index.png")


# --- Plot 2: household risk component breakdown -------------------------------
def plot_household_risk_breakdown(df: pd.DataFrame, output_dir: str | None = None) -> None:
    """
    2x2 breakdown of the household risk subindex:
      (a) weighted contribution of each component to household_risk_raw (stacked) + total
      (b) job loss probability by age group (18-24, 25-54, 55+) and the average
      (c) job finding probability by age group and the average
      (d) short-term inflation uncertainty and the household risk index (0-100)
    The youth (18-24) series are expected to be noisy (small samples).
    """
    df = _qend(df)
    fig, axes = plt.subplots(2, 2, figsize=(16, 10), sharex=True)
    (ax_a, ax_b), (ax_c, ax_d) = axes
    dates = df["date"]

    # (a) contributions
    contribs = {RISK_LABELS[c]: w * df[c] for c, w in RISK_WEIGHTS.items()}
    _stacked_bars(ax_a, dates, contribs)
    ax_a.plot(dates, df["household_risk_raw"], color="black", linewidth=2, label="Household risk (raw)")
    ax_a.axhline(0, color="grey", linewidth=0.8)
    ax_a.set_title("(a) Weighted contributions to household risk (raw z-score units)", fontweight="bold")
    ax_a.legend(fontsize=8, loc="upper left")

    # (b) job loss by age
    for col, label in [("lose_job_y", "18-24"), ("lose_job_p", "25-54"), ("lose_job_s", "55+")]:
        if col in df.columns:
            ax_b.plot(dates, df[col], linewidth=1.2, alpha=0.8, label=label)
    ax_b.plot(dates, df["lose_job_avg"], color="black", linewidth=2.5, label="Average")
    ax_b.set_title("(b) Probability of losing job, next 12 months (%)", fontweight="bold")
    ax_b.legend(fontsize=8)

    # (c) job finding by age
    for col, label in [("find_job_y", "18-24"), ("find_job_p", "25-54"), ("find_job_s", "55+")]:
        if col in df.columns:
            ax_c.plot(dates, df[col], linewidth=1.2, alpha=0.8, label=label)
    ax_c.plot(dates, df["find_job_avg"], color="black", linewidth=2.5, label="Average")
    ax_c.set_title("(c) Probability of finding a job within 3 months (%)", fontweight="bold")
    ax_c.legend(fontsize=8)

    # (d) inflation uncertainty + household risk index
    ax_d.plot(dates, df["inflation_uncertainty_short"], color="#2ca02c", linewidth=2,
              label="Inflation uncertainty, 1y")
    ax_d.set_ylabel("Inflation uncertainty", color="#2ca02c")
    ax_d.tick_params(axis="y", labelcolor="#2ca02c")
    ax_d2 = ax_d.twinx()
    ax_d2.plot(dates, df["household_risk_index"], color="#ff7f0e", linewidth=2, linestyle="--",
               label="Household risk index (0-100)")
    ax_d2.set_ylabel("Household risk index", color="#ff7f0e")
    ax_d2.tick_params(axis="y", labelcolor="#ff7f0e")
    ax_d2.grid(False)
    l1, n1 = ax_d.get_legend_handles_labels()
    l2, n2 = ax_d2.get_legend_handles_labels()
    ax_d.legend(l1 + l2, n1 + n2, fontsize=8, loc="upper left")
    ax_d.set_title("(d) Inflation uncertainty vs household risk index", fontweight="bold")

    for ax in (ax_a, ax_b, ax_c, ax_d):
        _shade_covid(ax)
        ax.grid(True, alpha=0.3)
        _format_dates(ax)
    for ax in (ax_c, ax_d):
        ax.set_xlabel("Date", fontweight="bold")
        plt.setp(ax.xaxis.get_majorticklabels(), rotation=45)

    fig.suptitle("Household Risk Subindex: Component Breakdown (grey = COVID window)",
                 fontsize=14, fontweight="bold")
    _finish(fig, output_dir, "household_risk_breakdown.png")


# --- Plot 3: CCUI vs inflation and consumption --------------------------------
def plot_ccui_vs_macro(df: pd.DataFrame, output_dir: str | None = None) -> None:
    """
    Three stacked panels on a shared time axis:
      1. CCUI and household risk index
      2. YoY CPI inflation (%)
      3. Real household consumption growth (q/q %, bars; y/y %, line)
    Needs the columns inflation, cons_growth_qq, cons_growth_yoy (see build_macro_frame).
    """
    df = _qend(df)
    fig, (ax1, ax2, ax3) = plt.subplots(3, 1, figsize=(14, 12), sharex=True)

    ax1.plot(df["date"], df["ccui"], linewidth=2.5, color="#1f77b4", label="CCUI")
    ax1.plot(df["date"], df["household_risk_index"], linewidth=1.6, color="#ff7f0e",
             linestyle="--", label="Household risk index")
    ax1.set_ylabel("Index (0-100)", fontweight="bold")
    ax1.set_title("CCUI (household-risk version)", fontweight="bold")
    ax1.legend(loc="upper left", fontsize=9)

    if "inflation" in df.columns:
        ax2.plot(df["date"], df["inflation"], linewidth=2.0, color="#d62728")
        ax2.axhline(2, color="grey", linestyle=":", linewidth=1, label="2% target")
        ax2.legend(loc="upper left", fontsize=9)
    ax2.set_ylabel("YoY CPI inflation (%)", fontweight="bold")
    ax2.set_title("Inflation (StatCan CPI, all-items)", fontweight="bold")

    if "cons_growth_qq" in df.columns:
        ax3.bar(df["date"], df["cons_growth_qq"], width=70, color="#7f7f7f", alpha=0.7,
                label="q/q growth (%)")
        ax3.plot(df["date"], df["cons_growth_yoy"], color="#2ca02c", linewidth=2.0,
                 label="y/y growth (%)")
        ax3.axhline(0, color="black", linewidth=0.8)
        ax3.legend(loc="lower left", fontsize=9)
    ax3.set_ylabel("Real consumption growth (%)", fontweight="bold")
    ax3.set_title("Real household consumption (StatCan 36-10-0124-01, 2017 $)", fontweight="bold")
    ax3.set_xlabel("Date", fontweight="bold")

    for ax in (ax1, ax2, ax3):
        _shade_covid(ax)
        ax.grid(True, alpha=0.3)
        _format_dates(ax)
    plt.setp(ax3.xaxis.get_majorticklabels(), rotation=45)

    fig.suptitle("CCUI vs Inflation and Consumption (grey = COVID window)",
                 fontsize=14, fontweight="bold")
    _finish(fig, output_dir, "ccui_vs_inflation_consumption.png")


# --- Correlations -------------------------------------------------------------
CORR_COLS = [
    "ccui", "household_risk_z", "lose_job_z", "find_job_z", "infl_uncertainty_z",
    "epu_z", "inflation", "cons_growth_qq",
]


def compute_correlations(df: pd.DataFrame, exclude_covid: bool = False) -> pd.DataFrame:
    """Pairwise correlation matrix of the CCUI pieces and the macro series."""
    d = df.copy()
    if exclude_covid:
        d = d.loc[~_covid_mask(d["date"])]
    cols = [c for c in CORR_COLS if c in d.columns]
    return d[cols].corr()


def lead_lag_table(df: pd.DataFrame, indicators: list[str], targets: list[str],
                   max_lag: int = 4, exclude_covid: bool = True) -> pd.DataFrame:
    """
    corr(indicator_{t-k}, target_t) for k = 0..max_lag, i.e. the indicator LEADS the
    target by k quarters. Target values in the COVID window are dropped if exclude_covid.
    """
    d = df.copy()
    targets = [t for t in targets if t in d.columns]
    indicators = [i for i in indicators if i in d.columns]
    if exclude_covid:
        d.loc[_covid_mask(d["date"]), targets] = np.nan

    rows = []
    for ind in indicators:
        for tgt in targets:
            for k in range(max_lag + 1):
                rows.append({"indicator": ind, "target": tgt, "lead_quarters": k,
                             "corr": d[ind].shift(k).corr(d[tgt])})
    return pd.DataFrame(rows)


def plot_correlation_matrix(corr: pd.DataFrame, title: str, output_dir: str | None,
                            filename: str) -> None:
    fig, ax = plt.subplots(figsize=(10, 8))
    im = ax.imshow(corr.values, cmap="RdBu_r", vmin=-1, vmax=1)
    ax.set_xticks(range(len(corr.columns)))
    ax.set_yticks(range(len(corr.index)))
    ax.set_xticklabels(corr.columns, rotation=45, ha="right")
    ax.set_yticklabels(corr.index)
    for i in range(len(corr.index)):
        for j in range(len(corr.columns)):
            val = corr.values[i, j]
            if not np.isnan(val):
                ax.text(j, i, f"{val:.2f}", ha="center", va="center", fontsize=8,
                        color="white" if abs(val) > 0.6 else "black")
    fig.colorbar(im, ax=ax, shrink=0.8)
    ax.set_title(title, fontweight="bold")
    _finish(fig, output_dir, filename)


def run_correlations(macro: pd.DataFrame, output_dir: str | None = FIG_DIR,
                     table_dir: Path = TABLE_DIR) -> None:
    """Print, save and plot the correlation matrices and lead/lag table."""
    table_dir.mkdir(parents=True, exist_ok=True)

    corr_all = compute_correlations(macro, exclude_covid=False)
    corr_xc = compute_correlations(macro, exclude_covid=True)

    print("\nCorrelations, full sample:")
    print(corr_all.round(2))
    print("\nCorrelations, excluding 2020 Q2-2022 Q2 (COVID window):")
    print(corr_xc.round(2))

    corr_all.to_csv(table_dir / "ccui_correlations_full.csv")
    corr_xc.to_csv(table_dir / "ccui_correlations_ex_covid.csv")

    plot_correlation_matrix(corr_all, "CCUI components: correlations (full sample)",
                            output_dir, "ccui_correlations_full.png")
    plot_correlation_matrix(corr_xc, "CCUI components: correlations (ex-COVID)",
                            output_dir, "ccui_correlations_ex_covid.png")

    ll = lead_lag_table(
        macro,
        indicators=["ccui", "household_risk_z", "epu_z"],
        targets=["inflation", "cons_growth_qq"],
        max_lag=4,
        exclude_covid=True,
    )
    if not ll.empty:
        ll.to_csv(table_dir / "ccui_lead_lag_correlations.csv", index=False)
        print("\nLead/lag correlations (indicator leads target by k quarters, ex-COVID targets):")
        print(ll.pivot_table(index=["indicator", "target"], columns="lead_quarters",
                             values="corr").round(2))


if __name__ == "__main__":
    from build_ccui import (
        build_ccui,
        build_csce_components,
        load_epu,
        save_outputs,
    )
    from data_cleaning import clean_data, extract_aggregate_variables
    from data_import import load_data

    raw = load_data()
    cleaned = clean_data(extract_aggregate_variables(raw))

    csce_components = build_csce_components(cleaned)
    ccui = build_ccui(cleaned, load_epu())

    print("\n" + "=" * 80)
    print("CCUI VISUALIZATION AND EXPORT")
    print("=" * 80)

    # Writes both products: csce_components.csv and ccui_index.csv
    save_outputs(csce_components, ccui)

    inflation = None
    consumption = None
    try:
        inflation = load_inflation()
        print(f"Loaded inflation data: {len(inflation)} quarters from "
              f"{inflation['date'].min().date()} to {inflation['date'].max().date()}")
    except Exception as e:
        print(f"Warning: Could not load inflation data: {e}")

    try:
        consumption = load_consumption()
        print(f"Loaded consumption data: {len(consumption)} quarters from "
              f"{consumption['date'].min().date()} to {consumption['date'].max().date()}")
    except Exception as e:
        print(f"Warning: Could not load consumption data: {e}")

    # 1. Original-style figure: CCUI vs inflation + component lines
    plot_ccui_and_components(ccui, inflation_df=inflation, output_dir=str(FIG_DIR))

    # 2. Household risk breakdown (contributions, age groups, inflation uncertainty)
    plot_household_risk_breakdown(ccui, output_dir=str(FIG_DIR))

    # 3. CCUI vs inflation and consumption, then correlations
    macro = build_macro_frame(ccui, inflation, consumption)
    if inflation is not None and consumption is not None:
        plot_ccui_vs_macro(macro, output_dir=str(FIG_DIR))
    run_correlations(macro, output_dir=str(FIG_DIR))

    print(f"\nFinal Statistics:")
    print(f"  Latest household risk index: {ccui['household_risk_index'].iloc[-1]:.2f}")
    print(f"  Latest CCUI: {ccui['ccui'].iloc[-1]:.2f}")
    print(f"  Mean CCUI: {ccui['ccui'].mean():.2f}")
    print(f"  Std Dev: {ccui['ccui'].std():.2f}")
