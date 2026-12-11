import csv

import matplotlib.pyplot as plt
import matplotlib.dates as mdates
import pandas as pd
from pathlib import Path

plt.rcParams.update({
    "font.size": 14,
    "axes.titlesize": 18,
    "axes.labelsize": 15,
    "xtick.labelsize": 13,
    "ytick.labelsize": 13,
    "legend.fontsize": 13,
    "figure.titlesize": 20,
})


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

def plot_ccui_and_components(df: pd.DataFrame, inflation_df: pd.DataFrame | None = None,
                              output_dir: str | None = None) -> None:
    """
    Plot the CCUI alongside the CSCE Uncertainty Indicator and inflation (top),
    and the four CSCE survey series (bottom).

    Args:
        df: DataFrame from build_ccui() with columns date, ccui, csce_indicator,
            inflation_uncertainty, job_loss_expectation, income_expectation,
            financial_outlook
        inflation_df: Optional DataFrame with columns date and inflation (YoY %)
        output_dir: Directory to save the plot. If None, displays but doesn't save.
    """
    fig, (ax1, ax2) = plt.subplots(2, 1, figsize=(14, 9))

    ax1.plot(df["date"], df["ccui"], linewidth=2.5, color="#1f77b4", label="CCUI")
    ax1.fill_between(df["date"], df["ccui"].min(), df["ccui"], alpha=0.2, color="#1f77b4")
    ax1.plot(df["date"], df["csce_indicator"], linewidth=1.8, color="#ff7f0e",
             linestyle="--", label="CSCE Uncertainty Indicator")
    
    if inflation_df is not None:
        # Plot inflation on a secondary y-axis
        ax1_twin = ax1.twinx()
        ax1_twin.plot(inflation_df["date"], inflation_df["inflation"], linewidth=2.0,
                      color="#d62728", linestyle="-.", label="YoY Inflation (%)")
        ax1_twin.set_ylabel("YoY Inflation (%)", fontsize=15, fontweight="bold", color="#d62728")
        ax1_twin.tick_params(axis="y", labelcolor="#d62728")
        ax1_twin.grid(False)
        
        # Combine legends from both axes
        lines1, labels1 = ax1.get_legend_handles_labels()
        lines2, labels2 = ax1_twin.get_legend_handles_labels()
        ax1.legend(lines1 + lines2, labels1 + labels2, loc="upper left", fontsize=13)
    else:
        ax1.legend(loc="upper left", fontsize=13)
    
    ax1.set_ylabel("Index (0-100)", fontsize=15, fontweight="bold")
    ax1.set_title("Canadian Consumer Uncertainty Index (CCUI) vs Inflation", fontsize=18, fontweight="bold")
    ax1.grid(True, alpha=0.3)
    ax1.set_ylim([0, 100])

    ax2.plot(df["date"], df["inflation_uncertainty"], label="Inflation Uncertainty", linewidth=1.5)
    ax2.plot(df["date"], df["job_loss_expectation"], label="Job Loss Expectation", linewidth=1.5)
    ax2.plot(df["date"], df["income_expectation"], label="Income Expectation", linewidth=1.5)
    ax2.plot(df["date"], df["financial_outlook"], label="Financial Outlook", linewidth=1.5)

    ax2.set_xlabel("Date", fontsize=15, fontweight="bold")
    ax2.set_ylabel("Component Value", fontsize=15, fontweight="bold")
    ax2.set_title("CSCE Uncertainty Indicator Components (BoC Survey of Consumer Expectations)",
                  fontsize=18, fontweight="bold")
    ax2.legend(loc="best", fontsize=13)
    ax2.grid(True, alpha=0.3)

    ax2.xaxis.set_major_locator(mdates.YearLocator(2))
    ax2.xaxis.set_major_formatter(mdates.DateFormatter("%Y"))
    plt.setp(ax2.xaxis.get_majorticklabels(), rotation=45)

    plt.tight_layout()

    if output_dir:
        output_path = Path(output_dir) / "ccui_index.png"
        output_path.parent.mkdir(parents=True, exist_ok=True)
        plt.savefig(output_path, dpi=300, bbox_inches="tight")
        print(f"Plot saved to {output_path}")
    else:
        plt.show()


if __name__ == "__main__":
    from build_ccui import (
        build_ccui,
        build_csce_components,
        load_epu,
        load_trends,
        save_outputs,
    )
    from data_cleaning import clean_data, extract_aggregate_variables
    from data_import import load_data

    raw = load_data()
    cleaned = clean_data(extract_aggregate_variables(raw))

    csce_components = build_csce_components(cleaned)
    ccui = build_ccui(cleaned, load_epu(), load_trends())

    print("\n" + "=" * 80)
    print("CCUI VISUALIZATION AND EXPORT")
    print("=" * 80)

    # Writes both products: csce_components.csv and ccui_index.csv
    save_outputs(csce_components, ccui)
    
    # Load inflation and plot
    try:
        inflation = load_inflation()
        print(f"Loaded inflation data: {len(inflation)} quarters from {inflation['date'].min().date()} to {inflation['date'].max().date()}")
        plot_ccui_and_components(ccui, inflation_df=inflation, output_dir="CCUI/output/figures")
    except Exception as e:
        print(f"Warning: Could not load inflation data: {e}")
        plot_ccui_and_components(ccui, output_dir="CCUI/output/figures")

    print(f"\nFinal Statistics:")
    print(f"  Latest CSCE Uncertainty Indicator: {ccui['csce_indicator'].iloc[-1]:.2f}")
    print(f"  Latest CCUI: {ccui['ccui'].iloc[-1]:.2f}")
    print(f"  Mean CCUI: {ccui['ccui'].mean():.2f}")
    print(f"  Std Dev: {ccui['ccui'].std():.2f}")