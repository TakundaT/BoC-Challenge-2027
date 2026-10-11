import matplotlib.pyplot as plt
import matplotlib.dates as mdates
import pandas as pd
from pathlib import Path


def plot_ccui_and_components(df: pd.DataFrame, output_dir: str | None = None) -> None:
    """
    Plot the CCUI alongside the CSCE Uncertainty Indicator (top), and the
    four CSCE survey series (bottom).

    Args:
        df: DataFrame from build_ccui() with columns date, ccui, csce_indicator,
            inflation_uncertainty, job_loss_expectation, income_expectation,
            financial_outlook
        output_dir: Directory to save the plot. If None, displays but doesn't save.
    """
    fig, (ax1, ax2) = plt.subplots(2, 1, figsize=(12, 8))

    ax1.plot(df["date"], df["ccui"], linewidth=2.5, color="#1f77b4", label="CCUI")
    ax1.fill_between(df["date"], df["ccui"].min(), df["ccui"], alpha=0.2, color="#1f77b4")
    ax1.plot(df["date"], df["csce_indicator"], linewidth=1.8, color="#ff7f0e",
             linestyle="--", label="CSCE Uncertainty Indicator")
    ax1.set_ylabel("Index (0-100)", fontsize=11, fontweight="bold")
    ax1.set_title("Canadian Consumer Uncertainty Index (CCUI)", fontsize=13, fontweight="bold")
    ax1.grid(True, alpha=0.3)
    ax1.legend(loc="upper left", fontsize=10)
    ax1.set_ylim([0, 100])

    ax2.plot(df["date"], df["inflation_uncertainty"], label="Inflation Uncertainty", linewidth=1.5)
    ax2.plot(df["date"], df["job_loss_expectation"], label="Job Loss Expectation", linewidth=1.5)
    ax2.plot(df["date"], df["income_expectation"], label="Income Expectation", linewidth=1.5)
    ax2.plot(df["date"], df["financial_outlook"], label="Financial Outlook", linewidth=1.5)

    ax2.set_xlabel("Date", fontsize=11, fontweight="bold")
    ax2.set_ylabel("Component Value", fontsize=11, fontweight="bold")
    ax2.set_title("CSCE Uncertainty Indicator Components (BoC Survey of Consumer Expectations)",
                  fontsize=13, fontweight="bold")
    ax2.legend(loc="best", fontsize=9)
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
    plot_ccui_and_components(ccui, output_dir="CCUI/output/figures")

    print(f"\nFinal Statistics:")
    print(f"  Latest CSCE Uncertainty Indicator: {ccui['csce_indicator'].iloc[-1]:.2f}")
    print(f"  Latest CCUI: {ccui['ccui'].iloc[-1]:.2f}")
    print(f"  Mean CCUI: {ccui['ccui'].mean():.2f}")
    print(f"  Std Dev: {ccui['ccui'].std():.2f}")