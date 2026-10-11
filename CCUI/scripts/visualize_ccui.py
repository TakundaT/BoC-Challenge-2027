import matplotlib.pyplot as plt
import matplotlib.dates as mdates
import pandas as pd
from pathlib import Path


def plot_CSCE_and_components(df: pd.DataFrame, output_dir: str | None = None) -> None:
    """
    Plot the CSCE index and its four component series over time.
    
    Args:
        df: DataFrame with columns date, inflation_uncertainty, job_loss_expectation,
            income_expectation, financial_outlook, and ccui
        output_dir: Directory to save the plot. If None, displays but doesn't save.
    """
    fig, (ax1, ax2) = plt.subplots(2, 1, figsize=(12, 8))

    ax1.plot(df["date"], df["ccui"], linewidth=2.5, color="#1f77b4", label="CCUI Index")
    ax1.fill_between(df["date"], df["ccui"].min(), df["ccui"], alpha=0.2, color="#1f77b4")
    ax1.set_ylabel("CCUI (0-100)", fontsize=11, fontweight="bold")
    ax1.set_title("CSCE Uncertainty Subindex (CSCE-U)", fontsize=13, fontweight="bold")
    ax1.grid(True, alpha=0.3)
    ax1.legend(loc="upper left", fontsize=10)
    ax1.set_ylim([0, 100])

    ax2.plot(df["date"], df["inflation_uncertainty"], label="Inflation Uncertainty", linewidth=1.5)
    ax2.plot(df["date"], df["job_loss_expectation"], label="Job Loss Expectation", linewidth=1.5)
    ax2.plot(df["date"], df["income_expectation"], label="Income Expectation", linewidth=1.5)
    ax2.plot(df["date"], df["financial_outlook"], label="Financial Outlook", linewidth=1.5)

    ax2.set_xlabel("Date", fontsize=11, fontweight="bold")
    ax2.set_ylabel("Component Value", fontsize=11, fontweight="bold")
    ax2.set_title("CSCE Components (Bank of Canada)", fontsize=13, fontweight="bold")
    ax2.legend(loc="best", fontsize=9)
    ax2.grid(True, alpha=0.3)

    ax2.xaxis.set_major_locator(mdates.YearLocator(2))
    ax2.xaxis.set_major_formatter(mdates.DateFormatter("%Y"))
    plt.setp(ax2.xaxis.get_majorticklabels(), rotation=45)

    plt.tight_layout()

    if output_dir:
        output_path = Path(output_dir) / "csce_index.png"
        output_path.parent.mkdir(parents=True, exist_ok=True)
        plt.savefig(output_path, dpi=300, bbox_inches="tight")
        print(f"Plot saved to {output_path}")
    else:
        plt.show()


def export_to_csv(df: pd.DataFrame, output_dir: str | None = None) -> None:
    """Export the CSCE Index and components to CSV."""
    if output_dir is None:
        output_dir = "CCUI/data/processed"

    output_path = Path(output_dir) / "CSCE_index.csv"
    output_path.parent.mkdir(parents=True, exist_ok=True)

    export_df = df[
        ["date", "inflation_uncertainty", "job_loss_expectation", "income_expectation", "financial_outlook", "ccui"]
    ].copy()
    export_df.to_csv(output_path, index=False)
    print(f"Data exported to {output_path}")


if __name__ == "__main__":
    from data_cleaning import clean_data, extract_aggregate_variables
    from data_import import load_data
    from build_ccui import build_ccui

    raw = load_data()
    selected = extract_aggregate_variables(raw)
    cleaned = clean_data(selected)
    ccui = build_ccui(cleaned)

    print("\n" + "=" * 80)
    print("CCUI VISUALIZATION AND EXPORT")
    print("=" * 80)

    plot_ccui_and_components(ccui, output_dir="CCUI/data/processed")
    export_to_csv(ccui, output_dir="CCUI/data/processed")

    print(f"\nFinal Statistics:")
    print(f"  Latest CCUI: {ccui['ccui'].iloc[-1]:.2f}")
    print(f"  Mean CCUI: {ccui['ccui'].mean():.2f}")
    print(f"  Std Dev: {ccui['ccui'].std():.2f}")
