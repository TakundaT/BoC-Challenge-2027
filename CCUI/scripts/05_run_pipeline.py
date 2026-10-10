from pathlib import Path

import matplotlib.pyplot as plt


def plot_ccui(df, out_file: str = "ccui_index.png") -> None:
    fig, ax = plt.subplots(figsize=(10, 6))
    ax.plot(df["date"], df["ccui_index"], color="steelblue", linewidth=2)
    ax.scatter(df["date"], df["ccui_index"], color="darkblue", s=20)
    ax.set_title("Canadian Consumer Uncertainty Index")
    ax.set_xlabel("Date")
    ax.set_ylabel("CCUI (0-100)")
    ax.grid(True, linestyle="--", alpha=0.4)
    plt.tight_layout()

    output_dir = Path(__file__).resolve().parents[1] / "output" / "figures"
    output_dir.mkdir(parents=True, exist_ok=True)
    fig.savefig(output_dir / out_file, dpi=300)
    plt.close(fig)
    print(f"Figure saved to: {output_dir / out_file}")


if __name__ == "__main__":
    from 01_data_import import load_data
    from 02_data_cleaning import clean_data
    from 03_ccui_calculation import compute_ccui

    df = clean_data(load_data())
    result = compute_ccui(df)
    plot_ccui(result)
