"""
Scatterplot robustness check: CCUI v2 real-time vs realized CPI inflation.

Creates one scatter with a fitted OLS line and R².
You can choose contemporaneous inflation (horizon=0) or ahead inflation (horizon=4).

Run from repo root:
    python CCUI/scripts/scatter_ccui_v2_vs_inflation.py
"""
from pathlib import Path
import sys

import matplotlib.pyplot as plt
import numpy as np
import pandas as pd

sys.path.insert(0, str(Path(__file__).resolve().parent))
from visualize_ccui_v2_realtime import load_v2, load_inflation, COVID  # noqa: E402

FIG_DIR = Path("CCUI/output/figures")
OUT_FILE = FIG_DIR / "ccui_v2_scatter_vs_inflation.png"

# 0 = contemporaneous inflation; 4 = inflation 4 quarters ahead
HORIZON_QUARTERS = 4
X_COL = "ccui_v2_realtime_0_100"


def fit_line(x: pd.Series, y: pd.Series):
    d = pd.concat([x, y], axis=1).dropna()
    if len(d) < 3:
        return None
    xvals = d.iloc[:, 0].to_numpy()
    yvals = d.iloc[:, 1].to_numpy()
    slope, intercept = np.polyfit(xvals, yvals, 1)
    r2 = float(np.corrcoef(xvals, yvals)[0, 1] ** 2)
    return slope, intercept, r2, len(d)


def make_scatter(df: pd.DataFrame, y_col: str, y_label: str, title: str) -> None:
    fig, ax = plt.subplots(figsize=(9, 6.5))

    covid_mask = df["date"].between(*COVID)

    # Points
    ax.scatter(
        df.loc[~covid_mask, X_COL],
        df.loc[~covid_mask, y_col],
        s=45,
        alpha=0.8,
        color="#1f77b4",
        label="Quarters",
    )
    ax.scatter(
        df.loc[covid_mask, X_COL],
        df.loc[covid_mask, y_col],
        s=80,
        marker="X",
        color="gray",
        label="COVID (2020Q2-2022Q2)",
    )

    # Fit lines (all + ex-COVID)
    xs = np.linspace(df[X_COL].min(), df[X_COL].max(), 100)

    all_fit = fit_line(df[X_COL], df[y_col])
    if all_fit:
        m, b, r2, n = all_fit
        ax.plot(xs, m * xs + b, color="#d62728", lw=2.2, label=f"All: slope={m:.3f}, R²={r2:.2f}, n={n}")

    ex = df.loc[~covid_mask]
    ex_fit = fit_line(ex[X_COL], ex[y_col])
    if ex_fit:
        m, b, r2, n = ex_fit
        ax.plot(xs, m * xs + b, color="#2ca02c", lw=2.0, ls="--", label=f"Ex-COVID: slope={m:.3f}, R²={r2:.2f}, n={n}")

    ax.set_xlabel("CCUI v2 real-time (0-100)", fontsize=11, fontweight="bold")
    ax.set_ylabel(y_label, fontsize=11, fontweight="bold")
    ax.set_title(title, fontsize=13, fontweight="bold")
    ax.grid(True, alpha=0.3)
    ax.legend(loc="best", fontsize=9)

    plt.tight_layout()
    FIG_DIR.mkdir(parents=True, exist_ok=True)
    plt.savefig(OUT_FILE, dpi=300, bbox_inches="tight")
    print(f"Plot saved to {OUT_FILE}")
    plt.close(fig)

    if all_fit:
        print(f"All sample   : slope={all_fit[0]:.4f}, R2={all_fit[2]:.4f}, n={all_fit[3]}")
    if ex_fit:
        print(f"Ex-COVID     : slope={ex_fit[0]:.4f}, R2={ex_fit[2]:.4f}, n={ex_fit[3]}")


if __name__ == "__main__":
    v2 = load_v2()
    infl = load_inflation()

    df = v2.merge(infl, on="date", how="left").sort_values("date").reset_index(drop=True)

    y_col = "inflation"
    y_label = "YoY CPI inflation (%)"
    title_suffix = "(t)"

    if HORIZON_QUARTERS != 0:
        y_col = "inflation_lead"
        df[y_col] = df["inflation"].shift(-HORIZON_QUARTERS)
        y_label = f"YoY CPI inflation, {HORIZON_QUARTERS} quarters ahead (%)"
        title_suffix = f"(t+{HORIZON_QUARTERS})"

    make_scatter(df, y_col=y_col, y_label=y_label, title=f"CCUI v2 vs CPI inflation {title_suffix}")
