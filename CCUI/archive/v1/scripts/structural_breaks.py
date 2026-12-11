"""
Structural breaks analysis of the CCUI.

1. Bai-Perron style multiple breakpoint detection on ccui_raw (mean shifts,
   or mean + linear trend shifts). statsmodels has no Bai-Perron routine, so the
   global least-squares dynamic program of Bai & Perron (2003) is implemented
   here with numpy; the number of breaks is chosen by BIC.
2. 8-quarter rolling correlations between the three CCUI components.
3. A figure saved to CCUI/output/figures/structural_breaks.png and a summary table
   saved to CCUI/output/tables/structural_breaks_summary.csv.
"""
from itertools import combinations
from pathlib import Path

import matplotlib

matplotlib.use("Agg")
import matplotlib.dates as mdates
import matplotlib.pyplot as plt
import numpy as np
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

try:
    from build_ccui import CCUI_Z_COLS, build_ccui, load_epu, load_trends
except ImportError:
    from CCUI.scripts.build_ccui import CCUI_Z_COLS, build_ccui, load_epu, load_trends

FIGURES_DIR = Path("CCUI/output/figures")
TABLES_DIR = Path("CCUI/output/tables")
ROLL_WINDOW = 8
TRIM = 0.15
MAX_BREAKS = 4
COVID_START = pd.Timestamp("2020-01-01")
PAIR_LABELS = {
    ("csce_z", "epu_z"): "CSCE-EPU",
    ("csce_z", "search_attention_z"): "CSCE-Search",
    ("epu_z", "search_attention_z"): "EPU-Search",
}


def _segment_ssr(y: np.ndarray, trend: bool) -> np.ndarray:
    """ssr[i, j] = SSR of fitting a constant (or constant + trend) on y[i..j]."""
    n = len(y)
    ssr = np.full((n, n), np.inf)
    for i in range(n):
        for j in range(i, n):
            seg = y[i : j + 1]
            if trend and len(seg) > 2:
                t = np.arange(len(seg))
                X = np.column_stack([np.ones(len(seg)), t])
                resid = seg - X @ np.linalg.lstsq(X, seg, rcond=None)[0]
            else:
                resid = seg - seg.mean()
            ssr[i, j] = float(resid @ resid)
    return ssr


def bai_perron(y, max_breaks: int = MAX_BREAKS, trim: float = TRIM, trend: bool = False):
    """
    Bai-Perron global minimization of the sum of squared residuals with a
    minimum segment length of trim * n. Returns (break_indices, bic_by_m); a break
    index is the first observation of the new regime.
    """
    y = np.asarray(y, dtype=float)
    n = len(y)
    h = max(int(np.floor(trim * n)), 3 if trend else 2)
    max_breaks = min(max_breaks, n // h - 1)
    ssr = _segment_ssr(y, trend)
    k = 2 if trend else 1  # parameters per segment

    # best[m][j] = min SSR for y[0..j] with m breaks (m+1 segments); arg[m][j] = last break
    best = [np.full(n, np.inf) for _ in range(max_breaks + 1)]
    arg = [np.zeros(n, dtype=int) for _ in range(max_breaks + 1)]
    for j in range(h - 1, n):
        best[0][j] = ssr[0, j]
    for m in range(1, max_breaks + 1):
        for j in range((m + 1) * h - 1, n):
            for b in range(m * h, j - h + 2):
                cand = best[m - 1][b - 1] + ssr[b, j]
                if cand < best[m][j]:
                    best[m][j], arg[m][j] = cand, b

    bic = {}
    for m in range(max_breaks + 1):
        if np.isfinite(best[m][n - 1]):
            n_params = (m + 1) * k + m
            bic[m] = n * np.log(best[m][n - 1] / n) + n_params * np.log(n)
    m_star = min(bic, key=bic.get)

    breaks, j = [], n - 1
    for m in range(m_star, 0, -1):
        b = int(arg[m][j])
        breaks.append(b)
        j = b - 1
    return sorted(breaks), bic


def rolling_correlations(df: pd.DataFrame, window: int = ROLL_WINDOW) -> pd.DataFrame:
    out = pd.DataFrame({"date": df["date"]})
    for a, b in combinations(CCUI_Z_COLS, 2):
        out[PAIR_LABELS[(a, b)]] = df[a].rolling(window).corr(df[b])
    return out


def _pair_corr(df: pd.DataFrame, a: str, b: str) -> float:
    return df[a].corr(df[b]) if len(df) >= 3 else np.nan


def analyse(ccui: pd.DataFrame, trend: bool = False):
    ccui = ccui.sort_values("date").reset_index(drop=True)
    break_idx, bic = bai_perron(ccui["ccui_raw"].values, trend=trend)
    edges = [0] + break_idx + [len(ccui)]
    rows = []
    for s, e in zip(edges[:-1], edges[1:]):
        seg = ccui.iloc[s:e]
        rows.append({
            "regime": f"{seg['date'].iloc[0]:%Y-Q}{seg['date'].iloc[0].quarter}"
                      f" to {seg['date'].iloc[-1]:%Y-Q}{seg['date'].iloc[-1].quarter}",
            "start": seg["date"].iloc[0],
            "n_quarters": len(seg),
            "mean_ccui_raw": seg["ccui_raw"].mean(),
            **{lab: _pair_corr(seg, a, b) for (a, b), lab in PAIR_LABELS.items()},
        })
    regimes = pd.DataFrame(rows)
    breakpoints = ccui["date"].iloc[break_idx].reset_index(drop=True)
    return ccui, breakpoints, regimes, bic


def covid_split(ccui: pd.DataFrame) -> pd.DataFrame:
    pre, post = ccui[ccui["date"] < COVID_START], ccui[ccui["date"] >= COVID_START]
    return pd.DataFrame({
        lab: {"Pre-COVID": _pair_corr(pre, a, b), "Post-COVID": _pair_corr(post, a, b)}
        for (a, b), lab in PAIR_LABELS.items()
    })


def plot_breaks(ccui, breakpoints, roll, output_path: Path) -> None:
    fig, (ax1, ax2) = plt.subplots(2, 1, figsize=(12, 9), sharex=True)
    ax1.plot(ccui["date"], ccui["ccui_raw"], color="navy", lw=2, label="ccui_raw")
    edges = [ccui["date"].iloc[0]] + list(breakpoints) + [ccui["date"].iloc[-1]]
    for s, e in zip(edges[:-1], edges[1:]):
        seg = ccui[(ccui["date"] >= s) & (ccui["date"] <= e)]
        ax1.hlines(seg["ccui_raw"].mean(), s, e, colors="orange", lw=2, ls="--")
    for i, bp in enumerate(breakpoints):
        ax1.axvline(bp, color="red", ls=":", lw=1.5, label="Breakpoint" if i == 0 else None)
    ax1.set_ylabel("CCUI (raw, standardized units)")
    ax1.set_title("CCUI with Bai-Perron breakpoints (dashed = regime mean)")
    ax1.legend(loc="upper left", fontsize=13)

    for col in [c for c in roll.columns if c != "date"]:
        ax2.plot(roll["date"], roll[col], lw=2, label=col)
    for bp in breakpoints:
        ax2.axvline(bp, color="red", ls=":", lw=1.5)
    ax2.axhline(0, color="grey", lw=0.8)
    ax2.set_ylim(-1.05, 1.05)
    ax2.set_ylabel(f"Rolling {ROLL_WINDOW}-quarter correlation")
    ax2.set_title("Rolling correlations between CCUI components")
    ax2.legend(loc="lower left", fontsize=13)
    ax2.xaxis.set_major_locator(mdates.YearLocator())
    ax2.xaxis.set_major_formatter(mdates.DateFormatter("%Y"))

    fig.tight_layout()
    output_path.parent.mkdir(parents=True, exist_ok=True)
    fig.savefig(output_path, dpi=150)
    plt.close(fig)


def main() -> None:
    from data_cleaning import clean_data, extract_aggregate_variables
    from data_import import load_data

    cleaned = clean_data(extract_aggregate_variables(load_data()))
    ccui = build_ccui(cleaned, load_epu(), load_trends())

    ccui, breakpoints, regimes, bic = analyse(ccui)
    roll = rolling_correlations(ccui)

    print("\n" + "=" * 80)
    print("BAI-PERRON BREAKPOINTS IN ccui_raw (mean shifts, BIC-selected)")
    print("=" * 80)
    print("BIC by number of breaks:", {m: round(float(v), 2) for m, v in bic.items()})
    if breakpoints.empty:
        print("No significant breakpoints detected.")
    for bp in breakpoints:
        print(f"Breakpoint: {bp:%Y}-Q{bp.quarter} (new regime starts {bp.date()})")

    print("\n" + "=" * 80)
    print("REGIME SUMMARY (component correlations within each regime)")
    print("=" * 80)
    print(regimes.drop(columns="start").round(2).to_string(index=False))

    split = covid_split(ccui)
    print("\n" + "=" * 80)
    print("CORRELATION REGIME CHANGE: PRE- vs POST-COVID (split at 2020Q1)")
    print("=" * 80)
    for lab in split.columns:
        pre, post = split.loc["Pre-COVID", lab], split.loc["Post-COVID", lab]
        print(f"{lab}: Pre-COVID: r={pre:.2f}, Post-COVID: r={post:.2f} (change {post - pre:+.2f})")

    for lab in roll.columns[1:]:
        s = roll.set_index("date")[lab].dropna()
        print(f"{lab} rolling r: min {s.min():.2f} ({s.idxmin():%Y}-Q{s.idxmin().quarter}), "
              f"max {s.max():.2f} ({s.idxmax():%Y}-Q{s.idxmax().quarter})")

    TABLES_DIR.mkdir(parents=True, exist_ok=True)
    table_path = TABLES_DIR / "structural_breaks_summary.csv"
    regimes.drop(columns="start").to_csv(table_path, index=False)
    print(f"\nSummary table saved to {table_path}")

    fig_path = FIGURES_DIR / "structural_breaks.png"
    plot_breaks(ccui, breakpoints, roll, fig_path)
    print(f"Figure saved to {fig_path}")


if __name__ == "__main__":
    main()
