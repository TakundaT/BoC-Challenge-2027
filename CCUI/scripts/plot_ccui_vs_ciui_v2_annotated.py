"""
CCUI (real-time) vs CIUI v2 with event annotations.

Python counterpart of CIUC_Final/scripts/16_plot_ccui_vs_ciui_annotated.R, using
the CIUI v2 built by CCUI/scripts/build_ciui.py instead of the R pipeline's CIUI.

Input:
  output/risk_scenarios/ccui_v2_realtime_series.csv   (CCUI real-time z-score)
  CCUI/data/processed/ciui_realtime_disagreement.csv  (CIUI v2, from build_ciui_realtime_disagreement.py;
                                                       pass --tail-share to use ciui_realtime_fixedbase.csv)

Output:
  CCUI/output/figures/ccui_vs_ciui_v2_annotated.png

Both lines are fixed-baseline z-scores: the CCUI against 2014Q4-2019Q4 and the
CIUI v2 (ciui_raw) against 2016Q2-2019Q4, the first quarters with BOS investment
magnitude. Neither is revised when new data arrive.

Run from the repo root:  python CCUI/scripts/plot_ccui_vs_ciui_v2_annotated.py
Add --no-show to skip the interactive (resizable) window.
"""
import math
import sys
from pathlib import Path

import matplotlib

if "--no-show" in sys.argv:
    matplotlib.use("Agg")

import matplotlib.dates as mdates
import matplotlib.pyplot as plt
import pandas as pd

sys.path.insert(0, str(Path(__file__).resolve().parent))
from visualize_ccui import _qend  # noqa: E402

CCUI_FILE = Path("output/risk_scenarios/ccui_v2_realtime_series.csv")
if "--tail-share" in sys.argv:
    # Original inflation input (BELOW1 + ABOVE3), from build_ciui_realtime.py
    CIUI_FILE = Path("CCUI/data/processed/ciui_realtime_fixedbase.csv")
    OUT_FILE = Path("CCUI/output/figures/ccui_vs_ciui_v2_annotated_tailshare.png")
else:
    CIUI_FILE = Path("CCUI/data/processed/ciui_realtime_disagreement.csv")
    OUT_FILE = Path("CCUI/output/figures/ccui_vs_ciui_v2_annotated.png")

COL_CCUI = "#851930"
COL_CIUI = "#DE7516"
COL_SHADING = "#EDF4F9"
COL_AXIS = "#223E59"
COL_TEXT = "#1B365D"
COL_MUTED = "#64748B"
COL_TITLE = "#0B2545"

# (quarter-start date, label, text side, label height as a fraction of the y-range)
# side "right" puts the text to the right of the line, "left" to the left of it.
EVENTS = [
    ("2020-04-01", "COVID-19", "right", 0.955),
    ("2022-01-01", "Start of\ntightening\ncycle", "left", 0.80),
    ("2022-04-01", "Inflation\nsurge", "right", 0.945),
    ("2025-01-01", "Trade/tariff\nuncertainty episode", "left", 0.80),
]
LABEL_GAP = pd.Timedelta(days=25)


def quarter_label(ts: pd.Timestamp) -> str:
    return f"{ts.year}Q{ts.quarter}"


def load_series() -> tuple[pd.DataFrame, pd.DataFrame]:
    ccui = pd.read_csv(CCUI_FILE, parse_dates=["date"])
    ccui = ccui[["date", "ccui_v2_realtime_z"]].rename(columns={"ccui_v2_realtime_z": "value"})

    ciui = pd.read_csv(CIUI_FILE, parse_dates=["date"])
    ciui = ciui[["date", "ciui_raw"]].dropna()
    ciui["value"] = ciui["ciui_raw"]
    return ccui.dropna().sort_values("date"), ciui[["date", "value"]].sort_values("date")


def main() -> None:
    ccui, ciui = load_series()
    ccui_end, ciui_end = _qend(ccui), _qend(ciui)

    lo = min(ccui["value"].min(), ciui["value"].min())
    hi = max(ccui["value"].max(), ciui["value"].max())
    ymin = min(-1.5, lo - 0.25)
    ymax = max(8.5, math.ceil(hi) + 3.5)
    span = ymax - ymin

    fig, ax = plt.subplots(figsize=(12, 6.5))
    fig.subplots_adjust(left=0.07, right=0.975, top=0.80, bottom=0.17)
    ax.set_facecolor("white")

    covid_start = pd.Timestamp("2020-04-01") + pd.offsets.QuarterEnd(0)
    covid_end = pd.Timestamp("2022-04-01") + pd.offsets.QuarterEnd(0)
    ax.axvspan(covid_start, covid_end, color=COL_SHADING, alpha=0.85, lw=0, zorder=0)
    ax.axhline(0, color=COL_AXIS, lw=2.2, zorder=1)

    for start, label, side, frac in EVENTS:
        x = pd.Timestamp(start) + pd.offsets.QuarterEnd(0)
        ax.axvline(x, color=COL_MUTED, ls="--", lw=1.4, zorder=1)
        ax.text(
            x + (LABEL_GAP if side == "right" else -LABEL_GAP),
            ymin + frac * span,
            label,
            ha="left" if side == "right" else "right",
            va="center",
            color=COL_TEXT,
            fontweight="bold",
            fontsize=13,
            linespacing=1.2,
            zorder=3,
        )

    ccui_label = "CCUI (real-time, 2014Q4-2019Q4 base)"
    ciui_label = (
        "CIUI v2 (real-time, 2016Q2-2019Q4 base)"
    )
    ax.plot(ccui_end["date"], ccui_end["value"], color=COL_CCUI, lw=2.8,
            solid_capstyle="round", solid_joinstyle="round", label=ccui_label, zorder=4)
    ax.plot(ciui_end["date"], ciui_end["value"], color=COL_CIUI, lw=2.8,
            solid_capstyle="round", solid_joinstyle="round", label=ciui_label, zorder=5)

    x_min = pd.Timestamp("2014-10-01")
    x_max = pd.Timestamp("2026-12-01")
    ax.set_xlim(x_min, x_max)
    ax.set_ylim(ymin, ymax)
    ax.set_xticks(pd.date_range("2015-01-01", "2026-01-01", freq="YS"))
    ax.xaxis.set_major_formatter(mdates.DateFormatter("%Y"))
    ax.set_yticks(range(0, int(ymax) + 1, 2))
    ax.tick_params(axis="both", length=7, width=1.6, color=COL_AXIS, labelsize=13,
                   labelcolor=COL_TEXT, pad=6)
    for tick in ax.get_xticklabels() + ax.get_yticklabels():
        tick.set_fontweight("bold")
    ax.set_ylabel("Standard deviations", fontsize=13, fontweight="bold", color=COL_TEXT, labelpad=10)

    for name in ("top", "right"):
        ax.spines[name].set_visible(False)
    for name in ("left", "bottom"):
        ax.spines[name].set_color(COL_AXIS)
        ax.spines[name].set_linewidth(2.2)

    title_x = ax.get_position().x0
    fig.text(title_x, 0.945, "Consumer vs. Business Uncertainty (CIUI v2)", fontsize=22,
             fontweight="bold", color=COL_TITLE, ha="left", va="center")
    fig.text(
        title_x, 0.885,
        f"Standard deviations from a fixed pre-COVID baseline; quarterly. "
        f"CCUI {quarter_label(ccui['date'].min())}-{quarter_label(ccui['date'].max())}, "
        f"CIUI v2 {quarter_label(ciui['date'].min())}-{quarter_label(ciui['date'].max())}",
        fontsize=13, color=COL_MUTED, ha="left", va="center",
    )

    legend = fig.legend(loc="lower center", ncol=2, frameon=False, bbox_to_anchor=(0.5, 0.02),
                        prop={"weight": "bold", "size": 13}, handlelength=2.2)
    for handle in legend.legend_handles:
        handle.set_linewidth(4)
    for text in legend.get_texts():
        text.set_color(COL_TEXT)

    OUT_FILE.parent.mkdir(parents=True, exist_ok=True)
    fig.savefig(OUT_FILE, dpi=320, facecolor="white")
    print(f"[plot] saved: {OUT_FILE}")

    if "--no-show" in sys.argv:
        return
    if matplotlib.get_backend().lower() == "agg":
        print("[plot] no interactive backend available; skipping window (see README note).")
        return
    print("[plot] window open - resize it, then close it to finish.")
    plt.show()


if __name__ == "__main__":
    main()
