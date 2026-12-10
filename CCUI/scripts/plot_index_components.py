"""
How the components build up each index (same visual identity as the
CCUI-vs-CIUI annotated plots).

  1. CCUI household risk: weighted contributions of job loss, job finding and
     inflation uncertainty. Real-time fixed-baseline z-scores (2014Q4-2019Q4),
     divided by the baseline SD of the weighted sum, so the stacked bars add up
     exactly to the household-risk z-score that enters the CCUI.
  2. CIUI: contributions of EPU and WUICAN (50/50). The weighted z-scores are
     divided by the composite's reference SD, so the bars add up exactly to the
     published CIUI z-score (2004Q1-2019Q4 reference).

Outputs:
  CCUI/output/figures/ccui_household_risk_contributions.png
  CCUI/output/figures/ciui_epu_wui_contributions.png

Run from the repo root:  python CCUI/scripts/plot_index_components.py
"""
import sys
from pathlib import Path

import matplotlib

matplotlib.use("Agg")
import matplotlib.dates as mdates
import matplotlib.pyplot as plt
import numpy as np
import pandas as pd

sys.path.insert(0, str(Path(__file__).resolve().parent))
from build_ccuiv2 import HOUSEHOLD_RISK_WEIGHTS, load_epu  # noqa: E402
from build_ccui_adjusted import BASE_END, BASE_START, build_realtime_ccui  # noqa: E402
from data_cleaning import clean_data, extract_aggregate_variables  # noqa: E402
from data_import import load_data  # noqa: E402

CIUI_FILE = Path("CIUC_Final/data/processed/CIUI_FOR_TEAM.csv")
FIG_DIR = Path("CCUI/output/figures")

# Each index keeps its colour family from the annotated plots:
# maroon tones for the CCUI, amber tones for the CIUI.
COL_MAROON = "#851930"
COL_ROSE = "#D68A9B"
COL_SLATE = "#7C8CA3"
COL_AMBER_DARK = "#B45309"
COL_AMBER_LIGHT = "#F2B968"
COL_SHADING = "#EDF4F9"
COL_AXIS = "#223E59"
COL_TEXT = "#1B365D"
COL_MUTED = "#64748B"
COL_TITLE = "#0B2545"

BAR_WIDTH_DAYS = 70


def qend(dates) -> pd.DatetimeIndex:
    """Source files label quarters by their first day; plot at the quarter end."""
    return pd.DatetimeIndex(pd.to_datetime(dates)) + pd.offsets.QuarterEnd(0)


def stacked_bars(ax, x, parts: list[tuple[str, np.ndarray, str]]) -> None:
    """Stack positive parts upward and negative parts downward from zero."""
    pos = np.zeros(len(x))
    neg = np.zeros(len(x))
    for label, vals, color in parts:
        vals = np.asarray(vals, dtype=float)
        bottom = np.where(vals >= 0, pos, neg)
        ax.bar(x, vals, bottom=bottom, width=BAR_WIDTH_DAYS, color=color, label=label,
               linewidth=0, zorder=3)
        pos = pos + np.where(vals >= 0, vals, 0)
        neg = neg + np.where(vals < 0, vals, 0)


def style_axes(ax, ymin: float, ymax: float, step: float = 1.0) -> None:
    ax.set_xlim(pd.Timestamp("2014-10-01"), pd.Timestamp("2026-12-01"))
    ax.set_ylim(ymin, ymax)
    ax.set_xticks(pd.date_range("2015-01-01", "2026-01-01", freq="YS"))
    ax.xaxis.set_major_formatter(mdates.DateFormatter("%Y"))
    ax.set_yticks(np.arange(np.ceil(ymin / step) * step, ymax + 1e-9, step))
    ax.tick_params(axis="both", length=7, width=1.6, color=COL_AXIS, labelsize=13,
                   labelcolor=COL_TEXT, pad=6)
    for tick in ax.get_xticklabels() + ax.get_yticklabels():
        tick.set_fontweight("bold")
    ax.set_ylabel("Standard deviations from baseline", fontsize=13, fontweight="bold",
                  color=COL_TEXT, labelpad=10)
    for name in ("top", "right"):
        ax.spines[name].set_visible(False)
    for name in ("left", "bottom"):
        ax.spines[name].set_color(COL_AXIS)
        ax.spines[name].set_linewidth(2.2)


def finish(fig, ax, title: str, subtitle: str, legend_handles, out: Path, ymin: float, ymax: float) -> None:
    covid_start = pd.Timestamp("2020-01-01") + pd.offsets.QuarterEnd(0)
    covid_end = pd.Timestamp("2022-01-01") + pd.offsets.QuarterEnd(0)
    ax.axvspan(covid_start, covid_end, color=COL_SHADING, alpha=0.85, lw=0, zorder=0)
    ax.text(covid_start + pd.Timedelta(days=25), ymin + 0.955 * (ymax - ymin), "COVID-19",
            ha="left", va="center", color=COL_TEXT, fontweight="bold", fontsize=13, zorder=6)
    ax.axhline(0, color=COL_AXIS, lw=2.2, zorder=4)

    x0 = ax.get_position().x0
    fig.text(x0, 0.945, title, fontsize=22, fontweight="bold", color=COL_TITLE, ha="left", va="center")
    fig.text(x0, 0.885, subtitle, fontsize=12.5, color=COL_MUTED, ha="left", va="center")

    labels = [h.get_label() for h in legend_handles]
    legend = ax.legend(legend_handles, labels, loc="upper left", ncol=1, frameon=False,
                       bbox_to_anchor=(0.005, 0.99), prop={"weight": "bold", "size": 12},
                       handlelength=1.8, labelspacing=0.7)
    for text in legend.get_texts():
        text.set_color(COL_TEXT)

    out.parent.mkdir(parents=True, exist_ok=True)
    fig.savefig(out, dpi=320, facecolor="white")
    plt.close(fig)
    print(f"[plot] saved: {out}")


def plot_household_risk() -> None:
    raw = load_data()
    cleaned = clean_data(extract_aggregate_variables(raw))
    df = build_realtime_ccui(cleaned, load_epu(), mode="fixed").set_index("date")

    base = df.loc[BASE_START:BASE_END, "household_risk_raw"]
    sd = base.std(ddof=1)
    total = df["household_risk_raw"] / sd
    assert np.allclose(total, df["household_risk_z"], equal_nan=True)

    labels = {
        "lose_job_z": ("Job loss (weight +0.4)", COL_MAROON),
        "find_job_z": ("Job finding, inverted (weight \u22120.4)", COL_ROSE),
        "infl_uncertainty_z": ("Inflation uncertainty (weight +0.2)", COL_SLATE),
    }
    x = qend(df.index)
    parts = [(labels[c][0], (w * df[c] / sd).to_numpy(), labels[c][1])
             for c, w in HOUSEHOLD_RISK_WEIGHTS.items()]

    ymin, ymax = -3.0, 8.0
    fig, ax = plt.subplots(figsize=(12, 6.5))
    fig.subplots_adjust(left=0.07, right=0.975, top=0.80, bottom=0.10)
    stacked_bars(ax, x, parts)
    ax.plot(x, total, color=COL_TITLE, lw=2.6, zorder=5, label="Total household risk")
    style_axes(ax, ymin, ymax)
    handles = [plt.Rectangle((0, 0), 1, 1, color=c, label=l) for l, _, c in parts]
    handles.append(plt.Line2D([0], [0], color=COL_TITLE, lw=3, label="Total household risk"))
    finish(fig, ax, "What Drives Household Risk",
           "Contribution of each component, in standard deviations from pre-COVID norms; quarterly",
           handles, FIG_DIR / "ccui_household_risk_contributions.png", ymin, ymax)
    print(f"        total range {total.min():.1f} to {total.max():.1f}; baseline SD of weighted sum {sd:.3f}")


def plot_ciui_components() -> None:
    v = pd.read_csv(CIUI_FILE)
    v["date"] = pd.to_datetime(v["period_start"])
    v = v.set_index("date").loc["2014-10-01":].dropna(subset=["ciui_z"])

    scale = (v["ciui_z"] / (v["ciui_epu_weighted_z"] + v["ciui_wui_weighted_z"])).median()
    epu = v["ciui_epu_weighted_z"] * scale
    wui = v["ciui_wui_weighted_z"] * scale
    assert np.allclose(epu + wui, v["ciui_z"])

    x = qend(v.index)
    parts = [("EPU: policy uncertainty (weight 50%)", epu.to_numpy(), COL_AMBER_DARK),
             ("WUICAN: world uncertainty (weight 50%)", wui.to_numpy(), COL_AMBER_LIGHT)]
    ymin, ymax = -2.0, 9.0
    fig, ax = plt.subplots(figsize=(12, 6.5))
    fig.subplots_adjust(left=0.07, right=0.975, top=0.80, bottom=0.10)
    stacked_bars(ax, x, parts)
    ax.plot(x, v["ciui_z"], color=COL_TITLE, lw=2.6, zorder=5)
    style_axes(ax, ymin, ymax)
    handles = [plt.Rectangle((0, 0), 1, 1, color=c, label=l) for l, _, c in parts]
    handles.append(plt.Line2D([0], [0], color=COL_TITLE, lw=3, label="Total business uncertainty"))
    finish(fig, ax, "What Drives Business Uncertainty",
           "Contribution of each component, in standard deviations from pre-COVID norms; quarterly",
           handles, FIG_DIR / "ciui_epu_wui_contributions.png", ymin, ymax)
    print(f"        total range {v['ciui_z'].min():.1f} to {v['ciui_z'].max():.1f}; scale {scale:.3f}")


if __name__ == "__main__":
    plot_household_risk()
    plot_ciui_components()
