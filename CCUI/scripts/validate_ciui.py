"""
Validity analysis for the real-time CIUI v2 (counterpart of the descriptive
validation in CIUC_Final: lead/lag correlations, pseudo out-of-sample test,
sensitivity checks, cross-index comparison).

Everything here is DESCRIPTIVE and uses the current data vintage. None of it
feeds the index, and none of it shows causation or real-time forecast skill.

Sections (each saved to CCUI/output/tables/ciui_validation_<name>.csv):
  lead_lag        correlation of CIUI v2 at t with business investment growth at t+h
  pseudo_oos      investment(t+1) ~ investment(t) with vs without CIUI v2 (expanding OLS)
  input_variants  alternative / dropped BOS inputs and EPU-only / business-only
  decomposition   weighted contribution of each input in selected periods
  baseline        alternative baseline windows (incl. expanding and full sample)
  weights         alternative weights (business vs EPU, and inside business risk)
  cross_index     correlations with CCUI v2 and CIUI v1 on common samples

Run from the repo root:  python CCUI/scripts/validate_ciui.py
"""
import sys
from pathlib import Path

import matplotlib

matplotlib.use("Agg")
import matplotlib.pyplot as plt
import numpy as np
import pandas as pd

sys.path.insert(0, str(Path(__file__).resolve().parent))
from build_ciui import BOS_FILE, load_epu  # noqa: E402
from build_ciui_realtime import BASE_END, BASE_START  # noqa: E402
from data_cleaning import clean_data, extract_aggregate_variables  # noqa: E402
from data_import import load_data  # noqa: E402
from visualize_ccui import _qend  # noqa: E402

TABLE_DIR = Path("CCUI/output/tables")
FIG_DIR = Path("CCUI/output/figures")
INVEST_FILE = Path("CCUI/data/raw/business_investment_quarterly.csv")
CCUI_FILE = Path("CCUI/data/processed/ccui_realtime_fixedbase.csv")
CIUI_V1_FILE = Path("CIUC_Final/data/processed/CIUI_FOR_TEAM.csv")

INVEST_COL = "real_business_nr_tangible"
HORIZONS = [0, 1, 2, 4]
MIN_TRAIN = 12
EXPANDING_MIN_OBS = 8
EX_COVID = ("2020-01-01", "2021-10-01")  # quarter-start dates excluded in robustness rows

DISAG = ["INVESTMACHEQUIPHIGHER", "INVESTMACHEQUIPLOWER"]
INFL = ["BELOW1", "ABOVE3"]
DEFAULT_INNER = {"disagreement": 0.4, "optimism": -0.4, "inflation": 0.2}


# --- Data ---------------------------------------------------------------------
def load_inputs() -> tuple[pd.DataFrame, pd.DataFrame]:
    raw = load_data(file_name=str(BOS_FILE))
    bos = clean_data(extract_aggregate_variables(raw))
    bos["date"] = pd.to_datetime(bos["date"])
    bos = bos.set_index("date").sort_index()
    epu = load_epu().copy()
    epu["date"] = pd.to_datetime(epu["date"])
    return bos, epu.set_index("date")


def load_investment() -> pd.DataFrame:
    """Business non-residential tangible investment: level and q/q log growth (%)."""
    inv = pd.read_csv(INVEST_FILE)
    inv["date"] = pd.PeriodIndex(inv["period"], freq="Q").to_timestamp()
    inv = inv.set_index("date").sort_index()
    out = pd.DataFrame({"level": inv[INVEST_COL]})
    out["growth"] = 100 * np.log(out["level"]).diff()
    return out


# --- Flexible CIUI builder ----------------------------------------------------
def make_z(mode: str, start: str = BASE_START, end: str = BASE_END):
    """Return a z-score function: fixed window, expanding window, or full sample."""
    def z(s: pd.Series) -> pd.Series:
        s = pd.to_numeric(s, errors="coerce")
        if mode == "fixed":
            b = s.loc[start:end].dropna()
            return (s - b.mean()) / b.std(ddof=1)
        if mode == "expanding":
            e = s.expanding(min_periods=EXPANDING_MIN_OBS)
            return (s - e.mean()) / e.std(ddof=1)
        return (s - s.mean()) / s.std(ddof=1)
    return z


def build_variant(
    bos: pd.DataFrame,
    epu: pd.DataFrame,
    mode: str = "fixed",
    start: str = BASE_START,
    end: str = BASE_END,
    optimism_col: str = "BOS_INVESTMENT_MAGNITUDE",
    infl_cols: list[str] | None = None,
    inner: dict | None = None,
    w_business: float = 0.5,
) -> pd.DataFrame:
    infl_cols = INFL if infl_cols is None else infl_cols
    inner = DEFAULT_INNER if inner is None else inner
    z = make_z(mode, start, end)

    need = DISAG + infl_cols + [optimism_col]
    df = bos[need].dropna()
    parts = pd.DataFrame(index=df.index)
    parts["disagreement"] = z(df[DISAG].sum(axis=1))
    parts["optimism"] = z(df[optimism_col])
    parts["inflation"] = z(df[infl_cols].sum(axis=1))

    out = pd.DataFrame(index=df.index)
    for k in ("disagreement", "optimism", "inflation"):
        out[f"c_{k}"] = inner[k] * parts[k]
    out["business_risk_raw"] = out[["c_disagreement", "c_optimism", "c_inflation"]].sum(axis=1)
    out["business_risk_z"] = z(out["business_risk_raw"])
    out["epu_z"] = z(np.log(epu["epu_index"].reindex(df.index)))
    out["ciui_raw"] = w_business * out["business_risk_z"] + (1 - w_business) * out["epu_z"]
    return out


# --- Helpers ------------------------------------------------------------------
def window_mean(s: pd.Series, a: str, b: str | None = None) -> float:
    return float(s.loc[a:b].mean()) if len(s.loc[a:b]) else np.nan


def shape_stats(s: pd.Series) -> dict:
    s = s.dropna()
    return {
        "peak": s.max(),
        "peak_quarter": f"{s.idxmax().year}Q{s.idxmax().quarter}",
        "avg_2022_24": window_mean(s, "2022-01-01", "2024-10-01"),
        "avg_2025_on": window_mean(s, "2025-01-01"),
        "latest": s.iloc[-1],
    }


def corr_with_growth(x: pd.Series, growth: pd.Series, h: int, exclude=None) -> tuple[float, int]:
    y = growth.shift(-h)
    d = pd.concat([x, y], axis=1, keys=["x", "y"]).dropna()
    if exclude:
        d = d.drop(d.loc[exclude[0]:exclude[1]].index)
    if len(d) < 5:
        return np.nan, len(d)
    return float(d["x"].corr(d["y"])), len(d)


def spearman(a: pd.Series, b: pd.Series) -> float:
    d = pd.concat([a, b], axis=1).dropna()
    return float(d.iloc[:, 0].rank().corr(d.iloc[:, 1].rank()))


def save(df: pd.DataFrame, name: str) -> None:
    TABLE_DIR.mkdir(parents=True, exist_ok=True)
    df.to_csv(TABLE_DIR / f"ciui_validation_{name}.csv", index=False)


def show(title: str, df: pd.DataFrame) -> None:
    print(f"\n=== {title}")
    print(df.round(3).to_string(index=False))


# --- Sections -----------------------------------------------------------------
def lead_lag(ciui: pd.Series, growth: pd.Series) -> pd.DataFrame:
    rows = []
    for h in HORIZONS:
        for label, ex in (("all", None), ("ex_2020_2021", EX_COVID)):
            r, n = corr_with_growth(ciui, growth, h, ex)
            rows.append({"horizon_quarters": h, "sample": label, "n": n, "pearson_r": r})
    return pd.DataFrame(rows)


def ols_fit(X: np.ndarray, y: np.ndarray) -> np.ndarray:
    return np.linalg.lstsq(X, y, rcond=None)[0]


def pseudo_oos(ciui: pd.Series, growth: pd.Series) -> pd.DataFrame:
    """
    Forecast origin t: fit on pairs (s -> s+1) with s+1 <= t, predict growth(t+1).
    Evaluation starts after the fixed baseline ends (2019Q4); both models use the
    SAME training pairs so the comparison is like-for-like.
    """
    d = pd.DataFrame({"y_next": growth.shift(-1), "y": growth, "u": ciui}).dropna(
        subset=["y", "u"]
    )
    rows = []
    for t in d.index[d.index > pd.Timestamp(BASE_END)]:
        target = d.loc[t, "y_next"]
        if pd.isna(target):
            continue
        train = d[(d.index < t) & d["y_next"].notna()]
        if len(train) < MIN_TRAIN:
            continue
        yt = train["y_next"].to_numpy()
        Xb = np.column_stack([np.ones(len(train)), train["y"]])
        Xu = np.column_stack([Xb, train["u"]])
        fb = ols_fit(Xb, yt) @ np.array([1.0, d.loc[t, "y"]])
        fu = ols_fit(Xu, yt) @ np.array([1.0, d.loc[t, "y"], d.loc[t, "u"]])
        rows.append({"origin": t, "target": target, "benchmark": fb, "with_ciui": fu})
    if not rows:
        return pd.DataFrame(columns=["sample", "model", "n", "RMSE", "MAE"])
    bt = pd.DataFrame(rows)
    out = []
    for label, sel in (
        ("all", pd.Series(True, index=bt.index)),
        ("ex_2020_2021", ~bt["origin"].between("2019-10-01", "2021-07-01")),
    ):
        b = bt[sel]
        for name in ("benchmark", "with_ciui"):
            e = b["target"] - b[name]
            out.append({"sample": label, "model": name, "n": len(b),
                        "RMSE": float(np.sqrt((e ** 2).mean())), "MAE": float(e.abs().mean())})
    return pd.DataFrame(out)


def input_variants(bos, epu, growth, base: pd.Series) -> pd.DataFrame:
    variants = {
        "baseline": {},
        "INVESTMACHEQUIP instead of magnitude": {"optimism_col": "INVESTMACHEQUIP"},
        "ABOVE3 only (inflation tail)": {"infl_cols": ["ABOVE3"]},
        "drop investment dispersion": {"inner": {**DEFAULT_INNER, "disagreement": 0.0}},
        "drop investment magnitude": {"inner": {**DEFAULT_INNER, "optimism": 0.0}},
        "drop inflation tails": {"inner": {**DEFAULT_INNER, "inflation": 0.0}},
        "business risk only (EPU weight 0)": {"w_business": 1.0},
        "EPU only (business weight 0)": {"w_business": 0.0},
    }
    rows = []
    for name, kw in variants.items():
        s = build_variant(bos, epu, **kw)["ciui_raw"].reindex(base.index)
        r1, _ = corr_with_growth(s, growth, 1)
        rows.append({"variant": name, "n": len(s.dropna()),
                     "corr_with_baseline": s.corr(base), **shape_stats(s),
                     "corr_invest_growth_h1": r1})
    return pd.DataFrame(rows)


def decomposition(bos, epu) -> pd.DataFrame:
    """Average contribution of each input to ciui_raw (0.5 weight on both blocks)."""
    v = build_variant(bos, epu)
    sd_raw = v["business_risk_raw"].loc[BASE_START:BASE_END].std(ddof=1)
    scale = 0.5 / sd_raw
    contrib = pd.DataFrame({
        "investment_dispersion": v["c_disagreement"] * scale,
        "investment_magnitude": v["c_optimism"] * scale,
        "inflation_tails": v["c_inflation"] * scale,
        "epu": 0.5 * v["epu_z"],
    })
    contrib["ciui_raw"] = contrib.sum(axis=1)
    periods = {
        "2020Q2 (COVID peak)": ("2020-04-01", "2020-04-01"),
        "2022-2024": ("2022-01-01", "2024-10-01"),
        "2025Q1+": ("2025-01-01", None),
    }
    rows = []
    for label, (a, b) in periods.items():
        rows.append({"period": label, **contrib.loc[a:b].mean().to_dict()})
    return pd.DataFrame(rows)


def baseline_sensitivity(bos, epu, base: pd.Series) -> pd.DataFrame:
    specs = {
        "fixed 2016Q2-2019Q4 (used)": dict(mode="fixed"),
        "fixed 2016Q2-2018Q4": dict(mode="fixed", end="2018-10-01"),
        "fixed 2017Q1-2019Q4": dict(mode="fixed", start="2017-01-01"),
        "fixed 2016Q2-2019Q4 + 2020Q1": dict(mode="fixed", end="2020-01-01"),
        f"expanding (min {EXPANDING_MIN_OBS})": dict(mode="expanding"),
        "full sample": dict(mode="full"),
    }
    rows = []
    for name, kw in specs.items():
        s = build_variant(bos, epu, **kw)["ciui_raw"]
        rows.append({"baseline": name, "n_scored": int(s.notna().sum()),
                     "corr_with_used": s.corr(base), **shape_stats(s)})
    return pd.DataFrame(rows)


def weight_sensitivity(bos, epu, base: pd.Series) -> pd.DataFrame:
    specs = {
        "business 50 / EPU 50 (used)": {},
        "business 40 / EPU 60": {"w_business": 0.4},
        "business 60 / EPU 40": {"w_business": 0.6},
        "inner 0.3 / -0.3 / 0.4": {"inner": {"disagreement": 0.3, "optimism": -0.3, "inflation": 0.4}},
        "inner 0.5 / -0.5 / 0.0": {"inner": {"disagreement": 0.5, "optimism": -0.5, "inflation": 0.0}},
        "inner equal 1/3 each": {"inner": {"disagreement": 1 / 3, "optimism": -1 / 3, "inflation": 1 / 3}},
    }
    rows = []
    for name, kw in specs.items():
        s = build_variant(bos, epu, **kw)["ciui_raw"]
        mx = (s - base).abs().max()
        rows.append({"weights": name, "corr_with_used": s.corr(base),
                     "spearman_with_used": spearman(s, base),
                     "max_abs_gap": mx, **shape_stats(s)})
    return pd.DataFrame(rows)


def cross_index(ciui: pd.DataFrame) -> pd.DataFrame:
    ccui = pd.read_csv(CCUI_FILE, parse_dates=["date"]).set_index("date")
    ccui["ccui_z"] = (ccui["ccui"] - 100) / 10
    rows = []

    def add(label, a, b):
        d = pd.concat([a, b], axis=1).dropna()
        rows.append({"comparison": label, "n": len(d), "pearson_r": d.iloc[:, 0].corr(d.iloc[:, 1]),
                     "spearman_r": spearman(d.iloc[:, 0], d.iloc[:, 1])})

    add("CIUI v2 vs CCUI v2 (both contain EPU)", ciui["ciui_raw"], ccui["ccui_z"])
    add("business risk vs household risk (survey parts only, no shared EPU)",
        ciui["business_risk_z"], ccui["household_risk_z"])
    add("EPU z: CIUI v2 vs CCUI v2 (should be ~1; same EPU, different baselines)",
        ciui["epu_z"], ccui["epu_z"])
    if CIUI_V1_FILE.exists():
        v1 = pd.read_csv(CIUI_V1_FILE)
        v1["date"] = pd.PeriodIndex(v1["quarter"], freq="Q").to_timestamp()
        v1 = v1.set_index("date")
        add("CIUI v2 vs CIUI v1 (both contain EPU)", ciui["ciui_raw"], v1["ciui_z"])
        add("business risk vs CIUI v1 (no shared EPU in business risk)",
            ciui["business_risk_z"], v1["ciui_z"])
    return pd.DataFrame(rows)


# --- Figure -------------------------------------------------------------------
PLOT_COLORS = ["#DE7516", "#1f77b4", "#2ca02c", "#9467bd"]


def plot_sensitivity(bos, epu, base: pd.Series) -> Path:
    fig, ax = plt.subplots(2, 1, figsize=(12, 9), sharex=True)
    series = {
        "Used (fixed 2016Q2-2019Q4)": base,
        "INVESTMACHEQUIP input": build_variant(bos, epu, optimism_col="INVESTMACHEQUIP")["ciui_raw"],
        "ABOVE3 only": build_variant(bos, epu, infl_cols=["ABOVE3"])["ciui_raw"],
        "No inflation tails": build_variant(bos, epu, inner={**DEFAULT_INNER, "inflation": 0.0})["ciui_raw"],
    }
    base_windows = {
        "Used (fixed 2016Q2-2019Q4)": base,
        f"Expanding (min {EXPANDING_MIN_OBS})": build_variant(bos, epu, mode="expanding")["ciui_raw"],
        "Full-sample z": build_variant(bos, epu, mode="full")["ciui_raw"],
        "Fixed 2016Q2-2018Q4": build_variant(bos, epu, end="2018-10-01")["ciui_raw"],
    }
    for a, (title, group) in zip(ax, (("Input variants", series), ("Baseline variants", base_windows))):
        for i, (label, s) in enumerate(group.items()):
            s = s.reindex(base.index).dropna()
            a.plot(s.index + pd.offsets.QuarterEnd(0), s, lw=2.8 if i == 0 else 1.8,
                   color=PLOT_COLORS[i], label=label)
        a.axhline(0, color="#223E59", lw=1.4)
        a.set_title(title, loc="left", fontweight="bold")
        a.set_ylabel("Std. deviations")
        a.grid(alpha=0.2)
        a.legend(frameon=False, loc="upper left")
    fig.tight_layout()
    FIG_DIR.mkdir(parents=True, exist_ok=True)
    path = FIG_DIR / "ciui_v2_validation_sensitivity.png"
    fig.savefig(path, dpi=200)
    return path


def main() -> None:
    bos, epu = load_inputs()
    growth = load_investment()["growth"]
    base_df = build_variant(bos, epu)
    base = base_df["ciui_raw"]
    print(f"CIUI v2 sample: {base.index[0].date()} to {base.index[-1].date()} ({len(base)} quarters)")
    print(f"Investment growth available to {growth.dropna().index[-1].date()}")

    tables = {
        "lead_lag": lead_lag(base, growth),
        "pseudo_oos": pseudo_oos(base, growth),
        "input_variants": input_variants(bos, epu, growth, base),
        "decomposition": decomposition(bos, epu),
        "baseline": baseline_sensitivity(bos, epu, base),
        "weights": weight_sensitivity(bos, epu, base),
        "cross_index": cross_index(base_df),
    }
    titles = {
        "lead_lag": "Correlation of CIUI v2 (t) with business investment growth (t+h)",
        "pseudo_oos": "Pseudo out-of-sample: investment(t+1) benchmark vs with CIUI v2",
        "input_variants": "Input variants",
        "decomposition": "Contribution to ciui_raw by input (avg over period)",
        "baseline": "Baseline sensitivity",
        "weights": "Weight sensitivity",
        "cross_index": "Cross-index comparison",
    }
    for name, df in tables.items():
        save(df, name)
        show(titles[name], df)
    print(f"\nSaved tables to {TABLE_DIR}/ciui_validation_*.csv")
    print(f"Saved figure: {plot_sensitivity(bos, epu, base)}")
    print("\nReminder: descriptive, current-vintage results; not causal and not real-time forecasts.")


if __name__ == "__main__":
    main()
