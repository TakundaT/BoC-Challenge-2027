"""
Evaluate whether household-risk CCUI v2 helps forecast real consumption growth.

Part 1 (in-sample): predictive regressions  y_{t+h} = a + b1*y_t + b2*y_{t-1} + g*CCUI_t
Part 2 (out-of-sample): expanding-window forecasts, baseline AR(LAGS) vs AR + CCUI

Design notes
- Target: real q/q annualized consumption growth in quarter t+h (single quarter, not cumulative).
- The CCUI is lagged one quarter as an approximation to publication timing.
- Forecast regressions use targets dated no later than their forecast origin.
- Fixed-base forecasts start after the 2014Q4-2019Q4 calibration period.
- The full-sample v2 index is descriptive only: its standardization uses future data.
- This is a current-vintage, pseudo-out-of-sample exercise, not a reconstruction
  of historical data releases or revisions.
- All models are scored on the SAME forecast dates so RMSEs are comparable.
- Ex-COVID: drops any row whose lags, origin or target quarter touch the COVID window,
  from both estimation and evaluation.
"""
from pathlib import Path

import matplotlib
import matplotlib.pyplot as plt
import numpy as np
import pandas as pd
import statsmodels.api as sm

plt.rcParams.update({
    "font.size": 14,
    "axes.titlesize": 18,
    "axes.labelsize": 15,
    "xtick.labelsize": 13,
    "ytick.labelsize": 13,
    "legend.fontsize": 13,
    "figure.titlesize": 20,
})

from build_ccui_adjusted import BASE_END
from visualize_ccui import COVID, load_consumption

RAW_DIR = Path("CCUI/data/raw")
PROCESSED_DIR = Path("CCUI/data/processed")
FIG_DIR = Path("CCUI/output/figures")
TABLE_DIR = Path("CCUI/output/tables")

ORIG_FILE = PROCESSED_DIR / "ccui_index.csv"
EXPANDING_FILE = PROCESSED_DIR / "ccui_realtime_expanding.csv"
FIXED_FILE = PROCESSED_DIR / "ccui_realtime_fixedbase.csv"
CONS_FILE = RAW_DIR / "HouseholdConsumptionStatsCan.csv"
FIRST_FORECAST = pd.Timestamp(BASE_END) + pd.offsets.QuarterBegin(startingMonth=1)

HORIZONS = [1, 2, 4]
LAGS = 2            # lags of consumption growth in the baseline AR
CCUI_LAG = 1        # assumed publication lag of the CCUI in quarters
MIN_TRAIN = 10      # minimum training observations for a forecast

CCUI_COLS = {
    "full_sample_v2": "ccui_full_sample_v2",
    "expanding": "ccui_expanding",
    "fixed": "ccui_fixed",
}
FORECAST_COLS = {name: CCUI_COLS[name] for name in ("expanding", "fixed")}
LAG_COLS = [f"growth_lag_{i}" for i in range(1, LAGS + 1)]


# --- Data ---------------------------------------------------------------------
def load_data() -> pd.DataFrame:
    def read(path, new_name):
        data = pd.read_csv(path, parse_dates=["date"])
        required = {"date", "ccui", "household_risk_z"}
        missing = required - set(data.columns)
        if missing:
            raise ValueError(f"{path} is not a household-risk v2 series; missing columns: {sorted(missing)}")
        return data[["date", "ccui"]].rename(columns={"ccui": new_name})

    orig = read(ORIG_FILE, CCUI_COLS["full_sample_v2"])
    exp = read(EXPANDING_FILE, CCUI_COLS["expanding"])
    fix = read(FIXED_FILE, CCUI_COLS["fixed"])
    cons = load_consumption(CONS_FILE)
    if cons["date"].duplicated().any() or not cons["date"].is_monotonic_increasing:
        raise ValueError("Consumption data must have unique, increasing quarterly dates")
    expected_dates = pd.date_range(cons["date"].min(), cons["date"].max(), freq="QS")
    if not pd.DatetimeIndex(cons["date"]).equals(expected_dates):
        raise ValueError("Consumption data must contain every quarter for lag and horizon calculations")
    cons["growth_qoq_ann"] = ((cons["consumption"] / cons["consumption"].shift(1)) ** 4 - 1) * 100

    df = (cons.merge(orig, on="date", how="left", validate="one_to_one")
              .merge(exp, on="date", how="left", validate="one_to_one")
              .merge(fix, on="date", how="left", validate="one_to_one")
              .sort_values("date").reset_index(drop=True))

    start = df.loc[df[CCUI_COLS["full_sample_v2"]].notna(), "date"].min()
    if pd.isna(start):
        raise ValueError("No household-risk v2 index observations overlap consumption data")

    # Lags of the target, forward targets
    for i in range(1, LAGS + 1):
        df[f"growth_lag_{i}"] = df["growth_qoq_ann"].shift(i)
    for h in HORIZONS:
        df[f"y_fwd_{h}"] = df["growth_qoq_ann"].shift(-h)

    # CCUI as known at time t (publication lag)
    for col in CCUI_COLS.values():
        df[col] = df[col].shift(CCUI_LAG)

    # COVID exclusion flags: any quarter in [t-LAGS-1, t+h] inside the COVID window
    flag = df["date"].between(*COVID).astype(float)
    for h in HORIZONS:
        df[f"covid_{h}"] = flag.shift(-h).rolling(LAGS + h + 2, min_periods=1).max().fillna(0)

    # Same window for every model (consumption history before the CCUI starts is used only for lags)
    return df[df["date"] >= start].reset_index(drop=True)


# --- Part 1: in-sample predictive regressions ---------------------------------
def in_sample(df: pd.DataFrame, h: int, ccui_col: str, exclude_covid: bool) -> dict | None:
    y = f"y_fwd_{h}"
    d = df.dropna(subset=LAG_COLS + [ccui_col, y])
    if exclude_covid:
        d = d[d[f"covid_{h}"] == 0]
    if len(d) < MIN_TRAIN:
        return None
    maxlags = max(h, 1)
    full = sm.OLS(d[y], sm.add_constant(d[LAG_COLS + [ccui_col]])).fit(
        cov_type="HAC", cov_kwds={"maxlags": maxlags})
    base = sm.OLS(d[y], sm.add_constant(d[LAG_COLS])).fit()
    return {
        "h": h, "ccui": ccui_col.replace("ccui_", ""), "n": int(full.nobs),
        "coef": full.params[ccui_col], "t": full.tvalues[ccui_col], "p": full.pvalues[ccui_col],
        "R2": full.rsquared, "R2_base": base.rsquared,
    }


# --- Part 2: out-of-sample forecasts ------------------------------------------
def rolling_forecast(df: pd.DataFrame, h: int, ccui_col: str | None = None,
                     exclude_covid: bool = False) -> pd.DataFrame:
    y = f"y_fwd_{h}"
    x_cols = LAG_COLS + ([ccui_col] if ccui_col else [])
    rows = []
    for t in range(len(df) - h):
        test = df.iloc[t]
        if test[x_cols].isna().any() or pd.isna(test[y]):
            continue
        if exclude_covid and test[f"covid_{h}"] > 0:
            continue

        end = t - h + 1                      # rows i <= t-h: their targets are known at t
        if end <= 0:
            continue
        train = df.iloc[:end].dropna(subset=x_cols + [y])
        if exclude_covid:
            train = train[train[f"covid_{h}"] == 0]
        if len(train) < MIN_TRAIN:
            continue

        model = sm.OLS(train[y], sm.add_constant(train[x_cols])).fit()
        x_t = np.r_[1.0, test[x_cols].to_numpy(dtype=float)]   # const first, same order as params
        rows.append({
            "date": test["date"],
            "target_date": test["date"] + pd.DateOffset(months=3 * h),
            "actual": test[y],
            "pred": float(x_t @ model.params.to_numpy()),
        })
    return pd.DataFrame(rows, columns=["date", "target_date", "actual", "pred"])


def rmse(f: pd.DataFrame) -> float:
    return float(np.sqrt(np.mean((f["actual"] - f["pred"]) ** 2)))


def mae(f: pd.DataFrame) -> float:
    return float(np.mean(np.abs(f["actual"] - f["pred"])))


def dm_pvalue(base: pd.DataFrame, alt: pd.DataFrame, h: int) -> float:
    """
    Diebold-Mariano-style test on squared-error differences (HAC). Positive mean = alt better.
    Caveat: the models are nested and the sample is tiny, so treat as indicative only.
    """
    d = ((base["actual"] - base["pred"]) ** 2 - (alt["actual"] - alt["pred"]) ** 2).to_numpy()
    if len(d) < 8:
        return float("nan")
    res = sm.OLS(d, np.ones(len(d))).fit(cov_type="HAC", cov_kwds={"maxlags": max(h - 1, 0)})
    return float(np.asarray(res.pvalues)[0])


def compare_models(df: pd.DataFrame, h: int, exclude_covid: bool):
    fc = {"baseline": rolling_forecast(df, h, None, exclude_covid)}
    for name, col in FORECAST_COLS.items():
        fc[name] = rolling_forecast(df, h, col, exclude_covid)

    # Score every model on the same dates
    common = set.intersection(*[set(f["date"]) for f in fc.values()])
    common = {date for date in common if date >= FIRST_FORECAST}
    if not common:
        return None, fc
    fc = {n: f[f["date"].isin(common)].sort_values("date").reset_index(drop=True) for n, f in fc.items()}

    base_rmse = rmse(fc["baseline"])
    rows = []
    for name, f in fc.items():
        rows.append({
            "h": h, "model": name, "n_fcst": len(f),
            "rmse": rmse(f), "mae": mae(f),
            "rmse_vs_base_%": 100 * (base_rmse - rmse(f)) / base_rmse,
            "DM_p": np.nan if name == "baseline" else dm_pvalue(fc["baseline"], f, h),
        })
    return pd.DataFrame(rows), fc


def plot_forecasts(fc: dict, h: int, tag: str) -> None:
    fig, ax = plt.subplots(figsize=(12, 6))
    base = fc["baseline"]
    ax.plot(base["target_date"], base["actual"], color="black", lw=2.5, label="actual")
    for name, f in fc.items():
        ax.plot(f["target_date"], f["pred"], lw=1.6, ls="--" if name != "baseline" else "-", label=name)
    ax.axhline(0, color="grey", lw=0.8)
    ax.set_title(f"CCUI v2: {h}-quarter-ahead consumption forecasts ({tag})")
    ax.set_ylabel("q/q annualized growth (%)")
    ax.set_xlabel("Target quarter")
    ax.legend(fontsize=13)
    ax.grid(True, alpha=0.3)
    plt.tight_layout()
    FIG_DIR.mkdir(parents=True, exist_ok=True)
    path = FIG_DIR / f"ccui_v2_consumption_forecast_h{h}_{tag.replace(' ', '_').replace('-', '')}.png"
    plt.savefig(path, dpi=200, bbox_inches="tight")
    plt.close(fig)
    print(f"  plot saved: {path}")


# --- Main ---------------------------------------------------------------------
if __name__ == "__main__":
    matplotlib.use("Agg")
    pd.set_option("display.width", 160)

    df = load_data()
    print(f"Sample: {df['date'].min().date()} to {df['date'].max().date()}  ({len(df)} quarters)")
    print(f"Assumed CCUI lag: {CCUI_LAG} quarter(s); baseline AR({LAGS}); min train obs: {MIN_TRAIN}")
    print(f"Forecast origins start no earlier than {FIRST_FORECAST.date()}, after fixed-baseline calibration.")
    print("Current-vintage pseudo-out-of-sample analysis; not a historical release-aware backtest.")
    print("The full-sample v2 index is included in descriptive regressions only.")

    all_in, all_out = [], []
    for tag, excl in [("Full sample", False), ("Ex-COVID", True)]:
        print("\n" + "=" * 90)
        print(tag.upper())
        print("=" * 90)

        # Part 1
        rows = [r for h in HORIZONS for col in CCUI_COLS.values()
                if (r := in_sample(df, h, col, excl)) is not None]
        ins = pd.DataFrame(rows)
        ins.insert(0, "sample", tag)
        all_in.append(ins)
        print("\n[1] In-sample predictive regressions (HAC SEs). 'coef' = effect of a 1-point CCUI rise on growth at t+h")
        print(ins.drop(columns="sample").round(3).to_string(index=False) if not ins.empty else "  (not enough data)")

        # Part 2
        print("\n[2] Out-of-sample forecast comparison (same dates for all models; rmse_vs_base_% > 0 = better than baseline)")
        for h in HORIZONS:
            res, fc = compare_models(df, h, excl)
            if res is None:
                print(f"\n  h={h}: not enough overlapping forecasts; no comparison or plot produced")
                continue
            res.insert(0, "sample", tag)
            all_out.append(res)
            print(f"\n  Horizon {h} quarter(s) ahead")
            print(res.drop(columns=["sample", "h"]).round(3).to_string(index=False))
            plot_forecasts(fc, h, tag)

    TABLE_DIR.mkdir(parents=True, exist_ok=True)
    if all_in:
        pd.concat(all_in).to_csv(TABLE_DIR / "ccui_v2_consumption_insample.csv", index=False)
    if all_out:
        pd.concat(all_out).to_csv(TABLE_DIR / "ccui_v2_consumption_forecast.csv", index=False)
    print(f"\nResults saved to {TABLE_DIR}; plots saved to {FIG_DIR}.")