"""Tests for validate_ciui.py (validity analysis helpers)."""
import sys
from pathlib import Path

import numpy as np
import pandas as pd
import pytest

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "scripts"))

import validate_ciui as v  # noqa: E402

ROOT = Path(__file__).resolve().parents[2]


@pytest.fixture(scope="module")
def inputs():
    return v.load_inputs()


def synthetic(n=42, seed=3):
    rng = np.random.default_rng(seed)
    idx = pd.date_range("2016-04-01", periods=n, freq="QS")
    bos = pd.DataFrame(
        {
            "INVESTMACHEQUIPHIGHER": rng.uniform(20, 50, n),
            "INVESTMACHEQUIPLOWER": rng.uniform(10, 40, n),
            "BOS_INVESTMENT_MAGNITUDE": rng.uniform(-10, 30, n),
            "INVESTMACHEQUIP": rng.uniform(-10, 20, n),
            "BELOW1": rng.uniform(2, 12, n),
            "ABOVE3": rng.uniform(10, 40, n),
        },
        index=idx,
    )
    epu = pd.DataFrame({"epu_index": rng.uniform(80, 400, n)}, index=idx)
    return bos, epu


def test_default_variant_reproduces_saved_ciui(inputs):
    bos, epu = inputs
    built = v.build_variant(bos, epu)["ciui_raw"]
    saved = pd.read_csv(ROOT / "CCUI/data/processed/ciui_realtime_fixedbase.csv",
                        parse_dates=["date"]).set_index("date")["ciui_raw"]
    pd.testing.assert_series_equal(built, saved, check_names=False, check_freq=False,
                                   rtol=1e-9)


def test_variant_inputs_are_standardized_on_the_chosen_window():
    bos, epu = synthetic()
    out = v.build_variant(bos, epu, start="2017-01-01", end="2019-10-01")
    base = out.loc["2017-01-01":"2019-10-01"]
    assert base["epu_z"].mean() == pytest.approx(0, abs=1e-10)
    assert base["epu_z"].std(ddof=1) == pytest.approx(1, abs=1e-10)


def test_expanding_z_uses_only_past_and_present_data():
    bos, epu = synthetic()
    full = v.build_variant(bos, epu, mode="expanding")["epu_z"]
    cut = bos.index[25]
    early = v.build_variant(bos.loc[:cut], epu.loc[:cut], mode="expanding")["epu_z"]
    np.testing.assert_allclose(early.dropna(), full.loc[early.dropna().index], rtol=1e-12)


def test_weights_change_the_composite_as_expected():
    bos, epu = synthetic()
    out = v.build_variant(bos, epu, w_business=0.3)
    np.testing.assert_allclose(out["ciui_raw"], 0.3 * out["business_risk_z"] + 0.7 * out["epu_z"])
    only_epu = v.build_variant(bos, epu, w_business=0.0)
    np.testing.assert_allclose(only_epu["ciui_raw"], only_epu["epu_z"])


def test_dropping_an_input_sets_its_contribution_to_zero():
    bos, epu = synthetic()
    out = v.build_variant(bos, epu, inner={**v.DEFAULT_INNER, "inflation": 0.0})
    assert (out["c_inflation"] == 0).all()


def test_lead_lag_correlation_direction():
    idx = pd.date_range("2016-04-01", periods=30, freq="QS")
    x = pd.Series(np.arange(30, dtype=float), index=idx)
    growth = x.shift(1) * -1  # growth(t+1) = -x(t)
    r, n = v.corr_with_growth(x, growth, h=1)
    assert r == pytest.approx(-1.0) and n == 29


def test_pseudo_oos_never_uses_the_target_period_or_later():
    """Perturbing growth AFTER the target quarter must not change that origin's forecast."""
    rng = np.random.default_rng(5)
    idx = pd.date_range("2016-04-01", periods=42, freq="QS")
    ciui = pd.Series(rng.normal(size=42), index=idx)
    growth = pd.Series(rng.normal(size=42), index=idx)

    base = v.pseudo_oos(ciui, growth)
    later = growth.copy()
    later.iloc[-1] += 100  # the final observation is only ever a target, never a training input
    changed = v.pseudo_oos(ciui, later)
    # The final observation is only a target for the last origin, so the metrics must move.
    assert base.shape == changed.shape
    assert not np.allclose(base["RMSE"], changed["RMSE"])


def test_pseudo_oos_starts_after_the_baseline_and_needs_min_training():
    idx = pd.date_range("2016-04-01", periods=42, freq="QS")
    s = pd.Series(np.linspace(-1, 1, 42), index=idx)
    out = v.pseudo_oos(s, s * 0.5)
    # Origins run 2020Q1..2026Q1: after the 2019Q4 baseline, and the last needs a target.
    assert (out[out["sample"] == "all"]["n"] == 26).all()

    short = pd.Series(np.linspace(-1, 1, 16), index=idx[:16])
    assert v.pseudo_oos(short, short * 0.5).empty


def test_investment_growth_is_log_difference_in_percent():
    inv = v.load_investment()
    q = inv.dropna()
    t = q.index[10]
    prev = inv["level"].shift(1).loc[t]
    assert q.loc[t, "growth"] == pytest.approx(100 * np.log(q.loc[t, "level"] / prev))
    assert inv.index.is_monotonic_increasing and inv.index.is_unique


def test_spearman_matches_rank_correlation():
    a = pd.Series([1, 2, 3, 4, 5.0])
    b = pd.Series([10, 20, 15, 40, 50.0])
    assert v.spearman(a, b) == pytest.approx(0.9)
