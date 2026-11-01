"""Tests for build_ciui_realtime_disagreement.py (price/wage-disagreement inflation input)."""
import sys
from pathlib import Path

import numpy as np
import pandas as pd
import pytest

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "scripts"))

import build_ciui_realtime as rt  # noqa: E402
import build_ciui_realtime_disagreement as dis  # noqa: E402
from data_import import load_data  # noqa: E402
from build_ciui import BOS_FILE, load_epu  # noqa: E402

ROOT = Path(__file__).resolve().parents[2]


def make_survey(n=42, start="2016-04-01", seed=0):
    rng = np.random.default_rng(seed)
    d = {"date": pd.date_range(start, periods=n, freq="QS"),
         "INVESTMACHEQUIPHIGHER": rng.uniform(20, 50, n),
         "INVESTMACHEQUIPLOWER": rng.uniform(10, 40, n),
         "BOS_INVESTMENT_MAGNITUDE": rng.uniform(-10, 30, n),
         "INVESTMACHEQUIP": rng.uniform(-10, 20, n)}
    for c in dis.PRICE_DISAGREEMENT_COLS:
        d[c] = rng.uniform(2, 30, n)
    return pd.DataFrame(d)


def make_epu(survey, seed=1):
    rng = np.random.default_rng(seed)
    return pd.DataFrame({"date": survey["date"], "epu_index": rng.uniform(80, 400, len(survey))})


def test_inflation_proxy_is_mean_of_three_disagreement_shares():
    s = make_survey()
    out = dis.build_ciui_realtime_disagreement(s, make_epu(s)).set_index("date")
    expected = ((s.INPUTSGREATER + s.INPUTSLESSER) + (s.OUTPUTSGREATER + s.OUTPUTSLESSER)
                + (s.COSTSHIGHER + s.COSTSLOWER)) / 3
    np.testing.assert_allclose(out["inflation_uncertainty_proxy"].to_numpy(), expected.to_numpy())


def test_baseline_mean_zero_and_index_scaling():
    s = make_survey()
    out = dis.build_ciui_realtime_disagreement(s, make_epu(s)).set_index("date")
    base = out.loc[dis.BASE_START:dis.BASE_END]
    assert base["inflation_uncertainty_proxy_z"].mean() == pytest.approx(0, abs=1e-9)
    assert base["inflation_uncertainty_proxy_z"].std(ddof=1) == pytest.approx(1)
    np.testing.assert_allclose(out["ciui"], 100 + 10 * out["ciui_raw"])


def test_no_look_ahead():
    s = make_survey()
    e = make_epu(s)
    full = dis.build_ciui_realtime_disagreement(s, e).set_index("date")
    cut = dis.build_ciui_realtime_disagreement(s.iloc[:-6], e.iloc[:-6]).set_index("date")
    pd.testing.assert_series_equal(full["ciui_raw"].loc[cut.index], cut["ciui_raw"])


def test_only_inflation_slot_differs_from_original():
    s = make_survey()
    rng = np.random.default_rng(5)
    s["BELOW1"], s["ABOVE3"] = rng.uniform(2, 12, len(s)), rng.uniform(10, 40, len(s))
    e = make_epu(s)
    new = dis.build_ciui_realtime_disagreement(s, e).set_index("date")
    old = rt.build_ciui_realtime(s, e).set_index("date")
    pd.testing.assert_series_equal(new["invest_disagreement_z"], old["invest_disagreement_z"])
    pd.testing.assert_series_equal(new["epu_z"], old["epu_z"])


def test_missing_columns_raise():
    s = make_survey().drop(columns=["COSTSLOWER"])
    with pytest.raises(ValueError, match="COSTSLOWER"):
        dis.build_ciui_realtime_disagreement(s, make_epu(s))


def test_blank_input_quarter_dropped():
    s = make_survey()
    s.loc[s.index[-1], "OUTPUTSLESSER"] = np.nan
    out = dis.build_ciui_realtime_disagreement(s, make_epu(s))
    assert len(out) == len(s) - 1


def test_real_data_golden_values():
    raw = load_data(file_name=str(BOS_FILE))
    out = dis.build_ciui_realtime_disagreement(raw, load_epu()).set_index("date")
    assert out["ciui_raw"].loc["2020-04-01"] == pytest.approx(6.1312, abs=1e-3)
    assert out["ciui_raw"].iloc[-1] == pytest.approx(3.2773, abs=1e-3)
    assert out["ciui_raw"].idxmax() == pd.Timestamp("2020-04-01")
