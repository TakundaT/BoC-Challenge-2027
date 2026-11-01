"""Tests for the real-time (fixed-baseline) CIUI v2: build_ciui_realtime.py."""
import sys
from pathlib import Path

import numpy as np
import pandas as pd
import pytest

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "scripts"))

import build_ciui as full_sample  # noqa: E402
import build_ciui_realtime as rt  # noqa: E402
from data_cleaning import clean_data, extract_aggregate_variables  # noqa: E402
from data_import import load_data  # noqa: E402

ROOT = Path(__file__).resolve().parents[2]


def make_survey(n=42, start="2016-04-01", seed=0):
    rng = np.random.default_rng(seed)
    return pd.DataFrame(
        {
            "date": pd.date_range(start, periods=n, freq="QS"),
            "INVESTMACHEQUIPHIGHER": rng.uniform(20, 50, n),
            "INVESTMACHEQUIPLOWER": rng.uniform(10, 40, n),
            "BOS_INVESTMENT_MAGNITUDE": rng.uniform(-10, 30, n),
            "INVESTMACHEQUIP": rng.uniform(-10, 20, n),
            "BELOW1": rng.uniform(2, 12, n),
            "ABOVE3": rng.uniform(10, 40, n),
        }
    )


def make_epu(survey, seed=1):
    rng = np.random.default_rng(seed)
    return pd.DataFrame(
        {"date": survey["date"], "epu_index": rng.uniform(80, 400, len(survey))}
    )


@pytest.fixture
def built():
    survey = make_survey()
    return survey, make_epu(survey), rt.build_ciui_realtime(survey, make_epu(survey))


@pytest.fixture(scope="module")
def real_result():
    """Real-time CIUI built from the repo's real BOS and EPU files."""
    raw = load_data(file_name=str(full_sample.BOS_FILE))
    cleaned = clean_data(extract_aggregate_variables(raw))
    return rt.build_ciui_realtime(cleaned, full_sample.load_epu()).set_index("date")


# --- A1: baseline standardization ----------------------------------------------
def test_baseline_components_are_standardized(built):
    _, _, out = built
    base = out.set_index("date").loc[rt.BASE_START:rt.BASE_END]
    for col in ("invest_disagreement_z", "investment_optimism_z",
                "inflation_uncertainty_proxy_z", "business_risk_z", "epu_z"):
        assert base[col].mean() == pytest.approx(0, abs=1e-10), col
        assert base[col].std(ddof=1) == pytest.approx(1, abs=1e-10), col
    assert base["ciui_raw"].mean() == pytest.approx(0, abs=1e-10)
    # Blend of two imperfectly correlated z-scores: SD is at most 1.
    assert base["ciui_raw"].std(ddof=1) <= 1 + 1e-9


def test_real_data_blend_sd_is_below_one(real_result):
    sd = real_result.loc[rt.BASE_START:rt.BASE_END, "ciui_raw"].std(ddof=1)
    assert 0.4 < sd < 1.0


# --- A2: no look-ahead -----------------------------------------------------------
def test_real_time_values_do_not_change_when_later_data_arrive():
    survey = make_survey(n=42)
    epu = make_epu(survey)
    full = rt.build_ciui_realtime(survey, epu).set_index("date")

    cutoff = survey["date"].iloc[30]
    early = rt.build_ciui_realtime(survey[survey["date"] <= cutoff],
                                   epu[epu["date"] <= cutoff]).set_index("date")
    pd.testing.assert_frame_equal(early, full.loc[early.index], check_exact=False, rtol=1e-12)


def test_changing_a_post_baseline_value_leaves_earlier_quarters_unchanged():
    survey = make_survey()
    epu = make_epu(survey)
    base = rt.build_ciui_realtime(survey, epu).set_index("date")

    survey2, epu2 = survey.copy(), epu.copy()
    survey2.loc[35, "ABOVE3"] += 50
    epu2.loc[35, "epu_index"] *= 3
    changed = rt.build_ciui_realtime(survey2, epu2).set_index("date")

    t = survey.loc[35, "date"]
    pd.testing.assert_frame_equal(base.loc[:t - pd.offsets.QuarterBegin(1, startingMonth=1)],
                                  changed.loc[:t - pd.offsets.QuarterBegin(1, startingMonth=1)])
    assert not np.isclose(base.loc[t, "ciui_raw"], changed.loc[t, "ciui_raw"])


def test_full_sample_version_does_look_ahead():
    """Control: the original full-sample build_ciui IS revised by later data."""
    survey = make_survey()
    epu = make_epu(survey)
    cutoff = survey["date"].iloc[30]
    early = full_sample.build_ciui(survey[survey["date"] <= cutoff],
                                   epu[epu["date"] <= cutoff]).set_index("date")
    full = full_sample.build_ciui(survey, epu).set_index("date")
    assert not np.allclose(early["ciui_raw"], full.loc[early.index, "ciui_raw"])


# --- A3: formulas ---------------------------------------------------------------
def test_composite_formula_and_index_scale(built):
    _, _, out = built
    np.testing.assert_allclose(out["ciui_raw"], 0.5 * out["business_risk_z"] + 0.5 * out["epu_z"])
    np.testing.assert_allclose(out["ciui"], 100 + 10 * out["ciui_raw"])
    expected_raw = (0.4 * out["invest_disagreement_z"] - 0.4 * out["investment_optimism_z"]
                    + 0.2 * out["inflation_uncertainty_proxy_z"])
    np.testing.assert_allclose(out["business_risk_raw"], expected_raw)


def test_no_min_max_rescale(built):
    _, _, out = built
    assert not np.isclose(out["ciui"].min(), 0)
    assert not np.isclose(out["ciui"].max(), 100)


def test_baseline_period_has_enough_observations():
    survey = make_survey(n=1, start="2016-04-01")
    with pytest.raises(ValueError, match="too few observations"):
        rt.build_ciui_realtime(survey, make_epu(survey))


# --- A4: completeness and alignment (real files) ---------------------------------
def test_real_data_quarters_are_contiguous_and_unique(real_result):
    idx = real_result.index
    assert idx.is_unique and idx.is_monotonic_increasing
    assert (idx.day == 1).all() and idx.month.isin([1, 4, 7, 10]).all()
    expected = pd.date_range(idx[0], idx[-1], freq="QS")
    assert list(idx) == list(expected)


def test_real_data_starts_when_all_inputs_exist_and_has_no_missing(real_result):
    assert real_result.index[0] == pd.Timestamp("2016-04-01")
    cols = ["business_risk_z", "epu_z", "ciui_raw", "ciui"]
    assert real_result[cols].notna().all().all()
    assert np.isfinite(real_result[cols].to_numpy()).all()


def test_every_bos_quarter_has_an_epu_match(real_result):
    assert real_result["epu_index"].notna().all()
    epu = full_sample.load_epu().set_index("date")["epu_index"]
    np.testing.assert_allclose(real_result["epu_index"], epu.loc[real_result.index])


def test_epu_file_is_complete_quarters_only():
    epu = pd.read_csv(ROOT / "CCUI/data/raw/epu_index.csv", parse_dates=["date"])
    assert (epu["date"].dt.day == 1).all() and epu["date"].dt.month.isin([1, 4, 7, 10]).all()
    assert epu["date"].is_unique
    assert (epu["epu_index"] > 0).all()


# --- A5: missing inputs ----------------------------------------------------------
def test_blank_input_drops_quarter_and_reports_it(capsys):
    survey = make_survey()
    survey.loc[40, "BELOW1"] = np.nan
    out = rt.build_ciui_realtime(survey, make_epu(survey))
    assert survey.loc[40, "date"] not in set(out["date"])
    assert len(out) == len(survey) - 1
    assert out["ciui_raw"].notna().all()
    assert "dropped quarters" in capsys.readouterr().out


def test_missing_columns_error_is_clear():
    survey = make_survey().drop(columns=["BELOW1"])
    with pytest.raises(ValueError, match="Missing required BOS columns.*BELOW1"):
        rt.build_ciui_realtime(survey, make_epu(survey))


# --- A6: consistency with the CCUI -----------------------------------------------
def test_ciui_and_ccui_use_the_same_epu_file():
    import build_ccui_adjusted as ccui_adj

    assert ccui_adj.load_epu is full_sample.load_epu or \
        ccui_adj.load_epu().equals(full_sample.load_epu())


def test_epu_z_matches_a_standardization_of_the_shared_epu_series(real_result):
    """Same EPU input: once CIUI epu_z is un-standardized it equals log(EPU) exactly (affine)."""
    log_epu = np.log(real_result["epu_index"])
    r = np.corrcoef(log_epu, real_result["epu_z"])[0, 1]
    assert r == pytest.approx(1.0, abs=1e-12)


def test_saved_ccui_and_ciui_epu_agree_on_overlap_up_to_baseline():
    ccui = pd.read_csv(ROOT / "CCUI/data/processed/ccui_realtime_fixedbase.csv",
                       parse_dates=["date"]).set_index("date")
    ciui = pd.read_csv(ROOT / "CCUI/data/processed/ciui_realtime_fixedbase.csv",
                       parse_dates=["date"]).set_index("date")
    common = ccui.index.intersection(ciui.index)
    assert len(common) >= 40
    # Different baselines (2014Q4-2019Q4 vs 2016Q2-2019Q4) -> an affine map, so correlation is 1.
    assert np.corrcoef(ccui.loc[common, "epu_z"], ciui.loc[common, "epu_z"])[0, 1] \
        == pytest.approx(1.0, abs=1e-9)


# --- A7: golden values -----------------------------------------------------------
@pytest.mark.parametrize(
    "quarter, ciui_raw, business_risk_z, epu_z",
    [
        ("2020-04-01", 6.6167, 10.3019, 2.9315),
        ("2025-04-01", 5.3987, 4.1933, 6.6041),
        ("2026-07-01", 5.4796, 6.3798, 4.5795),
    ],
)
def test_golden_values(real_result, quarter, ciui_raw, business_risk_z, epu_z):
    row = real_result.loc[quarter]
    assert row["ciui_raw"] == pytest.approx(ciui_raw, abs=1e-3)
    assert row["business_risk_z"] == pytest.approx(business_risk_z, abs=1e-3)
    assert row["epu_z"] == pytest.approx(epu_z, abs=1e-3)
    assert row["ciui"] == pytest.approx(100 + 10 * ciui_raw, abs=1e-2)


def test_saved_output_matches_a_fresh_build(real_result, tmp_path, monkeypatch):
    monkeypatch.setattr(rt, "PROCESSED_DIR", tmp_path)
    path = rt.save_outputs(real_result.reset_index())
    fresh = pd.read_csv(path, parse_dates=["date"]).set_index("date")
    saved = pd.read_csv(ROOT / "CCUI/data/processed/ciui_realtime_fixedbase.csv",
                        parse_dates=["date"]).set_index("date")
    pd.testing.assert_frame_equal(fresh, saved, check_exact=False, rtol=1e-9)
    assert list(fresh.columns) == ["business_risk_raw", "business_risk_z", "epu_z",
                                   "ciui_raw", "ciui"]
