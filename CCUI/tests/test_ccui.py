import sys
import os
import subprocess
from pathlib import Path

import numpy as np
import pandas as pd
import pytest

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "scripts"))

from build_ccuiv2 import (  # noqa: E402
    CCUI_WEIGHTS,
    REQUIRED_RISK_COLS,
    build_ccui,
    build_csce_components,
    save_outputs,
)
from data_cleaning import extract_aggregate_variables  # noqa: E402


def make_survey(n=12, seed=0):
    rng = np.random.default_rng(seed)
    df = pd.DataFrame({"date": pd.date_range("2020-01-01", periods=n, freq="QS")})
    for c in REQUIRED_RISK_COLS:
        df[c] = rng.normal(size=n)
    return df


def test_extract_renames_and_keeps_existing_only():
    raw = pd.DataFrame({
        "date": pd.date_range("2020-01-01", periods=2, freq="QS"),
        "CES_C2_UNCERTAINTY_SHORT_TERM": [1, 2],
        "CES_C4A_LOSE_JOB_Y": [1, 2],
        "CES_C3_NEXT_12": [1, 2],
        "OTHER": [0, 0],
    })
    out = extract_aggregate_variables(raw)
    assert list(out.columns) == ["date", "inflation_uncertainty_short", "lose_job_y", "wage_growth_next_12"]


def test_household_risk_from_minimal_columns():
    out = build_csce_components(make_survey())
    for c in ["lose_job_avg", "find_job_avg", "lose_job_z", "find_job_z",
              "infl_uncertainty_z", "household_risk_raw", "household_risk_index"]:
        assert c in out.columns
    assert out["household_risk_index"].min() == 0
    assert out["household_risk_index"].max() == 100


def test_missing_columns_error_lists_them():
    df = make_survey().drop(columns=["find_job_p", "lose_job_s"])
    with pytest.raises(ValueError, match="find_job_p.*lose_job_s|lose_job_s.*find_job_p"):
        build_csce_components(df)


def test_higher_find_job_lowers_risk():
    df = make_survey()
    base = build_csce_components(df)["household_risk_raw"]
    df2 = df.copy()
    for c in ["find_job_y", "find_job_p", "find_job_s"]:
        df2.loc[0, c] += 0.5
    # shift in one row only: compare the row's own z-contribution
    shifted = build_csce_components(df2)
    assert shifted["find_job_z"].iloc[0] > build_csce_components(df)["find_job_z"].iloc[0]
    assert shifted["household_risk_raw"].iloc[0] < base.iloc[0]


def test_weights_and_output_columns(tmp_path, monkeypatch):
    import build_ccuiv2 as module
    assert abs(sum(CCUI_WEIGHTS.values()) - 1) < 1e-9
    assert CCUI_WEIGHTS == {"household_risk_z": 0.5, "epu_z": 0.5}
    survey = make_survey()
    epu = pd.DataFrame({"date": survey["date"], "epu_index": np.linspace(100, 200, len(survey))})
    ccui = build_ccui(survey, epu)
    monkeypatch.setattr(module, "PROCESSED_DIR", tmp_path)
    save_outputs(build_csce_components(survey), ccui)
    idx = pd.read_csv(tmp_path / "ccui_index.csv")
    assert list(idx.columns) == ["date", "household_risk_raw", "household_risk_index",
                                 "household_risk_z", "epu_z", "ccui_raw", "ccui"]
    comp = pd.read_csv(tmp_path / "csce_components.csv")
    assert {"lose_job_avg", "find_job_avg", "household_risk_index"} <= set(comp.columns)


def test_audit_recovers_nominal_weights_and_flags_window_mismatch():
    from audit_ccui_construction import audit_variant

    rng = np.random.default_rng(1)
    d = pd.DataFrame({"date": pd.date_range("2014-10-01", periods=20, freq="QS")})
    d["csce"] = rng.normal(size=20)
    d["epu"] = rng.normal(size=20)
    d["csce"] = (d["csce"] - d["csce"].mean()) / d["csce"].std()
    d["epu"] = (d["epu"] - d["epu"].mean()) / d["epu"].std()
    d["raw"] = 0.5 * d["csce"] + 0.5 * d["epu"]
    d["epu_index"] = 100.0
    d["log_epu"] = np.log(d["epu_index"])
    spec = dict(df=d, csce="csce", epu="epu", unc="raw", raw_unc="raw", csce_src="s", epu_src="s",
                csce_raw=None, mode="full", unc_scaling="none")
    rows, flags = audit_variant("v", spec)
    w = {r["component"]: r["value"] for r in rows if r["metric"] == "applied_weight"}
    assert w["csce"] == pytest.approx(0.5) and w["epu"] == pytest.approx(0.5)
    assert flags == []

    d.loc[0, "epu"] = np.nan
    _, flags = audit_variant("v", spec)
    assert any("missing" in f for f in flags)


def test_adjusted_imports_from_scripts_directory_without_repo_on_path(tmp_path):
    scripts = Path(__file__).resolve().parents[1] / "scripts"
    env = os.environ.copy()
    env.pop("PYTHONPATH", None)
    result = subprocess.run(
        [sys.executable, "-c",
         "import sys; sys.path.insert(0, sys.argv[1]); import build_ccui_adjusted",
         str(scripts)],
        cwd=tmp_path, env=env, capture_output=True, text=True,
    )
    assert result.returncode == 0, result.stderr
