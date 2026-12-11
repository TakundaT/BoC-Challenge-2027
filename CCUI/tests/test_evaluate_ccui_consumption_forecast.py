import sys
from pathlib import Path

import numpy as np
import pandas as pd
import pytest

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "scripts"))
import evaluate_ccui_consumption_forecast as evaluation  # noqa: E402


def test_load_data_includes_lagged_household_risk_v2(tmp_path, monkeypatch):
    dates = pd.date_range("2019-10-01", periods=4, freq="QS")
    for name in ("ORIG_FILE", "EXPANDING_FILE", "FIXED_FILE"):
        path = tmp_path / f"{name}.csv"
        pd.DataFrame({
            "date": dates, "ccui": [10, 20, 30, 40], "household_risk_z": [1., 2., 3., 4.],
        }).to_csv(path, index=False)
        monkeypatch.setattr(evaluation, name, path)
    monkeypatch.setattr(
        evaluation, "load_consumption",
        lambda path: pd.DataFrame({"date": dates, "consumption": [100., 101., 102., 103.]}),
    )

    result = evaluation.load_data()

    for column in evaluation.CCUI_COLS.values():
        assert np.isnan(result[column].iloc[0])
        assert result[column].iloc[1:].tolist() == [10, 20, 30]
    assert result["growth_qoq_ann"].iloc[1] == pytest.approx((1.01 ** 4 - 1) * 100)

    pd.DataFrame({"date": dates, "ccui": [10, 20, 30, 40]}).to_csv(
        evaluation.EXPANDING_FILE, index=False,
    )
    with pytest.raises(ValueError, match="not a household-risk v2 series"):
        evaluation.load_data()

    pd.DataFrame({
        "date": dates, "ccui": [10, 20, 30, 40], "household_risk_z": [1., 2., 3., 4.],
    }).to_csv(evaluation.EXPANDING_FILE, index=False)
    monkeypatch.setattr(
        evaluation, "load_consumption",
        lambda path: pd.DataFrame({"date": dates.delete(1), "consumption": [100., 102., 103.]}),
    )
    with pytest.raises(ValueError, match="must contain every quarter"):
        evaluation.load_data()


def test_forecast_comparison_excludes_v2_calibration_period(monkeypatch):
    dates = pd.to_datetime(["2019-10-01", "2020-01-01", "2020-04-01"])

    def fake_forecast(df, h, ccui_col, exclude_covid):
        return pd.DataFrame({
            "date": dates, "actual": [1., 2., 3.],
            "pred": [0., 0., 0.] if ccui_col is None else [1., 1., 1.],
        })

    monkeypatch.setattr(evaluation, "rolling_forecast", fake_forecast)
    results, forecasts = evaluation.compare_models(pd.DataFrame(), 1, False)

    assert set(results["model"]) == {"baseline", *evaluation.FORECAST_COLS}
    assert set(results["n_fcst"]) == {2}
    assert all(f["date"].min() == pd.Timestamp("2020-01-01") for f in forecasts.values())


def test_future_targets_do_not_change_earlier_forecasts():
    rng = np.random.default_rng(42)
    n = 30
    data = pd.DataFrame({
        "date": pd.date_range("2018-01-01", periods=n, freq="QS"),
        "growth_lag_1": rng.normal(size=n),
        "growth_lag_2": rng.normal(size=n),
        "ccui_expanding": rng.normal(size=n),
        "y_fwd_2": rng.normal(size=n),
    })
    original = evaluation.rolling_forecast(data, 2, "ccui_expanding")
    modified = data.copy()
    modified.loc[20:, "y_fwd_2"] += 1000
    changed = evaluation.rolling_forecast(modified, 2, "ccui_expanding")
    cutoff = data.loc[20, "date"]
    before = original.loc[original["date"] < cutoff, ["date", "pred"]].reset_index(drop=True)
    after = changed.loc[changed["date"] < cutoff, ["date", "pred"]].reset_index(drop=True)
    assert not before.empty
    pd.testing.assert_frame_equal(before, after)
