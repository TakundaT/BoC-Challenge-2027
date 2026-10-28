import sys
from pathlib import Path

import numpy as np
import pandas as pd
import pytest

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "scripts"))

from build_ciui import (  # noqa: E402
    build_business_risk_components,
    build_ciui,
    save_outputs,
)
from data_cleaning import extract_aggregate_variables  # noqa: E402
from data_import import load_data  # noqa: E402


def make_bos(n=8):
    return pd.DataFrame(
        {
            "date": pd.date_range("2020-01-01", periods=n, freq="QS"),
            "INVESTMACHEQUIPHIGHER": np.linspace(10, 30, n),
            "INVESTMACHEQUIPLOWER": np.linspace(25, 5, n),
            "BOS_INVESTMENT_MAGNITUDE": np.linspace(-10, 20, n),
            "INVESTMACHEQUIP": np.linspace(-5, 15, n),
            "BELOW1": np.linspace(5, 15, n),
            "ABOVE3": np.linspace(20, 10, n),
        }
    )


def test_extract_keeps_bos_ciui_fields():
    bos = make_bos(2)
    out = extract_aggregate_variables(bos)
    expected = {
        "date",
        "INVESTMACHEQUIPHIGHER",
        "INVESTMACHEQUIPLOWER",
        "BOS_INVESTMENT_MAGNITUDE",
        "INVESTMACHEQUIP",
        "BELOW1",
        "ABOVE3",
    }
    assert set(out.columns) == expected


def test_business_risk_formula_and_optional_optimism_input():
    bos = make_bos()
    components = build_business_risk_components(bos)
    assert components["invest_disagreement"].equals(
        bos["INVESTMACHEQUIPHIGHER"] + bos["INVESTMACHEQUIPLOWER"]
    )
    assert components["investment_optimism"].equals(bos["BOS_INVESTMENT_MAGNITUDE"])
    expected = (
        0.4 * components["invest_disagreement_z"]
        - 0.4 * components["investment_optimism_z"]
        + 0.2 * components["inflation_uncertainty_proxy_z"]
    )
    np.testing.assert_allclose(components["business_risk_raw"], expected)

    sensitivity = build_business_risk_components(bos, use_invest_machequip=True)
    assert sensitivity["investment_optimism"].equals(bos["INVESTMACHEQUIP"])


def test_incomplete_bos_rows_are_excluded():
    bos = make_bos()
    bos.loc[0, "BOS_INVESTMENT_MAGNITUDE"] = np.nan
    components = build_business_risk_components(bos)
    assert len(components) == len(bos) - 1
    assert components["business_risk_raw"].notna().all()


def test_missing_bos_columns_error_is_clear():
    bos = make_bos().drop(columns=["BELOW1", "INVESTMACHEQUIPLOWER"])
    with pytest.raises(ValueError, match="required BOS columns.*INVESTMACHEQUIPLOWER.*BELOW1"):
        build_business_risk_components(bos)


def test_ciui_weights_and_saved_outputs(tmp_path, monkeypatch):
    import build_ciui as module

    bos = make_bos()
    epu = pd.DataFrame(
        {"date": bos["date"], "epu_index": np.linspace(100, 250, len(bos))}
    )
    ciui = build_ciui(bos, epu)
    expected = 0.5 * ciui["business_risk_z"] + 0.5 * ciui["epu_z"]
    np.testing.assert_allclose(ciui["ciui_raw"], expected)
    assert ciui["ciui"].min() == 0
    assert ciui["ciui"].max() == 100

    monkeypatch.setattr(module, "PROCESSED_DIR", tmp_path)
    save_outputs(build_business_risk_components(bos), ciui)
    components = pd.read_csv(tmp_path / "ciui_components.csv")
    index = pd.read_csv(tmp_path / "ciui_index.csv")
    assert {"invest_disagreement", "investment_optimism_z", "business_risk_index"} <= set(
        components.columns
    )
    assert list(index.columns) == [
        "date",
        "business_risk_raw",
        "business_risk_index",
        "business_risk_z",
        "epu_z",
        "ciui_raw",
        "ciui",
    ]


def test_load_data_reads_bos_metadata_and_quarter_dates(tmp_path):
    path = tmp_path / "Business_Outlook.csv"
    path.write_text(
        'NAME\nBusiness Outlook Survey\nOBSERVATIONS\n'
        '"date","INVESTMACHEQUIPHIGHER"\n"2020Q1","12"\n',
        encoding="utf-8",
    )
    loaded = load_data(file_name=str(path))
    assert loaded["date"].iloc[0] == pd.Timestamp("2020-01-01")
    assert loaded["INVESTMACHEQUIPHIGHER"].iloc[0] == 12
