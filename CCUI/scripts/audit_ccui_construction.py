"""
CCUI construction audit (diagnostics only; no model logic is changed).

For each variant used in 04_equation_3.R (unc_ccui_original, unc_ccui_realtime,
unc_ccui_v2) this reads the saved processed series and reports how the CSCE and
EPU components were standardized and weighted, and how much each contributes in
the Equation 3 comparison window.

Run from the repository root:
    python CCUI/scripts/audit_ccui_construction.py
Writes output/ccui_construction_audit.csv and output/ccui_construction_audit.md.
"""
import sys
from pathlib import Path

import numpy as np
import pandas as pd

sys.path.insert(0, str(Path(__file__).resolve().parent))
from build_ccui_adjusted import BASE_END, BASE_SCALE, BASE_START  # noqa: E402
from build_ccuiv2 import CCUI_WEIGHTS, zscore  # noqa: E402

PROCESSED_DIR = Path("CCUI/data/processed")
EPU_FILE = Path("CCUI/data/raw/epu_index.csv")
OUT_DIR = Path("output")

EQ3_START, EQ3_END = pd.Timestamp("2014-01-01"), pd.Timestamp("2026-04-01")
NOMINAL = {"csce": 0.5, "epu": 0.5}
SHARE_TOL = 0.10      # realized variance share may differ from 0.50 by at most this
ZCHECK_TOL = 1e-6     # tolerance for "z-score has mean 0 / sd 1 on the declared window"


def q(ts) -> str:
    return str(pd.Timestamp(ts).to_period("Q"))


def window_str(start, end) -> str:
    return f"{q(start)} to {q(end)}"


def load_variants() -> dict:
    old_new = pd.read_csv(PROCESSED_DIR / "ccui_old_vs_new.csv", parse_dates=["date"])
    rt = pd.read_csv(PROCESSED_DIR / "ccui_realtime_fixedbase.csv", parse_dates=["date"])
    epu = pd.read_csv(EPU_FILE, parse_dates=["date"])
    epu["log_epu"] = np.log(epu["epu_index"])
    on = old_new.merge(epu, on="date", how="left")
    rt = rt.merge(epu, on="date", how="left")

    # Original (v1): csce_z is not saved; it is z-scored from csce_raw_old on the saved rows.
    on["csce_z_old"] = zscore(on["csce_raw_old"])
    return {
        "unc_ccui_original": dict(
            df=on, csce="csce_z_old", epu="epu_z", unc="ccui_old", raw_unc="ccui_raw_old",
            csce_src="CCUI/data/processed/ccui_old_vs_new.csv: csce_raw_old (z-scored here; csce_z not saved)",
            epu_src="CCUI/data/processed/ccui_old_vs_new.csv: epu_z (log EPU, CCUI/data/raw/epu_index.csv)",
            csce_raw="csce_raw_old", mode="full", unc_scaling="min-max rescale of composite to 0-100"),
        "unc_ccui_realtime": dict(
            df=rt, csce="household_risk_z", epu="epu_z", unc="ccui", raw_unc=None,
            csce_src="CCUI/data/processed/ccui_realtime_fixedbase.csv: household_risk_z (pre-standardized)",
            epu_src="CCUI/data/processed/ccui_realtime_fixedbase.csv: epu_z (pre-standardized, log EPU)",
            csce_raw=None, mode="fixed", unc_scaling=f"100 + {BASE_SCALE:g} * composite (no min-max)"),
        "unc_ccui_v2": dict(
            df=on, csce="household_risk_z", epu="epu_z", unc="ccui_new", raw_unc="ccui_raw_new",
            csce_src="CCUI/data/processed/ccui_old_vs_new.csv: household_risk_z (pre-standardized)",
            epu_src="CCUI/data/processed/ccui_old_vs_new.csv: epu_z (pre-standardized, log EPU)",
            csce_raw="household_risk_raw", mode="full", unc_scaling="min-max rescale of composite to 0-100"),
    }


def declared_window(spec, col):
    d = spec["df"]
    if spec["mode"] == "fixed":
        return pd.Timestamp(BASE_START), pd.Timestamp(BASE_END), "fixed baseline"
    ok = d.loc[d[col].notna(), "date"]
    return ok.min(), ok.max(), "full sample: all rows of the saved series"


def implied_weights(spec, d):
    """Regress the composite on the two z components to recover the weights actually applied."""
    d = d.dropna(subset=[spec["csce"], spec["epu"], spec["raw_unc"] or spec["unc"]])
    y = d[spec["raw_unc"]] if spec["raw_unc"] else (d[spec["unc"]] - 100.0) / BASE_SCALE
    X = np.column_stack([np.ones(len(d)), d[spec["csce"]], d[spec["epu"]]])
    beta, *_ = np.linalg.lstsq(X, y.to_numpy(), rcond=None)
    max_resid = float(np.max(np.abs(y.to_numpy() - X @ beta)))
    return beta[1], beta[2], max_resid


def audit_variant(name, spec):
    rows, flags = [], []
    d = spec["df"].sort_values("date").reset_index(drop=True)

    def add(metric, value, component="", note=""):
        rows.append(dict(variant=name, metric=metric, component=component, value=value, note=note))

    add("component_source", spec["csce_src"], "csce")
    add("component_source", spec["epu_src"], "epu")

    wins = {}
    for comp in ("csce", "epu"):
        col = spec[comp]
        s, e, kind = declared_window(spec, col)
        wins[comp] = (s, e)
        add("standardization_window", window_str(s, e), comp, kind)
        zw = d.loc[(d["date"] >= s) & (d["date"] <= e), col]
        mu, sd = zw.mean(), zw.std(ddof=1)
        add("z_mean_on_window", mu, comp, "should be 0 if z-scored on this window")
        add("z_sd_on_window", sd, comp, "should be 1 if z-scored on this window")
        if abs(mu) > ZCHECK_TOL or abs(sd - 1) > ZCHECK_TOL:
            flags.append(f"{name}: {comp} z-score is not mean 0 / sd 1 on its declared window "
                         f"(mean={mu:.4g}, sd={sd:.4g})")

        raw = spec["csce_raw"] if comp == "csce" else "log_epu"
        if raw:
            rw = d.loc[(d["date"] >= s) & (d["date"] <= e), raw]
            add("raw_mean_used_for_z", rw.mean(), comp, f"mean of {raw} over the window")
            add("raw_sd_used_for_z", rw.std(ddof=1), comp, f"sd (ddof=1) of {raw} over the window")
        else:
            add("raw_mean_used_for_z", "n/a", comp,
                "pre-standardized series used; underlying raw series is not saved in the processed file")
            add("raw_sd_used_for_z", "n/a", comp, "pre-standardized series used")

    same_window = wins["csce"] == wins["epu"]
    add("same_window_csce_epu", str(same_window).lower())
    if not same_window:
        flags.append(f"{name}: CSCE and EPU standardized on different windows "
                     f"({window_str(*wins['csce'])} vs {window_str(*wins['epu'])})")

    w_c, w_e, resid = implied_weights(spec, d)
    add("composite_formula",
        f"{NOMINAL['csce']:g}*z_csce + {NOMINAL['epu']:g}*z_epu (nominal; build_ccui.CCUI_WEIGHTS = {sorted(CCUI_WEIGHTS.values())})",
        note=f"final UNC = {spec['unc_scaling']}")
    add("applied_weight", w_c, "csce", "OLS-implied weight of the saved composite on z components")
    add("applied_weight", w_e, "epu", "OLS-implied weight of the saved composite on z components")
    add("composite_fit_max_abs_resid", resid, note="~0 means the saved composite is exactly this weighted z sum")
    if resid > 1e-6 or abs(w_c - 0.5) > 1e-6 or abs(w_e - 0.5) > 1e-6:
        flags.append(f"{name}: saved composite is not exactly 0.5*z_csce + 0.5*z_epu on the components "
                     f"audited (implied weights {w_c:.4f}/{w_e:.4f}, max abs residual {resid:.3g})")

    # Eq. 3 comparison window
    w = d[(d["date"] >= EQ3_START) & (d["date"] <= EQ3_END)]
    has_unc = w[spec["unc"]].notna()
    add("eq3_window", window_str(EQ3_START, EQ3_END))
    add("eq3_window_unc_quarters", int(has_unc.sum()),
        note=f"{q(w.loc[has_unc, 'date'].min())} to {q(w.loc[has_unc, 'date'].max())}")
    w = w[has_unc]
    for comp in ("csce", "epu"):
        add("eq3_z_mean", w[spec[comp]].mean(), comp)
        add("eq3_z_sd", w[spec[comp]].std(ddof=1), comp)
    add("eq3_corr_csce_epu", w[spec["csce"]].corr(w[spec["epu"]]))
    add("eq3_corr_unc_epu_z", w[spec["unc"]].corr(w[spec["epu"]]), note="vs standardized log EPU")
    add("eq3_corr_unc_epu_index", w[spec["unc"]].corr(w["epu_index"]), note="vs raw EPU index level")
    add("eq3_corr_unc_csce", w[spec["unc"]].corr(w[spec["csce"]]))

    var = {c: (NOMINAL[c] ** 2) * w[spec[c]].var(ddof=1) for c in ("csce", "epu")}
    tot = sum(var.values())
    comp_series = sum(NOMINAL[c] * w[spec[c]] for c in ("csce", "epu"))
    comp_var = comp_series.var(ddof=1)
    for c in ("csce", "epu"):
        add("eq3_var_weighted_component", var[c], c, "var(0.5*z)")
        share = var[c] / tot
        add("eq3_var_share_of_component_sum", share, c, "var(0.5*z) / sum of component variances")
        cov_share = (NOMINAL[c] * w[spec[c]]).cov(comp_series) / comp_var
        add("eq3_var_share_of_composite", cov_share, c, "cov(0.5*z, composite) / var(composite); sums to 1")
        if abs(share - 0.5) > SHARE_TOL or abs(cov_share - 0.5) > SHARE_TOL:
            flags.append(f"{name}: realized {c} influence is far from 50/50 in the Eq.3 window "
                         f"(variance share {share:.1%}, share of composite variance {cov_share:.1%})")

    miss = d[d[spec["unc"]].notna() & (d[spec["csce"]].isna() | d[spec["epu"]].isna())]
    add("quarters_unc_present_component_missing", len(miss),
        note=", ".join(q(x) for x in miss["date"]) if len(miss) else "none")
    if len(miss):
        flags.append(f"{name}: UNC present but a component is missing in {len(miss)} quarter(s)")
    return rows, flags


def fmt(v):
    return f"{v:.4f}" if isinstance(v, (float, np.floating)) else str(v)


def write_md(audit, flags, path):
    lines = ["# CCUI construction audit", "",
             "Diagnostics only: no model, Equation 3 specification or uncertainty formula is changed. "
             "Generated by `CCUI/scripts/audit_ccui_construction.py`; row-wise metrics in "
             "`output/ccui_construction_audit.csv`.", "",
             f"Eq. 3 comparison window: {window_str(EQ3_START, EQ3_END)} (CCUI effective from 2014Q4). "
             f"Flag thresholds: realized variance share within +/-{SHARE_TOL:.0%} of 50%; z-score checks to {ZCHECK_TOL:g}.", ""]
    for name, g in audit.groupby("variant", sort=False):
        def get(metric, comp=""):
            r = g[(g.metric == metric) & (g.component == comp)]
            return r.iloc[0] if len(r) else None
        lines += [f"## {name}", "",
                  f"- CSCE source: {get('component_source', 'csce').value}",
                  f"- EPU source: {get('component_source', 'epu').value}",
                  f"- CSCE standardization window: {get('standardization_window', 'csce').value} "
                  f"({get('standardization_window', 'csce').note})",
                  f"- EPU standardization window: {get('standardization_window', 'epu').value} "
                  f"({get('standardization_window', 'epu').note})",
                  f"- Final composite: {get('composite_formula').value}; {get('composite_formula').note}",
                  f"- Applied weights (OLS-implied): CSCE {fmt(get('applied_weight', 'csce').value)}, "
                  f"EPU {fmt(get('applied_weight', 'epu').value)} "
                  f"(max abs residual {get('composite_fit_max_abs_resid').value:.2g})", "",
                  "| component | z mean (window) | z sd (window) | raw mean used | raw sd used | Eq3 z mean | Eq3 z sd | var(0.5*z) | share of sum | share of composite var |",
                  "|---|---|---|---|---|---|---|---|---|---|"]
        for c in ("csce", "epu"):
            lines.append("| " + " | ".join([c] + [fmt(get(m, c).value) for m in (
                "z_mean_on_window", "z_sd_on_window", "raw_mean_used_for_z", "raw_sd_used_for_z",
                "eq3_z_mean", "eq3_z_sd", "eq3_var_weighted_component",
                "eq3_var_share_of_component_sum", "eq3_var_share_of_composite")]) + " |")
        lines += ["",
                  f"- Eq3 window correlation CSCE vs EPU: {fmt(get('eq3_corr_csce_epu').value)}",
                  f"- Eq3 window correlation UNC vs EPU (standardized): {fmt(get('eq3_corr_unc_epu_z').value)}; "
                  f"vs raw EPU index: {fmt(get('eq3_corr_unc_epu_index').value)}",
                  f"- Quarters with UNC but a missing component: {get('quarters_unc_present_component_missing').value} "
                  f"({get('quarters_unc_present_component_missing').note})", ""]
        if get("raw_mean_used_for_z", "csce").value == "n/a":
            lines += ["Note: pre-standardized series were used for CSCE; the raw mean/sd behind that z-score are not stored.", ""]
    lines += ["## Warnings", ""]
    lines += [f"- WARNING: {f}" for f in flags] if flags else ["- None: no flag was raised."]
    path.write_text("\n".join(lines) + "\n")


def main():
    OUT_DIR.mkdir(exist_ok=True)
    all_rows, all_flags = [], []
    for name, spec in load_variants().items():
        rows, flags = audit_variant(name, spec)
        all_rows += rows
        all_flags += flags
    audit = pd.DataFrame(all_rows)
    audit.insert(len(audit.columns), "flag", "")
    for f in all_flags:
        v = f.split(":")[0]
        audit.loc[(audit.variant == v) & (audit.metric == "composite_formula"), "flag"] += f.split(": ", 1)[1] + "; "
    audit["value"] = audit["value"].map(lambda x: round(x, 6) if isinstance(x, (float, np.floating)) else x)
    audit.to_csv(OUT_DIR / "ccui_construction_audit.csv", index=False)
    write_md(audit, all_flags, OUT_DIR / "ccui_construction_audit.md")
    print(f"Wrote {OUT_DIR}/ccui_construction_audit.csv and ccui_construction_audit.md "
          f"({len(all_flags)} warning(s))")
    for f in all_flags:
        print("WARNING:", f)


if __name__ == "__main__":
    main()
