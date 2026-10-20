# CIUI Model: Methods, Identification, and Limitations

**Scope:** Canadian Investment Uncertainty Index, operational EPU/WUI research specification.  
**Reference sample:** 2004Q1–2019Q4 (64 quarters). **Series:** quarterly from 2004Q1, latest vetted EPU/WUI common data 2026Q2 in initial snapshot.

## Research objective and conceptual definition

CIUI seeks to summarize uncertainty relevant to **Canadian private investment decisions**, separating the degree of uncertainty from the **level of realized investment** or **business confidence**. This is an uncertainty *proxy*, not an estimated latent trait proven by a structural model. The user-facing EPU–WUI chart and score measure macroeconomic narrative uncertainty relevant to investment; they do **not** use an observed firm-level investment uncertainty survey.

This working specification can be completed with data in hand. The initial proposed Canadian financial option-implied-volatility core and BLP extension are **not completed**. Those are research extensions rather than quiet substitutions into a claimed finalized model.

## Input construction

### 1. Canada Economic Policy Uncertainty (EPU)

- Reference: Baker, Bloom, Davis; FRED series `CANEPUINDXM`; Canada-specific monthly index, not seasonally adjusted.
- Frozen copy obtained from research workbook; source provides historical monthly observations and may revise recent values.
- Require **three unique completed months** of a quarter, all finite and positive.
- Arithmetic average across the three months, followed by `ln(quarter mean)`.
- September 2026 is quarantined due to an anomalous early publication timestamp in the source ledger; subsequent official month-completion verification is needed before approval. Missing quarterly values stay NA.

### 2. World Uncertainty Index for Canada (WUI)

- Reference: Ahir, Bloom, Furceri; FRED `WUICAN`, not seasonally adjusted, quarterly.
- The dataset uses the frequency of uncertainty language in Economist Intelligence Unit country reports. WUI is narrative uncertainty, not an estimate of business profit variance.
- Initial frozen snapshot: FRED data table last updated 2026-07-31; through 2026Q2; transcribed snapshot was labeled unreviewed by the research team.
- Transform `ln(1 + WUICAN)`. Zero WUI is a valid source observation; negative WUI is not valid.
- A fresh online vintage is staged and compared against historical snapshot. Material revisions require approval rather than silently changing history.

### 3. Fixed reference standardization

For transformed EPU \(e_t\) and transformed WUI \(w_t\), calculate their mean and **sample** SD from 2004Q1–2019Q4:

`zEPU[t] = (e[t] - mean(e[baseline]))/sd(e[baseline])`  
`zWUI[t] = (w[t] - mean(w[baseline]))/sd(w[baseline])`

Both need all 64 complete baseline quarters. New observations keep the same reference sample and thus will not mechanically rebase the historical score (provided the underlying historical source/vintage is unchanged).

### 4. Weighted composite and display scaling

`weighted[t] = 0.50*zEPU[t] + 0.50*zWUI[t]`

`CIUI_z[t] = weighted[t]/sd(weighted[baseline])`

`CIUI_0_100[t] = 100*plogis(CIUI_z[t]/1.5)`

The composite is standardized to **unit reference sample SD** after aggregating correlated z inputs. The preselected 1.5 presentation slope allows large scores to move visibly rather than rounding repeatedly to 100; it was not optimized to future investment data. 0–100 is **not** an estimated probability, not an historical min/max and not an empirical percentile.

The z-score is the intended regressor; the display mapping is intended for charts and public communication.

### 5. Contribution decomposition

Let \(A_t = 0.5zEPU_t\), \(B_t=0.5zWUI_t\), and \(f(x)=100 \cdot \text{logistic}(x/(s_B(r)\cdot1.5))\).

The contribution of EPU to *points above or below 50* is

`EPU_pts = 0.5*[(f(A)-f(0)) + (f(A+B)-f(B))]`

and WUI contributes

`WUI_pts = 0.5*[(f(B)-f(0)) + (f(A+B)-f(A))]`.

Then `50 + EPU_pts + WUI_pts = CIUI_0_100` exactly, subject to float rounding. This attribution is an **arithmetic explanation**, not a causal claim.

## Why investment outcomes are excluded from construction

BOS investment intentions, real tangible investment, total GFCF, IP investment and CCUI are retained as diagnostics. A fall in investment could reflect weak sales, prices, interest rates, shocks or uncertainty; treating realized declines as an input would conflate the intended object of measurement with downstream outcomes.

Use independent outcomes to investigate concurrent association, leads/lags, weight sensitivity, and pseudo-OOS historical performance.

## Comparison with CCUI

CCUI = 50% consumer expectations survey + 25% EPU + 25% search attention, all standardized and rescaled with evolving full-sample minimum and maximum to a 0–100 index. CIUI EPU–WUI uses a **fixed 2004–2019 reference and logistic mapping**; 85 on CCUI and 85 on CIUI are **not equal amounts of uncertainty**. Use parallel panels to compare timing. The common-reference plot explicitly re-z-scores **only for that plot**, using overlapping 2014Q4–2019Q4 historical observations. Do not use that rebase to alter regression series.

Note both indexes contain EPU, so positive association partly reflects a shared input rather than independent validation.

## Required diagnostics and what they establish

- **Source-level integrity**: no duplicates, valid quarters, 3-month EPU rule, all complete 64 baseline quarters, quarantine enforcement.
- **Independent replication**: workbook reference and separate WUI numeric reference comparisons.
- **Correlation**: EPU/WUI overlap; CIUI with BOS intentions and investment growth, contemporaneous and horizons 1,2,4 quarters. These are descriptive.
- **Rolling co-movement**: EPU/WUI correlations for 8-quarter windows. Instability warns against fixed weights.
- **Break candidates**: BIC-selected mean-shift partitions, not formal structural-break significance tests.
- **Weight robustness**: 40/60 and 60/40 scenarios, rank correlations and maximum score gaps. Weight differences test index reliability, not formal optimality.
- **Pseudo-out-of-sample comparison**: expanding estimation windows benchmark `investment_t+1 ~ investment_t` vs `investment_t+1 ~ investment_t + CIUI_t`. Uses **current vintage**, so release-time information leakage is not ruled out.
- **Historical episodes**: the zero WUI observation in 2008Q4 is counterintuitive for a broad uncertainty indicator. Do not tune or remove this source value just to force the index to capture a known episode.
- **CCUI alignment**: 47 overlapping quarters through 2026Q2 from teammate snapshot. Correlation is contextual because both contain EPU.

## Economic model integration

The teammate investment equation previously uses `UNC = EPU/100`. For the CIUI model replace *only after re-estimation* with `ciui_z` or appropriate lag. Because this uses reference-SD units and a distinct indicator, old regression coefficients are **invalid**. Avoid mechanically mixing EPU and CIUI in the same model; CIUI already includes EPU, causing collinearity and double counting.

A negative association of CIUI with future investment *does not imply causality*. The index can be a useful uncertainty control even if it does not improve forecasting; claims should follow out-of-sample and economic-model evaluation.

## Source calendar and real-time limitations

The official source frequencies are monthly EPU, quarterly WUI and BOS, daily VIXI/US VIX, quarterly Statistics Canada investment outcomes. Publication/revision dates are **not identical to observation dates**. For live forecasts, use only releases known by the forecast date and rebuild the backtest with historical vintages (e.g. ALFRED and official release data). `CIUI_z_lag1` is a quarter lag, **not proof of release availability at origin**.

## Missing data and suggested research access

1. **S&P/TSX 60 VIXI:** The current S&P/TSX 60 VIX launched April 2021 and has index history starting January 2017, with prelaunch backtested observations. Ask your institutional TMX, Bloomberg, Refinitiv or S&P licensing contact for the official daily series and data rights. It cannot cover the 2004–2019 reference without shortening the calibration or introducing a separately researched legacy splice (VIXC is a different methodology). Do not substitute US VIX without changing model label.
2. **Business Leaders' Pulse aggregate subjective standard deviation:** Gaboury/Suvankulov/Utting (Bank of Canada research 2025-15) discuss subjective distributions of one-year sales growth, not simply BOS net balances. Request an approved historical aggregate from authors, with cell sizes/privacy and weights. BLP starts 2021, limiting the common window.
3. **Research rights and method review:** Verify WUI redistributed snapshot rights, vintages and reproducibility. Seek economic faculty approval of weights and measure validity.

## Scope of validity statement

**Operational:** EPU–WUI 50/50 index, raw and transformed exports, historical diagnostics, CCUI comparisons, economic equation bridge.  
**Not yet validated as final investment-specific index:** original VIXI/BLP formulations, firm-level perceived uncertainty, causal impacts, historical realtime nowcast performance.

These distinctions should remain in the slides/methodology even if presentation chart titles simply say "Canadian Investment Uncertainty Index."

## Primary citations

- Baker, Bloom, Davis, Canadian EPU https://fred.stlouisfed.org/series/CANEPUINDXM
- Ahir, Bloom, Furceri, Canada WUI https://fred.stlouisfed.org/series/WUICAN
- BoC BOS Data https://www.bankofcanada.ca/publications/bos/business-outlook-survey-data/
- BoC Valet https://www.bankofcanada.ca/valet/docs
- Statistics Canada GDP expenditure components https://www150.statcan.gc.ca/t1/tbl1/en/tv.action?pid=3610010401
- S&P/TSX derivatives methodology https://www.spglobal.com/spdji/en/documents/methodologies/methodology-sp-tsx-derivatives-indices.pdf
- BLP firm uncertainty study https://www.bankofcanada.ca/2025/11/staff-discussion-paper-2025-15/
