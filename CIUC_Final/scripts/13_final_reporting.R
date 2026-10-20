# Final research tables, handoff series, and run-specific README.
# Every value in the headline number can be traced back to components.

score_band <- function(v) {
  if (!is.finite(v)) return("Unavailable")
  if (v >= 79.13913) return("Very elevated (above +2 reference SD)")
  if (v >= 66.07564) return("Elevated (above +1 reference SD)")
  if (v < 20.86087) return("Very low (below -2 reference SD)")
  if (v < 33.92436) return("Low (below -1 reference SD)")
  if (v >= 50) return("Above reference centre")
  "Below reference centre"
}
render_num <- function(x, digits = 2L) {
  if (!length(x) || !is.finite(x[1])) return("NA")
  sprintf(paste0("%.", digits, "f"), x[1])
}

make_score_decomposition <- function(q) {
  train <- q$quarter >= "2004Q1" & q$quarter <= "2019Q4"
  sd_fixed <- sd(q$ciui_epu_wui_raw[train])
  if (!is.finite(sd_fixed) || sd_fixed <= 0)
    stop("Cannot decompose CIUI without valid baseline composite SD.")
  a <- 0.5 * q$epu_only_z
  b <- 0.5 * q$wui_can_z
  f <- function(v) 100 * plogis(v / sd_fixed / 1.5)
  # Order-invariant two-variable Shapley decomposition (point units):
  # 50 + EPUpoints + WUIpoints = index score, to floating-point precision.
  apts <- 0.5 * ((f(a) - 50) + (f(a+b) - f(b)))
  bpts <- 0.5 * ((f(b) - 50) + (f(a+b) - f(a)))
  valid <- is.finite(q$ciui_epu_wui_0_100)
  apts[!valid] <- NA_real_
  bpts[!valid] <- NA_real_
  ref <- q$ciui_epu_wui_0_100[train]
  rank_pct <- vapply(q$ciui_epu_wui_0_100, function(v) {
    if (!is.finite(v)) return(NA_real_)
    100 * mean(ref <= v)
  }, numeric(1))
  data.frame(
    quarter = q$quarter,
    epu_months_observed = q$epu_valid_months,
    epu_calendar_month_rows = q$epu_months,
    epu_quarterly_mean_raw = q$epu_mean,
    epu_log = q$log_epu,
    epu_reference_z = q$epu_only_z,
    epu_weight = rep(0.5, nrow(q)),
    epu_weighted_z = a,
    wui_quarterly_raw = q$wui_can,
    wui_log1p = q$wui_log1p,
    wui_reference_z = q$wui_can_z,
    wui_weight = rep(0.5, nrow(q)),
    wui_weighted_z = b,
    weighted_composite_raw = q$ciui_epu_wui_raw,
    composite_fixed_reference_sd = rep(sd_fixed, nrow(q)),
    ciui_standardized = q$ciui_epu_wui_std,
    logistic_scale = rep(1.5, nrow(q)),
    ciui_display_0_100 = q$ciui_epu_wui_0_100,
    starting_score_50 = rep(50, nrow(q)),
    epu_score_point_contribution = apts,
    wui_score_point_contribution = bpts,
    rank_percentile_among_2004_2019 = rank_pct,
    interpretation = vapply(q$ciui_epu_wui_0_100,
                            score_band, character(1)),
    complete_for_index = valid,
    stringsAsFactors = FALSE
  )
}

describe_inputs <- function(q) {
  # Frequencies are source publication frequencies, not model refit frequencies.
  info <- data.frame(
    variable = c("EPU Canada", "WUI Canada", "VIXI Canada",
                 "Business Leaders Pulse within-firm subjective SD",
                 "US VIX", "Bank of Canada BOS investment intentions",
                 "Real non-residential tangible investment",
                 "Other real investment outcomes",
                 "CCUI teammate series"),
    source_id = c("FRED:CANEPUINDXM", "FRED:WUICAN",
                  "S&P/TSX60 VIXI", "BLP unpublished aggregate",
                  "FRED:VIXCLS", "BoC:BOS_INV",
                  "Statistics Canada workbook extract",
                  "Statistics Canada workbook extract", "Team CCUI"),
    official_frequency = c("Monthly", "Quarterly", "Daily",
                           "Monthly survey", "Daily", "Quarterly",
                           "Quarterly", "Quarterly", "Quarterly"),
    ingestion = c("Frozen workbook CSV; fresh FRED CSV staged",
                  "Frozen FRED table; fresh FRED CSV staged",
                  "No usable licensed input", "No public aggregate",
                  "Frozen daily research extract", "Frozen BOS quarterly extract",
                  "Frozen StatsCan workbook extract",
                  "Frozen StatsCan workbook extract",
                  "Team repository or bundled snapshot"),
    quarterly_rule = c("Arithmetic mean only if all 3 months valid",
                       "Original quarterly observation (no aggregation)",
                       "Quarter mean only after licensed daily audit",
                       "Methodology/weighting to be approved",
                       "Quarter mean only if >=30 days across 3 months",
                       "Native quarterly observation",
                       "Native quarterly level",
                       "Native quarterly level",
                       "Native quarterly published index"),
    transformation = c("ln(quarter mean), baseline z",
                       "ln(1 + quarterly value), baseline z",
                       "Pending", "Pending",
                       "ln(quarter mean), baseline z external only",
                       "No transform for validation",
                       "100 * ln(I_t/I_t-1) for validation",
                       "100 * ln(I_t/I_t-1) for validation",
                       "No transformation except common-base comparison plot"),
    index_weight = c("0.50", "0.50", "Not included", "Not included",
                     "0", "0", "0", "0", "0"),
    role = c("CURRENT COMPONENT", "CURRENT COMPONENT",
             "FUTURE CORE INPUT", "FUTURE EXTENDED INPUT",
             "EXTERNAL COMPARATOR", "VALIDATION",
             "OUTCOME", "OUTCOME", "EXTERNAL COMPARISON"),
    source_url = c(
      "https://fred.stlouisfed.org/series/CANEPUINDXM",
      "https://fred.stlouisfed.org/series/WUICAN",
      "https://www.spglobal.com/spdji/en/indices/indicators/sp-tsx-60-vix-index/",
      "https://www.bankofcanada.ca/2025/11/staff-discussion-paper-2025-15/",
      "https://fred.stlouisfed.org/series/VIXCLS",
      "https://www.bankofcanada.ca/publications/bos/business-outlook-survey-data/",
      "https://www150.statcan.gc.ca/t1/tbl1/en/tv.action?pid=3610010401",
      "https://www150.statcan.gc.ca/t1/tbl1/en/tv.action?pid=3610010801",
      "Team CCUI/README.md"),
    stringsAsFactors = FALSE
  )
  ccui_path <- "../CCUI/data/processed/ccui_index.csv"
  if (!file.exists(ccui_path))
    ccui_path <- "data/reference/ccui_index_team_snapshot.csv"
  ccui_values <- rep(NA_real_, nrow(q))
  if (file.exists(ccui_path)) {
    peer <- read_required_csv(ccui_path, c("date", "ccui"))
    ccui_values <- as.numeric(peer$ccui[match(q$quarter,
                                             quarter_key(as.Date(peer$date)))])
  }
  values <- list(q$epu_mean, q$wui_can, q$vixi_mean, q$blp_sd,
                 q$us_vix_mean, q$BOS_INV,
                 q$real_business_nr_tangible, q$real_business_ip,
                 ccui_values)
  info$valid_quarters <- vapply(values, function(v) sum(is.finite(v)), integer(1))
  info$first_available_quarter <- vapply(values, function(v) {
    k <- which(is.finite(v)); if (length(k)) q$quarter[k[1]] else NA_character_
  }, character(1))
  info$last_available_quarter <- vapply(values, function(v) {
    k <- which(is.finite(v)); if (length(k)) q$quarter[tail(k,1)] else NA_character_
  }, character(1))
  info$data_vintage_note <- c("Workbook extract 2026-10-16; Sept 2026 quarantined",
    "FRED dated 2026-07-31, source transcription unreviewed",
    "Missing", "Missing", "Workbook current-vintage frozen",
    "Workbook current-vintage frozen; BOS releases can revise history",
    "Workbook current-vintage frozen", "Workbook current-vintage frozen",
    "Frozen CCUI or sibling CCUI folder")
  info
}

write_ciui_final_report <- function(q, checks, analyses) {
  dec <- make_score_decomposition(q)
  write_csv(dec, "output/tables/ciui_quarterly_score_decomposition.csv")
  coverage <- describe_inputs(q)
  write_csv(coverage, "output/tables/ciui_data_sources_and_transformations.csv")
  good <- which(dec$complete_for_index)
  if (!length(good)) stop("No completed CIUI EPU/WUI quarter.")
  i <- tail(good, 1)
  recent <- tail(good, min(8, length(good)))
  latest <- dec[i, , drop = FALSE]
  write_csv(latest, "output/tables/ciui_latest_value_explained.csv")
  write_csv(dec[recent, , drop = FALSE],
            "output/tables/ciui_last_eight_quarters_explained.csv")

  train_mask <- q$quarter >= "2004Q1" & q$quarter <= "2019Q4"
  model_parameters <- data.frame(
    component = c("ln(EPU quarterly mean)", "ln(1+WUICAN)", "50/50 raw composite"),
    role = c("input 50%", "input 50%", "fixed reference denominator"),
    reference_first_quarter = "2004Q1",
    reference_last_quarter = "2019Q4",
    reference_n = 64L,
    reference_mean = c(mean(q$log_epu[train_mask]),
                       mean(q$wui_log1p[train_mask]),
                       mean(q$ciui_epu_wui_raw[train_mask])),
    reference_sample_sd = c(sd(q$log_epu[train_mask]),
                            sd(q$wui_log1p[train_mask]),
                            sd(q$ciui_epu_wui_raw[train_mask])),
    display_logistic_divisor = 1.5,
    stringsAsFactors = FALSE
  )
  write_csv(model_parameters, "output/tables/ciui_final_model_parameters.csv")
  valid_rows <- dec[dec$complete_for_index, , drop = FALSE]
  valid_rows$year <- substr(valid_rows$quarter, 1, 4)
  annual <- do.call(rbind, lapply(split(valid_rows, valid_rows$year),
    function(v) data.frame(
      year = v$year[1], quarters = nrow(v),
      mean_score = mean(v$ciui_display_0_100),
      min_score = min(v$ciui_display_0_100),
      max_score = max(v$ciui_display_0_100),
      mean_z = mean(v$ciui_standardized),
      stringsAsFactors = FALSE)))
  write_csv(annual, "output/tables/ciui_annual_summary.csv")
  ranked <- valid_rows[order(valid_rows$ciui_display_0_100, decreasing=TRUE),]
  write_csv(head(ranked, 10L), "output/tables/ciui_top_ten_quarters.csv")
  write_csv(tail(ranked, 10L), "output/tables/ciui_bottom_ten_quarters.csv")

  lag1 <- function(v) if (length(v)) c(NA_real_, head(v,-1L)) else numeric()
  export <- data.frame(
    quarter = q$quarter,
    period_start = as.character(quarter_start(q$quarter)),
    ciui_z = q$ciui_epu_wui_std,
    ciui_z_lag1 = lag1(q$ciui_epu_wui_std),
    ciui_z_lag2 = lag1(lag1(q$ciui_epu_wui_std)),
    ciui_score_0_100 = q$ciui_epu_wui_0_100,
    ciui_epu_weighted_z = dec$epu_weighted_z,
    ciui_wui_weighted_z = dec$wui_weighted_z,
    ciui_score_qoq_change = c(NA_real_, diff(q$ciui_epu_wui_0_100)),
    ciui_data_status = ifelse(dec$complete_for_index,
                             q$wui_source_status,
                             "INCOMPLETE_REQUIRED_COMPONENTS"),
    is_final_official_vixi_ciui = rep(FALSE, nrow(q)),
    stringsAsFactors = FALSE
  )
  write_csv(export, "data/processed/CIUI_FOR_TEAM.csv")
  write_csv(export, "output/tables/CIUI_FOR_TEAM.csv")

  ref_mask <- q$quarter >= "2004Q1" & q$quarter <= "2019Q4"
  ref_sd <- sd(q$ciui_epu_wui_raw[ref_mask])
  source_hash_files <- c("data/raw/epu_monthly.csv",
    "data/raw/epu_quality_flags.csv",
    "data/raw/external_candidates/wuican_fred_table_2026-07-31_unreviewed.csv",
    "data/raw/bos_workbook_quarterly.csv",
    "data/raw/macro_workbook_quarterly.csv",
    "data/reference/ccui_index_team_snapshot.csv")
  source_md5 <- unname(tools::md5sum(source_hash_files))
  hashes <- data.frame(file = source_hash_files, md5 = source_md5,
                       exists = file.exists(source_hash_files),
                       stringsAsFactors = FALSE)
  write_csv(hashes, "output/tables/source_snapshot_hashes.csv")

  qfmt <- function(a) ifelse(is.finite(a), format(round(a, 3), trim = TRUE), "NA")
  markdown_table <- function(df, headings = names(df)) {
    lines <- c(paste0("| ", paste(headings, collapse = " | "), " |"),
               paste0("|", paste(rep("---",length(headings)), collapse = "|"), "|"))
    if (nrow(df)) for (j in seq_len(nrow(df))) {
      row <- vapply(df, function(col) as.character(col[j]), character(1))
      row[is.na(row)] <- "NA"
      lines <- c(lines, paste0("| ", paste(gsub("\\|", "/", row), collapse = " | "), " |"))
    }
    lines
  }
  last_q <- q$quarter[i]
  prev_q <- if (length(good)>1) dec$ciui_display_0_100[good[length(good)-1L]] else NA_real_
  change <- if (is.finite(prev_q)) dec$ciui_display_0_100[i]-prev_q else NA_real_
  recent_tbl <- data.frame(
    Quarter = dec$quarter[recent],
    EPU = qfmt(dec$epu_quarterly_mean_raw[recent]),
    WUI = qfmt(dec$wui_quarterly_raw[recent]),
    `EPU_z` = qfmt(dec$epu_reference_z[recent]),
    `WUI_z` = qfmt(dec$wui_reference_z[recent]),
    `CIUI_z` = qfmt(dec$ciui_standardized[recent]),
    `CIUI_0_100` = qfmt(dec$ciui_display_0_100[recent]),
    check.names = FALSE
  )
  clean_inputs <- data.frame(
    Input = c("Canadian EPU", "Canada WUI", "Canadian VIXI", "BLP subjective uncertainty",
              "BOS investment intentions", "Real investment growth", "Team CCUI"),
    Frequency = c("Monthly to quarterly", "Quarterly",
                  "Daily - not obtained", "Monthly - not obtained",
                  "Quarterly", "Quarterly", "Quarterly"),
    Role = c("50% of index", "50% of index", "Future core component",
             "Future extended component", "External validation",
             "Validation outcome", "Peer index comparison"),
    Status = c("Workbook frozen", q$wui_source_status[i],
               "Unavailable", "Unavailable", "Workbook frozen",
               "Workbook frozen", "Bundled/team snapshot"),
    stringsAsFactors = FALSE
  )
  correlations <- analyses$correlations
  impact <- correlations[grepl("investment", tolower(correlations$pair)), , drop=FALSE]
  impacts <- if (nrow(impact)) vapply(seq_len(nrow(impact)), function(k) {
    z <- impact[k,]
    sprintf("- %s: r=%s, n=%d", z$pair, render_num(z$pearson_r), z$n_quarters)
  }, character(1)) else "- No investment correlations available."

  report <- c(
    "# Canadian Investment Uncertainty Index - Run Report",
    "",
    paste0("**Generated:** ", format(Sys.time(), "%Y-%m-%d %H:%M %Z")),
    paste0("**R environment:** ", R.version.string),
    paste0("**Latest complete index quarter:** ", last_q),
    paste0("**Observed index score:** ", render_num(dec$ciui_display_0_100[i]), " / 100"),
    paste0("**Standardized index for regressions:** ", render_num(dec$ciui_standardized[i], 4), " reference SD"),
    paste0("**Change since prior complete quarter:** ", render_num(change), " score points"),
    paste0("**Historical interpretation:** ", dec$interpretation[i]),
    "",
    "> Model specification: equal-weight Canadian Economic Policy Uncertainty",
    "> and Canada World Uncertainty Index. This is a working EPU-WUI proxy;",
    "> the originally proposed Canadian VIXI/BLP-based index is NOT available.",
    "> Figures have presentation-style titles; that does not imply VIXI was acquired.",
    "",
    "## 1. What the number means",
    "",
    "The 0-100 reading places combined uncertainty in a fixed historical reference",
    "scale. 50 is the transformed baseline composite mean; around 66.08 and 79.14",
    "correspond to +1 and +2 fixed-baseline composite standard deviations.",
    "Values are **not probabilities**, **not percent of firms uncertain**,",
    "**not predicted investment declines**, and not a causal estimate.",
    "The separate `ciui_z` is the preferred regression input, not the 0-100 display score.",
    "",
    "## 2. The latest quarter: every calculation step",
    "",
    paste0("1. Take three valid monthly Canadian EPU readings and average: **",
           render_num(dec$epu_quarterly_mean_raw[i], 5), "**. Months observed: ",
           dec$epu_months_observed[i], "."),
    paste0("2. Take `ln(EPU quarter mean)`: **", render_num(dec$epu_log[i], 5), "**."),
    paste0("3. Standardize log EPU on 2004Q1-2019Q4: **",
           render_num(dec$epu_reference_z[i], 5), "**."),
    paste0("4. Take quarterly Canada WUI: **",
           render_num(dec$wui_quarterly_raw[i], 6), "**."),
    paste0("5. Transform `ln(1+WUI)`: **",
           render_num(dec$wui_log1p[i], 5), "**."),
    paste0("6. Standardize the log WUI on 2004Q1-2019Q4: **",
           render_num(dec$wui_reference_z[i], 5), "**."),
    paste0("7. EPU contribution = 0.5 x z(EPU) = **",
           render_num(dec$epu_weighted_z[i], 5), "**; WUI contribution =",
           " 0.5 x z(WUI) = **", render_num(dec$wui_weighted_z[i], 5), "**."),
    paste0("8. Raw composite = sum of contributions = **",
           render_num(dec$weighted_composite_raw[i], 5), "**."),
    paste0("9. Divide by fixed baseline composite SD (",
           render_num(ref_sd, 6), ") = **",
           render_num(dec$ciui_standardized[i], 5), "** reference SD."),
    paste0("10. Display score = `100/(1 + exp(-CIUI_z / 1.5))` = **",
           render_num(dec$ciui_display_0_100[i], 3), "** / 100."),
    paste0("11. Exact point attribution from 50 (two-input Shapley): EPU **",
           render_num(dec$epu_score_point_contribution[i], 3),
           "** points; WUI **", render_num(dec$wui_score_point_contribution[i], 3),
           "** points. These sum with 50 to the final score."),
    paste0("12. Historical rank versus the 64 baseline quarters: **",
           render_num(dec$rank_percentile_among_2004_2019[i], 1),
           "** percentile (empirical rank, NOT probability)."),
    "",
    "## 3. Recent observations (reported input levels and transformed values)",
    "",
    markdown_table(recent_tbl), "",
    "## 4. Source frequency, changes and uses",
    "",
    markdown_table(clean_inputs),
    "",
    "Detailed source lineage: `output/tables/ciui_data_sources_and_transformations.csv`.",
    "The full observation-by-observation math is in",
    "`output/tables/ciui_quarterly_score_decomposition.csv`.",
    "Exact baseline means/SDs and the scaling divisor:",
    "`output/tables/ciui_final_model_parameters.csv`.",
    "Annual score summaries and the ten highest/lowest quarters:",
    "`output/tables/ciui_annual_summary.csv`, `ciui_top_ten_quarters.csv`",
    "and `ciui_bottom_ten_quarters.csv`.",
    "",
    "### Data management safeguards",
    "",
    "- EPU: all three distinct months must be positive and unflagged; quarantine",
    "  prevents unverified September 2026 from entering Q3 2026.",
    "- WUI: 64 complete training quarters required; quarterly values cannot be negative.",
    "- Both transformations use **fixed sample mean and sample SD** from 2004Q1-2019Q4.",
    "- WUI source is the dated FRED research snapshot unless an explicitly approved",
    "  replacement is supplied. Online downloads are staged; source revisions audited.",
    "- BOS and investment histories are **current-vintage workbook extracts**.",
    "- There is no automatic imputation, hidden source substitution or reweighting.",
    "- No data are extrapolated into the current incomplete or missing quarter.",
    "",
    "## 5. Historical validation (descriptive)",
    "",
    impacts,
    "",
    "Additional analyses are in `output/tables`: component correlations, 8-quarter",
    "rolling correlations, historical mean-shift candidates, lead correlations,",
    "weight sensitivity and expanding-window pseudo-out-of-sample metrics.",
    "Breakpoints selected by BIC are not significance tests.",
    "The forecast exercise uses current-vintage data and is not a",
    "release-calendar-correct real-time backtest.",
    "",
    "## 6. How to use this in the team's investment equation",
    "",
    "Use `data/processed/CIUI_FOR_TEAM.csv` and join on the `quarter` column.",
    "Use `ciui_z` or `ciui_z_lag1`, **not** the 0-100 presentation score.",
    "For an explanatory contemporaneous regression use `ciui_z` only if release",
    "timing is defensible. For forecasting prefer lagged, actually published inputs.",
    "The teammate's older uncertainty regressor was `EPU/100`; replacing it with",
    "CIUI standardized units requires **re-estimating the coefficient and the model**.",
    "A one-unit difference in CIUI_z is one reference-period SD, not one percent.",
    "Avoid summing CIUI with CCUI or inserting 0-100 display scores into equations",
    "without re-estimation and a clear rationale.",
    "",
    "## 7. Graphs, presentation and comparison",
    "",
    "All figures are generated anew in `output/figures/`.",
    "Use `output/tables/figure_manifest.csv` to locate them.",
    "CCUI's 0-100 min-max scale and CIUI's fixed logistic scale are not numerically",
    "interchangeable. The common-baseline comparison chart re-standardizes both",
    "only for comparing trends; it does NOT redefine the published CIUI or CCUI.",
    "",
    "## 8. Unresolved limitations",
    "",
    "- The Canadian S&P/TSX 60 VIXI index is missing from the licensed local inputs;",
    "  the original Canadian financial-market core specification cannot yet run.",
    "- A public BLP subjective-uncertainty aggregate has not been identified.",
    "- WUI and EPU are both text-based, so their combination may overweight narrative",
    "  uncertainty instead of firms' perceived investment uncertainty.",
    "- WUI includes zero in the 2008 financial-crisis period; interpretation",
    "  requires careful historical validation.",
    "- WUI packaged snapshot is **unreviewed**; check provenance/license before",
    "  public distribution of the dataset and presentation.",
    "- EPU quarter may be revised by the publisher; source and calibration vintages",
    "  must be versioned if data are replaced.",
    "- The empirical relation to future investment is weak in preliminary analysis;",
    "  do not use this score as a calibrated investment forecast.",
    "- Investment outcomes and BOS results can be published after their reference",
    "  period; the files do not contain a historical real-time release calendar.",
    "",
    "## 9. Audit and reproducibility",
    "",
    paste0("Workbook reproduction checks passed: ", sum(checks$passes),
           "/", nrow(checks), "."),
    paste0("Accepted index observations: ", sum(is.finite(q$ciui_epu_wui_0_100)), "."),
    paste0("WUI source status: `", q$wui_source_status[i], "`."),
    "Source hashes: `output/tables/source_snapshot_hashes.csv`.",
    "Release checks: `output/tables/ciui_release_checks.csv`.",
    "Staged online source changes: `output/tables/staged_source_update_audit.csv`.",
    "New downloads do not automatically replace frozen EPU or BOS data.",
    "Main script: `source('run_pipeline.R')`; tests: `source('tests/test_ciui_full.R')`.",
    ""
  )
  # 'd' is evaluated from the accepted WUI/EPU index inside this function.
  writeLines(report, "output/RUN_README.md", useBytes = TRUE)
  writeLines(report, "output/CIUI_RESEARCH_REPORT.md", useBytes = TRUE)
  write_csv(data.frame(
    quarter = last_q, score_0_100 = q$ciui_epu_wui_0_100[i],
    regression_z = q$ciui_epu_wui_std[i], qoq_score_change = change,
    signal = "EPU + WUICAN (50/50)", latest_source = q$wui_source_status[i],
    model_status = "WORKING RESEARCH PROXY; VIXI/BLP UNAVAILABLE",
    interpretation = dec$interpretation[i],
    stringsAsFactors = FALSE
  ), "output/tables/CIUI_HEADLINE.csv")
  message("Generated output/RUN_README.md and CIUI_FOR_TEAM.csv.")
  invisible(list(decomposition = dec, team_export = export))
}
