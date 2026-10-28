# Fail-closed QA for score arithmetic; warnings for research limitations.
release_review_tables <- function(q, analyses) {
  tests <- list()
  add <- function(check, status, detail, critical = FALSE) {
    tests[[length(tests) + 1L]] <<- data.frame(
      check = check, status = status, detail = detail,
      critical = critical, stringsAsFactors = FALSE)
  }
  train <- q$quarter >= "2004Q1" & q$quarter <= "2019Q4"
  a <- q$ciui_epu_wui_0_100
  used <- is.finite(a)
  add("Quarter continuity", if (is_quarterly_contiguous(q$quarter)) "PASS" else "FAIL",
      paste(nrow(q), "quarter rows"), TRUE)
  add("Complete calibration", if (sum(train)==64L &&
       all(is.finite(q$epu_only_z[train])) &&
       all(is.finite(q$wui_can_z[train]))) "PASS" else "FAIL",
       "2004Q1-2019Q4 must contain 64 complete quarters.", TRUE)
  add("Accepted component completeness",
      if (all(is.finite(q$epu_only_z[used]) &
              is.finite(q$wui_can_z[used]))) "PASS" else "FAIL",
      paste(sum(used), "complete composite rows"), TRUE)
  raw <- 0.5*q$epu_only_z + 0.5*q$wui_can_z
  add("Weighted composite arithmetic",
      if (all(abs(raw[used] - q$ciui_epu_wui_raw[used]) < 1e-10)) "PASS" else "FAIL",
      "50% EPU + 50% WUI = raw composite", TRUE)
  sd_train <- sd(q$ciui_epu_wui_raw[train])
  expected_score <- 100*plogis(q$ciui_epu_wui_raw/sd_train/1.5)
  add("Index display conversion",
      if (all(abs(a[used] - expected_score[used]) < 1e-9)) "PASS" else "FAIL",
      "Fixed logistics transformation 100*plogis(z/1.5)", TRUE)
  add("Range and finite scores",
      if (sum(used)>=64L && all(a[used]>0 & a[used]<100)) "PASS" else "FAIL",
      "Every usable score must fall strictly inside (0,100).", TRUE)
  add("No silent source substitution",
      if (!any(is.finite(q$ciui_canadian_core_z)) ||
          any(is.finite(q$log_vixi))) "PASS" else "FAIL",
      "Canadian VIXI must never be replaced by US VIX.", TRUE)
  add("No fabricated full CIUI",
      if (all(is.na(q$ciui_canadian_core_z)) &&
          all(is.na(q$ciui_canadian_extended_z))) "PASS" else "NOTE",
      "Official core/extended series remain gated by approved data.", FALSE)
  quarantined <- read_required_csv("data/raw/epu_quality_flags.csv",
                                   c("date","status"))
  flags <- unique(quarter_key(as.Date(quarantined$date[quarantined$status=="quarantine"])))
  flag_ok <- all(!is.finite(q$epu_only_z[q$quarter %in% flags]))
  add("Quarantined monthly EPU excluded", if(flag_ok) "PASS" else "FAIL",
      if (length(flags)) paste(flags,collapse=", ") else "No flags", TRUE)
  add("WUI provenance",
      if (any(grepl("UNREVIEWED", q$wui_source_status))) "REVIEW" else "PASS",
      paste(unique(q$wui_source_status), collapse = ", "), FALSE)
  add("Latest accepted quarter", "INFO",
      if (sum(used)) tail(q$quarter[used],1L) else "none", FALSE)
  add("CCUI comparison", if (file.exists(
       "output/tables/ccui_ciui_comparison.csv")) "PASS" else "REVIEW",
       "CCUI team snapshot aligned on quarter; scales not identical.", FALSE)
  expected_figures <- c("01_CIUI_index.png", "02_CIUI_components.png",
                        "03_CIUI_contributions.png",
                        "06_CIUI_investment_growth.png",
                        "07_CIUI_BOS_investment_intentions.png",
                        "10_CIUI_weight_sensitivity.png",
                        "11_CIUI_structural_breaks.png",
                        "15_CIUI_source_coverage.png")
  fig_ok <- all(file.exists(file.path("output/figures", expected_figures)))
  add("Required figures generated", if (fig_ok) "PASS" else "FAIL",
      paste(length(expected_figures),"core figures"), TRUE)
  add("Current-vintage forecast caution", "INFO",
      "Forecast diagnostics are pseudo-out-of-sample and NOT real-time.", FALSE)

  checks <- do.call(rbind, tests)
  write_csv(checks, "output/tables/ciui_release_checks.csv")
  failures <- checks$critical & checks$status=="FAIL"
  if (any(failures)) {
    print(checks[failures,,drop=FALSE])
    stop("CIUI release checks failed. See output/tables/ciui_release_checks.csv")
  }
  message("Release math/coverage checks passed; research access caveats remain.")
  invisible(checks)
}
