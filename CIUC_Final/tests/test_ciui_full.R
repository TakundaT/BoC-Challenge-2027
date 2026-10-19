# CIUI full integration smoke / numerical guard tests.
# From CIUI root: source("tests/test_ciui_full.R")
# The full run does not require internet or third-party R packages.
test_ciui_full <- function() {
  orig <- getwd()
  on.exit(setwd(orig), add = TRUE)
  if (!file.exists("scripts/00_helpers.R") &&
      file.exists("CIUI/scripts/00_helpers.R")) setwd("CIUI")
  if (!file.exists("scripts/00_helpers.R")) stop("Open CIUI folder.")
  if (!exists("ciui_result", inherits = TRUE) ||
      is.null(ciui_result$index)) {
    source("run_pipeline.R", local = environment())
  }
  # run_ciui() loads helpers in its own execution scope. Tests must
  # explicitly source the helpers and input validators in THIS scope.
  for (module in c("00_helpers", "02_process_data", "03_construct_ciui",
                   "07_wui", "08_experimental_index", "09_inference")) {
    source(file.path("scripts", paste0(module, ".R")), local = environment())
  }
  q <- ciui_result$index
  stopifnot(all(ciui_result$checks$passes))
  if (file.exists("output/tables/wui_independent_checks.csv")) {
    wui_checks <- read.csv("output/tables/wui_independent_checks.csv")
    stopifnot(nrow(wui_checks) == 5L, all(wui_checks$passes))
  }
  stopifnot(is_quarterly_contiguous(q$quarter))
  stopifnot(identical(q$quarter[1], "2004Q1"))
  train <- q$quarter >= "2004Q1" & q$quarter <= "2019Q4"
  stopifnot(sum(train) == 64L)
  stopifnot(abs(mean(q$epu_only_z[train])) < 1e-10,
            abs(sd(q$epu_only_z[train]) - 1) < 1e-10)
  stopifnot(isTRUE(all.equal(q$epu_reference_0_100,
                             100*plogis(q$epu_only_z / 1.5),
                             check.attributes = FALSE)))
  stopifnot(all(q$epu_reference_0_100[is.finite(q$epu_only_z)] >= 0),
            all(q$epu_reference_0_100[is.finite(q$epu_only_z)] <= 100))
  flagged <- read_required_csv("data/raw/epu_quality_flags.csv", c("date", "status"))
  if (any(flagged$date == "2026-09-01" & flagged$status == "quarantine"))
    stopifnot(!is.finite(q$epu_only_z[q$quarter == "2026Q3"]))
  if (any(is.finite(q$ciui_epu_wui_std))) {
    stopifnot(sum(is.finite(q$ciui_epu_wui_std[train])) == 64L,
              abs(mean(q$wui_can_z[train])) < 1e-10,
              abs(sd(q$wui_can_z[train])-1) < 1e-10)
    formula <- 0.5*q$epu_only_z + 0.5*q$wui_can_z
    used <- is.finite(q$ciui_epu_wui_raw)
    stopifnot(isTRUE(all.equal(q$ciui_epu_wui_raw[used], formula[used])))
    stopifnot(abs(sd(q$ciui_epu_wui_std[train])-1) < 1e-10)
    stopifnot(isTRUE(all.equal(q$ciui_epu_wui_0_100[used],
                             100*plogis(q$ciui_epu_wui_std[used] / 1.5))))
    stopifnot(all(q$ciui_epu_wui_0_100[used] >= 0),
              all(q$ciui_epu_wui_0_100[used] <= 100),
              file.exists("output/figures/10_CIUI_weight_sensitivity.png"))
    if (file.exists("data/raw/external_candidates/wuican_fred_table_2026-07-31_unreviewed.csv") &&
        !file.exists("data/raw/external_candidates/wuican_quarterly_approved.csv")) {
      stopifnot(abs(mean(q$wui_log1p[train]) - 0.14572198078825) < 1e-6,
                abs(sd(q$wui_log1p[train]) - 0.11353645058614) < 1e-6)
    }
  } else {
    stopifnot(all(is.na(q$ciui_epu_wui_0_100)))
  }
  # Canadian VIXI cannot silently be replaced with the US volatility index.
  vixi <- read_candidate_component("data/raw/canadian_vixi_quarterly.csv", "vixi_mean")
  if (!nrow(vixi)) stopifnot(all(is.na(q$ciui_canadian_core_z)))
  # Reject bad WUI from external data, including negative, duplicate
  # and missing calibration quarters (synthetic unit tests, not research inputs).
  test_quarters <- complete_quarters("2004Q1", "2019Q4")
  mock <- data.frame(quarter = test_quarters, value = seq_along(test_quarters))
  stopifnot(nrow(validate_wui(mock)) == 64L)
  duplicated <- rbind(mock, mock[1, , drop = FALSE])
  stopifnot(inherits(try(validate_wui(duplicated), silent = TRUE), "try-error"))
  invalid <- mock; invalid$value[10] <- -1
  stopifnot(inherits(try(validate_wui(invalid), silent = TRUE), "try-error"))
  invalid <- mock; invalid$value[10] <- NA_real_
  stopifnot(inherits(try(validate_wui(invalid), silent = TRUE), "try-error"))
  bt <- ciui_result$research_analysis$backtest
  if (nrow(bt)) stopifnot(all(bt$origin_quarter >= "2020Q1"))
  bridge <- read_required_csv("output/tables/ciui_equation2_bridge.csv",
                              c("quarter", "unc_original_epu_div100",
                                "unc_experimental_50_50_standardized",
                                "unc_experimental_lag1_z"))
  stopifnot(nrow(bridge) == nrow(q),
            isTRUE(all.equal(bridge$unc_original_epu_div100,
                             q$epu_mean/100, check.attributes = FALSE)),
            file.exists("output/figures/ciui_equation2_uncertainty.png"))
  stopifnot(file.exists("output/CIUI_RESEARCH_REPORT.md"),
            file.exists("output/tables/ciui_latest_value_explained.csv"),
            file.exists("output/figures/01_CIUI_index.png"),
            file.exists("output/figures/11_CIUI_structural_breaks.png"),
            file.exists("output/tables/ciui_pseudo_oos_metrics.csv"))
  # Final presentation/reporting deliverables and score reconciliation.
  manifest <- read_required_csv("output/tables/figure_manifest.csv", "filename")
  stopifnot(nrow(manifest) >= 12L,
            all(file.exists(file.path("output/figures", manifest$filename))))
  dec <- read_required_csv("output/tables/ciui_quarterly_score_decomposition.csv",
                           c("quarter", "weighted_composite_raw",
                             "epu_score_point_contribution",
                             "wui_score_point_contribution",
                             "ciui_display_0_100", "complete_for_index"))
  assert_unique(dec$quarter, "score decomposition quarter")
  stopifnot(nrow(dec) == nrow(q))
  covered <- is.finite(dec$ciui_display_0_100)
  stopifnot(sum(covered) >= 64L,
            max(abs(50 + dec$epu_score_point_contribution[covered] +
                    dec$wui_score_point_contribution[covered] -
                    dec$ciui_display_0_100[covered])) < 1e-8,
            max(abs(dec$weighted_composite_raw[covered] -
                    q$ciui_epu_wui_raw[covered])) < 1e-10)
  team <- read_required_csv("data/processed/CIUI_FOR_TEAM.csv",
                            c("quarter","ciui_z", "ciui_z_lag1",
                              "ciui_score_0_100", "is_final_official_vixi_ciui"))
  stopifnot(nrow(team)==nrow(q),
            all(!team$is_final_official_vixi_ciui),
            max(abs(team$ciui_z[covered]-q$ciui_epu_wui_std[covered])) < 1e-10,
            file.exists("output/RUN_README.md"),
            file.exists("output/tables/ciui_release_checks.csv"))
  release <- read_required_csv("output/tables/ciui_release_checks.csv",
                               c("check","status","critical"))
  stopifnot(!any(release$status=="FAIL" & release$critical))

  cat("\nPASS: complete CIUI research integration tests.\n")
  invisible(TRUE)
}
test_ciui_full()
