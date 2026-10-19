# CIUI offline/reproducible research run. From CIUI/RStudio:
# source("run_pipeline.R")
# From repository root: source("CIUI/run_pipeline.R")
run_ciui <- function() {
  original <- getwd()
  on.exit(setwd(original), add = TRUE)
  if (!file.exists("scripts/00_helpers.R") &&
      file.exists("CIUI/scripts/00_helpers.R")) setwd("CIUI")
  if (!file.exists("scripts/00_helpers.R"))
    stop("Open CIUC_Final/CIUC_Final.Rproj (or run from the project folder).")
  # Prevent stale success markers and old figure files from being mistaken
  # for outputs of this execution.
  unlink("output/TEST_STATUS.txt")
  unlink(c("output/RUN_README.md", "output/CIUI_RESEARCH_REPORT.md"))
  if (dir.exists("output/figures"))
    unlink(list.files("output/figures", pattern = "\\.png$", full.names = TRUE))
  for (name in c("00_helpers", "02_process_data", "03_construct_ciui",
                 "04_validate", "05_analysis", "06_visualize",
                 "07_wui", "08_experimental_index", "09_inference",
                 "10_figures_report", "11_equation2_bridge",
                 "12_final_figures", "13_final_reporting", "14_release_review",
                 "15_data_audit")) {
    source(file.path("scripts", paste0(name, ".R")), local = environment())
  }
  cat("\n========= CIUI / CANADIAN INVESTMENT UNCERTAINTY RESEARCH =========\n")
  cat("1/7 Importing independently verified workbook observations...\n")
  quarterly <- process_quarterly_inputs()
  cat("2/7 Reproducing original EPU, external-US-VIX, guarded VIXI/BLP formulas...\n")
  core <- construct_ciui(quarterly)
  cat("3/7 Checking against workbook calculations...\n")
  checks <- validate_ciui(core$index, core$calibration)
  cat("4/7 Loading reviewed or downloaded Canadian World Uncertainty Index...\n")
  extra <- construct_wui_experiment(core$index)
  validate_wui_research_reference(extra$index)
  cat("    WUI status: ", extra$status, "\n", sep = "")
  cat("5/7 Original exploratory diagnostics + new CCUI-style analyses...\n")
  original_analysis <- analyze_ciui(extra$index)
  new_analysis <- run_ciui_research_analysis(extra$index, extra$status)
  cat("6/7 Exporting figures, interpretations and presentation tables...\n")
  plot_ciui_final(extra$index, new_analysis)
  export_equation2_bridge(extra$index)
  release_review_tables(extra$index, new_analysis)
  audit_staged_data_updates()
  write_ciui_final_report(extra$index, checks, new_analysis)
  cat("7/7 Complete. Open output/CIUI_RESEARCH_REPORT.md\n")
  cat("IMPORTANT: final official Canadian CIUI remains unavailable without VIXI.\n")
  invisible(list(index = extra$index, calibration = core$calibration,
                 checks = checks, original_analysis = original_analysis,
                 research_analysis = new_analysis, wui_status = extra$status))
}
ciui_result <- run_ciui()
