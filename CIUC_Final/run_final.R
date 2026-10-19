# CIUC_Final -- one command, fully offline/reproducible.
# RStudio Console: source("run_final.R")
# Exit on numerical/source/plot/report/test error. Requires base R only.
run_final <- function() {
  old <- getwd()
  on.exit(setwd(old), add = TRUE)
  if (!file.exists("scripts/00_helpers.R") &&
      file.exists("CIUC_Final/scripts/00_helpers.R")) setwd("CIUC_Final")
  if (!file.exists("scripts/00_helpers.R")) stop("Open CIUC_Final.Rproj.")
  cat("\nCIUI FINAL RESEARCH RUN - frozen source snapshots\n")
  source("run_pipeline.R", local = environment())
  source("tests/test_ciui_full.R", local = environment())
  stopifnot(file.exists("output/RUN_README.md"),
            file.exists("data/processed/CIUI_FOR_TEAM.csv"))
  writeLines(c(paste("Completed:",format(Sys.time(), "%Y-%m-%d %H:%M %Z")),
               "Index: EPU/WUICAN 50/50 research proxy, not VIXI-based official CIUI.",
               "Model calculations and automated tests passed in this R session.",
               "Read output/RUN_README.md and output/tables/ciui_release_checks.csv."),
             "output/TEST_STATUS.txt")
  cat("\nSUCCESS: CIUI outputs and tests finished.\n",
      "Read output/RUN_README.md for the exact latest value and data sources.\n")
  invisible(TRUE)
}
run_final()
