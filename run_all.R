# ============================================================
# ECON 4N03 - Bank of Canada Governor's Challenge
# Runs Equations 1 to 7 in order, 2026 Q3 to 2027 Q2 forecasts.
#
# Order matters: each equation saves its forecast path to forecasts/*.csv
# and the later equations read those files.
#   01 to 05 (Equations 1A, 1B, 2, 3, 4) -> forecasts/eq1a, eq1b, eq2, eq3, eq4a, eq4b
#   06  (Equation 5) reads them               -> forecasts/eq5.csv (output gap)
#   07  (Equation 6, household-expectations comparison model)
#                                             -> forecasts/eq6_household.csv
#   07b (core-inflation robustness, reuses 07) -> results/eq6/core_forecasts.csv
#   07e (Equation 6, SELECTED model: two lags, business expectations)
#                                             -> forecasts/eq6.csv (main inflation path)
#   08  (Equation 7) reads eq5, eq6, core     -> forecasts/eq7.csv (policy rate)
#   09  three-year projection: runs Equations 2, 3, 5, 6 and 7 together
#       from 2027 Q3 to 2029 Q2, using the models 03 to 08 save
#                                             -> forecasts/projection_2029.csv
#
# Equations 2 and 3 need 2026 Q4 and 2027 Q1 inflation for the 2027 real
# rate gaps, but inflation comes later in the chain. So the chain runs
# twice: pass 2 reruns everything that depends on inflation, using the
# inflation path saved in pass 1. Equations 1A, 1B and 4 don't depend on
# inflation, so they run once.
#
# Needs Lara's Equation 6 files in the repo: data/eq6_quarterly_extended.csv,
# data/eq6_selected_forecast_inputs.csv and results/eq6_history/ (from the
# eq6_baseline_ready package).
#
# Run from the repository root:
#   source("run_all.R")
# ============================================================

run <- function(f) {
  cat("\n\n######################################## ", f,
      " ########################################\n", sep = "")
  graphics.off()
  source(f)
}

cat("\n================================ PASS 1 ================================\n")
for (f in c("01_equation_1A.R", "02_equation_1B.R", "03_equation_2.R",
            "04_equation_3.R", "05_equation_4.R", "06_equation_5.R",
            "07_equation_6.R", "07b_equation_6_core.R",
            "07e_equation_6_selected_path.R", "08_equation_7.R")) run(f)

cat("\n========== PASS 2 (2027 real rate gaps use the pass-1 inflation path) ==========\n")
for (f in c("03_equation_2.R", "04_equation_3.R", "06_equation_5.R",
            "07_equation_6.R", "07b_equation_6_core.R",
            "07e_equation_6_selected_path.R", "08_equation_7.R")) run(f)

cat("\n========== THREE-YEAR PROJECTION (2027 Q3 to 2029 Q2) ==========\n")
run("09_projection_2029.R")

graphics.off()
cat("\n\nDone. Final forecast paths are in forecasts/ (pass 2 results).\n")
