source("analysis/risk_scenarios/build_ccui_v2_realtime.R")
build_ccui_v2_realtime()

rscript <- Sys.which("Rscript")
if (!nzchar(rscript)) stop("Rscript is required to run the Eq. 3 workflow.", call. = FALSE)

status <- system2(rscript, "04_equation_3.R")
if (!is.null(status) && status != 0L) {
  stop("Equation 3 failed; scenario outputs were not generated.", call. = FALSE)
}

status <- system2(rscript, "analysis/risk_scenarios/run_uncertainty_scenarios.R")
if (!is.null(status) && status != 0L) {
  stop("Uncertainty scenario generation failed.", call. = FALSE)
}
