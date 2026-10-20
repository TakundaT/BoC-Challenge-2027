# One-command basic tests (no extra R packages):
# From CIUI root: source("tests/test_ciui.R")
# From team root: source("CIUI/tests/test_ciui.R")
test_ciui <- function() {
  old <- getwd()
  on.exit(setwd(old), add = TRUE)
  if (!file.exists("scripts/00_helpers.R") &&
      file.exists("CIUI/scripts/00_helpers.R")) setwd("CIUI")
  if (!file.exists("scripts/00_helpers.R")) stop("Run from CIUI or repo root.")
  source("scripts/00_helpers.R", local = environment())
  source("scripts/02_process_data.R", local = environment())
  source("scripts/03_construct_ciui.R", local = environment())
  source("scripts/04_validate.R", local = environment())
  source("scripts/05_analysis.R", local = environment())
  q <- process_quarterly_inputs()
  result <- construct_ciui(q)
  checks <- validate_ciui(result$index, result$calibration)
  stopifnot(
    nrow(result$calibration) == 2L,
    sum(q$quarter == "2004Q1") == 1L,
    is_quarterly_contiguous(q$quarter),
    all(checks$passes),
    any(is.finite(q$BOS_INV)),
    any(is.finite(q$real_business_nr_tangible_qoq_log_pct)),
    identical(quarter_key(as.Date("2020-02-15")), "2020Q1")
  )
  tmp <- tempfile(fileext = ".csv")
  flag <- tempfile(fileext = ".csv")
  write.csv(data.frame(date = c("2025-01-01", "2025-02-01"),
                       epu = c(100, 125)), tmp, row.names = FALSE)
  write.csv(data.frame(date = character(), status = character(),
                       reason = character()), flag, row.names = FALSE)
  partial <- build_epu_quarterly(tmp, flags_path = flag)
  stopifnot(nrow(partial) == 1L, partial$epu_months == 2L,
            is.na(partial$epu_mean))
  # Duplicate months must hard fail rather than average twice.
  write.csv(data.frame(date = c("2025-01-01", "2025-01-01"),
                       epu = c(100, 125)), tmp, row.names = FALSE)
  stopifnot(inherits(try(build_epu_quarterly(tmp, flag),
                         silent = TRUE), "try-error"))
  unlink(c(tmp, flag))
  # If the candidate files are still blank, the Canadian CIUI must be NA.
  vixi <- read_candidate_component("data/raw/canadian_vixi_quarterly.csv", "vixi_mean")
  blp <- read_candidate_component("data/raw/blp_subjective_uncertainty_quarterly.csv", "blp_sd")
  if (!nrow(vixi)) stopifnot(all(is.na(result$index$ciui_canadian_core_z)))
  if (!nrow(vixi) || !nrow(blp))
    stopifnot(all(is.na(result$index$ciui_canadian_extended_z)))
  # Known fixed train-period reference mean & standard deviation.
  stopifnot(abs(result$calibration$mean[1] - 5.0114944179638075) < 1e-5)
  # Investment outcomes must not enter the composite prototype equation.
  stopifnot(all.equal(result$index$external_equal,
                      0.5 * result$index$epu_only_z +
                      0.5 * result$index$us_vix_external_z,
                      check.attributes = FALSE))
  cat("PASS: CIUI data processing, reference reproduction, missingness, and guards.\n")
  invisible(TRUE)
}
test_ciui()
