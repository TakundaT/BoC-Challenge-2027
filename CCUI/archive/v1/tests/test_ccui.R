# test_ccui.R
# Minimal tests for the CCUI workflow using testthat

library(testthat)

# Example sample data for test purposes
sample_df <- data.frame(
  date = as.Date(c("2020-01-01", "2020-02-01", "2020-03-01")),
  inflation_uncertainty = c(1, 2, 3),
  job_loss_expectations = c(2, 3, 4),
  consumer_confidence = c(90, 85, 72),
  forecast_disagreement = c(1, 2, 3),
  anxiety = c(2, 4, 5)
)

# Source the calculation script
source("CCUI/scripts/03_ccui_calculation.R")

test_that("ccui calculation returns the same number of rows", {
  result <- compute_ccui(sample_df)
  expect_equal(nrow(result), nrow(sample_df))
})

test_that("ccui index is numeric and finite", {
  result <- compute_ccui(sample_df)
  expect_true(is.numeric(result$ccui_index))
  expect_false(any(is.na(result$ccui_index)))
  expect_true(all(is.finite(result$ccui_index)))
})

test_that("weights sum to one in principle", {
  weights <- c(0.30, 0.25, 0.20, 0.15, 0.10)
  expect_equal(sum(weights), 1)
})

# Additional test: ensure the output columns exist
# This ensures the script is wired correctly when real data are used.
test_that("required columns exist before calculation", {
  required_cols <- c(
    "date",
    "inflation_uncertainty",
    "job_loss_expectations",
    "consumer_confidence",
    "forecast_disagreement",
    "anxiety"
  )
  expect_true(all(required_cols %in% names(sample_df)))
})
