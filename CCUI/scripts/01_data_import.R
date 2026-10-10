# 01_data_import.R
# Purpose: load the raw CCUI dataset from a CSV file
# This script assumes your file is in CCUI/data/raw/

# Read a CSV file with the required columns:
# date, inflation_uncertainty, job_loss_expectations, consumer_confidence,
# forecast_disagreement, anxiety

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(lubridate)
  library(here)
})

read_ccui_data <- function(file_name = "sample_ccui_data.csv") {
  file_path <- file.path(here::here(), "CCUI", "data", "raw", file_name)

  if (!file.exists(file_path)) {
    stop("File not found: ", file_path, "\n",
         "Place your raw data in CCUI/data/raw/ and update the file name.")
  }

  df <- read_csv(file_path)

  required_cols <- c(
    "date",
    "inflation_uncertainty",
    "job_loss_expectations",
    "consumer_confidence",
    "forecast_disagreement",
    "anxiety"
  )

  missing_cols <- setdiff(required_cols, names(df))

  if (length(missing_cols) > 0) {
    stop("Missing required columns: ", paste(missing_cols, collapse = ", "))
  }

  df <- df %>%
    mutate(
      date = as.Date(date),
      inflation_uncertainty = as.numeric(inflation_uncertainty),
      job_loss_expectations = as.numeric(job_loss_expectations),
      consumer_confidence = as.numeric(consumer_confidence),
      forecast_disagreement = as.numeric(forecast_disagreement),
      anxiety = as.numeric(anxiety)
    )

  return(df)
}

# Example usage
# raw_df <- read_ccui_data("sample_ccui_data.csv")
# print(head(raw_df))
