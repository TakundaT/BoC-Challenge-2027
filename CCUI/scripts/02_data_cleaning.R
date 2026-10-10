# 02_data_cleaning.R
# Purpose: clean and validate the CCUI components before constructing the index

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(lubridate)
})

clean_ccui_data <- function(df) {
  # Make sure the dataset is sorted by date
  df <- df %>%
    arrange(date)

  # Remove rows with missing date values
  df <- df %>%
    filter(!is.na(date))

  # Replace missing values in component columns with NA, then inspect
  # For a workflow project, you can choose to either drop or interpolate missing values.
  df <- df %>%
    mutate(
      inflation_uncertainty = ifelse(is.na(inflation_uncertainty), NA_real_, inflation_uncertainty),
      job_loss_expectations = ifelse(is.na(job_loss_expectations), NA_real_, job_loss_expectations),
      consumer_confidence = ifelse(is.na(consumer_confidence), NA_real_, consumer_confidence),
      forecast_disagreement = ifelse(is.na(forecast_disagreement), NA_real_, forecast_disagreement),
      anxiety = ifelse(is.na(anxiety), NA_real_, anxiety)
    )

  # Drop rows where all component data are missing
  df <- df %>%
    filter(!if_all(c(
      inflation_uncertainty,
      job_loss_expectations,
      consumer_confidence,
      forecast_disagreement,
      anxiety
    ), is.na))

  # Optional: remove rows with too much missingness
  # Here we keep rows with any valid component values, but drop rows where the date is NA.

  # Print summary for monitoring
  cat("Rows in cleaned data:", nrow(df), "\n")
  cat("Missing values by variable:\n")
  print(colSums(is.na(df)))

  return(df)
}

# Example usage if you have created a raw data frame already:
# df_clean <- clean_ccui_data(raw_df)
# print(head(df_clean))
