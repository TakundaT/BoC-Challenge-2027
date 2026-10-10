# 03_ccui_calculation.R
# Purpose: build the index using standardized component series and the weighted formula

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
})

# Standardization helper
standardize_component <- function(x) {
  # Returns a z-score with mean 0 and SD 1.
  # If the series has no variation, it returns 0.
  x <- as.numeric(x)
  sd_x <- sd(x, na.rm = TRUE)
  if (is.na(sd_x) || sd_x == 0) {
    return(rep(0, length(x)))
  }
  return((x - mean(x, na.rm = TRUE)) / sd_x)
}

# Weights from the index definition
# CCUI(t) = 0.3 * inflation uncertainty + 0.25 * job loss expectations
#         + 0.2 * consumer confidence risk + 0.15 * forecast disagreement + 0.1 * anxiety

compute_ccui <- function(df) {
  df <- df %>%
    mutate(
      # Convert confidence into a measure of uncertainty: higher confidence = lower risk
      # Because higher confidence should reduce uncertainty, we invert the sign.
      consumer_confidence_risk = -standardize_component(consumer_confidence),
      inflation_uncertainty_std = standardize_component(inflation_uncertainty),
      job_loss_expectations_std = standardize_component(job_loss_expectations),
      forecast_disagreement_std = standardize_component(forecast_disagreement),
      anxiety_std = standardize_component(anxiety),
      ccui_raw = (
        0.30 * inflation_uncertainty_std +
        0.25 * job_loss_expectations_std +
        0.20 * consumer_confidence_risk +
        0.15 * forecast_disagreement_std +
        0.10 * anxiety_std
      )
    )

  # Rescale to a 0 to 100 index for readability and plotting
  min_val <- min(df$ccui_raw, na.rm = TRUE)
  max_val <- max(df$ccui_raw, na.rm = TRUE)

  df <- df %>%
    mutate(
      ccui_index = ifelse(
        max_val == min_val,
        50,
        100 * (ccui_raw - min_val) / (max_val - min_val)
      )
    )

  return(df)
}

# Example usage:
# ccui_df <- compute_ccui(df_clean)
# print(head(ccui_df %>% select(date, ccui_raw, ccui_index)))
