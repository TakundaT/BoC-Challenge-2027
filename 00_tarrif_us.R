# =============================================================================
# 00_tarrif_us.R
# US effective tariff rate on imports from Canada (T^US), quarterly, in percent.
#
# Source: USITC DataWeb (dataweb.usitc.gov), US Imports for Consumption, HTS Items,
#         Country = Canada, all commodities, all programs, monthly, Jan 1997 onward.
#         Measures: Customs Value and Calculated Duties (US dollars, actual).
#
# Method: effective rate = 100 * Calculated Duties / Customs Value.
#         Monthly -> quarterly by ADDING duties and ADDING value within each
#         quarter (as the course slides instruct), then dividing.
#
# Used by: 01_equation_1A.R, 02_equation_1B.R, 03_equation_2.R
# =============================================================================

library(readxl)
library(dplyr)
library(zoo)

# File must be in the same folder as the R scripts. Change the name here if you
# renamed the download to something else.
tariff_file <- "USTarrifs.xlsx"

read_dataweb_sheet <- function(path, sheet, value_name) {
  read_excel(path, sheet = sheet, col_types = "text") %>%
    transmute(
      year  = suppressWarnings(as.numeric(Year)),
      month = suppressWarnings(as.numeric(Month)),
      !!value_name := suppressWarnings(as.numeric(.data[[sheet]]))
    ) %>%
    filter(!is.na(year), !is.na(month))      # drops the "Total:" row
}

build_tariff_us <- function(path = tariff_file,
                            start_q = as.yearqtr("1995 Q1"),
                            end_q   = as.yearqtr("2026 Q2")) {

  value <- read_dataweb_sheet(path, "Customs Value",     "value")
  duty  <- read_dataweb_sheet(path, "Calculated Duties", "duty")

  monthly <- inner_join(value, duty, by = c("year", "month")) %>%
    mutate(quarter = as.yearqtr(year + (month - 1) / 12))

  quarterly <- monthly %>%
    group_by(quarter) %>%
    summarise(
      n_months  = n(),
      value     = sum(value),
      duty      = sum(duty),
      .groups   = "drop"
    ) %>%
    mutate(tariff_us = 100 * duty / value)

  # A partial quarter (e.g. 2026 Q3 with only Jul-Aug) is NOT used in estimation,
  # but is printed so it can serve as the 2026 Q3 "same tariff" forecast input.
  partial <- quarterly %>% filter(n_months < 3)
  if (nrow(partial) > 0) {
    cat("\nPartial-quarter T^US (not used in estimation):\n")
    print(partial %>% mutate(quarter = format(quarter)) %>%
            select(quarter, n_months, tariff_us), n = Inf)
  }

  out <- tibble(quarter = seq(start_q, end_q, by = 0.25)) %>%
    left_join(quarterly %>% filter(n_months == 3) %>% select(quarter, tariff_us),
              by = "quarter")

  n_missing <- sum(is.na(out$tariff_us))
  if (n_missing > 0) {
    cat("\nNote:", n_missing, "quarter(s) have no T^US data (DataWeb starts 1997 Q1):",
        paste(format(out$quarter[is.na(out$tariff_us)]), collapse = ", "), "\n")
  }

  # Keep the partial quarter(s) attached so scripts can use them as forecast inputs
  attr(out, "partial") <- partial
  out
}

# Quick check when run on its own:
#   source("00_tarrif_us.R"); tail(build_tariff_us(), 10)