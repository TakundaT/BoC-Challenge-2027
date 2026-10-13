# =============================================================================
# 00_tariff_can.R
# Canadian effective tariff rate on imports from the US (T^CAN), quarterly, %.
#
# Why it is built this way: Canada does not publish customs duties collected
# by country of origin, so T^CAN cannot be downloaded directly like T^US.
# Instead it is measured from the jump in total customs duties after Canada's
# counter-tariffs on US goods began (March 4, 2025):
#
#   1. Baseline: before the counter-tariffs, duties were a stable share of
#      total imports. r0 = duties / total imports, Jan 2024 to Feb 2025.
#   2. Counter-tariff duties each month = duties - r0 x total imports.
#   3. T^CAN (quarter) = 100 x sum(counter-tariff duties) / sum(imports from US)
#
# Before 2025 Q1, T^CAN = 0: the Canada-US Free Trade Agreement removed
# tariffs between the two countries by 1998, and NAFTA/CUSMA kept them at 0.
#
# Check: counter-tariff duties summed over Mar 2025 to Feb 2026 should be
# close to the $4.3B net surtax that Finance Canada reports (Spring Economic
# Update 2026, Annex 1). The script prints this total.
#
# Data:
#   CANCustomsDuties.xlsx  Fiscal Monitor, Table 2, "Customs import duties",
#                          monthly, $ millions (in the working directory)
#   StatCan 12-10-0011-01  monthly merchandise imports by trading partner,
#                          customs basis, unadjusted (to match the duties)
#
# Used by: 04_equation_3.R, 05_equation_4.R
# =============================================================================

library(readxl)
library(dplyr)
library(zoo)
library(cansim)
library(janitor)

duties_file    <- "CANCustomsDuties.xlsx"
baseline_start <- as.yearmon("Jan 2024")
baseline_end   <- as.yearmon("Feb 2025")
tariffs_start  <- as.yearmon("Mar 2025")   # counter-tariffs began March 4, 2025

get_monthly_imports <- function() {
  raw <- get_cansim("12-10-0011-01") %>% clean_names()

  cols <- c("trade", "basis", "seasonal_adjustment", "principal_trading_partners")
  missing_cols <- setdiff(cols, names(raw))
  if (length(missing_cols) > 0) {
    print(names(raw))
    stop("12-10-0011: expected columns not found: ", paste(missing_cols, collapse = ", "))
  }

  imp <- raw %>%
    mutate(across(all_of(cols), as.character)) %>%
    filter(
      trade == "Import",
      grepl("^customs", basis, ignore.case = TRUE),
      grepl("^unadjusted", seasonal_adjustment, ignore.case = TRUE),
      principal_trading_partners %in% c("All countries", "United States")
    )

  if (nrow(imp) == 0) {
    cat("No rows matched. Labels in 12-10-0011:\n")
    for (cl in cols) { cat(cl, ":\n"); print(unique(raw[[cl]])) }
    stop("Adjust the filter labels in get_monthly_imports()")
  }

  imp %>%
    transmute(
      month   = as.yearmon(ref_date, "%Y-%m"),
      partner = if_else(principal_trading_partners == "United States", "imports_us", "imports_total"),
      value
    ) %>%
    tidyr::pivot_wider(names_from = partner, values_from = value)
}

build_tariff_can <- function(path = duties_file,
                             start_q = as.yearqtr("1995 Q1"),
                             end_q   = as.yearqtr("2026 Q2")) {

  duties <- read_excel(path, sheet = "duties_monthly") %>%
    transmute(month = as.yearmon(year + (month - 1) / 12),
              duties = as.numeric(customs_import_duties_cad_millions))

  monthly <- duties %>%
    inner_join(get_monthly_imports(), by = "month") %>%
    arrange(month)

  base <- monthly %>% filter(month >= baseline_start, month <= baseline_end)
  r0 <- sum(base$duties) / sum(base$imports_total)
  cat(sprintf("\nT^CAN baseline: duties = %.3f%% of total imports (%s to %s, %d months)\n",
              100 * r0, format(baseline_start), format(baseline_end), nrow(base)))

  monthly <- monthly %>%
    mutate(ct_duties = if_else(month >= tariffs_start,
                               duties - r0 * imports_total, 0))

  check <- monthly %>% filter(month >= as.yearmon("Mar 2025"), month <= as.yearmon("Feb 2026"))
  cat(sprintf("Counter-tariff duties, Mar 2025 to Feb 2026: $%.2fB (Finance Canada net surtax: $4.3B)\n",
              sum(check$ct_duties) / 1000))

  quarterly <- monthly %>%
    filter(month >= as.yearmon("Jan 2025")) %>%
    mutate(quarter = as.yearqtr(month)) %>%
    group_by(quarter) %>%
    summarise(n_months   = n(),
              ct_duties  = sum(ct_duties),
              imports_us = sum(imports_us),
              .groups = "drop") %>%
    mutate(tariff_can = 100 * ct_duties / imports_us)

  partial <- quarterly %>% filter(n_months < 3)
  if (nrow(partial) > 0) {
    cat("\nPartial-quarter T^CAN (not used in estimation):\n")
    print(partial %>% mutate(quarter = format(quarter)) %>%
            select(quarter, n_months, tariff_can))
  }

  out <- tibble(quarter = seq(start_q, end_q, by = 0.25)) %>%
    left_join(quarterly %>% filter(n_months == 3) %>% select(quarter, tariff_can),
              by = "quarter") %>%
    mutate(tariff_can = if_else(quarter <= as.yearqtr("2024 Q4"), 0, tariff_can))

  n_missing <- sum(is.na(out$tariff_can))
  if (n_missing > 0) {
    cat("\nNote: no T^CAN data for:",
        paste(format(out$quarter[is.na(out$tariff_can)]), collapse = ", "),
        "\nAdd the newest Fiscal Monitor months to", path, "\n")
  }

  attr(out, "partial") <- partial
  # Imports from the US over the latest 12 months (C$ millions), used to
  # turn a tariff on a given value of goods into a rate for forecast scenarios
  last12 <- tail(monthly %>% filter(!is.na(imports_us)), 12)
  attr(out, "imports_us_last12") <- sum(last12$imports_us)
  cat(sprintf("Imports from the US, %s to %s: C$%.1fB\n",
              format(min(last12$month)), format(max(last12$month)),
              sum(last12$imports_us) / 1000))
  out
}

# Quick check when run on its own:
#   source("00_tariff_can.R"); tail(build_tariff_can(), 8)