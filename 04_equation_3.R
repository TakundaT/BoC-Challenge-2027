# ============================================================
# ECON 4N03 - Bank of Canada Governor's Challenge
# Equation 3: Real Household Consumption
#
#   dln C_t = k0 + k1 dln Y_t^disp - k2 (r_{t-1} - r*_{t-1}) - k3 UNC_t
#             - k4 T_t^CAN + k5 dln C_{t-1} + e_t
#
# C      = real household final consumption expenditure
# Y^disp = real household disposable income
#          (nominal disposable income / consumption deflator)
# r, r*  = real rate and neutral real rate, built as in Equation 2
# UNC    = Economic Policy Uncertainty index for Canada
# T^CAN  = Canada's tariff rate on imports from the US (counter-tariffs).
#          Effective rate from customs duties (00_tariff_can.R, Step 1.6).
#
# Same nine steps as Equations 1A, 1B and 2.
# ============================================================

# ------------------------------------------------------------
# DATA SOURCES (every series used in this script)
# ------------------------------------------------------------
# National accounts, expenditure-based (quarterly)
#   Source: Statistics Canada table 36-10-0104-01, seasonally adjusted at annual rates
#   Link:   https://www150.statcan.gc.ca/t1/tbl1/en/tv.action?pid=3610010401
#   Use:    'Household final consumption expenditure', current and chained 2017 $ (real C and deflator)
# Household disposable income
#   Source: Statistics Canada table 36-10-0112-01
#   Link:   https://www150.statcan.gc.ca/t1/tbl1/en/tv.action?pid=3610011201
#   Use:    deflated by the consumption deflator
# Overnight interest rate (monthly)
#   Source: OECD via FRED, IRSTCI01CAM156N (call money/interbank rate, %)
#   Link:   https://fred.stlouisfed.org/series/IRSTCI01CAM156N
#   Use:    quarterly average
# Consumer Price Index, all-items, Canada (monthly)
#   Source: Statistics Canada table 18-10-0004-01
#   Link:   https://www150.statcan.gc.ca/t1/tbl1/en/tv.action?pid=1810000401
#   Use:    quarterly average, year-over-year % change
# Economic Policy Uncertainty index, Canada (monthly)
#   Source: Baker, Bloom and Davis via FRED, CANEPUINDXM
#   Link:   https://fred.stlouisfed.org/series/CANEPUINDXM
#   Use:    quarterly average / 100
# Canadian tariff on US goods (T^CAN)
#   Source: Finance Canada, The Fiscal Monitor, Table 2, 'Customs import duties', monthly, $ millions. Saved as CANCustomsDuties.xlsx (issue link on every row)
#   Link:   https://www.canada.ca/en/department-finance/services/publications/fiscal-monitor.html
#   Use:    duties above the pre-March-2025 share of imports / imports from US, quarterly; 0 before 2025 (00_tariff_can.R)
# Monthly imports, all countries and United States (for T^CAN)
#   Source: Statistics Canada table 12-10-0011-01, customs basis, unadjusted
#   Link:   https://www150.statcan.gc.ca/t1/tbl1/en/tv.action?pid=1210001101
#   Use:    denominator of T^CAN (00_tariff_can.R)
# FORECAST INPUTS (Step 9)
#   2026 Q3 overnight rate, EPU: FRED monthly series above, average of the
#     Q3 months published; CPI: StatCan 18-10-0004 Q3 months vs 2025
#   Real disposable income Q3/Q4: TD Economics forecast tables, Sept 2026
#     (4.8% and 2.7% annualized) https://economics.td.com/ca-forecast-tables
#   EPU Q4: held at Q3 (random-walk forecast)
#   T^CAN Q3: Fiscal Monitor July 2026 via 00_tariff_can.R; Q4 scenarios
#     use the Sept 8, 2026 surtax list (Finance Canada) and the 2025
#     net/gross surtax ratio (Spring Economic Update 2026); see Step 9
# ------------------------------------------------------------


# Run once per computer, then leave commented out
# install.packages(c("cansim", "tidyverse", "janitor", "zoo",
#                    "quantmod", "tseries", "lmtest", "sandwich"))

library(cansim)
library(tidyverse)
library(janitor)
library(zoo)
library(quantmod)
library(tseries)   # ADF unit root tests
library(lmtest)    # bgtest(), bptest(), coeftest()
library(sandwich)  # Newey-West (HAC) standard errors

# Save StatCan downloads to disk so reruns don't depend on StatCan's server.
# Delete the cansim_cache folder to force fresh data.
dir.create("cansim_cache", showWarnings = FALSE)
options(cansim.cache_path = "cansim_cache")

start_q <- as.yearqtr("1995 Q1")
end_q   <- as.yearqtr("2026 Q2")

# COVID impulse dummies: one dummy per quarter from 2020 Q2 to 2022 Q2
# (9 quarters). Each equals 1 in its own quarter and 0 otherwise, so every
# pandemic-period quarter gets its own intercept and none of them shapes
# the other coefficients. All are set to 0 in the forecast.
covid_q <- seq(as.yearqtr("2020 Q2"), as.yearqtr("2022 Q2"), by = 0.25)
covid_dummies <- paste0("d_", format(covid_q, "%Yq%q"))      # d_2020q2 ... d_2022q2
covid_dummy_exprs <- setNames(
  lapply(covid_q, function(q) rlang::expr(as.numeric(quarter == !!q))), covid_dummies)
covid_zero  <- setNames(as.list(rep(0, length(covid_dummies))), covid_dummies)
covid_terms <- paste(covid_dummies, collapse = " + ")

to_quarter <- function(ref_date) {
  as.yearqtr(as.yearmon(ref_date, "%Y-%m"))
}

fred_monthly_to_quarterly <- function(code, name) {
  x <- getSymbols(code, src = "FRED", auto.assign = FALSE)
  tibble(date = index(x), value = as.numeric(x[, 1])) %>%
    mutate(quarter = as.yearqtr(date)) %>%
    group_by(quarter) %>%
    summarise(value = mean(value, na.rm = TRUE), n_months = n(), .groups = "drop") %>%
    filter(n_months == 3) %>%
    select(quarter, !!name := value)
}

# Stop with a helpful list if a StatCan label is not found
check_label <- function(label, available, pattern) {
  if (!label %in% available) {
    cat("\nLabel not found: '", label, "'. Candidates:\n", sep = "")
    print(available[grepl(pattern, available, ignore.case = TRUE)])
    stop("Set the label at the top of this step to one printed above")
  }
}

# ============================================================
# STEP 1: DATA COLLECTION
# ============================================================

# ------------------------------------------------------------
# 1.1 Real consumption and the consumption deflator (StatCan 36-10-0104)
#     Chained (2017) dollars and current dollars, SAAR.
#     Deflator = 100 * current / chained.
# ------------------------------------------------------------

gdp_raw <- get_cansim("36-10-0104-01") %>%
  clean_names() %>%
  mutate(estimates = as.character(estimates))

consumption_label <- "Household final consumption expenditure"
check_label(consumption_label, unique(gdp_raw$estimates), "household|consumption")

consumption <- gdp_raw %>%
  filter(
    estimates == consumption_label,
    seasonal_adjustment == "Seasonally adjusted at annual rates",
    prices %in% c("Current prices", "Chained (2017) dollars")
  ) %>%
  transmute(quarter = to_quarter(ref_date), prices, value) %>%
  pivot_wider(names_from = prices, values_from = value) %>%
  transmute(
    quarter,
    c_real         = `Chained (2017) dollars`,
    c_deflator     = 100 * `Current prices` / `Chained (2017) dollars`
  ) %>%
  filter(quarter >= start_q, quarter <= end_q)

print(consumption %>% count(quarter) %>% filter(n > 1))

# ------------------------------------------------------------
# 1.2 Household disposable income (StatCan 36-10-0112), nominal, SAAR
#     Real disposable income = nominal / consumption deflator
# ------------------------------------------------------------

hh_raw <- get_cansim("36-10-0112-01") %>%
  clean_names() %>%
  mutate(estimates = as.character(estimates))

disposable_label <- "Household disposable income"
check_label(disposable_label, unique(hh_raw$estimates), "disposable")

disposable_income <- hh_raw %>%
  filter(
    estimates == disposable_label,
    seasonal_adjustment == "Seasonally adjusted at annual rates"
  ) %>%
  transmute(quarter = to_quarter(ref_date), ydisp_nominal = value) %>%
  filter(quarter >= start_q, quarter <= end_q)

print(disposable_income %>% count(quarter) %>% filter(n > 1))

# ------------------------------------------------------------
# 1.3 Real interest rate gap (same construction as Equation 2)
#     r = overnight rate - y/y CPI inflation; r* = HP trend of r
# ------------------------------------------------------------

policy_rate <- fred_monthly_to_quarterly("IRSTCI01CAM156N", "i_nominal")

cpi <- get_cansim("18-10-0004-01") %>%
  clean_names() %>%
  filter(
    as.character(geo) == "Canada",
    as.character(products_and_product_groups) == "All-items"
  ) %>%
  transmute(quarter = as.yearqtr(as.yearmon(ref_date, "%Y-%m")), value) %>%
  group_by(quarter) %>%
  summarise(cpi = mean(value), n_months = n(), .groups = "drop") %>%
  filter(n_months == 3) %>%
  arrange(quarter) %>%
  mutate(inflation = 100 * (cpi / dplyr::lag(cpi, 4) - 1)) %>%
  select(quarter, inflation)

r_star_method   <- "hp"     # "hp" or "constant"; keep the same choice as Equation 2
r_star_constant <- 0.75

hp_trend <- function(y, lambda = 1600) {
  n <- length(y)
  D <- diff(diag(n), differences = 2)
  as.numeric(solve(diag(n) + lambda * crossprod(D), y))
}

real_rate <- policy_rate %>%
  inner_join(cpi, by = "quarter") %>%
  arrange(quarter) %>%
  mutate(r_real = i_nominal - inflation) %>%
  filter(quarter >= start_q, quarter <= end_q, !is.na(r_real)) %>%
  mutate(
    r_star = if (r_star_method == "hp") hp_trend(r_real) else r_star_constant,
    r_gap  = r_real - r_star
  )

# ------------------------------------------------------------
# 1.4 Uncertainty: EPU index for Canada (FRED CANEPUINDXM) / 100
# ------------------------------------------------------------

uncertainty <- fred_monthly_to_quarterly("CANEPUINDXM", "epu") %>%
  mutate(unc = epu / 100) %>%
  filter(quarter >= start_q, quarter <= end_q)

# ------------------------------------------------------------
# 1.5 (Equation 3 uses Canada's tariff, not the US tariff)
# ------------------------------------------------------------

# ------------------------------------------------------------
# 1.6 Canadian effective tariff on imports from the US (%), T^CAN
#     Built by 00_tariff_can.R from CANCustomsDuties.xlsx (Fiscal Monitor
#     customs import duties) and StatCan 12-10-0011 monthly imports.
#     0 before 2025 (CUSFTA/NAFTA/CUSMA); from 2025 Q1 = counter-tariff
#     duties / imports from the US. Same block in 04 and 05.
# ------------------------------------------------------------

source("00_tariff_can.R")
tariff_can <- build_tariff_can(start_q = start_q, end_q = end_q)

cat("\n===== T^CAN, last 8 quarters =====\n")
print(tail(tariff_can, 8))

# ------------------------------------------------------------
# 1.7 Combine
# ------------------------------------------------------------

eq3_raw <- consumption %>%
  left_join(disposable_income, by = "quarter") %>%
  mutate(ydisp_real = ydisp_nominal / (c_deflator / 100)) %>%
  left_join(real_rate %>% select(quarter, r_real, r_star, r_gap), by = "quarter") %>%
  left_join(uncertainty, by = "quarter") %>%
  left_join(tariff_can, by = "quarter") %>%
  arrange(quarter)

glimpse(eq3_raw)
print(head(eq3_raw, 6))
print(tail(eq3_raw, 10))
print(colSums(is.na(eq3_raw)))
print(range(eq3_raw$quarter))

# ============================================================
# STEP 2: PLOT THE DATA
# ============================================================

sample_label <- paste(range(eq3_raw$quarter), collapse = " to ")

base_plot <- function(data, yvar, title, ylab) {
  ggplot(data, aes(x = quarter, y = {{ yvar }})) +
    geom_line(linewidth = 0.7) +
    scale_x_yearqtr(format = "%Y") +
    labs(title = title, subtitle = sample_label, x = "Quarter", y = ylab) +
    theme_minimal()
}

p_levels <- eq3_raw %>%
  select(quarter, `Real consumption` = c_real, `Real disposable income` = ydisp_real) %>%
  pivot_longer(-quarter, names_to = "series", values_to = "value") %>%
  ggplot(aes(x = quarter, y = value, linetype = series)) +
  geom_line(linewidth = 0.7) +
  scale_x_yearqtr(format = "%Y") +
  labs(title = "Real Household Consumption and Real Disposable Income",
       subtitle = sample_label, x = "Quarter",
       y = "Millions of 2017 CAD (annual rate)", linetype = NULL) +
  theme_minimal() +
  theme(legend.position = "bottom")
print(p_levels)

p_saving <- eq3_raw %>%
  mutate(saving_rate = 100 * (1 - c_real / ydisp_real)) %>%
  base_plot(saving_rate, "Disposable Income Not Spent on Consumption",
            "% of disposable income") +
  labs(caption = "Not the official saving rate: excludes StatCan's pension-entitlement adjustment, so it runs below it")
print(p_saving)

p_growth <- eq3_raw %>%
  arrange(quarter) %>%
  transmute(
    quarter,
    `dln real consumption`        = log(c_real) - dplyr::lag(log(c_real)),
    `dln real disposable income`  = log(ydisp_real) - dplyr::lag(log(ydisp_real))
  ) %>%
  pivot_longer(-quarter, names_to = "variable", values_to = "value") %>%
  ggplot(aes(x = quarter, y = value)) +
  geom_hline(yintercept = 0, colour = "grey60") +
  geom_line(linewidth = 0.6) +
  scale_x_yearqtr(format = "%Y") +
  facet_wrap(~ variable, ncol = 1, scales = "free_y") +
  labs(title = "Equation 3 Variables in Log Differences",
       subtitle = sample_label, x = "Quarter", y = "Quarterly log change") +
  theme_minimal()
print(p_growth)

dir.create("plots", showWarnings = FALSE)
ggsave("plots/3_2A_consumption_income.png", p_levels, width = 8, height = 5, dpi = 300)
ggsave("plots/3_2B_saving_rate.png",        p_saving, width = 8, height = 5, dpi = 300)
ggsave("plots/3_2C_growth.png",             p_growth, width = 8, height = 7, dpi = 300)

# ============================================================
# STEPS 4 AND 5: TRANSFORM AND CONSTRUCT LAGS
# ============================================================

eq3 <- eq3_raw %>%
  arrange(quarter) %>%
  mutate(
    ln_c     = log(c_real),
    ln_ydisp = log(ydisp_real),

    dln_c     = ln_c - dplyr::lag(ln_c),
    dln_ydisp = ln_ydisp - dplyr::lag(ln_ydisp),

    # Log change in uncertainty (EPU level is I(1)); about the % change / 100
    d_unc = log(unc) - dplyr::lag(log(unc)),

    # Smoothed income growth: average of the last 4 quarters.
    # Quarterly disposable income is noisy (tax timing, transfers),
    # while households smooth spending, so they may respond to the
    # trend in income rather than each quarter's change.
    dln_ydisp_ma4 = (dln_ydisp + dplyr::lag(dln_ydisp, 1) +
                     dplyr::lag(dln_ydisp, 2) + dplyr::lag(dln_ydisp, 3)) / 4,

    r_gap_lag1 = dplyr::lag(r_gap),
    dln_c_lag1 = dplyr::lag(dln_c),

    # COVID impulse dummies: collapse in 2020 Q2, rebound in 2020 Q3
    !!!covid_dummy_exprs,

    D_gfc   = as.numeric(quarter >= as.yearqtr("2009 Q1")),
    D_covid = as.numeric(quarter >= as.yearqtr("2020 Q1") &
                         quarter <= as.yearqtr("2021 Q4"))
  )

# ============================================================
# STEP 3: TEST STATIONARITY (ADF)
# H0: unit root. Reject if p < 0.05. 0.01 means "0.01 or smaller".
# ============================================================

adf_p <- function(x) {
  suppressWarnings(adf.test(na.omit(x))$p.value)
}

adf_table <- tibble(
  variable     = c("ln_c", "ln_ydisp", "r_gap", "unc"),
  enters_as    = c("log difference", "log difference", "level", "level"),
  p_level      = map_dbl(variable, ~ adf_p(eq3[[.x]])),
  p_difference = map_dbl(variable, ~ adf_p(diff(na.omit(eq3[[.x]]))))
) %>%
  mutate(order = case_when(
    p_level < 0.05      ~ "I(0)",
    p_difference < 0.05 ~ "I(1)",
    TRUE                ~ "check"
  ))

cat("\n===== ADF unit root tests =====\n")
print(adf_table)

# ============================================================
# STEPS 6 AND 7: ESTIMATE WITH OLS AND RUN DIAGNOSTICS
# Expected signs: dln_ydisp (+), r_gap_lag1 (-), unc (-),
#                 tariff_can (-), dln_c_lag1 (0 to 1)
# ============================================================

# Include the Canadian tariff only once it has real data in the sample
tariff_in_model <- {
  t <- eq3$tariff_can[complete.cases(eq3[, c("dln_c", "dln_ydisp", "r_gap_lag1", "unc", "dln_c_lag1")])]
  t <- t[!is.na(t)]
  length(unique(t)) > 1
}
tariff_term <- if (tariff_in_model) " + tariff_can" else ""
if (!tariff_in_model) {
  cat("\n>>> T^CAN placeholder has no variation yet: it is LEFT OUT of the models below.\n",
      ">>> Fill in Step 1.6 and rerun to include it.\n", sep = "")
}

make_formula <- function(rhs) as.formula(paste("dln_c ~", rhs, tariff_term))

vif_manual <- function(model) {
  X <- model.matrix(model)[, -1, drop = FALSE]
  X <- X[, apply(X, 2, var) > 0, drop = FALSE]
  sapply(colnames(X), function(v) {
    r2 <- summary(lm(X[, v] ~ X[, colnames(X) != v, drop = FALSE]))$r.squared
    1 / (1 - r2)
  })
}

run_diagnostics <- function(model, name) {
  cat("\n\n==================== ", name, " ====================\n", sep = "")
  print(summary(model))

  bg1 <- bgtest(model, order = 1)
  bg4 <- bgtest(model, order = 4)
  bp  <- bptest(model)

  cat("\n--- Breusch-Godfrey, 1 lag (H0: no serial correlation) ---\n")
  print(bg1)
  cat("--- Breusch-Godfrey, 4 lags (H0: no serial correlation) ---\n")
  print(bg4)
  cat("--- Breusch-Pagan (H0: homoskedastic errors) ---\n")
  print(bp)
  cat("--- Variance inflation factors (above 10 = concern) ---\n")
  print(round(vif_manual(model), 2))

  cat("--- Newey-West (HAC) standard errors ---\n")
  print(coeftest(model, vcov = NeweyWest(model, lag = 4, prewhite = FALSE)))

  if (bg1$p.value < 0.05 || bg4$p.value < 0.05 || bp$p.value < 0.05) {
    cat(">>> A diagnostic fails at 5%: report the NEWEY-WEST standard errors for this model.\n")
  } else {
    cat(">>> All diagnostics pass at 5%: report the ordinary OLS standard errors for this model.\n")
  }
}

# Model 1: Equation 3 as specified in the course
m_base <- lm(make_formula("dln_ydisp + r_gap_lag1 + unc + dln_c_lag1"), data = eq3)
run_diagnostics(m_base, "Model 1: Equation 3 (course specification)")

# Model 2: plus COVID impulse dummies. 2020 is extreme for this equation:
# consumption collapsed while disposable income ROSE (CERB and other
# transfers), which breaks the usual income-consumption link.
m_covid <- lm(make_formula(paste("dln_ydisp + r_gap_lag1 + unc + dln_c_lag1 +", covid_terms)),
              data = eq3)
run_diagnostics(m_covid, "Model 2: Equation 3 + COVID dummies")

# Model 3: as Model 2 but uncertainty in first differences
# (the EPU level was non-stationary in Equation 2)
m_covid_dunc <- lm(make_formula(paste("dln_ydisp + r_gap_lag1 + d_unc + dln_c_lag1 +", covid_terms)),
                   data = eq3)
run_diagnostics(m_covid_dunc, "Model 3: Equation 3 + COVID dummies, uncertainty in first differences")

# Model 4: income gets a separate slope in the COVID window, because
# pandemic transfers raised income without raising spending
m_covid_window <- lm(
  # No impulse dummies here: they now cover 2020 Q2 to 2022 Q2, which would
  # leave the COVID-window terms identified from 2020 Q1 alone.
  make_formula("dln_ydisp + dln_ydisp:D_covid + D_covid + r_gap_lag1 + unc + dln_c_lag1"),
  data = eq3
)
run_diagnostics(m_covid_window, "Model 4: Equation 3 + COVID-window slope on income")

# Models 5 and 6 drop the whole COVID window (2020 Q1 to 2021 Q4) from
# the sample instead of using dummies. Transfers raised income while
# spending collapsed throughout this window, not just in 2020 Q2 and Q3.
# Note: lags just after the window still draw on 2021 values.
eq3_no_covid <- eq3 %>% filter(D_covid == 0)

# Model 5: course specification, COVID window excluded
m_excl <- lm(make_formula("dln_ydisp + r_gap_lag1 + unc + dln_c_lag1"), data = eq3_no_covid)
run_diagnostics(m_excl, "Model 5: Equation 3, COVID window excluded")

# Model 6: smoothed (4-quarter average) income growth, COVID window excluded
m_excl_ma <- lm(make_formula("dln_ydisp_ma4 + r_gap_lag1 + unc + dln_c_lag1"), data = eq3_no_covid)
run_diagnostics(m_excl_ma, "Model 6: smoothed income growth, COVID window excluded")

# ============================================================
# STRUCTURAL BREAK TESTS (course slides)
# ============================================================

m_break_gfc <- lm(
  as.formula(paste("dln_c ~ (dln_ydisp + r_gap_lag1 + unc + dln_c_lag1) * D_gfc", tariff_term)),
  data = eq3
)
m_break_covid <- lm(
  as.formula(paste("dln_c ~ (dln_ydisp + r_gap_lag1 + unc + dln_c_lag1) * D_covid", tariff_term)),
  data = eq3
)

cat("\n\n===== Structural break test: Great Recession (2009 Q1 onward) =====\n")
print(summary(m_break_gfc))
print(anova(m_base, m_break_gfc))

cat("\n\n===== Structural break test: COVID window (2020 Q1 to 2021 Q4) =====\n")
print(summary(m_break_covid))
print(anova(m_base, m_break_covid))

# ------------------------------------------------------------
# Residuals of the final model
# ------------------------------------------------------------

# Final model: Model 3 (COVID dummies, uncertainty in first differences),
# the same choice as Equation 2. Why:
#  1. The ADF test finds the EPU level non-stationary (p = 0.35); the
#     course rule is to use stationary data, so Model 3 uses its change.
#  2. Every coefficient then has its expected sign (in Model 2 the
#     Canadian tariff came out positive).
#  3. All diagnostics pass, so plain OLS standard errors are valid.
# Switch to m_covid to compare.
m_final <- m_covid_dunc

resid_df <- tibble(
  quarter  = eq3$quarter[as.integer(names(residuals(m_final)))],
  residual = residuals(m_final)
)

p_resid <- ggplot(resid_df, aes(x = quarter, y = residual)) +
  geom_hline(yintercept = 0, colour = "grey60") +
  geom_line(linewidth = 0.6) +
  geom_point(size = 0.8) +
  scale_x_yearqtr(format = "%Y") +
  labs(title = "Equation 3 Residuals (final model)", x = "Quarter", y = "Residual") +
  theme_minimal()
print(p_resid)
ggsave("plots/3_3A_residuals.png", p_resid, width = 8, height = 5, dpi = 300)

acf(resid_df$residual, main = "ACF of Equation 3 residuals (final model)")

coef_table <- bind_rows(
  tibble(model = "1: course spec",      term = names(coef(m_base)),         estimate = coef(m_base)),
  tibble(model = "2: + COVID",          term = names(coef(m_covid)),        estimate = coef(m_covid)),
  tibble(model = "3: + COVID, d_unc",   term = names(coef(m_covid_dunc)),   estimate = coef(m_covid_dunc)),
  tibble(model = "4: + COVID slope",    term = names(coef(m_covid_window)), estimate = coef(m_covid_window)),
  tibble(model = "5: excl. COVID",      term = names(coef(m_excl)),         estimate = coef(m_excl)),
  tibble(model = "6: smoothed income",  term = names(coef(m_excl_ma)),      estimate = coef(m_excl_ma))
) %>%
  mutate(estimate = round(estimate, 4)) %>%
  pivot_wider(names_from = model, values_from = estimate)

cat("\n===== Coefficient comparison =====\n")
print(coef_table, n = Inf)
cat("\nObservations used:", nobs(m_base), "\n")

# ============================================================
# CCUI VARIANT COMPARISON: Equation 3 with each CCUI as UNC
#
# Re-runs the same Equation 3 specification (same regressors, same lag
# structure, same COVID impulse dummies and tariff rule as Models 2 and 3
# above) with UNC taken from three quarter-keyed CCUI series plus EPU as a fourth variant:
#   unc_ccui_original : CCUI/data/processed/ccui_old_vs_new.csv, ccui_old
#                       (v1: CSCE-based CCUI, full-sample 0-100; 50/50 CSCE + EPU, no Google Trends)
#   unc_ccui_realtime : CCUI/data/processed/ccui_realtime_fixedbase.csv
#                       (fixed-baseline, never revised; native scale 100 +/- 10)
#   unc_ccui_v2       : CCUI/data/processed/ccui_old_vs_new.csv, ccui_new
#                       (v2: household-risk subindex, full-sample 0-100;
#                       identical to ccui_index.csv, which is the v2 build)
#   unc_epu           : EPU (CANEPUINDXM) / 100, the same series as `unc` above,
#                       restricted to the quarters where the CCUI variants are available
# NOTE: ccui_index.csv holds the v2 series, so it must not be used for
# "original" (doing so made original and v2 numerically identical).
# Scaling follows the EPU convention above (UNC = index / 100). The three
# series keep their native scales, so compare t-stats, p-values and fit
# rather than raw coefficient sizes. CCUI can be 0, so the "change" form
# uses a simple first difference, not a log difference.
# Window: 2014 Q1 to 2026 Q2 (CCUI starts 2014 Q4); complete cases per model.
# ============================================================

cmp_start <- as.yearqtr("2014 Q1")
cmp_end   <- as.yearqtr("2026 Q2")
cmp_window <- seq(cmp_start, cmp_end, by = 0.25)

ccui_sources <- tribble(
  ~variant,             ~path,                                           ~column,
  "unc_ccui_original",  "CCUI/data/processed/ccui_old_vs_new.csv",       "ccui_old",
  "unc_ccui_realtime",  "CCUI/data/processed/ccui_realtime_fixedbase.csv", "ccui",
  "unc_ccui_v2",        "CCUI/data/processed/ccui_old_vs_new.csv",       "ccui_new"
)

read_ccui_variant <- function(variant, path, column) {
  readr::read_csv(path, show_col_types = FALSE) %>%
    transmute(quarter = as.yearqtr(as.Date(date)), !!variant := .data[[column]] / 100) %>%
    arrange(quarter)
}

# Variant 4: EPU, same transformation as the script's `unc` (EPU index / 100)
epu_variant <- uncertainty %>% transmute(quarter, unc_epu = unc) %>% arrange(quarter)
ccui_list <- c(pmap(ccui_sources, read_ccui_variant), list(epu_variant))
ccui_unc  <- reduce(ccui_list, full_join, by = "quarter") %>% arrange(quarter)
stopifnot(!anyDuplicated(ccui_unc$quarter))
ccui_variants <- ccui_sources$variant
variants <- c(ccui_variants, "unc_epu")

# Guard: two variants must never be numerically identical over their
# overlapping quarters (this is how the v2 = original aliasing went unnoticed).
for (pair in combn(variants, 2, simplify = FALSE)) {
  ov <- ccui_unc[complete.cases(ccui_unc[, pair]), ]
  if (nrow(ov) > 0 && isTRUE(all.equal(ov[[pair[1]]], ov[[pair[2]]], tolerance = 1e-8))) {
    stop("CCUI variants ", pair[1], " and ", pair[2], " are numerically identical over ",
         nrow(ov), " overlapping quarters; check the source file/column mapping.")
  }
}

# Shared analysis frame: Equation 3 regressors for the non-UNC terms,
# CCUI variants merged by quarter, first differences built before the window
# cut so the first CCUI quarter is differenced against its true predecessor.
rows_pre_merge <- nrow(eq3)
eq3_ccui <- eq3 %>% left_join(ccui_unc, by = "quarter")
rows_post_merge <- nrow(eq3_ccui)
for (v in variants) {
  eq3_ccui[[paste0("d_", v)]] <- eq3_ccui[[v]] - dplyr::lag(eq3_ccui[[v]])
}
# EPU is published for the whole window, so restrict it to the quarters where all
# CCUI variants are available (per form); this keeps the sample identical.
ccui_all_level  <- complete.cases(eq3_ccui[, ccui_variants])
ccui_all_change <- complete.cases(eq3_ccui[, paste0("d_", ccui_variants)])
eq3_ccui$unc_epu[!ccui_all_level]    <- NA_real_
eq3_ccui$d_unc_epu[!ccui_all_change] <- NA_real_
eq3_cmp <- eq3_ccui %>% filter(quarter >= cmp_start, quarter <= cmp_end)

cat("\n\n===== CCUI variants: merge diagnostics =====\n")
cat("Eq. 3 frame rows pre-merge:", rows_pre_merge, " post-merge:", rows_post_merge,
    " (must match; left join by quarter)\n")
cat("Rows in", format(cmp_start), "to", format(cmp_end), "window:", nrow(eq3_cmp),
    "of", length(cmp_window), "quarters\n")
merge_diag <- bind_rows(lapply(seq_along(variants), function(i) {
  x <- ccui_list[[i]]
  v <- variants[i]
  tibble(
    variant          = v,
    source_rows      = nrow(x),
    source_min_q     = format(min(x$quarter)),
    source_max_q     = format(max(x$quarter)),
    source_na        = sum(is.na(x[[v]])),
    source_n_quarters = sum(!is.na(x[[v]])),
    window_rows      = nrow(eq3_cmp),
    window_min_q     = format(min(eq3_cmp$quarter[!is.na(eq3_cmp[[v]])])),
    window_max_q     = format(max(eq3_cmp$quarter[!is.na(eq3_cmp[[v]])])),
    window_na        = sum(is.na(eq3_cmp[[v]]))
  )
}))
print(as.data.frame(merge_diag))
cat("NA counts in the window (non-UNC regressors):\n")
print(colSums(is.na(eq3_cmp[, c("dln_c", "dln_ydisp", "r_gap_lag1", "dln_c_lag1", "tariff_can")])))

# One model run: same Eq. 3 specification, UNC column chosen by `unc_col`.
#   form = "level": UNC_t (Model 2 form); form = "change": d_UNC_t (Model 3 form)
#   unc_col = NULL runs the same model without any uncertainty term.
# The tariff rule matches the one above: include it only if it varies in the
# estimation sample.
run_eq3_unc <- function(df, unc_col = NULL, form = c("level", "change")) {
  form <- match.arg(form)
  unc_term <- if (is.null(unc_col)) NULL else if (form == "level") unc_col else paste0("d_", unc_col)
  base_terms <- c("dln_ydisp", "r_gap_lag1", unc_term, "dln_c_lag1", covid_dummies)
  vars <- c("dln_c", base_terms)
  cc <- df[complete.cases(df[, vars]), ]
  tariff_ok <- length(unique(cc$tariff_can[!is.na(cc$tariff_can)])) > 1 && !anyNA(cc$tariff_can)
  rhs <- c(base_terms, if (tariff_ok) "tariff_can")
  m <- lm(as.formula(paste("dln_c ~", paste(rhs, collapse = " + "))), data = cc)
  list(model = m, data = cc, unc_term = unc_term, rhs = rhs)
}

fit_row <- function(run, variant, form, base_run) {
  m <- run$model
  s <- summary(m)
  hac <- coeftest(m, vcov = NeweyWest(m, lag = 4, prewhite = FALSE))
  u <- run$unc_term
  used <- run$data$quarter
  dropped <- cmp_window[!cmp_window %in% used]
  has_unc <- !is.null(u)
  tibble(
    variant = variant, form = form, unc_term = if (has_unc) u else NA_character_,
    n = nobs(m), first_quarter = format(min(used)), last_quarter = format(max(used)),
    n_dropped = length(dropped), dropped_quarters = paste(format(dropped), collapse = " "),
    estimate  = if (has_unc) unname(coef(m)[u]) else NA_real_,
    std_error = if (has_unc) s$coefficients[u, "Std. Error"] else NA_real_,
    t_stat    = if (has_unc) s$coefficients[u, "t value"] else NA_real_,
    p_value   = if (has_unc) s$coefficients[u, "Pr(>|t|)"] else NA_real_,
    p_value_hac = if (has_unc) hac[u, "Pr(>|t|)"] else NA_real_,
    r2 = s$r.squared, adj_r2 = s$adj.r.squared,
    sigma_rmse = s$sigma, rmse_in_sample = sqrt(mean(residuals(m)^2)),
    aic = AIC(m), bic = BIC(m),
    delta_aic_vs_no_unc = if (has_unc) AIC(m) - AIC(base_run$model) else NA_real_,
    delta_bic_vs_no_unc = if (has_unc) BIC(m) - BIC(base_run$model) else NA_real_,
    p_f_vs_no_unc = if (has_unc) anova(base_run$model, m)$`Pr(>F)`[2] else NA_real_
  )
}

coef_rows <- function(run, variant, form) {
  m <- run$model
  hac <- coeftest(m, vcov = NeweyWest(m, lag = 4, prewhite = FALSE))
  cs <- summary(m)$coefficients
  tibble(variant = variant, form = form, term = rownames(cs),
         estimate = cs[, "Estimate"], std_error = cs[, "Std. Error"],
         t_stat = cs[, "t value"], p_value = cs[, "Pr(>|t|)"],
         p_value_hac = hac[rownames(cs), "Pr(>|t|)"])
}

cmp_runs <- list()
for (form in c("level", "change")) {
  for (v in variants) {
    cmp_runs[[paste(v, form)]] <- list(variant = v, form = form,
                                      run = run_eq3_unc(eq3_cmp, v, form))
  }
}
# No-UNC reference on each variant's own sample (for the nested comparison)
no_unc_for <- function(r) {
  d <- eq3_cmp[complete.cases(eq3_cmp[, c("dln_c", r$run$unc_term)]), ]
  run_eq3_unc(d[d$quarter %in% r$run$data$quarter, ], NULL, r$form)
}

comparison <- bind_rows(lapply(cmp_runs, function(r) {
  fit_row(r$run, r$variant, r$form, no_unc_for(r))
}))
# delta_aic_vs_no_unc = AIC(with UNC) - AIC(no UNC); negative = UNC improves fit
comparison <- comparison %>%
  mutate(delta_aic_definition = ifelse(is.na(delta_aic_vs_no_unc), NA_character_,
                                       "AIC(with_unc) - AIC(no_unc); negative = better fit than no-UNC baseline"),
         delta_aic_interpretation = case_when(is.na(delta_aic_vs_no_unc) ~ NA_character_,
                                              delta_aic_vs_no_unc < 0 ~ "improves fit vs no-UNC",
                                              TRUE ~ "does not improve fit vs no-UNC")) %>%
  left_join(merge_diag %>%
              transmute(variant, source_first_quarter = source_min_q, source_last_quarter = source_max_q,
                        source_n_quarters),
            by = "variant") %>%
  rename(effective_first_quarter = first_quarter, effective_last_quarter = last_quarter) %>%
  relocate(source_first_quarter, source_last_quarter, source_n_quarters, .before = n)
coefficients_cmp <- bind_rows(lapply(cmp_runs, function(r) coef_rows(r$run, r$variant, r$form)))

# Sample alignment: every window quarter, per variant and form
sample_alignment <- bind_rows(lapply(cmp_runs, function(r) {
  vars <- c("dln_c", r$run$rhs)
  tibble(quarter = cmp_window, variant = r$variant, form = r$form) %>%
    left_join(eq3_cmp[, unique(c("quarter", r$variant, vars))], by = "quarter") %>%
    mutate(
      ccui_available = !is.na(.data[[r$variant]]),
      in_sample      = quarter %in% r$run$data$quarter,
      dropped_reason = apply(is.na(across(all_of(vars))), 1, function(z) paste(vars[z], collapse = ", "))
    ) %>%
    transmute(quarter = format(quarter), variant, form, ccui_available, in_sample,
              dropped_reason = ifelse(in_sample, "",
                                      ifelse(dropped_reason == "", "not in data", dropped_reason)))
}))

cat("\n\n===== CCUI variants in Equation 3 (", format(cmp_start), " to ", format(cmp_end), ") =====\n", sep = "")
print(as.data.frame(comparison %>%
        select(variant, form, source_first_quarter, source_last_quarter, source_n_quarters, n,
               effective_first_quarter, effective_last_quarter, estimate, std_error, t_stat, p_value, p_value_hac,
               r2, adj_r2, sigma_rmse, aic, bic, delta_aic_vs_no_unc, p_f_vs_no_unc) %>%
        mutate(across(where(is.numeric), ~ signif(.x, 4)))), row.names = FALSE)
cat("\ndelta_aic_vs_no_unc = AIC(with UNC) - AIC(no UNC); negative = UNC improves fit vs the no-UNC baseline.\n")
cat("\nDropped quarters per model (window quarters not used):\n")
print(as.data.frame(comparison %>% distinct(variant, form, n, n_dropped, dropped_quarters)), row.names = FALSE)

# Written outputs
dir.create("output", showWarnings = FALSE)
write_csv(comparison,       "output/eq3_ccui_variant_comparison.csv")
write_csv(coefficients_cmp, "output/eq3_ccui_variant_coefficients.csv")
write_csv(sample_alignment, "output/eq3_sample_alignment.csv")

sig_label <- function(p) ifelse(p < 0.01, "significant at 1%", ifelse(p < 0.05, "significant at 5%",
                         ifelse(p < 0.10, "significant at 10%", "not significant at 10%")))
fmt <- function(x, d = 3) formatC(x, format = "f", digits = d)
md_table <- function(df) {
  c(paste0("| ", paste(names(df), collapse = " | "), " |"),
    paste0("|", paste(rep("---", ncol(df)), collapse = "|"), "|"),
    apply(df, 1, function(r) paste0("| ", paste(r, collapse = " | "), " |")))
}
md_df <- comparison %>%
  transmute(variant, form, N = n, coef = fmt(estimate, 4), `std. error` = fmt(std_error, 4),
            `t` = fmt(t_stat, 2), `p` = fmt(p_value), `p (HAC)` = fmt(p_value_hac),
            R2 = fmt(r2), `adj. R2` = fmt(adj_r2), RMSE = fmt(sigma_rmse, 4),
            AIC = fmt(aic, 1), BIC = fmt(bic, 1),
            `dAIC = AIC(with UNC) - AIC(no UNC)` = fmt(delta_aic_vs_no_unc, 2), `F-test p` = fmt(p_f_vs_no_unc))
takeaways <- comparison %>%
  mutate(line = sprintf("- **%s** (%s form): coefficient %s, p = %s (%s; HAC p = %s); dAIC = AIC(with UNC) - AIC(no UNC) = %s (%s), nested F-test p = %s.",
                        variant, form, fmt(estimate, 4), fmt(p_value), sig_label(p_value),
                        fmt(p_value_hac), fmt(delta_aic_vs_no_unc, 2), delta_aic_interpretation, fmt(p_f_vs_no_unc))) %>%
  pull(line)
coverage_df <- merge_diag %>%
  transmute(variant, `first quarter` = source_min_q, `last quarter` = source_max_q,
            `available quarters` = source_n_quarters)
align_notes <- comparison %>%
  mutate(line = sprintf("- %s (%s): effective estimation window %s to %s, N = %d (after merge, %s-%s window filter and complete cases); dropped %d window quarter(s): %s",
                        variant, form, effective_first_quarter, effective_last_quarter, n,
                        format(cmp_start), format(cmp_end), n_dropped,
                        ifelse(n_dropped == 0, "none", dropped_quarters))) %>%
  pull(line)

# CCUI construction audit (written by CCUI/scripts/audit_ccui_construction.py; diagnostics only)
audit_path <- "output/ccui_construction_audit.csv"
audit_lines <- if (file.exists(audit_path)) {
  au <- readr::read_csv(audit_path, show_col_types = FALSE, col_types = readr::cols(.default = "c"))
  au_get <- function(v, m, comp = NA_character_) {
    r <- au[au$variant == v & au$metric == m & (is.na(comp) | au$component %in% comp), "value"][[1]]
    if (length(r)) r[1] else NA_character_
  }
  au_fmt <- function(x) ifelse(is.na(suppressWarnings(as.numeric(x))), x, fmt(as.numeric(x), 3))
  au_df <- do.call(rbind, lapply(unique(au$variant), function(v) data.frame(
    variant = v,
    `CSCE window` = au_get(v, "standardization_window", "csce"),
    `EPU window` = au_get(v, "standardization_window", "epu"),
    `applied weights (CSCE/EPU)` = paste(au_fmt(au_get(v, "applied_weight", "csce")), au_fmt(au_get(v, "applied_weight", "epu")), sep = " / "),
    `Eq3 var share (CSCE/EPU)` = paste(au_fmt(au_get(v, "eq3_var_share_of_component_sum", "csce")), au_fmt(au_get(v, "eq3_var_share_of_component_sum", "epu")), sep = " / "),
    `corr(CSCE, EPU)` = au_fmt(au_get(v, "eq3_corr_csce_epu")),
    `corr(UNC, EPU)` = au_fmt(au_get(v, "eq3_corr_unc_epu_z")),
    check.names = FALSE)))
  au_warn <- character(0)
  flagged <- !is.na(au$flag) & nzchar(au$flag)
  if (any(flagged)) au_warn <- paste0("- WARNING (", au$variant[flagged], "): ", au$flag[flagged])
  c("## CCUI construction audit", "",
    "Full diagnostics: `output/ccui_construction_audit.md` and `output/ccui_construction_audit.csv` ",
    "(standardization windows, z-score means/SDs, applied weights, variance contributions, missing components). Key findings:",
    "", md_table(au_df), "",
    if (length(au_warn)) au_warn else "- No audit warnings were raised.", "")
} else {
  c("## CCUI construction audit", "",
    "Not found: run `python CCUI/scripts/audit_ccui_construction.py` from the repository root, then re-run this script.", "")
}

writeLines(c(
  "# Equation 3: CCUI variant comparison",
  "",
  paste0("Window: ", format(cmp_start), " to ", format(cmp_end),
         ". Same Equation 3 specification for every variant: dln C on dln Ydisp, lagged rate gap, UNC, ",
         "lagged dln C, COVID impulse dummies (2020 Q2 to 2022 Q2)",
         if (any(grepl("tariff_can", sapply(cmp_runs, function(r) paste(r$run$rhs, collapse = " "))))) ", and T^CAN where it varies" else "",
         ". `level` uses UNC_t (Model 2 form); `change` uses the first difference of UNC (Model 3 form, the final model)."),
  "",
  "UNC series are the CCUI variants and EPU, each divided by 100 (EPU convention). Native scales differ: original and v2 are full-sample 0-100; ",
  "realtime is the fixed-baseline index (100 +/- 10); EPU is the Canada EPU index, restricted to the CCUI-available quarters ",
  "for an identical sample, so compare t-stats, p-values and fit rather than coefficient sizes.",
  "",
  md_table(md_df),
  "",
  "**dAIC sign convention:** `delta_aic_vs_no_unc` = AIC(with UNC) - AIC(no UNC), both on the same sample. ",
  "Negative means adding UNC improves fit vs the no-UNC baseline; positive means it does not.",
  "",
  "## Source coverage by variant (before the window filter)",
  "",
  md_table(coverage_df),
  "",
  "## Sample alignment",
  "",
  align_notes,
  "",
  "Detail by quarter: `output/eq3_sample_alignment.csv`.",
  "",
  "## Takeaway",
  "",
  takeaways,
  "",
  audit_lines,
  "## Weight sensitivity",
  "",
  "A pre-declared CSCE/EPU weight grid (robustness only, not optimization) is reported in ",
  "`output/eq3_ccui_weight_sensitivity_summary.md`, `output/eq3_ccui_weight_sensitivity.csv` and ",
  "`output/fig_eq3_ccui_weight_sensitivity.png`.",
  "",
  "These are in-sample results on a short sample; the script has no out-of-sample backtest for Equation 3 ",
  "(only the 2026 Q3-Q4 forecast, which is not comparable across variants), so predictive power is judged by ",
  "AIC/BIC and the nested F-test against the same model without UNC."
), "output/eq3_ccui_variant_summary.md")
cat("\nWrote output/eq3_ccui_variant_comparison.csv, eq3_ccui_variant_coefficients.csv, ",
    "eq3_sample_alignment.csv, eq3_ccui_variant_summary.md\n", sep = "")

# ============================================================
# CCUI WEIGHT SENSITIVITY (robustness extension; baseline logic above is unchanged)
#
# Pre-declared, fixed grid of CSCE weights: 0, 0.3, 0.5, 0.7, 1 (EPU weight = 1 - CSCE
# weight). It is NOT a search for optimal weights. The composite is rebuilt from the v2
# standardized components saved in ccui_old_vs_new.csv (household_risk_z, epu_z), with the
# same min-max 0-100 rescale and /100 convention as unc_ccui_v2 (w = 0.5 reproduces
# unc_ccui_v2). Same Eq. 3 window, complete-case rule and regressors as the comparison above.
# ============================================================
sens_grid <- c(0, 0.3, 0.5, 0.7, 1)
sens_src <- readr::read_csv("CCUI/data/processed/ccui_old_vs_new.csv", show_col_types = FALSE) %>%
  transmute(quarter = as.yearqtr(as.Date(date)), csce_z = household_risk_z, epu_z = epu_z) %>%
  arrange(quarter)
stopifnot(!anyDuplicated(sens_src$quarter))
sens_cols <- sprintf("unc_csce_w%03d", round(sens_grid * 100))
for (i in seq_along(sens_grid)) {
  raw <- sens_grid[i] * sens_src$csce_z + (1 - sens_grid[i]) * sens_src$epu_z
  sens_src[[sens_cols[i]]] <- (raw - min(raw, na.rm = TRUE)) /
    (max(raw, na.rm = TRUE) - min(raw, na.rm = TRUE)) * 100 / 100
}
# Consistency check: w = 0.5 must reproduce unc_ccui_v2
chk <- inner_join(sens_src[, c("quarter", "unc_csce_w050")], ccui_unc[, c("quarter", "unc_ccui_v2")],
                  by = "quarter")
stopifnot(isTRUE(all.equal(chk$unc_csce_w050, chk$unc_ccui_v2, tolerance = 1e-8)))

eq3_sens <- eq3 %>% left_join(sens_src[, c("quarter", sens_cols)], by = "quarter")
for (v in sens_cols) eq3_sens[[paste0("d_", v)]] <- eq3_sens[[v]] - dplyr::lag(eq3_sens[[v]])
eq3_sens <- eq3_sens %>% filter(quarter >= cmp_start, quarter <= cmp_end)

sens_rows <- list()
for (form in c("level", "change")) {
  for (i in seq_along(sens_grid)) {
    run <- run_eq3_unc(eq3_sens, sens_cols[i], form)
    base_run <- run_eq3_unc(eq3_sens[eq3_sens$quarter %in% run$data$quarter, ], NULL, form)
    sens_rows[[length(sens_rows) + 1]] <- fit_row(run, sens_cols[i], form, base_run) %>%
      mutate(w_csce = sens_grid[i], w_epu = 1 - sens_grid[i], df_resid = df.residual(run$model))
  }
}
sens <- bind_rows(sens_rows) %>%
  rename(effective_first_quarter = first_quarter, effective_last_quarter = last_quarter) %>%
  mutate(ci95_low  = estimate - qt(0.975, df_resid) * std_error,
         ci95_high = estimate + qt(0.975, df_resid) * std_error) %>%
  select(form, w_csce, w_epu, unc_term, estimate, std_error, ci95_low, ci95_high, p_value,
         p_value_hac, t_stat, delta_aic_vs_no_unc, r2, adj_r2, n, effective_first_quarter,
         effective_last_quarter, n_dropped, dropped_quarters)
write_csv(sens, "output/eq3_ccui_weight_sensitivity.csv")

cat("\n\n===== CCUI weight sensitivity (pre-declared grid) =====\n")
print(as.data.frame(sens %>% select(form, w_csce, w_epu, estimate, std_error, p_value, p_value_hac,
                                    delta_aic_vs_no_unc, n)), row.names = FALSE)

# Figures
sens_plot <- sens %>%
  mutate(form_label = factor(ifelse(form == "level", "Level (UNC_t)", "First difference (dUNC_t)"),
                             levels = c("Level (UNC_t)", "First difference (dUNC_t)")))
fig_theme <- theme_minimal(base_size = 14) +
  theme(legend.position = "none", strip.text = element_text(face = "bold"),
        plot.title = element_text(face = "bold"))
fig_coef <- ggplot(sens_plot, aes(w_csce, estimate, colour = form_label)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey40") +
  geom_errorbar(aes(ymin = ci95_low, ymax = ci95_high), width = 0.03, linewidth = 0.8) +
  geom_line(linewidth = 0.6, alpha = 0.6) +
  geom_point(size = 3) +
  facet_wrap(~ form_label, scales = "free_y") +
  scale_x_continuous(breaks = sens_grid) +
  scale_colour_manual(values = c("#1b6ca8", "#d95f02")) +
  labs(title = "Equation 3: uncertainty coefficient vs CCUI weight on CSCE",
       subtitle = paste0("Pre-declared grid (EPU weight = 1 - CSCE weight); 95% CI from OLS SE; ",
                         format(cmp_start), " to ", format(cmp_end), " aligned sample"),
       x = "CSCE weight (w_csce)", y = "Uncertainty coefficient estimate") +
  fig_theme
ggsave("output/fig_eq3_ccui_weight_sensitivity.png", fig_coef, width = 11, height = 5.5, dpi = 200,
       bg = "white")

fig_p <- ggplot(sens_plot, aes(w_csce, p_value, colour = form_label)) +
  geom_hline(yintercept = 0.05, linetype = "dashed", colour = "grey40") +
  geom_line(linewidth = 0.6, alpha = 0.6) +
  geom_point(size = 3) +
  facet_wrap(~ form_label) +
  scale_x_continuous(breaks = sens_grid) +
  scale_y_continuous(limits = c(0, 1)) +
  scale_colour_manual(values = c("#1b6ca8", "#d95f02")) +
  labs(title = "Equation 3: uncertainty p-value vs CCUI weight on CSCE",
       subtitle = "OLS p-values; dashed line = 0.05",
       x = "CSCE weight (w_csce)", y = "p-value") +
  fig_theme
ggsave("output/fig_eq3_ccui_weight_sensitivity_pvalues.png", fig_p, width = 11, height = 5.5, dpi = 200,
       bg = "white")

# Summary
sens_sign <- sens %>% group_by(form) %>%
  summarise(n_neg = sum(estimate < 0), n_pos = sum(estimate > 0),
            min_p = min(p_value), min_p_hac = min(p_value_hac, na.rm = TRUE),
            n_sig5 = sum(p_value < 0.05), n_sig5_hac = sum(p_value_hac < 0.05),
            min_daic = min(delta_aic_vs_no_unc), .groups = "drop")
sens_md <- sens %>%
  transmute(form, w_csce, w_epu, estimate = fmt(estimate, 4), `std. error` = fmt(std_error, 4),
            `p (OLS)` = fmt(p_value), `p (HAC)` = fmt(p_value_hac), `t` = fmt(t_stat, 2),
            `dAIC vs no UNC` = fmt(delta_aic_vs_no_unc, 2), `adj. R2` = fmt(adj_r2, 4), N = n)
sens_conclusion <- if (all(sens_sign$n_sig5 == 0) && all(sens_sign$n_sig5_hac == 0)) {
  "No weight in the grid gives a coefficient significant at 5% (OLS or HAC) in either form, so the null conclusion does not depend on the CSCE/EPU weighting."
} else {
  "At least one grid point is significant at 5% (OLS or HAC); see the table. Treat this as one of ten pre-declared cells, not a selected result."
}
writeLines(c(
  "# Equation 3: CCUI weight sensitivity",
  "",
  paste0("**Pre-declared robustness grid, not optimization.** CSCE weight in {", paste(sens_grid, collapse = ", "),
         "}, EPU weight = 1 - CSCE weight. Every cell is reported; no weight was searched for or selected."),
  "",
  paste0("The composite is rebuilt from the v2 standardized components (household-risk z-score and log-EPU z-score), ",
         "min-max rescaled to 0-100 and divided by 100, as for `unc_ccui_v2` (w = 0.5 reproduces it). ",
         "Window, complete-case rule and all non-uncertainty regressors are those of the CCUI variant comparison: ",
         format(cmp_start), " to ", format(cmp_end), ", effective ", sens$effective_first_quarter[sens$form == "level"][1], " to ",
         sens$effective_last_quarter[1], " (level N = ", sens$n[sens$form == "level"][1],
         ", change N = ", sens$n[sens$form == "change"][1], "). w = 0 is the log-EPU z-score composite, so it is not identical to `unc_epu`."),
  "",
  md_table(sens_md),
  "",
  "`dAIC vs no UNC` = AIC(with UNC) - AIC(no UNC) on the same sample; positive means no fit gain. HAC = Newey-West, 4 lags, as elsewhere.",
  "",
  "## Interpretation",
  "",
  paste0("- Level form: ", sens_sign$n_neg[sens_sign$form == "level"], " of ", length(sens_grid),
         " coefficients are negative; smallest OLS p = ", fmt(sens_sign$min_p[sens_sign$form == "level"]),
         ", smallest HAC p = ", fmt(sens_sign$min_p_hac[sens_sign$form == "level"]), "."),
  paste0("- Change form: ", sens_sign$n_neg[sens_sign$form == "change"], " of ", length(sens_grid),
         " coefficients are negative; smallest OLS p = ", fmt(sens_sign$min_p[sens_sign$form == "change"]),
         ", smallest HAC p = ", fmt(sens_sign$min_p_hac[sens_sign$form == "change"]), "."),
  paste0("- ", sens_conclusion),
  paste0("- Smallest dAIC vs no UNC across the grid: ", fmt(min(sens_sign$min_daic), 2), "."),
  "- Caveat: with roughly 46-47 quarters and a heavily controlled model the test has low power; non-significance is not evidence of no effect.",
  "- Scales are identical across weights (0-100 / 100), so coefficient sizes are comparable across the grid.",
  "",
  "Figures: `output/fig_eq3_ccui_weight_sensitivity.png` (coefficients with 95% CI, OLS SE) and ",
  "`output/fig_eq3_ccui_weight_sensitivity_pvalues.png` (p-values vs 0.05). Data: `output/eq3_ccui_weight_sensitivity.csv`."
), "output/eq3_ccui_weight_sensitivity_summary.md")
cat("\nWrote output/eq3_ccui_weight_sensitivity.csv, eq3_ccui_weight_sensitivity_summary.md and two figures\n")

# ============================================================
# STEP 9: FORECAST 2026 Q3 AND Q4
#
# Q3: dln C_Q3 = k0 + k1 dln Ydisp_Q3 - k2 gap_Q2 - k3 UNC_Q3
#                - k4 Tcan_Q3 + k5 dln C_Q2
# Q4: uses gap_Q3, the Q3 forecast of dln C, and three Canadian
#     tariff scenarios (only once T^CAN is in the model).
# r* for Q3 is held at its last estimated value.
# ============================================================

# --- INPUTS ------------------------------------------------
# Q3 2026 has ended, so wherever monthly data for Q3 is already published
# it is used directly ("use what you have"). Each value prints with the
# months it is based on. Rerun after new releases to pick up later months.

q3_months <- c("2026-07", "2026-08", "2026-09")

# Average of the Q3 2026 months published so far for a monthly FRED series
fred_q3_average <- function(code) {
  x <- getSymbols(code, src = "FRED", auto.assign = FALSE)
  x <- x[format(index(x), "%Y-%m") %in% q3_months]
  cat(sprintf("  %-16s Q3 months used: %-26s average = %.2f\n", code,
              paste(format(index(x), "%Y-%m"), collapse = ", "), mean(as.numeric(x))))
  if (length(x) == 0) NA else mean(as.numeric(x))
}

cat("\n===== 2026 Q3 inputs from published monthly data =====\n")

# 1) Overnight rate, Q3 average (%)
#    Source: OECD via FRED, IRSTCI01CAM156N (same series as estimation)
#    https://fred.stlouisfed.org/series/IRSTCI01CAM156N
#    Cross-check: Bank of Canada held at 2.25% on Sept 2, 2026
#    https://www.bankofcanada.ca/2026/09/fad-press-release-2026-09-02/
overnight_rate_q3 <- fred_q3_average("IRSTCI01CAM156N")

# 2) CPI inflation, Q3 year-over-year (%)
#    Source: Statistics Canada table 18-10-0004-01 (same data as estimation),
#    average CPI of the Q3 2026 months published vs the same months of 2025
#    https://www150.statcan.gc.ca/t1/tbl1/en/tv.action?pid=1810000401
cpi_monthly <- get_cansim("18-10-0004-01") %>%
  clean_names() %>%
  filter(as.character(geo) == "Canada",
         as.character(products_and_product_groups) == "All-items") %>%
  transmute(month = substr(ref_date, 1, 7), value)
cpi_q3_now  <- cpi_monthly %>% filter(month %in% q3_months)
cpi_q3_prev <- cpi_monthly %>% filter(month %in% sub("2026", "2025", cpi_q3_now$month))
cpi_inflation_q3 <- 100 * (mean(cpi_q3_now$value) / mean(cpi_q3_prev$value) - 1)
cat(sprintf("  %-16s Q3 months used: %-26s y/y = %.2f%%\n", "CPI 18-10-0004",
            paste(cpi_q3_now$month, collapse = ", "), cpi_inflation_q3))

# 3) Economic Policy Uncertainty, Q3 average (raw index)
#    Source: Baker, Bloom and Davis via FRED, CANEPUINDXM
#    https://fred.stlouisfed.org/series/CANEPUINDXM
epu_q3 <- fred_q3_average("CANEPUINDXM")

# 4) EPU, 2026 Q4: no published forecast exists. The ADF test finds the EPU
#    level is I(1) (a random walk), and the course slides note the best
#    forecast of a random walk is its latest value, so Q4 = Q3.
epu_q4 <- epu_q3

# 5) Real disposable income growth, % per quarter
#    Source: TD Economics, Canadian Economic Outlook forecast table,
#    September 2026: real personal disposable income, q/q annualized,
#    2026 Q3 = 4.8, 2026 Q4 = 2.7
#    https://economics.td.com/ca-forecast-tables
#    Annualized % is turned into a quarterly rate: (1 + g/100)^(1/4) - 1.
#    Replace with Statistics Canada's Q3 household accounts when released.
ydisp_growth_q3_pct <- 100 * ((1 + 4.8 / 100)^(1 / 4) - 1)
ydisp_growth_q4_pct <- 100 * ((1 + 2.7 / 100)^(1 / 4) - 1)
cat(sprintf("  Real disposable income (TD Sept 2026): Q3 %.2f%%, Q4 %.2f%% per quarter\n",
            ydisp_growth_q3_pct, ydisp_growth_q4_pct))

# 6) Canadian tariff on US goods (T^CAN)
#    What happened in 2026 Q3: the Fiscal Monitor for July 2026 reports
#    lower customs duties "following the repeal of countermeasures imposed
#    in response to U.S. tariffs", and the July-only T^CAN from
#    00_tariff_can.R is about 0. Then a new surtax started Sept 8, 2026:
#    15%, 25% or 50% on about C$27.6B of US goods.
#      https://www.canada.ca/en/department-finance/services/publications/fiscal-monitor/2026/07.html
#      https://www.canada.ca/en/department-finance/programs/international-trade-finance-policy/canadas-response-us-tariffs/complete-list-us-products-subject-to-counter-tariffs.html
#    Effective rate of the new surtax for a full quarter:
#      25% (typical rate on the list) x C$27.6B x 0.44 / imports from the US
#      over the latest 12 months. 0.44 = the share of surtax actually
#      collected after refunds (remission) in 2025: $4.3B net of $9.7B
#      assessed (Spring Economic Update 2026, Annex 1, via
#      https://zeusebikes.ca/blogs/news/who-pays-canada-tariffs).
#    Q3 = July (about 0, floored at 0) + the surtax for 23 of 92 days.
#    Q4 scenarios:
#      Lower:  surtax removed, T^CAN = 0.
#      Same:   the surtax now in force, for a full quarter.
#      Higher: the surtax with no refunds granted (the full 25% statutory
#              rate on C$27.6B), i.e. without the 0.44 factor.
imports_us_12m <- attr(tariff_can, "imports_us_last12")
surtax_effective <- 100 * 0.25 * 27600 * (4.3 / 9.7) / imports_us_12m
surtax_statutory <- 100 * 0.25 * 27600 / imports_us_12m

tariff_can_partial <- attr(tariff_can, "partial")
tariff_can_july <- if (!is.null(tariff_can_partial) &&
                       any(tariff_can_partial$quarter == as.yearqtr("2026 Q3"))) {
  tariff_can_partial$tariff_can[tariff_can_partial$quarter == as.yearqtr("2026 Q3")]
} else {
  0
}
tariff_can_q3_2026   <- max(tariff_can_july, 0) + surtax_effective * 23 / 92
tariff_can_q4_lower  <- 0
tariff_can_q4_same   <- surtax_effective
tariff_can_q4_higher <- surtax_statutory
cat(sprintf("  T^CAN: July %.3f | Q3 %.3f | Q4 lower %.3f, same %.3f, higher %.3f\n",
            tariff_can_july, tariff_can_q3_2026, tariff_can_q4_lower,
            tariff_can_q4_same, tariff_can_q4_higher))
# ------------------------------------------------------------

needed <- c(ydisp_growth_q3_pct, ydisp_growth_q4_pct, overnight_rate_q3,
            cpi_inflation_q3, epu_q3, epu_q4)
if (tariff_in_model) {
  needed <- c(needed, tariff_can_q3_2026, tariff_can_q4_lower, tariff_can_q4_higher)
}

if (any(is.na(needed))) {
  cat("\nForecast skipped: an input is missing. Check the INPUTS in Step 9.\n")
  print(c(ydisp_q3 = ydisp_growth_q3_pct, ydisp_q4 = ydisp_growth_q4_pct,
          overnight_q3 = overnight_rate_q3, cpi_q3 = cpi_inflation_q3,
          epu_q3 = epu_q3, epu_q4 = epu_q4, tcan_q3 = tariff_can_q3_2026,
          tcan_lower = tariff_can_q4_lower, tcan_higher = tariff_can_q4_higher))
} else {

  last_obs <- eq3 %>% filter(quarter == as.yearqtr("2026 Q2"))

  # Both the level (unc) and the change in uncertainty (d_unc) are passed,
  # so this works whether m_final is Model 2 or Model 3.
  predict_dlnc <- function(dln_ydisp, r_gap_lag1, unc, d_unc, tariff, dln_c_lag1) {
    newdata <- tibble(
      dln_ydisp = dln_ydisp, r_gap_lag1 = r_gap_lag1, unc = unc,
      d_unc = d_unc, tariff_can = tariff, dln_c_lag1 = dln_c_lag1,
      !!!covid_zero, D_covid = 0
    )
    as.numeric(predict(m_final, newdata = newdata))
  }

  dlnc_q3 <- predict_dlnc(
    dln_ydisp  = log(1 + ydisp_growth_q3_pct / 100),
    r_gap_lag1 = last_obs$r_gap,
    unc        = epu_q3 / 100,
    d_unc      = log(epu_q3 / 100) - log(last_obs$unc),   # Q3 vs Q2, log change
    tariff     = if (tariff_in_model) tariff_can_q3_2026 else 0,
    dln_c_lag1 = last_obs$dln_c
  )
  c_q3 <- last_obs$c_real * exp(dlnc_q3)

  r_gap_q3 <- (overnight_rate_q3 - cpi_inflation_q3) - last_obs$r_star

  scenarios <- if (tariff_in_model) {
    tibble(scenario  = c("Lower tariff", "Same as today", "Higher tariff"),
           tariff_q4 = c(tariff_can_q4_lower, tariff_can_q4_same, tariff_can_q4_higher))
  } else {
    tibble(scenario = "No tariff term (T^CAN not yet in model)", tariff_q4 = 0)
  }

  forecast_table <- scenarios %>%
    mutate(
      growth_q3_pct = round(100 * dlnc_q3, 2),
      c_real_q3     = c_q3,
      dlnc_q4       = map_dbl(tariff_q4, ~ predict_dlnc(
        dln_ydisp  = log(1 + ydisp_growth_q4_pct / 100),
        r_gap_lag1 = r_gap_q3,
        unc        = epu_q4 / 100,
        d_unc      = log(epu_q4 / epu_q3),   # 0: Q4 held at Q3 (random walk)
        tariff     = .x,
        dln_c_lag1 = dlnc_q3
      )),
      growth_q4_pct = round(100 * dlnc_q4, 2),
      c_real_q4     = c_real_q3 * exp(dlnc_q4)
    ) %>%
    select(scenario, tariff_q4, growth_q3_pct, c_real_q3, growth_q4_pct, c_real_q4)

  cat("\n===== Forecast: real household consumption, 2026 Q3 and Q4 =====\n")
  cat("Growth in % per quarter; levels in millions of chained 2017 CAD (annual rate)\n")
  print(forecast_table)
}

# Optional risk-scenario inputs. This block is inert unless the dedicated
# fixed-baseline CCUI v2 builder has been run; existing equation outputs remain
# unchanged when its series file is absent.
scenario_series_path <- "output/risk_scenarios/ccui_v2_realtime_series.csv"
if (file.exists(scenario_series_path)) {
  scenario_uncertainty <- readr::read_csv(scenario_series_path, show_col_types = FALSE) %>%
    transmute(
      quarter = as.yearqtr(as.Date(date)),
      unc_ccui_v2_realtime = ccui_v2_realtime_z
    ) %>%
    arrange(quarter)
  scenario_eq3 <- eq3 %>%
    left_join(scenario_uncertainty, by = "quarter") %>%
    arrange(quarter) %>%
    mutate(d_unc_ccui_v2_realtime =
             unc_ccui_v2_realtime - dplyr::lag(unc_ccui_v2_realtime)) %>%
    filter(quarter >= cmp_start, quarter <= cmp_end)
  scenario_run <- run_eq3_unc(
    scenario_eq3, "unc_ccui_v2_realtime", form = "change"
  )
  scenario_model <- scenario_run$model
  scenario_covariance <- NeweyWest(scenario_model, lag = 4, prewhite = FALSE)
  scenario_dir <- "output/risk_scenarios"
  dir.create(scenario_dir, recursive = TRUE, showWarnings = FALSE)

  readr::write_csv(
    tibble(term = names(coef(scenario_model)), estimate = unname(coef(scenario_model))),
    file.path(scenario_dir, "eq3_ccui_v2_realtime_coefficients.csv")
  )
  scenario_covariance_export <- as.data.frame(scenario_covariance, check.names = FALSE)
  scenario_covariance_export <- data.frame(
    term = rownames(scenario_covariance),
    scenario_covariance_export,
    check.names = FALSE
  )
  readr::write_csv(
    scenario_covariance_export,
    file.path(scenario_dir, "eq3_ccui_v2_realtime_hac_covariance.csv")
  )
  scenario_matrix <- model.matrix(scenario_model)
  scenario_last <- nrow(scenario_run$data)
  readr::write_csv(
    tibble(term = colnames(scenario_matrix),
           value = as.numeric(scenario_matrix[scenario_last, ])),
    file.path(scenario_dir, "eq3_ccui_v2_realtime_inputs.csv")
  )
  scenario_last_quarter <- as.Date(tail(scenario_run$data$quarter, 1L))
  readr::write_csv(
    tibble(
      variant = "unc_ccui_v2_realtime",
      form = "change",
      n = nobs(scenario_model),
      first_quarter = format(min(scenario_run$data$quarter), "%Y Q%q"),
      last_quarter = format(max(scenario_run$data$quarter), "%Y Q%q"),
      last_dln_c = tail(scenario_run$data$dln_c, 1L),
      last_quarter_date = format(scenario_last_quarter, "%Y-%m-%d"),
      unc_term = scenario_run$unc_term,
      hac_lag = 4L,
      covariance_method = "Newey-West, lag 4, prewhite FALSE"
    ),
    file.path(scenario_dir, "eq3_ccui_v2_realtime_model_metadata.csv")
  )
}
