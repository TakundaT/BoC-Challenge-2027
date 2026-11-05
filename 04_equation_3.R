# ============================================================
# ECON 4N03 - Bank of Canada Governor's Challenge
# Equation 3: Real Household Consumption
#
#   dln C_t = k0 + k1 dln Y_t^disp - k2 (r_{t-1} - r*_{t-1}) - k3 UNC_t
#
source("PresentationPlotScripts/consistent_plot_style.R")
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
# STEP 9: FORECAST 2026 Q3 TO 2027 Q2
#
# Q3: dln C_Q3 = k0 + k1 dln Ydisp_Q3 - k2 gap_Q2 - k3 UNC_Q3
#                - k4 Tcan_Q3 + k5 dln C_Q2
# Q4: uses gap_Q3, the Q3 forecast of dln C, and three Canadian
#     tariff scenarios (only once T^CAN is in the model).
# 2027 Q1: uses gap_Q4 and the Q4 forecast of dln C; each scenario's
#     T^CAN stays at its Q4 level and uncertainty stays at its Q3 value.
# r* is held at its last estimated value.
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
#    2027 Q1: same TD table, 3.3% annualized.
ydisp_growth_q1_2027_pct <- 100 * ((1 + 3.3 / 100)^(1 / 4) - 1)
#    2027 Q2: same TD table, 3.9% annualized.
ydisp_growth_q2_2027_pct <- 100 * ((1 + 3.9 / 100)^(1 / 4) - 1)

# 5b) Real rate gap, 2026 Q4 (enters 2027 Q1 lagged): overnight rate held at
#     2.25% (our recommendation, conditional forecast) minus Q4 CPI inflation
#     from Equation 6 by scenario; r* held at its last estimate.
overnight_rate_q4 <- 2.25 * 28 / 92 + 2.50 * 64 / 92   # = 2.42, 2026 Q4 average
overnight_rate_q1_2027 <- 2.50
#    Policy rate path: the Bank of Canada raised its target from 2.25% to 2.50%
#    on Oct 28, 2026, effective Oct 29 (28 days at 2.25%, 64 days at 2.50% in
#    Q4), and is assumed to hold at 2.50% in 2027 Q1. Source:
#    https://www.bankofcanada.ca/2026/10/fad-press-release-2026-10-28/

# CPI inflation by scenario for 2026 Q4 and 2027 Q1, for the 2027 Q1 and Q2
# real rate gaps (the gap enters lagged). Read from Equation 6's main path
# (forecasts/eq6.csv, written by 07e_equation_6_selected_path.R) if it exists.
# Otherwise: the selected Equation 6 Q4 baseline of 3.55% (Lara's levels_AR2
# model, 07d), held for 2027 Q1. run_all.R runs this equation twice, so the
# second pass always uses the final inflation path.
read_cpi_path <- function(q) {
  f <- file.path("forecasts", "eq6.csv")
  if (file.exists(f)) {
    d <- read_csv(f, show_col_types = FALSE) %>% filter(quarter == q)
    v <- setNames(d$pi, d$scenario)[c("lower", "same", "higher")]
    if (!anyNA(v)) {
      cat("  ", q, " CPI inflation from forecasts/eq6.csv: ", paste(round(unname(v), 2), collapse = " / "), "\n", sep = "")
      return(unname(v))
    }
  }
  cat("  ", q, " CPI inflation: selected Equation 6 Q4 baseline, 3.55% (fallback)\n", sep = "")
  c(3.55, 3.55, 3.55)
}
cpi_q4_by_scenario <- read_cpi_path("2026 Q4")
cpi_q1_2027_by_scenario <- read_cpi_path("2027 Q1")

# Saves the forecast path so Equations 5 to 7 can read it (forecasts/*.csv).
# growth = 100 x quarterly log change; level in this equation's units.
# Scenarios in the order lower, same, higher; Q3 is the same in all three.
save_forecast <- function(dln_q3, level_q3, dln_q4, level_q4, dln_q1, level_q1,
                          dln_q2, level_q2, file) {
  dir.create("forecasts", showWarnings = FALSE)
  scen <- c("lower", "same", "higher")
  tibble(scenario = rep(scen, 4),
         quarter  = rep(c("2026 Q3", "2026 Q4", "2027 Q1", "2027 Q2"), each = 3),
         growth   = 100 * c(rep(dln_q3, 3), rep_len(dln_q4, 3), rep_len(dln_q1, 3),
                            rep_len(dln_q2, 3)),
         level    = c(rep(level_q3, 3), rep_len(level_q4, 3), rep_len(level_q1, 3),
                      rep_len(level_q2, 3))) %>%
    write_csv(file.path("forecasts", file))
  cat("Saved forecasts/", file, " (2026 Q3 to 2027 Q2)\n", sep = "")
}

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
      c_real_q4     = c_real_q3 * exp(dlnc_q4),
      # 2027 Q1: lagged real rate gap = Q4 (2.25% minus Q4 CPI inflation, by
      # scenario); T^CAN unchanged from Q4; EPU unchanged (change = 0)
      r_gap_q4      = (overnight_rate_q4 - rep_len(cpi_q4_by_scenario, n())) - last_obs$r_star,
      dlnc_q1_27    = pmap_dbl(list(tariff_q4, r_gap_q4, dlnc_q4), function(t, g, lag)
        predict_dlnc(
          dln_ydisp  = log(1 + ydisp_growth_q1_2027_pct / 100),
          r_gap_lag1 = g,
          unc        = epu_q4 / 100,
          d_unc      = 0,
          tariff     = t,
          dln_c_lag1 = lag
        )),
      growth_q1_27_pct = round(100 * dlnc_q1_27, 2),
      c_real_q1_27  = c_real_q4 * exp(dlnc_q1_27),
      # 2027 Q2: lagged real rate gap = 2027 Q1 (2.50% minus Q1 inflation)
      r_gap_q1_27   = (overnight_rate_q1_2027 - rep_len(cpi_q1_2027_by_scenario, n())) - last_obs$r_star,
      dlnc_q2_27    = pmap_dbl(list(tariff_q4, r_gap_q1_27, dlnc_q1_27), function(t, g, lag)
        predict_dlnc(
          dln_ydisp  = log(1 + ydisp_growth_q2_2027_pct / 100),
          r_gap_lag1 = g,
          unc        = epu_q4 / 100,
          d_unc      = 0,
          tariff     = t,
          dln_c_lag1 = lag
        )),
      growth_q2_27_pct = round(100 * dlnc_q2_27, 2),
      c_real_q2_27  = c_real_q1_27 * exp(dlnc_q2_27)
    )
  save_forecast(dlnc_q3, c_q3, forecast_table$dlnc_q4, forecast_table$c_real_q4,
                forecast_table$dlnc_q1_27, forecast_table$c_real_q1_27,
                forecast_table$dlnc_q2_27, forecast_table$c_real_q2_27, "eq3.csv")

  # For the 3-year projection (09_projection_2029.R): the final model and the
  # 2027 Q2 values the projection starts from.
  saveRDS(list(model          = m_final,
               covid_zero     = covid_zero,
               r_star         = last_obs$r_star,
               unc            = epu_q4 / 100,
               tariff         = setNames(forecast_table$tariff_q4, c("lower", "same", "higher")),
               dln_c_last     = setNames(forecast_table$dlnc_q2_27, c("lower", "same", "higher")),
               dln_ydisp_last = log(1 + ydisp_growth_q2_2027_pct / 100),
               dln_ydisp_mean = mean(eq3$dln_ydisp, na.rm = TRUE)),
          file.path("forecasts", "eq3_model.rds"))
  forecast_table <- forecast_table %>%
    select(scenario, tariff_q4, growth_q3_pct, c_real_q3, growth_q4_pct, c_real_q4,
           growth_q1_27_pct, c_real_q1_27, growth_q2_27_pct, c_real_q2_27)

  cat("\n===== Forecast: real household consumption, 2026 Q3 to 2027 Q2 =====\n")
  cat("Growth in % per quarter; levels in millions of chained 2017 CAD (annual rate)\n")
  print(forecast_table, width = Inf)
}
