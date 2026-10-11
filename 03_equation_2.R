# ============================================================
# ECON 4N03 - Bank of Canada Governor's Challenge
# Equation 2: Real Business Investment
#
#   dln I_t = g0 + g1 dln Y_{t-1} - g2 (r_{t-1} - r*_{t-1}) - g3 UNC_t
#             - g4 T_t^US + g5 dln P_t^oil + g6 dln I_{t-1} + e_t
#
# I     = real business investment (non-residential structures,
#         machinery and equipment)
# Y     = Canadian real GDP
# r     = Canadian real interest rate = overnight rate - CPI inflation
# r*    = neutral real rate (estimated: see Step 1.5)
# UNC   = Economic Policy Uncertainty index for Canada
# T^US  = US tariff rate on Canadian goods (same series as 1A)
# P^oil = WTI crude oil price
#
# Same nine steps as Equations 1A and 1B.
# ============================================================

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

start_q <- as.yearqtr("1995 Q1")
end_q   <- as.yearqtr("2026 Q2")

# StatCan ref_date is "YYYY-MM" (month, not quarter), so parse as year-month first
to_quarter <- function(ref_date) {
  as.yearqtr(as.yearmon(ref_date, "%Y-%m"))
}

# Download a monthly FRED series and average it to quarters
# (only complete quarters with all 3 months are kept)
fred_monthly_to_quarterly <- function(code, name) {
  x <- getSymbols(code, src = "FRED", auto.assign = FALSE)
  tibble(date = index(x), value = as.numeric(x[, 1])) %>%
    mutate(quarter = as.yearqtr(date)) %>%
    group_by(quarter) %>%
    summarise(value = mean(value, na.rm = TRUE), n_months = n(), .groups = "drop") %>%
    filter(n_months == 3) %>%
    select(quarter, !!name := value)
}

# ============================================================
# STEP 1: DATA COLLECTION
# ============================================================

# ------------------------------------------------------------
# 1.1 Real business investment and real GDP (StatCan 36-10-0104)
#     Chained (2017) dollars, seasonally adjusted at annual rates.
#     Annual rates do not affect log differences.
# ------------------------------------------------------------

gdp_raw <- get_cansim("36-10-0104-01") %>%
  clean_names()

investment_label <- "Non-residential structures, machinery and equipment"
gdp_label        <- "Gross domestic product at market prices"

all_estimates <- unique(as.character(gdp_raw$estimates))
for (lbl in c(investment_label, gdp_label)) {
  if (!lbl %in% all_estimates) {
    cat("\nLabel not found: '", lbl, "'. Candidates in the table:\n", sep = "")
    print(all_estimates[grepl("capital|structures|machinery|intellectual|domestic product",
                              all_estimates, ignore.case = TRUE)])
    stop("Set investment_label / gdp_label to one of the labels printed above")
  }
}

real_national_accounts <- gdp_raw %>%
  mutate(estimates = as.character(estimates)) %>%
  filter(
    estimates %in% c(investment_label, gdp_label),
    seasonal_adjustment == "Seasonally adjusted at annual rates",
    prices == "Chained (2017) dollars"
  ) %>%
  transmute(
    quarter = to_quarter(ref_date),
    series  = if_else(estimates == investment_label, "i_real", "y_real"),
    value
  ) %>%
  pivot_wider(names_from = series, values_from = value) %>%
  filter(quarter >= start_q, quarter <= end_q)

print(real_national_accounts %>% count(quarter) %>% filter(n > 1))
print(range(real_national_accounts$quarter))

# ------------------------------------------------------------
# 1.2 Overnight interest rate (FRED IRSTCI01CAM156N, OECD)
#     Monthly average of the overnight money market rate, which
#     tracks the Bank of Canada policy rate. Percent.
# ------------------------------------------------------------

policy_rate <- fred_monthly_to_quarterly("IRSTCI01CAM156N", "i_nominal")

# ------------------------------------------------------------
# 1.3 CPI inflation (StatCan 18-10-0004, all-items, Canada)
#     Year-over-year % change of the quarterly average CPI.
# ------------------------------------------------------------

cpi_raw <- get_cansim("18-10-0004-01") %>%
  clean_names()

cpi <- cpi_raw %>%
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

if (nrow(cpi) == 0) {
  stop("CPI is empty: check the geo / products_and_product_groups labels in 18-10-0004")
}

# ------------------------------------------------------------
# 1.4 Real interest rate: r = overnight rate - CPI inflation (ex post)
#     Actual inflation stands in for expected inflation.
# ------------------------------------------------------------

real_rate <- policy_rate %>%
  inner_join(cpi, by = "quarter") %>%
  arrange(quarter) %>%
  mutate(r_real = i_nominal - inflation) %>%
  filter(quarter >= start_q, quarter <= end_q)

# ------------------------------------------------------------
# 1.5 Neutral real rate r*
#
# No official quarterly r* series exists for Canada. The Bank of
# Canada publishes a nominal neutral RANGE once a year (recently
# 2.25% to 3.25%), which is only available from 2014.
# Here r* is the Hodrick-Prescott trend of the real rate
# (lambda = 1600, the standard for quarterly data): the slow-moving
# level the real rate fluctuates around.
#
# Caveat for the write-up: the HP trend is less reliable at the
# ends of the sample, so the 2025 to 2026 gap should be read with
# care. An alternative is a constant r* (e.g. 0.75%, the midpoint of
# the Bank's current range minus the 2% target); set
# r_star_method <- "constant" below to use it.
# ------------------------------------------------------------

r_star_method   <- "hp"     # "hp" or "constant"
r_star_constant <- 0.75     # used only when r_star_method == "constant"

hp_trend <- function(y, lambda = 1600) {
  n <- length(y)
  D <- diff(diag(n), differences = 2)
  as.numeric(solve(diag(n) + lambda * crossprod(D), y))
}

real_rate <- real_rate %>%
  filter(!is.na(r_real)) %>%
  mutate(
    r_star = if (r_star_method == "hp") hp_trend(r_real) else r_star_constant,
    r_gap  = r_real - r_star
  )

# ------------------------------------------------------------
# 1.6 Uncertainty: Economic Policy Uncertainty index for Canada
#     (FRED CANEPUINDXM, Baker-Bloom-Davis), quarterly average,
#     divided by 100 so the coefficient is per 100 index points.
# ------------------------------------------------------------

uncertainty <- fred_monthly_to_quarterly("CANEPUINDXM", "epu") %>%
  mutate(unc = epu / 100) %>%
  filter(quarter >= start_q, quarter <= end_q)

# ------------------------------------------------------------
# 1.7 Oil price: WTI, USD per barrel (FRED MCOILWTICO), quarterly average
# ------------------------------------------------------------

oil <- fred_monthly_to_quarterly("MCOILWTICO", "p_oil") %>%
  filter(quarter >= start_q, quarter <= end_q)

# ------------------------------------------------------------
# 1.8 US tariff rate on Canadian goods (%), same series as 1A
#     Keep this block identical to 01_equation_1A.R
# ------------------------------------------------------------

tariff_us <- tibble(
  quarter = seq(start_q, end_q, by = 0.25)
) %>%
  mutate(
    tariff_us = case_when(
      quarter <= as.yearqtr("2024 Q4") ~ 0.1,

      # TODO: fill in from the SAME source as the 2025 Q3 to 2026 Q2 values.
      # Until then these two quarters are dropped from every regression.
      quarter == as.yearqtr("2025 Q1") ~ NA_real_,
      quarter == as.yearqtr("2025 Q2") ~ NA_real_,

      quarter == as.yearqtr("2025 Q3") ~ 4.4,
      quarter == as.yearqtr("2025 Q4") ~ 5.9,
      quarter == as.yearqtr("2026 Q1") ~ 5.8,
      quarter == as.yearqtr("2026 Q2") ~ 5.1,

      TRUE ~ NA_real_
    )
  )

# ------------------------------------------------------------
# 1.9 Combine
# ------------------------------------------------------------

eq2_raw <- real_national_accounts %>%
  left_join(real_rate %>% select(quarter, i_nominal, inflation, r_real, r_star, r_gap),
            by = "quarter") %>%
  left_join(uncertainty, by = "quarter") %>%
  left_join(oil, by = "quarter") %>%
  left_join(tariff_us, by = "quarter") %>%
  arrange(quarter)

glimpse(eq2_raw)
print(head(eq2_raw, 6))
print(tail(eq2_raw, 10))
print(colSums(is.na(eq2_raw)))
print(range(eq2_raw$quarter))

# ============================================================
# STEP 2: PLOT THE DATA
# ============================================================

sample_label <- paste(range(eq2_raw$quarter), collapse = " to ")

base_plot <- function(data, yvar, title, ylab) {
  ggplot(data, aes(x = quarter, y = {{ yvar }})) +
    geom_line(linewidth = 0.7) +
    scale_x_yearqtr(format = "%Y") +
    labs(title = title, subtitle = sample_label, x = "Quarter", y = ylab) +
    theme_minimal()
}

shock_lines <- list(
  geom_vline(xintercept = as.numeric(as.yearqtr("2008 Q4")), linetype = "dashed"),
  geom_vline(xintercept = as.numeric(as.yearqtr("2015 Q1")), linetype = "dashed"),
  geom_vline(xintercept = as.numeric(as.yearqtr("2020 Q1")), linetype = "dashed"),
  geom_vline(xintercept = as.numeric(as.yearqtr("2025 Q1")), linetype = "dashed")
)

p_investment <- base_plot(
  eq2_raw, i_real,
  "Real Business Investment (Non-Residential Structures, Machinery and Equipment)",
  "Millions of chained 2017 CAD (annual rate)"
) +
  shock_lines +
  labs(caption = "Dashed lines: 2008 Q4 (financial crisis), 2015 Q1 (oil price collapse), 2020 Q1 (COVID-19), 2025 Q1 (US tariffs)")
print(p_investment)

p_rates <- eq2_raw %>%
  select(quarter, `Real rate (r)` = r_real, `Neutral rate (r*)` = r_star) %>%
  pivot_longer(-quarter, names_to = "series", values_to = "value") %>%
  ggplot(aes(x = quarter, y = value, linetype = series)) +
  geom_hline(yintercept = 0, colour = "grey60") +
  geom_line(linewidth = 0.7) +
  scale_x_yearqtr(format = "%Y") +
  labs(title = "Real Interest Rate and Estimated Neutral Rate",
       subtitle = paste(sample_label, "| r* method:", r_star_method),
       x = "Quarter", y = "Percent", linetype = NULL) +
  theme_minimal() +
  theme(legend.position = "bottom")
print(p_rates)

p_gap <- base_plot(eq2_raw, r_gap, "Real Interest Rate Gap (r - r*)", "Percentage points") +
  geom_hline(yintercept = 0, colour = "grey60")
print(p_gap)

p_unc <- base_plot(eq2_raw, epu, "Economic Policy Uncertainty Index, Canada", "Index") +
  shock_lines
print(p_unc)

p_oil <- base_plot(eq2_raw, p_oil, "WTI Crude Oil Price", "USD per barrel")
print(p_oil)

dir.create("plots", showWarnings = FALSE)
ggsave("plots/2_2A_investment.png",   p_investment, width = 9, height = 5, dpi = 300)
ggsave("plots/2_2B_real_rates.png",   p_rates,      width = 8, height = 5, dpi = 300)
ggsave("plots/2_2C_rate_gap.png",     p_gap,        width = 8, height = 5, dpi = 300)
ggsave("plots/2_2D_uncertainty.png",  p_unc,        width = 8, height = 5, dpi = 300)
ggsave("plots/2_2E_oil.png",          p_oil,        width = 8, height = 5, dpi = 300)

# ============================================================
# STEPS 4 AND 5: TRANSFORM AND CONSTRUCT LAGS
# ============================================================

eq2 <- eq2_raw %>%
  arrange(quarter) %>%
  mutate(
    ln_i   = log(i_real),
    ln_y   = log(y_real),
    ln_oil = log(p_oil),

    dln_i   = ln_i - dplyr::lag(ln_i),
    dln_y   = ln_y - dplyr::lag(ln_y),
    dln_oil = ln_oil - dplyr::lag(ln_oil),

    # Change in uncertainty: the ADF test finds the EPU level is I(1),
    # so Model 3 uses this stationary first difference instead
    d_unc = unc - dplyr::lag(unc),

    # Lags required by Equation 2
    dln_y_lag1 = dplyr::lag(dln_y),
    r_gap_lag1 = dplyr::lag(r_gap),
    dln_i_lag1 = dplyr::lag(dln_i),

    # COVID impulse dummies: collapse in 2020 Q2, rebound in 2020 Q3
    d_2020q2 = as.numeric(quarter == as.yearqtr("2020 Q2")),
    d_2020q3 = as.numeric(quarter == as.yearqtr("2020 Q3")),

    D_gfc   = as.numeric(quarter >= as.yearqtr("2009 Q1")),
    D_covid = as.numeric(quarter >= as.yearqtr("2020 Q1") &
                         quarter <= as.yearqtr("2021 Q4"))
  )

p_growth <- eq2 %>%
  transmute(
    quarter,
    `dln real business investment` = dln_i,
    `dln real GDP`                 = dln_y,
    `dln oil price`                = dln_oil
  ) %>%
  pivot_longer(-quarter, names_to = "variable", values_to = "value") %>%
  ggplot(aes(x = quarter, y = value)) +
  geom_hline(yintercept = 0, colour = "grey60") +
  geom_line(linewidth = 0.6) +
  scale_x_yearqtr(format = "%Y") +
  facet_wrap(~ variable, ncol = 1, scales = "free_y") +
  labs(title = "Equation 2 Variables in Log Differences",
       subtitle = sample_label, x = "Quarter", y = "Quarterly log change") +
  theme_minimal()
print(p_growth)
ggsave("plots/2_2F_growth.png", p_growth, width = 8, height = 8, dpi = 300)

# ============================================================
# STEP 3: TEST STATIONARITY (ADF)
# H0: unit root. Reject if p < 0.05. 0.01 means "0.01 or smaller".
# The rate gap and uncertainty enter in LEVELS in Equation 2, so they
# should be stationary (I(0)). The gap is stationary by construction
# when r* is an HP trend.
# ============================================================

adf_p <- function(x) {
  suppressWarnings(adf.test(na.omit(x))$p.value)
}

adf_table <- tibble(
  variable     = c("ln_i", "ln_y", "ln_oil", "r_gap", "unc"),
  enters_as    = c("log difference", "log difference", "log difference", "level", "level"),
  p_level      = map_dbl(variable, ~ adf_p(eq2[[.x]])),
  p_difference = map_dbl(variable, ~ adf_p(diff(na.omit(eq2[[.x]]))))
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
# Expected signs: dln_y_lag1 (+), r_gap_lag1 (-), unc (-),
#                 tariff_us (-), dln_oil (+), dln_i_lag1 (0 to 1)
# ============================================================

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

# Model 1: Equation 2 exactly as specified in the course
m_base <- lm(
  dln_i ~ dln_y_lag1 + r_gap_lag1 + unc + tariff_us + dln_oil + dln_i_lag1,
  data = eq2
)
run_diagnostics(m_base, "Model 1: Equation 2 (course specification)")

# Model 2: plus COVID impulse dummies (2020 Q2 collapse, Q3 rebound)
m_covid <- lm(
  dln_i ~ dln_y_lag1 + r_gap_lag1 + unc + tariff_us + dln_oil + dln_i_lag1 +
    d_2020q2 + d_2020q3,
  data = eq2
)
run_diagnostics(m_covid, "Model 2: Equation 2 + COVID dummies")

# Model 3: as Model 2, but uncertainty enters as its CHANGE (d_unc).
# The course rule is to use only stationary data, and the ADF test
# finds the EPU level non-stationary (it trends up and spikes in 2025).
# Interpretation: a rise in uncertainty this quarter lowers investment growth.
m_covid_dunc <- lm(
  dln_i ~ dln_y_lag1 + r_gap_lag1 + d_unc + tariff_us + dln_oil + dln_i_lag1 +
    d_2020q2 + d_2020q3,
  data = eq2
)
run_diagnostics(m_covid_dunc, "Model 3: Equation 2 + COVID dummies, uncertainty in first differences")

# ============================================================
# STRUCTURAL BREAK TESTS (course slides)
# Tariff not interacted: constant before 2025, so collinear with the dummy.
# ============================================================

m_break_gfc <- lm(
  dln_i ~ tariff_us + (dln_y_lag1 + r_gap_lag1 + unc + dln_oil + dln_i_lag1) * D_gfc,
  data = eq2
)
m_break_covid <- lm(
  dln_i ~ tariff_us + (dln_y_lag1 + r_gap_lag1 + unc + dln_oil + dln_i_lag1) * D_covid,
  data = eq2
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

# Switch to m_base if the COVID dummies are not needed
m_final <- m_covid

resid_df <- tibble(
  quarter  = eq2$quarter[as.integer(names(residuals(m_final)))],
  residual = residuals(m_final)
)

p_resid <- ggplot(resid_df, aes(x = quarter, y = residual)) +
  geom_hline(yintercept = 0, colour = "grey60") +
  geom_line(linewidth = 0.6) +
  geom_point(size = 0.8) +
  scale_x_yearqtr(format = "%Y") +
  labs(title = "Equation 2 Residuals (final model)", x = "Quarter", y = "Residual") +
  theme_minimal()
print(p_resid)
ggsave("plots/2_3A_residuals.png", p_resid, width = 8, height = 5, dpi = 300)

acf(resid_df$residual, main = "ACF of Equation 2 residuals (final model)")

coef_table <- bind_rows(
  tibble(model = "1: course spec", term = names(coef(m_base)),  estimate = coef(m_base)),
  tibble(model = "2: + COVID",     term = names(coef(m_covid)), estimate = coef(m_covid)),
  tibble(model = "3: + COVID, d_unc", term = names(coef(m_covid_dunc)), estimate = coef(m_covid_dunc))
) %>%
  mutate(estimate = round(estimate, 4)) %>%
  pivot_wider(names_from = model, values_from = estimate)

cat("\n===== Coefficient comparison =====\n")
print(coef_table, n = Inf)
cat("\nObservations used: Model 1 =", nobs(m_base), "| Model 2 =", nobs(m_covid),
    "| Model 3 =", nobs(m_covid_dunc), "\n")

# ============================================================
# STEP 9: FORECAST 2026 Q3 AND Q4
#
# Q3: dln I_Q3 = g0 + g1 dln Y_Q2 - g2 gap_Q2 - g3 UNC_Q3 - g4 T_Q3
#                + g5 dln Poil_Q3 + g6 dln I_Q2
#     dln Y_Q2, gap_Q2 and dln I_Q2 are observed.
# Q4: needs dln Y_Q3 and gap_Q3 (Q3 has ended), the Q3 forecast of
#     dln I, and three US tariff scenarios.
# r* for Q3 is held at its last estimated value.
# Fill in the inputs below; the forecast is skipped until they are set.
# ============================================================

# --- INPUTS (TODO) -----------------------------------------
cad_gdp_growth_q3_annualized <- NA  # % annualized, Canadian real GDP growth in 2026 Q3
overnight_rate_q3            <- NA  # average overnight rate in 2026 Q3 (%)
cpi_inflation_q3             <- NA  # year-over-year CPI inflation in 2026 Q3 (%)
epu_q3                       <- NA  # EPU index, 2026 Q3 average (raw index, e.g. 650)
epu_q4                       <- NA  # EPU index, 2026 Q4 assumption
oil_price_q3                 <- NA  # WTI, 2026 Q3 average (USD per barrel)
oil_price_q4                 <- NA  # WTI, 2026 Q4 assumption
tariff_q3_2026               <- NA  # US tariff rate in effect in Q3 (%), same as 1A
tariff_q4_lower              <- NA  # Q4 scenario: lower tariff (%)
tariff_q4_higher             <- NA  # Q4 scenario: higher tariff (%)
# ------------------------------------------------------------

forecast_inputs <- c(
  cad_gdp_growth_q3_annualized, overnight_rate_q3, cpi_inflation_q3,
  epu_q3, epu_q4, oil_price_q3, oil_price_q4,
  tariff_q3_2026, tariff_q4_lower, tariff_q4_higher
)

if (any(is.na(forecast_inputs))) {
  cat("\nForecast skipped: fill in the ten INPUTS in Step 9 and rerun.\n")
} else {

  last_obs <- eq2 %>% filter(quarter == as.yearqtr("2026 Q2"))

  predict_dlni <- function(dln_y_lag1, r_gap_lag1, unc, tariff, dln_oil, dln_i_lag1) {
    newdata <- tibble(
      dln_y_lag1 = dln_y_lag1, r_gap_lag1 = r_gap_lag1, unc = unc,
      tariff_us = tariff, dln_oil = dln_oil, dln_i_lag1 = dln_i_lag1,
      d_2020q2 = 0, d_2020q3 = 0
    )
    as.numeric(predict(m_final, newdata = newdata))
  }

  # 2026 Q3
  dlni_q3 <- predict_dlni(
    dln_y_lag1 = last_obs$dln_y,
    r_gap_lag1 = last_obs$r_gap,
    unc        = epu_q3 / 100,
    tariff     = tariff_q3_2026,
    dln_oil    = log(oil_price_q3) - last_obs$ln_oil,
    dln_i_lag1 = last_obs$dln_i
  )
  i_q3 <- last_obs$i_real * exp(dlni_q3)

  # Inputs for 2026 Q4 that come from Q3
  dln_y_q3 <- log(1 + cad_gdp_growth_q3_annualized / 100) / 4
  r_gap_q3 <- (overnight_rate_q3 - cpi_inflation_q3) - last_obs$r_star

  forecast_table <- tibble(
    scenario  = c("Lower tariff", "Same as today", "Higher tariff"),
    tariff_q4 = c(tariff_q4_lower, tariff_q3_2026, tariff_q4_higher)
  ) %>%
    mutate(
      growth_q3_pct = round(100 * dlni_q3, 2),
      i_real_q3     = i_q3,
      dlni_q4       = map_dbl(tariff_q4, ~ predict_dlni(
        dln_y_lag1 = dln_y_q3,
        r_gap_lag1 = r_gap_q3,
        unc        = epu_q4 / 100,
        tariff     = .x,
        dln_oil    = log(oil_price_q4) - log(oil_price_q3),
        dln_i_lag1 = dlni_q3
      )),
      growth_q4_pct = round(100 * dlni_q4, 2),
      i_real_q4     = i_real_q3 * exp(dlni_q4)
    ) %>%
    select(scenario, tariff_q4, growth_q3_pct, i_real_q3, growth_q4_pct, i_real_q4)

  cat("\n===== Forecast: real business investment, 2026 Q3 and Q4 =====\n")
  cat("Growth in % per quarter; levels in millions of chained 2017 CAD (annual rate)\n")
  print(forecast_table)
}