# ============================================================
# ECON 4N03 - Bank of Canada Governor's Challenge
# Equation 1A: Canadian Exports to the United States
#
#   dln X_t = a0 + a1 dln Y_t^US - a2 dln q_{t-1} - a3 T_t^US
#             + a4 dln X_{t-1} + e_t
#
# Steps follow the course slides:
#   1 collect data, 2 plot, 3 test stationarity, 4 transform,
#   5 construct lags, 6 estimate (OLS), 7 diagnostics,
#   8 interpret, 9 forecast
# ============================================================

# Run once per computer, then leave commented out
# install.packages(c(
#   "cansim",
#   "tidyverse",
#   "janitor",
#   "zoo",
#   "quantmod",
#   "tseries",
#   "lmtest",
#   "sandwich"
# ))

library(cansim)
library(tidyverse)
library(janitor)
library(zoo)
library(quantmod)
library(tseries)   # ADF unit root tests
library(lmtest)    # bgtest(), bptest(), coeftest()
library(sandwich)  # Newey-West (HAC) standard errors

# Course instruction: quarterly data from 1995 Q1 to 2026 Q2
start_q <- as.yearqtr("1995 Q1")
end_q   <- as.yearqtr("2026 Q2")

# StatCan ref_date is "YYYY-MM" (month, not quarter), so parse as year-month first
to_quarter <- function(ref_date) {
  as.yearqtr(as.yearmon(ref_date, "%Y-%m"))
}

# ============================================================
# STEP 1: DATA COLLECTION
# ============================================================

# ------------------------------------------------------------
# 1.1 Nominal merchandise exports to the US (StatCan 12-10-0127)
#     Note: this table starts in 1997 Q1, so the sample starts there
# ------------------------------------------------------------

trade_raw <- get_cansim("12-10-0127-01") %>%
  clean_names()

x_us_nominal <- trade_raw %>%
  filter(
    basis == "Balance of payments",
    seasonal_adjustment == "Seasonally adjusted",
    trade == "Export",
    principal_trading_partners == "United States"
  ) %>%
  transmute(
    quarter = to_quarter(ref_date),
    x_us_nominal = value
  ) %>%
  filter(quarter >= start_q, quarter <= end_q)

# Should return zero rows (one observation per quarter)
print(x_us_nominal %>% count(quarter) %>% filter(n > 1))
print(range(x_us_nominal$quarter))

# ------------------------------------------------------------
# 1.2 Export price deflator (StatCan 36-10-0104, GDP expenditure)
#     Implicit deflator = current prices / chained (2017) dollars
#     Used because the trade price index (12-10-0169) only starts in 2017
# ------------------------------------------------------------

gdp_raw <- get_cansim("36-10-0104-01") %>%
  clean_names()

# Uncomment to check exact labels if the filter below returns nothing
# print(names(gdp_raw))
# print(unique(gdp_raw$prices))
# print(unique(gdp_raw$seasonal_adjustment))
# print(unique(gdp_raw$estimates))

export_deflator <- gdp_raw %>%
  filter(
    estimates == "Exports of goods",
    seasonal_adjustment == "Seasonally adjusted at annual rates",
    prices %in% c("Current prices", "Chained (2017) dollars")
  ) %>%
  transmute(
    quarter = to_quarter(ref_date),
    prices,
    value
  ) %>%
  pivot_wider(names_from = prices, values_from = value) %>%
  transmute(
    quarter,
    export_price_index = 100 * `Current prices` / `Chained (2017) dollars`
  ) %>%
  filter(quarter >= start_q, quarter <= end_q)

if (nrow(export_deflator) == 0) {
  stop("export_deflator is empty: check the filter labels with the unique() lines above")
}

print(export_deflator %>% count(quarter) %>% filter(n > 1))
print(range(export_deflator$quarter))

# ------------------------------------------------------------
# 1.3 Real exports to the US
# ------------------------------------------------------------

x_us <- x_us_nominal %>%
  left_join(export_deflator, by = "quarter") %>%
  mutate(x_us_real = x_us_nominal / (export_price_index / 100))

# ------------------------------------------------------------
# 1.4 US real GDP (FRED GDPC1)
#     Published as a seasonally adjusted ANNUAL rate, so divide by 4
#     (the log difference is unaffected, but the level is correct)
# ------------------------------------------------------------

getSymbols("GDPC1", src = "FRED", auto.assign = TRUE)

y_us <- tibble(
  date = index(GDPC1),
  y_us_real_saar = as.numeric(GDPC1)
) %>%
  mutate(
    quarter = as.yearqtr(date),
    y_us_real = y_us_real_saar / 4
  ) %>%
  select(quarter, y_us_real) %>%
  filter(quarter >= start_q, quarter <= end_q)

# ------------------------------------------------------------
# 1.5 Real effective exchange rate, Canada (FRED CCRETT01CAQ661N)
#     Higher value = stronger (appreciated) Canadian dollar
# ------------------------------------------------------------

getSymbols("CCRETT01CAQ661N", src = "FRED", auto.assign = TRUE)

q_real <- tibble(
  date = index(CCRETT01CAQ661N),
  q_real = as.numeric(CCRETT01CAQ661N)
) %>%
  mutate(quarter = as.yearqtr(date)) %>%
  select(quarter, q_real) %>%
  filter(quarter >= start_q, quarter <= end_q)

# ------------------------------------------------------------
# 1.6 US tariff rate on Canadian goods (%)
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
# 1.7 Combine
# ------------------------------------------------------------

eq1a_raw <- x_us %>%
  left_join(y_us, by = "quarter") %>%
  left_join(q_real, by = "quarter") %>%
  left_join(tariff_us, by = "quarter") %>%
  arrange(quarter)

glimpse(eq1a_raw)
print(head(eq1a_raw, 10))
print(tail(eq1a_raw, 10))

print(colSums(is.na(eq1a_raw)))
print(range(eq1a_raw$quarter))
print(nrow(eq1a_raw))

# ============================================================
# STEP 2: PLOT THE DATA
# ============================================================

sample_label <- paste(range(eq1a_raw$quarter), collapse = " to ")

base_plot <- function(data, yvar, title, ylab) {
  ggplot(data, aes(x = quarter, y = {{ yvar }})) +
    geom_line(linewidth = 0.7) +
    scale_x_yearqtr(format = "%Y") +
    labs(
      title = title,
      subtitle = sample_label,
      x = "Quarter",
      y = ylab
    ) +
    theme_minimal()
}

p_exports <- base_plot(
  eq1a_raw, x_us_real,
  "Real Canadian Merchandise Exports to the United States",
  "Millions of 2017 CAD"
)
print(p_exports)

p_us_gdp <- base_plot(
  eq1a_raw, y_us_real,
  "US Real GDP",
  "Billions of chained 2017 USD (quarterly)"
)
print(p_us_gdp)

p_q <- base_plot(
  eq1a_raw, q_real,
  "Canadian Real Effective Exchange Rate",
  "Index (higher = stronger CAD)"
)
print(p_q)

# Gap at 2025 Q1 to Q2 is the two missing tariff values
p_tariff <- base_plot(
  eq1a_raw, tariff_us,
  "US Tariff Rate on Canadian Goods",
  "Tariff rate (%)"
) +
  geom_point(size = 1)
print(p_tariff)

p_exports_shocks <- p_exports +
  geom_vline(xintercept = as.numeric(as.yearqtr("2008 Q4")), linetype = "dashed") +
  geom_vline(xintercept = as.numeric(as.yearqtr("2020 Q1")), linetype = "dashed") +
  geom_vline(xintercept = as.numeric(as.yearqtr("2025 Q1")), linetype = "dashed") +
  labs(caption = "Dashed lines: 2008 Q4 (financial crisis), 2020 Q1 (COVID-19), 2025 Q1 (US tariffs)")
print(p_exports_shocks)

p_logs <- eq1a_raw %>%
  transmute(
    quarter,
    `log real exports to US` = log(x_us_real),
    `log US real GDP` = log(y_us_real),
    `log real exchange rate` = log(q_real)
  ) %>%
  pivot_longer(-quarter, names_to = "variable", values_to = "value") %>%
  ggplot(aes(x = quarter, y = value)) +
  geom_line(linewidth = 0.7) +
  scale_x_yearqtr(format = "%Y") +
  facet_wrap(~ variable, ncol = 1, scales = "free_y") +
  labs(
    title = "Equation 1A Variables in Logs",
    subtitle = sample_label,
    x = "Quarter",
    y = "Natural log"
  ) +
  theme_minimal()
print(p_logs)

# ============================================================
# STEPS 4 AND 5: TRANSFORM AND CONSTRUCT LAGS
# (done before the ADF tests so the differences can be tested too)
# ============================================================

eq1a <- eq1a_raw %>%
  arrange(quarter) %>%
  mutate(
    # Log levels
    ln_x = log(x_us_real),
    ln_y = log(y_us_real),
    ln_q = log(q_real),

    # Log differences (x 100 = approximate % growth per quarter)
    dln_x = ln_x - dplyr::lag(ln_x),
    dln_y = ln_y - dplyr::lag(ln_y),
    dln_q = ln_q - dplyr::lag(ln_q),

    # Lags required by Equation 1A
    dln_q_lag1 = dplyr::lag(dln_q),
    dln_x_lag1 = dplyr::lag(dln_x),

    # COVID impulse dummies: collapse in 2020 Q2, rebound in 2020 Q3
    d_2020q2 = as.numeric(quarter == as.yearqtr("2020 Q2")),
    d_2020q3 = as.numeric(quarter == as.yearqtr("2020 Q3")),

    # Structural-break indicators (course slides)
    D_gfc   = as.numeric(quarter >= as.yearqtr("2009 Q1")),
    D_covid = as.numeric(quarter >= as.yearqtr("2020 Q1") &
                         quarter <= as.yearqtr("2021 Q4"))
  )

# Plot the growth rates: these are what enter the regression
p_growth <- eq1a %>%
  transmute(
    quarter,
    `dln real exports to US` = dln_x,
    `dln US real GDP` = dln_y,
    `dln real exchange rate` = dln_q
  ) %>%
  pivot_longer(-quarter, names_to = "variable", values_to = "value") %>%
  ggplot(aes(x = quarter, y = value)) +
  geom_hline(yintercept = 0, colour = "grey60") +
  geom_line(linewidth = 0.6) +
  scale_x_yearqtr(format = "%Y") +
  facet_wrap(~ variable, ncol = 1, scales = "free_y") +
  labs(
    title = "Equation 1A Variables in Log Differences",
    subtitle = sample_label,
    x = "Quarter",
    y = "Quarterly log change"
  ) +
  theme_minimal()
print(p_growth)

# Save all plots to a "plots" folder next to this script's working directory
dir.create("plots", showWarnings = FALSE)
ggsave("plots/2A_real_exports.png",       p_exports,        width = 8, height = 5, dpi = 300)
ggsave("plots/2B_us_gdp.png",             p_us_gdp,         width = 8, height = 5, dpi = 300)
ggsave("plots/2C_real_exchange_rate.png", p_q,              width = 8, height = 5, dpi = 300)
ggsave("plots/2D_tariff.png",             p_tariff,         width = 8, height = 5, dpi = 300)
ggsave("plots/2E_exports_shocks.png",     p_exports_shocks, width = 8, height = 5, dpi = 300)
ggsave("plots/2F_logs.png",               p_logs,           width = 8, height = 8, dpi = 300)
ggsave("plots/2G_growth.png",             p_growth,         width = 8, height = 8, dpi = 300)

# ============================================================
# STEP 3: TEST STATIONARITY (ADF)
# H0: unit root (non-stationary). Reject H0 if p < 0.05.
# tseries::adf.test includes a constant and a linear time trend,
# i.e. the "deterministic trend" version of the test in the slides.
# p-values are bounded: 0.01 means "0.01 or smaller".
# The tariff is a policy level that is flat for 28 years, so an ADF
# test on it is not informative; it enters in levels as in the slides.
# ============================================================

adf_p <- function(x) {
  suppressWarnings(adf.test(na.omit(x))$p.value)
}

adf_table <- tibble(
  variable     = c("ln_x", "ln_y", "ln_q"),
  p_level      = map_dbl(variable, ~ adf_p(eq1a[[.x]])),
  p_difference = map_dbl(variable, ~ adf_p(diff(eq1a[[.x]])))
) %>%
  mutate(
    level_stationary      = p_level < 0.05,
    difference_stationary = p_difference < 0.05,
    order = case_when(
      level_stationary      ~ "I(0)",
      difference_stationary ~ "I(1)",
      TRUE                  ~ "check"
    )
  )

cat("\n===== ADF unit root tests =====\n")
print(adf_table)

# ============================================================
# STEPS 6 AND 7: ESTIMATE WITH OLS AND RUN DIAGNOSTICS
# Expected signs: dln_y (+), dln_q_lag1 (-), tariff_us (-),
#                 dln_x_lag1 (persistence, usually between 0 and 1)
# ============================================================

# Variance inflation factors (computed directly, no extra package)
vif_manual <- function(model) {
  X <- model.matrix(model)[, -1, drop = FALSE]
  X <- X[, apply(X, 2, var) > 0, drop = FALSE]
  sapply(colnames(X), function(v) {
    r2 <- summary(lm(X[, v] ~ X[, colnames(X) != v, drop = FALSE]))$r.squared
    1 / (1 - r2)
  })
}

# Full set of diagnostics from the slides for one model
run_diagnostics <- function(model, name) {
  cat("\n\n==================== ", name, " ====================\n", sep = "")
  print(summary(model))

  cat("\n--- Breusch-Godfrey, 1 lag (H0: no serial correlation) ---\n")
  print(bgtest(model, order = 1))

  cat("--- Breusch-Godfrey, 4 lags (H0: no serial correlation) ---\n")
  print(bgtest(model, order = 4))

  cat("--- Breusch-Pagan (H0: homoskedastic errors) ---\n")
  print(bptest(model))

  cat("--- Variance inflation factors (above 10 = multicollinearity concern) ---\n")
  print(round(vif_manual(model), 2))

  # Robust standard errors in case serial correlation or
  # heteroskedasticity is detected above. Ignore the robust SEs
  # on the one-quarter dummies themselves.
  cat("--- Newey-West (HAC) robust standard errors ---\n")
  print(coeftest(model, vcov = NeweyWest(model, prewhite = FALSE)))
}

# ------------------------------------------------------------
# Model 1: Equation 1A exactly as specified in the course
# ------------------------------------------------------------

m_base <- lm(
  dln_x ~ dln_y + dln_q_lag1 + tariff_us + dln_x_lag1,
  data = eq1a
)

run_diagnostics(m_base, "Model 1: Equation 1A (course specification)")

# ------------------------------------------------------------
# Model 2: Equation 1A plus COVID impulse dummies
# The 2020 Q2 collapse and Q3 rebound are one-off outliers that can
# distort the other coefficients and cause residual problems.
# ------------------------------------------------------------

m_covid <- lm(
  dln_x ~ dln_y + dln_q_lag1 + tariff_us + dln_x_lag1 + d_2020q2 + d_2020q3,
  data = eq1a
)

run_diagnostics(m_covid, "Model 2: Equation 1A + COVID dummies")

# ============================================================
# STRUCTURAL BREAK TESTS (course slides)
# Interact the break dummy with the explanatory variables and
# F-test the added terms jointly. p < 0.05 = evidence of a break.
# The tariff is not interacted: it is constant at 0.1 before 2025,
# so its interaction would be perfectly collinear with the dummy.
# ============================================================

m_break_gfc <- lm(
  dln_x ~ tariff_us + (dln_y + dln_q_lag1 + dln_x_lag1) * D_gfc,
  data = eq1a
)

m_break_covid <- lm(
  dln_x ~ tariff_us + (dln_y + dln_q_lag1 + dln_x_lag1) * D_covid,
  data = eq1a
)

cat("\n\n===== Structural break test: Great Recession (2009 Q1 onward) =====\n")
print(summary(m_break_gfc))
print(anova(m_base, m_break_gfc))

cat("\n\n===== Structural break test: COVID window (2020 Q1 to 2021 Q4) =====\n")
print(summary(m_break_covid))
print(anova(m_base, m_break_covid))

# ------------------------------------------------------------
# Residual plot and autocorrelation for the chosen model
# ------------------------------------------------------------

# Model used for interpretation and forecasting.
# Switch to m_base if you prefer the specification without dummies.
m_final <- m_covid

resid_df <- tibble(
  quarter  = eq1a$quarter[as.integer(names(residuals(m_final)))],
  residual = residuals(m_final)
)

p_resid <- ggplot(resid_df, aes(x = quarter, y = residual)) +
  geom_hline(yintercept = 0, colour = "grey60") +
  geom_line(linewidth = 0.6) +
  geom_point(size = 0.8) +
  scale_x_yearqtr(format = "%Y") +
  labs(
    title = "Equation 1A Residuals (final model)",
    x = "Quarter",
    y = "Residual"
  ) +
  theme_minimal()
print(p_resid)
ggsave("plots/3A_residuals.png", p_resid, width = 8, height = 5, dpi = 300)

acf(resid_df$residual, main = "ACF of Equation 1A residuals (final model)")

# Side-by-side coefficients
coef_table <- bind_rows(
  tibble(model = "1: course spec", term = names(coef(m_base)),  estimate = coef(m_base)),
  tibble(model = "2: + COVID",     term = names(coef(m_covid)), estimate = coef(m_covid))
) %>%
  mutate(estimate = round(estimate, 4)) %>%
  pivot_wider(names_from = model, values_from = estimate)

cat("\n===== Coefficient comparison =====\n")
print(coef_table, n = Inf)

cat("\nObservations used: Model 1 =", nobs(m_base),
    "| Model 2 =", nobs(m_covid), "\n")

# ============================================================
# STEP 9: FORECAST 2026 Q3 AND Q4
#
# Q3: dln X_Q3 = a0 + a1 dln Y_Q3 - a2 dln q_Q2 - a3 T_Q3 + a4 dln X_Q2
#     dln q_Q2 and dln X_Q2 are observed; dln Y_Q3 is an estimate;
#     T_Q3 is the tariff currently in place.
# Q4: uses dln q_Q3 (Q3 has ended), the Q3 forecast of dln X, and
#     three tariff scenarios: lower, same as today, higher.
#
# Fill in the inputs below. The forecast is skipped until they are set.
# ============================================================

# US GDP growth forecasts are usually published as ANNUALIZED %
# (e.g. "2.0%"). This converts them to a quarterly log change.
annualized_to_qlog <- function(g_annualized_pct) {
  log(1 + g_annualized_pct / 100) / 4
}

# --- INPUTS (TODO) -----------------------------------------
us_gdp_growth_q3_annualized <- NA  # % annualized, e.g. BEA advance estimate or GDPNow
us_gdp_growth_q4_annualized <- NA  # % annualized, e.g. a published consensus forecast
q_real_q3_2026              <- NA  # real exchange rate index level for 2026 Q3
tariff_q3_2026              <- NA  # tariff rate in effect in Q3 (%)
tariff_q4_lower             <- NA  # Q4 scenario: lower tariff (%)
tariff_q4_higher            <- NA  # Q4 scenario: higher tariff (%)
# ------------------------------------------------------------

forecast_inputs <- c(
  us_gdp_growth_q3_annualized, us_gdp_growth_q4_annualized,
  q_real_q3_2026, tariff_q3_2026, tariff_q4_lower, tariff_q4_higher
)

if (any(is.na(forecast_inputs))) {
  cat("\nForecast skipped: fill in the six INPUTS in Step 9 and rerun.\n")
} else {

  last_obs <- eq1a %>% filter(quarter == as.yearqtr("2026 Q2"))

  predict_dlnx <- function(dln_y, dln_q_lag1, tariff, dln_x_lag1) {
    newdata <- tibble(
      dln_y = dln_y,
      dln_q_lag1 = dln_q_lag1,
      tariff_us = tariff,
      dln_x_lag1 = dln_x_lag1,
      d_2020q2 = 0,
      d_2020q3 = 0
    )
    as.numeric(predict(m_final, newdata = newdata))
  }

  # 2026 Q3
  dlnx_q3 <- predict_dlnx(
    dln_y      = annualized_to_qlog(us_gdp_growth_q3_annualized),
    dln_q_lag1 = last_obs$dln_q,
    tariff     = tariff_q3_2026,
    dln_x_lag1 = last_obs$dln_x
  )
  x_q3 <- last_obs$x_us_real * exp(dlnx_q3)

  # 2026 Q4 under three tariff scenarios
  dln_q_q3 <- log(q_real_q3_2026) - last_obs$ln_q

  forecast_table <- tibble(
    scenario  = c("Lower tariff", "Same as today", "Higher tariff"),
    tariff_q4 = c(tariff_q4_lower, tariff_q3_2026, tariff_q4_higher)
  ) %>%
    mutate(
      dlnx_q3      = dlnx_q3,
      x_real_q3    = x_q3,
      dlnx_q4      = map_dbl(tariff_q4, ~ predict_dlnx(
        dln_y      = annualized_to_qlog(us_gdp_growth_q4_annualized),
        dln_q_lag1 = dln_q_q3,
        tariff     = .x,
        dln_x_lag1 = dlnx_q3
      )),
      x_real_q4    = x_real_q3 * exp(dlnx_q4),
      growth_q3_pct = round(100 * dlnx_q3, 2),
      growth_q4_pct = round(100 * dlnx_q4, 2)
    ) %>%
    select(scenario, tariff_q4, growth_q3_pct, x_real_q3, growth_q4_pct, x_real_q4)

  cat("\n===== Forecast: real exports to the US, 2026 Q3 and Q4 =====\n")
  cat("Growth in % per quarter; levels in millions of 2017 CAD\n")
  print(forecast_table)
}