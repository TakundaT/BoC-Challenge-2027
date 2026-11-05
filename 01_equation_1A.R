# ============================================================
# ECON 4N03 - Bank of Canada Governor's Challenge
# Equation 1A: Canadian Exports to the United States
#
#   dln X_t = a0 + a1 dln Y_t^US - a2 dln q_{t-1} - a3 T_t^US
#
source("PresentationPlotScripts/consistent_plot_style.R")
#             + a4 dln X_{t-1} + e_t
#
# Steps follow the course slides:
#   1 collect data, 2 plot, 3 test stationarity, 4 transform,
#   5 construct lags, 6 estimate (OLS), 7 diagnostics,
#   8 interpret, 9 forecast
# ============================================================

# ------------------------------------------------------------
# DATA SOURCES (every series used in this script)
# ------------------------------------------------------------
# Merchandise trade by partner (quarterly)
#   Source: Statistics Canada table 12-10-0127-01, balance of payments basis, seasonally adjusted
#   Link:   https://www150.statcan.gc.ca/t1/tbl1/en/tv.action?pid=1210012701
#   Use:    exports to the United States (nominal, C$ millions)
# National accounts, expenditure-based (quarterly)
#   Source: Statistics Canada table 36-10-0104-01, seasonally adjusted at annual rates
#   Link:   https://www150.statcan.gc.ca/t1/tbl1/en/tv.action?pid=3610010401
#   Use:    'Exports of goods' current and chained 2017 $: implicit export deflator
# US real GDP
#   Source: US BEA via FRED, GDPC1 (billions of chained 2017 USD, SAAR)
#   Link:   https://fred.stlouisfed.org/series/GDPC1
#   Use:    divided by 4, log difference
# Real effective exchange rate, Canada
#   Source: OECD via FRED, CCRETT01CAQ661N (quarterly, 2015=100; higher = stronger CAD)
#   Link:   https://fred.stlouisfed.org/series/CCRETT01CAQ661N
#   Use:    log difference
# US tariff on Canadian goods (T^US)
#   Source: USITC DataWeb, US imports for consumption from Canada, HTS items, all commodities, monthly 1997-01 onward: Calculated Duties and Customs Value. Saved as USTarrifs.xlsx
#   Link:   https://dataweb.usitc.gov
#   Use:    100 x duties / customs value, months summed to quarters (00_tarrif_us.R)
# FORECAST INPUTS (Step 9)
#   Source: US GDP Q3: Atlanta Fed GDPNow 3.6% (Oct 8, 2026); US GDP Q4: Philadelphia Fed SPF Q3 2026 median 2.3%; REER Q3: FRED CCRETT01CAM661N monthly, Jul-Sep average; tariff scenarios explained in Step 9
#   Link:   https://www.atlantafed.org/cqer/research/gdpnow | https://www.philadelphiafed.org/surveys-and-data/real-time-data-research/spf-q3-2026
# ------------------------------------------------------------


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

# Save StatCan downloads to disk so reruns don't depend on StatCan's server.
# Delete the cansim_cache folder to force fresh data.
dir.create("cansim_cache", showWarnings = FALSE)
options(cansim.cache_path = "cansim_cache")

# Course instruction: quarterly data from 1995 Q1 to 2026 Q2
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
# 1.6 US effective tariff rate on Canadian goods (%)
#     100 x Calculated Duties / Customs Value, US imports for
#     consumption from Canada (USITC DataWeb, monthly summed to
#     quarterly). Built by 00_tarrif_us.R from USTarrifs.xlsx,
#     both of which must be in the working directory.
# ------------------------------------------------------------

source("00_tarrif_us.R")
tariff_us <- build_tariff_us(start_q = start_q, end_q = end_q)

cat("\n===== T^US, last 8 quarters =====\n")
print(tail(tariff_us, 8))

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

# Spikes: 2018 Q2 to 2019 Q2 (US steel and aluminum tariffs), 2025 onward
p_tariff <- base_plot(
  eq1a_raw, tariff_us,
  "US Effective Tariff Rate on Canadian Goods",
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

    # Log change in the tariff-inclusive price factor, ln(1 + T/100), for
    # Model 4. Approximately the tariff change in percentage points / 100,
    # but in log-difference units like the other regressors. ln(T) itself is
    # not used: T is near 0.1% before 2025, so tiny wobbles become huge
    # percentage changes and the 2025 jump would be scaled arbitrarily.
    d_tariff = log(1 + tariff_us / 100) - dplyr::lag(log(1 + tariff_us / 100)),

    # COVID impulse dummies: collapse in 2020 Q2, rebound in 2020 Q3
    !!!covid_dummy_exprs,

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
# The tariff enters in levels as in the slides. It is tested too, but
# read its result with care: it is near zero for most of the sample
# and then jumps in 2025, which an ADF test can mistake for a unit root.
# ============================================================

adf_p <- function(x) {
  suppressWarnings(adf.test(na.omit(x))$p.value)
}

adf_table <- tibble(
  variable     = c("ln_x", "ln_y", "ln_q", "tariff_us"),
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
  as.formula(paste("dln_x ~ dln_y + dln_q_lag1 + tariff_us + dln_x_lag1 +", covid_terms)),
  data = eq1a
)

run_diagnostics(m_covid, "Model 2: Equation 1A + COVID dummies")

# ------------------------------------------------------------
# Model 4 (robustness check): Model 2 with the LOG CHANGE in the tariff, ln(1 + T/100)
# instead of its level. With the level, a tariff that stays at 3% lowers
# export growth every quarter it is in place, so exports fall forever.
# With the change, a tariff increase lowers growth in the quarter it
# happens: a one-time drop in the LEVEL of exports, which matches the
# 2025 Q2 collapse followed by roughly flat exports.
# (Numbered 4 to match Equation 1B, where Model 3 is already taken.)
# ------------------------------------------------------------

m_dtariff <- lm(
  as.formula(paste("dln_x ~ dln_y + dln_q_lag1 + d_tariff + dln_x_lag1 +", covid_terms)),
  data = eq1a
)

run_diagnostics(m_dtariff, "Model 4: Equation 1A + COVID dummies, LOG CHANGE in tariff")

cat("\nModel 2 (tariff level) vs Model 4 (tariff change): adjusted R-squared",
    round(summary(m_covid)$adj.r.squared, 4), "vs",
    round(summary(m_dtariff)$adj.r.squared, 4),
    "| AIC", round(AIC(m_covid), 1), "vs", round(AIC(m_dtariff), 1),
    "(higher adj. R-squared and lower AIC = better fit)\n")

# ============================================================
# STRUCTURAL BREAK TESTS (course slides)
# Interact the break dummy with the explanatory variables and
# F-test the added terms jointly. p < 0.05 = evidence of a break.
# The tariff is not interacted: it barely moves inside the COVID
# window (about 0.1%), so that interaction is close to collinear with
# the dummy. It is kept out of the GFC test too, so both tests
# have the same form.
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

# Model used for interpretation and forecasting: Model 4.
# Why Model 4 (tariff LOG CHANGE) and not the course specification (tariff LEVEL):
#  1. The ADF test finds the tariff level non-stationary (p = 0.98); the
#     course rule is to use stationary data, and the change is stationary.
#  2. It fits better (higher adjusted R-squared, lower AIC; see the
#     comparison line printed after Model 4).
#  3. It passes every diagnostic, so plain OLS standard errors are valid.
#  4. It matches the data: a tariff increase causes a one-time drop in
#     the level of exports (2025 Q2), not lower growth every quarter.
# The course-specification model is still estimated, reported and
# forecast below for comparison.
m_final <- m_dtariff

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
  tibble(model = "2: + COVID",     term = names(coef(m_covid)), estimate = coef(m_covid)),
  tibble(model = "4: d_tariff",    term = names(coef(m_dtariff)), estimate = coef(m_dtariff))
) %>%
  mutate(estimate = round(estimate, 4)) %>%
  pivot_wider(names_from = model, values_from = estimate)

cat("\n===== Coefficient comparison =====\n")
print(coef_table, n = Inf)

cat("\nObservations used: Model 1 =", nobs(m_base),
    "| Model 2 =", nobs(m_covid), "| Model 4 =", nobs(m_dtariff), "\n")

# ============================================================
# STEP 9: FORECAST 2026 Q3 TO 2027 Q2
#
# Q3: dln X_Q3 = a0 + a1 dln Y_Q3 - a2 dln q_Q2 - a3 T_Q3 + a4 dln X_Q2
#     dln q_Q2 and dln X_Q2 are observed; dln Y_Q3 is an estimate;
#     T_Q3 is the tariff currently in place.
# Q4: uses dln q_Q3 (Q3 has ended), the Q3 forecast of dln X, and
#     three tariff scenarios: lower, same as today, higher.
# 2027 Q1: each scenario's tariff stays at its Q4 level (change = 0), so
#     Q1 shows how exports grow once the tariff shock has passed.
#
# Fill in the inputs below. The forecast is skipped until they are set.
# ============================================================

# US GDP growth forecasts are usually published as ANNUALIZED %
# (e.g. "2.0%"). This converts them to a quarterly log change.
annualized_to_qlog <- function(g_annualized_pct) {
  log(1 + g_annualized_pct / 100) / 4
}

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

# --- INPUTS --------------------------------------------------
# US real GDP growth, % annualized (published forecasts, as the slides ask)
# Q3: Atlanta Fed GDPNow, 3.6% (October 8, 2026). The BEA advance estimate
#     comes out late October; swap it in when available.
# Q4: Philadelphia Fed Survey of Professional Forecasters, Q3 2026 survey
#     (August 14, 2026), median 2.3%.
us_gdp_growth_q3_annualized <- 3.6
us_gdp_growth_q4_annualized <- 2.3
# 2027 Q1: Philadelphia Fed SPF, same Q3 2026 survey (Aug 14, 2026), median 2.1%.
#   https://www.philadelphiafed.org/surveys-and-data/real-time-data-research/spf-q3-2026
us_gdp_growth_q1_2027_annualized <- 2.1
# 2027 Q2: same SPF survey, median 2.1%.
us_gdp_growth_q2_2027_annualized <- 2.1
# 2027 Q1 exchange rate: the REER is held at its Q3 value after Q3 (random
#   walk, as in Equation 4), so the lagged REER change used in Q1 is 0.

# Q4 tariff scenarios (team assumptions; the slides ask for lower/same/higher)
# Higher: the US Section 338 tariff of 50% on about C$27.6B of Canadian goods
#   (from August 22, 2026) applies for a full quarter. 0.5 x 27.6 / ~566
#   (last four quarters of exports to the US, C$B) = about +2.4 points on
#   top of the current 3.0%. Upper bound: some goods may be exempt.
# Lower: a deal that removes the Section 338 tariff and eases others.
tariff_q4_lower  <- 2.0
tariff_q4_higher <- 5.4

# Real effective exchange rate for 2026 Q3: Q3 has ended, so use the actual
# value. The quarterly FRED series lags, so average the monthly series
# (CCRETT01CAM661N) over the Q3 months available. Check: the Q2 average of
# the monthly series equals the quarterly Q2 value (94.00).
q_real_q3_2026 <- tryCatch({
  m <- getSymbols("CCRETT01CAM661N", src = "FRED", auto.assign = FALSE)
  q3 <- m[format(index(m), "%Y-%m") %in% c("2026-07", "2026-08", "2026-09")]
  cat("\nREER months used for 2026 Q3:", format(index(q3), "%Y-%m"),
      "| average =", round(mean(as.numeric(q3)), 2), "\n")
  if (length(q3) == 0) NA else mean(as.numeric(q3))
}, error = function(e) NA)

# Q3 tariff: filled automatically from the partial 2026 Q3 DataWeb data
# (July and August). Overwrite with a number if you want to set it by hand.
tariff_partial <- attr(tariff_us, "partial")
tariff_q3_2026 <- if (!is.null(tariff_partial) &&
                      any(tariff_partial$quarter == as.yearqtr("2026 Q3"))) {
  tariff_partial$tariff_us[tariff_partial$quarter == as.yearqtr("2026 Q3")]
} else {
  NA
}
cat("\nT^US used for 2026 Q3 (and the 'same' Q4 scenario):", round(tariff_q3_2026, 3), "\n")
# ------------------------------------------------------------

forecast_inputs <- c(
  us_gdp_growth_q3_annualized, us_gdp_growth_q4_annualized,
  q_real_q3_2026, tariff_q3_2026, tariff_q4_lower, tariff_q4_higher
)

if (any(is.na(forecast_inputs))) {
  cat("\nForecast skipped: an input is missing. Check the INPUTS in Step 9.\n")
  print(c(gdp_q3 = us_gdp_growth_q3_annualized, gdp_q4 = us_gdp_growth_q4_annualized,
          q_real_q3 = q_real_q3_2026, tariff_q3 = tariff_q3_2026,
          tariff_lower = tariff_q4_lower, tariff_higher = tariff_q4_higher))
} else {

  last_obs <- eq1a %>% filter(quarter == as.yearqtr("2026 Q2"))

  # Passes both the tariff level and its change, so the same function
  # works for Model 2 (level) and Model 4 (change).
  predict_dlnx <- function(model, dln_y, dln_q_lag1, tariff, d_tariff, dln_x_lag1) {
    newdata <- tibble(
      dln_y = dln_y,
      dln_q_lag1 = dln_q_lag1,
      tariff_us = tariff,
      d_tariff = d_tariff,
      dln_x_lag1 = dln_x_lag1,
      !!!covid_zero
    )
    as.numeric(predict(model, newdata = newdata))
  }

  dln_q_q3 <- log(q_real_q3_2026) - last_obs$ln_q

  make_forecast <- function(model, label, save_as = NULL) {
    # 2026 Q3: tariff change = Q3 rate minus the Q2 rate
    dlnx_q3 <- predict_dlnx(
      model,
      dln_y      = annualized_to_qlog(us_gdp_growth_q3_annualized),
      dln_q_lag1 = last_obs$dln_q,
      tariff     = tariff_q3_2026,
      d_tariff   = log(1 + tariff_q3_2026 / 100) - log(1 + last_obs$tariff_us / 100),
      dln_x_lag1 = last_obs$dln_x
    )
    x_q3 <- last_obs$x_us_real * exp(dlnx_q3)

    # 2026 Q4: three tariff scenarios; change = scenario minus the Q3 rate
    out <- tibble(
      scenario  = c("Lower tariff", "Same as today", "Higher tariff"),
      tariff_q4 = c(tariff_q4_lower, tariff_q3_2026, tariff_q4_higher)
    ) %>%
      mutate(
        # (no column named dlnx_q3 here: inside mutate() it would hide the
        #  single Q3 forecast value and break the Q4 lag below)
        x_real_q3     = x_q3,
        dlnx_q4       = map_dbl(tariff_q4, ~ predict_dlnx(
          model,
          dln_y      = annualized_to_qlog(us_gdp_growth_q4_annualized),
          dln_q_lag1 = dln_q_q3,
          tariff     = .x,
          d_tariff   = log(1 + .x / 100) - log(1 + tariff_q3_2026 / 100),
          dln_x_lag1 = dlnx_q3
        )),
        x_real_q4     = x_real_q3 * exp(dlnx_q4),
        # 2027 Q1: tariff unchanged from Q4 (change = 0); lagged REER change = 0
        dlnx_q1_27    = map2_dbl(tariff_q4, dlnx_q4, ~ predict_dlnx(
          model,
          dln_y      = annualized_to_qlog(us_gdp_growth_q1_2027_annualized),
          dln_q_lag1 = 0,
          tariff     = .x,
          d_tariff   = 0,
          dln_x_lag1 = .y
        )),
        x_real_q1_27  = x_real_q4 * exp(dlnx_q1_27),
        # 2027 Q2: same assumptions, lag = the 2027 Q1 forecast
        dlnx_q2_27    = map2_dbl(tariff_q4, dlnx_q1_27, ~ predict_dlnx(
          model,
          dln_y      = annualized_to_qlog(us_gdp_growth_q2_2027_annualized),
          dln_q_lag1 = 0,
          tariff     = .x,
          d_tariff   = 0,
          dln_x_lag1 = .y
        )),
        x_real_q2_27  = x_real_q1_27 * exp(dlnx_q2_27),
        growth_q3_pct = round(100 * dlnx_q3, 2),
        growth_q4_pct = round(100 * dlnx_q4, 2),
        growth_q1_27_pct = round(100 * dlnx_q1_27, 2),
        growth_q2_27_pct = round(100 * dlnx_q2_27, 2)
      )
    if (!is.null(save_as))
      save_forecast(dlnx_q3, x_q3, out$dlnx_q4, out$x_real_q4,
                    out$dlnx_q1_27, out$x_real_q1_27, out$dlnx_q2_27, out$x_real_q2_27, save_as)
    out <- out %>%
      select(scenario, tariff_q4, growth_q3_pct, x_real_q3, growth_q4_pct, x_real_q4,
             growth_q1_27_pct, x_real_q1_27, growth_q2_27_pct, x_real_q2_27)

    cat("\n===== Forecast:", label, "=====\n")
    cat("Real exports to the US. Growth in % per quarter; levels in millions of 2017 CAD\n")
    print(out, width = Inf)
  }

  make_forecast(m_final, "FINAL model (Model 4, tariff change)", save_as = "eq1a.csv")
  make_forecast(m_covid, "course specification for comparison (Model 2, tariff level)")
}
