# ============================================================
# ECON 4N03 - Bank of Canada Governor's Challenge
# Equation 2: Real Business Investment
#
#   dln I_t = g0 + g1 dln Y_{t-1} - g2 (r_{t-1} - r*_{t-1}) - g3 UNC_t
#
source("PresentationPlotScripts/consistent_plot_style.R")
#             - g4 T_t^US + g5 dln P_t^oil + g6 dln I_{t-1} + e_t
#
# I     = real business investment (non-residential structures,
#         machinery and equipment)
# Y     = Canadian real GDP
# r     = Canadian real interest rate = overnight rate - CPI inflation
# r*    = neutral real rate (estimated: see Step 1.5)
# UNC   = Economic Policy Uncertainty index for Canada
# T^US  = US effective tariff rate on Canadian goods (same series as 1A)
# P^oil = WTI crude oil price
#
# Same nine steps as Equations 1A and 1B.
# ============================================================

# ------------------------------------------------------------
# DATA SOURCES (every series used in this script)
# ------------------------------------------------------------
# National accounts, expenditure-based (quarterly)
#   Source: Statistics Canada table 36-10-0104-01, seasonally adjusted at annual rates
#   Link:   https://www150.statcan.gc.ca/t1/tbl1/en/tv.action?pid=3610010401
#   Use:    'Non-residential structures, machinery and equipment' and GDP, chained 2017 $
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
# WTI crude oil price (monthly, USD/barrel)
#   Source: US EIA via FRED, MCOILWTICO
#   Link:   https://fred.stlouisfed.org/series/MCOILWTICO
#   Use:    quarterly average, log difference
# US tariff on Canadian goods (T^US)
#   Source: USITC DataWeb, US imports for consumption from Canada, HTS items, all commodities, monthly 1997-01 onward: Calculated Duties and Customs Value. Saved as USTarrifs.xlsx
#   Link:   https://dataweb.usitc.gov
#   Use:    100 x duties / customs value, months summed to quarters (00_tarrif_us.R)
# FORECAST INPUTS (Step 9)
#   2026 Q3 overnight rate, EPU, oil: FRED monthly series above, average of
#     the Q3 months published; CPI: StatCan 18-10-0004 Q3 months vs 2025
#   Canadian GDP Q3: Desjardins tracking 2.0% annualized (Sept 29, 2026)
#     https://www.desjardins.com/en/savings-investment/economic-studies/canada-real-gdp-29-september-2026.html
#   Oil Q4: EIA Short-Term Energy Outlook, Oct 6, 2026, WTI 97.00
#     https://www.eia.gov/outlooks/steo/
#   EPU Q4: held at Q3 (random-walk forecast); tariff scenarios in Step 9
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
# 1.8 US effective tariff rate on Canadian goods (%), same series as 1A
#     100 x Calculated Duties / Customs Value, USITC DataWeb.
#     Built by 00_tarrif_us.R from USTarrifs.xlsx (working directory).
#     DataWeb starts in 1997, so 1995 Q1 to 1996 Q4 drop out of the
#     regressions (the trade equations already start in 1997).
# ------------------------------------------------------------

source("00_tarrif_us.R")
tariff_us <- build_tariff_us(start_q = start_q, end_q = end_q)

cat("\n===== T^US, last 8 quarters =====\n")
print(tail(tariff_us, 8))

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

    # Log change in uncertainty: the ADF test finds the EPU level is I(1),
    # so Model 3 uses its quarterly log difference (about the % change / 100)
    d_unc = log(unc) - dplyr::lag(log(unc)),

    # Lags required by Equation 2
    dln_y_lag1 = dplyr::lag(dln_y),
    r_gap_lag1 = dplyr::lag(r_gap),
    dln_i_lag1 = dplyr::lag(dln_i),

    # COVID impulse dummies: collapse in 2020 Q2, rebound in 2020 Q3
    !!!covid_dummy_exprs,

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
# The tariff also enters in levels. Read its test with care: near zero
# for most of the sample and then a jump in 2025, which an ADF test can
# mistake for a unit root.
# ============================================================

adf_p <- function(x) {
  suppressWarnings(adf.test(na.omit(x))$p.value)
}

adf_table <- tibble(
  variable     = c("ln_i", "ln_y", "ln_oil", "r_gap", "unc", "tariff_us"),
  enters_as    = c("log difference", "log difference", "log difference", "level", "level", "level"),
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
  as.formula(paste("dln_i ~ dln_y_lag1 + r_gap_lag1 + unc + tariff_us + dln_oil + dln_i_lag1 +", covid_terms)),
  data = eq2
)
run_diagnostics(m_covid, "Model 2: Equation 2 + COVID dummies")

# Model 3: as Model 2, but uncertainty enters as its LOG CHANGE (d_unc).
# The course rule is to use only stationary data, and the ADF test
# finds the EPU level non-stationary (it trends up and spikes in 2025).
# Interpretation: a rise in uncertainty this quarter lowers investment growth.
m_covid_dunc <- lm(
  as.formula(paste("dln_i ~ dln_y_lag1 + r_gap_lag1 + d_unc + tariff_us + dln_oil + dln_i_lag1 +", covid_terms)),
  data = eq2
)
run_diagnostics(m_covid_dunc, "Model 3: Equation 2 + COVID dummies, uncertainty in first differences")

# ============================================================
# STRUCTURAL BREAK TESTS (course slides)
# Tariff not interacted: it barely moves inside the COVID window
# (about 0.1%), so that interaction is close to collinear with the
# dummy. Kept out of the GFC test too, so both tests have the same form.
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

# Final model: Model 3 (COVID dummies, uncertainty in first differences).
# Why: the ADF test finds the EPU level non-stationary (I(1)), and the
# course rule is to use stationary data; Model 3 uses its change instead.
# In Model 3 every coefficient has its expected sign (in Model 2 the US
# tariff came out positive). Report Newey-West SEs (Breusch-Godfrey at
# 1 lag fails). Switch to m_covid or m_base to compare.
m_final <- m_covid_dunc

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
# STEP 9: FORECAST 2026 Q3 TO 2027 Q2
#
# Q3: dln I_Q3 = g0 + g1 dln Y_Q2 - g2 gap_Q2 - g3 UNC_Q3 - g4 T_Q3
#                + g5 dln Poil_Q3 + g6 dln I_Q2
#     dln Y_Q2, gap_Q2 and dln I_Q2 are observed.
# Q4: needs dln Y_Q3 and gap_Q3 (Q3 has ended), the Q3 forecast of
#     dln I, and three US tariff scenarios.
# 2027 Q1: needs dln Y_Q4 and gap_Q4; each scenario's tariff stays at its
#     Q4 level, and uncertainty stays at its Q3 value.
# r* is held at its last estimated value.
# Fill in the inputs below; the forecast is skipped until they are set.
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
#    Cross-check: the Bank of Canada held its policy rate at 2.25% on
#    Sept 2, 2026 https://www.bankofcanada.ca/2026/09/fad-press-release-2026-09-02/
overnight_rate_q3 <- fred_q3_average("IRSTCI01CAM156N")

# 2) CPI inflation, Q3 year-over-year (%)
#    Source: Statistics Canada table 18-10-0004-01 (same data as estimation),
#    average CPI of the Q3 2026 months published vs the same months of 2025
#    https://www150.statcan.gc.ca/t1/tbl1/en/tv.action?pid=1810000401
cpi_monthly <- cpi_raw %>%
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

# 4) WTI oil price, Q3 average (USD per barrel)
#    Source: US EIA via FRED, MCOILWTICO
#    https://fred.stlouisfed.org/series/MCOILWTICO
oil_price_q3 <- fred_q3_average("MCOILWTICO")

# Q4 2026 is not published yet, so published forecasts are used; Q3 GDP
# uses Statistics Canada's advance estimate:

# 5) Canadian real GDP growth, 2026 Q3, % annualized: 1.2
#    Source: Statistics Canada advance estimate, released with August GDP
#    (The Daily, Friday Oct 30, 2026): about 0.3% for the quarter, about
#    1.2% annualized.
#    https://www150.statcan.gc.ca/n1/daily-quotidien/261030/dq261030a-eng.htm
#    This replaces the earlier 2.0% (Desjardins tracking, Sept 29, 2026,
#    close to the Bank of Canada's October MPR assumption of 2%).
#    Replace with the official Q3 national accounts (late November 2026).
cad_gdp_growth_q3_annualized <- 1.2

# 6) WTI oil price, 2026 Q4: 97.00 USD per barrel
#    Source: US EIA Short-Term Energy Outlook, October 6, 2026, Table 2
#    https://www.eia.gov/outlooks/steo/
oil_price_q4 <- 97.00

# 7) EPU, 2026 Q4: no published forecast exists. The ADF test finds the
#    EPU level is I(1) (a random walk), and the course slides note that the
#    best forecast of a random walk is its latest value, so Q4 = Q3.
epu_q4 <- epu_q3

# 8) Q4 US tariff scenarios: same team assumptions as Equation 1A
#    Higher 5.4: the US Section 338 tariff (50% on about C$27.6B of Canadian
#      goods, from Aug 22, 2026) for a full quarter adds about 2.4 points.
#      https://www.dorsey.com/newsresources/publications/client-alerts/2026/8/us-canada-tariffs
#    Lower 2.0: a deal removes that tariff and eases others.
tariff_q4_lower  <- 2.0
tariff_q4_higher <- 5.4

# 9) 2027 Q1 inputs
#    Canadian real GDP growth, 2026 Q4 (enters Q1 lagged): 1.0% annualized.
#      Source: TD Economics, Canadian Economic Outlook forecast table,
#      September 2026 (same value as Equation 4)
#      https://economics.td.com/ca-forecast-tables
#    WTI oil price, 2027 Q1: 90.90 USD per barrel.
#      Source: US EIA Short-Term Energy Outlook, October 6, 2026, Table 2
#      https://www.eia.gov/outlooks/steo/
#    Real rate gap, 2026 Q4 (enters Q1 lagged): overnight rate held at
#      2.25% (our recommendation, conditional forecast) minus Q4 CPI
#      inflation from Equation 6 by scenario; r* held at its last estimate.
#    EPU: held at Q3 (random walk), so its Q1 log change is 0.
cad_gdp_growth_q4_annualized <- 1.0
oil_price_q1_2027 <- 90.90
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
#    2027 Q2 inputs: Canadian GDP 2027 Q1 (enters Q2 lagged) 1.5% annualized,
#      TD Economics forecast table (September 2026); WTI 2027 Q2 US$83.00,
#      EIA STEO (Oct 6, 2026), Table 2.
cad_gdp_growth_q1_2027_annualized <- 1.5
oil_price_q2_2027 <- 83.00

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
  cad_gdp_growth_q3_annualized, overnight_rate_q3, cpi_inflation_q3,
  epu_q3, epu_q4, oil_price_q3, oil_price_q4,
  tariff_q3_2026, tariff_q4_lower, tariff_q4_higher
)

if (any(is.na(forecast_inputs))) {
  cat("\nForecast skipped: an input is missing. Check the INPUTS in Step 9.\n")
  print(c(gdp_q3 = cad_gdp_growth_q3_annualized, overnight_q3 = overnight_rate_q3,
          cpi_q3 = cpi_inflation_q3, epu_q3 = epu_q3, epu_q4 = epu_q4,
          oil_q3 = oil_price_q3, oil_q4 = oil_price_q4, tariff_q3 = tariff_q3_2026,
          tariff_lower = tariff_q4_lower, tariff_higher = tariff_q4_higher))
} else {

  last_obs <- eq2 %>% filter(quarter == as.yearqtr("2026 Q2"))

  # Both the level (unc, used by Models 1 and 2) and the change in
  # uncertainty (d_unc, used by Model 3) are passed, so this works for
  # whichever model is m_final.
  predict_dlni <- function(dln_y_lag1, r_gap_lag1, unc, d_unc, tariff, dln_oil, dln_i_lag1) {
    newdata <- tibble(
      dln_y_lag1 = dln_y_lag1, r_gap_lag1 = r_gap_lag1, unc = unc, d_unc = d_unc,
      tariff_us = tariff, dln_oil = dln_oil, dln_i_lag1 = dln_i_lag1,
      !!!covid_zero
    )
    as.numeric(predict(m_final, newdata = newdata))
  }

  # 2026 Q3
  dlni_q3 <- predict_dlni(
    dln_y_lag1 = last_obs$dln_y,
    r_gap_lag1 = last_obs$r_gap,
    unc        = epu_q3 / 100,
    d_unc      = log(epu_q3 / 100) - log(last_obs$unc),   # Q3 vs Q2, log change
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
        d_unc      = log(epu_q4 / epu_q3),   # 0: Q4 held at Q3 (random walk)
        tariff     = .x,
        dln_oil    = log(oil_price_q4) - log(oil_price_q3),
        dln_i_lag1 = dlni_q3
      )),
      growth_q4_pct = round(100 * dlni_q4, 2),
      i_real_q4     = i_real_q3 * exp(dlni_q4),
      # 2027 Q1: lagged real rate gap = Q4 (2.25% minus Q4 CPI inflation, by
      # scenario); tariff unchanged from Q4; EPU unchanged (change = 0)
      r_gap_q4      = (overnight_rate_q4 - cpi_q4_by_scenario) - last_obs$r_star,
      dlni_q1_27    = pmap_dbl(list(tariff_q4, r_gap_q4, dlni_q4), function(t, g, lag)
        predict_dlni(
          dln_y_lag1 = log(1 + cad_gdp_growth_q4_annualized / 100) / 4,
          r_gap_lag1 = g,
          unc        = epu_q4 / 100,
          d_unc      = 0,
          tariff     = t,
          dln_oil    = log(oil_price_q1_2027) - log(oil_price_q4),
          dln_i_lag1 = lag
        )),
      growth_q1_27_pct = round(100 * dlni_q1_27, 2),
      i_real_q1_27  = i_real_q4 * exp(dlni_q1_27),
      # 2027 Q2: lagged real rate gap = 2027 Q1 (2.50% minus Q1 inflation)
      r_gap_q1_27   = (overnight_rate_q1_2027 - cpi_q1_2027_by_scenario) - last_obs$r_star,
      dlni_q2_27    = pmap_dbl(list(tariff_q4, r_gap_q1_27, dlni_q1_27), function(t, g, lag)
        predict_dlni(
          dln_y_lag1 = log(1 + cad_gdp_growth_q1_2027_annualized / 100) / 4,
          r_gap_lag1 = g,
          unc        = epu_q4 / 100,
          d_unc      = 0,
          tariff     = t,
          dln_oil    = log(oil_price_q2_2027) - log(oil_price_q1_2027),
          dln_i_lag1 = lag
        )),
      growth_q2_27_pct = round(100 * dlni_q2_27, 2),
      i_real_q2_27  = i_real_q1_27 * exp(dlni_q2_27)
    )
  save_forecast(dlni_q3, i_q3, forecast_table$dlni_q4, forecast_table$i_real_q4,
                forecast_table$dlni_q1_27, forecast_table$i_real_q1_27,
                forecast_table$dlni_q2_27, forecast_table$i_real_q2_27, "eq2.csv")

  # For the 3-year projection (09_projection_2029.R): the final model and the
  # 2027 Q2 values the projection starts from. Canadian GDP growth in 2027 Q2
  # (enters 2027 Q3 lagged): 1.7% annualized, TD Economics forecast table
  # (September 2026), https://economics.td.com/ca-forecast-tables
  saveRDS(list(model      = m_final,
               covid_zero = covid_zero,
               r_star     = last_obs$r_star,
               unc        = epu_q4 / 100,
               tariff     = setNames(forecast_table$tariff_q4, c("lower", "same", "higher")),
               dln_i_last = setNames(forecast_table$dlni_q2_27, c("lower", "same", "higher")),
               dln_y_last = log(1 + 1.7 / 100) / 4,
               dln_y_mean = mean(eq2$dln_y, na.rm = TRUE)),
          file.path("forecasts", "eq2_model.rds"))
  forecast_table <- forecast_table %>%
    select(scenario, tariff_q4, growth_q3_pct, i_real_q3, growth_q4_pct, i_real_q4,
           growth_q1_27_pct, i_real_q1_27, growth_q2_27_pct, i_real_q2_27)

  cat("\n===== Forecast: real business investment, 2026 Q3 to 2027 Q2 =====\n")
  cat("Growth in % per quarter; levels in millions of chained 2017 CAD (annual rate)\n")
  print(forecast_table, width = Inf)
}
