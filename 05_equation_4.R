# ============================================================
# ECON 4N03 - Bank of Canada Governor's Challenge
# Equations 4A and 4B: Canadian Imports
#
# 4A: dln M_t^US  = m0 + m1 dln Y_t + m2 dln q_t - m3 T_t^CAN + m4 dln M_{t-1}^US  + e_t
#
source("PresentationPlotScripts/consistent_plot_style.R")
# 4B: dln M_t^ALT = z0 + z1 dln Y_t + z2 dln q_t + z3 T_t^CAN + z4 dln M_{t-1}^ALT + e_t
#
# M^US   = real merchandise imports from the US
# M^ALT  = real merchandise imports from all other countries
# Y      = Canadian real GDP
# q      = real effective exchange rate (higher = stronger CAD).
#          Enters CONTEMPORANEOUSLY here (unlike exports, which use q_{t-1}).
#          Expected sign +: a stronger dollar makes imports cheaper.
# T^CAN  = Canada's tariff on imports from the US (counter-tariffs).
#          4A: expected - (tariffs make US goods dearer)
#          4B: expected + (buyers switch to other suppliers)
#          Effective rate from customs duties (00_tariff_can.R, Step 1.5).
#
# Same nine steps as Equations 1A to 3.
# ============================================================

# ------------------------------------------------------------
# DATA SOURCES (every series used in this script)
# ------------------------------------------------------------
# Merchandise trade by partner (quarterly)
#   Source: Statistics Canada table 12-10-0127-01, balance of payments basis, seasonally adjusted
#   Link:   https://www150.statcan.gc.ca/t1/tbl1/en/tv.action?pid=1210012701
#   Use:    imports from the United States and from all other countries
# National accounts, expenditure-based (quarterly)
#   Source: Statistics Canada table 36-10-0104-01, seasonally adjusted at annual rates
#   Link:   https://www150.statcan.gc.ca/t1/tbl1/en/tv.action?pid=3610010401
#   Use:    'Imports of goods' (implicit import deflator) and GDP, chained 2017 $
# Real effective exchange rate, Canada
#   Source: OECD via FRED, CCRETT01CAQ661N (quarterly, 2015=100; higher = stronger CAD)
#   Link:   https://fred.stlouisfed.org/series/CCRETT01CAQ661N
#   Use:    log difference
# Canadian tariff on US goods (T^CAN)
#   Source: Finance Canada, The Fiscal Monitor, Table 2, 'Customs import duties', monthly, $ millions. Saved as CANCustomsDuties.xlsx (issue link on every row)
#   Link:   https://www.canada.ca/en/department-finance/services/publications/fiscal-monitor.html
#   Use:    duties above the pre-March-2025 share of imports / imports from US, quarterly; 0 before 2025 (00_tariff_can.R)
# Monthly imports, all countries and United States (for T^CAN)
#   Source: Statistics Canada table 12-10-0011-01, customs basis, unadjusted
#   Link:   https://www150.statcan.gc.ca/t1/tbl1/en/tv.action?pid=1210001101
#   Use:    denominator of T^CAN (00_tariff_can.R)
# FORECAST INPUTS (Step 9)
#   Canadian GDP Q3: Desjardins tracking 2.0% annualized (Sept 29, 2026);
#     Q4: TD Economics forecast tables, Sept 2026, 1.0% annualized
#     https://www.desjardins.com/en/savings-investment/economic-studies/canada-real-gdp-29-september-2026.html
#     https://economics.td.com/ca-forecast-tables
#   REER Q3: FRED CCRETT01CAM661N monthly, Q3 months published; Q4 = Q3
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
# 1.1 Nominal merchandise imports by partner (StatCan 12-10-0127)
#     Same table as Equations 1A and 1B (starts 1997 Q1)
# ------------------------------------------------------------

trade_raw <- get_cansim("12-10-0127-01") %>%
  clean_names() %>%
  mutate(
    trade   = as.character(trade),
    partner = as.character(principal_trading_partners)
  )

import_label <- "Import"
check_label(import_label, unique(trade_raw$trade), "import")

imports_by_partner <- trade_raw %>%
  filter(
    basis == "Balance of payments",
    seasonal_adjustment == "Seasonally adjusted",
    trade == import_label,
    partner %in% c("All countries", "United States")
  ) %>%
  transmute(quarter = to_quarter(ref_date), partner, value) %>%
  pivot_wider(names_from = partner, values_from = value) %>%
  transmute(
    quarter,
    m_us_nominal  = `United States`,
    m_alt_nominal = `All countries` - `United States`
  ) %>%
  filter(quarter >= start_q, quarter <= end_q)

print(imports_by_partner %>% count(quarter) %>% filter(n > 1))
print(range(imports_by_partner$quarter))

# ------------------------------------------------------------
# 1.2 Import price deflator and real GDP (StatCan 36-10-0104)
#     Import deflator = 100 * imports of goods, current / chained (2017)
# ------------------------------------------------------------

gdp_raw <- get_cansim("36-10-0104-01") %>%
  clean_names() %>%
  mutate(estimates = as.character(estimates))

imports_goods_label <- "Imports of goods"
gdp_label           <- "Gross domestic product at market prices"
check_label(imports_goods_label, unique(gdp_raw$estimates), "import")
check_label(gdp_label,           unique(gdp_raw$estimates), "domestic product")

na_series <- gdp_raw %>%
  filter(
    estimates %in% c(imports_goods_label, gdp_label),
    seasonal_adjustment == "Seasonally adjusted at annual rates",
    prices %in% c("Current prices", "Chained (2017) dollars")
  ) %>%
  transmute(
    quarter = to_quarter(ref_date),
    key = paste(if_else(estimates == gdp_label, "gdp", "imp"),
                if_else(prices == "Current prices", "current", "chained")),
    value
  ) %>%
  pivot_wider(names_from = key, values_from = value) %>%
  transmute(
    quarter,
    import_deflator = 100 * `imp current` / `imp chained`,
    y_real          = `gdp chained`
  ) %>%
  filter(quarter >= start_q, quarter <= end_q)

# ------------------------------------------------------------
# 1.3 Real imports
# ------------------------------------------------------------

imports <- imports_by_partner %>%
  left_join(na_series, by = "quarter") %>%
  mutate(
    m_us_real  = m_us_nominal  / (import_deflator / 100),
    m_alt_real = m_alt_nominal / (import_deflator / 100)
  )

# ------------------------------------------------------------
# 1.4 Real effective exchange rate (FRED CCRETT01CAQ661N), same as 1A
# ------------------------------------------------------------

getSymbols("CCRETT01CAQ661N", src = "FRED", auto.assign = TRUE)

q_real <- tibble(
  date = index(CCRETT01CAQ661N),
  q_real = as.numeric(CCRETT01CAQ661N)
) %>%
  transmute(quarter = as.yearqtr(date), q_real) %>%
  filter(quarter >= start_q, quarter <= end_q)

# ------------------------------------------------------------
# 1.5 Canadian effective tariff on imports from the US (%), T^CAN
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
# 1.6 Combine
# ------------------------------------------------------------

eq4_raw <- imports %>%
  left_join(q_real, by = "quarter") %>%
  left_join(tariff_can, by = "quarter") %>%
  arrange(quarter)

glimpse(eq4_raw)
print(tail(eq4_raw, 10))
print(colSums(is.na(eq4_raw)))
print(range(eq4_raw$quarter))

# ============================================================
# STEP 2: PLOT THE DATA
# ============================================================

sample_label <- paste(range(eq4_raw$quarter), collapse = " to ")

shock_lines <- list(
  geom_vline(xintercept = as.numeric(as.yearqtr("2008 Q4")), linetype = "dashed"),
  geom_vline(xintercept = as.numeric(as.yearqtr("2020 Q1")), linetype = "dashed"),
  geom_vline(xintercept = as.numeric(as.yearqtr("2025 Q1")), linetype = "dashed")
)

p_imports <- eq4_raw %>%
  select(quarter, `From the US` = m_us_real, `From other countries` = m_alt_real) %>%
  pivot_longer(-quarter, names_to = "series", values_to = "value") %>%
  ggplot(aes(x = quarter, y = value, linetype = series)) +
  geom_line(linewidth = 0.7) +
  shock_lines +
  scale_x_yearqtr(format = "%Y") +
  labs(title = "Real Canadian Merchandise Imports by Source",
       subtitle = sample_label, x = "Quarter", y = "Millions of 2017 CAD",
       linetype = NULL,
       caption = "Dashed lines: 2008 Q4 (financial crisis), 2020 Q1 (COVID-19), 2025 Q1 (tariffs)") +
  theme_minimal() +
  theme(legend.position = "bottom")
print(p_imports)

p_us_share <- eq4_raw %>%
  mutate(us_share = 100 * m_us_nominal / (m_us_nominal + m_alt_nominal)) %>%
  ggplot(aes(x = quarter, y = us_share)) +
  geom_line(linewidth = 0.7) +
  scale_x_yearqtr(format = "%Y") +
  labs(title = "US Share of Canadian Merchandise Imports",
       subtitle = sample_label, x = "Quarter", y = "% of total imports") +
  theme_minimal()
print(p_us_share)

dir.create("plots", showWarnings = FALSE)
ggsave("plots/4_2A_imports.png",  p_imports,  width = 8, height = 5, dpi = 300)
ggsave("plots/4_2B_us_share.png", p_us_share, width = 8, height = 5, dpi = 300)

# ============================================================
# STEPS 4 AND 5: TRANSFORM AND CONSTRUCT LAGS
# ============================================================

eq4 <- eq4_raw %>%
  arrange(quarter) %>%
  mutate(
    ln_m_us  = log(m_us_real),
    ln_m_alt = log(m_alt_real),
    ln_y     = log(y_real),
    ln_q     = log(q_real),

    dln_m_us  = ln_m_us  - dplyr::lag(ln_m_us),
    dln_m_alt = ln_m_alt - dplyr::lag(ln_m_alt),
    dln_y     = ln_y     - dplyr::lag(ln_y),
    dln_q     = ln_q     - dplyr::lag(ln_q),

    dln_m_us_lag1  = dplyr::lag(dln_m_us),
    dln_m_alt_lag1 = dplyr::lag(dln_m_alt),

    !!!covid_dummy_exprs,

    D_gfc   = as.numeric(quarter >= as.yearqtr("2009 Q1")),
    D_covid = as.numeric(quarter >= as.yearqtr("2020 Q1") &
                         quarter <= as.yearqtr("2021 Q4"))
  )

p_growth <- eq4 %>%
  transmute(
    quarter,
    `dln real imports from US`     = dln_m_us,
    `dln real imports from others` = dln_m_alt,
    `dln real GDP`                 = dln_y,
    `dln real exchange rate`       = dln_q
  ) %>%
  pivot_longer(-quarter, names_to = "variable", values_to = "value") %>%
  ggplot(aes(x = quarter, y = value)) +
  geom_hline(yintercept = 0, colour = "grey60") +
  geom_line(linewidth = 0.6) +
  scale_x_yearqtr(format = "%Y") +
  facet_wrap(~ variable, ncol = 1, scales = "free_y") +
  labs(title = "Equation 4 Variables in Log Differences",
       subtitle = sample_label, x = "Quarter", y = "Quarterly log change") +
  theme_minimal()
print(p_growth)
ggsave("plots/4_2C_growth.png", p_growth, width = 8, height = 9, dpi = 300)

# ============================================================
# STEP 3: TEST STATIONARITY (ADF)
# ============================================================

adf_p <- function(x) {
  suppressWarnings(adf.test(na.omit(x))$p.value)
}

adf_table <- tibble(
  variable     = c("ln_m_us", "ln_m_alt", "ln_y", "ln_q"),
  p_level      = map_dbl(variable, ~ adf_p(eq4[[.x]])),
  p_difference = map_dbl(variable, ~ adf_p(diff(na.omit(eq4[[.x]]))))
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
# ============================================================

# Include the Canadian tariff only once it has real data in the sample
tariff_in_model <- {
  t <- eq4$tariff_can[complete.cases(eq4[, c("dln_m_us", "dln_y", "dln_q", "dln_m_us_lag1")])]
  t <- t[!is.na(t)]
  length(unique(t)) > 1
}
tariff_term <- if (tariff_in_model) " + tariff_can" else ""
if (!tariff_in_model) {
  cat("\n>>> T^CAN placeholder has no variation yet: it is LEFT OUT of both equations.\n",
      ">>> Fill in Step 1.5 and rerun to include it.\n", sep = "")
}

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

# Estimate one import equation (4A or 4B): course spec, COVID dummies,
# and the two structural-break tests. Returns the fitted models.
estimate_import_equation <- function(dep, dep_lag, eq_name) {

  rhs  <- paste("dln_y + dln_q +", dep_lag)
  f    <- function(extra = "") as.formula(paste(dep, "~", rhs, extra, tariff_term))

  m_base  <- lm(f(), data = eq4)
  m_covid <- lm(f(paste("+", covid_terms)), data = eq4)

  run_diagnostics(m_base,  paste0("Model 1: Equation ", eq_name, " (course specification)"))
  run_diagnostics(m_covid, paste0("Model 2: Equation ", eq_name, " + COVID dummies"))

  m_break_gfc <- lm(as.formula(paste(dep, "~ (", rhs, ") * D_gfc", tariff_term)), data = eq4)
  m_break_covid <- lm(as.formula(paste(dep, "~ (", rhs, ") * D_covid", tariff_term)), data = eq4)

  cat("\n\n===== Equation ", eq_name, ": structural break, Great Recession (2009 Q1 onward) =====\n", sep = "")
  print(summary(m_break_gfc))
  print(anova(m_base, m_break_gfc))

  cat("\n\n===== Equation ", eq_name, ": structural break, COVID window (2020 Q1 to 2021 Q4) =====\n", sep = "")
  print(summary(m_break_covid))
  print(anova(m_base, m_break_covid))

  coef_table <- bind_rows(
    tibble(model = "1: course spec", term = names(coef(m_base)),  estimate = coef(m_base)),
    tibble(model = "2: + COVID",     term = names(coef(m_covid)), estimate = coef(m_covid))
  ) %>%
    mutate(estimate = round(estimate, 4)) %>%
    pivot_wider(names_from = model, values_from = estimate)

  cat("\n===== Equation ", eq_name, ": coefficient comparison =====\n", sep = "")
  print(coef_table, n = Inf)
  cat("Observations used:", nobs(m_base), "\n")

  list(base = m_base, covid = m_covid)
}

cat("\n\n############################################################\n")
cat("# EQUATION 4A: IMPORTS FROM THE US\n")
cat("# Expected signs: dln_y (+), dln_q (+), tariff_can (-), lag (0 to 1)\n")
cat("############################################################\n")
models_4a <- estimate_import_equation("dln_m_us", "dln_m_us_lag1", "4A")

cat("\n\n############################################################\n")
cat("# EQUATION 4B: IMPORTS FROM OTHER COUNTRIES\n")
cat("# Expected signs: dln_y (+), dln_q (+), tariff_can (+), lag (0 to 1)\n")
cat("############################################################\n")
models_4b <- estimate_import_equation("dln_m_alt", "dln_m_alt_lag1", "4B")

# Final models: Model 2 (course specification + COVID impulse dummies)
# for both, consistent with Equations 1A, 2 and 3. With the real T^CAN
# series (Oct 13, 2026 run):
# 4A: Model 2 passes every diagnostic (report OLS SEs); the T^CAN effect is
#     negative as expected (-0.017, p = 0.025); adjusted R-squared 0.798
#     vs 0.792 for Model 1. No significant breaks.
# 4B: serial correlation in both models, so report Newey-West SEs. With
#     the COVID dummies the T^CAN effect is positive as expected and
#     significant (+0.017, NW p = 0.033; p = 0.09 without them); adjusted
#     R-squared 0.274 vs 0.255. No significant breaks at 5%.
# Switch to models_4a$base / models_4b$base to compare.
m_final_4a <- models_4a$covid
m_final_4b <- models_4b$covid

# ------------------------------------------------------------
# Residuals of the final models
# ------------------------------------------------------------

resid_plot <- function(model, title, file) {
  df <- tibble(
    quarter  = eq4$quarter[as.integer(names(residuals(model)))],
    residual = residuals(model)
  )
  p <- ggplot(df, aes(x = quarter, y = residual)) +
    geom_hline(yintercept = 0, colour = "grey60") +
    geom_line(linewidth = 0.6) +
    geom_point(size = 0.8) +
    scale_x_yearqtr(format = "%Y") +
    labs(title = title, x = "Quarter", y = "Residual") +
    theme_minimal()
  print(p)
  ggsave(file, p, width = 8, height = 5, dpi = 300)
  acf(df$residual, main = paste("ACF:", title))
}

resid_plot(m_final_4a, "Equation 4A Residuals (final model)", "plots/4_3A_residuals_4A.png")
resid_plot(m_final_4b, "Equation 4B Residuals (final model)", "plots/4_3B_residuals_4B.png")

# ============================================================
# STEP 9: FORECAST 2026 Q3 TO 2027 Q2
#
# 4A: dln M_US_Q3 = m0 + m1 dln Y_Q3 + m2 dln q_Q3 - m3 Tcan_Q3 + m4 dln M_US_Q2
# 4B: same form for imports from other countries.
# Q4 uses the Q3 forecast as the lag and three Canadian tariff
# scenarios (only once T^CAN is in the model).
# 2027 Q1 uses the Q4 forecast as the lag; each scenario's T^CAN stays at
# its Q4 level and the REER stays at its Q3 value.
# Note: q enters in the SAME quarter, so Q3 and Q4 exchange-rate
# levels are both inputs.
# ============================================================

# --- INPUTS ------------------------------------------------
cat("\n===== 2026 Q3 and Q4 forecast inputs =====\n")

# 1) Canadian real GDP growth, % annualized
#    Q3: 2.0. Source: Desjardins Economic Studies tracking (Sept 29, 2026),
#      built on Statistics Canada's July GDP (0.0%) and August advance
#      estimate (+0.2%). Same value as Equation 2.
#      https://www.desjardins.com/en/savings-investment/economic-studies/canada-real-gdp-29-september-2026.html
#      https://www150.statcan.gc.ca/n1/daily-quotidien/260929/dq260929a-eng.htm
#    Q4: 1.0. Source: TD Economics, Canadian Economic Outlook forecast table,
#      September 2026, real GDP q/q annualized
#      https://economics.td.com/ca-forecast-tables
#    Replace Q3 with Statistics Canada's estimate when it is released.
cad_gdp_growth_q3_annualized <- 2.0
cad_gdp_growth_q4_annualized <- 1.0
#    2027 Q1: 1.5. Source: same TD Economics forecast table (September 2026).
cad_gdp_growth_q1_2027_annualized <- 1.5
#    2027 Q2: 1.7, same TD table.
cad_gdp_growth_q2_2027_annualized <- 1.7

# 2) Real effective exchange rate (enters in the SAME quarter here)
#    Q3: Q3 has ended, so use actual data. Source: OECD via FRED,
#      CCRETT01CAM661N (monthly version of the series used in estimation),
#      averaged over the Q3 months published.
#      https://fred.stlouisfed.org/series/CCRETT01CAM661N
#    Q4: no published forecast of this index exists. The ADF test finds it
#      is I(1) (a random walk), and the course slides note the best forecast
#      of a random walk is its latest value, so Q4 = Q3 (dln q = 0 in Q4).
q_real_q3_2026 <- tryCatch({
  m <- getSymbols("CCRETT01CAM661N", src = "FRED", auto.assign = FALSE)
  q3 <- m[format(index(m), "%Y-%m") %in% c("2026-07", "2026-08", "2026-09")]
  cat("  REER months used for 2026 Q3:", format(index(q3), "%Y-%m"),
      "| average =", round(mean(as.numeric(q3)), 2), "\n")
  if (length(q3) == 0) NA else mean(as.numeric(q3))
}, error = function(e) NA)
q_real_q4_2026 <- q_real_q3_2026

# 3) Canadian tariff on US goods (T^CAN): same scenarios as Equation 3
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

needed <- c(cad_gdp_growth_q3_annualized, cad_gdp_growth_q4_annualized,
            q_real_q3_2026, q_real_q4_2026)
if (tariff_in_model) {
  needed <- c(needed, tariff_can_q3_2026, tariff_can_q4_lower, tariff_can_q4_higher)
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

forecast_imports <- function(model, level_col, dln_col, lag_col, label, save_as = NULL) {
  last_obs <- eq4 %>% filter(quarter == as.yearqtr("2026 Q2"))

  predict_dln <- function(dln_y, dln_q, tariff, lag_value) {
    newdata <- tibble(dln_y = dln_y, dln_q = dln_q, tariff_can = tariff,
                      !!!covid_zero)
    newdata[[lag_col]] <- lag_value
    as.numeric(predict(model, newdata = newdata))
  }

  dln_y_q3 <- log(1 + cad_gdp_growth_q3_annualized / 100) / 4
  dln_y_q4 <- log(1 + cad_gdp_growth_q4_annualized / 100) / 4
  dln_y_q1 <- log(1 + cad_gdp_growth_q1_2027_annualized / 100) / 4
  dln_y_q2 <- log(1 + cad_gdp_growth_q2_2027_annualized / 100) / 4
  dln_q_q3 <- log(q_real_q3_2026) - last_obs$ln_q
  dln_q_q4 <- log(q_real_q4_2026) - log(q_real_q3_2026)

  dln_q3 <- predict_dln(dln_y_q3, dln_q_q3,
                        if (tariff_in_model) tariff_can_q3_2026 else 0,
                        last_obs[[dln_col]])
  level_q3 <- last_obs[[level_col]] * exp(dln_q3)

  scenarios <- if (tariff_in_model) {
    tibble(scenario  = c("Lower tariff", "Same as today", "Higher tariff"),
           tariff_q4 = c(tariff_can_q4_lower, tariff_can_q4_same, tariff_can_q4_higher))
  } else {
    tibble(scenario = "No tariff term (T^CAN not yet in model)", tariff_q4 = 0)
  }

  out <- scenarios %>%
    mutate(
      growth_q3_pct = round(100 * dln_q3, 2),
      level_q3      = level_q3,
      dln_q4        = map_dbl(tariff_q4, ~ predict_dln(dln_y_q4, dln_q_q4, .x, dln_q3)),
      growth_q4_pct = round(100 * dln_q4, 2),
      level_q4      = level_q3 * exp(dln_q4),
      # 2027 Q1: T^CAN unchanged from Q4; REER unchanged (dln q = 0)
      dln_q1_27     = map2_dbl(tariff_q4, dln_q4, ~ predict_dln(dln_y_q1, 0, .x, .y)),
      growth_q1_27_pct = round(100 * dln_q1_27, 2),
      level_q1_27   = level_q4 * exp(dln_q1_27),
      # 2027 Q2: same assumptions; lag = the 2027 Q1 forecast
      dln_q2_27     = map2_dbl(tariff_q4, dln_q1_27, ~ predict_dln(dln_y_q2, 0, .x, .y)),
      growth_q2_27_pct = round(100 * dln_q2_27, 2),
      level_q2_27   = level_q1_27 * exp(dln_q2_27)
    )
  if (!is.null(save_as))
    save_forecast(dln_q3, level_q3, out$dln_q4, out$level_q4,
                  out$dln_q1_27, out$level_q1_27, out$dln_q2_27, out$level_q2_27, save_as)
  out <- out %>%
    select(scenario, tariff_q4, growth_q3_pct, level_q3, growth_q4_pct, level_q4,
           growth_q1_27_pct, level_q1_27, growth_q2_27_pct, level_q2_27)

  cat("\n===== Forecast:", label, "2026 Q3 to 2027 Q2 =====\n")
  cat("Growth in % per quarter; levels in millions of 2017 CAD\n")
  print(out, width = Inf)
}

if (any(is.na(needed))) {
  cat("\nForecast skipped: an input is missing. Check the INPUTS in Step 9.\n")
  print(c(gdp_q3 = cad_gdp_growth_q3_annualized, gdp_q4 = cad_gdp_growth_q4_annualized,
          q_real_q3 = q_real_q3_2026, q_real_q4 = q_real_q4_2026,
          tcan_q3 = tariff_can_q3_2026, tcan_lower = tariff_can_q4_lower,
          tcan_higher = tariff_can_q4_higher))
} else {
  forecast_imports(m_final_4a, "m_us_real",  "dln_m_us",  "dln_m_us_lag1",
                   "real imports from the US (4A)", save_as = "eq4a.csv")
  forecast_imports(m_final_4b, "m_alt_real", "dln_m_alt", "dln_m_alt_lag1",
                   "real imports from other countries (4B)", save_as = "eq4b.csv")
}
