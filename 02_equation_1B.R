# ============================================================
# ECON 4N03 - Bank of Canada Governor's Challenge
# Equation 1B: Canadian Exports to Non-US Markets
#
#   dln X_t^ALT = g0 + g1 dln FD_t^ALT - g2 dln q_{t-1} + g3 T_t^US
#
source("PresentationPlotScripts/consistent_plot_style.R")
#                 + g4 dln X_{t-1}^ALT + e_t
#
# X^ALT  = real Canadian merchandise exports to all countries except the US
# FD^ALT = trade-weighted foreign demand of non-US partners
# q      = real effective exchange rate (higher = stronger CAD)
# T^US   = US tariff rate on Canadian goods. Enters with a POSITIVE
#          expected sign: US tariffs divert exports to other markets.
#
# Same nine steps as Equation 1A (01_equation_1A.R).
# ============================================================

# ------------------------------------------------------------
# DATA SOURCES (every series used in this script)
# ------------------------------------------------------------
# Merchandise trade by partner (quarterly)
#   Source: Statistics Canada table 12-10-0127-01, balance of payments basis, seasonally adjusted
#   Link:   https://www150.statcan.gc.ca/t1/tbl1/en/tv.action?pid=1210012701
#   Use:    exports to all countries minus the United States
# National accounts, expenditure-based (quarterly)
#   Source: Statistics Canada table 36-10-0104-01, seasonally adjusted at annual rates
#   Link:   https://www150.statcan.gc.ca/t1/tbl1/en/tv.action?pid=3610010401
#   Use:    'Exports of goods': implicit export deflator
# Partner real GDP for foreign demand
#   Source: FRED: EU-27 CLVMNACSCAB1GQEU272020, UK NGDPRSAXDCGBQ, Japan JPNRGDPEXP, Mexico NGDPRSAXDCMXQ, South Korea NGDPRSAXDCKRQ
#   Link:   https://fred.stlouisfed.org/series/<code> (e.g. https://fred.stlouisfed.org/series/NGDPRSAXDCGBQ)
#   Use:    log difference, weighted by last quarter's Canadian export shares from 12-10-0127
# Real effective exchange rate, Canada
#   Source: OECD via FRED, CCRETT01CAQ661N (quarterly, 2015=100; higher = stronger CAD)
#   Link:   https://fred.stlouisfed.org/series/CCRETT01CAQ661N
#   Use:    log difference
# US tariff on Canadian goods (T^US)
#   Source: USITC DataWeb, US imports for consumption from Canada, HTS items, all commodities, monthly 1997-01 onward: Calculated Duties and Customs Value. Saved as USTarrifs.xlsx
#   Link:   https://dataweb.usitc.gov
#   Use:    100 x duties / customs value, months summed to quarters (00_tarrif_us.R)
# FORECAST INPUTS (Step 9)
#   Partner GDP: IMF World Economic Outlook, October 2026, 2026 growth
#     forecasts (euro area 1.1, UK 1.3, Japan 0.7, Mexico 1.5, Korea 3.3),
#     weighted by the latest quarter's export shares
#     https://www.imf.org/en/Publications/WEO
#   REER Q3: FRED CCRETT01CAM661N monthly, Jul-Sep average
#     https://fred.stlouisfed.org/series/CCRETT01CAM661N
#   Tariff Q3: DataWeb Jul-Aug 2026; Q4 scenarios explained in Step 9
# ------------------------------------------------------------


# Run once per computer, then leave commented out
# install.packages(c("cansim", "tidyverse", "janitor", "zoo",
#                    "quantmod", "tseries", "lmtest"))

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

# ============================================================
# STEP 1: DATA COLLECTION
# ============================================================

# ------------------------------------------------------------
# 1.1 Nominal merchandise exports by trading partner (StatCan 12-10-0127)
# ------------------------------------------------------------

trade_raw <- get_cansim("12-10-0127-01") %>%
  clean_names()

exports_by_partner <- trade_raw %>%
  filter(
    basis == "Balance of payments",
    seasonal_adjustment == "Seasonally adjusted",
    trade == "Export"
  ) %>%
  transmute(
    quarter = to_quarter(ref_date),
    # cansim returns this column as a factor; plain text is needed below
    partner = as.character(principal_trading_partners),
    value
  ) %>%
  filter(quarter >= start_q, quarter <= end_q)

partner_labels <- unique(exports_by_partner$partner)
cat("\nTrading partners in table 12-10-0127:\n")
print(partner_labels)

us_label    <- "United States"
total_label <- partner_labels[grepl("^all countries|^total|world",
                                    partner_labels, ignore.case = TRUE)]

# Non-US exports = total minus the US (preferred). If the table has no
# total row, sum every partner except the US. Check the printed labels:
# if a group (e.g. European Union) and its own members both appear, the
# fallback would double count.
if (length(total_label) == 1) {
  cat("Non-US exports = '", total_label, "' minus '", us_label, "'\n", sep = "")
  x_alt_nominal <- exports_by_partner %>%
    filter(partner %in% c(total_label, us_label)) %>%
    pivot_wider(names_from = partner, values_from = value) %>%
    transmute(
      quarter,
      x_alt_nominal = .data[[total_label]] - .data[[us_label]]
    )
} else {
  cat("No total row found: summing all non-US partners\n")
  x_alt_nominal <- exports_by_partner %>%
    filter(partner != us_label) %>%
    group_by(quarter) %>%
    summarise(x_alt_nominal = sum(value, na.rm = TRUE), .groups = "drop")
}

print(x_alt_nominal %>% count(quarter) %>% filter(n > 1))
print(range(x_alt_nominal$quarter))

# ------------------------------------------------------------
# 1.2 Export price deflator (StatCan 36-10-0104), same as Equation 1A
# ------------------------------------------------------------

gdp_raw <- get_cansim("36-10-0104-01") %>%
  clean_names()

export_deflator <- gdp_raw %>%
  filter(
    estimates == "Exports of goods",
    seasonal_adjustment == "Seasonally adjusted at annual rates",
    prices %in% c("Current prices", "Chained (2017) dollars")
  ) %>%
  transmute(quarter = to_quarter(ref_date), prices, value) %>%
  pivot_wider(names_from = prices, values_from = value) %>%
  transmute(
    quarter,
    export_price_index = 100 * `Current prices` / `Chained (2017) dollars`
  ) %>%
  filter(quarter >= start_q, quarter <= end_q)

if (nrow(export_deflator) == 0) {
  stop("export_deflator is empty: check the StatCan 36-10-0104 filter labels")
}

x_alt <- x_alt_nominal %>%
  left_join(export_deflator, by = "quarter") %>%
  mutate(x_alt_real = x_alt_nominal / (export_price_index / 100))

# ------------------------------------------------------------
# 1.3 Trade-weighted foreign demand of non-US partners
#
#   dln FD_t = sum_j w_{j,t-1} * dln GDP_{j,t}
#
#   w_{j,t-1} = partner j's share of Canada's exports to the included
#               partners last quarter (lagged to avoid feedback from
#               this quarter's exports)
#
# Partners: EU-27, UK, Japan, Mexico, South Korea (real GDP, SA, FRED).
# China is left out: FRED has no quarterly real GDP series for China.
# A partner is skipped (with a message) if its FRED series or StatCan
# label cannot be found; weights are re-normalised over the rest.
# ------------------------------------------------------------

partner_gdp_series <- tribble(
  ~partner_key,  ~statcan_match,     ~fred_code,
  "EU",          "European Union",   "CLVMNACSCAB1GQEU272020",
  "UK",          "United Kingdom",   "NGDPRSAXDCGBQ",
  "Japan",       "Japan",            "JPNRGDPEXP",
  "Mexico",      "Mexico",           "NGDPRSAXDCMXQ",
  "South Korea", "Korea",            "NGDPRSAXDCKRQ"
)

get_fred_quarterly <- function(code) {
  out <- tryCatch(
    getSymbols(code, src = "FRED", auto.assign = FALSE),
    error = function(e) NULL
  )
  if (is.null(out)) return(NULL)
  tibble(quarter = as.yearqtr(index(out)), gdp = as.numeric(out[, 1]))
}

fd_parts <- list()

for (i in seq_len(nrow(partner_gdp_series))) {
  key   <- partner_gdp_series$partner_key[i]
  label <- partner_labels[grepl(partner_gdp_series$statcan_match[i],
                                partner_labels, ignore.case = TRUE)]
  gdp   <- get_fred_quarterly(partner_gdp_series$fred_code[i])

  if (length(label) == 0) {
    message("Skipping ", key, ": no matching StatCan partner label")
    next
  }
  if (is.null(gdp)) {
    message("Skipping ", key, ": FRED series ",
            partner_gdp_series$fred_code[i], " could not be downloaded")
    next
  }

  fd_parts[[key]] <- gdp %>%
    arrange(quarter) %>%
    mutate(dln_gdp = log(gdp) - dplyr::lag(log(gdp))) %>%
    inner_join(
      exports_by_partner %>%
        filter(partner == label[1]) %>%
        select(quarter, exports = value),
      by = "quarter"
    ) %>%
    arrange(quarter) %>%
    mutate(
      exports_lag = dplyr::lag(exports),
      partner_key = key
    )
}

if (length(fd_parts) == 0) {
  stop("No foreign-demand partners could be built: check the messages above")
}

fd_long <- bind_rows(fd_parts) %>%
  filter(!is.na(dln_gdp), !is.na(exports_lag)) %>%
  group_by(quarter) %>%
  mutate(weight = exports_lag / sum(exports_lag)) %>%
  ungroup()

fd <- fd_long %>%
  group_by(quarter) %>%
  summarise(
    dln_fd     = sum(weight * dln_gdp),
    n_partners = n(),
    .groups = "drop"
  ) %>%
  arrange(quarter) %>%
  # Index level (first quarter = 100), for plotting and the ADF test
  mutate(fd_index = 100 * exp(cumsum(dln_fd)))

cat("\n===== Foreign demand: partners and average export weights =====\n")
print(
  fd_long %>%
    group_by(partner_key) %>%
    summarise(
      avg_weight_pct = round(100 * mean(weight), 1),
      first_quarter  = min(quarter),
      last_quarter   = max(quarter),
      .groups = "drop"
    ) %>%
    arrange(desc(avg_weight_pct))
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
# 1.5 US effective tariff rate on Canadian goods (%), same series as 1A
#     100 x Calculated Duties / Customs Value, USITC DataWeb.
#     Built by 00_tarrif_us.R from USTarrifs.xlsx (working directory).
# ------------------------------------------------------------

source("00_tarrif_us.R")
tariff_us <- build_tariff_us(start_q = start_q, end_q = end_q)

cat("\n===== T^US, last 8 quarters =====\n")
print(tail(tariff_us, 8))

# ------------------------------------------------------------
# 1.6 Combine
# ------------------------------------------------------------

eq1b_raw <- x_alt %>%
  left_join(fd, by = "quarter") %>%
  left_join(q_real, by = "quarter") %>%
  left_join(tariff_us, by = "quarter") %>%
  arrange(quarter)

glimpse(eq1b_raw)
print(head(eq1b_raw, 6))
print(tail(eq1b_raw, 10))
print(colSums(is.na(eq1b_raw)))
print(range(eq1b_raw$quarter))

# ============================================================
# STEP 2: PLOT THE DATA
# ============================================================

sample_label <- paste(range(eq1b_raw$quarter), collapse = " to ")

base_plot <- function(data, yvar, title, ylab) {
  ggplot(data, aes(x = quarter, y = {{ yvar }})) +
    geom_line(linewidth = 0.7) +
    scale_x_yearqtr(format = "%Y") +
    labs(title = title, subtitle = sample_label, x = "Quarter", y = ylab) +
    theme_minimal()
}

p_exports_alt <- base_plot(
  eq1b_raw, x_alt_real,
  "Real Canadian Merchandise Exports to Non-US Markets",
  "Millions of 2017 CAD"
) +
  geom_vline(xintercept = as.numeric(as.yearqtr("2008 Q4")), linetype = "dashed") +
  geom_vline(xintercept = as.numeric(as.yearqtr("2020 Q1")), linetype = "dashed") +
  geom_vline(xintercept = as.numeric(as.yearqtr("2025 Q1")), linetype = "dashed") +
  labs(caption = "Dashed lines: 2008 Q4 (financial crisis), 2020 Q1 (COVID-19), 2025 Q1 (US tariffs)")
print(p_exports_alt)

p_fd <- base_plot(
  eq1b_raw, fd_index,
  "Trade-Weighted Foreign Demand, Non-US Partners",
  "Index (first quarter = 100)"
)
print(p_fd)

p_us_share <- exports_by_partner %>%
  filter(partner == us_label) %>%
  select(quarter, us = value) %>%
  left_join(x_alt_nominal, by = "quarter") %>%
  mutate(non_us_share = 100 * x_alt_nominal / (x_alt_nominal + us)) %>%
  base_plot(non_us_share, "Non-US Share of Canadian Merchandise Exports", "% of total exports")
print(p_us_share)

p_growth <- eq1b_raw %>%
  arrange(quarter) %>%
  transmute(
    quarter,
    `dln real non-US exports` = log(x_alt_real) - dplyr::lag(log(x_alt_real)),
    `dln foreign demand`      = dln_fd,
    `dln real exchange rate`  = log(q_real) - dplyr::lag(log(q_real))
  ) %>%
  pivot_longer(-quarter, names_to = "variable", values_to = "value") %>%
  ggplot(aes(x = quarter, y = value)) +
  geom_hline(yintercept = 0, colour = "grey60") +
  geom_line(linewidth = 0.6) +
  scale_x_yearqtr(format = "%Y") +
  facet_wrap(~ variable, ncol = 1, scales = "free_y") +
  labs(title = "Equation 1B Variables in Log Differences",
       subtitle = sample_label, x = "Quarter", y = "Quarterly log change") +
  theme_minimal()
print(p_growth)

dir.create("plots", showWarnings = FALSE)
ggsave("plots/1B_2A_real_exports_non_us.png", p_exports_alt, width = 8, height = 5, dpi = 300)
ggsave("plots/1B_2B_foreign_demand.png",      p_fd,          width = 8, height = 5, dpi = 300)
ggsave("plots/1B_2C_non_us_share.png",        p_us_share,    width = 8, height = 5, dpi = 300)
ggsave("plots/1B_2D_growth.png",              p_growth,      width = 8, height = 8, dpi = 300)

# ============================================================
# STEPS 4 AND 5: TRANSFORM AND CONSTRUCT LAGS
# ============================================================

eq1b <- eq1b_raw %>%
  arrange(quarter) %>%
  mutate(
    ln_x_alt = log(x_alt_real),
    ln_fd    = log(fd_index),
    ln_q     = log(q_real),

    dln_x_alt = ln_x_alt - dplyr::lag(ln_x_alt),
    dln_q     = ln_q - dplyr::lag(ln_q),
    # dln_fd is already a log difference (built in Step 1.3)

    dln_q_lag1     = dplyr::lag(dln_q),
    dln_x_alt_lag1 = dplyr::lag(dln_x_alt),

    # Log change in the tariff-inclusive price factor, ln(1 + T/100), for
    # Model 4. Approximately the tariff change in percentage points / 100,
    # but in log-difference units like the other regressors. ln(T) itself is
    # not used: T is near 0.1% before 2025, so tiny wobbles become huge
    # percentage changes and the 2025 jump would be scaled arbitrarily.
    d_tariff = log(1 + tariff_us / 100) - dplyr::lag(log(1 + tariff_us / 100)),

    !!!covid_dummy_exprs,

    D_gfc   = as.numeric(quarter >= as.yearqtr("2009 Q1")),
    D_covid = as.numeric(quarter >= as.yearqtr("2020 Q1") &
                         quarter <= as.yearqtr("2021 Q4"))
  )

# ============================================================
# STEP 3: TEST STATIONARITY (ADF)
# H0: unit root. Reject if p < 0.05. 0.01 means "0.01 or smaller".
# The tariff enters in levels as in the slides. Its test is shown,
# but read it with care: near zero for most of the sample and then a
# jump in 2025, which an ADF test can mistake for a unit root.
# ============================================================

adf_p <- function(x) {
  suppressWarnings(adf.test(na.omit(x))$p.value)
}

adf_table <- tibble(
  variable     = c("ln_x_alt", "ln_fd", "ln_q", "tariff_us"),
  p_level      = map_dbl(variable, ~ adf_p(eq1b[[.x]])),
  p_difference = map_dbl(variable, ~ adf_p(diff(na.omit(eq1b[[.x]]))))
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
# Expected signs: dln_fd (+), dln_q_lag1 (-), tariff_us (+, diversion),
#                 dln_x_alt_lag1 (persistence, usually 0 to 1)
# Report plain OLS standard errors unless a diagnostic fails.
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
  cat("\n--- Breusch-Godfrey, 1 lag (H0: no serial correlation) ---\n")
  print(bgtest(model, order = 1))
  cat("--- Breusch-Godfrey, 4 lags (H0: no serial correlation) ---\n")
  print(bgtest(model, order = 4))
  cat("--- Breusch-Pagan (H0: homoskedastic errors) ---\n")
  print(bptest(model))
  cat("--- Variance inflation factors (above 10 = concern) ---\n")
  print(round(vif_manual(model), 2))

  # Breusch-Godfrey at 4 lags detects serial correlation in 1B, so
  # report these Newey-West standard errors for inference.
  # Ignore the robust SEs on one-quarter dummies themselves.
  cat("--- Newey-West (HAC) standard errors: use these for 1B ---\n")
  print(coeftest(model, vcov = NeweyWest(model, lag = 4, prewhite = FALSE)))
}

# Model 1: Equation 1B exactly as specified in the course
m_base <- lm(
  dln_x_alt ~ dln_fd + dln_q_lag1 + tariff_us + dln_x_alt_lag1,
  data = eq1b
)
run_diagnostics(m_base, "Model 1: Equation 1B (course specification)")

# Model 2: plus COVID impulse dummies (2020 Q2 collapse, Q3 rebound)
m_covid <- lm(
  as.formula(paste("dln_x_alt ~ dln_fd + dln_q_lag1 + tariff_us + dln_x_alt_lag1 +", covid_terms)),
  data = eq1b
)
run_diagnostics(m_covid, "Model 2: Equation 1B + COVID dummies")

# Model 3: foreign demand gets a separate slope in the COVID window
# (2020 Q1 to 2021 Q4). The break test shows partner GDP swung far more
# than non-US exports in those quarters, which hides the normal
# relationship. dln_fd = the effect outside COVID;
# dln_fd + dln_fd:D_covid = the effect during COVID.
m_covid_window <- lm(
  dln_x_alt ~ dln_fd + dln_fd:D_covid + D_covid + dln_q_lag1 + tariff_us + dln_x_alt_lag1,
  data = eq1b
)
run_diagnostics(m_covid_window, "Model 3: Equation 1B + COVID-window slope on foreign demand")

# Model 4 (robustness check): Model 3 with the LOG CHANGE in the US tariff
# instead of its level. With the level, a tariff that stays at 3% adds
# about 5.7 points of non-US export growth EVERY quarter (diversion that
# never stops). With the change, a tariff increase raises growth in the
# quarter it happens: a one-time shift in the LEVEL of non-US exports,
# which matches the 19% jump in 2025 Q2 followed by modest growth.
m_dtariff <- lm(
  dln_x_alt ~ dln_fd + dln_fd:D_covid + D_covid + dln_q_lag1 + d_tariff + dln_x_alt_lag1,
  data = eq1b
)
run_diagnostics(m_dtariff, "Model 4: Model 3 with the LOG CHANGE in the US tariff")

cat("\nModel 3 (tariff level) vs Model 4 (tariff change): adjusted R-squared",
    round(summary(m_covid_window)$adj.r.squared, 4), "vs",
    round(summary(m_dtariff)$adj.r.squared, 4),
    "| AIC", round(AIC(m_covid_window), 1), "vs", round(AIC(m_dtariff), 1),
    "(higher adj. R-squared and lower AIC = better fit)\n")

# ============================================================
# STRUCTURAL BREAK TESTS (course slides)
# Tariff not interacted: it barely moves inside the COVID window
# (about 0.1%), so that interaction is close to collinear with the
# dummy. Kept out of the GFC test too, so both tests have the same form.
# ============================================================

m_break_gfc <- lm(
  dln_x_alt ~ tariff_us + (dln_fd + dln_q_lag1 + dln_x_alt_lag1) * D_gfc,
  data = eq1b
)
m_break_covid <- lm(
  dln_x_alt ~ tariff_us + (dln_fd + dln_q_lag1 + dln_x_alt_lag1) * D_covid,
  data = eq1b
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
  quarter  = eq1b$quarter[as.integer(names(residuals(m_final)))],
  residual = residuals(m_final)
)

p_resid <- ggplot(resid_df, aes(x = quarter, y = residual)) +
  geom_hline(yintercept = 0, colour = "grey60") +
  geom_line(linewidth = 0.6) +
  geom_point(size = 0.8) +
  scale_x_yearqtr(format = "%Y") +
  labs(title = "Equation 1B Residuals (final model)", x = "Quarter", y = "Residual") +
  theme_minimal()
print(p_resid)
ggsave("plots/1B_3A_residuals.png", p_resid, width = 8, height = 5, dpi = 300)

acf(resid_df$residual, main = "ACF of Equation 1B residuals (final model)")

coef_table <- bind_rows(
  tibble(model = "1: course spec", term = names(coef(m_base)),  estimate = coef(m_base)),
  tibble(model = "2: + COVID",     term = names(coef(m_covid)), estimate = coef(m_covid)),
  tibble(model = "3: COVID slope", term = names(coef(m_covid_window)), estimate = coef(m_covid_window)),
  tibble(model = "4: d_tariff",    term = names(coef(m_dtariff)), estimate = coef(m_dtariff))
) %>%
  mutate(estimate = round(estimate, 4)) %>%
  pivot_wider(names_from = model, values_from = estimate)

cat("\n===== Coefficient comparison =====\n")
print(coef_table, n = Inf)
cat("\nObservations used: Model 1 =", nobs(m_base), "| Model 2 =", nobs(m_covid),
    "| Model 3 =", nobs(m_covid_window), "| Model 4 =", nobs(m_dtariff), "\n")

# ============================================================
# STEP 9: FORECAST 2026 Q3 TO 2027 Q2
#
# Q3: dln X_Q3 = g0 + g1 dln FD_Q3 - g2 dln q_Q2 + g3 T_Q3 + g4 dln X_Q2
# Q4: uses dln q_Q3, the Q3 forecast of dln X, and three US tariff
#     scenarios (lower, same as today, higher).
# 2027 Q1: each scenario's tariff stays at its Q4 level (change = 0).
# Fill in the inputs below; the forecast is skipped until they are set.
# ============================================================

# --- INPUTS ------------------------------------------------
# 1) Foreign demand growth, 2026 Q3 and Q4
#    Source: IMF World Economic Outlook, October 2026 (published Oct 13, 2026),
#    real GDP growth forecast for calendar 2026, % per year:
#      Euro area 1.1 (stand-in for the EU-27, which the WEO table does not list)
#        https://www.euronews.com/2026/10/13/imf-forecasts-31-global-growth-in-2026-with-eurozone-at-11
#      United Kingdom 1.3, Japan 0.7, Mexico 1.5
#        https://www.channelstv.com/2026/10/13/table-of-imf-economic-growth-forecasts-2/
#      South Korea 3.3
#        https://www.koreaherald.com/article/10900802
#    Annual % is turned into a quarterly rate: (1 + g/100)^(1/4) - 1.
#    No quarterly partner forecasts are published in one consistent place,
#    so the same 2026 rate is used for Q3 and Q4.
#    Partners are weighted by their share of Canada's exports in the latest
#    quarter of data (the same weights used to build foreign demand above).
#    2027 Q1 uses the same October 2026 WEO's forecasts for calendar 2027:
#      Euro area 1.2, United Kingdom 1.2, Japan 0.7, Mexico 1.8
#        https://www.bssnews.net/business/434231
#      South Korea 2.8
#        https://biz.heraldcorp.com/article/10901054
partner_forecasts <- tribble(
  ~partner_key,  ~imf_2026_growth_pct, ~imf_2027_growth_pct,
  "EU",          1.1,                  1.2,
  "UK",          1.3,                  1.2,
  "Japan",       0.7,                  0.7,
  "Mexico",      1.5,                  1.8,
  "South Korea", 3.3,                  2.8
) %>%
  mutate(dln_gdp_q      = log(1 + imf_2026_growth_pct / 100) / 4,
         dln_gdp_q_2027 = log(1 + imf_2027_growth_pct / 100) / 4)

# Latest quarter in which every partner has data (some partners publish GDP later)
n_partners_all <- n_distinct(fd_long$partner_key)
weights_quarter <- fd_long %>%
  count(quarter) %>%
  filter(n == n_partners_all) %>%
  pull(quarter) %>%
  max()
cat("\nExport weights taken from:", format(weights_quarter), "\n")

latest_weights <- fd_long %>%
  filter(quarter == weights_quarter) %>%
  select(partner_key, weight)

fd_forecast <- latest_weights %>%
  inner_join(partner_forecasts, by = "partner_key") %>%
  mutate(weight = weight / sum(weight))

cat("\n===== Foreign demand forecast: IMF WEO Oct 2026, latest export weights =====\n")
print(fd_forecast %>% mutate(weight_pct = round(100 * weight, 1),
                             quarterly_growth_pct = round(100 * (exp(dln_gdp_q) - 1), 3)) %>%
        select(partner_key, weight_pct, imf_2026_growth_pct, quarterly_growth_pct))

foreign_demand_growth_q3_pct <- 100 * (exp(sum(fd_forecast$weight * fd_forecast$dln_gdp_q)) - 1)
foreign_demand_growth_q4_pct <- foreign_demand_growth_q3_pct
foreign_demand_growth_q1_2027_pct <- 100 * (exp(sum(fd_forecast$weight * fd_forecast$dln_gdp_q_2027)) - 1)
cat("Trade-weighted foreign demand growth, 2027 Q1, % per quarter:",
    round(foreign_demand_growth_q1_2027_pct, 3), "\n")
cat("Trade-weighted foreign demand growth, % per quarter:",
    round(foreign_demand_growth_q3_pct, 3), "\n")

# 2) Real effective exchange rate, 2026 Q3 (Q3 has ended, so use actual data)
#    Source: OECD via FRED, CCRETT01CAM661N (monthly version of the series
#    used in estimation), averaged over the Q3 months available.
#    https://fred.stlouisfed.org/series/CCRETT01CAM661N
q_real_q3_2026 <- tryCatch({
  m <- getSymbols("CCRETT01CAM661N", src = "FRED", auto.assign = FALSE)
  q3 <- m[format(index(m), "%Y-%m") %in% c("2026-07", "2026-08", "2026-09")]
  cat("REER months used for 2026 Q3:", format(index(q3), "%Y-%m"),
      "| average =", round(mean(as.numeric(q3)), 2), "\n")
  if (length(q3) == 0) NA else mean(as.numeric(q3))
}, error = function(e) NA)

# (2027 Q1: REER held at its Q3 value, so the lagged REER change is 0)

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

# 3) Q4 US tariff scenarios: same team assumptions as Equation 1A
#    Higher 5.4: the US Section 338 tariff (50% on about C$27.6B of Canadian
#      goods, from Aug 22, 2026) for a full quarter adds about 2.4 points.
#      https://www.dorsey.com/newsresources/publications/client-alerts/2026/8/us-canada-tariffs
#    Lower 2.0: a deal removes that tariff and eases others.
tariff_q4_lower  <- 2.0
tariff_q4_higher <- 5.4

# Q3 tariff: filled automatically from the partial 2026 Q3 DataWeb data
# (July and August). Overwrite with a number if you want to set it by hand.
# Use the same Q4 lower/higher values as Equation 1A.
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
  foreign_demand_growth_q3_pct, foreign_demand_growth_q4_pct,
  q_real_q3_2026, tariff_q3_2026, tariff_q4_lower, tariff_q4_higher
)

if (any(is.na(forecast_inputs))) {
  cat("\nForecast skipped: an input is missing. Check the INPUTS in Step 9.\n")
  print(c(fd_q3 = foreign_demand_growth_q3_pct, fd_q4 = foreign_demand_growth_q4_pct,
          q_real_q3 = q_real_q3_2026, tariff_q3 = tariff_q3_2026,
          tariff_lower = tariff_q4_lower, tariff_higher = tariff_q4_higher))
} else {

  last_obs <- eq1b %>% filter(quarter == as.yearqtr("2026 Q2"))

  # Passes both the tariff level and its change, so the same function
  # works for Model 3 (level) and Model 4 (change).
  predict_dlnx <- function(model, dln_fd, dln_q_lag1, tariff, d_tariff, dln_x_alt_lag1) {
    newdata <- tibble(
      dln_fd = dln_fd, dln_q_lag1 = dln_q_lag1, tariff_us = tariff,
      d_tariff = d_tariff, dln_x_alt_lag1 = dln_x_alt_lag1,
      !!!covid_zero, D_covid = 0
    )
    as.numeric(predict(model, newdata = newdata))
  }

  dln_q_q3 <- log(q_real_q3_2026) - last_obs$ln_q

  make_forecast <- function(model, label, save_as = NULL) {
    # 2026 Q3: tariff change = Q3 rate minus the Q2 rate
    dlnx_q3 <- predict_dlnx(
      model,
      dln_fd         = log(1 + foreign_demand_growth_q3_pct / 100),
      dln_q_lag1     = last_obs$dln_q,
      tariff         = tariff_q3_2026,
      d_tariff       = log(1 + tariff_q3_2026 / 100) - log(1 + last_obs$tariff_us / 100),
      dln_x_alt_lag1 = last_obs$dln_x_alt
    )
    x_q3 <- last_obs$x_alt_real * exp(dlnx_q3)

    # 2026 Q4: three tariff scenarios; change = scenario minus the Q3 rate
    out <- tibble(
      scenario  = c("Lower tariff", "Same as today", "Higher tariff"),
      tariff_q4 = c(tariff_q4_lower, tariff_q3_2026, tariff_q4_higher)
    ) %>%
      mutate(
        growth_q3_pct = round(100 * dlnx_q3, 2),
        x_real_q3     = x_q3,
        dlnx_q4       = map_dbl(tariff_q4, ~ predict_dlnx(
          model,
          dln_fd         = log(1 + foreign_demand_growth_q4_pct / 100),
          dln_q_lag1     = dln_q_q3,
          tariff         = .x,
          d_tariff       = log(1 + .x / 100) - log(1 + tariff_q3_2026 / 100),
          dln_x_alt_lag1 = dlnx_q3
        )),
        growth_q4_pct = round(100 * dlnx_q4, 2),
        x_real_q4     = x_real_q3 * exp(dlnx_q4),
        # 2027 Q1: tariff unchanged from Q4 (change = 0); lagged REER change = 0
        dlnx_q1_27    = map2_dbl(tariff_q4, dlnx_q4, ~ predict_dlnx(
          model,
          dln_fd         = log(1 + foreign_demand_growth_q1_2027_pct / 100),
          dln_q_lag1     = 0,
          tariff         = .x,
          d_tariff       = 0,
          dln_x_alt_lag1 = .y
        )),
        growth_q1_27_pct = round(100 * dlnx_q1_27, 2),
        x_real_q1_27  = x_real_q4 * exp(dlnx_q1_27),
        # 2027 Q2: same 2027 partner growth; lag = the 2027 Q1 forecast
        dlnx_q2_27    = map2_dbl(tariff_q4, dlnx_q1_27, ~ predict_dlnx(
          model,
          dln_fd         = log(1 + foreign_demand_growth_q1_2027_pct / 100),
          dln_q_lag1     = 0,
          tariff         = .x,
          d_tariff       = 0,
          dln_x_alt_lag1 = .y
        )),
        growth_q2_27_pct = round(100 * dlnx_q2_27, 2),
        x_real_q2_27  = x_real_q1_27 * exp(dlnx_q2_27)
      )
    if (!is.null(save_as))
      save_forecast(dlnx_q3, x_q3, out$dlnx_q4, out$x_real_q4,
                    out$dlnx_q1_27, out$x_real_q1_27, out$dlnx_q2_27, out$x_real_q2_27, save_as)
    out <- out %>%
      select(scenario, tariff_q4, growth_q3_pct, x_real_q3, growth_q4_pct, x_real_q4,
             growth_q1_27_pct, x_real_q1_27, growth_q2_27_pct, x_real_q2_27)

    cat("\n===== Forecast:", label, "=====\n")
    cat("Real exports to non-US markets. Growth in % per quarter; levels in millions of 2017 CAD\n")
    print(out, width = Inf)
  }

  make_forecast(m_final,        "FINAL model (Model 4, tariff change)", save_as = "eq1b.csv")
  make_forecast(m_covid_window, "course specification for comparison (Model 3, tariff level)")
}