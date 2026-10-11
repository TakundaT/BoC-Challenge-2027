# ============================================================
# ECON 4N03 - Bank of Canada Governor's Challenge
# Equation 1B: Canadian Exports to Non-US Markets
#
#   dln X_t^ALT = g0 + g1 dln FD_t^ALT - g2 dln q_{t-1} + g3 T_t^US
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
# 1.5 US tariff rate on Canadian goods (%), same series as 1A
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

    d_2020q2 = as.numeric(quarter == as.yearqtr("2020 Q2")),
    d_2020q3 = as.numeric(quarter == as.yearqtr("2020 Q3")),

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
  variable     = c("ln_x_alt", "ln_fd", "ln_q"),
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
  dln_x_alt ~ dln_fd + dln_q_lag1 + tariff_us + dln_x_alt_lag1 + d_2020q2 + d_2020q3,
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

# ============================================================
# STRUCTURAL BREAK TESTS (course slides)
# Tariff not interacted: constant before 2025, so collinear with the dummy.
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

# Final model: Model 3. Switch to m_base or m_covid to compare.
m_final <- m_covid_window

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
  tibble(model = "3: COVID slope", term = names(coef(m_covid_window)), estimate = coef(m_covid_window))
) %>%
  mutate(estimate = round(estimate, 4)) %>%
  pivot_wider(names_from = model, values_from = estimate)

cat("\n===== Coefficient comparison =====\n")
print(coef_table, n = Inf)
cat("\nObservations used: Model 1 =", nobs(m_base), "| Model 2 =", nobs(m_covid),
    "| Model 3 =", nobs(m_covid_window), "\n")

# ============================================================
# STEP 9: FORECAST 2026 Q3 AND Q4
#
# Q3: dln X_Q3 = g0 + g1 dln FD_Q3 - g2 dln q_Q2 + g3 T_Q3 + g4 dln X_Q2
# Q4: uses dln q_Q3, the Q3 forecast of dln X, and three US tariff
#     scenarios (lower, same as today, higher).
# Fill in the inputs below; the forecast is skipped until they are set.
# ============================================================

# --- INPUTS (TODO) -----------------------------------------
foreign_demand_growth_q3_pct <- NA  # quarterly % (NOT annualized), trade-weighted partner GDP growth
foreign_demand_growth_q4_pct <- NA  # quarterly % (NOT annualized)
q_real_q3_2026               <- NA  # real exchange rate index level for 2026 Q3
tariff_q3_2026               <- NA  # US tariff rate in effect in Q3 (%), same as Equation 1A
tariff_q4_lower              <- NA  # Q4 scenario: lower tariff (%)
tariff_q4_higher             <- NA  # Q4 scenario: higher tariff (%)
# ------------------------------------------------------------

forecast_inputs <- c(
  foreign_demand_growth_q3_pct, foreign_demand_growth_q4_pct,
  q_real_q3_2026, tariff_q3_2026, tariff_q4_lower, tariff_q4_higher
)

if (any(is.na(forecast_inputs))) {
  cat("\nForecast skipped: fill in the six INPUTS in Step 9 and rerun.\n")
} else {

  last_obs <- eq1b %>% filter(quarter == as.yearqtr("2026 Q2"))

  predict_dlnx <- function(dln_fd, dln_q_lag1, tariff, dln_x_alt_lag1) {
    newdata <- tibble(
      dln_fd = dln_fd, dln_q_lag1 = dln_q_lag1, tariff_us = tariff,
      dln_x_alt_lag1 = dln_x_alt_lag1, d_2020q2 = 0, d_2020q3 = 0,
      D_covid = 0
    )
    as.numeric(predict(m_final, newdata = newdata))
  }

  dlnx_q3 <- predict_dlnx(
    dln_fd         = log(1 + foreign_demand_growth_q3_pct / 100),
    dln_q_lag1     = last_obs$dln_q,
    tariff         = tariff_q3_2026,
    dln_x_alt_lag1 = last_obs$dln_x_alt
  )
  x_q3     <- last_obs$x_alt_real * exp(dlnx_q3)
  dln_q_q3 <- log(q_real_q3_2026) - last_obs$ln_q

  forecast_table <- tibble(
    scenario  = c("Lower tariff", "Same as today", "Higher tariff"),
    tariff_q4 = c(tariff_q4_lower, tariff_q3_2026, tariff_q4_higher)
  ) %>%
    mutate(
      growth_q3_pct = round(100 * dlnx_q3, 2),
      x_real_q3     = x_q3,
      dlnx_q4       = map_dbl(tariff_q4, ~ predict_dlnx(
        dln_fd         = log(1 + foreign_demand_growth_q4_pct / 100),
        dln_q_lag1     = dln_q_q3,
        tariff         = .x,
        dln_x_alt_lag1 = dlnx_q3
      )),
      growth_q4_pct = round(100 * dlnx_q4, 2),
      x_real_q4     = x_real_q3 * exp(dlnx_q4)
    ) %>%
    select(scenario, tariff_q4, growth_q3_pct, x_real_q3, growth_q4_pct, x_real_q4)

  cat("\n===== Forecast: real exports to non-US markets, 2026 Q3 and Q4 =====\n")
  cat("Growth in % per quarter; levels in millions of 2017 CAD\n")
  print(forecast_table)
}