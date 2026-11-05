# ============================================================
# ECON 4N03 - Bank of Canada Governor's Challenge
# Equation 5: Output Gap (IS curve)
#
#   x_t = d0 + d1 x_{t-1} + d2 dln C_t + d3 dln I_t + d4 dln G_t
#
source("PresentationPlotScripts/consistent_plot_style.R")
#         + d5 dln X_t - d6 dln M_t + e_t
#
# x  = output gap (% of potential GDP), Bank of Canada MPR estimate
# C  = real household consumption              (same as Equation 3)
# I  = real business investment                (same as Equation 2)
# G  = real government final consumption expenditure
# X  = real exports of goods   (goods, to match Equations 1A and 1B)
# M  = real imports of goods   (goods, to match Equations 4A and 4B)
#
# Expected signs: d1 between 0 and 1 (persistence); d2 to d5 positive;
# imports negative (they subtract from domestic output).
#
# Same nine steps as the other equations.
# ============================================================

# ------------------------------------------------------------
# DATA SOURCES (every series used in this script)
# ------------------------------------------------------------
# Output gap (quarterly, % of potential)
#   Source: Bank of Canada, Monetary Policy Report estimate, Valet series INDINF_OUTGAPMPR_Q
#   Link:   https://www.bankofcanada.ca/valet/observations/INDINF_OUTGAPMPR_Q/json
# National accounts, expenditure-based (quarterly)
#   Source: Statistics Canada table 36-10-0104-01, seasonally adjusted at annual rates
#   Link:   https://www150.statcan.gc.ca/t1/tbl1/en/tv.action?pid=3610010401
#   Use:    consumption, business investment, government consumption, exports and imports of goods, GDP; chained 2017 $
# FORECAST INPUTS (Step 9)
#   C, I, X, M growth for 2026 Q3/Q4: forecasts from Equations 3, 2, 1A+1B
#     and 4A+4B (final models, run Oct 20, 2026), copied into Step 9
#   G growth: TD Economics forecast tables, Sept 2026 (government
#     expenditure 2.7% / 1.2% annualized) https://economics.td.com/ca-forecast-tables
# ------------------------------------------------------------


# Run once per computer, then leave commented out
# install.packages(c("cansim", "tidyverse", "janitor", "zoo",
#                    "tseries", "lmtest", "sandwich", "jsonlite"))

library(cansim)
library(tidyverse)
library(janitor)
library(zoo)
library(jsonlite)  # reads the Bank of Canada Valet API
library(tseries)   # ADF unit root tests
library(lmtest)    # bgtest(), bptest(), coeftest()
library(sandwich)  # Newey-West (HAC) standard errors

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
# 1.1 Output gap: Bank of Canada "current MPR output gap"
#     Valet series INDINF_OUTGAPMPR_Q, % of potential, from 1981 Q1.
#     Updated with each Monetary Policy Report; the latest quarter
#     may lag the national accounts by one quarter.
# ------------------------------------------------------------

gap_url  <- "https://www.bankofcanada.ca/valet/observations/INDINF_OUTGAPMPR_Q/json"
gap_json <- fromJSON(gap_url, flatten = TRUE)

output_gap <- gap_json$observations %>%
  as_tibble() %>%
  transmute(
    quarter = as.yearqtr(as.Date(d)),
    gap     = as.numeric(INDINF_OUTGAPMPR_Q.v)
  ) %>%
  filter(quarter >= start_q, quarter <= end_q) %>%
  arrange(quarter)

cat("\nBank of Canada output gap: ", format(min(output_gap$quarter)), " to ",
    format(max(output_gap$quarter)), "\n", sep = "")

# ------------------------------------------------------------
# 1.2 GDP components (StatCan 36-10-0104), chained 2017 dollars, SAAR
# ------------------------------------------------------------

gdp_raw <- get_cansim("36-10-0104-01") %>%
  clean_names() %>%
  mutate(estimates = as.character(estimates))

labels <- c(
  c_real = "Household final consumption expenditure",
  i_real = "Non-residential structures, machinery and equipment",
  g_real = "General governments final consumption expenditure",
  x_real = "Exports of goods",
  m_real = "Imports of goods",
  y_real = "Gross domestic product at market prices"
)

available <- unique(gdp_raw$estimates)
for (lbl in labels) {
  check_label(lbl, available, "consumption|government|export|import|structures|domestic product")
}

components <- gdp_raw %>%
  filter(
    estimates %in% labels,
    seasonal_adjustment == "Seasonally adjusted at annual rates",
    prices == "Chained (2017) dollars"
  ) %>%
  transmute(
    quarter = to_quarter(ref_date),
    series  = names(labels)[match(estimates, labels)],
    value
  ) %>%
  pivot_wider(names_from = series, values_from = value) %>%
  filter(quarter >= start_q, quarter <= end_q)

print(components %>% count(quarter) %>% filter(n > 1))

# ------------------------------------------------------------
# 1.3 Comparison gap: HP-filter trend of log real GDP (lambda 1600)
#     Used only to plot against the Bank's estimate.
# ------------------------------------------------------------

hp_trend <- function(y, lambda = 1600) {
  n <- length(y)
  D <- diff(diag(n), differences = 2)
  as.numeric(solve(diag(n) + lambda * crossprod(D), y))
}

components <- components %>%
  arrange(quarter) %>%
  mutate(gap_hp = 100 * (log(y_real) - hp_trend(log(y_real))))

# ------------------------------------------------------------
# 1.4 Combine
# ------------------------------------------------------------

eq5_raw <- components %>%
  left_join(output_gap, by = "quarter") %>%
  arrange(quarter)

glimpse(eq5_raw)
print(tail(eq5_raw, 8))
print(colSums(is.na(eq5_raw)))

# ============================================================
# STEP 2: PLOT THE DATA
# ============================================================

sample_label <- paste(range(eq5_raw$quarter), collapse = " to ")

p_gap <- eq5_raw %>%
  select(quarter, `Bank of Canada (MPR)` = gap, `HP filter (comparison)` = gap_hp) %>%
  pivot_longer(-quarter, names_to = "series", values_to = "value") %>%
  ggplot(aes(x = quarter, y = value, linetype = series)) +
  geom_hline(yintercept = 0, colour = "grey60") +
  geom_line(linewidth = 0.7) +
  scale_x_yearqtr(format = "%Y") +
  labs(title = "Canadian Output Gap",
       subtitle = sample_label, x = "Quarter", y = "% of potential GDP",
       linetype = NULL) +
  theme_minimal() +
  theme(legend.position = "bottom")
print(p_gap)

dir.create("plots", showWarnings = FALSE)
ggsave("plots/5_2A_output_gap.png", p_gap, width = 8, height = 5, dpi = 300)

# ============================================================
# STEPS 4 AND 5: TRANSFORM AND CONSTRUCT LAGS
# ============================================================

eq5 <- eq5_raw %>%
  arrange(quarter) %>%
  mutate(
    dln_c = log(c_real) - dplyr::lag(log(c_real)),
    dln_i = log(i_real) - dplyr::lag(log(i_real)),
    dln_g = log(g_real) - dplyr::lag(log(g_real)),
    dln_x = log(x_real) - dplyr::lag(log(x_real)),
    dln_m = log(m_real) - dplyr::lag(log(m_real)),

    gap_lag1 = dplyr::lag(gap),

    !!!covid_dummy_exprs,

    D_gfc   = as.numeric(quarter >= as.yearqtr("2009 Q1")),
    D_covid = as.numeric(quarter >= as.yearqtr("2020 Q1") &
                         quarter <= as.yearqtr("2021 Q4"))
  )

p_growth <- eq5 %>%
  transmute(
    quarter,
    `dln consumption` = dln_c, `dln investment` = dln_i,
    `dln government`  = dln_g, `dln exports`    = dln_x,
    `dln imports`     = dln_m
  ) %>%
  pivot_longer(-quarter, names_to = "variable", values_to = "value") %>%
  ggplot(aes(x = quarter, y = value)) +
  geom_hline(yintercept = 0, colour = "grey60") +
  geom_line(linewidth = 0.5) +
  scale_x_yearqtr(format = "%Y") +
  facet_wrap(~ variable, ncol = 1, scales = "free_y") +
  labs(title = "GDP Components in Log Differences",
       subtitle = sample_label, x = "Quarter", y = "Quarterly log change") +
  theme_minimal()
print(p_growth)
ggsave("plots/5_2B_components_growth.png", p_growth, width = 8, height = 10, dpi = 300)

# ============================================================
# STEP 3: TEST STATIONARITY (ADF)
# The output gap enters in LEVELS, so it should be stationary.
# ============================================================

adf_p <- function(x) {
  suppressWarnings(adf.test(na.omit(x))$p.value)
}

adf_table <- tibble(
  variable  = c("gap", "log C", "log I", "log G", "log X", "log M"),
  series    = list(eq5$gap, log(eq5$c_real), log(eq5$i_real), log(eq5$g_real),
                   log(eq5$x_real), log(eq5$m_real)),
  enters_as = c("level", rep("log difference", 5))
) %>%
  mutate(
    p_level      = map_dbl(series, adf_p),
    p_difference = map_dbl(series, ~ adf_p(diff(na.omit(.x)))),
    order = case_when(
      p_level < 0.05      ~ "I(0)",
      p_difference < 0.05 ~ "I(1)",
      TRUE                ~ "check"
    )
  ) %>%
  select(-series)

cat("\n===== ADF unit root tests =====\n")
print(adf_table)

# ============================================================
# STEPS 6 AND 7: ESTIMATE WITH OLS AND RUN DIAGNOSTICS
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

rhs <- "gap_lag1 + dln_c + dln_i + dln_g + dln_x + dln_m"

# Model 1: Equation 5 as specified in the course
m_base <- lm(as.formula(paste("gap ~", rhs)), data = eq5)
run_diagnostics(m_base, "Model 1: Equation 5 (course specification)")

# Model 2: plus COVID impulse dummies
m_covid <- lm(as.formula(paste("gap ~", rhs, "+", covid_terms)), data = eq5)
run_diagnostics(m_covid, "Model 2: Equation 5 + COVID dummies")

# ============================================================
# STRUCTURAL BREAK TESTS (course slides)
# ============================================================

m_break_gfc   <- lm(as.formula(paste("gap ~ (", rhs, ") * D_gfc")),   data = eq5)
m_break_covid <- lm(as.formula(paste("gap ~ (", rhs, ") * D_covid")), data = eq5)

cat("\n\n===== Structural break test: Great Recession (2009 Q1 onward) =====\n")
print(summary(m_break_gfc))
print(anova(m_base, m_break_gfc))

cat("\n\n===== Structural break test: COVID window (2020 Q1 to 2021 Q4) =====\n")
print(summary(m_break_covid))
print(anova(m_base, m_break_covid))

# ------------------------------------------------------------
# Residuals of the final model
# ------------------------------------------------------------

# Choose after comparing Models 1 and 2
m_final <- m_covid

resid_df <- tibble(
  quarter  = eq5$quarter[as.integer(names(residuals(m_final)))],
  residual = residuals(m_final)
)

p_resid <- ggplot(resid_df, aes(x = quarter, y = residual)) +
  geom_hline(yintercept = 0, colour = "grey60") +
  geom_line(linewidth = 0.6) +
  geom_point(size = 0.8) +
  scale_x_yearqtr(format = "%Y") +
  labs(title = "Equation 5 Residuals (final model)", x = "Quarter",
       y = "Residual (percentage points)") +
  theme_minimal()
print(p_resid)
ggsave("plots/5_3A_residuals.png", p_resid, width = 8, height = 5, dpi = 300)

acf(resid_df$residual, main = "ACF of Equation 5 residuals (final model)")

coef_table <- bind_rows(
  tibble(model = "1: course spec", term = names(coef(m_base)),  estimate = coef(m_base)),
  tibble(model = "2: + COVID",     term = names(coef(m_covid)), estimate = coef(m_covid))
) %>%
  mutate(estimate = round(estimate, 3)) %>%
  pivot_wider(names_from = model, values_from = estimate)

cat("\n===== Coefficient comparison =====\n")
print(coef_table, n = Inf)
cat("Observations used:", nobs(m_base), "\n")

# ============================================================
# 2026 Q2 NOWCAST
# If the Bank's gap for 2026 Q2 is not yet published, estimate it from
# the ACTUAL 2026 Q2 GDP components (already released) and the 2026 Q1
# gap. Replace with the published value once the October MPR is out.
# ============================================================

q2 <- eq5 %>% filter(quarter == as.yearqtr("2026 Q2"))

gap_q2 <- if (nrow(q2) == 1 && !is.na(q2$gap)) {
  cat("\n2026 Q2 output gap (published):", q2$gap, "\n")
  q2$gap
} else {
  nd <- q2 %>%
    mutate(gap_lag1 = eq5$gap[eq5$quarter == as.yearqtr("2026 Q1")],
           !!!covid_zero)
  est <- as.numeric(predict(m_final, newdata = nd))
  cat("\n2026 Q2 output gap (NOWCAST from actual Q2 components):", round(est, 2), "\n")
  est
}

# ============================================================
# STEP 9: FORECAST 2026 Q3 TO 2027 Q2
#
# x_Q3 = d0 + d1 x_Q2 + d2 dlnC_Q3 + d3 dlnI_Q3 + d4 dlnG_Q3 + d5 dlnX_Q3 - d6 dlnM_Q3
# Q4 uses the Q3 forecast as the lag; 2027 Q1 uses Q4; 2027 Q2 uses 2027 Q1.
#
# The component forecasts are read from forecasts/*.csv, which Equations 1A
# to 4 write when they run (run 01 to 05 first). If any file is missing, the
# Oct 20 values typed in below are used for Q3 and Q4 and 2027 Q1 is skipped.
# The typed-in values come from the team's other equations, run on
# Oct 20, 2026 runs (final models, 9 COVID dummies, log-change tariff and uncertainty; growth = 100 x quarterly log change, as the
# forecast tables in those scripts print it):
#   C: Equation 3 (Model 3)        I: Equation 2 (Model 3)
#   X: Equations 1A and 1B (Model 4), combined by export shares
#   M: Equations 4A and 4B (Model 2), combined by import shares
#   G: no equation in the model; TD Economics forecast (see below)
# The three Q4 scenarios are run together: "lower" uses the lower US AND
# Canadian tariff scenario in every equation, and so on. This assumes the
# two countries' tariffs move together (deal or escalation).
# Note: Equations 1A/1B/4A/4B use balance-of-payments trade by partner
# (StatCan 12-10-0127); this equation uses national-accounts exports and
# imports of goods (36-10-0104). The growth rates are close but not equal.
# If any equation is rerun, update its numbers in the table below.
# ============================================================

# --- INPUTS: component forecasts from the other equations -----------------
# Levels are millions of 2017 C$ (used only to weight US vs non-US trade).
component_forecasts_oct20 <- tribble(
  ~component, ~scenario, ~growth_q3, ~growth_q4,
  # Equation 3, real household consumption (Model 3)
  "C",        "Lower",    0.74,       0.69,
  "C",        "Same",     0.74,       0.66,
  "C",        "Higher",   0.74,       0.61,
  # Equation 2, real business investment (Model 3)
  "I",        "Lower",    1.27,       2.04,
  "I",        "Same",     1.27,       1.99,
  "I",        "Higher",   1.27,       1.89,
  # Equation 1A, real exports to the US (Model 4)
  "X_us",     "Lower",    1.04,       6.75,
  "X_us",     "Same",     1.04,       0.36,
  "X_us",     "Higher",   1.04,     -14.60,
  # Equation 1B, real exports to other countries (Model 4)
  "X_alt",    "Lower",    1.41,      -4.64,
  "X_alt",    "Same",     1.41,       0.64,
  "X_alt",    "Higher",   1.41,      13.00,
  # Equation 4A, real imports from the US (Model 2)
  "M_us",     "Lower",   -0.04,      -0.09,
  "M_us",     "Same",    -0.04,      -1.44,
  "M_us",     "Higher",  -0.04,      -3.13,
  # Equation 4B, real imports from other countries (Model 2)
  "M_alt",    "Lower",    1.27,       0.36,
  "M_alt",    "Same",     1.27,       1.83,
  "M_alt",    "Higher",   1.27,       3.68
)

# Trade levels (2017 C$M) for weighting: 2026 Q2 actual and Q3 forecast,
# from the same script outputs. Q3 forecasts are the same in every scenario.
trade_levels <- tribble(
  ~series, ~level_q2, ~level_q3,
  "X_us",  103027,    104102,    # Equation 1A
  "X_alt",  45388,     46034,    # Equation 1B
  "M_us",   94456,     94419,    # Equation 4A
  "M_alt",  66698,     67553     # Equation 4B
)

# Government final consumption expenditure, % annualized:
# TD Economics, Canadian Economic Outlook forecast table (September 2026),
# "Government expenditure": 2026 Q3 = 2.7, 2026 Q4 = 1.2
# https://economics.td.com/ca-forecast-tables
g_growth_q3 <- 100 * log(1 + 2.7 / 100) / 4
g_growth_q4 <- 100 * log(1 + 1.2 / 100) / 4
# 2027 Q1: same TD table, 2.4% annualized
g_growth_q1 <- 100 * log(1 + 2.4 / 100) / 4
# 2027 Q2: same TD table, 2.3% annualized
g_growth_q2_27 <- 100 * log(1 + 2.3 / 100) / 4
# --------------------------------------------------------------------------

# Read the forecasts saved by Equations 1A to 4 (forecasts/*.csv)
fc_files <- c(C = "eq3.csv", I = "eq2.csv", X_us = "eq1a.csv", X_alt = "eq1b.csv",
              M_us = "eq4a.csv", M_alt = "eq4b.csv")
have_files <- all(file.exists(file.path("forecasts", fc_files)))
if (have_files) {
  fc_long <- bind_rows(lapply(names(fc_files), function(k)
    read_csv(file.path("forecasts", fc_files[[k]]), show_col_types = FALSE) %>%
      mutate(component = k))) %>%
    mutate(scenario = str_to_title(scenario))
  component_forecasts <- fc_long %>%
    mutate(q = recode(quarter, "2026 Q3" = "growth_q3", "2026 Q4" = "growth_q4",
                      "2027 Q1" = "growth_q1", "2027 Q2" = "growth_q2_27")) %>%
    select(component, scenario, q, growth) %>%
    pivot_wider(names_from = q, values_from = growth)
  # 2027 Q1 trade weights: each part's 2026 Q4 level, by scenario
  w_q1 <- fc_long %>%
    filter(quarter == "2026 Q4", component %in% c("X_us", "X_alt", "M_us", "M_alt")) %>%
    select(component, scenario, level) %>%
    pivot_wider(names_from = component, values_from = level) %>%
    transmute(scenario, wx_q1 = X_us / (X_us + X_alt), wm_q1 = M_us / (M_us + M_alt))
  # 2027 Q2 trade weights: each part's 2027 Q1 level, by scenario
  w_q2 <- fc_long %>%
    filter(quarter == "2027 Q1", component %in% c("X_us", "X_alt", "M_us", "M_alt")) %>%
    select(component, scenario, level) %>%
    pivot_wider(names_from = component, values_from = level) %>%
    transmute(scenario, wx_q2 = X_us / (X_us + X_alt), wm_q2 = M_us / (M_us + M_alt))
  cat("\nComponent forecasts read from forecasts/*.csv (2026 Q3 to 2027 Q2)\n")
} else {
  component_forecasts <- component_forecasts_oct20 %>%
    mutate(growth_q1 = NA_real_, growth_q2_27 = NA_real_)
  w_q1 <- tibble(scenario = c("Lower", "Same", "Higher"), wx_q1 = NA_real_, wm_q1 = NA_real_)
  w_q2 <- tibble(scenario = c("Lower", "Same", "Higher"), wx_q2 = NA_real_, wm_q2 = NA_real_)
  cat("\nforecasts/*.csv missing for at least one equation: using the Oct 20 values;",
      "2027 skipped. Run 01 to 05 first.\n")
}

# Combine US and non-US trade into total exports and imports: weighted by
# each part's share of the total in the previous quarter.
lv <- function(series, col) trade_levels[[col]][trade_levels$series == series]
weighted_growth <- function(g_us, g_alt, series_us, series_alt, col) {
  w_us <- lv(series_us, col) / (lv(series_us, col) + lv(series_alt, col))
  w_us * g_us + (1 - w_us) * g_alt
}

inputs_wide <- component_forecasts %>%
  pivot_wider(names_from = component,
              values_from = c(growth_q3, growth_q4, growth_q1, growth_q2_27)) %>%
  left_join(w_q1, by = "scenario") %>%
  left_join(w_q2, by = "scenario") %>%
  mutate(
    x_q2_27 = wx_q2 * growth_q2_27_X_us + (1 - wx_q2) * growth_q2_27_X_alt,
    m_q2_27 = wm_q2 * growth_q2_27_M_us + (1 - wm_q2) * growth_q2_27_M_alt,
    x_q1 = wx_q1 * growth_q1_X_us + (1 - wx_q1) * growth_q1_X_alt,
    m_q1 = wm_q1 * growth_q1_M_us + (1 - wm_q1) * growth_q1_M_alt,
    x_q3 = weighted_growth(growth_q3_X_us, growth_q3_X_alt, "X_us", "X_alt", "level_q2"),
    x_q4 = weighted_growth(growth_q4_X_us, growth_q4_X_alt, "X_us", "X_alt", "level_q3"),
    m_q3 = weighted_growth(growth_q3_M_us, growth_q3_M_alt, "M_us", "M_alt", "level_q2"),
    m_q4 = weighted_growth(growth_q4_M_us, growth_q4_M_alt, "M_us", "M_alt", "level_q3")
  ) %>%
  transmute(scenario,
            c_q3 = growth_q3_C, c_q4 = growth_q4_C,
            i_q3 = growth_q3_I, i_q4 = growth_q4_I,
            c_q1 = growth_q1_C, i_q1 = growth_q1_I,
            c_q2_27 = growth_q2_27_C, i_q2_27 = growth_q2_27_I,
            g_q3 = g_growth_q3, g_q4 = g_growth_q4, g_q1 = g_growth_q1, g_q2_27 = g_growth_q2_27,
            x_q3, x_q4, m_q3, m_q4, x_q1, m_q1, x_q2_27, m_q2_27)

cat("\n===== Equation 5 inputs: quarterly growth, 100 x log change =====\n")
print(inputs_wide %>% mutate(across(-scenario, ~ round(.x, 2))), width = Inf)

# Growth here is already 100 x log change, so divide by 100 (no log(1 + g))
predict_gap <- function(gap_lag, c, i, g, x, m) {
  nd <- tibble(gap_lag1 = gap_lag, dln_c = c / 100, dln_i = i / 100,
               dln_g = g / 100, dln_x = x / 100, dln_m = m / 100,
               !!!covid_zero)
  as.numeric(predict(m_final, newdata = nd))
}

gap_forecast <- inputs_wide %>%
  rowwise() %>%
  mutate(
    gap_q2 = gap_q2,
    gap_q3 = predict_gap(gap_q2, c_q3, i_q3, g_q3, x_q3, m_q3),
    gap_q4 = predict_gap(gap_q3, c_q4, i_q4, g_q4, x_q4, m_q4),
    gap_q1_2027 = predict_gap(gap_q4, c_q1, i_q1, g_q1, x_q1, m_q1),
    gap_q2_2027 = predict_gap(gap_q1_2027, c_q2_27, i_q2_27, g_q2_27, x_q2_27, m_q2_27)
  ) %>%
  ungroup() %>%
  select(scenario, gap_q2, gap_q3, gap_q4, gap_q1_2027, gap_q2_2027)

# Save the gap path for Equations 6 and 7 (forecasts/eq5.csv)
dir.create("forecasts", showWarnings = FALSE)
gap_forecast %>%
  pivot_longer(-scenario, names_to = "q", values_to = "gap") %>%
  mutate(scenario = tolower(scenario),
         quarter = recode(q, gap_q2 = "2026 Q2", gap_q3 = "2026 Q3",
                          gap_q4 = "2026 Q4", gap_q1_2027 = "2027 Q1",
                          gap_q2_2027 = "2027 Q2")) %>%
  select(scenario, quarter, gap) %>%
  filter(!is.na(gap)) %>%
  write_csv(file.path("forecasts", "eq5.csv"))
cat("Saved forecasts/eq5.csv\n")

# For the 3-year projection (09_projection_2029.R): the final model, the
# 2027 Q2 growth of each component by scenario (100 x log change) and the
# sample averages the components return to (log change).
saveRDS(list(model      = m_final,
             covid_zero = covid_zero,
             last       = inputs_wide %>% mutate(scenario = tolower(scenario)) %>%
                            select(scenario, c = c_q2_27, i = i_q2_27, g = g_q2_27,
                                   x = x_q2_27, m = m_q2_27),
             means      = sapply(eq5[c("dln_c", "dln_i", "dln_g", "dln_x", "dln_m")],
                                 mean, na.rm = TRUE)),
        file.path("forecasts", "eq5_model.rds"))

gap_forecast <- gap_forecast %>% mutate(across(-scenario, ~ round(.x, 2)))

cat("\n===== Forecast: output gap (% of potential GDP) =====\n")
cat("gap_q2 = published value or nowcast (see above); Q3 is the same in every scenario\n")
print(gap_forecast, width = Inf)
