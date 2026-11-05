# ============================================================
# ECON 4N03 - Bank of Canada Governor's Challenge
# Equation 7: Policy reaction function (Taylor rule with smoothing)
#
#   i_t = theta0 + rho i_{t-1} + theta_pi (pi_t - pi*) + theta_x x_t + e_t
#
source("PresentationPlotScripts/consistent_plot_style.R")
#
# i   = Bank of Canada policy rate (target for the overnight rate), %
# pi  = CPI inflation, y/y % change of the quarterly-average CPI
#       (the same definition as Equation 6)
# pi* = 2, the Bank of Canada inflation target (midpoint of 1-3%)
# x   = output gap, % of potential (Bank of Canada MPR estimate,
#       the same series as Equations 5 and 6)
#
# Expected signs: rho between 0 and 1 (the Bank moves gradually);
# theta_pi > 0 (raise rates when inflation is above target);
# theta_x > 0 (raise rates when output is above potential).
# Long-run responses: theta_pi/(1-rho) and theta_x/(1-rho). The Taylor
# principle asks for a long-run inflation response above 1, so the real
# rate rises when inflation rises. Implied neutral nominal rate, when
# pi = pi* and x = 0: theta0/(1-rho).
#
# Same nine steps as the other equations.
# Run from the repository root: source("08_equation_7.R")
# ============================================================

# ------------------------------------------------------------
# DATA SOURCES (every series used in this script)
# ------------------------------------------------------------
# Policy rate: overnight interbank rate, Canada, monthly, % (OECD via FRED,
#   series IRSTCI01CAM156N), averaged to quarters. It tracks the Bank of
#   Canada's target for the overnight rate within a few basis points and is
#   the same series used for the real rate in Equations 2 and 3.
#   Link: https://fred.stlouisfed.org/series/IRSTCI01CAM156N
#   Recent quarters FRED has not yet posted are filled from the Bank of
#   Canada's target for the overnight rate (Valet V39079, daily, averaged to
#   quarters; this Valet series starts only in 2009, so it cannot be the main
#   source). Link: https://www.bankofcanada.ca/valet/observations/V39079/json
# CPI: Statistics Canada table 18-10-0004-01, Canada, All-items,
#   monthly, not seasonally adjusted (2002=100). Quarterly average, then
#   year-over-year % change.
#   Link: https://www150.statcan.gc.ca/t1/tbl1/en/tv.action?pid=1810000401
# CPI-trim (robustness, Model 4): Statistics Canada table 18-10-0256-01,
#   Bank of Canada core measures, Canada, CPI-trim, monthly y/y %,
#   averaged to quarters.
#   Link: https://www150.statcan.gc.ca/t1/tbl1/en/tv.action?pid=1810025601
# Output gap: Bank of Canada MPR estimate, Valet series INDINF_OUTGAPMPR_Q
#   Link: https://www.bankofcanada.ca/valet/observations/INDINF_OUTGAPMPR_Q/json
# FORECAST INPUTS (Step 9), from our own equations (runs of Oct 20-23, 2026):
#   Output gap: Equation 5 final model. Q3 -0.39; Q4 -0.03 / -0.35 / -1.09
#     (lower / same / higher tariffs).
#   Headline inflation: Q3 = 3.05 (StatCan actual); Q4 = Equation 6 main
#     model, 3.03 / 3.06 / 3.09.
#   CPI-trim: Q3 = 1.87 (StatCan actual); Q4 = 07b_equation_6_core.R,
#     2.32 / 2.31 / 2.31.
# Textbook Taylor rule cross-check: neutral real rate 0.75%, the midpoint of
#   the Bank of Canada's estimated nominal neutral range, 2.25% to 3.25%
#   (unchanged from 2025), minus the 2% target.
#   Source: Bank of Canada Staff Analytical Paper 2026-21, "Assessing the US
#   and Canadian neutral rates: 2026 update" (May 2026)
#   https://www.bankofcanada.ca/2026/05/staff-analytical-paper-2026-21/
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

start_q  <- as.yearqtr("1995 Q1")
end_q    <- as.yearqtr("2026 Q2")
pi_star  <- 2

# COVID impulse dummies, 2020 Q2 to 2022 Q2, the same nine as Equations 1A to 6.
covid_q <- seq(as.yearqtr("2020 Q2"), as.yearqtr("2022 Q2"), by = 0.25)
covid_dummies <- paste0("d_", format(covid_q, "%Yq%q"))
covid_dummy_exprs <- setNames(
  lapply(covid_q, function(q) rlang::expr(as.numeric(quarter == !!q))), covid_dummies)
covid_zero  <- setNames(as.list(rep(0, length(covid_dummies))), covid_dummies)
covid_terms <- paste(covid_dummies, collapse = " + ")

# Effective-lower-bound quarters after the financial crisis: the Bank held
# the rate at 0.25% from 2009 Q2 to 2010 Q2, below which a linear rule would
# have prescribed negative rates. One impulse dummy per quarter (Model 3).
elb_q <- seq(as.yearqtr("2009 Q2"), as.yearqtr("2010 Q2"), by = 0.25)
elb_dummies <- paste0("d_", format(elb_q, "%Yq%q"))
elb_dummy_exprs <- setNames(
  lapply(elb_q, function(q) rlang::expr(as.numeric(quarter == !!q))), elb_dummies)
elb_zero  <- setNames(as.list(rep(0, length(elb_dummies))), elb_dummies)
elb_terms <- paste(elb_dummies, collapse = " + ")

dir.create("cansim_cache", showWarnings = FALSE)
options(cansim.cache_path = "cansim_cache")
dir.create("plots", showWarnings = FALSE)
to_quarter <- function(ref_date) as.yearqtr(as.yearmon(substr(ref_date, 1, 7), "%Y-%m"))

# ============================================================
# STEP 1: DATA COLLECTION
# ============================================================

# 1.1 Policy rate
# Main source: FRED overnight rate, monthly -> quarterly average
if (!requireNamespace("quantmod", quietly = TRUE)) stop("Install package: quantmod")
on_xts <- quantmod::getSymbols("IRSTCI01CAM156N", src = "FRED", auto.assign = FALSE)
rate_fred <- tibble(date = zoo::index(on_xts), i = as.numeric(on_xts[, 1])) %>%
  filter(!is.na(i)) %>%
  mutate(quarter = as.yearqtr(date)) %>%
  group_by(quarter) %>% summarise(i = mean(i), months = n(), .groups = "drop") %>%
  filter(months == 3) %>% select(quarter, i)
# Fill-in for recent quarters: Bank of Canada target, daily -> quarterly average
rate_json <- fromJSON(
  "https://www.bankofcanada.ca/valet/observations/V39079/json?start_date=2009-01-01",
  flatten = TRUE)
rate_target <- rate_json$observations %>% as_tibble() %>%
  transmute(date = as.Date(d), i = as.numeric(V39079.v)) %>%
  filter(!is.na(i)) %>%
  mutate(quarter = as.yearqtr(date), month = format(date, "%Y-%m")) %>%
  group_by(quarter) %>%
  summarise(i_target = mean(i), months = n_distinct(month), .groups = "drop") %>%
  filter(months == 3) %>% select(quarter, i_target)
policy_rate <- full_join(rate_fred, rate_target, by = "quarter") %>%
  arrange(quarter) %>%
  mutate(source = ifelse(is.na(i), "BoC target (V39079)", "FRED overnight"),
         i = coalesce(i, i_target))
cat("\nPolicy rate: FRED overnight rate through", format(max(rate_fred$quarter)),
    "; quarters filled from the BoC target:",
    paste(format(policy_rate$quarter[policy_rate$source != "FRED overnight"]), collapse = ", "), "\n")
cat("Largest gap between the two series where both exist (pp):",
    round(max(abs(policy_rate$i - policy_rate$i_target), na.rm = TRUE), 3), "\n")
policy_rate <- policy_rate %>% select(quarter, i)

# 1.2 Headline CPI: quarterly average index -> y/y %
cpi_raw <- get_cansim("18-10-0004-01") %>% clean_names()
cpi_q <- cpi_raw %>%
  filter(geo == "Canada", products_and_product_groups == "All-items") %>%
  mutate(quarter = to_quarter(ref_date)) %>%
  group_by(quarter) %>% summarise(cpi = mean(value), n_m = n(), .groups = "drop") %>%
  filter(n_m == 3) %>% arrange(quarter) %>%
  mutate(pi = 100 * (cpi / dplyr::lag(cpi, 4) - 1)) %>%
  select(quarter, pi)

# 1.3 CPI-trim: monthly y/y % -> quarterly average (robustness only)
trim_raw <- get_cansim("18-10-0256-01") %>% clean_names()
trim_col <- names(trim_raw)[sapply(names(trim_raw), function(cn)
  (is.character(trim_raw[[cn]]) || is.factor(trim_raw[[cn]])) &&
    any(grepl("CPI-trim", trim_raw[[cn]], ignore.case = TRUE)))][1]
trim_lab <- unique(as.character(trim_raw[[trim_col]]))
trim_lab <- trim_lab[grepl("CPI-trim", trim_lab, ignore.case = TRUE)]
if (length(trim_lab) > 1) trim_lab <- trim_lab[grepl("year-over-year", trim_lab, ignore.case = TRUE)]
if (length(trim_lab) != 1) stop("Could not identify a single CPI-trim series")
trim_q <- trim_raw %>%
  filter(geo == "Canada", as.character(.data[[trim_col]]) == trim_lab) %>%
  mutate(quarter = to_quarter(ref_date)) %>%
  group_by(quarter) %>% summarise(pi_trim = mean(value), n_m = n(), .groups = "drop") %>%
  filter(n_m == 3) %>% select(quarter, pi_trim)

# 1.4 Output gap (Bank of Canada MPR estimate)
gap_json <- fromJSON("https://www.bankofcanada.ca/valet/observations/INDINF_OUTGAPMPR_Q/json",
                     flatten = TRUE)
output_gap <- gap_json$observations %>% as_tibble() %>%
  transmute(quarter = as.yearqtr(as.Date(d)), x = as.numeric(INDINF_OUTGAPMPR_Q.v))

# 1.5 Combine
eq7_raw <- tibble(quarter = seq(start_q - 1, end_q, by = 0.25)) %>%
  left_join(policy_rate, by = "quarter") %>%
  left_join(cpi_q, by = "quarter") %>%
  left_join(trim_q, by = "quarter") %>%
  left_join(output_gap, by = "quarter")

cat("\n===== Equation 7 data coverage =====\n")
print(eq7_raw %>% pivot_longer(-quarter) %>% filter(!is.na(value)) %>%
        group_by(variable = name) %>%
        summarise(first = format(min(quarter)), last = format(max(quarter)), n = n()))
print(tail(eq7_raw, 6))

# ============================================================
# STEP 2: PLOT THE DATA
# ============================================================

p_data <- eq7_raw %>% filter(quarter >= start_q) %>%
  transmute(quarter, `Policy rate (%)` = i, `Inflation gap, pi - 2` = pi - pi_star,
            `Output gap (% of potential)` = x) %>%
  pivot_longer(-quarter, names_to = "series", values_to = "value") %>%
  ggplot(aes(quarter, value)) +
  geom_hline(yintercept = 0, colour = "grey60") +
  geom_line(linewidth = 0.6) +
  scale_x_yearqtr(format = "%Y") +
  facet_wrap(~ series, ncol = 1, scales = "free_y") +
  labs(title = "Equation 7 data", x = NULL, y = NULL) + theme_minimal()
print(p_data)
ggsave("plots/7_2A_policy_rule_data.png", p_data, width = 8, height = 9, dpi = 300)

# ============================================================
# STEPS 4 AND 5: TRANSFORM AND CONSTRUCT LAGS
# Everything enters in levels, as in the course specification.
# ============================================================

eq7 <- eq7_raw %>% arrange(quarter) %>%
  mutate(
    i_lag1   = dplyr::lag(i),
    pi_gap   = pi - pi_star,
    trim_gap = pi_trim - pi_star,
    !!!covid_dummy_exprs,
    !!!elb_dummy_exprs,
    D_gfc   = as.numeric(quarter >= as.yearqtr("2009 Q1")),
    D_covid = as.numeric(quarter >= as.yearqtr("2020 Q1") & quarter <= as.yearqtr("2021 Q4"))
  ) %>%
  filter(quarter >= start_q, quarter <= end_q) %>%
  filter(!is.na(i), !is.na(i_lag1), !is.na(pi_gap), !is.na(x))

cat("\nEstimation sample:", format(min(eq7$quarter)), "to", format(max(eq7$quarter)),
    "n =", nrow(eq7), "\n")
cat("The sample ends with the last quarter the Bank has published an output gap for.\n")

# ============================================================
# STEP 3: TEST STATIONARITY (ADF)
# ============================================================

adf_p <- function(x) suppressWarnings(adf.test(na.omit(x))$p.value)
adf_table <- tibble(
  variable = c("policy rate i", "inflation gap", "output gap x", "CPI-trim gap"),
  p_level  = c(adf_p(eq7$i), adf_p(eq7$pi_gap), adf_p(eq7$x), adf_p(eq7$trim_gap)),
  p_difference = c(adf_p(diff(eq7$i)), adf_p(diff(eq7$pi_gap)), adf_p(diff(eq7$x)),
                   adf_p(diff(na.omit(eq7$trim_gap))))
) %>% mutate(order = case_when(p_level < 0.05 ~ "I(0)", p_difference < 0.05 ~ "I(1)", TRUE ~ "check"))
cat("\n===== ADF unit root tests (H0: unit root) =====\n")
print(adf_table %>% mutate(across(where(is.numeric), ~ round(.x, 3))))
cat("Note: the policy rate trends down over 1995 to 2026, so the ADF test may not reject a\n",
    "unit root. The course specification keeps it in levels with its own lag; the check that\n",
    "matters is that the residuals are stationary (printed for each model below).\n")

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

long_run <- function(model, infl_term) {
  b <- coef(model)
  rho <- b[["i_lag1"]]
  tibble(rho = rho,
         long_run_inflation = b[[infl_term]] / (1 - rho),
         long_run_gap       = b[["x"]] / (1 - rho),
         implied_neutral_nominal = b[["(Intercept)"]] / (1 - rho),
         taylor_principle = ifelse(b[[infl_term]] / (1 - rho) > 1, "satisfied", "not satisfied"))
}

diag_rows <- list()
run_diagnostics <- function(model, name, infl_term = "pi_gap") {
  cat("\n\n==================== ", name, " ====================\n", sep = "")
  print(summary(model))
  bg1 <- bgtest(model, order = 1); bg4 <- bgtest(model, order = 4); bp <- bptest(model)
  cat("\n--- Breusch-Godfrey 1 lag p =", round(bg1$p.value, 3),
      "| 4 lags p =", round(bg4$p.value, 3),
      "| Breusch-Pagan p =", round(bp$p.value, 3), "(below 0.05 = problem)\n")
  cat("--- Variance inflation factors (above 10 = concern) ---\n")
  vifs <- vif_manual(model); print(round(vifs[!grepl("^d_", names(vifs))], 2))
  cat("--- Residual ADF p-value (below 0.05 = residuals stationary, regression balanced):",
      round(adf_p(residuals(model)), 3), "\n")
  cat("--- Newey-West (HAC) standard errors ---\n")
  print(coeftest(model, vcov = NeweyWest(model, lag = 4, prewhite = FALSE)))
  fails <- bg1$p.value < 0.05 || bg4$p.value < 0.05 || bp$p.value < 0.05
  cat(if (fails) ">>> A diagnostic fails at 5%: report the NEWEY-WEST standard errors.\n"
      else ">>> All diagnostics pass at 5%: report the ordinary OLS standard errors.\n")
  cat("--- Long-run responses ---\n")
  lr <- long_run(model, infl_term); print(lr %>% mutate(across(where(is.numeric), ~ round(.x, 3))))
  n_obs <- length(residuals(model)); adj <- summary(model)$adj.r.squared; aic <- AIC(model)
  diag_rows[[name]] <<- tibble(model = name, n = n_obs,
                               adj_r2 = adj, AIC = aic,
                               bg1_p = bg1$p.value, bg4_p = bg4$p.value, bp_p = bp$p.value) %>%
    bind_cols(lr)
}

rhs <- "i_lag1 + pi_gap + x"

# Model 1: Equation 7 as specified in the course
m_base <- lm(as.formula(paste("i ~", rhs)), data = eq7)
run_diagnostics(m_base, "Model 1: course specification")

# Model 2: plus the nine COVID impulse dummies (as Equations 1A to 6)
m_covid <- lm(as.formula(paste("i ~", rhs, "+", covid_terms)), data = eq7)
run_diagnostics(m_covid, "Model 2: + COVID dummies")

# Model 3: Model 2 plus impulse dummies for the post-crisis lower bound
#   (2009 Q2 to 2010 Q2), when the rate could not follow the rule below 0.25%.
#   The COVID dummies already cover the 2020 to 2022 lower-bound quarters.
m_elb <- lm(as.formula(paste("i ~", rhs, "+", covid_terms, "+", elb_terms)), data = eq7)
run_diagnostics(m_elb, "Model 3: + COVID and lower-bound dummies")

# Model 4 (robustness): Model 3 with CPI-trim instead of headline inflation.
#   The Bank watches core measures to look through one-off price shocks
#   such as oil (see 07b_equation_6_core.R).
eq7_trim <- eq7 %>% filter(!is.na(trim_gap))
m_trim <- lm(as.formula(paste("i ~ i_lag1 + trim_gap + x +", covid_terms, "+", elb_terms)),
             data = eq7_trim)
run_diagnostics(m_trim, "Model 4: CPI-trim (robustness)", infl_term = "trim_gap")

cat("\n\n===== Model comparison (p-values; below 0.05 = problem) =====\n")
print(bind_rows(diag_rows) %>% mutate(across(where(is.numeric), ~ round(.x, 3))), width = Inf)

# ============================================================
# STRUCTURAL BREAK TESTS (course slides), on the course specification
# ============================================================

m_break_gfc   <- lm(as.formula(paste("i ~ (", rhs, ") * D_gfc")),   data = eq7)
m_break_covid <- lm(as.formula(paste("i ~ (", rhs, ") * D_covid")), data = eq7)
cat("\n\n===== Structural break test: Great Recession (2009 Q1 onward) =====\n")
print(anova(m_base, m_break_gfc))
cat("\n===== Structural break test: COVID window (2020 Q1 to 2021 Q4) =====\n")
print(anova(m_base, m_break_covid))

# ------------------------------------------------------------
# Fitted vs actual policy rate. Choose the final model after comparing
# Models 1 to 3 (Model 4 is robustness only).
# ------------------------------------------------------------
m_final <- m_elb

fit_df <- tibble(quarter = eq7$quarter, Actual = eq7$i, Fitted = fitted(m_final)) %>%
  pivot_longer(-quarter)
p_fit <- ggplot(fit_df, aes(quarter, value, linetype = name)) +
  geom_line(linewidth = 0.6) + scale_x_yearqtr(format = "%Y") +
  labs(title = "Policy rate: actual vs Equation 7 fitted", x = NULL, y = "%", linetype = NULL) +
  theme_minimal() + theme(legend.position = "bottom")
print(p_fit)
ggsave("plots/7_7A_fitted.png", p_fit, width = 8, height = 5, dpi = 300)

# ============================================================
# STEP 8: INTERPRETATION (printed above)
#   rho: how much of last quarter's rate carries over.
#   theta_pi, theta_x: the immediate response to inflation and the gap;
#   divide by (1 - rho) for the long-run response.
# ============================================================

# ============================================================
# STEP 9: FORECAST 2026 Q3 TO 2027 Q2 BY TARIFF SCENARIO
# Q3 uses the actual Q2 policy rate as the lag; Q4 uses the actual Q3
# rate if all three months are published (otherwise the Q3 prediction);
# 2027 Q1 uses the actual 2026 Q4 average after the Oct 28 hike (2.42%);
# 2027 Q2 uses the 2027 Q1 prediction.
# The result is the rate the Bank's past behaviour implies, which we
# compare with our recommendation.
# ============================================================

# Inputs are read from the files the other equations save when they run:
#   forecasts/eq5.csv (output gap, 06_equation_5.R),
#   forecasts/eq6.csv (headline inflation, selected model, 07e_equation_6_selected_path.R),
#   results/eq6/core_forecasts.csv (CPI-trim, 07b_equation_6_core.R).
# If any is missing, the Oct 20-23 values typed in below are used (2026 Q3
# and Q4 only).
f5 <- "forecasts/eq5.csv"; f6 <- "forecasts/eq6.csv"; f6c <- "results/eq6/core_forecasts.csv"
if (all(file.exists(c(f5, f6, f6c)))) {
  g5 <- read_csv(f5, show_col_types = FALSE) %>% transmute(scenario, quarter, x = gap)
  p6 <- read_csv(f6, show_col_types = FALSE) %>% transmute(scenario, quarter, pi)
  t6 <- read_csv(f6c, show_col_types = FALSE) %>% filter(model == "cpi_trim") %>%
    transmute(scenario, quarter, pi_trim = value)
  scen <- g5 %>% inner_join(p6, by = c("scenario", "quarter")) %>%
    inner_join(t6, by = c("scenario", "quarter")) %>%
    filter(quarter %in% c("2026 Q3", "2026 Q4", "2027 Q1", "2027 Q2"))
  cat("\nEquation 7 inputs read from", f5, ",", f6, "and", f6c, "\n")
} else {
  cat("\nForecast files missing: using the Oct 20-23 values (2026 Q3 and Q4 only).",
      "Run 01 to 07b first for 2027 Q1.\n")
  scen <- tribble(
    ~scenario, ~quarter,  ~pi,  ~pi_trim, ~x,
    "lower",   "2026 Q3", 3.05, 1.87, -0.39,
    "lower",   "2026 Q4", 3.03, 2.32, -0.03,
    "same",    "2026 Q3", 3.05, 1.87, -0.39,
    "same",    "2026 Q4", 3.06, 2.31, -0.35,
    "higher",  "2026 Q3", 3.05, 1.87, -0.39,
    "higher",  "2026 Q4", 3.09, 2.31, -1.09)
}
scen <- scen %>% mutate(quarter = as.yearqtr(quarter), pi_gap = pi - pi_star,
                        trim_gap = pi_trim - pi_star)
print(scen %>% mutate(quarter = format(quarter, "%Y Q%q")) %>%
        select(scenario, quarter, pi, pi_trim, x) %>% mutate(across(where(is.numeric), ~ round(.x, 2))))

i_q2 <- policy_rate$i[policy_rate$quarter == as.yearqtr("2026 Q2")]
i_q3 <- policy_rate$i[policy_rate$quarter == as.yearqtr("2026 Q3")]
# 2026 Q4 average policy rate, now known: the Bank raised its target from
# 2.25% to 2.50% on Oct 28, 2026, effective Oct 29 (28 days at 2.25%, 64 at
# 2.50%). https://www.bankofcanada.ca/2026/10/fad-press-release-2026-10-28/
i_q4_known <- 2.25 * 28 / 92 + 2.50 * 64 / 92
current_rate <- 2.50
if (length(i_q2) != 1) stop("2026 Q2 policy rate not available")
cat("\nPolicy rate, 2026 Q2 average:", round(i_q2, 3),
    if (length(i_q3) == 1) paste("| 2026 Q3 average:", round(i_q3, 3)) else "| 2026 Q3 not complete", "\n")

predict_path <- function(model, label) {
  bind_rows(lapply(unique(scen$scenario), function(s) {
    path <- scen %>% filter(scenario == s) %>% arrange(quarter)
    prev <- i_q2; out <- numeric(nrow(path))
    for (j in seq_len(nrow(path))) {
      nd <- bind_cols(path[j, ], as_tibble(covid_zero), as_tibble(elb_zero)); nd$i_lag1 <- prev
      out[j] <- as.numeric(predict(model, newdata = nd))
      prev <- if (j == 1 && length(i_q3) == 1) i_q3 else if (j == 2) i_q4_known else out[j]
    }
    tibble(model = label, scenario = s, quarter = path$quarter, rule_rate = out)
  }))
}
fc <- bind_rows(
  predict_path(m_base,  "Model 1 (course)"),
  predict_path(m_covid, "Model 2 (+COVID)"),
  predict_path(m_elb,   "Model 3 (+COVID, ELB)"),
  predict_path(m_trim,  "Model 4 (CPI-trim)"))

# Textbook Taylor (1993) rule, no smoothing: i = r* + pi + 0.5(pi - 2) + 0.5 x
r_star <- 0.75
taylor <- scen %>% transmute(
  scenario, quarter,
  `Taylor, headline` = r_star + pi + 0.5 * pi_gap + 0.5 * x,
  `Taylor, CPI-trim` = r_star + pi_trim + 0.5 * trim_gap + 0.5 * x) %>%
  pivot_longer(c(`Taylor, headline`, `Taylor, CPI-trim`), names_to = "model", values_to = "rule_rate")

all_fc <- bind_rows(fc, taylor) %>%
  mutate(vs_current_bp = round(100 * (rule_rate - current_rate)))
write_csv(all_fc %>% mutate(quarter = format(quarter, "%Y Q%q")), "eq7_forecasts.csv")

cat("\n===== Equation 7: policy rate implied by each rule, % (current rate 2.50% since Oct 29) =====\n")
print(all_fc %>% transmute(model, scenario, quarter = format(quarter, "%Y Q%q"),
                           rule_rate = round(rule_rate, 2)) %>%
        pivot_wider(names_from = quarter, values_from = rule_rate), width = Inf)
cat("\n===== Rule rate minus the current 2.50%, basis points (2026 Q4 to 2027 Q2) =====\n")
print(all_fc %>% filter(quarter >= as.yearqtr("2026 Q4")) %>%
        transmute(model, quarter = format(quarter, "%Y Q%q"), scenario, vs_current_bp) %>%
        pivot_wider(names_from = scenario, values_from = vs_current_bp), width = Inf, n = Inf)

# Long-run destination of the final rule: where the rate settles once the
# Bank has fully adjusted, holding each quarter's inflation and gap fixed.
#   i_LR = neutral + [theta_pi/(1-rho)](pi - 2) + [theta_x/(1-rho)] x
# Two neutral rates: the rule's own implied value, theta0/(1-rho), and the
# Bank of Canada's 2026 neutral-range midpoint, 2.75% (Staff Analytical
# Paper 2026-21, May 2026: 2.25% to 3.25%).
# https://www.bankofcanada.ca/2026/05/staff-analytical-paper-2026-21/
bf <- coef(m_final); rho_f <- bf[["i_lag1"]]
lr_pi <- bf[["pi_gap"]] / (1 - rho_f); lr_x <- bf[["x"]] / (1 - rho_f)
neutral_rule <- bf[["(Intercept)"]] / (1 - rho_f)
lr <- scen %>% filter(quarter >= as.yearqtr("2026 Q4")) %>%
  transmute(scenario, quarter = format(quarter, "%Y Q%q"),
            `rule's own neutral` = neutral_rule + lr_pi * pi_gap + lr_x * x,
            `BoC neutral 2.75%`  = 2.75 + lr_pi * pi_gap + lr_x * x)
cat(sprintf("\n===== Long-run destination of the final rule, %% (rule's own neutral %.2f%%; long-run responses: inflation %.2f, gap %.2f) =====\n",
            neutral_rule, lr_pi, lr_x))
print(lr %>% mutate(across(where(is.numeric), ~ round(.x, 2))), width = Inf, n = Inf)
cat("The inflation response is not significant on its own; treat these as a direction, not a target.\n")
dir.create("forecasts", showWarnings = FALSE)
# For the 3-year projection (09_projection_2029.R)
saveRDS(list(model = m_final, covid_zero = covid_zero, elb_zero = elb_zero,
             i_q3 = if (length(i_q3) == 1) i_q3 else NA_real_, i_q4 = i_q4_known),
        file.path("forecasts", "eq7_model.rds"))
write_csv(all_fc %>% mutate(quarter = format(quarter, "%Y Q%q")), file.path("forecasts", "eq7.csv"))
cat("\nForecasts saved to eq7_forecasts.csv; plots saved to plots/7_*.png\n")
