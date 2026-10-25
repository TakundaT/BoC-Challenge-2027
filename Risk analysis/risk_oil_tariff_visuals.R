#!/usr/bin/env Rscript

suppressPackageStartupMessages({
  library(tidyverse)
  library(lubridate)
  library(sandwich)
  library(lmtest)
})

# ============================================================
# Risk analysis (no CCUI): inflation risk visuals from Eq. 6-style model
# Produces:
#   1) inflation sensitivity bars (1Q + 4Q impact)
#   2) scenario paths (baseline / oil stress / tariff stress)
#   3) historical contribution decomposition (approximate)
#
# Place this script under: Risk analysis/
# Run from repo root:
#   Rscript "Risk analysis/risk_oil_tariff_visuals.R"
#
# Notes:
# - This script auto-detects likely column names in data/eq6_quarterly.csv.
# - It is robust to minor naming differences (oil/brent/import/reer/gscpi/pi).
# - If a required variable is missing, the script stops with a clear message.
# ============================================================

# -------------------------
# Config
# -------------------------
INPUT_PATH <- "data/eq6_quarterly.csv"
OUT_DIR <- "output/risk_analysis"
HORIZON <- 6

# Shock sizes (edit if needed)
OIL_SHOCK_LOG <- log(1.20)      # +20% oil level shock at t+1
OIL_DECAY <- 0.50               # geometric decay each quarter

TARIFF_IMP_SHOCK <- 0.030       # +3.0% q/q import-price growth equivalent
TARIFF_REER_SHOCK <- -0.010     # -1.0% q/q REER growth equivalent (adverse)
TARIFF_GSCPI_SHOCK <- 0.20      # +0.20 units in supply-chain pressure proxy
TARIFF_DECAY <- 0.80

# -------------------------
# Helpers
# -------------------------
stop_missing <- function(cols) {
  stop(
    paste0(
      "Missing required columns: ", paste(cols, collapse = ", "),
      "\nCheck data/eq6_quarterly.csv and update name mapping in script."
    ),
    call. = FALSE
  )
}

first_existing <- function(candidates, names_vec) {
  hit <- candidates[candidates %in% names_vec]
  if (length(hit) == 0) return(NA_character_)
  hit[1]
}

safe_date <- function(x) {
  # Accepts Date, YYYY-MM-DD, YYYYQ#
  if (inherits(x, "Date")) return(x)
  x <- as.character(x)
  if (grepl("^\\d{4}-\\d{2}-\\d{2}$", x[1])) return(as.Date(x))
  if (grepl("^\\d{4}Q[1-4]$", x[1])) {
    yr <- as.integer(substr(x, 1, 4))
    q <- as.integer(substr(x, 6, 6))
    m <- c(1, 4, 7, 10)[q]
    return(as.Date(sprintf("%04d-%02d-01", yr, m)))
  }
  stop("Could not parse date/quarter column.", call. = FALSE)
}

quarter_label <- function(d) {
  paste0(year(d), "Q", quarter(d))
}

impact_path <- function(beta, shock_vec) {
  # direct contribution path = beta * shock_t
  beta * shock_vec
}

# -------------------------
# Read + map columns
# -------------------------
if (!file.exists(INPUT_PATH)) {
  stop(paste0("Input file not found: ", INPUT_PATH), call. = FALSE)
}

df0 <- readr::read_csv(INPUT_PATH, show_col_types = FALSE)

nm <- names(df0)

date_col <- first_existing(c("date", "quarter", "qdate", "obs_date"), nm)
pi_col <- first_existing(c("pi", "pi_headline", "headline_pi", "inflation", "cpi_yoy"), nm)
pi_lag_col <- first_existing(c("pi_lag1", "pi_l1", "l1_pi"), nm)
exp_col <- first_existing(c("pi_e", "pi_expectations", "exp_infl_1y", "infl_exp_1y"), nm)
gap_lag_col <- first_existing(c("gap_lag1", "gap_l1", "output_gap_lag1", "ygap_l1"), nm)
oil_col <- first_existing(c("dln_oil", "dln_brent", "dln_oil_t", "dln_brent_t"), nm)
reer_lag_col <- first_existing(c("dln_q_lag1", "dln_reer_lag1", "dln_q_l1", "dln_reer_l1"), nm)
imp_col <- first_existing(c("dln_import", "dln_import_t", "dln_import_price", "dln_m"), nm)
sc_col <- first_existing(c("sc_t", "gscpi", "supply_chain", "sc"), nm)

required <- c(date_col, pi_col, exp_col, gap_lag_col, oil_col, reer_lag_col, imp_col, sc_col)
if (any(is.na(required))) {
  missing <- c(
    if (is.na(date_col)) "date/quarter",
    if (is.na(pi_col)) "inflation",
    if (is.na(exp_col)) "inflation expectations",
    if (is.na(gap_lag_col)) "lagged output gap",
    if (is.na(oil_col)) "oil/brent growth",
    if (is.na(reer_lag_col)) "lagged REER growth",
    if (is.na(imp_col)) "import-price growth",
    if (is.na(sc_col)) "supply-chain proxy"
  )
  stop_missing(missing)
}

# Build lagged inflation if not present
if (is.na(pi_lag_col)) {
  message("No lagged inflation column found; creating pi_lag1 from inflation series.")
  df0 <- df0 %>%
    mutate(.date_tmp = safe_date(.data[[date_col]])) %>%
    arrange(.date_tmp) %>%
    mutate(pi_lag1 = lag(.data[[pi_col]], 1)) %>%
    select(-.date_tmp)
  pi_lag_col <- "pi_lag1"
}

# Canonical modeling frame
model_df <- df0 %>%
  mutate(date_q = safe_date(.data[[date_col]])) %>%
  arrange(date_q) %>%
  transmute(
    date_q,
    pi = .data[[pi_col]],
    pi_lag1 = .data[[pi_lag_col]],
    pi_e = .data[[exp_col]],
    gap_lag1 = .data[[gap_lag_col]],
    dln_oil = .data[[oil_col]],
    dln_reer_lag1 = .data[[reer_lag_col]],
    dln_import = .data[[imp_col]],
    sc_t = .data[[sc_col]]
  ) %>%
  drop_na()

if (nrow(model_df) < 20) {
  stop("Too few complete observations after NA removal.", call. = FALSE)
}

# -------------------------
# Estimate Eq.6-style model
# -------------------------
fit <- lm(
  pi ~ pi_lag1 + pi_e + gap_lag1 + dln_oil + dln_reer_lag1 + dln_import + sc_t,
  data = model_df
)

hac_vcov <- sandwich::NeweyWest(fit, lag = 4, prewhite = FALSE, adjust = TRUE)
hac_ct <- lmtest::coeftest(fit, vcov. = hac_vcov)

dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)

# Save coefficients table
coef_tbl <- tibble(
  term = rownames(hac_ct),
  estimate = hac_ct[, 1],
  std_error_hac = hac_ct[, 2],
  statistic = hac_ct[, 3],
  p_value_hac = hac_ct[, 4]
)
readr::write_csv(coef_tbl, file.path(OUT_DIR, "inflation_risk_model_coefficients.csv"))

# -------------------------
# 1) Sensitivity bar chart (1Q and 4Q)
# -------------------------
b <- coef(fit)
b_pi_lag <- unname(b["pi_lag1"])
if (is.na(b_pi_lag)) b_pi_lag <- 0

# unit shocks for sensitivity display
shock_defs <- tribble(
  ~driver,         ~term,            ~shock_unit,
  "Oil (dln_oil)", "dln_oil",        0.10,   # +10% log-change approx
  "Import prices", "dln_import",     0.01,   # +1 pp q/q growth
  "REER lagged",   "dln_reer_lag1",  0.01,   # +1 pp q/q growth
  "Supply chain",  "sc_t",           1.00    # +1 unit
)

sens <- shock_defs %>%
  rowwise() %>%
  mutate(
    beta = unname(b[term]),
    impact_1q = beta * shock_unit,
    impact_4q = impact_1q * sum(b_pi_lag^(0:3))
  ) %>%
  ungroup() %>%
  pivot_longer(c(impact_1q, impact_4q), names_to = "horizon", values_to = "impact_pp") %>%
  mutate(
    horizon = recode(horizon, impact_1q = "1-quarter", impact_4q = "4-quarter cumulative")
  )

readr::write_csv(sens, file.path(OUT_DIR, "inflation_sensitivity_table.csv"))

p1 <- ggplot(sens, aes(x = driver, y = impact_pp, fill = horizon)) +
  geom_col(position = position_dodge(width = 0.7), width = 0.6) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey45") +
  scale_fill_manual(values = c("1-quarter" = "#4C78A8", "4-quarter cumulative" = "#F58518")) +
  labs(
    title = "Inflation sensitivity to key risk drivers",
    subtitle = "Impacts computed from Eq.6-style coefficients",
    x = NULL,
    y = "Implied inflation impact (pp)",
    fill = NULL,
    caption = "Conditional model mapping; not causal effects."
  ) +
  theme_minimal(base_size = 14) +
  theme(legend.position = "top")

ggsave(file.path(OUT_DIR, "fig1_inflation_sensitivity_bars.png"), p1, width = 11, height = 6, dpi = 300)

# -------------------------
# 2) Scenario paths (baseline / oil stress / tariff stress)
# -------------------------
last <- model_df %>% slice_tail(n = 1)

future_dates <- seq(last$date_q %m+% months(3), by = "3 months", length.out = HORIZON)

# baseline exogenous path = hold at last observed values
base_exog <- tibble(
  date_q = future_dates,
  pi_e = rep(last$pi_e, HORIZON),
  gap_lag1 = rep(last$gap_lag1, HORIZON),
  dln_oil = rep(last$dln_oil, HORIZON),
  dln_reer_lag1 = rep(last$dln_reer_lag1, HORIZON),
  dln_import = rep(last$dln_import, HORIZON),
  sc_t = rep(last$sc_t, HORIZON)
)

# shocks
oil_shock <- OIL_SHOCK_LOG * (OIL_DECAY^(0:(HORIZON - 1)))
tariff_shock_imp <- TARIFF_IMP_SHOCK * (TARIFF_DECAY^(0:(HORIZON - 1)))
tariff_shock_reer <- TARIFF_REER_SHOCK * (TARIFF_DECAY^(0:(HORIZON - 1)))
tariff_shock_sc <- TARIFF_GSCPI_SHOCK * (TARIFF_DECAY^(0:(HORIZON - 1)))

scn_base <- base_exog %>% mutate(scenario = "Baseline")
scn_oil <- base_exog %>%
  mutate(
    dln_oil = dln_oil + oil_shock,
    scenario = "Oil stress"
  )
scn_tariff <- base_exog %>%
  mutate(
    dln_import = dln_import + tariff_shock_imp,
    dln_reer_lag1 = dln_reer_lag1 + tariff_shock_reer,
    sc_t = sc_t + tariff_shock_sc,
    scenario = "Tariff stress"
  )

scenarios <- bind_rows(scn_base, scn_oil, scn_tariff)

simulate_path <- function(scn_df, b, pi0) {
  out <- numeric(nrow(scn_df))
  lag_pi <- pi0
  for (i in seq_len(nrow(scn_df))) {
    row <- scn_df[i, ]
    pred <- b["(Intercept)"] +
      b["pi_lag1"] * lag_pi +
      b["pi_e"] * row$pi_e +
      b["gap_lag1"] * row$gap_lag1 +
      b["dln_oil"] * row$dln_oil +
      b["dln_reer_lag1"] * row$dln_reer_lag1 +
      b["dln_import"] * row$dln_import +
      b["sc_t"] * row$sc_t
    out[i] <- pred
    lag_pi <- pred
  }
  out
}

pi0 <- last$pi

scn_paths <- scenarios %>%
  group_by(scenario) %>%
  arrange(date_q, .by_group = TRUE) %>%
  mutate(pi_proj = simulate_path(cur_data(), b, pi0)) %>%
  ungroup()

# baseline deltas
base_path <- scn_paths %>% filter(scenario == "Baseline") %>% select(date_q, pi_base = pi_proj)

scn_paths <- scn_paths %>%
  left_join(base_path, by = "date_q") %>%
  mutate(delta_vs_base = pi_proj - pi_base,
         quarter = quarter_label(date_q))

readr::write_csv(scn_paths, file.path(OUT_DIR, "inflation_scenario_paths_oil_tariff.csv"))

p2 <- ggplot(scn_paths, aes(x = date_q, y = pi_proj, color = scenario)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2) +
  scale_color_manual(values = c("Baseline" = "#333333", "Oil stress" = "#D62728", "Tariff stress" = "#9467BD")) +
  scale_x_date(date_labels = "%YQ%q", date_breaks = "3 months") +
  labs(
    title = "Inflation scenarios: baseline vs oil and tariff stress",
    subtitle = "6-quarter conditional projection",
    x = "Quarter",
    y = "Projected inflation (y/y, %)",
    color = NULL,
    caption = "Other regressors held at latest observed values; scenario-conditioned, not causal."
  ) +
  theme_minimal(base_size = 14) +
  theme(legend.position = "top")

ggsave(file.path(OUT_DIR, "fig2_inflation_scenario_paths.png"), p2, width = 11, height = 6, dpi = 300)

p3 <- scn_paths %>%
  filter(scenario != "Baseline") %>%
  ggplot(aes(x = date_q, y = delta_vs_base, color = scenario)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey45") +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2) +
  scale_color_manual(values = c("Oil stress" = "#D62728", "Tariff stress" = "#9467BD")) +
  scale_x_date(date_labels = "%YQ%q", date_breaks = "3 months") +
  labs(
    title = "Inflation impact relative to baseline",
    subtitle = "Difference view improves readability of risk effects",
    x = "Quarter",
    y = "Difference from baseline (pp)",
    color = NULL,
    caption = "Conditional scenario deltas from Eq.6-style mapping."
  ) +
  theme_minimal(base_size = 14) +
  theme(legend.position = "top")

ggsave(file.path(OUT_DIR, "fig3_inflation_scenario_deltas.png"), p3, width = 11, height = 6, dpi = 300)

# -------------------------
# 3) Historical contribution decomposition (approximate)
# -------------------------
hist_df <- model_df %>%
  mutate(
    contrib_oil = b["dln_oil"] * dln_oil,
    contrib_import = b["dln_import"] * dln_import,
    contrib_reer = b["dln_reer_lag1"] * dln_reer_lag1,
    contrib_sc = b["sc_t"] * sc_t,
    contrib_expectations = b["pi_e"] * pi_e,
    contrib_inertia_gap = b["pi_lag1"] * pi_lag1 + b["gap_lag1"] * gap_lag1,
    fitted = fitted(fit),
    residual = pi - fitted
  ) %>%
  select(
    date_q, pi,
    starts_with("contrib_"),
    fitted, residual
  )

readr::write_csv(hist_df, file.path(OUT_DIR, "inflation_historical_contributions.csv"))

plot_df <- hist_df %>%
  select(date_q, contrib_oil, contrib_import, contrib_reer, contrib_sc, contrib_expectations, contrib_inertia_gap) %>%
  pivot_longer(-date_q, names_to = "channel", values_to = "value") %>%
  mutate(channel = recode(
    channel,
    contrib_oil = "Oil",
    contrib_import = "Import prices",
    contrib_reer = "REER",
    contrib_sc = "Supply chain",
    contrib_expectations = "Expectations",
    contrib_inertia_gap = "Inertia + output gap"
  ))

actual_line <- hist_df %>% select(date_q, pi)

p4 <- ggplot(plot_df, aes(x = date_q, y = value, fill = channel)) +
  geom_area(alpha = 0.75, position = "stack") +
  geom_line(data = actual_line, aes(x = date_q, y = pi), inherit.aes = FALSE, color = "black", linewidth = 0.9) +
  scale_x_date(date_labels = "%YQ%q", date_breaks = "6 months") +
  labs(
    title = "Historical inflation contributions by channel (approximate)",
    subtitle = "Stacked fitted contributions; black line is actual inflation",
    x = "Quarter",
    y = "Contribution to inflation (pp)",
    fill = NULL,
    caption = "Accounting decomposition from linear model terms; not a structural identification."
  ) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "bottom")

ggsave(file.path(OUT_DIR, "fig4_historical_contributions.png"), p4, width = 12, height = 7, dpi = 300)

# -------------------------
# Brief markdown summary
# -------------------------
summary_md <- c(
  "# Risk analysis outputs (oil and tariff focus)",
  "",
  paste0("Generated: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")),
  "",
  "## Files",
  "- `inflation_risk_model_coefficients.csv`",
  "- `inflation_sensitivity_table.csv`",
  "- `inflation_scenario_paths_oil_tariff.csv`",
  "- `inflation_historical_contributions.csv`",
  "- `fig1_inflation_sensitivity_bars.png`",
  "- `fig2_inflation_scenario_paths.png`",
  "- `fig3_inflation_scenario_deltas.png`",
  "- `fig4_historical_contributions.png`",
  "",
  "## Notes",
  "- Model uses Eq.6-style linear inflation equation and latest available sample in `data/eq6_quarterly.csv`.",
  "- Scenarios are conditional and illustrative; they are not causal estimates.",
  "- Shock sizes are defined at the top of the script and can be edited for policy calibration."
)

writeLines(summary_md, con = file.path(OUT_DIR, "README_risk_analysis.md"))

message("Done. Outputs written to: ", OUT_DIR)
