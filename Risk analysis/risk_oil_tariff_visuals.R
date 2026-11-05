#!/usr/bin/env Rscript
# ============================================================
# Risk analysis: oil and tariff/import-cost inflation risk visuals
# Uses the Eq. 6 specification:
#   pi_t = b0 + b1 pi_(t-1) + b2 pi_e_t + b3 gap_(t-1) + b4 dln oil_t
#
source("PresentationPlotScripts/consistent_plot_style.R")
#
#          + b5 dln q_(t-1) + b6 dln import_t + b7 sc_t
# Input: data/eq6_quarterly.csv (levels; columns quarter,pi,pi_e,output_gap,
#        oil_price,q_real,import_price,sc). Growth rates = 100*dlog.
# Run from repo root:  source("Risk analysis/risk_oil_tariff_visuals.R")
# Outputs: output/risk_analysis/
# ============================================================

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(readr); library(ggplot2)
  library(sandwich); library(lmtest)
})

INPUT_PATH <- "data/eq6_quarterly.csv"
OUT_DIR    <- "output/risk_analysis"
HORIZON    <- 6

# Shock sizes (growth rates in percent, q/q)
OIL_SHOCK     <- 100 * log(1.20)  # +20% Brent in first projection quarter
OIL_DECAY     <- 0.50
TARIFF_IMPORT <- 3.0              # +3 pp import-price growth
TARIFF_REER   <- -1.0             # -1 pp REER growth (CAD depreciation)
TARIFF_SC     <- 0.20             # +0.2 GSCPI units
TARIFF_DECAY  <- 0.80

qdate <- function(x) {
  yr <- as.integer(substr(x, 1, 4)); q <- as.integer(substr(x, 7, 7))
  as.Date(sprintf("%04d-%02d-01", yr, c(1, 4, 7, 10)[q]))
}
qlab <- function(d) paste0(format(d, "%Y"), "Q", (as.integer(format(d, "%m")) - 1) %/% 3 + 1)
add_q <- function(d, n) seq(d, by = "3 months", length.out = n + 1)[-1]

raw <- read_csv(INPUT_PATH, show_col_types = FALSE)
need <- c("quarter", "pi", "pi_e", "output_gap", "oil_price", "q_real", "import_price", "sc")
if (!all(need %in% names(raw))) {
  stop("Missing columns: ", paste(setdiff(need, names(raw)), collapse = ", "), call. = FALSE)
}

d <- raw %>%
  mutate(date_q = qdate(quarter)) %>%
  arrange(date_q) %>%
  mutate(
    pi_lag1       = lag(pi),
    gap_lag1      = lag(output_gap),
    dln_oil       = 100 * (log(oil_price) - lag(log(oil_price))),
    dln_reer_lag1 = lag(100 * (log(q_real) - lag(log(q_real)))),
    dln_import    = 100 * (log(import_price) - lag(log(import_price)))
  )

est <- d %>%
  select(date_q, pi, pi_lag1, pi_e, gap_lag1, dln_oil, dln_reer_lag1, dln_import, sc) %>%
  drop_na()
message("Estimation sample: ", qlab(min(est$date_q)), " to ", qlab(max(est$date_q)), " (n=", nrow(est), ")")

fit <- lm(pi ~ pi_lag1 + pi_e + gap_lag1 + dln_oil + dln_reer_lag1 + dln_import + sc, data = est)
vc  <- NeweyWest(fit, lag = 4, prewhite = FALSE, adjust = TRUE)
ct  <- coeftest(fit, vcov. = vc)
b   <- coef(fit)

dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)
write_csv(tibble(term = rownames(ct), estimate = ct[, 1], se_hac = ct[, 2], p_hac = ct[, 4]),
          file.path(OUT_DIR, "risk_model_coefficients.csv"))
print(ct)

theme_set(theme_minimal(base_size = 14) + theme(legend.position = "top"))

# ---------------- 1) Sensitivity bars ----------------
sens <- tribble(
  ~driver,                         ~term,           ~unit,
  "Oil +10%",                      "dln_oil",       10,
  "Import prices +1 pp",           "dln_import",    1,
  "REER growth +1 pp (lag)",       "dln_reer_lag1", 1,
  "Supply chain +1 GSCPI",         "sc",            1
) %>%
  mutate(`1-quarter` = b[term] * unit,
         `4-quarter cumulative` = `1-quarter` * sum(b["pi_lag1"]^(0:3))) %>%
  pivot_longer(c(`1-quarter`, `4-quarter cumulative`), names_to = "horizon", values_to = "impact_pp")
write_csv(sens, file.path(OUT_DIR, "sensitivity_table.csv"))

p1 <- ggplot(sens, aes(driver, impact_pp, fill = horizon)) +
  geom_col(position = position_dodge(0.7), width = 0.6) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey45") +
  scale_fill_manual(values = c("1-quarter" = "#4C78A8", "4-quarter cumulative" = "#F58518")) +
  labs(title = "Inflation sensitivity to oil and trade-cost drivers",
       subtitle = "Implied change in y/y inflation from a one-time shock, using Eq. 6 coefficients",
       x = NULL, y = "Inflation impact (pp)", fill = NULL,
       caption = "Conditional model mapping; not causal.")
ggsave(file.path(OUT_DIR, "fig1_sensitivity_bars.png"), p1, width = 11, height = 6, dpi = 300)

# ---------------- 2) Scenario paths ----------------
last_row <- d %>% filter(!is.na(pi)) %>% slice_tail(n = 1)
last_gap <- d %>% filter(!is.na(output_gap)) %>% slice_tail(n = 1) %>% pull(output_gap)
last_pie <- d %>% filter(!is.na(pi_e)) %>% slice_tail(n = 1) %>% pull(pi_e)
last_sc  <- d %>% filter(!is.na(sc)) %>% slice_tail(n = 1) %>% pull(sc)
fut <- add_q(last_row$date_q, HORIZON)
h   <- 0:(HORIZON - 1)

# Baseline: growth rates of oil/import/REER = 0, other drivers held at latest values
base <- tibble(date_q = fut, pi_e = last_pie, gap_lag1 = last_gap, dln_oil = 0,
               dln_reer_lag1 = 0, dln_import = 0, sc = last_sc)
scn <- bind_rows(
  base %>% mutate(scenario = "Baseline"),
  base %>% mutate(dln_oil = OIL_SHOCK * OIL_DECAY^h, scenario = "Oil stress"),
  base %>% mutate(dln_import = TARIFF_IMPORT * TARIFF_DECAY^h,
                  dln_reer_lag1 = c(0, TARIFF_REER * TARIFF_DECAY^h[-HORIZON]),
                  sc = last_sc + TARIFF_SC * TARIFF_DECAY^h,
                  scenario = "Tariff stress")
)

sim <- function(s, pi0) {
  out <- numeric(nrow(s)); lagp <- pi0
  for (i in seq_len(nrow(s))) {
    out[i] <- b["(Intercept)"] + b["pi_lag1"] * lagp + b["pi_e"] * s$pi_e[i] +
      b["gap_lag1"] * s$gap_lag1[i] + b["dln_oil"] * s$dln_oil[i] +
      b["dln_reer_lag1"] * s$dln_reer_lag1[i] + b["dln_import"] * s$dln_import[i] +
      b["sc"] * s$sc[i]
    lagp <- out[i]
  }
  out
}
paths <- scn %>% group_by(scenario) %>% group_modify(~ mutate(.x, pi_proj = sim(.x, last_row$pi))) %>% ungroup()
bp <- paths %>% filter(scenario == "Baseline") %>% select(date_q, pi_base = pi_proj)
paths <- paths %>% left_join(bp, by = "date_q") %>%
  mutate(delta_pp = pi_proj - pi_base, quarter = qlab(date_q))
write_csv(paths, file.path(OUT_DIR, "scenario_paths_oil_tariff.csv"))

cols <- c("Baseline" = "#333333", "Oil stress" = "#D62728", "Tariff stress" = "#9467BD")
xs <- scale_x_date(date_breaks = "3 months", labels = qlab)

p2 <- ggplot(paths, aes(date_q, pi_proj, colour = scenario)) +
  geom_line(linewidth = 1.2) + geom_point(size = 2) + xs +
  scale_colour_manual(values = cols) +
  labs(title = "Inflation scenarios: baseline vs oil and tariff stress",
       subtitle = "6-quarter conditional projection from Eq. 6",
       x = NULL, y = "Projected inflation, y/y (%)", colour = NULL,
       caption = "Baseline: zero growth in oil, import prices and REER; other drivers held at latest values.")
ggsave(file.path(OUT_DIR, "fig2_scenario_paths.png"), p2, width = 11, height = 6, dpi = 300)

p3 <- paths %>% filter(scenario != "Baseline") %>%
  ggplot(aes(date_q, delta_pp, colour = scenario)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey45") +
  geom_line(linewidth = 1.2) + geom_point(size = 2) + xs +
  scale_colour_manual(values = cols) +
  labs(title = "Inflation impact relative to baseline",
       x = NULL, y = "Difference from baseline (pp)", colour = NULL,
       caption = "Scenario-conditioned; not causal.")
ggsave(file.path(OUT_DIR, "fig3_scenario_deltas.png"), p3, width = 11, height = 6, dpi = 300)

# ---------------- 3) Historical contributions ----------------
hist <- est %>% transmute(
  date_q, actual = pi,
  Oil = b["dln_oil"] * dln_oil,
  `Import prices` = b["dln_import"] * dln_import,
  REER = b["dln_reer_lag1"] * dln_reer_lag1,
  `Supply chain` = b["sc"] * sc,
  Expectations = b["pi_e"] * pi_e,
  `Persistence + gap + constant` = b["(Intercept)"] + b["pi_lag1"] * pi_lag1 + b["gap_lag1"] * gap_lag1
)
write_csv(hist, file.path(OUT_DIR, "historical_contributions.csv"))
long <- hist %>% select(-actual) %>% pivot_longer(-date_q, names_to = "channel", values_to = "pp")

p4 <- ggplot(long, aes(date_q, pp, fill = channel)) +
  geom_col(width = 80) +
  geom_line(data = hist, aes(date_q, actual), inherit.aes = FALSE, colour = "black", linewidth = 0.9) +
  scale_x_date(date_breaks = "6 months", labels = qlab) +
  theme(legend.position = "bottom", axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "What has been driving inflation? Contributions by channel",
       subtitle = "Stacked fitted contributions (bars); black line = actual inflation",
       x = NULL, y = "Contribution (pp)", fill = NULL,
       caption = "Accounting decomposition from a linear model; not structural.")
ggsave(file.path(OUT_DIR, "fig4_historical_contributions.png"), p4, width = 12, height = 7, dpi = 300)

message("Done. Outputs in ", OUT_DIR)
