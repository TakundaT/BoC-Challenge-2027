#!/usr/bin/env Rscript
# ============================================================
# Risk to the policy recommendation: sustained oil + tariff shocks
# All scenarios START FROM THE SAME POINT (latest actual inflation) and
# diverge afterwards. Shocks are SUSTAINED for SUSTAIN_Q quarters.
# Uses the Eq. 6 specification fit on data/eq6_quarterly.csv.
#
source("PresentationPlotScripts/consistent_plot_style.R")
#
# Run from repo root: source("Risk analysis/risk_scenario_fan.R")
# Output: output/risk_analysis/fig5_risk_fan_sustained.png (+ csv)
# ============================================================
suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(readr); library(ggplot2)
})

INPUT_PATH <- "data/eq6_quarterly.csv"
OUT_DIR    <- "output/risk_analysis"
HORIZON    <- 6      # quarters after the anchor (2026Q2 -> 2027Q4)
SUSTAIN_Q  <- 4      # quarters the shock keeps pushing before it stops

# Sustained shock sizes, per quarter, in percent q/q (edit to calibrate)
OIL_PER_Q     <- 5.0   # Brent keeps rising ~5% a quarter
IMPORT_PER_Q  <- 2.0   # tariff pass-through: import prices +2 pp a quarter
REER_PER_Q    <- -0.5  # CAD weakens 0.5 pp a quarter
SC_PER_Q      <- 0.10  # supply-chain pressure +0.1 GSCPI a quarter

TARGET <- 2; BAND_LO <- 1; BAND_HI <- 3

qdate <- function(x) as.Date(sprintf("%04d-%02d-01", as.integer(substr(x, 1, 4)),
                                     c(1, 4, 7, 10)[as.integer(substr(x, 7, 7))]))
qlab <- function(d) paste0(format(d, "%Y"), "Q", (as.integer(format(d, "%m")) - 1) %/% 3 + 1)

raw <- read_csv(INPUT_PATH, show_col_types = FALSE)
d <- raw %>% mutate(date_q = qdate(quarter)) %>% arrange(date_q) %>%
  mutate(pi_lag1 = lag(pi), gap_lag1 = lag(output_gap),
         dln_oil = 100 * (log(oil_price) - lag(log(oil_price))),
         dln_reer_lag1 = lag(100 * (log(q_real) - lag(log(q_real)))),
         dln_import = 100 * (log(import_price) - lag(log(import_price))))
est <- d %>% select(date_q, pi, pi_lag1, pi_e, gap_lag1, dln_oil, dln_reer_lag1, dln_import, sc) %>% drop_na()
fit <- lm(pi ~ pi_lag1 + pi_e + gap_lag1 + dln_oil + dln_reer_lag1 + dln_import + sc, data = est)
b <- coef(fit)

anchor <- d %>% filter(!is.na(pi)) %>% slice_tail(n = 1)
last_gap <- d %>% filter(!is.na(output_gap)) %>% slice_tail(n = 1) %>% pull(output_gap)
last_pie <- d %>% filter(!is.na(pi_e)) %>% slice_tail(n = 1) %>% pull(pi_e)
last_sc  <- d %>% filter(!is.na(sc)) %>% slice_tail(n = 1) %>% pull(sc)
fut <- seq(anchor$date_q, by = "3 months", length.out = HORIZON + 1)[-1]
on  <- as.numeric(seq_len(HORIZON) <= SUSTAIN_Q)   # shock on/off by quarter

base <- tibble(date_q = fut, pi_e = last_pie, gap_lag1 = last_gap, dln_oil = 0,
               dln_reer_lag1 = 0, dln_import = 0, sc = last_sc)
oil_s <- function(x) mutate(x, dln_oil = OIL_PER_Q * on)
tar_s <- function(x) mutate(x, dln_import = IMPORT_PER_Q * on,
                            dln_reer_lag1 = c(0, REER_PER_Q * on[-HORIZON]),
                            sc = last_sc + cumsum(SC_PER_Q * on))
scn <- bind_rows(
  base %>% mutate(scenario = "Baseline (no new shock)"),
  oil_s(base) %>% mutate(scenario = "Sustained oil shock"),
  tar_s(base) %>% mutate(scenario = "Sustained tariff shock"),
  tar_s(oil_s(base)) %>% mutate(scenario = "Oil + tariff combined")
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
paths <- scn %>% group_by(scenario) %>%
  group_modify(~ mutate(.x, pi_proj = sim(.x, anchor$pi))) %>% ungroup()

# Common starting point: every scenario begins at the latest ACTUAL value
start <- tidyr::expand_grid(date_q = anchor$date_q, scenario = unique(paths$scenario)) %>%
  mutate(pi_proj = anchor$pi)
plot_paths <- bind_rows(start, paths %>% select(date_q, scenario, pi_proj)) %>% arrange(scenario, date_q)

hist <- d %>% filter(!is.na(pi), date_q <= anchor$date_q, date_q >= anchor$date_q - months(24))

dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)
write_csv(plot_paths %>% mutate(quarter = qlab(date_q)),
          file.path(OUT_DIR, "risk_fan_sustained_paths.csv"))

cols <- c("Baseline (no new shock)" = "#333333", "Sustained oil shock" = "#D62728",
          "Sustained tariff shock" = "#9467BD", "Oil + tariff combined" = "#FF7F0E")

p <- ggplot() +
  annotate("rect", xmin = min(hist$date_q), xmax = max(plot_paths$date_q),
           ymin = BAND_LO, ymax = BAND_HI, fill = "grey85", alpha = 0.5) +
  geom_hline(yintercept = TARGET, linetype = "dotted", colour = "grey40") +
  geom_line(data = hist, aes(date_q, pi), colour = "black", linewidth = 1.2) +
  geom_vline(xintercept = anchor$date_q, linetype = "dashed", colour = "grey50") +
  geom_line(data = plot_paths, aes(date_q, pi_proj, colour = scenario), linewidth = 1.3) +
  geom_point(data = plot_paths %>% filter(date_q > anchor$date_q),
             aes(date_q, pi_proj, colour = scenario), size = 2) +
  annotate("text", x = anchor$date_q, y = max(plot_paths$pi_proj) + 0.1,
           label = paste0(qlab(anchor$date_q), " (latest data)"), hjust = 1.05, size = 4) +
  scale_colour_manual(values = cols) +
  scale_x_date(date_breaks = "3 months", labels = qlab) +
  labs(title = "Inflation risk to the policy recommendation",
       subtitle = paste0("All paths start from the latest actual; shocks sustained for ",
                         SUSTAIN_Q, " quarters, then stop. Grey band = 1-3% control range."),
       x = NULL, y = "Inflation, y/y (%)", colour = NULL,
       caption = "Eq. 6 conditional scenarios; not forecasts or causal estimates.") +
  theme_minimal(base_size = 14) +
  theme(legend.position = "top", axis.text.x = element_text(angle = 45, hjust = 1))

ggsave(file.path(OUT_DIR, "fig5_risk_fan_sustained.png"), p, width = 12, height = 6.5, dpi = 300)
message("Done: ", file.path(OUT_DIR, "fig5_risk_fan_sustained.png"))
