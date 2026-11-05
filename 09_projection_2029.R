# ============================================================
# ECON 4N03 - Bank of Canada Governor's Challenge
# 09: Three-year projection, 2026 Q3 to 2029 Q2, quarterly:
#     headline CPI inflation, output gap and policy rate, by tariff scenario
#
source("PresentationPlotScripts/consistent_plot_style.R")
#
# 2026 Q3 to 2027 Q2 come from the equation scripts (forecasts/eq5.csv,
# eq6.csv). This script extends them 8 more quarters (2027 Q3 to 2029 Q2) by
# running Equations 2, 3, 5, 6 and 7 together, one quarter at a time:
#
#   policy rate (Eq. 7) -> real rate gap -> investment (Eq. 2), consumption (Eq. 3)
#   -> output gap (Eq. 5) -> inflation (Eq. 6) -> policy rate (Eq. 7) ...
#
# so the rate the rule sets feeds back into demand and inflation. Every
# coefficient is the final model saved by the equation scripts
# (forecasts/eq2_model.rds, eq3_, eq5_, eq6_, eq7_); nothing is re-estimated.
#
# ASSUMPTIONS AFTER 2027 Q2 (no published forecasts reach 2029 for most inputs)
#   * Inputs we don't model (disposable income growth, government spending,
#     exports, imports, business inflation expectations, supply-chain
#     pressure) return gradually to their historical averages: each quarter
#     they close a share (1 - fade) of the remaining distance. fade = 0.8
#     closes about half the distance in 3 quarters and 83% by 2029 Q2.
#     Exports and imports use their sample averages because the trade
#     equations' outside inputs (US and partner GDP, exchange rate) are
#     not forecast this far; tariffs act through the 2026 Q3 to 2027 Q2
#     trade forecasts and through investment and consumption below.
#   * Tariffs stay at each scenario's 2026 Q4 level (as in Equations 2 and 3).
#   * Oil prices stay at their 2027 Q2 level (US$83 WTI / US$87 Brent, EIA
#     STEO, Oct 6, 2026) and the real exchange rate stays flat, so their
#     changes are 0. Policy uncertainty stays at its 2026 Q3 level (change 0).
#   * Import prices grow at their sample average (as 07e does for 2027).
#   * GDP growth (lagged input to Equation 2) = average GDP growth plus the
#     change in the output gap.
#   * Policy rate: actual 2.25% in 2026 Q3 and 2.42% in Q4 (2.50% from
#     Oct 29); held at 2.50% through 2027 Q2 (our recommendation); from
#     2027 Q3 set by the Equation 7 rule. The rule's neutral rate is either
#     the Bank of Canada's 2.75% midpoint (default, Staff Analytical Paper
#     2026-21, https://www.bankofcanada.ca/2026/05/staff-analytical-paper-2026-21/)
#     or the rule's own estimate (theta0 / (1 - rho), about 1.6%).
#     Floor of 0.25% (the Bank's effective lower bound).
#
# Run from the repository root after 01 to 08 (run_all.R does this).
# Output: forecasts/projection_2029.csv and plots/9_projection_2029.png
# ============================================================

suppressPackageStartupMessages({ library(dplyr); library(tidyr); library(readr); library(ggplot2) })

# --- SETTINGS ------------------------------------------------
fade           <- 0.8            # share of the gap to the average left each quarter
neutral_choice <- "boc"          # "boc" (2.75%) or "rule" (the rule's own estimate)
hold_rate      <- 2.50           # our recommendation, held through 2027 Q2
elb            <- 0.25           # effective lower bound for the policy rate
# -------------------------------------------------------------

need <- file.path("forecasts", c("eq2_model.rds", "eq3_model.rds", "eq5_model.rds",
                                 "eq6_model.rds", "eq7_model.rds", "eq5.csv", "eq6.csv"))
if (!all(file.exists(need)))
  stop("Missing: ", paste(need[!file.exists(need)], collapse = ", "), ". Run 01 to 08 first.")
e2 <- readRDS(need[1]); e3 <- readRDS(need[2]); e5 <- readRDS(need[3])
e6 <- readRDS(need[4]); e7 <- readRDS(need[5])
g5 <- read_csv(need[6], show_col_types = FALSE)
p6 <- read_csv(need[7], show_col_types = FALSE)

b7 <- coef(e7$model)
rho <- b7[["i_lag1"]]; th_pi <- b7[["pi_gap"]]; th_x <- b7[["x"]]
neutral <- if (neutral_choice == "boc") 2.75 else b7[["(Intercept)"]] / (1 - rho)
cat(sprintf("Equation 7: rho %.3f, inflation %.3f, gap %.3f; neutral rate used %.2f%% (%s)\n",
            rho, th_pi, th_x, neutral, neutral_choice))

toward <- function(last, mean, k) mean + fade^k * (last - mean)
pred <- function(model, ...) as.numeric(predict(model, newdata = as.data.frame(list(...))))

quarters_new <- c("2027 Q3", "2027 Q4", "2028 Q1", "2028 Q2",
                  "2028 Q3", "2028 Q4", "2029 Q1", "2029 Q2")

project <- function(s) {
  gap <- setNames(g5$gap[g5$scenario == s], g5$quarter[g5$scenario == s])
  pi  <- setNames(p6$pi[p6$scenario == s],  p6$quarter[p6$scenario == s])
  # starting values at 2027 Q2
  gap_prev <- gap[["2027 Q2"]]; gap_prev2 <- gap[["2027 Q1"]]
  pi_prev  <- pi[["2027 Q2"]];  pi_prev2  <- pi[["2027 Q1"]]
  i_prev   <- hold_rate
  dln_i_prev <- e2$dln_i_last[[s]]; dln_c_prev <- e3$dln_c_last[[s]]
  dln_y_prev <- e2$dln_y_last
  last5 <- e5$last[e5$last$scenario == s, ]
  out <- vector("list", length(quarters_new))
  for (k in seq_along(quarters_new)) {
    # real rate gap last quarter: (policy rate - inflation) - neutral real rate
    rgap_inv <- (i_prev - pi_prev) - e2$r_star
    rgap_con <- (i_prev - pi_prev) - e3$r_star
    dln_i <- do.call(pred, c(list(e2$model, dln_y_lag1 = dln_y_prev, r_gap_lag1 = rgap_inv,
                                  unc = e2$unc, d_unc = 0, tariff_us = e2$tariff[[s]],
                                  dln_oil = 0, dln_i_lag1 = dln_i_prev), e2$covid_zero))
    dln_c <- do.call(pred, c(list(e3$model,
                                  dln_ydisp = toward(e3$dln_ydisp_last, e3$dln_ydisp_mean, k),
                                  r_gap_lag1 = rgap_con, unc = e3$unc, d_unc = 0,
                                  tariff_can = e3$tariff[[s]], dln_c_lag1 = dln_c_prev,
                                  D_covid = 0), e3$covid_zero))
    gap_now <- do.call(pred, c(list(e5$model, gap_lag1 = gap_prev, dln_c = dln_c, dln_i = dln_i,
                                    dln_g = toward(last5$g / 100, e5$means[["dln_g"]], k),
                                    dln_x = toward(last5$x / 100, e5$means[["dln_x"]], k),
                                    dln_m = toward(last5$m / 100, e5$means[["dln_m"]], k)),
                               e5$covid_zero))
    pi_now <- pred(e6$model, pi_lag1 = pi_prev, pi_lag2 = pi_prev2, gap_lag1 = gap_prev,
                   dln_oil = 0, dln_q_lag1 = 0, dln_import = e6$dln_import_trend,
                   pi_e_bos = toward(e6$bos, e6$bos_mean, k),
                   sc = toward(e6$sc, e6$sc_mean, k))
    i_now <- max(elb, (1 - rho) * neutral + rho * i_prev + th_pi * (pi_now - 2) + th_x * gap_now)
    out[[k]] <- tibble(scenario = s, quarter = quarters_new[k], pi = pi_now, gap = gap_now,
                       policy_rate = i_now, growth_c = 100 * dln_c, growth_i = 100 * dln_i)
    # move one quarter ahead
    dln_y_prev <- e2$dln_y_mean + (gap_now - gap_prev) / 100
    gap_prev2 <- gap_prev; gap_prev <- gap_now
    pi_prev2 <- pi_prev;   pi_prev  <- pi_now
    i_prev <- i_now; dln_i_prev <- dln_i; dln_c_prev <- dln_c
  }
  first <- tibble(scenario = s, quarter = c("2026 Q3", "2026 Q4", "2027 Q1", "2027 Q2"),
                  pi = pi[c("2026 Q3", "2026 Q4", "2027 Q1", "2027 Q2")],
                  gap = gap[c("2026 Q3", "2026 Q4", "2027 Q1", "2027 Q2")],
                  policy_rate = c(if (is.na(e7$i_q3)) 2.25 else e7$i_q3, e7$i_q4, hold_rate, hold_rate))
  bind_rows(first, bind_rows(out))
}

proj <- bind_rows(lapply(c("lower", "same", "higher"), project)) %>%
  mutate(source = ifelse(quarter %in% quarters_new, "projection (09)", "equations 05-08"))

dir.create("forecasts", showWarnings = FALSE)
write_csv(proj, file.path("forecasts", "projection_2029.csv"))

show <- function(v, label) {
  cat("\n=====", label, "=====\n")
  print(proj %>% select(scenario, quarter, all_of(v)) %>%
          mutate(across(all_of(v), ~ round(.x, 2))) %>%
          pivot_wider(names_from = scenario, values_from = all_of(v)), n = Inf)
}
show("pi", "Headline CPI inflation, y/y %")
show("gap", "Output gap, % of potential")
show("policy_rate", "Policy rate, quarterly average % (actual to 2026 Q4, held at 2.50% to 2027 Q2, then Equation 7)")
back <- proj %>% filter(quarter %in% quarters_new, pi <= 2.5) %>% group_by(scenario) %>% slice(1)
cat("\nFirst quarter inflation is at or below 2.5%:\n"); print(back %>% select(scenario, quarter, pi))
cat("\nSaved forecasts/projection_2029.csv\n")

# --- Chart ---------------------------------------------------
dir.create("plots", showWarnings = FALSE)
lab <- c(pi = "Headline CPI inflation (%)", gap = "Output gap (% of potential)",
         policy_rate = "Policy rate (%)")
pd <- proj %>% pivot_longer(c(pi, gap, policy_rate), names_to = "var") %>%
  mutate(var = factor(lab[var], levels = lab),
         scenario = factor(scenario, c("lower", "same", "higher"),
                           c("Lower tariffs", "Baseline (same)", "Higher tariffs")),
         t = match(quarter, unique(proj$quarter)))
refs <- tibble(var = factor(lab, levels = lab), y = c(2, 0, neutral))
p <- ggplot(pd, aes(t, value, colour = scenario, linetype = scenario)) +
  geom_hline(data = refs, aes(yintercept = y), colour = "grey60", linetype = "dashed") +
  geom_vline(xintercept = 4.5, colour = "grey75") +
  geom_line(linewidth = 1) +
  facet_wrap(~ var, scales = "free_y", ncol = 3) +
  scale_x_continuous(breaks = seq(1, 12, 2), labels = unique(proj$quarter)[seq(1, 12, 2)]) +
  scale_colour_manual(values = c("#2E5C8A", "#1F3550", "#E07B1A")) +
  labs(title = "Three-year projection, 2026 Q3 to 2029 Q2",
       subtitle = "Equation scripts 01 to 08 to 2027 Q2; Equations 2, 3, 5, 6 and 7 run together after (right of the line)",
       x = NULL, y = NULL, colour = NULL, linetype = NULL) +
  theme_minimal(base_size = 11) + theme(legend.position = "bottom")
ggsave("plots/9_projection_2029.png", p, width = 11, height = 4.5, dpi = 300)
cat("Saved plots/9_projection_2029.png\n")
