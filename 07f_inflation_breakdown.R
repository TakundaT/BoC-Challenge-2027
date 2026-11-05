# ============================================================
# ECON 4N03 - Bank of Canada Governor's Challenge
# 07f: Why is Q4 2026 inflation so high? Contribution of each driver
#
# Uses the SELECTED Equation 6 (same model and sample as 07e:
#
source("PresentationPlotScripts/consistent_plot_style.R")
#
# two inflation lags, BOS expectations, 2001 Q3 to 2026 Q2) and asks
# how far each input in the 2026 Q4 forecast sits from its sample
# average. Each bar = coefficient x (Q4 input - sample average), in
# percentage points of inflation. The bars add up to the gap between
# the Q4 forecast and the model's "average quarter" inflation.
#
# Inputs:
#   data/eq6_quarterly_extended.csv, data/eq6_selected_forecast_inputs.csv
#     (Lara's Equation 6 files; sources in README_eq6_history.md)
#   forecasts/eq5.csv (Equation 5's 2026 Q3 output gap, enters Q4 lagged)
# Output: results/eq6/q4_breakdown.csv, plots/6_q4_inflation_breakdown.png
# Run from the repository root after 06_equation_5.R. Base R only.
# ============================================================

h <- read.csv("data/eq6_quarterly_extended.csv", stringsAsFactors = FALSE)
yr <- as.integer(substr(h$quarter, 1, 4)); qn <- as.integer(substr(h$quarter, 7, 7))
h <- h[order(yr * 4 + qn), ]; t <- as.integer(substr(h$quarter, 1, 4)) * 4 + as.integer(substr(h$quarter, 7, 7))
L <- function(x, k = 1) c(rep(NA, k), head(x, -k))
h$pi_lag1 <- L(h$pi); h$pi_lag2 <- L(h$pi, 2); h$pi_lag3 <- L(h$pi, 3); h$pi_lag4 <- L(h$pi, 4)
h$gap_lag1 <- L(h$output_gap)
h$dln_oil <- log(h$oil_price) - L(log(h$oil_price))
h$dln_q_lag1 <- L(log(h$q_real) - L(log(h$q_real)))
h$dln_import <- log(h$import_price) - L(log(h$import_price))
h$delta_sc <- h$sc - L(h$sc); h$delta_bos <- h$pi_e_bos - L(h$pi_e_bos)
need <- c("pi", "pi_lag1", "gap_lag1", "dln_oil", "dln_q_lag1", "sc", "pi_e_bos",
          "dln_import", "delta_sc", "delta_bos", "pi_lag2", "pi_lag3", "pi_lag4")
est <- h[t >= 2001 * 4 + 3 & t <= 2026 * 4 + 2 & apply(h[need], 1, function(r) all(is.finite(r))), ]
stopifnot(nrow(est) == 100)
rhs <- c("pi_lag1", "pi_lag2", "gap_lag1", "dln_oil", "dln_q_lag1", "dln_import", "pi_e_bos", "sc")
m <- lm(reformulate(rhs, "pi"), data = est); b <- coef(m)

# Q4 2026 baseline inputs: Lara's documented inputs, with Equation 5's Q3 gap
fi <- read.csv("data/eq6_selected_forecast_inputs.csv", check.names = FALSE)
g5 <- read.csv("forecasts/eq5.csv", stringsAsFactors = FALSE)
q4 <- c(pi_lag1 = fi$pi_lag1, pi_lag2 = fi$pi_lag2,
        gap_lag1 = g5$gap[g5$quarter == "2026 Q3" & g5$scenario == "same"],
        dln_oil = fi$dln_oil, dln_q_lag1 = fi$dln_q_lag1, dln_import = fi$dln_import,
        pi_e_bos = fi$pi_e_bos, sc = fi$sc)
avg <- colMeans(est[rhs])
contrib <- b[rhs] * (q4[rhs] - avg)
forecast <- unname(b[1] + sum(b[rhs] * q4[rhs]))
baseline <- unname(b[1] + sum(b[rhs] * avg))        # = sample mean of inflation
groups <- c(`Inflation persistence` = sum(contrib[c("pi_lag1", "pi_lag2")]),
            `Business expectations` = contrib[["pi_e_bos"]],
            `Supply-chain pressure` = contrib[["sc"]],
            `Import prices` = contrib[["dln_import"]],
            `Oil prices` = contrib[["dln_oil"]],
            `Exchange rate` = contrib[["dln_q_lag1"]],
            `Slack (output gap)` = contrib[["gap_lag1"]])
cat(sprintf("Average-quarter inflation %.2f%% + contributions %.2f = Q4 forecast %.2f%%\n",
            baseline, sum(groups), forecast))
print(round(groups, 2))
dir.create("results/eq6", showWarnings = FALSE, recursive = TRUE)
write.csv(data.frame(driver = names(groups), contribution_pp = round(groups, 3)),
          "results/eq6/q4_breakdown.csv", row.names = FALSE)

# chart
dir.create("plots", showWarnings = FALSE)
o <- order(groups); v <- groups[o]
png("plots/6_q4_inflation_breakdown.png", width = 2000, height = 1150, res = 220)
par(mar = c(6, 11, 4, 3), family = "sans", mgp = c(2.4, 0.8, 0))
cols <- ifelse(v >= 0, "#7A1C2B", "#2E5C8A")
bp <- barplot(v, horiz = TRUE, las = 1, col = cols, border = NA, xlim = c(min(0, min(v)) - 0.12, max(v) + 0.15),
              xlab = "Percentage points of Q4 2026 inflation", cex.names = 1.0)
abline(v = 0, col = "grey40")
text(v + ifelse(v >= 0, 0.02, -0.02), bp, sprintf("%+.2f", v), pos = ifelse(v >= 0, 4, 2), cex = 0.95, xpd = TRUE)
title(main = sprintf("Why Q4 inflation is %.1f%%: drivers vs an average quarter (%.1f%%)", forecast, baseline),
      adj = 0, cex.main = 1.05)
mtext("Each bar = coefficient x (Q4 input minus 2001-2026 average). Selected Equation 6, baseline scenario.",
      side = 1, line = 4.4, adj = 0, cex = 0.75, col = "grey35")
dev.off()
cat("Saved results/eq6/q4_breakdown.csv and plots/6_q4_inflation_breakdown.png\n")
