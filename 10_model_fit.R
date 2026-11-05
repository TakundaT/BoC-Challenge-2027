# ============================================================
# ECON 4N03 - Bank of Canada Governor's Challenge
# 10: Model fit, actual vs fitted, for the two equations behind the
#     recommendation:
#   Left:  headline CPI inflation, selected Equation 6 (same model and
#
source("PresentationPlotScripts/consistent_plot_style.R")
#
#          sample as 07e: 2001 Q3 to 2026 Q2), re-estimated here from
#          data/eq6_quarterly_extended.csv (Lara's file; sources in
#          README_eq6_history.md)
#   Right: policy rate, final Equation 7 (COVID and lower-bound dummies),
#          read from forecasts/eq7_model.rds, which 08_equation_7.R saves
# Shaded: quarters covered by dummies in Equation 7 (2009 Q2 to 2010 Q2,
# 2020 Q2 to 2022 Q2), where the fit is exact by construction.
# Output: plots/Presentation Plots/10_model_fit.png
# Run from the repository root after 08_equation_7.R. Base R only.
# ============================================================

# --- Equation 6 ------------------------------------------------
h <- read.csv("data/eq6_quarterly_extended.csv", stringsAsFactors = FALSE)
yr <- as.integer(substr(h$quarter, 1, 4)); qn <- as.integer(substr(h$quarter, 7, 7))
h <- h[order(yr * 4 + qn), ]
h$t <- as.integer(substr(h$quarter, 1, 4)) + (as.integer(substr(h$quarter, 7, 7)) - 1) / 4
L <- function(x, k = 1) c(rep(NA, k), head(x, -k))
h$pi_lag1 <- L(h$pi); h$pi_lag2 <- L(h$pi, 2); h$pi_lag3 <- L(h$pi, 3); h$pi_lag4 <- L(h$pi, 4)
h$gap_lag1 <- L(h$output_gap)
h$dln_oil <- log(h$oil_price) - L(log(h$oil_price))
h$dln_q_lag1 <- L(log(h$q_real) - L(log(h$q_real)))
h$dln_import <- log(h$import_price) - L(log(h$import_price))
h$delta_sc <- h$sc - L(h$sc); h$delta_bos <- h$pi_e_bos - L(h$pi_e_bos)
need <- c("pi", "pi_lag1", "gap_lag1", "dln_oil", "dln_q_lag1", "sc", "pi_e_bos",
          "dln_import", "delta_sc", "delta_bos", "pi_lag2", "pi_lag3", "pi_lag4")
est <- h[h$t >= 2001.5 & h$t <= 2026.25 & apply(h[need], 1, function(r) all(is.finite(r))), ]
stopifnot(nrow(est) == 100)
m6 <- lm(pi ~ pi_lag1 + pi_lag2 + gap_lag1 + dln_oil + dln_q_lag1 + dln_import + pi_e_bos + sc, data = est)

# --- Equation 7 ------------------------------------------------
e7 <- readRDS("forecasts/eq7_model.rds")
mf <- model.frame(e7$model)
anchor <- which(mf$d_2020q2 == 1)               # row that is 2020 Q2 dates the sample
t7 <- 2020.25 + (seq_len(nrow(mf)) - anchor) / 4
i_actual <- mf$i; i_fit <- fitted(e7$model)

rmse <- function(a, f) sqrt(mean((a - f)^2))
cat(sprintf("Equation 6: R2 %.2f, RMSE %.2f pts (%d quarters)\n", summary(m6)$r.squared, rmse(est$pi, fitted(m6)), nrow(est)))
cat(sprintf("Equation 7: R2 %.2f, RMSE %.2f pts (%d quarters, %s to %s)\n", summary(e7$model)$r.squared,
            rmse(i_actual, i_fit), nrow(mf), format(min(t7)), format(max(t7))))

# --- Chart -----------------------------------------------------
out_dir <- file.path("plots", "Presentation Plots")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
png(file.path(out_dir, "10_model_fit.png"), width = 2600, height = 1150, res = 220)
par(mfrow = c(1, 2), mar = c(4, 4.2, 4, 1.2), family = "sans")
shade <- function(ylim) {
  for (w in list(c(2009.25, 2010.25), c(2020.25, 2022.25)))
    rect(w[1] - 0.125, ylim[1] - 10, w[2] + 0.125, ylim[2] + 10, col = "#EEF0F7", border = NA)
}
yl <- range(c(est$pi, fitted(m6)))
plot(est$t, est$pi, type = "n", ylim = yl, xlab = "", ylab = "Headline CPI inflation, y/y %", las = 1)
lines(est$t, est$pi, col = "grey45", lwd = 2.2); lines(est$t, fitted(m6), col = "#7A1C2B", lwd = 2, lty = 2)
abline(h = 2, col = "grey70", lty = 3)
title(main = "Inflation (Equation 6)", adj = 0, cex.main = 1.1)
mtext(sprintf("R-squared %.2f | typical miss %.2f pts", summary(m6)$r.squared, rmse(est$pi, fitted(m6))), side = 3, adj = 0, line = 0.3, cex = 0.8, col = "grey35")
legend("topleft", c("Actual", "Model fit"), col = c("grey45", "#7A1C2B"), lwd = 2, lty = c(1, 2), bty = "n", cex = 0.85)

yl <- range(c(i_actual, i_fit))
plot(t7, i_actual, type = "n", ylim = yl, xlab = "", ylab = "Policy rate, %", las = 1)
shade(yl); box()
lines(t7, i_actual, col = "grey45", lwd = 2.2); lines(t7, i_fit, col = "#1F3550", lwd = 2, lty = 2)
title(main = "Policy rate (Equation 7)", adj = 0, cex.main = 1.1)
mtext(sprintf("R-squared %.2f | typical miss %.2f pts | shaded: lower-bound and COVID dummies", summary(e7$model)$r.squared,
              rmse(i_actual, i_fit)), side = 3, adj = 0, line = 0.3, cex = 0.8, col = "grey35")
legend("topright", c("Actual", "Model fit"), col = c("grey45", "#1F3550"), lwd = 2, lty = c(1, 2), bty = "n", cex = 0.85)
dev.off()
cat("Saved ", file.path(out_dir, "10_model_fit.png"), "\n", sep = "")
