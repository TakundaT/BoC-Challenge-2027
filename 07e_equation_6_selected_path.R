# ============================================================================
# 07e_equation_6_selected_path.R
# Equation 6, the team's SELECTED inflation model, forecast 2026 Q3 to 2027 Q2
# by tariff scenario. This is the main inflation path: it writes
# forecasts/eq6.csv, which Equations 2, 3 and 7 read.
#
# MODEL (levels_AR2, selected by the Equation 6 lead; see README_eq6_history.md
# and 07c_equation_6_history.R):
#   pi_t = b0 + b1 pi_(t-1) + b2 pi_(t-2) + b3 gap_(t-1) + b4 dln oil_t
#          + b5 dln q_(t-1) + b6 dln import_t + b7 pi_e_bos_t + b8 SC_t + e_t
# 100 quarters, 2001 Q3 to 2026 Q2. It is re-estimated here with base R from
# data/eq6_quarterly_extended.csv, using exactly the same sample rule as
# 07c, and checked against the saved coefficients
# (results/eq6_history/selected_model_coefficients_HAC4.csv) if present.
# HAC standard errors and diagnostics are in 07c's outputs.
#
# DATA SOURCES (from README_eq6_history.md)
#   CPI: Statistics Canada 18-10-0004-01, All-items, y/y of the quarterly average
#     https://www150.statcan.gc.ca/t1/tbl1/en/tv.action?pid=1810000401
#   Business expectations (pi_e_bos): Bank of Canada Business Outlook Survey,
#     two-year inflation expectations, category index with weights
#     .005 BELOW1 + .015 ONETWO + .025 TWOTHREE + .035 ABOVE3 (BoC SDP 2020-15)
#     https://www.bankofcanada.ca/publications/bos/business-outlook-survey-data/
#   Import prices: StatCan 12-10-0125-01 (archived) linked to 12-10-0169-01 at 2017 Q1
#   Output gap: Bank of Canada MPR estimate (Valet INDINF_OUTGAPMPR_Q)
#   Brent: FRED MCOILBRENTEU; REER: FRED CCRETT01CAM661N; GSCPI: NY Fed
#
# FORECAST INPUTS
#   2026 Q3: actual CPI inflation (3.053%, from data/eq6_selected_forecast_inputs.csv)
#   2026 Q4: Lara's documented baseline inputs (data/eq6_selected_forecast_inputs.csv),
#     except the lagged output gap, which is Equation 5's Q3 gap (forecasts/eq5.csv)
#   2027 Q1 and Q2:
#     lagged output gap = Equation 5's Q4 and 2027 Q1 gaps, by scenario
#     Brent: US$94.90 (Q1) and US$87.00 (Q2); Q4 assumption US$105
#       Source: EIA Short-Term Energy Outlook, Oct 6, 2026, Table 2
#       https://www.eia.gov/outlooks/steo/
#     REER held at its Q3 value (random walk), so the lagged change is 0
#     Business expectations and GSCPI held at the values used for Q4
#     Import-price growth: by default returns to its sample average after Q4
#       (import_growth_2027 = "trend"); set it to "hold" to keep Lara's Q4
#       assumption (about 2.25% a quarter) through 2027 Q2.
#   The tariff scenarios differ only through the output gap. Lara's model has
#   no identified tariff-to-import-price mapping, so none is added here.
#
# Run from the repository root after 06_equation_5.R:
#   source("07e_equation_6_selected_path.R")
# Base R only; no downloads.
# ============================================================================

import_growth_2027 <- "trend"   # "trend" (default) or "hold"
brent_q4 <- 105; brent_q1_2027 <- 94.90; brent_q2_2027 <- 87.00

run_selected_path <- function() {
  # ---- 1. Data and sample, exactly as 07c --------------------------------------
  h <- read.csv("data/eq6_quarterly_extended.csv", stringsAsFactors = FALSE)
  yr <- as.integer(substr(h$quarter, 1, 4)); qn <- as.integer(substr(h$quarter, 7, 7))
  h <- h[order(yr * 4 + qn), ]; yr <- as.integer(substr(h$quarter, 1, 4))
  qn <- as.integer(substr(h$quarter, 7, 7)); t <- yr * 4 + qn
  if (any(diff(t) != 1)) stop("Quarters in data/eq6_quarterly_extended.csv are not contiguous")
  L <- function(x, k = 1) c(rep(NA, k), head(x, -k))
  h$pi_lag1 <- L(h$pi); h$pi_lag2 <- L(h$pi, 2); h$pi_lag3 <- L(h$pi, 3); h$pi_lag4 <- L(h$pi, 4)
  h$gap_lag1 <- L(h$output_gap)
  h$dln_oil <- log(h$oil_price) - L(log(h$oil_price))
  h$dln_q_lag1 <- L(log(h$q_real) - L(log(h$q_real)))
  h$dln_import <- log(h$import_price) - L(log(h$import_price))
  h$delta_sc <- h$sc - L(h$sc); h$delta_bos <- h$pi_e_bos - L(h$pi_e_bos)
  need <- c("pi", "pi_lag1", "gap_lag1", "dln_oil", "dln_q_lag1", "sc", "pi_e_bos",
            "dln_import", "delta_sc", "delta_bos", "pi_lag2", "pi_lag3", "pi_lag4")
  keep <- t >= 2001 * 4 + 2 & t <= 2026 * 4 + 2 &
    apply(h[need], 1, function(r) all(is.finite(r)))
  est <- h[keep, ]
  if (nrow(est) != 100 || est$quarter[1] != "2001 Q3" || tail(est$quarter, 1) != "2026 Q2")
    stop("Unexpected sample: ", nrow(est), " quarters, ", est$quarter[1], " to ", tail(est$quarter, 1))

  # ---- 2. Estimate and check against the saved coefficients --------------------
  rhs <- c("pi_lag1", "pi_lag2", "gap_lag1", "dln_oil", "dln_q_lag1", "dln_import", "pi_e_bos", "sc")
  m <- lm(reformulate(rhs, response = "pi"), data = est)
  f_saved <- "results/eq6_history/selected_model_coefficients_HAC4.csv"
  if (file.exists(f_saved)) {
    sv <- read.csv(f_saved, check.names = FALSE)
    d <- max(abs(coef(m)[sv$term] - sv$estimate))
    cat("Selected Equation 6 re-estimated: n =", nobs(m), "| max difference from saved coefficients:",
        signif(d, 3), "\n")
    if (d > 1e-6) warning("Coefficients differ from the saved selected model; check the data file")
  }
  b <- coef(m)

  # ---- 3. Inputs ------------------------------------------------------------------
  fi <- read.csv("data/eq6_selected_forecast_inputs.csv", check.names = FALSE)
  pi_q3 <- fi$pi_lag1; pi_q2 <- fi$pi_lag2
  if (abs(pi_q2 - h$pi[h$quarter == "2026 Q2"]) > 1e-8) stop("Q2 inflation does not match the data")
  f5 <- "forecasts/eq5.csv"
  if (!file.exists(f5)) stop("Run 06_equation_5.R first (forecasts/eq5.csv is missing)")
  g5 <- read.csv(f5, stringsAsFactors = FALSE)
  gap <- function(q, s) {
    v <- g5$gap[g5$quarter == q & g5$scenario == s]
    if (length(v) != 1 || !is.finite(v)) stop("Equation 5 gap missing for ", q, " ", s)
    v
  }
  imp_trend <- mean(est$dln_import)
  imp_2027 <- if (import_growth_2027 == "hold") fi$dln_import else imp_trend
  cat(sprintf("Import-price growth: Q4 %.4f (Lara's baseline); 2027 %.4f (%s; sample average %.4f)\n",
              fi$dln_import, imp_2027, import_growth_2027, imp_trend))

  # ---- 4. Forecast path by scenario ------------------------------------------------
  out <- list()
  for (s in c("lower", "same", "higher")) {
    path <- data.frame(
      quarter    = c("2026 Q4", "2027 Q1", "2027 Q2"),
      gap_lag1   = c(gap("2026 Q3", s), gap("2026 Q4", s), gap("2027 Q1", s)),
      dln_oil    = c(fi$dln_oil, log(brent_q1_2027 / brent_q4), log(brent_q2_2027 / brent_q1_2027)),
      dln_q_lag1 = c(fi$dln_q_lag1, 0, 0),
      dln_import = c(fi$dln_import, imp_2027, imp_2027),
      pi_e_bos   = fi$pi_e_bos, sc = fi$sc)
    lag1 <- pi_q3; lag2 <- pi_q2; pis <- numeric(3)
    for (j in 1:3) {
      nd <- path[j, ]; nd$pi_lag1 <- lag1; nd$pi_lag2 <- lag2
      pis[j] <- as.numeric(predict(m, newdata = nd))
      lag2 <- lag1; lag1 <- pis[j]
    }
    out[[s]] <- data.frame(scenario = s, quarter = c("2026 Q3", path$quarter),
                           pi = c(pi_q3, pis), source = c("actual", rep("forecast", 3)))
  }
  fc <- do.call(rbind, out)
  dir.create("forecasts", showWarnings = FALSE)
  write.csv(fc, "forecasts/eq6.csv", row.names = FALSE)

  wide <- reshape(fc[, c("scenario", "quarter", "pi")], idvar = "scenario",
                  timevar = "quarter", direction = "wide")
  names(wide) <- sub("^pi\\.", "", names(wide)); wide[-1] <- round(wide[-1], 2)
  cat("\n===== Selected Equation 6: headline CPI inflation, y/y % (2026 Q3 actual) =====\n")
  print(wide, row.names = FALSE)
  cat("Saved forecasts/eq6.csv (main inflation path read by Equations 2, 3 and 7)\n")
  cat("Scenarios differ only through the output gap; tariff effects on import prices are not mapped.\n")
  # For the 3-year projection (09_projection_2029.R): the model, the values
  # held through 2027 Q2, and the sample averages they return to afterwards.
  saveRDS(list(model    = m,
               bos      = fi$pi_e_bos, bos_mean = mean(est$pi_e_bos),
               sc       = fi$sc,       sc_mean  = mean(est$sc),
               dln_import_trend = imp_trend),
          file.path("forecasts", "eq6_model.rds"))
  invisible(fc)
}
run_selected_path()
