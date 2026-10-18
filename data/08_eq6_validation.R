# Equation 6: additional checks on the saved headline-CPI run.
# Run from the repository root AFTER 07_equation_6.R:
# source("08_eq6_validation.R")
# Reads saved models only; does not download data or overwrite baseline results.
# Outputs: results/eq6_validation/. No automatic preferred-model selection.

needed <- c("dplyr", "readr", "tseries", "urca", "lmtest", "sandwich")
for (p in needed) if (!requireNamespace(p, quietly = TRUE)) stop("Install ", p)
saved <- "results/eq6/eq6_models.rds"
if (!file.exists(saved)) stop("Run equation 6 first; missing ", saved)
obj <- readRDS(saved)
dat <- as.data.frame(obj$data)
base <- obj$models$course
covid <- obj$models$covid
rhs <- c("pi_lag1", "pi_e", "gap_lag1", "dln_oil", "dln_q_lag1", "dln_import", "sc")
out <- "results/eq6_validation"
dir.create(out, recursive = TRUE, showWarnings = FALSE)
save_table <- function(x, name) readr::write_csv(x, file.path(out, name), na = "")
if (anyDuplicated(dat$quarter) || any(abs(diff(as.numeric(dat$quarter)) - .25) > 1e-8))
  stop("Saved estimation sample is not a unique consecutive quarterly calendar")
if (!all(is.finite(as.matrix(dat[, c("pi", rhs)])))) stop("Nonfinite model input")
if (nrow(dat) != nobs(base)) stop("Saved data and baseline model disagree")
cat("Saved sample:", format(min(dat$quarter)), "to", format(max(dat$quarter)),
    "; n =", nrow(dat), "\n")
cat("Confirm this is the HEADLINE run: pi_lag1 should be about 0.44309. Actual:",
    coef(base)["pi_lag1"], "\n")

# 1. Stationarity on exactly the same quarters for all baseline variables.
# ADF: trend included, fixed lag 3. KPSS: level-stationarity null.
# P-values can be bounded by the package's lookup table. These are not I(1) classifications.
common <- lapply(c("pi", rhs), function(v) {
  x <- dat[[v]]
  data.frame(variable = v, n = length(x), adf_lags = 3,
    adf_trend_p = suppressWarnings(tseries::adf.test(x, k = 3)$p.value),
    kpss_level_p = suppressWarnings(tseries::kpss.test(x, null = "Level")$p.value))
})
save_table(dplyr::bind_rows(common), "stationarity_common_sample.csv")
capture.output({
  for (v in c("pi", "pi_e", "dln_import", "sc")) {
    cat("\nVARIABLE:", v, "\n")
    for (typ in c("drift", "trend")) {
      cat("ADF specification:", typ, "; BIC lag selection, maximum 3\n")
      print(summary(urca::ur.df(dat[[v]], type = typ, lags = 3, selectlags = "BIC")))
    }
  }
}, file = file.path(out, "common_sample_ADF_details.txt"))

# 2. Standard-error sensitivity: conventional OLS and fixed HAC bandwidths 1 and 4.
inference <- function(m, name) {
  dplyr::bind_rows(lapply(c("OLS", "HAC1", "HAC4"), function(method) {
    vc <- if (method == "OLS") vcov(m) else sandwich::NeweyWest(m,
      lag = if (method == "HAC1") 1 else 4, prewhite = FALSE, adjust = TRUE)
    ct <- lmtest::coeftest(m, vcov. = vc)
    data.frame(model = name, method = method, term = rownames(ct),
      estimate = ct[, 1], se = ct[, 2], p_value = ct[, 4], row.names = NULL)
  }))
}
save_table(dplyr::bind_rows(inference(base, "course"), inference(covid, "covid")),
           "inference_sensitivity.csv")

# 3. Two theory-motivated comparisons. Neither is an automatic remedy.
# Smaller model drops two imprecisely measured pass-through channels, keeps core demand/supply.
small_formula <- pi ~ pi_lag1 + pi_e + gap_lag1 + dln_oil + sc
small <- lm(small_formula, data = dat)
# Changes specification: explains CHANGE in year-over-year inflation (pp), not its level.
# Differencing may introduce new serial dependence and does not prove stationarity/exogeneity.
dd <- dat[-1, , drop = FALSE]
dd$d_pi <- diff(dat$pi)
dd$d_pi_e <- diff(dat$pi_e)
dd$d_sc <- diff(dat$sc)
dd$d_gap <- diff(dat$gap_lag1)
dd$d_oil_growth <- diff(dat$dln_oil)
dd$d_q_growth <- diff(dat$dln_q_lag1)
dd$d_import_growth <- diff(dat$dln_import)
dd$d_pi_lag <- diff(dat$pi_lag1)
change_model <- lm(d_pi ~ d_pi_lag + d_pi_e + d_gap + d_oil_growth +
                     d_q_growth + d_import_growth + d_sc, data = dd)
save_table(dplyr::bind_rows(inference(small, "smaller_comparison"),
                            inference(change_model, "first_difference_comparison")),
           "comparison_coefficients.csv")
capture.output(summary(small), summary(change_model),
               file = file.path(out, "comparison_summaries.txt"))
save_table(data.frame(model = c("smaller", "first_difference"),
  n = c(nobs(small), nobs(change_model)),
  bg1_p = c(lmtest::bgtest(small, order = 1)$p.value,
            lmtest::bgtest(change_model, order = 1)$p.value),
  bg4_p = c(lmtest::bgtest(small, order = 4)$p.value,
            lmtest::bgtest(change_model, order = 4)$p.value)), "comparison_diagnostics.csv")

# 4. Baseline influence: descriptive sensitivity, not a reason to delete observations.
save_table(data.frame(quarter = format(dat$quarter), actual = dat$pi,
  residual = residuals(base), leverage = hatvalues(base),
  cooks_distance = cooks.distance(base)), "influence.csv")
loo <- lapply(seq_len(nrow(dat)), function(i) {
  m <- lm(formula(base), data = dat[-i, , drop = FALSE])
  if (anyNA(coef(m))) return(NULL)
  data.frame(omitted_quarter = format(dat$quarter[i]), term = names(coef(m)),
             estimate = unname(coef(m)))
})
save_table(dplyr::bind_rows(loo), "leave_one_out_coefficients.csv")

# 5. Expanding-window, one-step CONDITIONAL prediction on last eight quarters.
# Re-estimates only on earlier outcomes, BUT uses realized current-quarter regressors.
# This tests conditional fit, NOT a feasible real-time forecast; data are latest-vintage.
# Model formulas fixed in advance; eight observations give only indicative evidence.
n <- nrow(dat)
if (n < 33) stop("Too few rows for planned eight-quarter conditional exercise")
pred <- lapply(seq.int(n - 7, n), function(i) {
  train <- dat[seq_len(i - 1), , drop = FALSE]
  new <- dat[i, , drop = FALSE]
  full_m <- lm(formula(base), data = train)
  covid_m <- lm(formula(covid), data = train)
  small_m <- lm(small_formula, data = train)
  ar <- lm(pi ~ pi_lag1, data = train)
  data.frame(quarter = format(new$quarter), actual = new$pi,
    course_conditional = as.numeric(predict(full_m, newdata = new)),
    covid_conditional = as.numeric(predict(covid_m, newdata = new)),
    smaller_conditional = as.numeric(predict(small_m, newdata = new)),
    ar1_benchmark = as.numeric(predict(ar, newdata = new)),
    unchanged_inflation_benchmark = new$pi_lag1)
})
pred <- dplyr::bind_rows(pred)
save_table(pred, "conditional_prediction_last8.csv")
score <- lapply(setdiff(names(pred), c("quarter", "actual")), function(v) {
  e <- pred$actual - pred[[v]]
  data.frame(model = v, n = length(e), RMSE_pp = sqrt(mean(e^2)), MAE_pp = mean(abs(e)))
})
save_table(dplyr::bind_rows(score), "conditional_prediction_scores.csv")
writeLines(c(
  "These checks supplement the saved model; no final specification was selected.",
  "Common-sample unit-root tests have low power and do not settle integration order.",
  "The differenced model has a different outcome and must not be compared by R-squared/AIC to levels.",
  "Leave-one-out estimates diagnose sensitivity; do not delete valid observations to improve significance.",
  "Last-eight predictions condition on realized regressors and revised data: NOT real-time forecast accuracy.",
  "A feasible forecast still requires dated predictor assumptions and equation 5 output gaps.",
  "No automated interpretation or rate recommendation is generated."
), file.path(out, "READ_ME.txt"))
cat("Additional checks saved to", out, "\n")
