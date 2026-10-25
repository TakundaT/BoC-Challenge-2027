# Option A: lagged CCUI v2 (realtime z) in the Eq. 6 inflation equation, with
# 6-quarter baseline / easing / stress scenarios for headline CPI and CPI-trim.
# Run from the repository root:
#   Rscript analysis/risk_scenarios/run_inflation_uncertainty_scenarios.R
source("analysis/risk_scenarios/run_uncertainty_scenarios.R")  # shock path / coefficient draw helpers
source("analysis/risk_scenarios/inflation_ccui_helpers.R")

fmt <- function(x, d = 3) ifelse(is.finite(x), formatC(x, format = "f", digits = d), "NA")

run_inflation_uncertainty_scenarios <- function(output_dir = "output/risk_scenarios",
                                                data_file = "data/eq6_quarterly.csv") {
  series_file <- file.path(output_dir, "ccui_v2_realtime_series.csv")
  if (!file.exists(series_file)) stop("Missing ", series_file, ". Run build_ccui_v2_realtime.R first.", call. = FALSE)
  if (!file.exists(data_file)) stop("Missing ", data_file, ". Populate it as described in 07_equation_6.R.", call. = FALSE)
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

  ccui <- read.csv(series_file, stringsAsFactors = FALSE)
  ccui <- ccui[is.finite(ccui$ccui_v2_realtime_z), ]
  ccui$qi <- quarter_index(ccui$quarter_label)
  ccui <- ccui[order(ccui$qi), ]
  if (!nrow(ccui)) stop("No usable ccui_v2_realtime_z observations.", call. = FALSE)
  latest <- ccui[nrow(ccui), ]
  raw <- read.csv(data_file, stringsAsFactors = FALSE, na.strings = c("", "NA", ".."))

  coef_tabs <- diag_rows <- paths <- list()
  summaries <- list()
  blockers <- character()
  for (measure in c("headline", "cpi_trim")) {
    sel <- select_measure_column(raw, measure)
    if (is.null(sel)) {
      blockers <- c(blockers, sprintf("`%s`: no usable outcome series (needs a `%s` column in %s); skipped.",
                                      measure, if (measure == "cpi_trim") "pi_trim" else "pi_headline/pi", data_file))
      next
    }
    res <- tryCatch({
      dat <- prepare_inflation_data(raw, sel$column, ccui)
      fit <- fit_inflation_models(dat)
      list(fit = fit)
    }, error = function(e) e)
    if (inherits(res, "error")) {
      blockers <- c(blockers, sprintf("`%s`: %s", measure, conditionMessage(res)))
      next
    }
    fit <- res$fit
    if (fit$data$qi[nrow(fit$data)] > latest$qi) {
      blockers <- c(blockers, sprintf("`%s`: estimation sample ends after the latest CCUI quarter; skipped.", measure))
      next
    }
    ct <- coefficient_table(fit$ccui, measure, "with_ccui")
    coef_tabs[[measure]] <- rbind(coefficient_table(fit$base, measure, "without_ccui"), ct)
    dg <- rbind(diagnostics_row(fit$base, measure, "without_ccui"), diagnostics_row(fit$ccui, measure, "with_ccui"))
    dg$delta_AIC_vs_without <- dg$AIC - dg$AIC[dg$spec == "without_ccui"]
    diag_rows[[measure]] <- dg
    row <- ct[ct$term == CCUI_TERM, ]
    summaries[[measure]] <- list(label = sel$label, n = nrow(fit$data),
      first = quarter_label(min(fit$data$qi)), last = quarter_label(max(fit$data$qi)),
      coef = row$estimate, ols_p = row$ols_p, hac_se = row$hac_se, hac_p = row$hac_p,
      daic = dg$delta_AIC_vs_without[dg$spec == "with_ccui"], diag = dg[dg$spec == "with_ccui", ])

    vc <- hac_vcov(fit$ccui)
    if (!is.null(vc)) write.csv(data.frame(term = rownames(vc), vc, check.names = FALSE),
                                file.path(output_dir, sprintf("inflation_%s_hac_covariance.csv", measure)), row.names = FALSE)
    draws <- draw_coefficients(stats::coef(fit$ccui), vc)
    paths[[measure]] <- build_scenario_paths(fit, latest$ccui_v2_realtime_z, measure, sel$label,
                                             HORIZON, DECAY, draws)
    summaries[[measure]]$band <- draws$method
  }
  if (!length(paths)) {
    writeLines(c("# Inflation / CCUI scenario summary", "", "No measure could be estimated.", "",
                 paste("- Blocker:", blockers)), file.path(output_dir, "inflation_ccui_model_summary.md"))
    stop("No inflation measure could be estimated: ", paste(blockers, collapse = "; "), call. = FALSE)
  }

  all_paths <- do.call(rbind, paths)
  write.csv(all_paths, file.path(output_dir, "inflation_scenario_paths.csv"), row.names = FALSE, na = "")
  write.csv(do.call(rbind, coef_tabs), file.path(output_dir, "inflation_ccui_coefficients.csv"), row.names = FALSE, na = "")
  write.csv(do.call(rbind, diag_rows), file.path(output_dir, "inflation_ccui_diagnostics.csv"), row.names = FALSE, na = "")

  if (!is.null(paths$headline)) plot_measure_figure(paths$headline, "Headline CPI",
    file.path(output_dir, "fig_inflation_uncertainty_scenarios_headline.png"))
  if (!is.null(paths$cpi_trim)) plot_measure_figure(paths$cpi_trim, "CPI-trim",
    file.path(output_dir, "fig_inflation_uncertainty_scenarios_trim.png"))
  plot_combined_deltas(all_paths, file.path(output_dir, "fig_inflation_uncertainty_deltas.png"))

  write_inflation_summary(summaries, all_paths, blockers, latest, file.path(output_dir, "inflation_ccui_model_summary.md"))
  message("Wrote inflation scenario outputs to ", output_dir)
  invisible(all_paths)
}

write_inflation_summary <- function(summaries, paths, blockers, latest, file) {
  lines <- c("# Inflation equation with lagged CCUI v2 (Option A)", "",
    "> Results are **scenario-conditioned, not causal**. The CCUI coefficient is an association in a short sample.", "",
    "## Specification", "",
    "- Eq. 6 course specification (`07_equation_6.R`): `pi_t = b0 + b1 pi_(t-1) + b2 pi_e_t + b3 gap_(t-1) + b4 dln oil_t + b5 dln q_(t-1) + b6 dln import_t + b7 sc_t`, no COVID dummies.",
    "- Option A adds `ccui_lag1` = `ccui_v2_realtime_z` lagged one quarter (model-input z scale, not the 0-100 display scale). The lagged inflation term uses the same outcome measure.",
    sprintf("- Inference: OLS and Newey-West HAC (lag %d, no prewhitening, small-sample adjusted). delta-AIC = AIC(with CCUI) - AIC(without), same sample; negative favours CCUI.", HAC_LAG), "",
    "## Results", "",
    "| Measure | Series | Sample | CCUI coef (pp per 1 z) | HAC SE | OLS p | HAC p | delta-AIC | BG(1) p | BG(4) p | BP p |",
    "|---|---|---|---|---|---|---|---|---|---|---|")
  for (m in names(summaries)) {
    s <- summaries[[m]]
    lines <- c(lines, sprintf("| %s | %s | %s-%s (n=%d) | %s | %s | %s | %s | %s | %s | %s | %s |", m, s$label, s$first, s$last,
      s$n, fmt(s$coef), fmt(s$hac_se), fmt(s$ols_p), fmt(s$hac_p), fmt(s$daic, 2), fmt(s$diag$bg1_p), fmt(s$diag$bg4_p), fmt(s$diag$bp_p)))
  }
  lines <- c(lines, "", "## Interpretation", "")
  for (m in names(summaries)) {
    s <- summaries[[m]]
    sig <- if (!is.finite(s$hac_p)) "HAC significance unavailable" else if (s$hac_p < 0.05) "significant at 5% (HAC)" else if (s$hac_p < 0.10) "significant at 10% only (HAC)" else "not statistically significant (HAC)"
    fit <- if (is.finite(s$daic) && s$daic < -2) "CCUI improves AIC" else if (is.finite(s$daic) && s$daic > 2) "CCUI worsens AIC" else "AIC is roughly unchanged"
    end <- paths[paths$measure == m & paths$horizon == max(paths$horizon), ]
    lines <- c(lines, sprintf(paste0("- **%s**: a +1 z rise in lagged CCUI is associated with %s pp on inflation (%s); %s (delta-AIC %s). ",
      "At the end of the horizon the model-implied stress-vs-baseline gap is %s pp and easing-vs-baseline %s pp."),
      m, fmt(s$coef), sig, fit, fmt(s$daic, 2), fmt(end$baseline_delta[end$scenario == "stress"]), fmt(end$baseline_delta[end$scenario == "easing"])))
  }
  first <- paths[paths$horizon == 1L & paths$scenario == "baseline", ][1L, ]
  lines <- c(lines, "", "## Scenario design", "",
    sprintf("- Horizon: %d quarters starting %s. Starting CCUI v2 realtime z = %.3f (%s).", HORIZON, first$quarter, latest$ccui_v2_realtime_z, latest$quarter_label),
    "- Baseline: no shock (CCUI held at its latest level). Easing: -1 z. Stress: +1 z (about one standard deviation of the fixed-baseline index).",
    sprintf("- Shock path: `shock[h] = size x %.2f^(h-1)` (AR(1)-style persistence, from `run_uncertainty_scenarios.R`). The shock hits CCUI in the first projection quarter and enters inflation with a one-quarter lag, so the first-quarter delta is zero by construction.", DECAY),
    "- Other regressors are held at their latest estimation-sample values; lagged inflation updates recursively. Levels are therefore illustrative; deltas isolate the CCUI channel.",
    "- Bands: 5/16/50/84/95th percentiles from coefficient draws using the HAC covariance (plots show the 68% band). They exclude residual, future-regressor and specification uncertainty.")
  bands <- unique(vapply(summaries, function(s) s$band, ""))
  if (any(bands != "multivariate normal from HAC covariance"))
    lines <- c(lines, "- **Limitation:** HAC covariance was unavailable for at least one measure, so its paths are deterministic point paths and the percentile bands collapse onto them.")
  lines <- c(lines, "", "## Caveats", "",
    "- Short sample (about 37 quarters); the CCUI sign can be positive or negative (demand weakness vs cost-push/expectations) and is not forced.",
    "- The CCUI is a survey-based composite and a likely correlate of omitted shocks; coefficients are not causal. Real-time standardisation fixes parameters but not data vintages.",
    "- Scenarios are conditional stress tests, not forecasts.")
  if (length(blockers)) lines <- c(lines, "", "## Blockers", "", paste("-", blockers))
  lines <- c(lines, "", "## Reproduce", "",
    "```",
    "Rscript analysis/risk_scenarios/build_ccui_v2_realtime.R   # if ccui_v2_realtime_series.csv is missing",
    "Rscript analysis/risk_scenarios/run_inflation_uncertainty_scenarios.R",
    "```",
    "",
    "Inputs: `data/eq6_quarterly.csv` (optional columns `pi_headline`, `pi_trim`; headline falls back to the Eq. 6 `pi` series, CPI-trim is skipped with a blocker if `pi_trim` is absent) and `output/risk_scenarios/ccui_v2_realtime_series.csv`.",
    "Other outputs: `inflation_scenario_paths.csv`, `inflation_ccui_coefficients.csv`, `inflation_ccui_diagnostics.csv`, and the three `fig_inflation_uncertainty_*.png` figures.")
  writeLines(lines, file)
}

if (sys.nframe() == 0L) run_inflation_uncertainty_scenarios()
