# Helpers for the Option A inflation / lagged-CCUI scenario workflow.
# Requires sandwich and lmtest (already used by 07_equation_6.R).
suppressPackageStartupMessages({
  library(sandwich)
  library(lmtest)
})

INFL_SCENARIOS <- c(baseline = 0, easing = -1, stress = 1)
INFL_RHS <- c("pi_lag1", "pi_e", "gap_lag1", "dln_oil", "dln_q_lag1", "dln_import", "sc")
CCUI_TERM <- "ccui_lag1"
HAC_LAG <- 4L
EQ6_START <- 1995 * 4 + 0
EQ6_END <- 2026 * 4 + 1

lag1 <- function(x) c(NA_real_, utils::head(x, -1L))
quarter_index <- function(label) {
  m <- regmatches(label, regexec("^\\s*([0-9]{4})\\s*-?\\s*Q([1-4])\\s*$", label))
  vapply(m, function(p) if (length(p) == 3L) as.numeric(p[2]) * 4 + as.numeric(p[3]) - 1 else NA_real_, 0)
}
quarter_label <- function(idx) sprintf("%dQ%d", as.integer(idx %/% 4), as.integer(idx %% 4) + 1L)
quarter_date <- function(idx) as.Date(sprintf("%d-%02d-01", as.integer(idx %/% 4), 3L * as.integer(idx %% 4) + 1L))

# Pick the outcome series for a measure. Returns list(column, label) or NULL (blocker).
select_measure_column <- function(raw, measure) {
  usable <- function(col) col %in% names(raw) && sum(is.finite(raw[[col]])) > 0L
  if (measure == "headline") {
    if (usable("pi_headline")) return(list(column = "pi_headline", label = "headline CPI (pi_headline)"))
    if (usable("pi")) return(list(column = "pi",
      label = "Eq. 6 default `pi` (CPI ex-gasoline; no `pi_headline` column found)"))
  } else if (measure == "cpi_trim") {
    if (usable("pi_trim")) return(list(column = "pi_trim", label = "CPI-trim (pi_trim)"))
  }
  NULL
}

# Build the Eq. 6 regression frame for one outcome column plus lagged CCUI.
prepare_inflation_data <- function(raw, outcome, ccui) {
  raw$qi <- quarter_index(raw$quarter)
  if (anyNA(raw$qi) || anyDuplicated(raw$qi)) stop("Quarter must be unique and formatted 'YYYY QN'.", call. = FALSE)
  idx <- seq(min(raw$qi), max(max(raw$qi), EQ6_END))
  d <- data.frame(qi = idx)
  for (v in setdiff(names(raw), c("quarter", "qi"))) d[[v]] <- as.numeric(raw[[v]])[match(idx, raw$qi)]
  d$pi <- d[[outcome]]
  d$pi_lag1 <- lag1(d$pi)
  d$gap_lag1 <- lag1(d$output_gap)
  d$dln_oil <- log(d$oil_price) - lag1(log(d$oil_price))
  d$dln_q <- log(d$q_real) - lag1(log(d$q_real))
  d$dln_q_lag1 <- lag1(d$dln_q)
  d$dln_import <- log(d$import_price) - lag1(log(d$import_price))
  d$ccui_z <- ccui$ccui_v2_realtime_z[match(d$qi, ccui$qi)]
  d$ccui_lag1 <- lag1(d$ccui_z)
  d[d$qi >= EQ6_START & d$qi <= EQ6_END, ]
}

fit_inflation_models <- function(dat) {
  need <- c("pi", INFL_RHS, CCUI_TERM)
  est <- dat[complete.cases(dat[, need]), ]
  if (nrow(est) < 20L) stop(sprintf("Only %d complete observations (need >= 20).", nrow(est)), call. = FALSE)
  if (any(abs(diff(est$qi) - 1) > 0)) stop("Internal gaps in the estimation sample.", call. = FALSE)
  base <- stats::lm(stats::reformulate(INFL_RHS, "pi"), data = est)
  ccui <- stats::lm(stats::reformulate(c(INFL_RHS, CCUI_TERM), "pi"), data = est)
  list(data = est, base = base, ccui = ccui)
}

hac_vcov <- function(m) tryCatch(sandwich::NeweyWest(m, lag = HAC_LAG, prewhite = FALSE, adjust = TRUE),
                                 error = function(e) NULL)

coefficient_table <- function(m, measure, spec) {
  vc <- hac_vcov(m)
  ols <- summary(m)$coefficients
  out <- data.frame(measure = measure, spec = spec, term = rownames(ols),
                    estimate = ols[, 1], ols_se = ols[, 2], ols_p = ols[, 4],
                    hac_se = NA_real_, hac_p = NA_real_, row.names = NULL, stringsAsFactors = FALSE)
  if (!is.null(vc)) {
    ct <- lmtest::coeftest(m, vcov. = vc)
    out$hac_se <- ct[, 2]
    out$hac_p <- ct[, 4]
  }
  out
}

diagnostics_row <- function(m, measure, spec) {
  p <- function(f) tryCatch(f()$p.value, error = function(e) NA_real_)
  data.frame(measure = measure, spec = spec, n = stats::nobs(m),
             adj_r2 = summary(m)$adj.r.squared, AIC = stats::AIC(m),
             bg1_p = p(function() lmtest::bgtest(m, order = 1)),
             bg4_p = p(function() lmtest::bgtest(m, order = 4)),
             bp_p = p(function() lmtest::bptest(m)), stringsAsFactors = FALSE)
}

# Recursive inflation path. ccui_path[h] is the lagged-CCUI regressor in projection quarter h.
simulate_inflation_path <- function(beta, controls, last_pi, ccui_path) {
  pi_path <- numeric(length(ccui_path))
  prev <- last_pi
  for (h in seq_along(ccui_path)) {
    x <- c(`(Intercept)` = 1, controls, pi_lag1 = prev, ccui_lag1 = ccui_path[h])
    pi_path[h] <- sum(beta * x[names(beta)])
    prev <- pi_path[h]
  }
  pi_path
}

# Scenario paths (point + coefficient-draw bands) for one fitted measure.
build_scenario_paths <- function(fit, latest_ccui, measure, series_label, horizon, decay, draws) {
  est <- fit$data
  beta <- stats::coef(fit$ccui)
  last <- est[nrow(est), ]
  controls <- unlist(last[, c("pi_e", "gap_lag1", "dln_oil", "dln_q_lag1", "dln_import", "sc")])
  qs <- last$qi + seq_len(horizon)
  rows <- list()
  sims <- lapply(names(INFL_SCENARIOS), function(s) {
    shock <- make_shock_path(INFL_SCENARIOS[[s]], horizon, decay)
    # The shock hits CCUI in the first projection quarter; inflation sees it with a one-quarter lag.
    shock_lag <- c(0, shock[-horizon])
    list(shock = shock, ccui = latest_ccui + shock,
         ccui_lag = latest_ccui + shock_lag)
  })
  names(sims) <- names(INFL_SCENARIOS)
  path <- function(b, s) simulate_inflation_path(b, controls, last$pi, sims[[s]]$ccui_lag)
  q <- function(x) stats::quantile(x, c(0.05, 0.16, 0.5, 0.84, 0.95), names = FALSE)
  base_pt <- path(beta, "baseline")
  for (s in names(sims)) {
    pt <- path(beta, s)
    dr <- draws$draws
    lev <- delt <- matrix(NA_real_, nrow(dr), horizon)
    for (i in seq_len(nrow(dr))) {
      b <- stats::setNames(dr[i, ], names(beta))
      lev[i, ] <- path(b, s)
      delt[i, ] <- lev[i, ] - path(b, "baseline")
    }
    for (h in seq_len(horizon)) {
      ql <- q(lev[, h]); qd <- q(delt[, h])
      rows[[length(rows) + 1L]] <- data.frame(
        quarter = quarter_label(qs[h]), date = quarter_date(qs[h]), scenario = s, measure = measure,
        series_used = series_label, horizon = h, ccui_v2_realtime_z = sims[[s]]$ccui[h],
        shock_z = sims[[s]]$shock[h], projected_inflation = pt[h], baseline_delta = pt[h] - base_pt[h],
        projected_inflation_p05 = ql[1], projected_inflation_p16 = ql[2], projected_inflation_p50 = ql[3],
        projected_inflation_p84 = ql[4], projected_inflation_p95 = ql[5],
        baseline_delta_p05 = qd[1], baseline_delta_p16 = qd[2], baseline_delta_p50 = qd[3],
        baseline_delta_p84 = qd[4], baseline_delta_p95 = qd[5], band_method = draws$method,
        stringsAsFactors = FALSE)
    }
  }
  do.call(rbind, rows)
}

SCENARIO_COLORS <- c(baseline = "#333333", easing = "#2673B8", stress = "#C63D3D")
NOT_CAUSAL <- "Scenario-conditioned projections from a lagged-CCUI inflation equation; not causal estimates."

plot_delta_panel <- function(d, title, ylim = NULL) {
  d <- d[d$scenario != "baseline", ]
  if (is.null(ylim)) ylim <- range(c(d$baseline_delta_p16, d$baseline_delta_p84, d$baseline_delta, 0), finite = TRUE)
  hh <- sort(unique(d$horizon)); labs <- d$quarter[d$scenario == d$scenario[1L]]
  plot(NA, xlim = range(hh), ylim = ylim, xaxt = "n", xlab = "Quarter", ylab = "Difference from baseline (pp)", main = title)
  axis(1, at = hh, labels = labs, cex.axis = 0.85)
  abline(h = 0, col = "grey40", lty = 2)
  for (s in unique(d$scenario)) {
    x <- d[d$scenario == s, ]
    polygon(c(x$horizon, rev(x$horizon)), c(x$baseline_delta_p16, rev(x$baseline_delta_p84)),
            col = grDevices::adjustcolor(SCENARIO_COLORS[[s]], alpha.f = 0.15), border = NA)
    lines(x$horizon, x$baseline_delta, col = SCENARIO_COLORS[[s]], lwd = 2.2)
    points(x$horizon, x$baseline_delta, col = SCENARIO_COLORS[[s]], pch = 16, cex = 0.8)
  }
  legend("topleft", legend = c("Easing (-1 z)", "Stress (+1 z)"), col = SCENARIO_COLORS[c("easing", "stress")],
         lty = 1, lwd = 2, bty = "n", horiz = TRUE, cex = 0.85)
}

plot_levels_panel <- function(d, title) {
  hh <- sort(unique(d$horizon)); labs <- d$quarter[d$scenario == "baseline"]
  plot(NA, xlim = range(hh), ylim = range(d$projected_inflation, finite = TRUE), xaxt = "n",
       xlab = "Quarter", ylab = "Projected inflation, y/y (%)", main = title)
  axis(1, at = hh, labels = labs, cex.axis = 0.85)
  for (s in names(SCENARIO_COLORS)) {
    x <- d[d$scenario == s, ]
    lines(x$horizon, x$projected_inflation, col = SCENARIO_COLORS[[s]], lwd = 2)
    points(x$horizon, x$projected_inflation, col = SCENARIO_COLORS[[s]], pch = 16, cex = 0.7)
  }
  legend("topleft", legend = c("Baseline", "Easing", "Stress"), col = SCENARIO_COLORS, lty = 1, lwd = 2,
         bty = "n", horiz = TRUE, cex = 0.85)
}

plot_measure_figure <- function(d, measure_title, file) {
  grDevices::png(file, width = 11, height = 8, units = "in", res = 200)
  on.exit(grDevices::dev.off())
  graphics::par(mfrow = c(2, 1), mar = c(4, 4.5, 3, 1), oma = c(2, 0, 0, 0))
  plot_levels_panel(d, paste(measure_title, "- projected inflation by uncertainty scenario"))
  plot_delta_panel(d, paste(measure_title, "- difference from baseline (shaded: 68% coefficient band)"))
  graphics::mtext(NOT_CAUSAL, side = 1, outer = TRUE, cex = 0.8, line = 0.5)
}

plot_combined_deltas <- function(paths, file) {
  measures <- unique(paths$measure)
  grDevices::png(file, width = 12, height = 6, units = "in", res = 200)
  on.exit(grDevices::dev.off())
  graphics::par(mfrow = c(1, length(measures)), mar = c(4, 4.5, 3, 1), oma = c(2, 0, 0, 0))
  nz <- paths[paths$scenario != "baseline", ]
  ylim <- range(c(nz$baseline_delta_p16, nz$baseline_delta_p84, 0), finite = TRUE)
  for (m in measures) plot_delta_panel(paths[paths$measure == m, ], paste(m, "inflation: delta vs baseline"), ylim)
  graphics::mtext(NOT_CAUSAL, side = 1, outer = TRUE, cex = 0.8, line = 0.5)
}
