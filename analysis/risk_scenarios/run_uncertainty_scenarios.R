HORIZON <- 6L
DECAY <- 0.75
SHOCKS <- c(baseline = 0, easing = -1, stress = 1, severe_stress = 2)
N_DRAWS <- 500L
DRAW_SEED <- 2027L

make_shock_path <- function(size, horizon = HORIZON, decay = DECAY) {
  if (horizon < 1L || !is.finite(decay) || decay < 0 || decay > 1) {
    stop("Horizon must be positive and decay must be between 0 and 1", call. = FALSE)
  }
  if (size == 0) return(rep(0, horizon))
  size * decay ^ (seq_len(horizon) - 1L)
}

draw_coefficients <- function(beta, covariance, n = N_DRAWS, seed = DRAW_SEED) {
  if (is.null(covariance) || !is.matrix(covariance) ||
      !all(dim(covariance) == length(beta)) || any(!is.finite(covariance))) {
    return(list(draws = matrix(beta, nrow = 1L), method = "point-path fallback"))
  }
  covariance <- (covariance + t(covariance)) / 2
  eig <- eigen(covariance, symmetric = TRUE)
  if (any(!is.finite(eig$values))) {
    return(list(draws = matrix(beta, nrow = 1L), method = "point-path fallback"))
  }
  factor <- eig$vectors %*% diag(sqrt(pmax(eig$values, 0)), nrow = length(beta))
  set.seed(seed)
  draws <- matrix(stats::rnorm(n * length(beta)), nrow = n) %*% t(factor)
  draws <- sweep(draws, 2L, beta, "+")
  list(draws = draws, method = "multivariate normal from HAC covariance")
}

simulate_consumption_path <- function(beta, controls, last_growth, shock_path, unc_term) {
  horizon <- length(shock_path)
  growth <- index <- numeric(horizon)
  previous_growth <- last_growth
  previous_shock <- 0
  previous_index <- 100
  for (h in seq_len(horizon)) {
    x <- controls
    x[unc_term] <- shock_path[h] - previous_shock
    if ("dln_c_lag1" %in% names(x)) x[["dln_c_lag1"]] <- previous_growth
    growth[h] <- sum(beta[names(x)] * x)
    index[h] <- previous_index * exp(growth[h])
    previous_growth <- growth[h]
    previous_index <- index[h]
    previous_shock <- shock_path[h]
  }
  list(growth = growth, index = index)
}

load_covariance <- function(path, terms) {
  if (!file.exists(path)) return(NULL)
  data <- tryCatch(read.csv(path, check.names = FALSE, stringsAsFactors = FALSE),
                   error = function(e) NULL)
  if (is.null(data) || !"term" %in% names(data) ||
      !all(terms %in% data$term) || !all(terms %in% names(data))) return(NULL)
  covariance <- as.matrix(data[match(terms, data$term), terms, drop = FALSE])
  storage.mode(covariance) <- "double"
  if (any(!is.finite(covariance))) return(NULL)
  covariance
}

run_uncertainty_scenarios <- function(output_dir = "output/risk_scenarios") {
  model_dir <- output_dir
  series_path <- file.path(output_dir, "ccui_v2_realtime_series.csv")
  coefficient_path <- file.path(model_dir, "eq3_ccui_v2_realtime_coefficients.csv")
  controls_path <- file.path(model_dir, "eq3_ccui_v2_realtime_inputs.csv")
  metadata_path <- file.path(model_dir, "eq3_ccui_v2_realtime_model_metadata.csv")
  required <- c(series_path, coefficient_path, controls_path, metadata_path)
  missing <- required[!file.exists(required)]
  if (length(missing)) {
    stop(
      "Missing scenario inputs: ", paste(missing, collapse = ", "),
      ". Run the real-time builder, then 04_equation_3.R, before this script.",
      call. = FALSE
    )
  }

  series <- read.csv(series_path, stringsAsFactors = FALSE)
  series$date <- as.Date(series$date)
  series <- series[order(series$date), ]
  series <- series[is.finite(series$ccui_v2_realtime_z), ]
  if (!nrow(series)) stop("No usable CCUI v2 observations were found.", call. = FALSE)
  latest <- tail(series, 1L)

  coefficients <- read.csv(coefficient_path, stringsAsFactors = FALSE)
  if (!all(c("term", "estimate") %in% names(coefficients)) ||
      anyDuplicated(coefficients$term)) {
    stop("Eq. 3 coefficient file has an unexpected format.", call. = FALSE)
  }
  beta <- setNames(coefficients$estimate, coefficients$term)
  if (any(!is.finite(beta))) {
    stop("Eq. 3 contains non-finite or aliased coefficients.", call. = FALSE)
  }
  input_data <- read.csv(controls_path, stringsAsFactors = FALSE)
  if (!all(c("term", "value") %in% names(input_data))) {
    stop("Eq. 3 model-input file has an unexpected format.", call. = FALSE)
  }
  controls <- setNames(input_data$value, input_data$term)
  if (any(!is.finite(controls))) {
    stop("Eq. 3 model controls contain non-finite values.", call. = FALSE)
  }
  model_meta <- read.csv(metadata_path, stringsAsFactors = FALSE)
  if (nrow(model_meta) != 1L ||
      !all(c("last_dln_c", "last_quarter_date", "unc_term") %in%
                                     names(model_meta))) {
    stop("Eq. 3 model metadata has an unexpected format.", call. = FALSE)
  }
  if (as.Date(model_meta$last_quarter_date[[1L]]) != latest$date[[1L]]) {
    stop("The latest CCUI quarter does not match the latest fitted Eq. 3 quarter.",
         call. = FALSE)
  }
  unc_term <- as.character(model_meta$unc_term[[1L]])
  if (!all(names(beta) %in% names(controls)) || !unc_term %in% names(beta)) {
    stop("Model inputs do not match the fitted Eq. 3 coefficient terms.", call. = FALSE)
  }
  covariance <- load_covariance(
    file.path(model_dir, "eq3_ccui_v2_realtime_hac_covariance.csv"), names(beta)
  )
  draws <- draw_coefficients(beta, covariance)

  shock_paths <- lapply(SHOCKS, make_shock_path)
  scenario_names <- names(SHOCKS)
  h <- HORIZON
  path_draws <- array(NA_real_, dim = c(nrow(draws$draws), length(SHOCKS), h))
  growth_draws <- path_draws
  point_paths <- vector("list", length(SHOCKS))
  names(point_paths) <- scenario_names
  for (s in seq_along(SHOCKS)) {
    point_paths[[s]] <- simulate_consumption_path(
      beta, controls, model_meta$last_dln_c[[1L]], shock_paths[[s]], unc_term
    )
  }
  for (draw in seq_len(nrow(draws$draws))) {
    draw_beta <- setNames(draws$draws[draw, ], names(beta))
    for (s in seq_along(SHOCKS)) {
      path <- simulate_consumption_path(
        draw_beta, controls, model_meta$last_dln_c[[1L]], shock_paths[[s]], unc_term
      )
      path_draws[draw, s, ] <- path$index
      growth_draws[draw, s, ] <- path$growth
    }
  }

  start_date <- as.Date(model_meta$last_quarter_date[[1L]])
  projection_dates <- seq(start_date, by = "3 months", length.out = HORIZON + 1L)[-1L]
  quarter_labels <- paste(format(projection_dates, "%Y"), "Q",
                          (as.integer(format(projection_dates, "%m")) - 1L) %/% 3L + 1L,
                          sep = "")
  quantile_cols <- function(x, prefix) {
    if (length(x) == 1L) return(setNames(rep(x, 3L), paste0(prefix, c("_p05", "_p50", "_p95"))))
    setNames(as.numeric(stats::quantile(x, c(0.05, 0.5, 0.95), na.rm = TRUE)),
             paste0(prefix, c("_p05", "_p50", "_p95")))
  }

  rows <- list()
  for (s in seq_along(SHOCKS)) {
    for (step in seq_len(HORIZON)) {
      baseline_draw <- path_draws[, 1L, step]
      delta_draw <- path_draws[, s, step] - baseline_draw
      row <- data.frame(
        quarter = quarter_labels[step],
        date = projection_dates[step],
        scenario = scenario_names[s],
        uncertainty_z = latest$ccui_v2_realtime_z + shock_paths[[s]][step],
        shock_z = shock_paths[[s]][step],
        consumption_growth_pct = 100 * point_paths[[s]]$growth[step],
        consumption_index = point_paths[[s]]$index[step],
        delta_vs_baseline_index = point_paths[[s]]$index[step] -
          point_paths[[1L]]$index[step],
        stringsAsFactors = FALSE
      )
      row <- cbind(
        row,
        as.data.frame(as.list(quantile_cols(path_draws[, s, step], "consumption_index"))),
        as.data.frame(as.list(quantile_cols(delta_draw, "delta_vs_baseline_index"))),
        as.data.frame(as.list(quantile_cols(100 * growth_draws[, s, step],
                                            "consumption_growth_pct")))
      )
      rows[[length(rows) + 1L]] <- row
    }
  }
  paths <- do.call(rbind, rows)
  write.csv(paths, file.path(output_dir, "scenario_paths.csv"),
            row.names = FALSE, na = "")

  scenario_metadata <- read.csv(metadata_path, stringsAsFactors = FALSE)
  sample <- sprintf("%s–%s (N=%s)", scenario_metadata$first_quarter[[1L]],
                    scenario_metadata$last_quarter[[1L]], scenario_metadata$n[[1L]])
  generated <- format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = "UTC")
  covariance_note <- if (draws$method == "multivariate normal from HAC covariance") {
    sprintf(paste0(
      "%d multivariate-normal coefficient draws from the Eq. 3 Newey–West covariance ",
      "matrix (HAC lag %s; seed %d). The covariance matrix is symmetrized and ",
      "negative eigenvalues are truncated to zero before drawing."
    ), nrow(draws$draws), scenario_metadata$hac_lag[[1L]], DRAW_SEED)
  } else {
    "Coefficient covariance was unavailable or invalid; paths use the point estimates only and the exported percentile bands collapse to that point path."
  }
  assumptions <- c(
    "# Uncertainty scenario assumptions",
    "",
    paste("Generated:", generated, "UTC"),
    "",
    "## Scenario setup",
    "",
    "- Driver: fixed-baseline CCUI v2 composite-z (`ccui_v2_realtime_z`); the latest available observation is the starting level.",
    "- Baseline: no additional uncertainty shock; the CCUI level is held at its latest observation.",
    "- Easing / stress: an immediate -1 / +1 composite-z shock, respectively; severe stress is +2 composite-z.",
    sprintf("- Shock persistence: shock level decays geometrically as `shock[h] = shock[1] × %.2f^(h-1)`; horizon: %d quarters.", DECAY, HORIZON),
    sprintf("- Latest observed CCUI v2: %s, z = %.4f; easing/stress sizes are incremental to this level.",
            latest$quarter_label[[1L]], latest$ccui_v2_realtime_z[[1L]]),
    "- Eq. 3 uses the first difference of uncertainty; scenario changes are the quarter-to-quarter difference in the shocked CCUI level.",
    "- Projection conditions: hold the latest observed non-uncertainty Eq. 3 regressors constant; recursively update lagged consumption growth. Consumption is normalized to 100 in the last observed quarter.",
    "",
    "## Equation and uncertainty",
    "",
    sprintf("- Model: Eq. 3 single-equation OLS consumption growth, with first-differenced CCUI v2 and the existing COVID impulse controls; sample %s.", sample),
    "- Model source: `04_equation_3.R`; estimated coefficients and HAC covariance are exported from that equation workflow. The uncertainty coefficient is conditional, not a causal parameter or VARX/IRF.",
    paste("-", covariance_note),
    "- Bands are 5th–95th percentile coefficient-parameter bands; they do not include future regressor, residual, or model-specification uncertainty.",
    "",
    "## Caveats",
    "",
    "- The effective CCUI/Eq. 3 sample is short. The repo’s Eq. 3 comparison reports weak and often statistically insignificant uncertainty associations; scenario paths are conditional stress tests, not forecasts or causal estimates.",
    "- The fixed-baseline index can already be far above its calibration-period range; positive shocks are incremental and may imply extrapolation.",
    "- Regressors other than uncertainty are frozen at their latest fitted-sample values, so absolute consumption paths are illustrative. Deltas isolate the model-implied uncertainty channel under that condition.",
    "- The real-time index fixes standardization parameters, but source files may be revised and historical release vintages are not reconstructed."
  )
  writeLines(assumptions, file.path(output_dir, "scenario_assumptions.md"))
  plot_scenarios(paths, file.path(output_dir, "fig_uncertainty_scenarios.png"))
  message("Wrote scenario paths, figure, and assumptions to ", output_dir)
  invisible(paths)
}

plot_scenarios <- function(paths, file) {
  colors <- c(
    baseline = "#333333", easing = "#2673B8",
    stress = "#C63D3D", severe_stress = "#8C2D6B"
  )
  scenarios <- names(SHOCKS)
  limits <- range(c(paths$consumption_index_p05, paths$consumption_index_p95), finite = TRUE)
  grDevices::png(file, width = 12, height = 6.6, units = "in", res = 220)
  on.exit(grDevices::dev.off())
  plot(NA, xlim = c(1, HORIZON), ylim = limits, xaxt = "n",
       xlab = "Quarter ahead", ylab = "Consumption index (last observed quarter = 100)",
       main = "Consumption paths under uncertainty scenarios",
       sub = "Scenario-conditioned projections from Eq. 3; not causal estimates",
       cex.main = 1.25, cex.lab = 1.05, cex.sub = 0.9)
  axis(1, at = seq_len(HORIZON), labels = unique(paths$quarter))
  abline(h = 100, col = "grey85", lty = 3)
  for (scenario in scenarios) {
    d <- paths[paths$scenario == scenario, ]
    polygon(c(seq_len(HORIZON), rev(seq_len(HORIZON))),
            c(d$consumption_index_p05, rev(d$consumption_index_p95)),
            col = grDevices::adjustcolor(colors[[scenario]], alpha.f = 0.13),
            border = NA)
  }
  for (scenario in scenarios) {
    d <- paths[paths$scenario == scenario, ]
    lines(seq_len(HORIZON), d$consumption_index, col = colors[[scenario]],
          lwd = if (scenario == "baseline") 2.4 else 2)
    points(seq_len(HORIZON), d$consumption_index, col = colors[[scenario]], pch = 16, cex = 0.7)
  }
  legend("topleft", legend = c("Baseline", "Easing", "Stress", "Severe stress"),
         col = colors, lty = 1, lwd = 2, bty = "n", horiz = TRUE, cex = 0.85)
}

if (sys.nframe() == 0L) run_uncertainty_scenarios()
