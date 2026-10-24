source("analysis/risk_scenarios/build_ccui_v2_realtime.R")
source("analysis/risk_scenarios/run_uncertainty_scenarios.R")

dates <- seq(as.Date("2014-10-01"), by = "3 months", length.out = 24L)
survey <- data.frame(
  date = dates,
  lose_job_y = seq_len(24L),
  lose_job_p = seq_len(24L) + 1,
  lose_job_s = seq_len(24L) + 2,
  find_job_y = 50 - seq_len(24L),
  find_job_p = 51 - seq_len(24L),
  find_job_s = 52 - seq_len(24L),
  inflation_uncertainty_short = seq_len(24L) / 10
)
epu <- data.frame(date = dates, epu_index = 100 + seq_len(24L))
index <- build_realtime_series(survey, epu)
baseline <- index$series[index$series$date >= BASE_START & index$series$date <= BASE_END, ]
stopifnot(abs(mean(baseline$household_risk_z)) < 1e-10)
stopifnot(abs(mean(baseline$epu_z)) < 1e-10)
stopifnot(isTRUE(all.equal(
  baseline$ccui_v2_realtime_0_100,
  BASE_LEVEL + BASE_SCALE * baseline$ccui_v2_realtime_z
)))
output_dir <- tempfile("ccui-risk-scenarios-")
write_realtime_outputs(index, output_dir)
saved <- read.csv(file.path(output_dir, "ccui_v2_realtime_series.csv"))
stopifnot(nrow(saved) == nrow(index$series))
stopifnot(all(c("ccui_v2_realtime_z", "ccui_v2_realtime_0_100") %in% names(saved)))

project_index <- build_realtime_series(
  read.csv("CCUI/data/processed/csce_components.csv", stringsAsFactors = FALSE),
  read.csv("CCUI/data/raw/epu_index.csv", stringsAsFactors = FALSE)
)
existing_fixed <- read.csv("CCUI/data/processed/ccui_realtime_fixedbase.csv")
stopifnot(isTRUE(all.equal(
  project_index$series$ccui_v2_realtime_0_100,
  existing_fixed$ccui,
  tolerance = 1e-8
)))

shock <- make_shock_path(1, horizon = 4L, decay = 0.5)
stopifnot(isTRUE(all.equal(shock, c(1, 0.5, 0.25, 0.125))))
draws <- draw_coefficients(c(a = 1, b = -1), NULL)
stopifnot(nrow(draws$draws) == 1L, identical(draws$method, "point-path fallback"))
sampled <- draw_coefficients(c(a = 1, b = -1), diag(c(0.04, 0.09)), n = 500L)
stopifnot(identical(dim(sampled$draws), c(500L, 2L)))

terms <- c("(Intercept)", "dln_ydisp", "r_gap_lag1",
           "d_unc_ccui_v2_realtime", "dln_c_lag1")
beta <- c(0.001, 0.2, -0.01, -0.05, 0.4)
write.csv(data.frame(term = terms, estimate = beta),
          file.path(output_dir, "eq3_ccui_v2_realtime_coefficients.csv"),
          row.names = FALSE)
covariance <- diag(rep(0.0001, length(terms)))
dimnames(covariance) <- list(terms, terms)
covariance_file <- data.frame(term = terms, covariance, check.names = FALSE)
names(covariance_file) <- c("term", terms)
write.csv(covariance_file,
          file.path(output_dir, "eq3_ccui_v2_realtime_hac_covariance.csv"),
          row.names = FALSE)
controls <- c(1, 0.01, 0.02, 0, 0.005)
write.csv(data.frame(term = terms, value = controls),
          file.path(output_dir, "eq3_ccui_v2_realtime_inputs.csv"),
          row.names = FALSE)
write.csv(data.frame(
  variant = "unc_ccui_v2_realtime",
  form = "change",
  n = 20,
  first_quarter = "2015 Q1",
  last_quarter = "2020 Q3",
  last_dln_c = 0.01,
  last_quarter_date = "2020-07-01",
  unc_term = "d_unc_ccui_v2_realtime",
  hac_lag = 4,
  covariance_method = "test covariance"
), file.path(output_dir, "eq3_ccui_v2_realtime_model_metadata.csv"), row.names = FALSE)
scenario_paths <- run_uncertainty_scenarios(output_dir)
stopifnot(nrow(scenario_paths) == HORIZON * length(SHOCKS))
stopifnot(all(c("consumption_index_p05", "consumption_index_p95",
                "delta_vs_baseline_index_p05", "delta_vs_baseline_index_p95") %in%
              names(scenario_paths)))
first_quarter <- scenario_paths$quarter == "2020Q4"
stopifnot(scenario_paths$delta_vs_baseline_index[
  first_quarter & scenario_paths$scenario == "stress"
] < 0)
stopifnot(scenario_paths$delta_vs_baseline_index[
  first_quarter & scenario_paths$scenario == "easing"
] > 0)
stopifnot(all(scenario_paths$delta_vs_baseline_index[
  scenario_paths$scenario == "baseline"
] == 0))
stopifnot(any(scenario_paths$consumption_index_p95 >
              scenario_paths$consumption_index_p05))
stopifnot(file.exists(file.path(output_dir, "fig_uncertainty_scenarios.png")))
stopifnot(file.exists(file.path(output_dir, "scenario_assumptions.md")))
unlink(output_dir, recursive = TRUE)

message("Risk scenario focused tests passed.")
