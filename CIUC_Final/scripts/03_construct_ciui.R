# Construct reproducible RESEARCH PROTOTYPES and cautiously enable Canadian CIUI
# only when official component files and explicitly reviewed calibration windows exist.
load_candidate_settings <- function(path = "data/config_candidate_calibration.csv") {
  conf <- read_required_csv(path, c("version", "training_start", "training_end",
                                   "minimum_quarters", "review_status"))
  assert_unique(conf$version, "candidate calibration configuration")
  conf
}
maybe_canadian_index <- function(q, component_names, weights, version, conf) {
  setup <- conf[conf$version == version, , drop = FALSE]
  if (nrow(setup) != 1L) stop("Configuration missing for ", version)
  if (!identical(setup$review_status, "APPROVED")) return(rep(NA_real_, nrow(q)))
  if (is.na(setup$training_start) || is.na(setup$training_end) ||
      !nzchar(setup$training_start) || !nzchar(setup$training_end))
    stop("An approved version requires an explicit calibration window: ", version)
  a <- quarter_start(setup$training_start)
  b <- quarter_start(setup$training_end)
  if (a > b) stop("Invalid calibration window for ", version)
  mask <- quarter_start(q$quarter) >= a & quarter_start(q$quarter) <= b
  required <- complete_quarters(setup$training_start, setup$training_end)
  if (length(required) != sum(mask))
    stop(version, ": quarterly baseline is incomplete.")
  if (abs(sum(weights) - 1) > 1e-10 || length(weights) != length(component_names))
    stop("Invalid weights for ", version)
  min_quarters <- as.integer(setup$minimum_quarters)
  if (!is.finite(min_quarters) || min_quarters < 8L) stop("Bad minimum_quarters.")
  if (sum(mask) < min_quarters) stop(version, ": calibration window too short.")
  if (any(!is.finite(as.matrix(q[mask, component_names, drop = FALSE]))))
    stop(version, ": required calibration components are missing.")
  if (any(!is.finite(as.matrix(q[, component_names, drop = FALSE])))) {
    # Partial coverage is valid outside the calibration period; only complete rows
    # yield a composite score.
  }
  standardized <- sapply(component_names, function(nm) {
    training_z(q[[nm]], mask, paste(version, nm), min_quarters,
               expected_n = sum(mask))$z
  })
  complete <- rowSums(is.finite(standardized)) == length(component_names)
  score <- rep(NA_real_, nrow(q))
  score[complete] <- as.vector(standardized[complete, , drop = FALSE] %*% weights)
  score
}
construct_ciui <- function(q) {
  assert_unique(q$quarter, "CIUI quarters")
  q$quarter_start <- quarter_start(q$quarter)
  q$log_epu <- ifelse(is.finite(q$epu_mean) & q$epu_mean > 0,
                      log(q$epu_mean), NA_real_)
  q$log_us_vix <- ifelse(is.finite(q$us_vix_mean) & q$us_vix_mean > 0,
                         log(q$us_vix_mean), NA_real_)
  calibration <- q$quarter_start >= as.Date("2004-01-01") &
                 q$quarter_start <= as.Date("2019-10-01")
  if (sum(calibration) != 64L) stop("Expected 64 training quarters.")
  a <- training_z(q$log_epu, calibration, "EPU", 64L, 64L)
  b <- training_z(q$log_us_vix, calibration, "US VIX", 64L, 64L)
  q$epu_only_z <- a$z
  q$us_vix_external_z <- b$z
  complete <- is.finite(q$epu_only_z) & is.finite(q$us_vix_external_z)
  q$external_equal <- ifelse(complete, 0.5 * a$z + 0.5 * b$z, NA_real_)
  q$external_epu75 <- ifelse(complete, 0.75 * a$z + 0.25 * b$z, NA_real_)
  q$ciui_canadian_core_z <- NA_real_
  q$ciui_canadian_extended_z <- NA_real_
  # These are intentionally empty until source procurement AND reviewer approval.
  vixi <- read_candidate_component("data/raw/canadian_vixi_quarterly.csv", "vixi_mean")
  blp <- read_candidate_component("data/raw/blp_subjective_uncertainty_quarterly.csv", "blp_sd")
  conf <- load_candidate_settings()
  for (part in list(vixi, blp)) {
    if (nrow(part)) {
      q <- merge(q, part, by = "quarter", all.x = TRUE, sort = FALSE)
      q <- q[order(quarter_start(q$quarter)), , drop = FALSE]
      rownames(q) <- NULL
    }
  }
  if (!("vixi_mean" %in% names(q))) q$vixi_mean <- NA_real_
  if (!("blp_sd" %in% names(q))) q$blp_sd <- NA_real_
  q$log_vixi <- ifelse(is.finite(q$vixi_mean) & q$vixi_mean > 0,
                       log(q$vixi_mean), NA_real_)
  q$blp_uncertainty <- ifelse(is.finite(q$blp_sd) & q$blp_sd >= 0,
                               q$blp_sd, NA_real_)
  # Common overlapping training windows are required. Never use US VIX as VIXI.
  if (any(is.finite(q$log_vixi))) {
    q$ciui_canadian_core_z <- maybe_canadian_index(
      q, c("log_epu", "log_vixi"), c(0.5, 0.5), "core", conf)
  }
  if (any(is.finite(q$log_vixi)) && any(is.finite(q$blp_uncertainty))) {
    q$ciui_canadian_extended_z <- maybe_canadian_index(
      q, c("log_epu", "log_vixi", "blp_uncertainty"),
      rep(1/3, 3), "extended", conf)
  }
  q$ciui_status <- ifelse(is.finite(q$ciui_canadian_core_z),
                          "CANDIDATE CORE: awaiting economic validation",
                          "CORE NOT AVAILABLE: VIXI or calibration approval missing")
  calibrations <- data.frame(
    component = c("Canadian EPU, log quarterly mean", "US VIX, log quarterly mean; EXTERNAL"),
    start = "2004Q1", end = "2019Q4",
    n = c(a$n, b$n), mean = c(a$mean, b$mean), sample_sd = c(a$sd, b$sd))
  write_csv(calibrations, "output/tables/calibration_parameters.csv")
  write_csv(q, "data/processed/ciui_research_series.csv")
  list(index = q, calibration = calibrations)
}
