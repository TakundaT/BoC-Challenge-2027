BASE_START <- as.Date("2014-10-01")
BASE_END <- as.Date("2019-10-01")
BASE_LEVEL <- 100
BASE_SCALE <- 10
HOUSEHOLD_WEIGHTS <- c(lose_job = 0.4, find_job = -0.4, inflation = 0.2)
CCUI_WEIGHTS <- c(household = 0.5, epu = 0.5)

quarter_start <- function(date) {
  date <- as.Date(date)
  parts <- as.POSIXlt(date, tz = "UTC")
  month <- (parts$mon %/% 3) * 3 + 1
  as.Date(sprintf("%04d-%02d-01", parts$year + 1900, month))
}

fixed_z <- function(x, dates, start = BASE_START, end = BASE_END, label = "series") {
  baseline <- x[!is.na(dates) & dates >= start & dates <= end & is.finite(x)]
  if (length(baseline) < 8L) {
    stop("Fewer than 8 usable baseline observations for ", label, call. = FALSE)
  }
  center <- mean(baseline)
  spread <- stats::sd(baseline)
  if (!is.finite(spread) || spread <= 0) {
    stop("Baseline standard deviation is not positive for ", label, call. = FALSE)
  }
  list(z = (x - center) / spread, mean = center, sd = spread, n = length(baseline))
}

quarterly_epu <- function(epu) {
  epu$date <- as.Date(epu$date)
  if (anyNA(epu$date) || any(!is.finite(epu$epu_index)) || any(epu$epu_index <= 0)) {
    stop("EPU dates must be valid and EPU values must be positive and finite.",
         call. = FALSE)
  }
  epu$quarter <- quarter_start(epu$date)
  median_gap <- stats::median(as.numeric(diff(sort(unique(epu$date)))), na.rm = TRUE)
  monthly <- is.finite(median_gap) && median_gap <= 60
  groups <- split(epu$epu_index, format(epu$quarter, "%Y-%m-%d"))
  out <- data.frame(
    quarter = as.Date(names(groups)),
    epu_index = vapply(groups, mean, numeric(1), na.rm = TRUE),
    n = vapply(groups, function(x) sum(is.finite(x)), integer(1))
  )
  if (monthly) out <- out[out$n == 3L, , drop = FALSE]
  out$epu_log <- log(out$epu_index)
  out
}

build_realtime_series <- function(survey, epu) {
  required <- c(
    "date", "lose_job_y", "lose_job_p", "lose_job_s",
    "find_job_y", "find_job_p", "find_job_s", "inflation_uncertainty_short"
  )
  missing <- setdiff(required, names(survey))
  if (length(missing)) {
    stop("Missing survey columns: ", paste(missing, collapse = ", "), call. = FALSE)
  }
  if (!all(c("date", "epu_index") %in% names(epu))) {
    stop("EPU data must contain date and epu_index columns", call. = FALSE)
  }

  survey$date <- as.Date(survey$date)
  if (anyNA(survey$date)) stop("Survey dates must be valid.", call. = FALSE)
  survey$quarter <- quarter_start(survey$date)
  if (anyDuplicated(survey$quarter)) {
    stop("Survey data contain duplicate quarters", call. = FALSE)
  }
  survey$lose_job_avg <- rowMeans(survey[c("lose_job_y", "lose_job_p", "lose_job_s")],
                                  na.rm = TRUE)
  survey$find_job_avg <- rowMeans(survey[c("find_job_y", "find_job_p", "find_job_s")],
                                  na.rm = TRUE)
  survey$lose_job_avg[!is.finite(survey$lose_job_avg)] <- NA_real_
  survey$find_job_avg[!is.finite(survey$find_job_avg)] <- NA_real_

  lose <- fixed_z(survey$lose_job_avg, survey$quarter, label = "job-loss expectations")
  find <- fixed_z(survey$find_job_avg, survey$quarter, label = "job-finding expectations")
  inflation <- fixed_z(survey$inflation_uncertainty_short, survey$quarter,
                       label = "inflation uncertainty")
  survey$household_risk_raw <- HOUSEHOLD_WEIGHTS[["lose_job"]] * lose$z +
    HOUSEHOLD_WEIGHTS[["find_job"]] * find$z +
    HOUSEHOLD_WEIGHTS[["inflation"]] * inflation$z
  household <- fixed_z(survey$household_risk_raw, survey$quarter,
                       label = "household/labour risk")

  epu_q <- quarterly_epu(epu)
  data <- merge(survey, epu_q, by = "quarter", all.x = TRUE, sort = TRUE)
  epu <- fixed_z(data$epu_log, data$quarter, label = "log EPU")
  data$household_risk_z <- household$z[match(data$quarter, survey$quarter)]
  data$epu_z <- epu$z
  data$ccui_v2_realtime_z <- CCUI_WEIGHTS[["household"]] * data$household_risk_z +
    CCUI_WEIGHTS[["epu"]] * data$epu_z
  data$ccui_v2_realtime_0_100 <- BASE_LEVEL + BASE_SCALE * data$ccui_v2_realtime_z
  data <- data[is.finite(data$ccui_v2_realtime_z), , drop = FALSE]
  data$date <- data$quarter
  data$quarter_label <- paste(format(data$quarter, "%Y"), "Q",
                              (as.integer(format(data$quarter, "%m")) - 1L) %/% 3L + 1L,
                              sep = "")
  data <- data[order(data$quarter), ]

  stats <- list(
    lose = lose, find = find, inflation = inflation, household = household, epu = epu
  )
  list(series = data, stats = stats)
}

write_realtime_outputs <- function(result, output_dir = "output/risk_scenarios") {
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  series <- result$series
  write.csv(
    series[c("quarter_label", "date", "household_risk_z", "epu_z",
             "ccui_v2_realtime_z", "ccui_v2_realtime_0_100")],
    file.path(output_dir, "ccui_v2_realtime_series.csv"),
    row.names = FALSE, na = ""
  )

  fmt <- function(x) sprintf("%.8f", x)
  stats <- result$stats
  labels <- c(
    lose = "Mean job-loss expectation",
    find = "Mean job-finding expectation",
    inflation = "Inflation uncertainty",
    household = "Weighted household-risk composite",
    epu = "Log EPU"
  )
  names(stats) <- names(labels)
  baseline_rows <- vapply(names(stats), function(key) {
    x <- stats[[key]]
    sprintf("| %s | %d | %s | %s |", labels[[key]], x$n, fmt(x$mean), fmt(x$sd))
  }, character(1))
  metadata <- c(
    "# CCUI v2 real-time fixed-baseline series",
    "",
    sprintf("Generated: %s UTC", format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = "UTC")),
    "",
    "## Construction",
    "",
    sprintf("Calibration window: **%s through %s** (quarter-start dates; 2014Q4–2019Q4).",
            BASE_START, BASE_END),
    "",
    "Within that fixed window, z-score the mean job-loss expectation, mean job-finding expectation, and short-term inflation uncertainty separately. Form household risk as `0.4 z(loss) - 0.4 z(finding) + 0.2 z(inflation uncertainty)`, then standardize that composite over the same window. Standardize the natural log of quarterly Canadian EPU over the same window. The model-input scale is `0.5 household_risk_z + 0.5 epu_z`; the display scale is `100 + 10 × model-input scale` (100 is the baseline-period mean and 10 points represent one composite-z unit).",
    "",
    "The survey component is already quarterly. Monthly EPU is averaged only for complete quarters; quarterly EPU data are aligned to quarter-start dates. Sample standard deviations (`n - 1`) are used throughout.",
    "",
    "## Baseline calibration statistics",
    "",
    "| Component | Baseline observations | Mean | Sample SD |",
    "|---|---:|---:|---:|",
    baseline_rows,
    "",
    "## Caveats",
    "",
    "This is a fixed-baseline index built from the latest processed survey and EPU files, not a fully vintage-clean historical real-time reconstruction. The household/labour survey begins in 2014Q4, so the fixed calibration is short. The 0–100 presentation scale is not bounded and can be below 0 or above 100. Scenario inputs use the unbounded composite-z scale; avoid interpreting the display score as a probability."
  )
  writeLines(metadata, file.path(output_dir, "ccui_v2_realtime_metadata.md"))
  invisible(series)
}

build_ccui_v2_realtime <- function(
  survey_path = "CCUI/data/processed/csce_components.csv",
  epu_path = "CCUI/data/raw/epu_index.csv",
  output_dir = "output/risk_scenarios"
) {
  if (!file.exists(survey_path) || !file.exists(epu_path)) {
    stop("Run this script from the repository root; processed survey/EPU input is missing.",
         call. = FALSE)
  }
  result <- build_realtime_series(
    read.csv(survey_path, stringsAsFactors = FALSE),
    read.csv(epu_path, stringsAsFactors = FALSE)
  )
  write_realtime_outputs(result, output_dir)
  message("Wrote CCUI v2 real-time series and metadata to ", output_dir)
  invisible(result$series)
}

if (sys.nframe() == 0L) build_ccui_v2_realtime()
