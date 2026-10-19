# WUICAN research series: internet collection, strict validation, optional reviewed version.
# Requires only base R. WUICAN is NOT VIXI or BLP.

validate_wui <- function(x, label = "WUI") {
  if (!all(c("quarter", "value") %in% names(x)))
    stop(label, ": expected columns quarter,value.")
  x$quarter <- as.character(x$quarter)
  if (!nrow(x)) stop(label, ": no observations.")
  quarter_start(x$quarter)
  assert_unique(x$quarter, paste(label, "quarter"))
  x$value <- numeric_strict(x$value, label)
  if (any(is.finite(x$value) & x$value < 0))
    stop(label, ": negative index observations are invalid.")
  x <- x[order(quarter_start(x$quarter)), , drop = FALSE]
  if (!is_quarterly_contiguous(x$quarter))
    stop(label, ": quarters not contiguous. Preserve missing quarters as NA.")
  if (sum(is.finite(x$value)) < 64L) stop(label, ": not enough observations.")
  train <- x$value[x$quarter >= "2004Q1" & x$quarter <= "2019Q4"]
  if (length(train) != 64L || any(!is.finite(train)))
    stop(label, ": the fixed 2004Q1–2019Q4 calibration needs 64 complete quarters.")
  x
}

read_wui_candidate <- function() {
  approved <- "data/raw/external_candidates/wuican_quarterly_approved.csv"
  staged <- "data/incoming/wuican_fred_new.csv"
  snapshot <- "data/raw/external_candidates/wuican_fred_table_2026-07-31_unreviewed.csv"
  audit_path <- "output/tables/wui_source_revision_audit.csv"
  if (file.exists(approved)) {
    x <- validate_wui(read_required_csv(approved, c("quarter", "value")),
                      "approved local WUICAN")
    status <- "REVIEWED_LOCAL_CSV"
    unlink(audit_path)
  } else if (file.exists(snapshot)) {
    frozen <- validate_wui(read_required_csv(snapshot, c("quarter", "value")),
                           "bundled WUICAN snapshot")
    x <- frozen
    status <- "FRED_2026_07_31_SNAPSHOT_UNREVIEWED"
    if (file.exists(staged)) {
      fresh <- validate_wui(read_required_csv(staged, c("quarter", "value")),
                            "downloaded WUICAN")
      overlap <- intersect(frozen$quarter, fresh$quarter)
      a <- frozen$value[match(overlap, frozen$quarter)]
      b <- fresh$value[match(overlap, fresh$quarter)]
      diffs <- abs(a - b)
      # Tolerance allows FRED CSV display rounding but not material historical
      # revisions. Small changes NEVER overwrite the frozen baseline values.
      max_allowed <- 0.001
      material <- sum(is.finite(diffs) & diffs > max_allowed)
      audit <- data.frame(
        comparison = "FRED new vs bundled 2026-07-31 snapshot",
        overlap_quarters = length(overlap),
        material_revision_count = material,
        max_absolute_difference = if (length(diffs))
          max(diffs, na.rm = TRUE) else NA_real_,
        tolerance = max_allowed,
        action = if (material)
          "REJECT NEW VINTAGE: manually inspect before release"
          else "USE FROZEN HISTORY; append only new complete quarters"
      )
      write_csv(audit, audit_path)
      if (material > 0L) {
        warning("WUICAN historical source revisions exceed 0.001; ",
                "retaining bundled snapshot until reviewed.", call. = FALSE)
        status <- "FRED_SNAPSHOT_HISTORICAL_REVISION_REVIEW_REQUIRED"
      } else {
        appended <- fresh[fresh$quarter > tail(frozen$quarter, 1L),
                          c("quarter", "value"), drop = FALSE]
        x <- rbind(frozen[, c("quarter", "value")], appended)
        x <- validate_wui(x, "frozen WUICAN with new quarters")
        status <- if (nrow(appended))
          "FRED_SNAPSHOT_FROZEN_WITH_NEW_UNREVIEWED_QUARTERS"
          else "FRED_SNAPSHOT_FROZEN_NO_NEW_QUARTERS"
      }
    } else unlink(audit_path)
  } else if (file.exists(staged)) {
    x <- validate_wui(read_required_csv(staged, c("quarter", "value")),
                      "downloaded WUICAN")
    status <- "DOWNLOADED_UNREVIEWED"
    unlink(audit_path)
  } else {
    unlink(audit_path)
    return(list(series = data.frame(quarter = character(), wui_can = numeric()),
                status = "NOT_DOWNLOADED"))
  }
  # Record the precise WUI data used. Never rewrite the original inputs.
  write_csv(x[, c("quarter", "value"), drop = FALSE],
            "data/processed/wuican_snapshot_used.csv")
  list(series = data.frame(quarter = x$quarter, wui_can = x$value),
       status = status)
}

# Import a manually downloaded FRED CSV, or the file fetched automatically.
# FRED may name its date column "observation_date" or "DATE".
stage_wuican_csv <- function(path, downloaded_from = "manual_download") {
  if (!file.exists(path)) stop("Could not locate local WUI CSV: ", path)
  raw <- utils::read.csv(path, stringsAsFactors = FALSE,
                         na.strings = c(".", "", "NA"), check.names = FALSE)
  if (ncol(raw) != 2L || !"WUICAN" %in% names(raw) || nrow(raw) < 120L ||
      !any(c("observation_date", "DATE") %in% names(raw)))
    stop("WUICAN FRED CSV schema or row count unexpected.")
  date_col <- intersect(c("observation_date", "DATE"), names(raw))[1]
  dates <- as.Date(raw[[date_col]])
  if (anyNA(dates) || anyDuplicated(dates))
    stop("WUICAN has invalid or duplicate source dates.")
  ord <- order(dates)
  dates <- dates[ord]
  val <- numeric_strict(raw[ord, "WUICAN"], "WUICAN")
  if (any(as.integer(format(dates, "%m")) %% 3L != 1L))
    stop("WUICAN observations are not dated at quarter starts.")
  x <- data.frame(quarter = quarter_key(dates), value = val,
                  source_date = format(dates, "%Y-%m-%d"),
                  source_id = "FRED:WUICAN",
                  downloaded_utc = format(Sys.time(), tz = "UTC",
                                          usetz = TRUE),
                  download_mode = downloaded_from)
  # Most recent incomplete quarter cannot be accepted.
  current <- quarter_key(Sys.Date())
  x <- x[x$quarter < current, , drop = FALSE]
  x <- validate_wui(x)
  dir.create("data/incoming", recursive = TRUE, showWarnings = FALSE)
  file.copy(path, "data/incoming/wuican_fred_original.csv", overwrite = TRUE)
  write_csv(x, "data/incoming/wuican_fred_new.csv")
  write_csv(data.frame(
    series = "WUICAN", retrieved_utc = format(Sys.time(), tz = "UTC", usetz = TRUE),
    source_url = "https://fred.stlouisfed.org/series/WUICAN",
    first_quarter = x$quarter[1], last_quarter = tail(x$quarter,1),
    baseline_complete = TRUE,
    local_source_md5 = unname(tools::md5sum("data/incoming/wuican_fred_original.csv")),
    status = "UNREVIEWED_RESEARCH_DOWNLOAD"
  ), "data/incoming/wuican_provenance.csv")
  message("Staged WUI: ", nrow(x), " quarters through ", tail(x$quarter,1),
          " (UNREVIEWED).")
  invisible(x)
}

# Do not run this function in a normal offline pipeline.
# run_all.R calls it; it writes a temporary file and promotes it ONLY if valid.
refresh_wuican <- function() {
  url <- "https://fred.stlouisfed.org/graph/fredgraph.csv?id=WUICAN"
  dir.create("data/incoming", recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile(fileext = ".csv")
  on.exit(unlink(tmp), add = TRUE)
  suppressWarnings(utils::download.file(url, destfile = tmp, mode = "wb",
                                         quiet = TRUE))
  stage_wuican_csv(tmp, downloaded_from = "FRED_API")
}

wui_coverage <- function(q) {
  data.frame(
    component = c("Canadian EPU", "Canadian WUI", "Canadian VIXI", "BLP subjective SD"),
    valid_quarters = c(sum(is.finite(q$epu_only_z)),
                       sum(is.finite(q$wui_can_z)),
                       sum(is.finite(q$log_vixi)),
                       sum(is.finite(q$blp_uncertainty))),
    first_valid = vapply(c("epu_only_z", "wui_can_z", "log_vixi",
                           "blp_uncertainty"), function(k) {
      obs <- q$quarter[is.finite(q[[k]])]
      if (length(obs)) obs[1] else NA_character_
    }, character(1)),
    last_valid = vapply(c("epu_only_z", "wui_can_z", "log_vixi",
                          "blp_uncertainty"), function(k) {
      obs <- q$quarter[is.finite(q[[k]])]
      if (length(obs)) tail(obs, 1) else NA_character_
    }, character(1))
  )
}
