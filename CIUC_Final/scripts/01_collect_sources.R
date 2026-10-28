# OPTIONAL online collection. Not called by run_pipeline.R.
# NEW DOWNLOADS ARE STAGED IN data/incoming/; never replace reviewed raw inputs automatically.
# Use from CIUI project root:
# source("scripts/01_collect_sources.R")
# refresh_epu_fred()
# refresh_bos_valet()   # requires install.packages("jsonlite") once
refresh_epu_fred <- function() {
  url <- "https://fred.stlouisfed.org/graph/fredgraph.csv?id=CANEPUINDXM"
  dir.create("data/incoming", recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile(fileext = ".csv")
  on.exit(unlink(tmp), add = TRUE)
  download.file(url, destfile = tmp, mode = "wb", quiet = FALSE)
  x <- read.csv(tmp, stringsAsFactors = FALSE, check.names = FALSE,
                na.strings = c(".", "", "NA"))
  if (ncol(x) < 2L || nrow(x) < 200L)
    stop("FRED returned too few observations or changed the schema.")
  x <- x[, 1:2]
  names(x) <- c("date", "epu")
  x$date <- as.Date(x$date)
  x$epu <- suppressWarnings(as.numeric(x$epu))
  if (anyNA(x$date) || anyDuplicated(x$date)) stop("FRED data dates invalid.")
  x <- x[order(x$date), , drop = FALSE]
  path <- "data/incoming/epu_fred_new.csv"
  write.csv(x, path, row.names = FALSE, na = "")
  cat("Downloaded ", nrow(x), " EPU observations to ", path, "\n",
      "IMPORTANT: inspect source dates and compare to the reviewed snapshot.\n",
      "Do NOT automatically replace data/raw/epu_monthly.csv.\n", sep = "")
  invisible(x)
}
# No API key needed. Download official BOS CSV from Bank of Canada Valet.
# Validation data are STAGED ONLY; they never overwrite the reviewed workbook.
refresh_bos_valet <- function() {
  url <- "https://www.bankofcanada.ca/valet/observations/group/Business_Outlook_Survey/csv"
  dir.create("data/incoming", recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile(fileext = ".csv")
  on.exit(unlink(tmp), add = TRUE)
  utils::download.file(url, tmp, mode = "wb", quiet = TRUE)
  if (file.info(tmp)$size < 300L)
    stop("BOS response unexpectedly small; check connectivity or API group.")
  # Some Bank of Canada CSVs contain metadata/header lines.
  lines <- readLines(tmp, warn = FALSE, encoding = "UTF-8")
  headers <- which(grepl('^["\\xEF\\xBB\\xBF ]*(date|d)[" ]*[,;]', lines,
                         ignore.case = TRUE))
  if (!length(headers))
    stop("BOS download missing expected date header. Save file for manual review.")
  raw <- utils::read.csv(tmp, skip = headers[1]-1L,
                         check.names = FALSE, stringsAsFactors = FALSE,
                         na.strings = c("", "NA"))
  dc <- intersect(c("date", "d", "Date"), names(raw))
  if (!length(dc) || !("BOS_INV" %in% names(raw)))
    stop("BOS file missing date or BOS_INV column; source schema has changed.")
  d <- as.Date(raw[[dc[1]]])
  if (anyNA(d)) stop("BOS source dates invalid.")
  observed <- suppressWarnings(as.numeric(raw$BOS_INV))
  usable <- is.finite(observed)
  x <- data.frame(quarter = quarter_key(d[usable]),
                  BOS_INV = observed[usable])
  x <- x[order(quarter_start(x$quarter)), , drop = FALSE]
  if (nrow(x) < 30L || anyDuplicated(x$quarter))
    stop("BOS has too few periods or duplicate quarters; inspect dates manually.")
  write_csv(x, "data/incoming/bos_valet_new.csv")
  file.copy(tmp, "data/incoming/bos_valet_download_original.csv", overwrite=TRUE)
  write_csv(data.frame(
    series_id = "BOS_INV",
    source_url = url,
    retrieved_utc = format(Sys.time(),tz="UTC",usetz=TRUE),
    first_quarter = x$quarter[1], last_quarter = tail(x$quarter,1),
    md5 = unname(tools::md5sum("data/incoming/bos_valet_download_original.csv")),
    status = "STAGED_NOT_PROMOTED"
  ), "data/incoming/bos_valet_provenance.csv")
  message("BOS downloaded to data/incoming; comparison and approval required.")
  invisible(x)
}

# When your team acquires **licensed** Canadian VIXI daily data:
# Input CSV expected: date,vixi (one row per trading day).
# This function only prepares a STAGED file. It never publishes a core CIUI.
prepare_licensed_vixi <- function(path) {
  x <- read.csv(path, stringsAsFactors = FALSE)
  if (!all(c("date", "vixi") %in% names(x)))
    stop("Licensed VIXI input needs date,vixi columns.")
  x$date <- as.Date(x$date)
  if (anyNA(x$date) || anyDuplicated(x$date)) stop("VIXI dates invalid/duplicated.")
  x$vixi <- suppressWarnings(as.numeric(x$vixi))
  x$quarter <- paste0(format(x$date, "%Y"), "Q",
                      (as.integer(format(x$date, "%m")) - 1L) %/% 3L + 1L)
  groups <- split(x, x$quarter)
  quarterly <- do.call(rbind, lapply(groups, function(g) {
    ok <- is.finite(g$vixi) & g$vixi > 0
    months <- length(unique(format(g$date[ok], "%Y-%m")))
    complete <- months == 3L && sum(ok) >= 30L
    data.frame(quarter = g$quarter[1],
               vixi_mean = if (complete) mean(g$vixi[ok]) else NA_real_)
  }))
  dir.create("data/incoming", recursive = TRUE, showWarnings = FALSE)
  output <- "data/incoming/canadian_vixi_quarterly_new.csv"
  write.csv(quarterly, output, row.names = FALSE, na = "")
  message("Prepared VIXI quarter means for review: ", output,
          ". Verify ticker, methodology, calendar, history/backtests and license.")
  invisible(quarterly)
}
# When your team receives a *verified* BLP historical monthly within-firm
# subjective uncertainty aggregate (NOT a BOS opinion balance):
# Input CSV expected: date,blp_sd; this simple arithmetic quarterly aggregation
# is PROVISIONAL until survey weighting/response counts are reviewed.
prepare_verified_blp <- function(path) {
  x <- read.csv(path, stringsAsFactors = FALSE)
  if (!all(c("date", "blp_sd") %in% names(x)))
    stop("Verified BLP data require date,blp_sd.")
  x$date <- as.Date(x$date)
  if (anyNA(x$date) || anyDuplicated(format(x$date, "%Y-%m")))
    stop("BLP monthly dates invalid or duplicate months.")
  x$blp_sd <- suppressWarnings(as.numeric(x$blp_sd))
  x$quarter <- paste0(format(x$date, "%Y"), "Q",
                      (as.integer(format(x$date, "%m")) - 1L) %/% 3L + 1L)
  groups <- split(x, x$quarter)
  quarterly <- do.call(rbind, lapply(groups, function(g) {
    complete <- nrow(g) == 3L && all(is.finite(g$blp_sd)) &&
                all(g$blp_sd >= 0)
    data.frame(quarter = g$quarter[1],
               blp_sd = if (complete) mean(g$blp_sd) else NA_real_)
  }))
  dir.create("data/incoming", recursive = TRUE, showWarnings = FALSE)
  output <- "data/incoming/blp_subjective_uncertainty_quarterly_new.csv"
  write.csv(quarterly, output, row.names = FALSE, na = "")
  message("Staged BLP means at ", output,
          ". DO NOT treat as approved until survey aggregation is reviewed.")
  invisible(quarterly)
}
