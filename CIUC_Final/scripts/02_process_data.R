# Build the quarterly data table. EPU and US VIX input extracts are frozen research snapshots.
# BOS and Statistics Canada outcomes come from workbook exports, NOT the core index.
build_epu_quarterly <- function(path = "data/raw/epu_monthly.csv",
                                flags_path = "data/raw/epu_quality_flags.csv") {
  x <- read_required_csv(path, c("date", "epu"))
  x$date <- as.Date(x$date)
  if (anyNA(x$date) || any(format(x$date, "%d") != "01"))
    stop("EPU observations must be dated on first of each calendar month.")
  assert_unique(x$date, "EPU monthly dates")
  x$epu <- numeric_strict(x$epu, "EPU")
  flags <- read_required_csv(flags_path, c("date", "status", "reason"))
  flagged <- as.Date(flags$date[flags$status == "quarantine"])
  if (anyNA(flagged)) stop("Invalid quarantine dates.")
  x$epu[x$date %in% flagged] <- NA_real_
  x$quarter <- quarter_key(x$date)
  groups <- split(x, x$quarter)
  out <- do.call(rbind, lapply(groups, function(g) {
    months <- unique(format(g$date, "%Y-%m"))
    ok <- length(months) == 3L && all(is.finite(g$epu)) && all(g$epu > 0)
    data.frame(quarter = g$quarter[1],
               epu_months = length(months),
               epu_valid_months = sum(is.finite(g$epu) & g$epu > 0),
               epu_mean = if (ok) mean(g$epu) else NA_real_)
  }))
  rownames(out) <- NULL
  out
}
build_us_vix_quarterly <- function(path = "data/raw/us_vix_daily.csv") {
  x <- read_required_csv(path, c("date", "us_vix"))
  x$date <- as.Date(x$date)
  if (anyNA(x$date)) stop("Invalid US VIX trading dates.")
  assert_unique(x$date, "US VIX trading dates")
  x$us_vix <- numeric_strict(x$us_vix, "US VIX")
  x$quarter <- quarter_key(x$date)
  groups <- split(x, x$quarter)
  out <- do.call(rbind, lapply(groups, function(g) {
    good <- is.finite(g$us_vix) & g$us_vix > 0
    months <- length(unique(format(g$date[good], "%Y-%m")))
    # This is only an approximate completeness screen, not a trading calendar audit.
    ok <- months == 3L && sum(good) >= 30L
    data.frame(quarter = g$quarter[1], us_vix_days = sum(good),
               us_vix_mean = if (ok) mean(g$us_vix[good]) else NA_real_)
  }))
  rownames(out) <- NULL
  out
}
read_bos <- function(path = "data/raw/bos_workbook_quarterly.csv") {
  b <- read_required_csv(path, c("period", "BOS_INV", "BOS_CREDIT",
                                 "BOS_PC1", "BOS_ACTIVITY", "BOS_PRICE"))
  names(b)[names(b) == "period"] <- "quarter"
  assert_unique(b$quarter, "BOS period")
  quarter_start(b$quarter)
  fields <- setdiff(names(b), "quarter")
  for (nm in fields) b[[nm]] <- numeric_strict(b[[nm]], nm)
  b
}
read_investment <- function(path = "data/raw/macro_workbook_quarterly.csv") {
  m <- read_required_csv(path, c("period", "real_business_nr_tangible",
                                 "real_business_ip", "real_business_gfcf"))
  names(m)[names(m) == "period"] <- "quarter"
  assert_unique(m$quarter, "Statistics Canada investment period")
  m <- m[order(quarter_start(m$quarter)), ]
  quarter_start(m$quarter)
  fields <- setdiff(names(m), "quarter")
  for (nm in fields) m[[nm]] <- numeric_strict(m[[nm]], nm)
  # Use prior quarter on FULL historical macro series, before filtering to 2004.
  if (!is_quarterly_contiguous(m$quarter)) stop("Gaps in historical investment quarters.")
  for (nm in c("real_business_nr_tangible", "real_business_ip", "real_business_gfcf")) {
    v <- m[[nm]]
    if (any(v[is.finite(v)] <= 0))
      stop("Investment log-growth input is not positive: ", nm)
    growth <- c(NA_real_, 100 * diff(log(v)))
    m[[paste0(nm, "_qoq_log_pct")]] <- growth
  }
  m
}
read_candidate_component <- function(path, field) {
  # CSV must contain quarter + numeric component, if data are eventually licensed.
  if (!file.exists(path)) return(data.frame(quarter = character(),
                                              value = numeric()))
  v <- read_required_csv(path, c("quarter", field))
  assert_unique(v$quarter, paste0(field, " quarters"))
  if (nrow(v)) quarter_start(v$quarter)
  v[[field]] <- numeric_strict(v[[field]], field)
  v[, c("quarter", field)]
}
process_quarterly_inputs <- function() {
  epu <- build_epu_quarterly()
  vix <- build_us_vix_quarterly()
  bos <- read_bos()
  inv <- read_investment()
  # A complete quarterly skeleton prevents disappearing missing periods.
  quarters <- complete_quarters("2004Q1", quarter_key(Sys.Date()))
  # Do not include the quarter that is currently in progress.
  current <- quarter_key(Sys.Date())
  quarters <- quarters[quarters != current]
  q <- data.frame(quarter = quarters, stringsAsFactors = FALSE)
  for (other in list(epu, vix, bos, inv)) {
    q <- merge(q, other, by = "quarter", all.x = TRUE, sort = FALSE)
  }
  q <- q[order(quarter_start(q$quarter)), , drop = FALSE]
  rownames(q) <- NULL
  if (!nrow(q)) stop("No completed quarters found.")
  q$epu_months[is.na(q$epu_months)] <- 0L
  q$epu_valid_months[is.na(q$epu_valid_months)] <- 0L
  q$us_vix_days[is.na(q$us_vix_days)] <- 0L
  write_csv(q, "data/processed/quarterly_inputs.csv")
  q
}
