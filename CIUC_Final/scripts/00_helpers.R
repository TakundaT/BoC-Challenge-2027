# CIUI core helpers. Only base R is required for the offline pipeline.
quarter_key <- function(dates) {
  d <- as.Date(dates)
  if (anyNA(d)) stop("Invalid date: cannot derive quarter.")
  paste0(format(d, "%Y"), "Q",
         ((as.integer(format(d, "%m")) - 1L) %/% 3L) + 1L)
}
quarter_start <- function(quarters) {
  if (anyNA(quarters) || any(!grepl("^[0-9]{4}Q[1-4]$", quarters)))
    stop("Invalid quarter key; expected YYYYQ1 etc.")
  as.Date(sprintf("%s-%02d-01", substr(quarters, 1L, 4L),
                  1L + (as.integer(substr(quarters, 6L, 6L)) - 1L) * 3L))
}
read_required_csv <- function(path, columns) {
  if (!file.exists(path)) stop("Missing required file: ", path)
  data <- read.csv(path, stringsAsFactors = FALSE, check.names = FALSE,
                   na.strings = c("", "NA"), fileEncoding = "UTF-8")
  missing <- setdiff(columns, names(data))
  if (length(missing))
    stop(path, ": required columns absent: ", paste(missing, collapse = ", "))
  data
}
assert_unique <- function(keys, label) {
  if (anyNA(keys) || anyDuplicated(keys))
    stop(label, ": missing or duplicate observation keys.")
}
write_csv <- function(x, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  write.csv(x, path, row.names = FALSE, na = "")
}
numeric_strict <- function(x, name) {
  y <- suppressWarnings(as.numeric(x))
  if (any(!is.na(x) & x != "" & is.na(y)))
    stop(name, ": nonnumeric value detected.")
  y
}
training_z <- function(x, training, label, min_n, expected_n = NULL) {
  good <- training & is.finite(x)
  n <- sum(good)
  if (n < min_n || (!is.null(expected_n) && n != expected_n))
    stop(label, ": baseline must contain enough non-missing observations; found ", n)
  mu <- mean(x[good])
  s <- sd(x[good]) # sample standard deviation, denominator n-1
  if (!is.finite(s) || s <= 0) stop(label, ": invalid training SD.")
  list(z = (x - mu) / s, mean = mu, sd = s, n = n)
}
complete_quarters <- function(start_q, end_q) {
  a <- quarter_start(start_q)
  b <- quarter_start(end_q)
  if (a > b) stop("Start quarter is after end quarter.")
  dates <- seq(a, b, by = "3 months")
  quarter_key(dates)
}
is_quarterly_contiguous <- function(q) {
  identical(as.character(q), complete_quarters(q[1], tail(q, 1)))
}
