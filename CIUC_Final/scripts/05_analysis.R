# Exploratory associations: descriptive, not evidence of causation or real-time forecasts.
# EPU at t versus investment growth at t+h (positive h = later investment growth).
lead_correlations <- function(q, x = "epu_only_z",
                              y = "real_business_nr_tangible_qoq_log_pct",
                              horizons = c(0L, 1L, 2L, 4L)) {
  stopifnot(is_quarterly_contiguous(q$quarter))
  a <- q[[x]]
  b <- q[[y]]
  do.call(rbind, lapply(horizons, function(h) {
    if (h < 0 || h >= length(a)) stop("Invalid horizon")
    x1 <- if (h == 0) a else head(a, -h)
    y1 <- if (h == 0) b else tail(b, -h)
    good <- is.finite(x1) & is.finite(y1)
    data.frame(x = x, y = y, horizon_quarters = h, n = sum(good),
               pearson_r = if (sum(good) >= 12L &&
                                sd(x1[good]) > 0 && sd(y1[good]) > 0)
                              cor(x1[good], y1[good]) else NA_real_)
  }))
}
rolling_pair <- function(q, x, y, width = 12L, min_n = 8L) {
  n <- nrow(q)
  out <- data.frame(quarter = q$quarter,
                    x = x, y = y, window_quarters = width,
                    n = integer(n), pearson_r = rep(NA_real_, n))
  for (i in seq_len(n)) {
    if (i < width) next
    idx <- (i - width + 1L):i
    ok <- is.finite(q[[x]][idx]) & is.finite(q[[y]][idx])
    out$n[i] <- sum(ok)
    if (sum(ok) >= min_n &&
        sd(q[[x]][idx][ok]) > 0 && sd(q[[y]][idx][ok]) > 0)
      out$pearson_r[i] <- cor(q[[x]][idx][ok], q[[y]][idx][ok])
  }
  out
}
descriptive_one_break <- function(q, col = "epu_only_z", min_span = 12L) {
  # Single candidate break in unconditional mean; no significance test claimed.
  vals <- q[[col]]
  obs <- which(is.finite(vals))
  y <- vals[obs]
  qs <- q$quarter[obs]
  n <- length(y)
  if (n < 2L * min_span + 1L)
    return(data.frame(series = col, candidate_break = NA_character_,
                      before_mean = NA_real_, after_mean = NA_real_,
                      reduction_ss = NA_real_))
  splits <- seq(min_span, n - min_span)
  scores <- vapply(splits, function(i) {
    sum((y[seq_len(i)] - mean(y[seq_len(i)]))^2) +
      sum((y[(i+1L):n] - mean(y[(i+1L):n]))^2)
  }, numeric(1))
  best <- splits[which.min(scores)]
  data.frame(series = col, candidate_break = qs[best + 1L],
             before_mean = mean(y[seq_len(best)]),
             after_mean = mean(y[(best + 1L):n]),
             reduction_ss = sum((y - mean(y))^2) - min(scores))
}
compare_ccui <- function(q, path = "../CCUI/data/processed/ccui_index.csv") {
  if (!file.exists(path) && file.exists("data/reference/ccui_index_team_snapshot.csv"))
    path <- "data/reference/ccui_index_team_snapshot.csv"
  if (!file.exists(path)) {
    message("CCUI index not available; skipping comparison.")
    return(invisible(NULL))
  }
  c <- read_required_csv(path, c("date", "ccui"))
  c$date <- as.Date(c$date)
  if (anyNA(c$date)) stop("Invalid CCUI dates.")
  c$quarter <- quarter_key(c$date)
  assert_unique(c$quarter, "CCUI quarter")
  c$ccui <- numeric_strict(c$ccui, "CCUI score")
  j <- merge(q[, c("quarter", "epu_only_z", "ciui_canadian_core_z")],
             c[, c("quarter", "ccui")], by = "quarter", sort = TRUE)
  write_csv(j, "output/tables/ccui_ciui_research_alignment.csv")
  good <- is.finite(j$ccui) & is.finite(j$epu_only_z)
  summary <- data.frame(
    overlap_quarters = sum(good),
    correlation_ccui_vs_epu_only = if (sum(good) >= 12L)
      cor(j$ccui[good], j$epu_only_z[good]) else NA_real_,
    note = "CCUI 0-100 versus Canadian EPU-only z: NOT a completed CIUI")
  write_csv(summary, "output/tables/ccui_epu_comparison_summary.csv")
  # Rolling association of aligned series (not a comparison of their score units).
  j <- j[order(quarter_start(j$quarter)), , drop = FALSE]
  if (nrow(j) >= 12L && is_quarterly_contiguous(j$quarter))
    write_csv(rolling_pair(j, "ccui", "epu_only_z"),
              "output/tables/ccui_epu_rolling_association.csv")
  summary
}
analyze_ciui <- function(q) {
  dir.create("output/tables", recursive = TRUE, showWarnings = FALSE)
  leads <- lead_correlations(q)
  write_csv(leads, "output/tables/epu_investment_lead_correlations.csv")
  rolling <- rbind(
    rolling_pair(q, "epu_only_z", "real_business_nr_tangible_qoq_log_pct"),
    rolling_pair(q, "epu_only_z", "BOS_INV"))
  write_csv(rolling, "output/tables/rolling_associations.csv")
  candidate <- descriptive_one_break(q)
  write_csv(candidate, "output/tables/exploratory_break_candidate.csv")
  ccui <- compare_ccui(q)
  list(leads = leads, rolling = rolling, break_candidate = candidate,
       ccui = ccui)
}
