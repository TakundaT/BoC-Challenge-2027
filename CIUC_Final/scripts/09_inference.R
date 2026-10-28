# CIUI-style research analysis matching teammate CCUI deliverables.
# All results descriptive/current-vintage, NOT a causal or real-time forecast.

pair_stats <- function(q, a, b, label) {
  ok <- is.finite(q[[a]]) & is.finite(q[[b]])
  n <- sum(ok)
  data.frame(pair = label, first = a, second = b, n_quarters = n,
             pearson_r = if (n >= 12 && sd(q[[a]][ok]) > 0 &&
                             sd(q[[b]][ok]) > 0)
               cor(q[[a]][ok], q[[b]][ok]) else NA_real_)
}

# Global least-squares segmentation: mean shifts selected using BIC.
# Similar to CCUI's descriptive Bai-Perron-style implementation.
# BIC selection is not a significance test. Missing quarters are omitted.
bic_mean_breaks <- function(q, col, min_span = 12L, max_breaks = 4L) {
  y <- q[[col]]
  good <- which(is.finite(y))
  if (length(good) < 2 * min_span) {
    return(list(breaks = data.frame(series = character(),
                                   break_quarter = character()),
                segments = data.frame(), bic = data.frame()))
  }
  vals <- y[good]
  quarters <- q$quarter[good]
  n <- length(vals)
  h <- max(min_span, floor(0.15 * n))
  k_max <- min(max_breaks + 1L, n %/% h)
  ss <- matrix(Inf, n, n)
  for (i in seq_len(n))
    for (j in i:n)
      if (j - i + 1 >= h) ss[i, j] <- sum((vals[i:j] - mean(vals[i:j]))^2)
  dp <- matrix(Inf, nrow = k_max, ncol = n)
  prev <- matrix(NA_integer_, nrow = k_max, ncol = n)
  for (j in h:n) dp[1, j] <- ss[1, j]
  if (k_max > 1L) for (k in 2:k_max) {
    for (j in (k*h):n) {
      prev_ends <- ((k-1L)*h):(j-h)
      choices <- vapply(prev_ends, function(e) dp[k-1L, e] + ss[e+1L, j],
                        numeric(1))
      best <- which.min(choices)
      dp[k, j] <- choices[best]
      prev[k, j] <- prev_ends[best]
    }
  }
  crit <- data.frame(series = col, breaks = 0:(k_max-1L),
                     rss = dp[, n], bic = NA_real_)
  for (k in seq_len(k_max)) {
    rss <- max(dp[k, n], .Machine$double.eps)
    # One mean per segment + one breakpoint location per split.
    crit$bic[k] <- n * log(rss/n) + (2*k-1L)*log(n)
  }
  best_k <- which.min(crit$bic)
  positions <- integer()
  last <- n
  if (best_k > 1L) for (k in seq(best_k, 2L, by = -1L)) {
    e <- prev[k, last]
    positions <- c(e + 1L, positions)
    last <- e
  }
  edges <- c(1L, positions, n+1L)
  segments <- do.call(rbind, lapply(seq_len(length(edges)-1L), function(i) {
    lo <- edges[i]; hi <- edges[i+1L]-1L
    data.frame(series = col, start_quarter = quarters[lo],
               end_quarter = quarters[hi], n = hi-lo+1L,
               mean_index = mean(vals[lo:hi]))
  }))
  list(breaks = data.frame(series = rep(col, length(positions)), break_quarter = quarters[positions],
                           stringsAsFactors = FALSE),
       segments = segments, bic = crit)
}

# Forecast origin t: only training pairs s <= t-1 are used for y(t+1).
# y(t) is observed at origin t. No observation later than t is in fit.
rolling_origin_benchmark <- function(q, predictor, y = "real_business_nr_tangible_qoq_log_pct",
                                     initial = 65L) {
  n <- nrow(q)
  res <- list()
  # The fixed baseline ends at 2019Q4 (observation 64).
  # Never evaluate a pseudo-OOS origin inside that baseline, which
  # would introduce future calibration-period information.
  initial <- max(initial, which(q$quarter == "2020Q1")[1])
  if (!is.finite(initial) || n <= initial + 2L) return(data.frame())
  for (i in seq.int(initial, n-1L)) {
    train_idx <- seq_len(i-1L)
    dat <- data.frame(
      y_next = q[[y]][train_idx + 1L],
      y_now = q[[y]][train_idx],
      u_now = q[[predictor]][train_idx]
    )
    dat <- dat[complete.cases(dat) &
                 is.finite(dat$y_next) &
                 is.finite(dat$y_now) & is.finite(dat$u_now), ]
    if (nrow(dat) < 30L || !all(is.finite(c(q[[y]][i], q[[y]][i+1L],
                                            q[[predictor]][i])))) next
    m0 <- lm(y_next ~ y_now, data = dat)
    m1 <- lm(y_next ~ y_now + u_now, data = dat)
    new <- data.frame(y_now = q[[y]][i], u_now = q[[predictor]][i])
    res[[length(res)+1L]] <- data.frame(
      origin_quarter = q$quarter[i], target_quarter = q$quarter[i+1L],
      model_signal = predictor, n_training = nrow(dat),
      realized_growth = q[[y]][i+1L],
      benchmark_forecast = as.numeric(predict(m0, new)),
      uncertainty_forecast = as.numeric(predict(m1, new))
    )
  }
  if (length(res)) do.call(rbind, res) else data.frame()
}

forecast_metrics <- function(backtest) {
  if (!nrow(backtest)) return(data.frame())
  subset_names <- c("all", "excluding_2020_2021")
  do.call(rbind, lapply(subset_names, function(nm) {
    d <- backtest
    if (nm == "excluding_2020_2021")
      d <- d[!(substr(d$target_quarter, 1, 4) %in% c("2020", "2021")), ]
    do.call(rbind, lapply(c("benchmark_forecast", "uncertainty_forecast"),
                        function(col) {
      err <- d[[col]] - d$realized_growth
      data.frame(model_signal = unique(backtest$model_signal)[1],
                 sample = nm, forecast = col, n = nrow(d),
                 RMSE = if (nrow(d)) sqrt(mean(err^2)) else NA_real_,
                 MAE = if (nrow(d)) mean(abs(err)) else NA_real_)
    }))
  }))
}

run_ciui_research_analysis <- function(q, status) {
  candidate <- if (sum(is.finite(q$ciui_epu_wui_std)) >= 64L)
    "ciui_epu_wui_std" else "epu_only_z"
  labels <- c(epu_wui = "Canadian EPU / WUI 50:50",
              epu = "Canadian EPU only")
  pairs <- list(c("epu_only_z", "wui_can_z", "EPU vs WUI"),
                c(candidate, "BOS_INV", "Prototype vs BOS investment intentions"),
                c(candidate, "real_business_nr_tangible_qoq_log_pct",
                  "Prototype vs investment growth"),
                c(candidate, "real_business_ip_qoq_log_pct",
                  "Prototype vs intellectual property investment"),
                c(candidate, "real_business_gfcf_qoq_log_pct",
                  "Prototype vs business capital formation"),
                c("epu_only_z", "us_vix_external_z", "EPU vs US VIX (external)"))
  correlations <- do.call(rbind, lapply(pairs, function(p)
    pair_stats(q, p[1], p[2], p[3])))
  write_csv(correlations, "output/tables/ciui_component_correlations.csv")
  roll <- do.call(rbind, lapply(pairs[1:3], function(p)
    rolling_pair(q, p[1], p[2], width = 8L, min_n = 8L)))
  write_csv(roll, "output/tables/ciui_rolling_correlations_8q.csv")
  leads <- lead_correlations(q, x = candidate)
  write_csv(leads, "output/tables/ciui_investment_lead_correlations.csv")
  br <- bic_mean_breaks(q, candidate)
  write_csv(br$breaks, "output/tables/ciui_breakpoints_bic.csv")
  write_csv(br$segments, "output/tables/ciui_regime_means.csv")
  write_csv(br$bic, "output/tables/ciui_breakpoint_bic_selection.csv")
  bt <- rolling_origin_benchmark(q, candidate)
  write_csv(bt, "output/tables/ciui_pseudo_oos_forecasts.csv")
  metrics <- forecast_metrics(bt)
  write_csv(metrics, "output/tables/ciui_pseudo_oos_metrics.csv")

  if (sum(is.finite(q$ciui_epu_wui_0_100)) > 0) {
    sensitivity <- data.frame(
      quarter = q$quarter, epu_40_wui_60 = q$ciui_wui_epu40_0_100,
      epu_50_wui_50 = q$ciui_epu_wui_0_100,
      epu_60_wui_40 = q$ciui_wui_epu60_0_100)
    write_csv(sensitivity, "output/tables/ciui_weight_sensitivity.csv")
    overlap <- complete.cases(sensitivity[, -1, drop = FALSE])
    rank_summary <- data.frame(
      pair = c("40/60 vs 50/50", "60/40 vs 50/50"),
      n_quarters = sum(overlap),
      spearman_rank_r = c(cor(sensitivity$epu_40_wui_60[overlap],
                              sensitivity$epu_50_wui_50[overlap],
                              method = "spearman"),
                          cor(sensitivity$epu_60_wui_40[overlap],
                              sensitivity$epu_50_wui_50[overlap],
                              method = "spearman")),
      max_absolute_score_gap = c(max(abs(sensitivity$epu_40_wui_60[overlap]-
                                           sensitivity$epu_50_wui_50[overlap])),
                                  max(abs(sensitivity$epu_60_wui_40[overlap]-
                                           sensitivity$epu_50_wui_50[overlap])))
    )
    write_csv(rank_summary, "output/tables/ciui_sensitivity_summary.csv")
  } else {
    unlink(c("output/tables/ciui_weight_sensitivity.csv",
             "output/tables/ciui_sensitivity_summary.csv"))
  }
  # CCUI comparison is exploratory. Both axes are bounded 0-100 but the
  # *construction* differs, so numerical score gaps are not meaningful.
  cfile <- "../CCUI/data/processed/ccui_index.csv"
  if (!file.exists(cfile)) cfile <- "data/reference/ccui_index_team_snapshot.csv"
  if (file.exists(cfile)) {
    ccui <- read_required_csv(cfile, c("date", "ccui"))
    ccui$quarter <- quarter_key(as.Date(ccui$date))
    assert_unique(ccui$quarter, "CCUI quarters")
    ccui <- merge(q[, c("quarter", "epu_reference_0_100",
                        "ciui_epu_wui_0_100", "ciui_epu_wui_std")],
                  ccui[, c("quarter", "ccui")], by = "quarter")
    ccui <- ccui[order(quarter_start(ccui$quarter)), ]
    write_csv(ccui, "output/tables/ccui_ciui_comparison.csv")
    for (signal in c("epu_reference_0_100", "ciui_epu_wui_0_100")) {
      pair <- pair_stats(ccui, "ccui", signal,
                         paste("CCUI correlation with", signal))
      if (signal == "epu_reference_0_100") summary <- pair
      else summary <- rbind(summary, pair)
    }
    write_csv(summary, "output/tables/ccui_ciui_correlations.csv")
  } else {
    unlink(c("output/tables/ccui_ciui_comparison.csv",
             "output/tables/ccui_ciui_correlations.csv"))
  }
  # Source coverage: blank VIXI/BLP are intentionally not imputed.
  write_csv(wui_coverage(q), "output/tables/ciui_component_coverage.csv")
  list(signal = candidate, correlations = correlations, rolling = roll,
       breaks = br, backtest = bt, metrics = metrics, source_status = status)
}
