# Optional EPU + WUICAN EXPERIMENTAL research model.
# This NEVER substitutes for Canadian VIXI + firm uncertainty.
# Main EPU/VIXI/BLP equations remain in 03_construct_ciui.R.

construct_wui_experiment <- function(q) {
  loaded <- read_wui_candidate()
  q$wui_can <- NA_real_
  q$wui_can_z <- NA_real_
  q$wui_log1p <- NA_real_
  q$ciui_epu_wui_raw <- NA_real_
  q$ciui_epu_wui_std <- NA_real_
  q$ciui_epu_wui_0_100 <- NA_real_
  q$ciui_wui_epu40_0_100 <- NA_real_
  q$ciui_wui_epu60_0_100 <- NA_real_
  q$epu_reference_0_100 <- 100 * plogis(q$epu_only_z / 1.5)
  q$wui_source_status <- loaded$status
  train <- q$quarter >= "2004Q1" & q$quarter <= "2019Q4"
  if (sum(train) != 64L) stop("WUI calibration expects exactly 64 quarters.")
  if (!nrow(loaded$series)) {
    write_csv(data.frame(component = character(), training_start = character(),
                         training_end = character(), n = integer(),
                         mean = numeric(), sample_sd = numeric()),
              "output/tables/wui_calibration_parameters.csv")
    write_csv(q, "data/processed/ciui_research_series.csv")
    return(list(index = q, status = loaded$status))
  }
  idx <- match(q$quarter, loaded$series$quarter)
  q$wui_can <- loaded$series$wui_can[idx]
  q$wui_log1p <- ifelse(is.finite(q$wui_can) & q$wui_can >= 0,
                        log1p(q$wui_can), NA_real_)
  wui <- training_z(q$wui_log1p, train, "WUI Canada log1p", 64L, 64L)
  q$wui_can_z <- wui$z
  complete <- is.finite(q$epu_only_z) & is.finite(q$wui_can_z)
  weighted_score <- function(epu_weight) {
    raw <- ifelse(complete,
                  epu_weight * q$epu_only_z +
                    (1 - epu_weight) * q$wui_can_z, NA_real_)
    sd_train <- sd(raw[train])
    if (!is.finite(sd_train) || sd_train <= 0)
      stop("Weighted EPU/WUI composite has zero training-period variation.")
    # Fixed logistic reference mapping (divisor 1.5 chosen in advance):
    # preserves ordering while avoiding normal-CDF saturation in 2025–2026.
    # NOT probability, empirical percentile or directly comparable to CCUI.
    list(raw = raw, standardized = raw / sd_train,
         score = 100 * plogis((raw / sd_train) / 1.5), scale_sd = sd_train)
  }
  a <- weighted_score(0.50)
  b <- weighted_score(0.40)
  c <- weighted_score(0.60)
  q$ciui_epu_wui_raw <- a$raw
  q$ciui_epu_wui_std <- a$standardized
  q$ciui_epu_wui_0_100 <- a$score
  q$ciui_wui_epu40_0_100 <- b$score
  q$ciui_wui_epu60_0_100 <- c$score
  parms <- data.frame(
    component = c("WUI log1p", "EPU/WUI 50:50 raw", "EPU/WUI 40:60 raw",
                  "EPU/WUI 60:40 raw"),
    training_start = "2004Q1", training_end = "2019Q4",
    n = 64L,
    mean = c(wui$mean, mean(a$raw[train]), mean(b$raw[train]),
             mean(c$raw[train])),
    sample_sd = c(wui$sd, a$scale_sd, b$scale_sd, c$scale_sd)
  )
  write_csv(parms, "output/tables/wui_calibration_parameters.csv")
  write_csv(q, "data/processed/ciui_research_series.csv")
  list(index = q, status = loaded$status)
}


# Independent numeric validation against the archived FRED data-table snapshot.
# It is intentionally not applied to a separately APPROVED replacement vintage.
validate_wui_research_reference <- function(q) {
  path <- "data/reference/wui_experimental_reference.csv"
  if (!file.exists(path) || !any(is.finite(q$ciui_epu_wui_std)))
    return(invisible(NULL))
  if (file.exists("data/raw/external_candidates/wuican_quarterly_approved.csv"))
    return(invisible(NULL))
  ref <- read_required_csv(path, c("quarter", "wui_can", "wui_log1p_z",
                                    "ciui_epu_wui_raw", "ciui_epu_wui_std",
                                    "ciui_epu_wui_0_100"))
  assert_unique(ref$quarter, "independent WUI reference")
  fields <- c(
    wui_can = "wui_can",
    wui_can_z = "wui_log1p_z",
    ciui_epu_wui_raw = "ciui_epu_wui_raw",
    ciui_epu_wui_std = "ciui_epu_wui_std",
    ciui_epu_wui_0_100 = "ciui_epu_wui_0_100"
  )
  calculated <- q[, c("quarter", names(fields)), drop = FALSE]
  names(calculated) <- c("quarter", paste0(names(fields), "_calc"))
  expected <- ref[, c("quarter", unname(fields)), drop = FALSE]
  names(expected) <- c("quarter", paste0(names(fields), "_reference"))
  j <- merge(calculated, expected, by = "quarter")
  checks <- do.call(rbind, lapply(names(fields), function(a) {
    observed <- j[[paste0(a, "_calc")]]
    reference <- j[[paste0(a, "_reference")]]
    ok <- is.finite(observed) & is.finite(reference)
    delta <- if (any(ok)) max(abs(observed[ok] - reference[ok])) else NA_real_
    data.frame(check = paste0("WUI_independent_", a),
               n = sum(ok), max_abs_error = delta,
               passes = sum(ok) >= 64L && is.finite(delta) && delta < 1e-5)
  }))
  write_csv(checks, "output/tables/wui_independent_checks.csv")
  if (!all(checks$passes))
    stop("WUI experimental index differs from independent reference; inspect ",
         "output/tables/wui_independent_checks.csv")
  invisible(checks)
}
