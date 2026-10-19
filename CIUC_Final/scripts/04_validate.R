# Report reproduction checks against the workbook and enforce source integrity.
validate_ciui <- function(q, parameters, tolerance = 1e-5) {
  ref <- read_required_csv("data/reference/quarterly_workbook_snapshot.csv",
                           c("quarter", "epu_mean", "epu_only_z",
                             "us_vix_mean", "external_equal", "external_epu75",
                             "real_tangible_m", "tangible_log_growth_pct"))
  assert_unique(ref$quarter, "workbook reference quarter")
  fields <- c(epu_mean = "epu_mean",
              epu_only_z = "epu_only_z",
              us_vix_mean = "us_vix_mean",
              external_equal = "external_equal",
              external_epu75 = "external_epu75",
              real_business_nr_tangible = "real_tangible_m",
              real_business_nr_tangible_qoq_log_pct = "tangible_log_growth_pct")
  ref_sub <- ref[, c("quarter", unname(fields)), drop = FALSE]
  names(ref_sub) <- c("quarter", names(fields))
  joined <- merge(q[, c("quarter", names(fields)), drop = FALSE],
                  ref_sub, by = "quarter", suffixes = c("_r", "_ref"))
  checks <- lapply(seq_along(fields), function(i) {
    new_nm <- names(fields)[i]
    observed <- joined[[paste0(new_nm, "_r")]]
    reference <- joined[[paste0(new_nm, "_ref")]]
    ok <- is.finite(observed) & is.finite(reference)
    error <- if (any(ok)) max(abs(observed[ok] - reference[ok])) else NA_real_
    data.frame(check = paste0("workbook_", new_nm),
               observations = sum(ok), max_abs_error = error,
               passes = any(ok) && error <= tolerance)
  })
  expected <- c(epu_mu = 5.0114944179638075,
                epu_sd = 0.5943020805870274,
                usvix_mu = 2.837531258854332,
                usvix_sd = 0.3355222968554859)
  observed <- c(parameters$mean[1], parameters$sample_sd[1],
                parameters$mean[2], parameters$sample_sd[2])
  checks <- c(checks, lapply(seq_along(expected), function(i) {
    err <- abs(observed[i] - expected[i])
    data.frame(check = names(expected)[i], observations = 64L,
               max_abs_error = err, passes = is.finite(err) && err <= tolerance)
  }))
  out <- do.call(rbind, checks)
  if (anyNA(out$passes)) stop("Undefined comparison result.")
  write_csv(out, "output/tables/replication_checks.csv")
  if (!all(out$passes)) {
    print(out)
    stop("Workbook replication discrepancy: see replication_checks.csv.")
  }
  flags <- read_required_csv("data/raw/epu_quality_flags.csv",
                             c("date", "status", "reason"))
  quarantine <- as.Date(flags$date[flags$status == "quarantine"])
  for (month in as.character(quarantine)) {
    qid <- quarter_key(as.Date(month))
    if (qid %in% q$quarter &&
        any(!is.na(q$epu_only_z[q$quarter == qid])))
      stop("Quarantined EPU month contributed to an index: ", as.character(month))
  }
  if (!is_quarterly_contiguous(q$quarter))
    stop("Quarterly index table has gaps.")
  if (any(is.finite(q$ciui_canadian_extended_z)) &&
      any(!is.finite(q$ciui_canadian_core_z[is.finite(q$ciui_canadian_extended_z)])))
    stop("Extended CIUI cannot exist where core is unavailable.")
  message(nrow(out), " workbook/calibration checks passed.")
  out
}
