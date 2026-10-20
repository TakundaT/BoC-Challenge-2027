# Publication-style base R figures in the spirit of CCUI's project.
# Index is RESEARCH / EXPERIMENTAL, never mislabeled as finalized Canadian CIUI.

save_plot <- function(filename, draw, width = 1600L, height = 950L) {
  target <- file.path("output/figures", filename)
  dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
  png(target, width = width, height = height, res = 150)
  tryCatch(draw(), finally = dev.off())
  message("Plot: ", target)
}
ciui_palette <- c("#1f77b4", "#ff7f0e", "#2ca02c", "#9467bd")
choose_research <- function(q) {
  if (sum(is.finite(q$ciui_epu_wui_0_100)) >= 64L)
    list(score = "ciui_epu_wui_0_100",
         z = "ciui_epu_wui_std",
         label = "EPU + Canada WUI 50/50 (EXPERIMENTAL)")
  else list(score = "epu_reference_0_100", z = "epu_only_z",
            label = "Canadian EPU-only benchmark (NOT CIUI)")
}
plot_ciui_complete <- function(q, analyses) {
  x <- quarter_start(q$quarter)
  sel <- choose_research(q)
  score <- q[[sel$score]]
  z <- q[[sel$z]]
  save_plot("ciui_index.png", function() {
    par(mfrow = c(2, 1), mar = c(4, 5, 3.8, 2))
    plot(x, score, type = "l", col = ciui_palette[1], lwd = 2.7,
         xlab = "", ylim = c(0, 100), ylab = "Reference score (0–100)",
         main = paste("CIUI research prototype:", sel$label))
    if (any(is.finite(q$wui_can_z))) {
      lines(x, q$epu_reference_0_100, col = ciui_palette[2], lty = 2, lwd = 1.6)
      legend("topleft", bty = "n", lty = c(1, 2), lwd = c(2.7, 1.6),
             col = ciui_palette[1:2],
             legend = c("50/50 experiment", "EPU-only reference"))
    }
    grid(col = "grey89")
    plot(x, q$epu_only_z, type = "l", col = ciui_palette[2], lwd = 1.9,
         xlab = "Quarter", ylab = "Fixed-base z-score",
         main = "Standardized uncertainty inputs (2004–2019 baseline)")
    lines(x, q$wui_can_z, col = ciui_palette[3], lwd = 1.9)
    abline(h = 0, lty = 3, col = "grey50"); grid(col = "grey89")
    legend("topleft", bty = "n", lty = 1, lwd = 2,
           col = ciui_palette[2:3],
           legend = c("Log Canadian EPU", "Log(1+Canada WUI)"))
    mtext("No final Canadian VIXI/BLP index; scores are NOT recession probabilities.",
          outer = TRUE, side = 1, line = -1, cex = 0.8)
  })
  save_plot("ciui_investment_overlay.png", function() {
    par(mfrow = c(2, 1), mar = c(4, 5, 3.6, 2))
    plot(x, score, type = "l", col = ciui_palette[1], lwd = 2.3,
         ylim = c(0, 100), xlab = "", ylab = "Reference score (0–100)",
         main = paste("Uncertainty:", sel$label))
    grid(col = "grey88")
    plot(x, q$real_business_nr_tangible_qoq_log_pct, type = "h",
         col = ciui_palette[2], lwd = 2,
         xlab = "Quarter", ylab = "Quarterly log growth (%)",
         main = "Real non-residential tangible business investment")
    abline(h = 0, col = "grey40", lty = 2); grid(col = "grey89")
  })
  save_plot("ciui_structural_breaks.png", function() {
    par(mfrow = c(2, 1), mar = c(4, 5, 3.6, 2))
    plot(x, z, type = "l", col = ciui_palette[1], lwd = 2.2,
         xlab = "", ylab = "Standardized composite",
         main = "BIC-selected mean-shift candidates (exploratory only)")
    br <- analyses$breaks
    if (nrow(br$segments)) for (i in seq_len(nrow(br$segments))) {
      seg <- br$segments[i, ]
      segments(quarter_start(seg$start_quarter), seg$mean_index,
               quarter_start(seg$end_quarter), seg$mean_index,
               col = ciui_palette[2], lwd = 2.3, lty = 2)
    }
    if (nrow(br$breaks)) for (quarter in br$breaks$break_quarter)
      abline(v = quarter_start(quarter), col = "firebrick", lty = 3)
    abline(h = 0, col = "grey70", lty = 3)
    r <- analyses$rolling
    ok <- r$x == "epu_only_z" & r$y == "wui_can_z"
    if (!any(is.finite(r$pearson_r[ok]))) ok <- r$x == sel$z &
      r$y == "BOS_INV"
    rr <- r[ok, , drop = FALSE]
    if (nrow(rr)) {
      plot(quarter_start(rr$quarter), rr$pearson_r, type = "l",
           col = ciui_palette[3], lwd = 2.0, ylim = c(-1,1),
           xlab = "Quarter", ylab = "8-quarter Pearson correlation",
           main = paste("Rolling correlation:", rr$x[1], "vs", rr$y[1]))
      abline(h = 0, col = "grey70", lty = 3)
    } else {
      plot.new(); title("Rolling correlations unavailable without component coverage")
    }
  })
  if (sum(is.finite(q$ciui_epu_wui_0_100)) > 0) {
    save_plot("ciui_weights_sensitivity.png", function() {
      plot(x, q$ciui_epu_wui_0_100, type = "l", ylim = c(0,100),
           col = ciui_palette[1], lwd = 2.5, xlab = "Quarter",
           ylab = "Fixed-base logistic score (0–100)",
           main = "EPU/WUI weight sensitivity (NOT the final CIUI)")
      lines(x, q$ciui_wui_epu40_0_100, col = ciui_palette[2], lty = 2, lwd = 2)
      lines(x, q$ciui_wui_epu60_0_100, col = ciui_palette[3], lty = 3, lwd = 2)
      grid(col = "grey88")
      legend("topleft", bty = "n", lty = c(1, 2, 3), lwd = 2,
             col = ciui_palette[1:3],
             legend = c("50% EPU, 50% WUI", "40% EPU, 60% WUI",
                        "60% EPU, 40% WUI"))
    })
  } else unlink("output/figures/ciui_weights_sensitivity.png")
  f <- "output/tables/ccui_ciui_comparison.csv"
  if (file.exists(f)) {
    c <- read.csv(f, stringsAsFactors = FALSE)
    xx <- quarter_start(c$quarter)
    save_plot("ciui_vs_ccui.png", function() {
      par(mfrow = c(2, 1), mar = c(4, 5, 3.7, 2))
      plot(xx, c$ccui, type = "l", col = ciui_palette[1], lwd = 2.3,
           ylim = c(0,100), xlab = "", ylab = "CCUI min-max (0–100)",
           main = "Consumer Uncertainty Index — teammate CCUI series")
      grid(col = "grey88")
      y <- if (any(is.finite(c$ciui_epu_wui_0_100)))
        c$ciui_epu_wui_0_100 else c$epu_reference_0_100
      plot(xx, y, type = "l", col = ciui_palette[2], lwd = 2.3,
           ylim = c(0,100), xlab = "Quarter",
           ylab = "Fixed-base logistic score",
           main = paste("Investment-relevant research uncertainty:",
                        if (any(is.finite(c$ciui_epu_wui_0_100)))
                          "EPU/WUI experiment" else "EPU only"))
      grid(col = "grey88")
      mtext("Only timing/correlation can be compared; different 0–100 scales.",
            outer = TRUE, side = 1, line = -1, cex = 0.8)
    })
  } else unlink("output/figures/ciui_vs_ccui.png")
  yr <- q$real_business_nr_tangible_qoq_log_pct
  future <- c(tail(yr, -1L), NA_real_)
  good <- is.finite(z) & is.finite(future)
  if (sum(good) >= 20L) save_plot("ciui_investment_scatter.png", function() {
    plot(z[good], future[good], pch = 19, cex = 0.85,
         col = ciui_palette[1], xlab = "Prototype standardized uncertainty at t",
         ylab = "Investment growth at t+1 (%)",
         main = "One-quarter-ahead association — descriptive, NOT causal")
    fit <- lm(future[good] ~ z[good])
    abline(fit, col = ciui_palette[2], lwd = 2)
    abline(h = 0, lty = 3, col = "grey60"); grid(col = "grey90")
    legend("topright", legend = sprintf("Correlation r = %.2f",
           cor(z[good], future[good])), bty = "n")
  })
}

score_language <- function(score) {
  if (!is.finite(score)) return("Unavailable: one or more required series are missing.")
  if (score >= 79.13913)
    return("Above +2 baseline standard deviations; markedly elevated in this fixed-reference model.")
  if (score >= 66.07564)
    return("Above +1 baseline standard deviation in this fixed-reference model.")
  if (score <= 33.92436)
    return("Below -1 baseline standard deviation in this fixed-reference model.")
  if (score >= 50)
    return("Above the 2004–2019 composite reference centre.")
  return("Below the 2004–2019 composite reference centre.")
}
write_ciui_report <- function(q, checks, analyses) {
  sel <- choose_research(q)
  usable <- which(is.finite(q[[sel$score]]))
  if (!length(usable)) stop("No reference scores available.")
  latest <- tail(usable, 1)
  source <- unique(q$wui_source_status)
  cov <- wui_coverage(q)
  ccui_file <- "output/tables/ccui_ciui_correlations.csv"
  ccui_corr <- if (file.exists(ccui_file)) read.csv(ccui_file) else NULL
  fmt <- function(x, digits = 2) if (is.finite(x)) sprintf(paste0("%.",digits,"f"),x) else "NA"
  choose_status <- if (sel$z == "epu_only_z")
    "EPU-only benchmark; WUICAN not yet downloaded or not valid."
  else paste("50/50 Canadian EPU + Canada WUI EXPERIMENT; WUI source:", source)
  headline <- c(
    "# Canadian Investment Uncertainty — automatically generated research report",
    "",
    paste("Generated:", format(Sys.time(), "%Y-%m-%d %H:%M %Z")),
    "",
    "## What was actually calculated",
    "",
    paste("**Model:**", sel$label),
    paste("**Data approval:**", choose_status),
    paste("**Latest usable quarter:**", q$quarter[latest]),
    paste("**Latest model score:**", fmt(q[[sel$score]][latest]), "/ 100"),
    paste("**Latest standardized value:**", fmt(q[[sel$z]][latest]), "reference SD"),
    paste("**Interpretation:**", score_language(q[[sel$score]][latest])),
    "",
    "The 0–100 score uses `100 * plogis((weighted_z / fixed_baseline_sd) / 1.5)`;",
    "the EPU-only benchmark uses `100 * plogis(epu_z / 1.5)`.",
    "A score near 66.1 corresponds to one fixed-baseline standard deviation above the",
    "historical centre under a fixed logistic mapping. It is NOT the probability",
    "of a recession, NOT a prediction of investment, NOT a percentage of investors,",
    "and NOT numerically comparable to CCUI's changing min–max 0–100 scaling.",
    "",
    "## Index ingredients and formula",
    "",
    "- Monthly Canadian EPU: complete three-month quarterly mean, followed by log and",
    "  fixed 2004Q1–2019Q4 standardization (64 quarters).",
    "- Quarterly Canada WUI (WUICAN): `log(1 + WUI)` and the same fixed baseline.",
    "- **Experimental** score (only when both exist): `0.5*zEPU + 0.5*zWUI`.",
    "- **Proposed future core, still unavailable:** `0.5*zEPU + 0.5*zCanadianVIXI`.",
    "- **Proposed future extended, still unavailable:** equal weights on EPU,",
    "  Canadian VIXI and validated BLP within-firm subjective uncertainty.",
    "- Canadian BOS investment intentions and investment expenditures are",
    "  diagnostic OUTCOMES, never automatically made uncertainty components.",
    "",
    "## Data completeness",
    ""
  )
  for (i in seq_len(nrow(cov))) headline <- c(headline,
    paste0("- ", cov$component[i], ": ", cov$valid_quarters[i], " usable quarters",
           " (", ifelse(is.na(cov$first_valid[i]), "none", cov$first_valid[i]),
           " through ", ifelse(is.na(cov$last_valid[i]), "none", cov$last_valid[i]), ")."))
  headline <- c(headline, "",
    "## Descriptive checks (no causal interpretation)",
    "")
  for (i in seq_len(nrow(analyses$correlations))) {
    d <- analyses$correlations[i, ]
    headline <- c(headline, paste0("- ", d$pair, ": r=", fmt(d$pearson_r),
                                  " (n=", d$n_quarters, ")."))
  }
  headline <- c(headline, "",
    paste("Workbook replication checks passing:",
          sum(checks$passes), "of", nrow(checks)), "")
  if (!is.null(ccui_corr)) for (i in seq_len(nrow(ccui_corr))) {
    d <- ccui_corr[i, ]
    headline <- c(headline, paste0("- ", d$pair, ": r=", fmt(d$pearson_r),
                                  " (n=", d$n_quarters, ")."))
  }
  headline <- c(headline, "",
    "## Breakpoints and forecasts",
    "",
    paste("- Mean-shift breakpoint candidates:",
          if (nrow(analyses$breaks$breaks))
            paste(analyses$breaks$breaks$break_quarter, collapse = ", ")
          else "none selected by BIC"),
    "- Break locations are **BIC-selected descriptive partitions**, NOT significant",
    "  break tests and not proof of economic regime shifts.",
    "- Rolling-origin predictive comparisons use current-vintage data, not historical",
    "  release vintages. Forecasting results are exploratory, not live performance.",
    "",
    "## Missing data and research limitations",
    "",
    "- Official VIXI and BLP histories are still required for the intended CIUI.",
    "- WUI and EPU are both narrative/text indicators; correlation, weighting,",
    "  and investment-specific validity should be reviewed by faculty.",
    "- WUI retrieved into `data/incoming/` is unreviewed until source approval.",
    "- Official baseline parameters are fixed; adding recent quarters does not",
    "  revise past scores unless an approved source or methodology is revised.",
    "- September 2026 EPU is quarantined by the workbook pending provenance check.",
    "- Quarterly values are current-vintage; precise release/publication lags not",
    "  reconstructed. Do not interpret retrospective models as real-time forecasts.",
    "",
    "## Important generated outputs",
    "",
    "- `data/processed/ciui_research_series.csv` — full components and prototypes",
    "- `output/figures/ciui_index.png` — main component/index graphic",
    "- `output/figures/ciui_structural_breaks.png` — break + rolling correlations",
    "- `output/figures/ciui_vs_ccui.png` — CCUI timing comparison (when available)",
    "- `output/tables/ciui_pseudo_oos_metrics.csv` — exploratory validation",
    "- `output/tables/ciui_weight_sensitivity.csv` — weight experiment (if WUI present)"
  )
  writeLines(headline, "output/CIUI_RESEARCH_REPORT.md", useBytes = TRUE)
  write_csv(data.frame(
    quarter = q$quarter[latest], model = sel$label,
    score_0_100 = q[[sel$score]][latest],
    standardized_value = q[[sel$z]][latest],
    interpretation = score_language(q[[sel$score]][latest]),
    wui_status = source,
    is_final_ciui = FALSE,
    note = "Experimental research score; NOT probability / percentage / investment forecast."
  ), "output/tables/ciui_latest_interpretation.csv")
  cat(paste(headline[1:13], collapse = "\n"), "\n")
}
