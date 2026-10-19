# Charts in base R. Produced only with data that are available.
plot_ciui <- function(q, checks) {
  dir.create("output/figures", recursive = TRUE, showWarnings = FALSE)
  view <- q[is.finite(q$epu_only_z), , drop = FALSE]
  if (!nrow(view)) stop("No EPU prototype data to plot.")
  x <- quarter_start(view$quarter)
  png("output/figures/epu_and_external_comparator.png",
      width = 1600, height = 900, res = 150)
  par(mar = c(6, 5, 4, 2))
  ylim <- range(c(view$epu_only_z, view$external_equal), na.rm = TRUE)
  plot(x, view$epu_only_z, type = "l", col = "#20547A",
       lwd = 2.2, ylim = ylim, xlab = "Quarter",
       ylab = "Standard deviations relative to 2004–2019",
       main = "Canadian policy uncertainty: prototype and US comparator")
  lines(x, view$external_equal, col = "#B66A25", lty = 2, lwd = 2)
  abline(h = 0, col = "gray60", lty = 3)
  legend("topleft", bty = "n", lty = c(1,2), lwd = 2,
         col = c("#20547A", "#B66A25"),
         legend = c("Canadian EPU only", "EPU + US VIX — external comparator"))
  mtext("Neither line is the finalized Canadian CIUI.", side = 1, line = 4.2,
        cex = 0.85)
  dev.off()

  png("output/figures/epu_and_investment_growth.png",
      width = 1600, height = 900, res = 150)
  par(mfrow = c(2, 1), mar = c(3, 5, 3, 2))
  xx <- quarter_start(q$quarter)
  plot(xx, q$epu_only_z, type = "l", lwd = 2, col = "#20547A",
       xlab = "", ylab = "EPU z-score",
       main = "Canadian EPU-only prototype (NOT CIUI)")
  abline(h = 0, col = "gray70", lty = 3)
  plot(xx, q$real_business_nr_tangible_qoq_log_pct,
       type = "h", lwd = 2, col = "#B66A25", xlab = "Quarter",
       ylab = "Quarterly log growth (%)",
       main = "Real non-residential tangible business investment growth")
  abline(h = 0, col = "gray70", lty = 3)
  dev.off()


  # Side-by-side CCUI chart, explicitly showing distinct units, only when
  # the teammate CCUI folder is available as a sibling.
  align_path <- "output/tables/ccui_ciui_research_alignment.csv"
  if (file.exists(align_path)) {
    joined <- read.csv(align_path, stringsAsFactors = FALSE)
    joined <- joined[order(quarter_start(joined$quarter)), , drop = FALSE]
    dates <- quarter_start(joined$quarter)
    png("output/figures/ccui_and_epu_parallel.png",
        width = 1600, height = 980, res = 150)
    par(mfrow = c(2, 1), mar = c(3, 5, 3, 2))
    plot(dates, joined$ccui, type = "l", lwd = 2, col = "#30538C",
         xlab = "", ylab = "CCUI (0–100)",
         main = "Canadian Consumer Uncertainty Index (teammate CCUI series)")
    plot(dates, joined$epu_only_z, type = "l", lwd = 2,
         col = "#B66A25", xlab = "Quarter", ylab = "EPU z-score",
         main = "EPU-only prototype (NOT Canadian CIUI)")
    abline(h = 0, col = "gray70", lty = 3)
    dev.off()
  }
  # An exploratory single-break marker, not a formal test or significant date.
  candidate_path <- "output/tables/exploratory_break_candidate.csv"
  if (file.exists(candidate_path)) {
    c <- read.csv(candidate_path, stringsAsFactors = FALSE)
    if (nrow(c) && !is.na(c$candidate_break[1])) {
      png("output/figures/epu_exploratory_break.png",
          width = 1600, height = 850, res = 150)
      plot(quarter_start(view$quarter), view$epu_only_z, type = "l",
           lwd = 2, col = "#20547A", xlab = "Quarter", ylab = "EPU z-score",
           main = "Exploratory mean-split candidate — no significance test")
      abline(v = quarter_start(c$candidate_break[1]), col = "#B66A25",
             lty = 2, lwd = 2)
      abline(h = 0, col = "gray70", lty = 3)
      legend("topleft", bty = "n",
             legend = paste("Candidate split:", c$candidate_break[1]),
             lty = 2, col = "#B66A25")
      dev.off()
    }
  }

  last_epu <- tail(q$quarter[is.finite(q$epu_only_z)], 1)
  report <- c(
    "CIUI RESEARCH PIPELINE — STATUS REPORT",
    paste("Generated", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")),
    paste("Quarterly skeleton:", nrow(q), "quarters"),
    paste("EPU valid quarters:", sum(is.finite(q$epu_only_z))),
    paste("Last accepted EPU quarter:", last_epu),
    paste("Investment growth quarters:",
          sum(is.finite(q$real_business_nr_tangible_qoq_log_pct))),
    paste("BOS investment intention quarters:", sum(is.finite(q$BOS_INV))),
    paste("Canadian core CIUI available quarters:",
          sum(is.finite(q$ciui_canadian_core_z))),
    paste("Extended CIUI available quarters:",
          sum(is.finite(q$ciui_canadian_extended_z))),
    paste("Replication checks:", sum(checks$passes), "of", nrow(checks)),
    "", "CAUTION: EPU-only is a prototype; EPU+US VIX is external only.",
    "Full CIUI remains unavailable until genuine Canadian VIXI + approved calibration.",
    "BLP subjective uncertainty remains unavailable for extended CIUI.",
    "Data are fixed research snapshots; no historical vintage reconstruction.",
    "Investment outcomes and BOS are diagnostics, not index ingredients.",
    "Descriptive associations are not causal or real-time forecasting tests."
  )
  writeLines(report, "output/tables/run_summary.txt")
  cat(paste(report, collapse = "\n"), "\n")
}
