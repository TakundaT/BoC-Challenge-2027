# Final-style presentation figures. Base R only, no plot packages.
# Headlines use plain economic language; specification and limitations appear
# in footnotes, README, and the automatically produced research report.

pal <- c(navy = "#17324D", teal = "#187F82", gold = "#C18B35",
         slate = "#6B7F8E", red = "#B35B58", grey = "#DDE4E9")

fig <- function(name, fun, width = 1800, height = 1020) {
  dir.create("output/figures", showWarnings = FALSE, recursive = TRUE)
  png(file.path("output/figures", name), width = width, height = height,
      res = 160, bg = "white")
  tryCatch({
    par(family = "sans", fg = pal["navy"], col.axis = pal["navy"],
        col.lab = pal["navy"], col.main = pal["navy"], las = 1,
        mar = c(5.0, 5.2, 3.2, 2), cex.main = 1.15, cex.lab = 0.93)
    fun()
  }, finally = grDevices::dev.off())
  invisible(name)
}

axis_theme <- function() {
  abline(h = pretty(par("usr")[3:4]), col = "#E9EEF1", lwd = 0.7)
}

footer_note <- function(txt) {
  mtext(txt, side = 1, line = 3.7, cex = 0.69, col = "#647480")
}

plot_ciui_final <- function(q, analyses) {
  x <- quarter_start(q$quarter)
  d <- q$ciui_epu_wui_0_100
  z <- q$ciui_epu_wui_std
  if (sum(is.finite(d)) < 64L)
    stop("Presentation figures need 64 valid EPU/WUI calibration quarters.")

  made <- character()
  record <- function(name, fun, height = 1020) {
    fig(name, fun, height = height)
    made <<- c(made, name)
  }

  record("01_CIUI_index.png", function() {
    plot(x, d, type = "n", ylim = c(0, 100), xlab = "Quarter",
         ylab = "Uncertainty score (0-100)",
         main = "Canadian Investment Uncertainty Index")
    rect(xleft = min(x), ybottom = 33.925, xright = max(x),
         ytop = 66.075, col = "#F4F7F8", border = NA)
    axis_theme()
    abline(h = 50, lty = 2, col = pal["slate"])
    lines(x, d, col = pal["navy"], lwd = 2.8)
    good <- which(is.finite(d))
    points(x[tail(good, 1)], d[tail(good, 1)], pch = 21,
           bg = pal["gold"], col = pal["navy"], cex = 1.5)
    legend("topleft", bty = "n", lwd = 2.5,
           col = pal["navy"], legend = "EPU + Canada WUI, equal weights")
    footer_note("Fixed 2004-2019 reference; the score is a relative measure, not a probability.")
  })

  record("02_CIUI_components.png", function() {
    ry <- range(c(q$epu_only_z, q$wui_can_z), na.rm = TRUE)
    plot(x, q$epu_only_z, type = "n", ylim = ry, xlab = "Quarter",
         ylab = "Standard deviations relative to reference",
         main = "Canadian Uncertainty: Underlying Components")
    axis_theme(); abline(h = 0, col = pal["slate"], lty = 2)
    lines(x, q$epu_only_z, col = pal["teal"], lwd = 2.3)
    lines(x, q$wui_can_z, col = pal["gold"], lwd = 2.3)
    legend("topleft", bty = "n", lty = 1, lwd = 2.3,
           col = c(pal["teal"], pal["gold"]),
           legend = c("Canadian economic policy uncertainty",
                      "Canadian world uncertainty"))
    footer_note("Quarterly EPU = mean of 3 months; log(EPU) and log(1+WUI), 2004-2019 z-scores.")
  })

  record("03_CIUI_contributions.png", function() {
    a <- 0.5 * q$epu_only_z
    b <- 0.5 * q$wui_can_z
    rng <- range(c(a, b, q$ciui_epu_wui_raw), na.rm = TRUE)
    plot(x, a, type = "n", ylim = rng, xlab = "Quarter",
         ylab = "Weighted standardized contribution",
         main = "Contributions to Investment Uncertainty")
    axis_theme(); abline(h = 0, col = pal["slate"], lty = 2)
    lines(x, a, col = pal["teal"], lwd = 1.8)
    lines(x, b, col = pal["gold"], lwd = 1.8)
    lines(x, q$ciui_epu_wui_raw, col = pal["navy"], lwd = 2.6)
    legend("topleft", bty = "n", col = c(pal["navy"],pal["teal"],pal["gold"]),
           lty = 1, lwd = c(2.6, 1.8, 1.8),
           legend = c("Combined", "50% EPU contribution", "50% WUI contribution"))
    footer_note("The weighted contributions add exactly to the raw composite before rescaling.")
  })

  comparison <- "output/tables/ccui_ciui_comparison.csv"
  if (file.exists(comparison)) {
    cc <- read.csv(comparison, stringsAsFactors = FALSE)
    cc <- cc[order(quarter_start(cc$quarter)), , drop = FALSE]
    xx <- quarter_start(cc$quarter)
    if (nrow(cc) >= 12L) {
      record("04_CIUI_vs_CCUI.png", function() {
        par(mfrow = c(2, 1), mar = c(4, 5.2, 3, 2))
        plot(xx, cc$ccui, type = "n", ylim = c(0, 100), xlab = "",
             ylab = "CCUI (0-100)", main = "Canadian Consumer Uncertainty Index")
        axis_theme()
        lines(xx, cc$ccui, col = pal["gold"], lwd = 2.6)
        plot(xx, cc$ciui_epu_wui_0_100, type = "n", ylim = c(0, 100),
             xlab = "Quarter", ylab = "CIUI (0-100)",
             main = "Canadian Investment Uncertainty Index")
        axis_theme()
        lines(xx, cc$ciui_epu_wui_0_100, col = pal["navy"], lwd = 2.6)
        footer_note("Scales differ: compare peaks and timing, not numerical level gaps.")
      }, height = 1130)

      # Re-standardize both published series within the same CCUI overlap base,
      # solely for the visual shape/timing comparison. This does not change CIUI.
      overlap <- cc$quarter >= "2014Q4" & cc$quarter <= "2019Q4"
      valid <- overlap & is.finite(cc$ccui) & is.finite(cc$ciui_epu_wui_std)
      if (sum(valid) >= 12L) {
        a <- (cc$ccui - mean(cc$ccui[valid])) / sd(cc$ccui[valid])
        b <- (cc$ciui_epu_wui_std -
              mean(cc$ciui_epu_wui_std[valid])) / sd(cc$ciui_epu_wui_std[valid])
        record("05_CIUI_CCUI_common_baseline.png", function() {
          rg <- range(c(a,b), na.rm = TRUE)
          plot(xx, a, type = "n", ylim = rg, xlab = "Quarter",
               ylab = "Common-period standard deviations",
               main = "Consumer and Investment Uncertainty: Common Reference")
          axis_theme(); abline(h = 0, col = pal["slate"], lty = 2)
          lines(xx, a, col = pal["gold"], lwd = 2.5)
          lines(xx, b, col = pal["navy"], lwd = 2.5)
          legend("topleft", bty = "n", lty = 1, lwd = 2.5,
                 col = c(pal["gold"],pal["navy"]),
                 legend = c("CCUI", "CIUI (EPU/WUI specification)"))
          footer_note("Both series rebased only for this plot to 2014Q4-2019Q4; source indexes unchanged.")
        })
      }
    }
  }

  record("06_CIUI_investment_growth.png", function() {
    y <- q$real_business_nr_tangible_qoq_log_pct
    par(mfrow = c(2, 1), mar = c(4, 5.2, 3, 2))
    plot(x, d, type = "n", ylim = c(0,100), xlab = "",
         ylab = "Uncertainty score", main = "Investment Uncertainty")
    axis_theme(); lines(x, d, col = pal["navy"], lwd = 2.6)
    plot(x, y, type = "n", xlab = "Quarter",
         ylab = "QoQ log growth (%)", main = "Real Business Investment Growth")
    axis_theme(); abline(h = 0, col = pal["slate"], lty = 2)
    lines(x, y, col = pal["teal"], lwd = 2.0)
    footer_note("Business tangible non-residential investment; descriptive, not causal.")
  }, height = 1130)

  record("07_CIUI_BOS_investment_intentions.png", function() {
    par(mfrow = c(2, 1), mar = c(4, 5.2, 3, 2))
    plot(x, d, type = "n", ylim = c(0,100), xlab = "",
         ylab = "Uncertainty score", main = "Investment Uncertainty")
    axis_theme(); lines(x, d, col = pal["navy"], lwd = 2.5)
    plot(x, q$BOS_INV, type = "n", xlab = "Quarter",
         ylab = "Balance of opinion", main = "Business Outlook Survey: Investment Intentions")
    axis_theme(); abline(h = 0, col = pal["slate"], lty = 2)
    lines(x, q$BOS_INV, col = pal["gold"], lwd = 2)
    footer_note("Bank of Canada BOS intentions validate the index but are not an index component.")
  }, height = 1130)

  corr <- analyses$correlations
  corr <- corr[is.finite(corr$pearson_r), , drop = FALSE]
  if (nrow(corr)) {
    record("08_CIUI_correlations.png", function() {
      par(mar = c(5, 14, 3.0, 2))
      labs <- sub("^Prototype", "CIUI", corr$pair)
      labs <- sub("EPU vs WUI", "EPU vs WUI", labs, fixed = TRUE)
      labs <- gsub("investment", "investment", labs, fixed = TRUE)
      labs <- ifelse(nchar(labs) > 48, paste0(substr(labs,1,45),"..."), labs)
      vals <- corr$pearson_r
      ord <- order(vals)
      barplot(vals[ord], names.arg = labs[ord], horiz = TRUE, las = 1,
              col = ifelse(vals[ord] < 0, pal["gold"], pal["teal"]),
              border = NA, xlim = c(-1,1), cex.names = 0.82,
              xlab = "Pearson correlation", main = "Uncertainty and Investment: Correlation Summary")
      abline(v = 0, col = pal["slate"])
      footer_note("Contemporaneous associations; different sample sizes and no causal interpretation.")
    })
  }

  r <- analyses$rolling
  chosen <- r[r$x == "epu_only_z" & r$y == "wui_can_z", , drop = FALSE]
  if (nrow(chosen)) {
    record("09_CIUI_rolling_correlation.png", function() {
      rx <- quarter_start(chosen$quarter)
      plot(rx, chosen$pearson_r, type = "n", ylim = c(-1,1),
           xlab = "Quarter", ylab = "Pearson correlation",
           main = "Changing Relationship Between Uncertainty Components")
      axis_theme(); abline(h = 0, col = pal["slate"], lty = 2)
      lines(rx, chosen$pearson_r, col = pal["teal"], lwd = 2.6)
      legend("bottomleft", bty = "n",
             legend = "Rolling 8-quarter correlation: EPU vs WUI",
             col = pal["teal"], lty = 1, lwd = 2.4)
      footer_note("Eight quarterly observations per complete window; descriptive co-movement.")
    })
  }

  if (any(is.finite(q$ciui_wui_epu40_0_100))) {
    record("10_CIUI_weight_sensitivity.png", function() {
      plot(x, d, type = "n", xlab = "Quarter",
           ylab = "Uncertainty score (0-100)", ylim = c(0,100),
           main = "Investment Uncertainty: Sensitivity to Indicator Weights")
      axis_theme()
      lines(x, q$ciui_wui_epu40_0_100, col = pal["teal"], lwd = 1.8, lty = 2)
      lines(x, q$ciui_wui_epu60_0_100, col = pal["gold"], lwd = 1.8, lty = 3)
      lines(x, d, col = pal["navy"], lwd = 2.6)
      legend("topleft", bty = "n", lty = c(1, 2, 3), lwd = c(2.6, 1.8, 1.8),
             col = c(pal["navy"], pal["teal"], pal["gold"]),
             legend = c("50% EPU / 50% WUI", "40% EPU / 60% WUI",
                        "60% EPU / 40% WUI"))
      footer_note("Alternative weights use the same frozen 2004-2019 reference.")
    })
  }

  record("11_CIUI_structural_breaks.png", function() {
    plot(x, z, type = "n", xlab = "Quarter",
         ylab = "Standardized uncertainty", main = "Shifts in Canadian Investment Uncertainty")
    axis_theme(); abline(h = 0, col = pal["slate"], lty = 2)
    lines(x, z, col = pal["navy"], lwd = 2.5)
    breaks <- analyses$breaks$breaks
    if (nrow(breaks)) for (qtr in breaks$break_quarter)
      abline(v = quarter_start(qtr), lty = 3, lwd = 1.5, col = pal["red"])
    legend("topleft", bty = "n", lwd = c(2.5, 1.5), lty = c(1,3),
           col = c(pal["navy"],pal["red"]),
           legend = c("CIUI standardized", "Candidate mean-shift boundary"))
    footer_note("BIC-selected descriptive mean shifts; NOT significance-tested break dates.")
  })

  fut <- c(tail(q$real_business_nr_tangible_qoq_log_pct, -1), NA_real_)
  ok <- is.finite(z) & is.finite(fut)
  if (sum(ok) > 20L) {
    record("12_CIUI_next_quarter_investment.png", function() {
      plot(z[ok], fut[ok], pch = 19, cex = 0.85, col = pal["teal"],
           xlab = "Current CIUI (reference standard deviations)",
           ylab = "Next-quarter investment growth (%)",
           main = "Investment Uncertainty and Subsequent Investment")
      axis_theme()
      fit <- lm(fut[ok] ~ z[ok])
      abline(fit, col = pal["gold"], lwd = 2.5)
      abline(h = 0, col = pal["slate"], lty = 2)
      legend("topright", bty = "n",
             legend = sprintf("Pearson r = %.2f | n = %d",
                              cor(z[ok], fut[ok]), sum(ok)))
      footer_note("Simple descriptive relationship; not a causal effect or a live forecast.")
    })
  }

  bt <- analyses$backtest
  if (nrow(bt) >= 5L) {
    record("13_CIUI_pseudo_oos_forecast.png", function() {
      xx <- quarter_start(bt$target_quarter)
      ys <- range(c(bt$realized_growth, bt$benchmark_forecast,
                    bt$uncertainty_forecast), na.rm = TRUE)
      plot(xx, bt$realized_growth, type = "n", ylim = ys,
           xlab = "Quarter", ylab = "Next-quarter investment growth (%)",
           main = "Investment Growth: Historical Forecast Comparison")
      axis_theme(); abline(h = 0, col = pal["slate"], lty = 2)
      lines(xx, bt$realized_growth, col = pal["navy"], lwd = 2.6)
      lines(xx, bt$benchmark_forecast, col = pal["gold"], lwd = 1.8, lty = 2)
      lines(xx, bt$uncertainty_forecast, col = pal["teal"], lwd = 1.8, lty = 3)
      legend("topleft", bty = "n", lty = c(1,2,3), lwd = c(2.6,1.8,1.8),
             col = c(pal["navy"],pal["gold"],pal["teal"]),
             legend = c("Observed", "Autoregressive benchmark", "Benchmark + CIUI"))
      footer_note("Expanding-window pseudo-out-of-sample, current-vintage; release-time vintages unavailable.")
    })
  }

  record("14_CIUI_selected_historical_periods.png", function() {
    plot(x, d, type = "n", ylim = c(0,100), xlab = "Quarter",
         ylab = "Uncertainty score (0-100)",
         main = "Canadian Investment Uncertainty Across Historical Episodes")
    axis_theme(); lines(x, d, col = pal["navy"], lwd = 2.6)
    qs <- c("2008Q4","2020Q2","2025Q1")
    lb <- c("Financial crisis","COVID-19","Trade tensions")
    for (i in seq_along(qs)) {
      j <- match(qs[i], q$quarter)
      if (!is.na(j) && is.finite(d[j])) {
        points(x[j], d[j], pch = 21, bg = pal["gold"], col = pal["navy"], cex = 1.1)
        text(x[j], d[j], labels = lb[i], pos = if (d[j]>75) 1 else 3,
             cex = 0.72, offset = 0.7, col = pal["navy"])
      }
    }
    footer_note("Dates are contextual reference markers, not event-attribution or validation tests.")
  })

  coverage <- data.frame(
    label = c("Canadian policy uncertainty (EPU)",
              "World uncertainty (Canada)",
              "Business Outlook Survey (BOS)",
              "Real business investment",
              "Canadian VIXI",
              "BLP subjective uncertainty"),
    count = c(sum(is.finite(q$epu_only_z)),
              sum(is.finite(q$wui_can_z)),
              sum(is.finite(q$BOS_INV)),
              sum(is.finite(q$real_business_nr_tangible_qoq_log_pct)),
              sum(is.finite(q$log_vixi)),
              sum(is.finite(q$blp_uncertainty))))
  record("15_CIUI_source_coverage.png", function() {
    par(mar = c(5, 12, 3, 3))
    barplot(rev(coverage$count), names.arg = rev(coverage$label),
            horiz = TRUE, las = 1, xlim = c(0,max(coverage$count)+12),
            col = c(pal["slate"],pal["slate"],pal["teal"],pal["teal"],
                    pal["navy"],pal["navy"]), border = NA,
            cex.names = 0.82, xlab = "Quarters with observations",
            main = "Historical Coverage of Research Data")
    footer_note("VIXI and BLP are not inferred or replaced by other datasets.")
  })

  directory <- data.frame(filename = made,
                          description = sub("\\.png$", "", gsub("_", " ", made)),
                          stringsAsFactors = FALSE)
  write_csv(directory, "output/tables/figure_manifest.csv")
  invisible(made)
}
