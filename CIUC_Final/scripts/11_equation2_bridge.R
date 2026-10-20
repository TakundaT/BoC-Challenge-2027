# Connect uncertainty research to the team's existing Equation 2 investment script.
# DO NOT modify the teammate's 03_equation_2.R automatically.
# All coefficients must be RE-ESTIMATED if changing uncertainty definition/units.
export_equation2_bridge <- function(q) {
  if (!is_quarterly_contiguous(q$quarter)) stop("Eq2 bridge requires contiguous quarters.")
  lag1 <- function(x) c(NA_real_, head(x, -1L))
  output <- data.frame(
    quarter = q$quarter,
    equation2_yearqtr = paste0(substr(q$quarter, 1L, 4L), " Q",
                               substr(q$quarter, 6L, 6L)),
    unc_original_epu_div100 = q$epu_mean / 100,
    unc_epu_standardized = q$epu_only_z,
    unc_epu_lag1_z = lag1(q$epu_only_z),
    unc_experimental_50_50_standardized = q$ciui_epu_wui_std,
    unc_experimental_lag1_z = lag1(q$ciui_epu_wui_std),
    unc_experimental_display_0_100 = q$ciui_epu_wui_0_100,
    unc_proposed_canadian_vixi_core_z = q$ciui_canadian_core_z,
    tangible_investment_growth_qoq_percent = q$real_business_nr_tangible_qoq_log_pct,
    real_business_investment_level = q$real_business_nr_tangible,
    wui_source_status = q$wui_source_status,
    stringsAsFactors = FALSE
  )
  if (anyDuplicated(output$quarter)) stop("Duplicate Eq2 bridge quarters.")
  write_csv(output, "output/tables/ciui_equation2_bridge.csv")
  write_csv(output, "data/processed/ciui_equation2_bridge.csv")
  png("output/figures/ciui_equation2_uncertainty.png",
      width = 1600, height = 980, res = 150)
  par(mfrow = c(2L, 1L), mar = c(4.5, 5, 3.7, 2))
  x <- quarter_start(q$quarter)
  plot(x, output$unc_original_epu_div100, type = "l", lwd = 2.1,
       col = "#1f77b4", xlab = "", ylab = "EPU quarterly mean / 100",
       main = "Investment Model: Current Uncertainty Input")
  grid(col = "grey88")
  plot(x, output$unc_experimental_50_50_standardized, type = "l",
       lwd = 2.1, col = "#ff7f0e", xlab = "Quarter",
       ylab = "Fixed-reference SD units",
       main = "Investment Model: EPU-WUI Uncertainty Input")
  abline(h = 0, col = "grey60", lty = 3)
  grid(col = "grey88")
  dev.off()
  invisible(output)
}
