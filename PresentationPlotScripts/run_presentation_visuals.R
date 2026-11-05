#!/usr/bin/env Rscript
# ============================================================
# Presentation visual generation batch script
#
# Purpose:
#   Run only the presentation-ready chart scripts you want, without
#   executing the full repo analysis pipeline.
#
# Usage:
#   1. Edit PRESENTATION_SCRIPTS below to include only the scripts you need.
#   2. From the repo root:
#         Rscript "PresentationPlotScripts/run_presentation_visuals.R"
#
# Notes:
#   - This wrapper is intentionally selective.
#   - Each selected script should manage its own outputs and can be added
#     or removed one-by-one as needed.
# ============================================================

run_selected_scripts <- function(scripts) {
  root <- getwd()
  out_dir <- file.path(root, "plots", "Presentation Plots")
  if (!dir.exists(out_dir)) {
    dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  }

  # Load the repo-wide default presentation theme before running any script.
  style_path <- file.path(root, "PresentationPlotScripts", "consistent_plot_style.R")
  if (file.exists(style_path)) {
    source(style_path, local = FALSE)
  }

  for (file in scripts) {
    full_path <- file.path(root, file)

    if (!file.exists(full_path)) {
      warning(sprintf("Skipping missing script: %s", file), call. = FALSE)
      next
    }

    cat(sprintf("\n=== Running %s ===\n", file))
    source(full_path, local = FALSE)
    cat(sprintf("=== Finished %s ===\n\n", file))
  }
}

# --- Select only the presentation charts you want to generate ---
# These are the chart scripts that correspond to the slide-ready visuals in the
# deck. Keep this list narrow; do not run the full model-estimation pipeline.
# All outputs are directed to the shared slide folder: plots/Presentation Plots
PRESENTATION_SCRIPTS <- c(
  "PresentationPlotScripts/17_plot_tariff_presentation.R",
  "PresentationPlotScripts/18_plot_oil_benchmarks_presentation.R",
  "PresentationPlotScripts/19_plot_exports_by_partner_presentation.R",
  "PresentationPlotScripts/20_plot_export_growth_presentation.R",
  "PresentationPlotScripts/21_plot_real_merchandise_imports_presentation.R",
  "PresentationPlotScripts/22_plot_currency_levels_presentation.R",
  "PresentationPlotScripts/23_plot_output_gap_forecast_presentation.R",
  "PresentationPlotScripts/24_plot_gdp_expenditure_components_presentation.R",
  "PresentationPlotScripts/25_plot_headline_vs_cpi_trim_presentation.R"
  # If you later want to include additional deck visuals, add them here one-by-one.
)

if (sys.nframe() == 0L) {
  run_selected_scripts(PRESENTATION_SCRIPTS)
  cat("\nPresentation plot batch complete.\n")
}
