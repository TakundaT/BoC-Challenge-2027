# 04_visualization.R
# Purpose: plot the Canadian Consumer Uncertainty Index over time

suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
})

plot_ccui <- function(df, title = "Canadian Consumer Uncertainty Index") {
  ggplot(df, aes(x = date, y = ccui_index)) +
    geom_line(color = "steelblue", linewidth = 1.2) +
    geom_point(color = "darkblue", size = 1.5) +
    labs(
      title = title,
      x = "Date",
      y = "CCUI (0-100)"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(size = 14, face = "bold"),
      axis.title = element_text(size = 11)
    )
}

# Example usage:
# plot_ccui(ccui_df)
# ggsave(file.path(here::here(), "CCUI", "output", "figures", "ccui_index.png"), width = 9, height = 6)
