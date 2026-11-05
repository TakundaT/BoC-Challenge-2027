# ==============================================================================
# 17_plot_tariff_presentation.R
# Presentation-style plot of U.S. vs Canadian effective tariff rates.
# Matches the deck styling in 16_plot_ccui_vs_ciui_annotated.R but uses the
# bilateral tariff data from the BoC challenge repo and larger fonts.
# ==============================================================================

source("PresentationPlotScripts/consistent_plot_style.R")

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(zoo)
})

# Run from repo root if possible; otherwise, resolve relative to this script.
if (file.exists("00_tarrif_us.R") && file.exists("00_tariff_can.R")) {
  repo_root <- getwd()
} else {
  repo_root <- normalizePath(file.path(getwd(), "..", ".."), mustWork = FALSE)
  setwd(repo_root)
}

source(file.path(repo_root, "00_tarrif_us.R"))
source(file.path(repo_root, "00_tariff_can.R"))

# 1. Build the repo's tariff series --------------------------------------------
start_q <- as.yearqtr("2020 Q1")
end_q   <- as.yearqtr("2026 Q2")

us_tariff <- build_tariff_us(start_q = start_q, end_q = end_q) %>%
  as_tibble() %>%
  transmute(
    quarter = quarter,
    date = as.Date(as.yearqtr(quarter)),
    rate = as.numeric(tariff_us),
    series = "U.S. Effective Tariff"
  )

can_tariff <- build_tariff_can(start_q = start_q, end_q = end_q) %>%
  as_tibble() %>%
  transmute(
    quarter = quarter,
    date = as.Date(as.yearqtr(quarter)),
    rate = as.numeric(tariff_can),
    series = "Canadian Counter-Tariff"
  )

plot_df <- bind_rows(us_tariff, can_tariff) %>%
  mutate(
    series = factor(series, levels = c("U.S. Effective Tariff", "Canadian Counter-Tariff"))
  )

# 2. Theme and palette --------------------------------------------------------
# Match the deck look using the shared presentation-style helper.
frame_blue <- "#0a5ea8"
axis_blue <- "#1a2e46"
text_blue <- "#1f2f43"
muted <- "#6b7d8f"
panel_fill <- "#edf3f7"
legend_bg <- "#f8fafc"

quarter_label <- function(x) {
  q <- ceiling(as.numeric(format(x, "%m")) / 3)
  yr <- format(x, "%y")
  paste0("Q", q, " '", yr)
}

# 3. Plot --------------------------------------------------------------------
p <- ggplot(plot_df, aes(x = date, y = rate, colour = series)) +
  annotate(
    "rect",
    xmin = as.Date("2025-01-01"), xmax = as.Date("2026-01-01"),
    ymin = -0.1, ymax = 4.6,
    fill = panel_fill, alpha = 0.9
  ) +
  geom_line(linewidth = 2.3, lineend = "round", linejoin = "round") +
  geom_hline(yintercept = 0, linewidth = 1.1, color = axis_blue) +
  scale_colour_manual(
    values = c(
      "U.S. Effective Tariff" = bc_line_palette[["blue"]],
      "Canadian Counter-Tariff" = bc_line_palette[["orange"]]
    )
  ) +
  scale_x_date(
    limits = c(as.Date("2020-01-01"), as.Date("2026-06-01")),
    breaks = seq(as.Date("2020-01-01"), as.Date("2026-01-01"), by = "6 months"),
    labels = quarter_label,
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    limits = c(0, 4.3),
    breaks = seq(0, 4, by = 1),
    labels = function(x) paste0(x, "%"),
    expand = c(0, 0)
  ) +
  labs(
    title = "Effective Bilateral Tariff Rates",
    subtitle = "Quarterly collected duties as % of customs value",
    x = NULL,
    y = "Effective rate (%)",
    colour = NULL
  ) +
  bc_theme(base_size = 20, base_family = "sans") +
  theme(
    plot.title = element_text(
      size = 34, face = "bold", color = text_blue,
      hjust = 0, margin = margin(b = 8)
    ),
    plot.subtitle = element_text(
      size = 22, color = muted, hjust = 0, margin = margin(b = 18)
    ),
    axis.title.y = element_text(
      size = 22, face = "bold", color = text_blue,
      margin = margin(r = 12)
    ),
    axis.text = element_text(size = 17, color = text_blue, face = "bold"),
    axis.line.x = element_line(color = axis_blue, linewidth = 1.2),
    axis.line.y = element_line(color = axis_blue, linewidth = 1.2),
    axis.ticks = element_line(color = axis_blue, linewidth = 1.1),
    axis.ticks.length = unit(6, "pt"),
    panel.grid.major.x = element_line(color = "#cfd8e3", linewidth = 0.7),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_line(color = "#dfe7ee", linewidth = 0.8),
    panel.background = element_rect(fill = "#f3f6f9", colour = NA, linewidth = 0),
    plot.background = element_rect(fill = "white", colour = NA, linewidth = 0),
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.justification = "center",
    legend.box = "horizontal",
    legend.margin = margin(t = 10, b = 2),
    legend.key.width = unit(28, "pt"),
    legend.key.height = unit(14, "pt"),
    legend.text = element_text(size = 20, face = "bold", color = text_blue),
    plot.margin = margin(t = 16, r = 18, b = 14, l = 16)
  ) +
  guides(colour = guide_legend(override.aes = list(linewidth = 2.8)))

# Add a blue outline around the whole chart area to echo the deck styling.
# This is applied on the saved file, not on the graphics window.

out_dir <- file.path(repo_root, "plots", "Presentation Plots")
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

out_file <- file.path(out_dir, "effective_bilateral_tariff_presentation.png")

ggsave(
  out_file,
  plot = p,
  width = 12.16,
  height = 7.4,
  dpi = 300,
  bg = "white"
)

message("Saved: ", out_file)
print(p)
