# ==============================================================================
# 23_plot_output_gap_forecast_presentation.R
# Presentation-style output gap forecast by tariff scenario.
# Uses the repo's forecast data from forecasts/projection_2029.csv and the shared
# styling convention in PresentationPlotScripts/consistent_plot_style.R.
# ==============================================================================

source("PresentationPlotScripts/consistent_plot_style.R")

suppressPackageStartupMessages({
  library(dplyr)
  library(ggplot2)
  library(jsonlite)
  library(readr)
  library(tidyr)
  library(zoo)
})

proj <- read_csv("forecasts/projection_2029.csv", show_col_types = FALSE)

mpr_gap <- fromJSON("https://www.bankofcanada.ca/valet/observations/INDINF_OUTGAPMPR_Q/json", flatten = TRUE)$observations %>%
  as_tibble() %>%
  transmute(
    quarter = as.yearqtr(as.Date(d)),
    gap = as.numeric(INDINF_OUTGAPMPR_Q.v)
  ) %>%
  filter(quarter >= as.yearqtr("2023 Q1"), quarter <= as.yearqtr("2026 Q2")) %>%
  arrange(quarter) %>%
  mutate(quarter_date = as.Date(quarter))

historical_anchor <- tibble(
  scenario_label = factor(c("Lower Tariff", "Same (Baseline)", "Higher Tariff"),
                          levels = c("Lower Tariff", "Same (Baseline)", "Higher Tariff")),
  quarter_date = as.Date(max(mpr_gap$quarter_date)),
  gap = as.numeric(max(mpr_gap$gap))
)

scenario_lookup <- c(
  lower = "Lower Tariff",
  same = "Same (Baseline)",
  higher = "Higher Tariff"
)

default_colours <- c(
  "Lower Tariff" = bc_line_palette[["blue"]],
  "Same (Baseline)" = bc_line_palette[["maroon"]],
  "Higher Tariff" = bc_line_palette[["orange"]]
)

plot_df <- proj %>%
  filter(!is.na(gap)) %>%
  mutate(
    scenario_label = recode(scenario, !!!scenario_lookup),
    scenario_label = factor(scenario_label, levels = c("Lower Tariff", "Same (Baseline)", "Higher Tariff")),
    quarter_date = as.Date(as.yearqtr(quarter))
  ) %>%
  filter(quarter_date >= as.Date("2024-01-01"), quarter_date <= as.Date("2027-06-01")) %>%
  bind_rows(historical_anchor) %>%
  arrange(scenario_label, quarter_date)

forecast_start <- as.Date("2026-07-01")
forecast_end <- as.Date("2027-06-01")

p <- ggplot(plot_df, aes(x = quarter_date, y = gap, colour = scenario_label, group = scenario_label)) +
  annotate(
    "rect",
    xmin = forecast_start,
    xmax = forecast_end,
    ymin = -2.10,
    ymax = 0.60,
    fill = "#F3F5F7",
    alpha = 0.9,
    colour = NA
  ) +
  geom_hline(yintercept = 0, colour = "#3A4754", linewidth = 1.1, linetype = "dashed") +
  geom_line(linewidth = 2.4, lineend = "round", linejoin = "round") +
  scale_colour_manual(values = default_colours) +
  scale_x_date(
    limits = c(as.Date("2023-12-01"), as.Date("2027-06-30")),
    breaks = seq(as.Date("2024-01-01"), as.Date("2027-01-01"), by = "6 months"),
    labels = function(x) {
      q <- ((as.integer(format(x, "%m")) - 1) %/% 3) + 1
      yr <- format(x, "%y")
      paste0("Q", q, " '", yr)
    },
    expand = c(0, 0)
  ) +
  geom_vline(xintercept = as.Date("2026-07-01"), colour = bc_palette[["navy"]], linewidth = 1.2, linetype = "solid") +
  scale_y_continuous(
    limits = c(-1.8, 0.6),
    breaks = seq(-1.5, 0.5, by = 0.5),
    labels = function(x) paste0(x, "%"),
    expand = c(0, 0)
  ) +
  labs(
    title = "Output Gap Forecast",
    subtitle = "Percentage of potential GDP · Bank of Canada estimate to 2026 Q2, Equation 5 forecast after",
    x = NULL,
    y = "Output Gap (%)",
    colour = NULL
  ) +
  bc_theme(base_size = 18) +
  theme(
    plot.title = element_text(size = 30, face = "bold", color = bc_palette[["navy"]], hjust = 0, margin = margin(b = 8)),
    plot.subtitle = element_text(size = 18, color = "#4B5D70", hjust = 0, margin = margin(b = 14)),
    axis.title.x = element_text(size = 18, face = "bold", color = bc_palette[["navy"]]),
    axis.title.y = element_text(size = 18, face = "bold", color = bc_palette[["navy"]], angle = 90, margin = margin(r = 12)),
    axis.text = element_text(size = 13, color = bc_palette[["navy"]], face = "bold"),
    axis.line.x = element_line(color = bc_palette[["navy"]], linewidth = 1.2),
    axis.line.y = element_line(color = bc_palette[["navy"]], linewidth = 1.2),
    axis.ticks = element_line(color = bc_palette[["navy"]], linewidth = 1),
    panel.grid.major.x = element_line(color = "#DCE3EB", linewidth = 0.8),
    panel.grid.major.y = element_line(color = "#E7EBF0", linewidth = 0.8),
    panel.grid.minor = element_blank(),
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.justification = "center",
    legend.box = "horizontal",
    legend.key.width = unit(28, "pt"),
    legend.key.height = unit(16, "pt"),
    legend.margin = margin(t = 10, b = 4),
    legend.text = element_text(size = 16, face = "bold", color = bc_palette[["navy"]]),
    plot.margin = margin(t = 18, r = 18, b = 12, l = 18)
  ) +
  guides(colour = guide_legend(override.aes = list(linewidth = 2.5)))

out_dir <- file.path("plots", "Presentation Plots")
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

out_file <- file.path(out_dir, "output_gap_forecast_presentation.png")

ggsave(out_file, p, width = 12.83, height = 7.8, dpi = 300, bg = "white")
message("Saved: ", out_file)
print(p)
