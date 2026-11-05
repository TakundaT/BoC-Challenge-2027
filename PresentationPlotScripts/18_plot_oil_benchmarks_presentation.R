# ==============================================================================
# 18_plot_oil_benchmarks_presentation.R
# Presentation-style plot of Brent and WTI crude oil benchmarks.
# Follows the same deck styling as the tariff chart and keeps axis labels readable.
# ==============================================================================

source("PresentationPlotScripts/consistent_plot_style.R")

suppressPackageStartupMessages({
  library(dplyr)
  library(ggplot2)
  library(zoo)
})

# 1. Read monthly Brent and WTI benchmark data from FRED -----------------------
read_fred_monthly <- function(series_id) {
  url <- paste0("https://fred.stlouisfed.org/graph/fredgraph.csv?id=", series_id)
  read.csv(url, stringsAsFactors = FALSE) %>%
    rename(date = observation_date, value = !!series_id) %>%
    transmute(
      date = as.Date(date),
      value = as.numeric(value)
    ) %>%
    filter(!is.na(date), !is.na(value))
}

brent <- read_fred_monthly("MCOILBRENTEU") %>%
  mutate(series = "Brent Crude")

wti <- read_fred_monthly("MCOILWTICO") %>%
  mutate(series = "WTI Crude")

# 2. Quarterly averages for a cleaner slide timeline ---------------------------
plot_df <- bind_rows(brent, wti) %>%
  mutate(quarter = as.yearqtr(date)) %>%
  group_by(series, quarter) %>%
  summarise(value = mean(value, na.rm = TRUE), .groups = "drop") %>%
  mutate(date = as.Date(as.yearqtr(quarter))) %>%
  filter(date >= as.Date("2020-01-01"), date <= as.Date("2026-06-01")) %>%
  mutate(series = factor(series, levels = c("Brent Crude", "WTI Crude")))

# 3. Theme and palette --------------------------------------------------------
frame_blue <- "#0a5ea8"
axis_blue <- "#1a2e46"
text_blue <- "#1f2f43"
muted <- "#6b7d8f"
panel_fill <- "#edf3f7"

quarter_label <- function(x) {
  q <- ((as.integer(format(x, "%m")) - 1) %/% 3) + 1
  yr <- format(x, "%y")
  paste0("Q", q, " '", yr)
}

# 4. Plot --------------------------------------------------------------------
p <- ggplot(plot_df, aes(x = date, y = value, colour = series)) +
  annotate(
    "rect",
    xmin = as.Date("2022-02-01"), xmax = as.Date("2022-12-01"),
    ymin = 0, ymax = 140,
    fill = panel_fill, alpha = 0.85
  ) +
  annotate(
    "rect",
    xmin = as.Date("2025-01-01"), xmax = as.Date("2025-12-01"),
    ymin = 0, ymax = 140,
    fill = panel_fill, alpha = 0.85
  ) +
  geom_line(linewidth = 2.2, lineend = "round", linejoin = "round") +
  geom_hline(yintercept = 0, linewidth = 1.1, color = axis_blue) +
  scale_colour_manual(
    values = c(
      "Brent Crude" = bc_line_palette[["blue"]],
      "WTI Crude" = bc_line_palette[["orange"]]
    )
  ) +
  scale_x_date(
    limits = c(as.Date("2019-12-01"), as.Date("2026-06-01")),
    breaks = seq(as.Date("2020-01-01"), as.Date("2026-01-01"), by = "6 months"),
    labels = quarter_label,
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    limits = c(0, 140),
    breaks = seq(0, 120, by = 20),
    labels = function(x) paste0("$", x),
    expand = c(0, 0)
  ) +
  labs(
    title = "Global Crude Oil Benchmarks",
    subtitle = "Quarterly average spot prices (USD per barrel)",
    x = NULL,
    y = "USD per barrel (USD/bbl)",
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
  guides(colour = guide_legend(override.aes = list(linewidth = 2.8))) +
  geom_text(
    data = tibble(
      x = as.Date(c("2022-06-01", "2025-06-01")),
      y = c(125, 125),
      label = c("Russia-Ukraine\nWar", "Middle East\nConflict")
    ),
    aes(x = x, y = y, label = label),
    inherit.aes = FALSE,
    colour = text_blue,
    size = 6,
    fontface = "bold",
    family = "sans",
    lineheight = 0.9,
    hjust = 0.5,
    vjust = 0.5
  ) +
  coord_cartesian(ylim = c(0, 140), clip = "off")

# 5. Save --------------------------------------------------------------------
out_dir <- file.path(getwd(), "plots", "Presentation Plots")
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

out_file <- file.path(out_dir, "global_crude_oil_benchmarks_presentation.png")

ggsave(out_file, p, width = 12.16, height = 7.4, dpi = 300, bg = "white")

message("Saved: ", out_file)
print(p)
