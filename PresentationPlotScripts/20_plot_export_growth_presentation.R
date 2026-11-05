# ==============================================================================
# 20_plot_export_growth_presentation.R
# Presentation-style Canadian export growth comparison for US vs non-US markets.
# Uses repo data and the same deck styling as the earlier slide graphics.
# ==============================================================================

source("PresentationPlotScripts/consistent_plot_style.R")

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(cansim)
  library(janitor)
  library(zoo)
})

# 1. Helpers ------------------------------------------------------------------
to_quarter <- function(ref_date) {
  as.yearqtr(as.yearmon(substr(ref_date, 1, 7), "%Y-%m"))
}

quarter_label <- function(x) {
  q <- ((as.integer(format(x, "%m")) - 1) %/% 3) + 1
  yr <- format(x, "%y")
  paste0("Q", q, " '", yr)
}

# 2. Get export and deflator data ----------------------------------------------
trade_raw <- get_cansim("12-10-0127-01") %>%
  clean_names()

exports_by_partner <- trade_raw %>%
  filter(
    basis == "Balance of payments",
    seasonal_adjustment == "Seasonally adjusted",
    trade == "Export"
  ) %>%
  transmute(
    quarter = to_quarter(ref_date),
    partner = as.character(principal_trading_partners),
    nominal = as.numeric(value)
  ) %>%
  filter(quarter >= as.yearqtr("2020 Q1"), quarter <= as.yearqtr("2026 Q2"))

us_exports <- exports_by_partner %>%
  filter(partner == "United States") %>%
  rename(us_nominal = nominal)

all_label <- unique(exports_by_partner$partner)[
  grepl("all countries|total|world", unique(exports_by_partner$partner), ignore.case = TRUE)
][1]

non_us_nominal <- us_exports %>%
  inner_join(
    exports_by_partner %>%
      filter(partner == all_label) %>%
      rename(total_nominal = nominal),
    by = "quarter"
  ) %>%
  transmute(
    quarter,
    non_us_nominal = total_nominal - us_nominal
  )

gdp_raw <- get_cansim("36-10-0104-01") %>%
  clean_names()

export_deflator <- gdp_raw %>%
  filter(
    estimates == "Exports of goods",
    seasonal_adjustment == "Seasonally adjusted at annual rates",
    prices %in% c("Current prices", "Chained (2017) dollars")
  ) %>%
  transmute(
    quarter = to_quarter(ref_date),
    prices,
    value
  ) %>%
  pivot_wider(names_from = prices, values_from = value) %>%
  transmute(
    quarter,
    export_price_index = 100 * `Current prices` / `Chained (2017) dollars`
  ) %>%
  filter(quarter >= as.yearqtr("2020 Q1"), quarter <= as.yearqtr("2026 Q2"))

us_real <- us_exports %>%
  left_join(export_deflator, by = "quarter") %>%
  transmute(
    quarter,
    value = us_nominal / (export_price_index / 100) / 1000
  )

non_us_real <- non_us_nominal %>%
  left_join(export_deflator, by = "quarter") %>%
  transmute(
    quarter,
    value = non_us_nominal / (export_price_index / 100) / 1000
  )

# 3. Compute quarterly log growth ----------------------------------------------
plot_df <- us_real %>%
  rename(us_value = value) %>%
  left_join(non_us_real %>% rename(non_us_value = value), by = "quarter") %>%
  transmute(
    quarter,
    `Exports to US` = log(us_value) - lag(log(us_value)),
    `Exports to Non-US` = log(non_us_value) - lag(log(non_us_value))
  ) %>%
  pivot_longer(-quarter, names_to = "series", values_to = "growth") %>%
  mutate(series = factor(series, levels = c("Exports to Non-US", "Exports to US")))

# 4. Plot styling --------------------------------------------------------------
maroon <- "#7a1425"
amber <- "#d77d1b"
frame_blue <- "#0a5ea8"
axis_blue <- "#1a2e46"
text_blue <- "#1f2f43"
muted <- "#6b7d8f"
panel_fill <- "#edf3f7"

# keep the labels outside the plotting region but within the frame
p <- ggplot(plot_df, aes(x = as.Date(as.yearqtr(quarter)), y = growth, colour = series, group = series)) +
  annotate(
    "rect",
    xmin = as.Date("2020-01-01"), xmax = as.Date("2020-09-01"),
    ymin = -0.35, ymax = 0.35,
    fill = panel_fill, alpha = 0.85
  ) +
  annotate(
    "rect",
    xmin = as.Date("2025-01-01"), xmax = as.Date("2026-06-01"),
    ymin = -0.35, ymax = 0.35,
    fill = panel_fill, alpha = 0.85
  ) +
  geom_hline(yintercept = 0, colour = axis_blue, linewidth = 1.1) +
  geom_line(linewidth = 2.0, lineend = "round", linejoin = "round") +
  scale_colour_manual(
    values = c(
      "Exports to Non-US" = bc_line_palette[["blue"]],
      "Exports to US" = bc_line_palette[["orange"]]
    )
  ) +
  scale_x_date(
    limits = c(as.Date("2019-12-01"), as.Date("2026-06-01")),
    breaks = seq(as.Date("2020-01-01"), as.Date("2026-01-01"), by = "6 months"),
    labels = quarter_label,
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    limits = c(-0.32, 0.32),
    breaks = seq(-0.2, 0.2, by = 0.1),
    expand = c(0, 0)
  ) +
  labs(
    title = "Real Export Growth: US vs. Non-US Markets",
    subtitle = "Quarterly log difference",
    x = NULL,
    y = "Quarterly log change",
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
  annotate(
    "text",
    x = as.Date("2020-05-01"),
    y = 0.28,
    label = "COVID-19\nLockdowns",
    colour = text_blue,
    size = 6,
    fontface = "bold",
    family = "sans",
    lineheight = 0.9,
    hjust = 0.5,
    vjust = 0,
    angle = 0
  ) +
  annotate(
    "text",
    x = as.Date("2025-03-15"),
    y = 0.28,
    label = "US Tariffs\nEnacted",
    colour = text_blue,
    size = 6,
    fontface = "bold",
    family = "sans",
    lineheight = 0.9,
    hjust = 0.5,
    vjust = 0,
    angle = 0
  ) +
  coord_cartesian(ylim = c(-0.32, 0.38), clip = "off")

# 5. Save --------------------------------------------------------------------
out_dir <- file.path(getwd(), "plots", "Presentation Plots")
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
out_file <- file.path(out_dir, "real_export_growth_presentation.png")

ggsave(out_file, p, width = 12.16, height = 7.4, dpi = 300, bg = "white")

message("Saved: ", out_file)
print(p)
