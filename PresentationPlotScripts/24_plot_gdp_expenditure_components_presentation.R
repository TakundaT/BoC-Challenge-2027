# ==============================================================================
# 24_plot_gdp_expenditure_components_presentation.R
# Presentation-style GDP expenditure components chart using repo data.
# Matches the deck style convention in PresentationPlotScripts/consistent_plot_style.R.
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

quarter_label <- function(x) {
  q <- ((as.integer(format(x, "%m")) - 1) %/% 3) + 1
  yr <- format(x, "%y")
  paste0("Q", q, " '", yr)
}

fill_lookup <- c(
  `C` = bc_palette[["blue"]],
  `I` = bc_palette[["orange"]],
  `G` = bc_palette[["navy"]],
  `X` = "#A6B0B9",
  `M` = "#0D1A2A",
  `GDP` = "#8B1E3F"
)

gdp_raw <- get_cansim("36-10-0104-01") %>%
  clean_names() %>%
  filter(
    estimates %in% c(
      "Household final consumption expenditure",
      "Non-residential structures, machinery and equipment",
      "General governments final consumption expenditure",
      "Exports of goods",
      "Imports of goods",
      "Gross domestic product at market prices"
    ),
    seasonal_adjustment == "Seasonally adjusted at annual rates",
    prices == "Chained (2017) dollars"
  ) %>%
  mutate(
    date = as.Date(paste0(ref_date, "-01")),
    quarter = as.yearqtr(date),
    series = case_when(
      estimates == "Household final consumption expenditure" ~ "C",
      estimates == "Non-residential structures, machinery and equipment" ~ "I",
      estimates == "General governments final consumption expenditure" ~ "G",
      estimates == "Exports of goods" ~ "X",
      estimates == "Imports of goods" ~ "M",
      estimates == "Gross domestic product at market prices" ~ "GDP",
      TRUE ~ NA_character_
    ),
    value = as.numeric(value)
  ) %>%
  group_by(quarter, series) %>%
  summarise(value = mean(value, na.rm = TRUE), .groups = "drop") %>%
  filter(!is.na(series), quarter >= as.yearqtr("2022 Q1"), quarter <= as.yearqtr("2026 Q1")) %>%
  arrange(quarter, series)

wide_gdp <- gdp_raw %>%
  tidyr::pivot_wider(names_from = series, values_from = value)

contrib_df <- wide_gdp %>%
  mutate(
    gdp_value = GDP,
    C = (C - dplyr::lag(C)) / dplyr::lag(gdp_value) * 100,
    I = (I - dplyr::lag(I)) / dplyr::lag(gdp_value) * 100,
    G = (G - dplyr::lag(G)) / dplyr::lag(gdp_value) * 100,
    X = (X - dplyr::lag(X)) / dplyr::lag(gdp_value) * 100,
    M = -((M - dplyr::lag(M)) / dplyr::lag(gdp_value) * 100),
    GDP = (gdp_value - dplyr::lag(gdp_value)) / dplyr::lag(gdp_value) * 100,
    date = as.Date(quarter)
  ) %>%
  filter(!is.na(C) | !is.na(I) | !is.na(G) | !is.na(X) | !is.na(M) | !is.na(GDP))

bars_df <- contrib_df %>%
  tidyr::pivot_longer(cols = c("C", "I", "G", "X", "M"), names_to = "label", values_to = "growth") %>%
  mutate(label = factor(label, levels = c("C", "I", "G", "X", "M")))

gdp_line <- contrib_df %>%
  transmute(date, value = GDP)

p <- ggplot(bars_df, aes(x = date, y = growth, fill = label)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.62, colour = "transparent") +
  geom_line(
    data = gdp_line,
    aes(x = date, y = value),
    colour = "#8B1E3F",
    linewidth = 2.1,
    inherit.aes = FALSE
  ) +
  scale_fill_manual(values = fill_lookup) +
  scale_x_date(
    limits = c(as.Date("2021-12-01"), as.Date("2026-04-01")),
    breaks = seq(as.Date("2022-01-01"), as.Date("2026-01-01"), by = "6 months"),
    labels = quarter_label,
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    limits = c(-3, 3.2),
    breaks = seq(-3, 3, by = 1),
    labels = function(x) paste0(x),
    expand = c(0, 0)
  ) +
  labs(
    title = "Real GDP Growth Expenditure Components",
    subtitle = "Quarterly percentage change",
    x = NULL,
    y = "Growth, % contribution",
    fill = NULL
  ) +
  bc_theme(base_size = 20) +
  theme(
    plot.title = element_text(size = 34, face = "bold", color = "#1f2f43", hjust = 0, margin = margin(b = 8)),
    plot.subtitle = element_text(size = 22, color = "#5f6f7d", hjust = 0, margin = margin(b = 18)),
    axis.title.x = element_blank(),
    axis.title.y = element_text(size = 22, face = "bold", color = "#1f2f43", margin = margin(r = 14)),
    axis.text = element_text(size = 18, color = "#1f2f43", face = "bold"),
    axis.line.x = element_line(color = "#1f2f43", linewidth = 1.4),
    axis.line.y = element_line(color = "#1f2f43", linewidth = 1.4),
    axis.ticks = element_line(color = "#1f2f43", linewidth = 1.2),
    axis.ticks.length = unit(6, "pt"),
    panel.grid.major.x = element_line(color = "#cfd8e3", linewidth = 0.8),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_line(color = "#dfe7ee", linewidth = 0.8),
    panel.background = element_rect(fill = "#edf3f7", colour = NA, linewidth = 0),
    plot.background = element_rect(fill = "white", colour = NA, linewidth = 0),
    panel.border = element_rect(color = "#7a1425", linewidth = 2.2, fill = NA),
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.justification = "center",
    legend.box = "horizontal",
    legend.margin = margin(t = 8, b = 4),
    legend.key.width = unit(30, "pt"),
    legend.key.height = unit(18, "pt"),
    legend.text = element_text(size = 17, face = "bold", color = "#1f2f43"),
    plot.margin = margin(t = 18, r = 18, b = 16, l = 16),
    strip.text = element_blank()
  ) +
  guides(fill = guide_legend(nrow = 1, override.aes = list(width = 0.8)))

out_dir <- file.path(getwd(), "plots", "Presentation Plots")
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
out_file <- file.path(out_dir, "real_gdp_growth_expenditure_components_presentation.png")

ggsave(out_file, p, width = 12.16, height = 7.4, dpi = 300, bg = "white")

message("Saved: ", out_file)
print(p)
