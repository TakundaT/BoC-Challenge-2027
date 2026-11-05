# ==============================================================================
# 21_plot_real_merchandise_imports_presentation.R
# Recreates the deck graphic: Real Merchandise Imports: U.S. vs. Rest of World
# ==============================================================================

source("PresentationPlotScripts/consistent_plot_style.R")

suppressPackageStartupMessages({
  library(cansim)
  library(dplyr)
  library(tidyr)
  library(janitor)
  library(ggplot2)
  library(zoo)
})

to_quarter <- function(ref_date) {
  as.yearqtr(as.yearmon(substr(ref_date, 1, 7), "%Y-%m"))
}

quarter_label <- function(x) {
  q <- ((as.integer(format(x, "%m")) - 1) %/% 3) + 1
  yr <- format(x, "%y")
  paste0("Q", q, " '", yr)
}

trade_raw <- get_cansim("12-10-0127-01") %>%
  clean_names()

imports_by_partner <- trade_raw %>%
  filter(
    basis == "Balance of payments",
    seasonal_adjustment == "Seasonally adjusted",
    trade == "Import"
  ) %>%
  transmute(
    quarter = to_quarter(ref_date),
    partner = as.character(principal_trading_partners),
    nominal = as.numeric(value)
  ) %>%
  filter(quarter >= as.yearqtr("2020 Q1"), quarter <= as.yearqtr("2026 Q2"))

us_imports <- imports_by_partner %>%
  filter(partner == "United States") %>%
  rename(us_nominal = nominal)

all_label <- unique(imports_by_partner$partner)[
  grepl("all countries|total|world", unique(imports_by_partner$partner), ignore.case = TRUE)
][1]

rest_of_world <- us_imports %>%
  inner_join(
    imports_by_partner %>%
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

import_deflator <- gdp_raw %>%
  filter(
    estimates == "Imports of goods",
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
    import_price_index = 100 * `Current prices` / `Chained (2017) dollars`
  ) %>%
  filter(quarter >= as.yearqtr("2020 Q1"), quarter <= as.yearqtr("2026 Q2"))

us_real <- us_imports %>%
  left_join(import_deflator, by = "quarter") %>%
  transmute(
    quarter,
    series = "United States",
    value = us_nominal / (import_price_index / 100) / 1000
  )

rest_real <- rest_of_world %>%
  left_join(import_deflator, by = "quarter") %>%
  transmute(
    quarter,
    series = "Rest of World",
    value = non_us_nominal / (import_price_index / 100) / 1000
  )

plot_df <- bind_rows(us_real, rest_real) %>%
  mutate(series = factor(series, levels = c("United States", "Rest of World")))

p <- ggplot(plot_df, aes(x = as.Date(as.yearqtr(quarter)), y = value, fill = series)) +
  geom_col(position = position_dodge(width = 90), width = 60, colour = "transparent", alpha = 0.9) +
  scale_fill_manual(
    values = c(
      "United States" = bc_palette[["blue"]],
      "Rest of World" = bc_palette[["orange"]]
    ),
    breaks = c("United States", "Rest of World")
  ) +
  scale_x_date(
    limits = c(as.Date("2019-12-01"), as.Date("2026-06-01")),
    breaks = seq(as.Date("2020-01-01"), as.Date("2026-01-01"), by = "6 months"),
    labels = quarter_label,
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, by = 20),
    labels = function(x) paste0("$", x, "B"),
    expand = c(0, 0)
  ) +
  labs(
    title = "Real Merchandise Imports: U.S. vs. Rest of World",
    subtitle = "Quarterly real goods imports (Billions of chained 2017 CAD)",
    x = NULL,
    y = "Billions of 2017 CAD",
    fill = NULL
  ) +
  bc_theme(base_size = 18) +
  theme(
    plot.title = element_text(size = 30, face = "bold", color = bc_palette[["navy"]], hjust = 0, margin = margin(b = 10)),
    plot.subtitle = element_text(size = 20, color = "#4B5D70", hjust = 0, margin = margin(b = 18)),
    axis.title.y = element_text(size = 21, face = "bold", color = bc_palette[["navy"]], angle = 90, margin = margin(r = 12)),
    axis.text = element_text(size = 15, color = bc_palette[["navy"]], face = "bold"),
    axis.line = element_line(color = bc_palette[["navy"]], linewidth = 1.1),
    axis.ticks = element_line(color = bc_palette[["navy"]], linewidth = 1.0),
    panel.grid.major.x = element_line(color = "#C8D3DF", linewidth = 0.8),
    panel.grid.major.y = element_line(color = "#D9E1EA", linewidth = 0.8),
    panel.grid.minor = element_blank(),
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.justification = "center",
    legend.box = "horizontal",
    legend.margin = margin(t = 10, b = 6),
    legend.text = element_text(size = 18, face = "bold", color = bc_palette[["navy"]]),
    plot.margin = margin(t = 16, r = 18, b = 14, l = 16),
    plot.caption = element_text(size = 12, hjust = 0, color = "#4B5D70")
  ) +
  guides(fill = guide_legend(override.aes = list(width = 0.8)))

out_dir <- file.path("plots", "Presentation Plots")
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

out_file <- file.path(out_dir, "real_merchandise_imports_presentation.png")

ggsave(out_file, p, width = 12.35, height = 7.2, dpi = 300, bg = "white")
message("Saved: ", out_file)
print(p)
