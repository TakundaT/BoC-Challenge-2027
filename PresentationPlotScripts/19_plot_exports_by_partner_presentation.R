# ==============================================================================
# 19_plot_exports_by_partner_presentation.R
# Presentation-style Canadian real merchandise exports by trading partner.
# Reuses the same deck styling as the earlier tariff and oil plots, with readable
# axis labels and large slide-friendly typography.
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

# 1. Helper functions ----------------------------------------------------------
to_quarter <- function(ref_date) {
  as.yearqtr(as.yearmon(substr(ref_date, 1, 7), "%Y-%m"))
}

quarter_label <- function(x) {
  q <- ((as.integer(format(x, "%m")) - 1) %/% 3) + 1
  yr <- format(x, "%y")
  paste0("Q", q, " '", yr)
}

# 2. Pull Canadian export data from StatCan ------------------------------------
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

# Identify the total/all-countries series to build non-US exports.
partner_labels <- unique(exports_by_partner$partner)
all_label <- partner_labels[grepl("all countries|total|world", partner_labels, ignore.case = TRUE)][1]

us_exports <- exports_by_partner %>%
  filter(partner == "United States") %>%
  rename(us_nominal = nominal)

if (!is.na(all_label) && all_label != "United States") {
  all_exports <- exports_by_partner %>%
    filter(partner == all_label) %>%
    rename(total_nominal = nominal)

  non_us_exports <- us_exports %>%
    inner_join(all_exports, by = "quarter") %>%
    transmute(
      quarter,
      non_us_nominal = total_nominal - us_nominal
    )
} else {
  non_us_exports <- exports_by_partner %>%
    filter(partner != "United States") %>%
    group_by(quarter) %>%
    summarise(non_us_nominal = sum(nominal, na.rm = TRUE), .groups = "drop")
}

# 3. Deflate nominal exports to real terms --------------------------------------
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
    series = "United States",
    value = us_nominal / (export_price_index / 100) / 1000
  )

non_us_real <- non_us_exports %>%
  left_join(export_deflator, by = "quarter") %>%
  transmute(
    quarter,
    series = "Non-U.S. Markets",
    value = non_us_nominal / (export_price_index / 100) / 1000
  )

plot_df <- bind_rows(us_real, non_us_real) %>%
  mutate(series = factor(series, levels = c("United States", "Non-U.S. Markets")))

# 4. Plot styling --------------------------------------------------------------
frame_blue <- "#0a5ea8"
axis_blue <- "#1a2e46"
text_blue <- "#1f2f43"
muted <- "#6b7d8f"
panel_fill <- "#edf3f7"

p <- ggplot(plot_df, aes(x = as.Date(as.yearqtr(quarter)), y = value, fill = series)) +
  geom_col(position = position_dodge(width = 90), width = 60, colour = "transparent") +
  scale_fill_manual(
    values = c(
      "United States" = bc_palette[["blue"]],
      "Non-U.S. Markets" = bc_palette[["orange"]]
    )
  ) +
  scale_x_date(
    limits = c(as.Date("2019-12-01"), as.Date("2026-06-01")),
    breaks = seq(as.Date("2020-01-01"), as.Date("2026-01-01"), by = "6 months"),
    labels = quarter_label,
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    limits = c(0, 130),
    breaks = seq(0, 120, by = 20),
    labels = function(x) paste0("$", x, "B"),
    expand = c(0, 0)
  ) +
  labs(
    title = "Canadian Real Merchandise Exports",
    subtitle = "Quarterly real exports by trading partner (Billions of chained 2017 CAD)",
    x = NULL,
    y = "Billions of 2017 CAD",
    fill = NULL
  ) +
  bc_theme(base_size = 20, base_family = "sans") +
  theme(
    plot.title = element_text(
      size = 30, face = "bold", color = text_blue,
      hjust = 0, margin = margin(b = 6)
    ),
    plot.subtitle = element_text(
      size = 20, color = muted, hjust = 0, margin = margin(b = 18)
    ),
    axis.title.y = element_text(
      size = 20, face = "bold", color = text_blue,
      margin = margin(r = 12)
    ),
    axis.text = element_text(size = 15, color = text_blue, face = "bold"),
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
  guides(fill = guide_legend(override.aes = list(width = 0.8)))

# 5. Save --------------------------------------------------------------------
out_dir <- file.path(getwd(), "plots", "Presentation Plots")
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
out_file <- file.path(out_dir, "canadian_real_merchandise_exports_presentation.png")

ggsave(out_file, p, width = 12.16, height = 7.4, dpi = 300, bg = "white")

message("Saved: ", out_file)
print(p)
