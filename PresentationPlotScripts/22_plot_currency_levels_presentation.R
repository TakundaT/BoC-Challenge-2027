# ==============================================================================
# 22_plot_currency_levels_presentation.R
# Recreates the deck graphic: Currency Levels in Canadian Dollars
# ==============================================================================

source("PresentationPlotScripts/consistent_plot_style.R")

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(zoo)
})

quarter_label <- function(x) {
  q <- ((as.integer(format(x, "%m")) - 1) %/% 3) + 1
  yr <- format(x, "%y")
  paste0("Q", q, " '", yr)
}

read_fred_monthly <- function(series_id) {
  url <- paste0("https://fred.stlouisfed.org/graph/fredgraph.csv?id=", series_id)
  df <- read.csv(url, stringsAsFactors = FALSE)
  names(df)[names(df) == "DATE"] <- "date"
  names(df)[names(df) == "observation_date"] <- "date"
  if (ncol(df) > 1) {
    names(df)[2] <- "value"
  }
  df <- df[, c("date", "value")]
  df$date <- as.Date(df$date)
  df$value <- suppressWarnings(as.numeric(df$value))
  df <- df[!is.na(df$date) & !is.na(df$value), , drop = FALSE]
  df
}

# Fetch from FRED: monthly average spot rates
# DEXCAUS = CAD per USD, DEXUSEU = USD per EUR, DEXUSUK = USD per GBP
# Convert to CAD per foreign currency: CAD/FX = USD/CAD * USD per FX
usd <- read_fred_monthly("DEXCAUS") %>% rename(usd_cad = value)
eur <- read_fred_monthly("DEXUSEU") %>% rename(eur_usd = value)
gbp <- read_fred_monthly("DEXUSUK") %>% rename(gbp_usd = value)

fx <- usd %>%
  full_join(eur, by = "date") %>%
  full_join(gbp, by = "date") %>%
  mutate(quarter = as.yearqtr(date)) %>%
  group_by(quarter) %>%
  summarise(
    usd_cad = mean(usd_cad, na.rm = TRUE),
    eur_cad = mean(usd_cad * eur_usd, na.rm = TRUE),
    gbp_cad = mean(usd_cad * gbp_usd, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(quarter >= as.yearqtr("2020 Q1"), quarter <= as.yearqtr("2026 Q2")) %>%
  mutate(date = as.Date(quarter))

plot_df <- fx %>%
  select(date, gbp_cad, eur_cad, usd_cad) %>%
  pivot_longer(-date, names_to = "series", values_to = "value") %>%
  mutate(
    series = factor(series, levels = c("gbp_cad", "eur_cad", "usd_cad"),
                    labels = c("British Pound (GBP/CAD)", "Euro (EUR/CAD)", "U.S. Dollar (USD/CAD)"))
  )

p <- ggplot(plot_df, aes(x = date, y = value, colour = series)) +
  geom_line(linewidth = 2.6, lineend = "round", linejoin = "round") +
  scale_colour_manual(
    values = c(
      "British Pound (GBP/CAD)" = bc_line_palette[["maroon"]],
      "Euro (EUR/CAD)" = bc_line_palette[["orange"]],
      "U.S. Dollar (USD/CAD)" = bc_line_palette[["blue"]]
    ),
    breaks = c("British Pound (GBP/CAD)", "Euro (EUR/CAD)", "U.S. Dollar (USD/CAD)")
  ) +
  scale_x_date(
    limits = c(as.Date("2019-12-01"), as.Date("2026-06-01")),
    breaks = seq(as.Date("2020-01-01"), as.Date("2026-01-01"), by = "6 months"),
    labels = quarter_label,
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    limits = c(1.2, 1.9),
    breaks = seq(1.2, 1.9, by = 0.1),
    labels = function(x) paste0("$", sprintf("%.2f", x)),
    expand = c(0, 0)
  ) +
  labs(
    title = "Currency Levels in Canadian Dollars",
    subtitle = "Quarterly average spot exchange rate (CAD per unit of foreign currency)",
    x = NULL,
    y = "Canadian dollars (CAD)",
    colour = NULL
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
    legend.text = element_text(size = 19, face = "bold", color = bc_palette[["navy"]]),
    plot.margin = margin(t = 16, r = 18, b = 14, l = 16)
  ) +
  guides(colour = guide_legend(override.aes = list(linewidth = 2.8)))

out_dir <- file.path("plots", "Presentation Plots")
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

out_file <- file.path(out_dir, "currency_levels_in_canadian_dollars.png")

ggsave(out_file, p, width = 12.35, height = 7.2, dpi = 300, bg = "white")
message("Saved: ", out_file)
print(p)
