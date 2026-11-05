# ==============================================================================
# 25_plot_headline_vs_cpi_trim_presentation.R
# Presentation-style headline vs. CPI-trim inflation chart using repo data.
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

# --- Headline CPI ------------------------------------------------------------
headline_raw <- get_cansim("18-10-0004-01") %>%
  clean_names() %>%
  filter(
    geo == "Canada",
    grepl("All-items", products_and_product_groups, ignore.case = TRUE),
    !grepl("excluding energy|energy", products_and_product_groups, ignore.case = TRUE),
    !is.na(value)
  ) %>%
  transmute(
    date = as.Date(paste0(ref_date, "-01")),
    quarter = as.yearqtr(date),
    value = as.numeric(value)
  ) %>%
  arrange(quarter) %>%
  group_by(quarter) %>%
  summarise(value = mean(value, na.rm = TRUE), .groups = "drop") %>%
  mutate(
    headline = 100 * (value / dplyr::lag(value, 12) - 1)
  ) %>%
  filter(quarter >= as.yearqtr("2022 Q1"), quarter <= as.yearqtr("2026 Q1")) %>%
  select(quarter, headline)

# --- CPI-trim ----------------------------------------------------------------
cpi_trim_raw <- get_cansim("18-10-0256-01") %>%
  clean_names() %>%
  filter(
    geo == "Canada",
    grepl("trimmed mean approach, CPI-trim \\(year-over-year percent change\\)", alternative_measures, ignore.case = TRUE),
    !is.na(value)
  ) %>%
  transmute(
    date = as.Date(paste0(ref_date, "-01")),
    quarter = as.yearqtr(date),
    trim = as.numeric(value)
  ) %>%
  arrange(quarter) %>%
  filter(quarter >= as.yearqtr("2022 Q1"), quarter <= as.yearqtr("2026 Q1"))

plot_df <- headline_raw %>%
  left_join(cpi_trim_raw, by = "quarter") %>%
  pivot_longer(c(headline, trim), names_to = "series", values_to = "value") %>%
  mutate(
    series = factor(series, levels = c("headline", "trim")),
    label = recode(series, headline = "Headline", trim = "CPI-trim"),
    date = as.Date(quarter)
  ) %>%
  filter(!is.na(value))

p <- ggplot(plot_df, aes(x = date, y = value, colour = label, group = label)) +
  geom_hline(yintercept = 2, colour = "#3f4e5a", linewidth = 1.1, linetype = "dashed") +
  geom_line(linewidth = 2.2, lineend = "round", linejoin = "round") +
  scale_colour_manual(values = c(
    "Headline" = "#7a1425",
    "CPI-trim" = bc_palette[["orange"]]
  )) +
  scale_x_date(
    limits = c(as.Date("2021-12-01"), as.Date("2026-04-01")),
    breaks = seq(as.Date("2022-01-01"), as.Date("2026-01-01"), by = "6 months"),
    labels = quarter_label,
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    limits = c(0, 8.5),
    breaks = seq(0, 8, by = 2),
    labels = function(x) paste0(x, "%"),
    expand = c(0, 0)
  ) +
  labs(
    title = "Headline vs. CPI-trim",
    subtitle = "Quarterly year-over-year percentage change",
    x = NULL,
    y = "Year-over-Year %",
    colour = NULL
  ) +
  bc_theme(base_size = 20) +
  theme(
    plot.title = element_text(size = 34, face = "bold", color = "#1f2f43", hjust = 0, margin = margin(b = 8)),
    plot.subtitle = element_text(size = 22, color = "#5f6f7d", hjust = 0, margin = margin(b = 18)),
    axis.title.x = element_blank(),
    axis.title.y = element_text(size = 22, face = "bold", color = "#1f2f43", margin = margin(r = 12)),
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
    plot.margin = margin(t = 18, r = 18, b = 16, l = 16)
  ) +
  guides(colour = guide_legend(override.aes = list(linewidth = 2.6))) +
  labs(caption = "Source: Statistics Canada (Table 18-10-0004-01 & 18-10-0256-01)") +
  theme(plot.caption = element_text(size = 18, color = "#1f2f43", hjust = 0, margin = margin(t = 14)))

out_dir <- file.path(getwd(), "plots", "Presentation Plots")
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
out_file <- file.path(out_dir, "headline_vs_cpi_trim_presentation.png")

ggsave(out_file, p, width = 12.16, height = 7.4, dpi = 300, bg = "white")

message("Saved: ", out_file)
print(p)
