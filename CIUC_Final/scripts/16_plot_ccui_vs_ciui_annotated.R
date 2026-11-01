# ==============================================================================
# plot_ccui_vs_ciui.R: CCUI (real-time) vs CIUI with event annotations
# Run from the repo root. Same deck palette/theme as plot_headline_vs_core.R
# ============================================================================== 
suppressPackageStartupMessages({
  library(tidyverse)
})

# 0. FONT/DEVICE STABILITY ------------------------------------------------------
# VS Code / R pop-out can fall back to different sans fonts, which changes
# apparent text weight and spacing. We lock a deterministic font from a list
# of common Linux/Windows/macOS choices and prefer Cairo rendering on export.
preferred_fonts <- c("DejaVu Sans", "Liberation Sans", "Arial", "Noto Sans", "sans")

pick_font <- function(candidates = preferred_fonts) {
  available <- tryCatch(system("fc-list : family", intern = TRUE), error = function(e) character())
  if (length(available) == 0) return("sans")
  for (f in candidates) {
    if (any(grepl(f, available, fixed = TRUE))) return(f)
  }
  "sans"
}

deck_font <- pick_font()
message("[font] using: ", deck_font)

# 1. DATA -----------------------------------------------------------------------
# Source files label quarters by their first day; plot at the quarter end instead.
q_end <- function(d) lubridate::ceiling_date(as.Date(d), "quarter") - 1

# CCUI v2: real-time z-score (standardized only with information available at t)
ccui <- read_csv("output/risk_scenarios/ccui_v2_realtime_series.csv",
                 show_col_types = FALSE) %>%
  transmute(date = as.Date(date), CCUI = ccui_v2_realtime_z)

# CIUI: z-score on a FIXED 2004-2019 baseline (not real-time)
ciui <- read_csv("CIUC_Final/data/processed/CIUI_FOR_TEAM.csv",
                 show_col_types = FALSE) %>%
  transmute(date = as.Date(period_start), CIUI = ciui_z)

plot_df <- inner_join(ccui, ciui, by = "date") %>%
  drop_na() %>%
  mutate(date = q_end(date)) %>%
  pivot_longer(c(CCUI, CIUI), names_to = "series", values_to = "value") %>%
  mutate(series = factor(series, levels = c("CCUI", "CIUI"),
                         labels = c("CCUI (real-time)",
                                    "CIUI (fixed 2004-19 baseline)")))

# 2. DECK PALETTE ---------------------------------------------------------------
col_maroon  <- "#851930"   # CCUI
col_amber   <- "#DE7516"   # CIUI
col_shading <- "#EDF4F9"
col_axis    <- "#223E59"
col_text    <- "#1B365D"
col_muted   <- "#64748B"

# 3. EVENTS (adjust dates/labels as needed) -------------------------------------
# hjust is 0 (text starts right of the line) or 1 (text ends left of the line);
# integer values keep multi-line labels flush with each other.
events <- tribble(
  ~date,         ~label,                              ~hjust, ~y,
  "2020-04-01",  "COVID-19",                           0,     7.9,
  "2022-01-01",  "Start of\ntightening\ncycle",         1,     6.0,
  "2022-04-01",  "Inflation\nsurge",                   0,     7.7,
  "2025-01-01",  "Trade/tariff\nuncertainty episode",  1,     6.4
) %>%
  mutate(date = q_end(date),
         x = date + if_else(hjust == 0, 25, -25))

# 4. FIGURE ---------------------------------------------------------------------
p <- ggplot(plot_df, aes(date, value, color = series)) +
  annotate("rect", xmin = q_end("2020-04-01"), xmax = q_end("2022-04-01"),
           ymin = -1.5, ymax = 8.5, fill = col_shading, alpha = 0.85) +
  geom_hline(yintercept = 0, color = col_axis, linewidth = 1.15) +
  geom_vline(data = events, aes(xintercept = date),
             color = col_muted, linetype = "dashed", linewidth = 0.6) +
  geom_text(data = events, aes(x = x, y = y, label = label, hjust = hjust),
            inherit.aes = FALSE, color = col_text, fontface = "bold",
            size = 4.6, lineheight = 0.9, family = deck_font) +
  geom_line(linewidth = 1.15, lineend = "round", linejoin = "round") +
  scale_color_manual(name = NULL,
                     values = c("CCUI (real-time)" = col_maroon,
                                "CIUI (fixed 2004-19 baseline)" = col_amber)) +
  guides(color = guide_legend(override.aes = list(linewidth = 1.8))) +
  scale_y_continuous(limits = c(-1.5, 8.5), breaks = seq(-0, 8, by = 2),
                     expand = c(0, 0)) +
  scale_x_date(limits = c(as.Date("2014-10-01"), as.Date("2026-12-01")),
               breaks = seq(as.Date("2015-01-01"), as.Date("2026-01-01"), by = "1 year"),
               date_labels = "%Y", expand = c(0, 0)) +
  labs(title    = "Consumer vs. Investment Uncertainty",
       subtitle = "Standardized units (z-scores); quarterly, 2014Q4-2026Q3",
       x = NULL, y = "Standard deviations") +
  theme_minimal(base_family = deck_font) +
  theme(
    plot.title         = element_text(size = 22, face = "bold", color = "#0B2545", hjust = 0, margin = margin(b = 2)),
    plot.subtitle      = element_text(size = 13, color = col_muted, hjust = 0, margin = margin(b = 16)),
    axis.title.y       = element_text(size = 13, face = "bold", color = col_text, margin = margin(r = 8)),
    axis.text.y        = element_text(size = 13, face = "bold", color = col_text),
    axis.text.x        = element_text(size = 13, face = "bold", color = col_text, margin = margin(t = 6)),
    axis.line.x        = element_line(color = col_axis, linewidth = 1.15),
    axis.line.y        = element_line(color = col_axis, linewidth = 1.15),
    axis.ticks         = element_line(color = col_axis, linewidth = 1.05),
    axis.ticks.length  = unit(5, "pt"),
    panel.grid         = element_blank(),
    legend.position    = "bottom",
    legend.direction   = "horizontal",
    legend.text        = element_text(size = 13, face = "bold", color = col_text),
    legend.key.width   = unit(24, "pt"),
    legend.margin      = margin(t = 6, b = 2),
    plot.margin        = margin(t = 16, r = 24, b = 12, l = 16),
    panel.background   = element_rect(fill = "white", color = NA),
    plot.background    = element_rect(fill = "white", color = NA)
  )

dir.create("plots", showWarnings = FALSE)
output_file <- "plots/CCUI_vs_CIUI_Annotated.png"

# Save with Cairo when available for consistent glyph rendering.
# If Cairo is unavailable, fallback to default png device.
use_cairo <- capabilities("cairo")
if (isTRUE(use_cairo)) {
  ggsave(output_file, p, width = 12, height = 6.5,
         dpi = 320, device = grDevices::png, type = "cairo", bg = "white")
} else {
  message("[font] cairo unavailable; using default device")
  ggsave(output_file, p, width = 12, height = 6.5,
         dpi = 320, bg = "white")
}

message("[plot] saved: ", output_file)

# Show a resizable window (X11) when running via Rscript; close it to end the script.
# Skip with: Rscript <script> --no-show
show_plot <- !("--no-show" %in% commandArgs(trailingOnly = TRUE))
if (interactive()) {
  print(p)
} else if (show_plot && nzchar(Sys.getenv("DISPLAY")) && isTRUE(capabilities("X11"))) {
  grDevices::x11(width = 12, height = 6.5, type = "cairo")
  print(p)
  message("[plot] window open - resize it, then close it to finish.")
  while (!is.null(grDevices::dev.list())) Sys.sleep(0.25)
}
