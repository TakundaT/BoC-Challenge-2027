# Consistent plotting theme for the BoC challenge charts
# Usage:
#   source("PresentationPlotScripts/consistent_plot_style.R")
#   # all subsequent ggplot objects will use this theme by default

if (!requireNamespace("ggplot2", quietly = TRUE)) {
  stop("Package 'ggplot2' is required.")
}

library(ggplot2)

bc_palette <- c(
  orange = "#F28E2B",
  blue = "#2D6BA2",
  navy = "#1F3550",
  burgundy = "#8B1E3F",
  grey = "#5C6770",
  light = "#EEF0F7",
  black = "#1A1A1A"
)

bc_line_palette <- c(
  blue = bc_palette[["blue"]],
  orange = bc_palette[["orange"]],
  maroon = bc_palette[["burgundy"]]
)

bc_theme <- function(base_size = 14, base_family = "sans") {
  ggplot2::theme_minimal(base_size = base_size, base_family = base_family) +
    ggplot2::theme(
      text = ggplot2::element_text(colour = bc_palette[["black"]], family = base_family),
      plot.title = ggplot2::element_text(
        face = "bold",
        size = base_size + 12,
        colour = bc_palette[["black"]],
        margin = ggplot2::margin(b = 12)
      ),
      plot.subtitle = ggplot2::element_text(
        size = base_size + 8,
        colour = "#333333",
        margin = ggplot2::margin(b = 14)
      ),
      axis.title.x = ggplot2::element_text(size = base_size + 6, colour = bc_palette[["black"]]),
      axis.title.y = ggplot2::element_text(size = base_size + 6, colour = bc_palette[["black"]], angle = 90),
      axis.text = ggplot2::element_text(size = base_size + 3, colour = "#303030"),
      axis.line = ggplot2::element_line(colour = "#D5D8DD"),
      axis.ticks = ggplot2::element_line(colour = "#D5D8DD"),
      panel.grid.major = ggplot2::element_line(colour = "#E8EAF0", linewidth = 0.6),
      panel.grid.minor = ggplot2::element_blank(),
      legend.position = "bottom",
      legend.title = ggplot2::element_text(size = base_size + 6, face = "bold"),
      legend.text = ggplot2::element_text(size = base_size + 5),
      strip.text = ggplot2::element_text(face = "bold", colour = bc_palette[["black"]], size = base_size + 1),
      plot.caption = ggplot2::element_text(size = base_size, colour = "#575757", hjust = 0),
      plot.background = ggplot2::element_rect(fill = "white", colour = NA),
      panel.background = ggplot2::element_rect(fill = "white", colour = NA),
      panel.border = ggplot2::element_blank(),
      legend.background = ggplot2::element_rect(fill = "white", colour = NA),
      complete = TRUE
    )
}

bc_scale_colour <- function(...) {
  ggplot2::scale_colour_manual(values = unname(bc_palette), ...)
}

bc_line_colours <- function(include_maroon = FALSE) {
  if (include_maroon) {
    c(
      blue = bc_line_palette[["blue"]],
      orange = bc_line_palette[["orange"]],
      maroon = bc_line_palette[["maroon"]]
    )
  } else {
    c(
      blue = bc_line_palette[["blue"]],
      orange = bc_line_palette[["orange"]]
    )
  }
}

bc_scale_fill <- function(...) {
  ggplot2::scale_fill_manual(values = unname(bc_palette), ...)
}

options(
  ggplot2.discrete.colour = unname(bc_palette),
  ggplot2.discrete.fill = unname(bc_palette)
)

bc_ggsave <- function(filename, plot = ggplot2::last_plot(), width = 7.6, height = 5,
                      dpi = 300, bg = "white", ...) {
  ggplot2::ggsave(
    filename,
    plot = plot,
    width = width,
    height = height,
    dpi = dpi,
    bg = bg,
    ...
  )
}

apply_bc_theme <- function(plot_obj, base_size = 14, base_family = "sans") {
  if (missing(plot_obj)) {
    ggplot2::theme_set(bc_theme(base_size = base_size, base_family = base_family))
    return(invisible(NULL))
  }
  plot_obj + bc_theme(base_size = base_size, base_family = base_family)
}

bc_line_plot <- function(data, x, y, color = NULL, linetype = NULL, title = NULL,
                         subtitle = NULL, xlab = NULL, ylab = NULL, facet = NULL,
                         linewidth = 0.8, point_size = 0, base_size = 14) {
  p <- ggplot2::ggplot(data, ggplot2::aes(x = {{ x }}, y = {{ y }}, colour = {{ color }}, linetype = {{ linetype }})) +
    ggplot2::geom_line(linewidth = linewidth) +
    ggplot2::labs(title = title, subtitle = subtitle, x = xlab, y = ylab, colour = NULL, linetype = NULL)

  if (!missing(facet)) {
    p <- p + ggplot2::facet_wrap(ggplot2::vars({{ facet }}), scales = "free_y")
  }

  if (point_size > 0) {
    p <- p + ggplot2::geom_point(size = point_size)
  }

  p + bc_theme(base_size = base_size)
}

bc_residual_plot <- function(data, x, y, title = NULL, subtitle = NULL,
                             xlab = NULL, ylab = "Residual", horizontal = 0,
                             base_size = 14) {
  ggplot2::ggplot(data, ggplot2::aes(x = {{ x }}, y = {{ y }})) +
    ggplot2::geom_hline(yintercept = horizontal, colour = "grey60", linetype = "dashed") +
    ggplot2::geom_line(colour = bc_palette[["blue"]], linewidth = 0.8) +
    ggplot2::geom_point(colour = bc_palette[["orange"]], size = 1.2) +
    ggplot2::labs(title = title, subtitle = subtitle, x = xlab, y = ylab) +
    bc_theme(base_size = base_size)
}

# Apply once when the script is sourced.
ggplot2::theme_set(bc_theme(base_size = 14))

invisible(bc_palette)
