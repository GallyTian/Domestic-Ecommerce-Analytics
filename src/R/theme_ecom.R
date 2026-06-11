#' Unified ggplot2 Theme for E-commerce Analytics
#'
#' Clean minimal theme with Chinese-friendly font handling.
#'
#' @param base_size Base font size (default: 12)
#' @return A ggplot2 theme object
#' @export
theme_ecom <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title       = element_text(face = "bold", size = base_size + 3, color = "#2c3e50"),
      plot.subtitle    = element_text(size = base_size, color = "grey40"),
      plot.caption     = element_text(size = base_size - 2, color = "grey60"),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(color = "#eaeaea", linewidth = 0.3),
      axis.title       = element_text(color = "#2c3e50", size = base_size - 1),
      axis.text        = element_text(color = "#555555", size = base_size - 2),
      legend.position  = "bottom",
      plot.background  = element_rect(fill = "#fcfcfc", color = NA)
    )
}

#' Brand Colour Palette — E-commerce
#'
#' Six-colour palette inspired by major Chinese e-commerce platforms.
#' @export
pal_ecom <- c(
  "#E60012",  # JD Red
  "#FF6A00",  # Taobao Orange
  "#FF0036",  # Tmall Red
  "#E02E24",  # PDD Red
  "#0066CC",  # Suning Blue
  "#FF9900",  # 1688 Gold
  "#2E8B57"   # Extra: Sea Green
)

#' Apply e-commerce theme globally
#' @param base_size Base font size (default: 12)
#' @export
use_ecom_theme <- function(base_size = 12) {
  ggplot2::theme_set(theme_ecom(base_size))
}

#' Shortcut: unified figure save with standard dimensions
#' @param plot ggplot object
#' @param filename output filename (goes to output/figures/)
#' @param width width in inches (default: 10)
#' @param height height in inches (default: 6)
#' @param dpi resolution (default: 150)
#' @export
save_ecom_fig <- function(plot, filename, width = 10, height = 6, dpi = 150) {
  ggsave(
    file.path("output", "figures", filename),
    plot, width = width, height = height, dpi = dpi
  )
}
