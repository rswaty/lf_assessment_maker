# Shared ggplot look (sans-serif friendly defaults)

lf_colors <- list(
  spruce = "#1B3D34",
  moss = "#2F6F5E",
  fern = "#4F9B7E",
  lake = "#3D6B8A",
  amber = "#C47B2C",
  clay = "#A65D4E",
  ink = "#1C2421",
  muted = "#5C6B64",
  grid = "#D8E0DB",
  past = "#2F6F5E",
  present = "#3D4740"
)

lf_bar_fill <- lf_colors$moss

# Readable axis labels for flipped bar charts
lf_wrap <- function(x, width = 26) stringr::str_wrap(x, width = width)

theme_lf <- function(base_size = 14) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      text = ggplot2::element_text(color = lf_colors$ink),
      plot.title = ggplot2::element_text(
        face = "bold", color = lf_colors$spruce, size = base_size + 2
      ),
      plot.subtitle = ggplot2::element_text(color = lf_colors$muted, size = base_size - 1),
      plot.caption = ggplot2::element_text(color = lf_colors$muted, face = "italic", hjust = 0),
      axis.title = ggplot2::element_text(color = lf_colors$muted),
      axis.text = ggplot2::element_text(color = lf_colors$ink),
      axis.text.y = ggplot2::element_text(
        hjust = 1,
        lineheight = 1.05,
        margin = ggplot2::margin(r = 8)
      ),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_line(color = lf_colors$grid),
      # Extra left room so wrapped y-labels do not collide with bars
      plot.margin = ggplot2::margin(12, 18, 12, 18),
      legend.position = "bottom",
      strip.text = ggplot2::element_text(face = "bold", color = lf_colors$spruce),
      strip.background = ggplot2::element_rect(fill = "#E7F0EB", color = lf_colors$grid)
    )
}

theme_lf_facet <- function(base_size = 14) {
  theme_lf(base_size) +
    ggplot2::theme(
      panel.grid.major.y = ggplot2::element_line(color = lf_colors$grid),
      panel.border = ggplot2::element_rect(color = lf_colors$grid, fill = NA, linewidth = 0.8),
      panel.spacing = grid::unit(0.5, "lines")
    )
}
