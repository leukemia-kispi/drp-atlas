#' Publication ggplot2 theme
#'
#' @description
#' A clean publication theme based on \link[ggplot2]{theme_classic} with a
#' panel border.
#' @concept plotting
#'
#' @param base_size Base font size
#' @param border_width Line width of the panel border, facet strips and axis
#'   ticks
#' @param base_family Font family, e.g. `"Arial"`; `""` uses the device default
#'
#' @return A ggplot2 theme
#' @export
theme_drp <- function(
  base_size = 12,
  border_width = 0.5,
  base_family = ""
) {
  ggplot2::theme_classic(base_size = base_size, base_family = base_family) +
    ggplot2::theme(
      axis.text = ggplot2::element_text(colour = "black"),
      axis.ticks = ggplot2::element_line(
        colour = "black",
        linewidth = border_width
      ),
      panel.border = ggplot2::element_rect(fill = NA, linewidth = border_width),
      axis.line = ggplot2::element_line(linewidth = 0),
      legend.position = "right",
      strip.background = ggplot2::element_rect(
        fill = "#f5f3f2",
        linewidth = border_width
      ),
      # unclipped, so the strip outline is as wide as the panel border
      strip.clip = "off",
      plot.title = ggplot2::element_text(size = base_size)
    )
}


#' Cartesian coordinates that keep the full panel border
#'
#' @description
#' A clipped panel cuts the panel border to half its width, so clipping is
#' turned off unless points lie outside the axis limits.
#' @param x,y Plotted values
#' @noRd
coord_frame <- function(xlim = NULL, ylim = NULL, x = NULL, y = NULL) {
  inside <- function(v, lim) {
    is.null(lim) || all(v >= lim[1] & v <= lim[2], na.rm = TRUE)
  }
  ggplot2::coord_cartesian(
    xlim = xlim,
    ylim = ylim,
    clip = if (inside(x, xlim) && inside(y, ylim)) "off" else "on"
  )
}


#' Rotate x-axis labels by 90 degrees
#' @noRd
rotate_x_text <- function() {
  ggplot2::theme(
    axis.text.x = ggplot2::element_text(angle = 90, hjust = 1, vjust = 0.5)
  )
}


#' Light plot theme for the app
#'
#' @description
#' Modifies [theme_drp()] for on-screen display: no panel frame, hairline
#' horizontal grid, gray axis text. Downloads keep the publication theme.
#' @noRd
theme_app <- function() {
  ink <- "#1d1d1f"
  muted <- "#6e6e73"
  hairline <- "#e5e5ea"
  ggplot2::theme(
    panel.border = ggplot2::element_blank(),
    axis.line = ggplot2::element_line(colour = hairline, linewidth = 0.5),
    axis.line.y = ggplot2::element_blank(),
    axis.ticks = ggplot2::element_blank(),
    axis.text = ggplot2::element_text(colour = muted),
    axis.title = ggplot2::element_text(colour = muted),
    panel.grid.major.y = ggplot2::element_line(
      colour = hairline,
      linewidth = 0.4
    ),
    strip.background = ggplot2::element_rect(fill = "#f5f5f7", colour = NA),
    strip.text = ggplot2::element_text(colour = ink, face = "bold"),
    legend.title = ggplot2::element_text(colour = ink),
    legend.text = ggplot2::element_text(colour = muted),
    plot.title = ggplot2::element_blank(),
    plot.background = ggplot2::element_rect(fill = "transparent", colour = NA),
    panel.background = ggplot2::element_rect(fill = "transparent", colour = NA),
    legend.background = ggplot2::element_rect(fill = "transparent", colour = NA)
  )
}
