#' Publication ggplot2 theme
#'
#' @description
#' A clean publication theme based on \link[ggplot2]{theme_classic} with a
#' panel border.
#' @concept plotting
#'
#' @param base_size Base font size
#'
#' @return A ggplot2 theme
#' @export
theme_drp <- function(base_size = 12) {
  ggplot2::theme_classic(base_size = base_size) +
    ggplot2::theme(
      axis.text = ggplot2::element_text(colour = "black"),
      axis.ticks = ggplot2::element_line(colour = "black"),
      panel.border = ggplot2::element_rect(fill = NA, linewidth = 1),
      axis.line = ggplot2::element_line(linewidth = 0),
      legend.position = "right",
      strip.background = ggplot2::element_rect(fill = "#f5f3f2", linewidth = 1),
      plot.title = ggplot2::element_text(size = base_size)
    )
}


#' Rotate x-axis labels
#' @noRd
rotate_x_text <- function(angle = 90) {
  ggplot2::theme(
    axis.text.x = ggplot2::element_text(
      angle = angle,
      hjust = 1,
      vjust = if (angle == 90) 0.5 else 1
    )
  )
}
