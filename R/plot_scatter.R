#' Rank scatter plot
#'
#' @description
#' Scatter of a drug response metric against its percentile rank in the
#' cohort. The
#' dashed quartile lines split the plane into quadrants; the bottom-left one
#' holds responses that are strong both in absolute terms and relative to
#' the cohort.
#'
#' Two typical uses:
#' - **one sample across drugs**: `.point_mask = sid == 1001`, each point a drug
#' - **one drug across samples**: `.point_mask = drug_name == "Venetoclax"`,
#'   each point a sample, optionally with `.selected_mask` highlighting samples
#' @concept plotting
#'
#' @param features A \link[tibble]{tibble} as returned by [prepare_features()]
#' @param .point_mask <[`data-masking`][rlang::args_data_masking]> expression
#' selecting the points to display
#' @param .selected_mask <[`data-masking`][rlang::args_data_masking]>
#' expression selecting points to highlight in the foreground
#' @param x,y <[`data-masking`][rlang::args_data_masking]> Columns on the axes
#' @param color_fill <[`data-masking`][rlang::args_data_masking]> Column mapped
#' to color. If `NULL`, points are colored by quadrant.
#' @param palette Palette for color/fill (see [get_hex_colors()])
#' @param label <[`data-masking`][rlang::args_data_masking]> Column used for labels
#' @param selected_labels <[`data-masking`][rlang::args_data_masking]>
#' expression selecting the points to label. `NULL` draws no labels.
#' @param data_id <[`data-masking`][rlang::args_data_masking]> Column
#' identifying a point for hover and click interaction
#' @param tooltip <[`data-masking`][rlang::args_data_masking]> Column with the
#' (HTML) tooltip title. Defaults to `label`.
#' @param size,alpha Size and transparency of the points
#' @param color_fill_name Legend title
#' @param limits,midpoint Limits and midpoint of a continuous color scale
#' @param xlimits,ylimits Numeric axis limits (`NULL` for the data range)
#' @param quartile Named list with the `x` and `y` positions of the quartile
#' lines in data units, or `NULL` for no lines
#' @param legend_position Position of the legend
#' @param base_size Base font size
#' @param base_family Font family, e.g. `"Arial"`; `""` uses the device
#'   default
#'
#' @return A \link[ggplot2]{ggplot} object
#' @export
#'
#' @examples
#' \dontrun{
#' features <- load_features()
#' plot_scatter(
#'   features,
#'   .point_mask = sid == 1001,
#'   label = drug_name,
#'   selected_labels = rank_norm_logAUC < 0.5 & norm_logAUC < 0.5,
#'   data_id = drug_name
#' )
#' }
plot_scatter <- function(
  features,
  .point_mask = TRUE,
  .selected_mask = FALSE,
  x = rank_norm_logAUC,
  y = norm_logAUC,
  color_fill = NULL,
  palette = NULL,
  label = sample_label,
  selected_labels = NULL,
  data_id = sid,
  tooltip = NULL,
  size = 2.5,
  alpha = 0.8,
  color_fill_name = NULL,
  limits = NULL,
  midpoint = NULL,
  xlimits = c(0, 1),
  ylimits = NULL,
  quartile = list(x = 0.5, y = 0.5),
  legend_position = "right",
  base_size = 12,
  base_family = ""
) {
  x_name <- rlang::as_name(rlang::enquo(x))
  y_name <- rlang::as_name(rlang::enquo(y))
  has_color <- !rlang::quo_is_null(rlang::enquo(color_fill))
  tooltip_quo <- if (rlang::quo_is_null(rlang::enquo(tooltip))) {
    rlang::enquo(label)
  } else {
    rlang::enquo(tooltip)
  }

  data <- features |>
    dplyr::filter({{ .point_mask }}) |>
    dplyr::filter(!is.na(.data[[x_name]]), !is.na(.data[[y_name]])) |>
    dplyr::mutate(
      .label = as.character({{ label }}),
      .data_id = as.character({{ data_id }}),
      .highlight = {{ .selected_mask }},
      .tooltip = sprintf(
        "<b>%s</b><br/>%s: %.3f<br/>%s: %.3f",
        esc(!!tooltip_quo),
        esc(column_label(x_name)),
        .data[[x_name]],
        esc(column_label(y_name)),
        .data[[y_name]]
      )
    )
  if (nrow(data) == 0) {
    cli::cli_abort("There is no data available for the selection.")
  }
  data$.label <- if (rlang::quo_is_null(rlang::enquo(selected_labels))) {
    ""
  } else {
    dplyr::if_else(
      dplyr::pull(dplyr::mutate(data, .s = {{ selected_labels }}), .data$.s),
      data$.label,
      ""
    )
  }

  if (has_color) {
    color_name <- rlang::as_name(rlang::enquo(color_fill))
  } else {
    color_name <- ".quadrant"
    qx <- quartile$x %||% Inf
    qy <- quartile$y %||% Inf
    data$.quadrant <- factor(
      dplyr::case_when(
        data[[x_name]] < qx & data[[y_name]] < qy ~ "sensitive",
        data[[x_name]] >= qx & data[[y_name]] >= qy ~ "resistant",
        .default = "intermediate"
      ),
      levels = c("sensitive", "intermediate", "resistant")
    )
    palette <- palette %||% c("#C25539", "gray60", "#3F7E9B")
    color_fill_name <- color_fill_name %||% "Response"
  }
  # draw highlighted points last so they are on top
  data <- dplyr::arrange(data, .data$.highlight)
  sel <- data[data$.highlight, ]

  g <- ggplot2::ggplot(
    data,
    ggplot2::aes(x = .data[[x_name]], y = .data[[y_name]])
  )
  if (!is.null(quartile)) {
    g <- g +
      ggplot2::geom_hline(
        yintercept = quartile$y,
        linetype = "dashed",
        colour = "gray30"
      ) +
      ggplot2::geom_vline(
        xintercept = quartile$x,
        linetype = "dashed",
        colour = "gray30"
      )
  }
  g <- g +
    ggiraph::geom_point_interactive(
      ggplot2::aes(
        colour = .data[[color_name]],
        tooltip = .tooltip,
        data_id = .data_id
      ),
      size = size,
      alpha = alpha,
      shape = 16
    )
  if (nrow(sel) > 0) {
    g <- g +
      ggiraph::geom_point_interactive(
        data = sel,
        mapping = ggplot2::aes(
          fill = .data[[color_name]],
          tooltip = .tooltip,
          data_id = .data_id
        ),
        shape = 21,
        size = 4,
        stroke = 0.75,
        colour = "black",
        show.legend = FALSE
      )
  }
  if (any(nzchar(data$.label))) {
    g <- g +
      ggrepel::geom_text_repel(
        data = data[nzchar(data$.label), ],
        mapping = ggplot2::aes(label = .label),
        size = base_size / 4,
        family = base_family,
        min.segment.length = 0,
        max.overlaps = 30,
        point.padding = 0,
        force = 5,
        seed = 123
      )
  }
  g +
    scale_color_fill_custom(
      data,
      !!rlang::sym(color_name),
      palette = palette,
      limits = limits,
      midpoint = midpoint,
      color_fill_name = color_fill_name %||% column_label(color_name)
    ) +
    coord_frame(xlimits, ylimits, x = data[[x_name]], y = data[[y_name]]) +
    ggplot2::labs(x = column_label(x_name), y = column_label(y_name)) +
    theme_drp(base_size, base_family = base_family) +
    ggplot2::theme(legend.position = legend_position)
}
