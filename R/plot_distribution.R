#' Plot drug response distributions
#'
#' @description
#' Jitter (and box) plot of a drug response metric:
#'
#' - `x = drug_name` (default): the distribution of each drug across the
#'   cohort, sorted by the median of `sort_by`, with selected samples
#'   highlighted on top.
#' - `x = <metadata column>`: one or several drugs compared between groups of
#'   samples (one facet per drug), optionally with significance brackets from
#'   [compare_groups()].
#'
#' Points are \link[ggiraph]{ggiraph} interactive: hovering a point shows the
#' sample and highlights the same sample in every facet/drug.
#' @concept plotting
#'
#' @param features A \link[tibble]{tibble} as returned by [prepare_features()]
#' @param .jitter_mask <[`data-masking`][rlang::args_data_masking]> expression
#' selecting the cohort drawn in the background (jitter and box)
#' @param .point_mask <[`data-masking`][rlang::args_data_masking]> expression
#' selecting the samples highlighted in the foreground
#' @param .drug_mask <[`data-masking`][rlang::args_data_masking]> expression
#' selecting the drugs
#' @param x <[`data-masking`][rlang::args_data_masking]> Column on the x-axis
#' @param metric <[`data-masking`][rlang::args_data_masking]> Metric on the y-axis
#' @param color_fill <[`data-masking`][rlang::args_data_masking]> Column mapped
#' to the point color. If `NULL`, background points are gray.
#' @param sort_by <[`data-masking`][rlang::args_data_masking]> Numeric column whose
#' median orders the x-axis, or `drug_name` for alphabetical order (only for
#' `x = drug_name`). Defaults to `metric`.
#' @param label <[`data-masking`][rlang::args_data_masking]> Column used to label
#' highlighted points
#' @param selected_labels <[`data-masking`][rlang::args_data_masking]> expression
#' selecting which highlighted points are labelled. `NULL` draws no labels.
#' @param palette Palette for color/fill (see [get_hex_colors()])
#' @param highlight_fill <[`data-masking`][rlang::args_data_masking]> Column
#' mapped to the fill of the highlighted samples. Defaults to `color_fill`.
#' @param highlight_palette Palette of the highlighted samples; defaults to
#' `palette` when they follow `color_fill`
#' @param highlight_fill_name Legend title of the highlighted samples
#' @param highlight_color Fill of the highlighted samples when neither
#' `color_fill` nor `highlight_fill` is given
#' @param box_alpha Transparency of the (white) box plot drawn over the points
#' @param color_fill_name Legend title
#' @param add_boxplot Boolean indicating whether to add a boxplot of the cohort
#' @param add_line Boolean indicating whether to connect the highlighted samples
#' across the x-axis
#' @param size,alpha Size and transparency of the background points
#' @param ylimits Numeric vector of the y-axis limits
#' @param n_levels Maximum number of levels on the x-axis. With
#' `x = drug_name` these are the first drugs in sort order, i.e. the most
#' sensitive (or, with `decreasing = TRUE`, the most resistant) ones.
#' @param decreasing Boolean indicating whether to sort drugs from the highest
#' to the lowest median (most resistant first)
#' @param sort_samples Samples whose median orders the drugs: `"cohort"` (all
#' samples) or `"highlighted"` (the samples selected by `.point_mask`; drugs
#' without highlighted samples come last). Falls back to the cohort when no
#' sample is highlighted.
#' @param bg_x_var Horizontal jitter of the background points
#' @param seed Seed of the jitter, so points do not move between renders
#' @param comparisons Pairs of levels of `x` to test: a list of length-2
#' character vectors, `"all"` for all pairs, or `NULL` for no brackets
#' @param stats Precomputed result of [compare_groups()]. Computed from the
#' background cohort if `NULL` and `comparisons` is given.
#' @param test,unit,padj_method Passed to [compare_groups()]
#' @param hide_ns Boolean indicating whether to omit non-significant brackets
#' @param panel_height Height of one panel's plotting area in inches, used to
#'   space the brackets so their labels do not overlap; about 1.6 if `NULL`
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
#' plot_distribution(features, .drug_mask = drug_name %in% c("Venetoclax", "Dasatinib"))
#' plot_distribution(
#'   features,
#'   .drug_mask = drug_name == "Venetoclax",
#'   x = diagnosis,
#'   color_fill = diagnosis,
#'   comparisons = "all"
#' )
#' }
plot_distribution <- function(
  features,
  .jitter_mask = TRUE,
  .point_mask = FALSE,
  .drug_mask = TRUE,
  x = drug_name,
  metric = norm_logAUC,
  color_fill = NULL,
  sort_by = NULL,
  label = sample_label,
  selected_labels = NULL,
  palette = NULL,
  color_fill_name = NULL,
  highlight_fill = NULL,
  highlight_palette = NULL,
  highlight_fill_name = NULL,
  highlight_color = "#C25539",
  add_boxplot = TRUE,
  box_alpha = 0.4,
  add_line = FALSE,
  size = 1.8,
  alpha = 0.6,
  ylimits = NULL,
  n_levels = NULL,
  decreasing = FALSE,
  sort_samples = c("cohort", "highlighted"),
  bg_x_var = 0.2,
  seed = 123,
  comparisons = NULL,
  stats = NULL,
  test = "wilcox.test",
  unit = "patient",
  padj_method = "BH",
  hide_ns = FALSE,
  panel_height = NULL,
  base_size = 12,
  base_family = ""
) {
  x_name <- rlang::as_name(rlang::enquo(x))
  metric_name <- rlang::as_name(rlang::enquo(metric))
  has_color <- !rlang::quo_is_null(rlang::enquo(color_fill))
  color_name <- if (has_color) rlang::as_name(rlang::enquo(color_fill))
  # highlighted samples follow `color_fill` unless colored separately
  fill_name <- if (!rlang::quo_is_null(rlang::enquo(highlight_fill))) {
    rlang::as_name(rlang::enquo(highlight_fill))
  } else {
    color_name
  }
  fill_palette <- if (!rlang::quo_is_null(rlang::enquo(highlight_fill))) {
    highlight_palette
  } else {
    highlight_palette %||% palette
  }
  separate_fill <- !is.null(fill_name) && !identical(fill_name, color_name)
  by_drug <- x_name == "drug_name"

  data <- features |>
    dplyr::filter({{ .drug_mask }}) |>
    dplyr::filter(!is.na(.data[[metric_name]]), !is.na(.data[[x_name]])) |>
    dplyr::mutate(
      .highlight = {{ .point_mask }},
      .in_cohort = {{ .jitter_mask }},
      .label = as.character({{ label }}),
      .data_id = as.character(.data$sid),
      .tooltip = sprintf(
        "<b>%s</b><br/>%s<br/>%s: %.3f",
        esc(.data$sample_descriptor),
        esc(.data$drug_name),
        esc(column_label(metric_name)),
        .data[[metric_name]]
      )
    )
  if (!rlang::quo_is_null(rlang::enquo(selected_labels))) {
    data <- dplyr::mutate(
      data,
      .label = dplyr::if_else(
        rep_len({{ selected_labels }}, dplyr::n()),
        .data$.label,
        ""
      )
    )
  } else {
    data$.label <- ""
  }
  if (nrow(data) == 0) {
    cli::cli_abort("There is no data available for the selection.")
  }

  if (by_drug) {
    sort_name <- if (rlang::quo_is_null(rlang::enquo(sort_by))) {
      metric_name
    } else {
      rlang::as_name(rlang::enquo(sort_by))
    }
    if (sort_name == "drug_name") {
      lv <- sort(unique(as.character(data$drug_name)), decreasing = decreasing)
    } else {
      sort_samples <- rlang::arg_match(sort_samples)
      order_data <- if (sort_samples == "highlighted" && any(data$.highlight)) {
        data[data$.highlight, ]
      } else {
        data[data$.in_cohort, ]
      }
      lv <- order_data |>
        dplyr::group_by(.data$drug_name) |>
        dplyr::summarise(
          .m = stats::median(.data[[sort_name]], na.rm = TRUE)
        ) |>
        # drugs without data for these samples (NA median) come last
        dplyr::arrange(
          is.na(.data$.m),
          if (decreasing) dplyr::desc(.data$.m) else .data$.m
        ) |>
        dplyr::pull(.data$drug_name) |>
        as.character()
    }
    data$drug_name <- factor(data$drug_name, levels = lv)
    data <- dplyr::filter(data, !is.na(.data$drug_name))
  } else {
    data[[x_name]] <- droplevels(as.factor(data[[x_name]]))
  }
  if (!is.null(n_levels)) {
    keep <- utils::head(levels(data[[x_name]]), n_levels)
    data <- data |>
      dplyr::filter(.data[[x_name]] %in% keep) |>
      dplyr::mutate("{x_name}" := droplevels(.data[[x_name]]))
  }

  bg <- data[data$.in_cohort & !data$.highlight, ]
  cohort <- data[data$.in_cohort, ]
  sel <- data[data$.highlight, ]

  g <- ggplot2::ggplot(
    data,
    ggplot2::aes(x = .data[[x_name]], y = .data[[metric_name]])
  )

  # background: the cohort
  jitter <- ggplot2::position_jitter(width = bg_x_var, height = 0, seed = seed)
  bg_aes <- if (has_color) {
    ggplot2::aes(
      colour = .data[[color_name]],
      tooltip = .tooltip,
      data_id = .data_id
    )
  } else {
    ggplot2::aes(tooltip = .tooltip, data_id = .data_id)
  }
  bg_params <- list(size = size, alpha = alpha, shape = 16)
  if (!has_color) {
    bg_params$colour <- "gray55"
  }
  g <- g +
    rlang::exec(
      ggiraph::geom_point_interactive,
      data = bg,
      mapping = bg_aes,
      position = jitter,
      !!!bg_params
    )

  # box plot of the cohort on top of the points
  if (isTRUE(add_boxplot) && nrow(cohort) > 0) {
    g <- g +
      ggplot2::geom_boxplot(
        data = cohort,
        width = 0.5,
        coef = 0,
        outliers = FALSE,
        fill = "white",
        alpha = box_alpha,
        colour = "black",
        linewidth = 0.5,
        median.linewidth = 0.5,
        show.legend = FALSE
      )
  }

  # foreground: highlighted samples
  if (nrow(sel) > 0) {
    if (isTRUE(add_line)) {
      g <- g +
        ggplot2::geom_line(
          data = sel,
          mapping = ggplot2::aes(group = .data$sid),
          colour = "black",
          linewidth = 0.5
        )
    }
    sel_aes <- if (!is.null(fill_name)) {
      ggplot2::aes(
        fill = .data[[fill_name]],
        tooltip = .tooltip,
        data_id = .data_id
      )
    } else {
      ggplot2::aes(tooltip = .tooltip, data_id = .data_id)
    }
    sel_params <- list(shape = 21, size = 3.5, stroke = 0.75, colour = "black")
    if (is.null(fill_name)) {
      sel_params$fill <- highlight_color
    }
    g <- g +
      rlang::exec(
        ggiraph::geom_point_interactive,
        data = sel,
        mapping = sel_aes,
        # NA: only in the legends of mapped aesthetics (the fill legend)
        show.legend = if (separate_fill) NA else FALSE,
        !!!sel_params
      )
    if (any(nzchar(sel$.label))) {
      g <- g +
        ggrepel::geom_text_repel(
          data = sel[nzchar(sel$.label), ],
          mapping = ggplot2::aes(label = .label),
          size = base_size / 3.5,
          family = base_family,
          min.segment.length = 0,
          max.overlaps = Inf,
          point.padding = 0,
          seed = seed
        )
    }
  }

  facet <- !by_drug && dplyr::n_distinct(data$drug_name) > 1
  if (facet) {
    g <- g + ggplot2::facet_wrap(ggplot2::vars(.data$drug_name))
  }

  if (!is.null(comparisons) || !is.null(stats)) {
    if (by_drug) {
      cli::cli_warn(
        "Group comparisons need {.arg x} to be a metadata column; ignoring."
      )
    } else {
      stats <- stats %||%
        compare_groups(
          cohort,
          x = !!rlang::sym(x_name),
          metric = !!rlang::sym(metric_name),
          comparisons = if (identical(comparisons, "all")) {
            NULL
          } else {
            comparisons
          },
          test = test,
          unit = unit,
          padj_method = padj_method
        )
      brackets <- significance_brackets(
        stats,
        data,
        x_name,
        metric_name,
        hide_ns,
        base_size = base_size,
        panel_height = panel_height
      )
      if (!is.null(brackets)) {
        g <- g + bracket_layers(brackets, base_size)
      }
    }
  }

  if (has_color) {
    g <- g +
      scale_color_fill_custom(
        data,
        !!rlang::sym(color_name),
        aesthetics = "colour",
        palette = palette,
        color_fill_name = color_fill_name %||% column_label(color_name)
      )
  }
  if (!is.null(fill_name)) {
    g <- g +
      scale_color_fill_custom(
        if (separate_fill) sel else data,
        !!rlang::sym(fill_name),
        aesthetics = "fill",
        palette = fill_palette,
        color_fill_name = if (separate_fill) {
          highlight_fill_name %||%
            paste(column_label(fill_name), "(highlighted)")
        } else {
          color_fill_name %||% column_label(fill_name)
        }
      )
  }

  g +
    ggplot2::coord_cartesian(ylim = ylimits, clip = "off") +
    ggplot2::labs(x = NULL, y = column_label(metric_name)) +
    theme_drp(base_size, base_family = base_family) +
    rotate_x_text()
}


#' Bracket layout for group comparisons
#'
#' Brackets that do not share a group are packed into the same row, wider
#' ones above narrower ones. Rows are spaced in inches, from the label size
#' and the height of a panel, so that labels never reach the next bracket.
#' @param panel_height Height of one panel's plotting area in inches
#' @return List of `labels` (one row per bracket) and `paths` (four points per
#'   bracket)
#' @noRd
significance_brackets <- function(
  stats,
  data,
  x_name,
  metric_name,
  hide_ns,
  base_size = 12,
  panel_height = NULL
) {
  if (is.null(stats) || nrow(stats) == 0) {
    return(NULL)
  }
  lv <- levels(data[[x_name]])
  tops <- data |>
    dplyr::group_by(drug_name = as.character(.data$drug_name)) |>
    dplyr::summarise(
      top = max(.data[[metric_name]], na.rm = TRUE),
      .groups = "drop"
    )

  b <- stats |>
    dplyr::filter(
      !is.na(.data$adj_p_value),
      !hide_ns | .data$p_signif != "ns"
    ) |>
    dplyr::mutate(
      a = match(.data$group1, lv),
      z = match(.data$group2, lv),
      xmin = pmin(.data$a, .data$z),
      xmax = pmax(.data$a, .data$z)
    ) |>
    dplyr::filter(!is.na(.data$xmin), !is.na(.data$xmax)) |>
    dplyr::inner_join(tops, by = "drug_name") |>
    dplyr::group_by(.data$drug_name) |>
    dplyr::arrange(.data$xmax - .data$xmin, .data$xmin, .by_group = TRUE) |>
    dplyr::mutate(row = pack_rows(.data$xmin, .data$xmax)) |>
    dplyr::ungroup()
  if (nrow(b) == 0) {
    return(NULL)
  }

  # vertical layout in inches: tick, gap, label, gap per row
  label_in <- 0.8 * base_size / 3.2 * ggplot2::.pt / 72
  tick_in <- 0.04
  gap_in <- 0.025
  row_in <- tick_in + label_in + 2 * gap_in
  height <- panel_height %||% 1.6
  # brackets take at most 60% of the panel; beyond that rows are tightened
  # (labels may then touch) rather than squeezing the data
  fit <- min(1, 0.6 * height / 1.1 / (max(b$row) * row_in))
  tick_in <- fit * tick_in
  gap_in <- fit * gap_in
  row_in <- fit * row_in
  rows_in <- max(b$row) * row_in + gap_in
  # data units per inch, with ggplot's 5% expansion on either side
  span <- diff(range(data[[metric_name]], na.rm = TRUE))
  if (!is.finite(span) || span <= 0) {
    span <- 1
  }
  per_in <- 1.1 * span / (height - 1.1 * rows_in)

  labels <- b |>
    dplyr::mutate(
      y = .data$top +
        per_in * (2 * gap_in + tick_in + (.data$row - 1) * row_in),
      label_y = .data$y + per_in * gap_in / 2,
      # top of the label: the y-scale must reach it, not just its anchor
      label_top = .data$label_y + per_in * label_in,
      tick = per_in * tick_in,
      id = dplyr::row_number(),
      drug_name = factor(.data$drug_name, levels = levels(data$drug_name)),
      tooltip = sprintf(
        "%s vs %s<br/>n = %d vs %d<br/>adj. p = %s",
        esc(.data$group1),
        esc(.data$group2),
        .data$n1,
        .data$n2,
        format_p(.data$adj_p_value)
      )
    )
  corners <- labels[rep(seq_len(nrow(labels)), each = 4), ]
  corners$corner <- rep(1:4, times = nrow(labels))
  paths <- corners |>
    dplyr::select("id", "drug_name", "xmin", "xmax", "y", "tick", "corner") |>
    dplyr::mutate(
      px = dplyr::if_else(.data$corner <= 2, .data$xmin, .data$xmax),
      py = dplyr::if_else(
        .data$corner %in% c(1, 4),
        .data$y - .data$tick,
        .data$y
      )
    )
  list(labels = labels, paths = paths)
}


#' Rows of brackets: each takes the lowest row free of brackets it overlaps
#' or touches; call with brackets ordered from narrow to wide
#' @noRd
pack_rows <- function(xmin, xmax) {
  row <- integer(length(xmin))
  for (i in seq_along(xmin)) {
    placed <- seq_len(i - 1)
    k <- 1L
    repeat {
      on_row <- placed[row[placed] == k]
      clear <- xmax[on_row] < xmin[i] | xmin[on_row] > xmax[i]
      if (all(clear)) {
        break
      }
      k <- k + 1L
    }
    row[i] <- k
  }
  row
}


#' ggplot layers drawing significance brackets
#' @noRd
bracket_layers <- function(brackets, base_size) {
  list(
    # one path per bracket, so its corners join cleanly
    ggplot2::geom_path(
      data = brackets$paths,
      mapping = ggplot2::aes(x = .data$px, y = .data$py, group = .data$id),
      inherit.aes = FALSE,
      linewidth = 0.4,
      linejoin = "mitre",
      lineend = "butt"
    ),
    ggplot2::geom_blank(
      data = brackets$labels,
      mapping = ggplot2::aes(x = .data$xmin, y = .data$label_top),
      inherit.aes = FALSE
    ),
    ggiraph::geom_text_interactive(
      data = brackets$labels,
      mapping = ggplot2::aes(
        x = (.data$xmin + .data$xmax) / 2,
        y = .data$label_y,
        label = .data$p_signif,
        tooltip = .data$tooltip
      ),
      inherit.aes = FALSE,
      vjust = 0,
      size = base_size / 3.2
    )
  )
}
