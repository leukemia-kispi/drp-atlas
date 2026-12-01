#' Volcano plot
#'
#' @description
#' Differential drug sensitivity of two sample groups. Each point is a drug: effect
#' size on the x-axis (see [differential_response()]), adjusted p-value on the
#' y-axis and the number of tested samples (or patients) as point size.
#' Negative effects mean group 1 is more sensitive (lower metric).
#' @concept plotting
#'
#' @inheritParams differential_response
#' @param features A \link[tibble]{tibble} as returned by [prepare_features()]
#' @param .cohort_mask <[`data-masking`][rlang::args_data_masking]> expression
#' restricting the samples considered for both groups
#' @param alpha Transparency of the points
#' @param xlimits,ylimits Numeric axis limits
#' @param title Plot title describing the comparison
#' @param add_lines Boolean indicating whether to draw the significance and
#' effect size thresholds
#' @param color_sensitive,color_resistant Colors of drugs to which group 1 is
#' more or less sensitive
#' @param selected_labels <[`data-masking`][rlang::args_data_masking]>
#' expression on the result of [differential_response()] selecting the drugs
#' to label, e.g. `drug_name %in% c("Venetoclax", "Bortezomib")`
#' @param stats Precomputed result of [differential_response()]; computed if `NULL`
#' @param seed Seed for the label placement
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
#' plot_volcano(
#'   features,
#'   .group1 = diagnosis == "T-ALL",
#'   .group2 = diagnosis == "BCP-ALL",
#'   title = "T-ALL vs BCP-ALL"
#' )
#' }
plot_volcano <- function(
  features,
  .group1,
  .group2,
  .cohort_mask = TRUE,
  metric = norm_logAUC,
  test = "wilcox.test",
  padj_method = "BH",
  unit = "patient",
  sig_level = 0.05,
  log2fc_level = 0.1,
  alpha = 0.7,
  xlimits = NULL,
  ylimits = NULL,
  title = NULL,
  add_lines = TRUE,
  color_sensitive = "#C25539",
  color_resistant = "#694A82",
  selected_labels = sensitivity != "not significant",
  stats = NULL,
  seed = 123,
  base_size = 12,
  base_family = ""
) {
  if (is.null(stats)) {
    stats <- features |>
      dplyr::filter({{ .cohort_mask }}) |>
      differential_response(
        {{ .group1 }},
        {{ .group2 }},
        metric = {{ metric }},
        test = test,
        padj_method = padj_method,
        unit = unit,
        sig_level = sig_level,
        log2fc_level = log2fc_level
      )
  }
  if (nrow(stats) == 0) {
    cli::cli_abort(
      "No drug could be tested; check that both groups contain samples."
    )
  }

  effect_type <- stats$effect_type[1]
  stats <- stats |>
    dplyr::mutate(
      drug_label = dplyr::if_else(
        rep_len({{ selected_labels }}, dplyr::n()),
        .data$drug_name,
        ""
      ),
      .tooltip = sprintf(
        "<b>%s</b>%s<br/>%s = %.3f<br/>adj. p = %s<br/>n = %d vs %d",
        esc(.data$drug_name),
        if ("biological_processes" %in% names(stats)) {
          paste0("<br/>", esc(.data$biological_processes))
        } else {
          ""
        },
        effect_type,
        .data$effect,
        format_p(.data$adj_p_value),
        .data$n1,
        .data$n2
      )
    ) |>
    dplyr::arrange(dplyr::desc(.data$sensitivity))

  y_lab <- if (padj_method == "none") {
    "-log10(p-value)"
  } else {
    "-log10(adj. p-value)"
  }
  statistic <- stats$statistic[1] %||% "mean"
  x_lab <- if (effect_type == "log2FC") {
    sprintf("log2FC of %ss (group 1 / group 2)", statistic)
  } else {
    sprintf("\u0394 %s (group 1 \u2212 group 2)", statistic)
  }

  g <- ggplot2::ggplot(
    stats,
    ggplot2::aes(x = effect, y = -log10(adj_p_value), colour = sensitivity)
  )
  if (isTRUE(add_lines)) {
    g <- g +
      ggplot2::geom_hline(
        yintercept = -log10(sig_level),
        linetype = "dotted",
        colour = "gray50"
      ) +
      ggplot2::geom_vline(
        xintercept = c(-log2fc_level, log2fc_level),
        linetype = "dotted",
        colour = "gray50"
      )
  }
  g +
    ggiraph::geom_point_interactive(
      ggplot2::aes(size = n_total, tooltip = .tooltip, data_id = drug_name),
      alpha = alpha
    ) +
    ggrepel::geom_text_repel(
      ggplot2::aes(label = drug_label),
      min.segment.length = 0,
      show.legend = FALSE,
      max.overlaps = Inf,
      point.padding = 0,
      box.padding = 0.6,
      force = 10,
      size = base_size / 4,
      family = base_family,
      seed = seed
    ) +
    ggplot2::scale_colour_manual(
      name = NULL,
      values = c(
        `more sensitive` = color_sensitive,
        `not significant` = "darkgray",
        `less sensitive` = color_resistant
      ),
      breaks = c("more sensitive", "less sensitive"),
      drop = FALSE
    ) +
    ggplot2::scale_size_continuous(
      name = paste0(
        if (unit == "patient") "patients" else "samples",
        "\nper drug"
      ),
      range = c(1, 4),
      breaks = scales::breaks_pretty(3)
    ) +
    coord_frame(
      xlimits,
      ylimits,
      x = stats$effect,
      y = -log10(stats$adj_p_value)
    ) +
    ggplot2::labs(title = title, x = x_lab, y = y_lab) +
    ggplot2::guides(
      colour = ggplot2::guide_legend(override.aes = list(size = 3), order = 1)
    ) +
    theme_drp(base_size, base_family = base_family)
}
