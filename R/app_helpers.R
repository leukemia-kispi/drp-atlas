#' Render a ggplot as an interactive ggiraph widget
#'
#' @param g A ggplot built with ggiraph interactive geoms
#' @param width,height SVG size in inches
#' @param selection `"none"`, `"single"` or `"multiple"`
#' @noRd
as_girafe <- function(g, width = 10, height = 5.5, selection = "none") {
  ggiraph::girafe(
    ggobj = g,
    width_svg = width,
    height_svg = height,
    options = list(
      ggiraph::opts_sizing(rescale = TRUE),
      ggiraph::opts_hover(css = "stroke:#1b1b1b;stroke-width:1.5px;opacity:1;"),
      ggiraph::opts_hover_inv(css = "opacity:0.25;"),
      ggiraph::opts_tooltip(
        css = paste(
          "background:#fff;color:#1b1b1b;padding:6px 9px;border-radius:6px;",
          "box-shadow:0 2px 10px rgba(0,0,0,.18);font-size:12px;"
        ),
        use_fill = FALSE
      ),
      ggiraph::opts_selection(
        type = selection,
        only_shiny = TRUE,
        css = "stroke:#1b1b1b;stroke-width:2px;"
      ),
      ggiraph::opts_toolbar(
        saveaspng = FALSE,
        hidden = c("lasso_select", "lasso_deselect")
      ),
      ggiraph::opts_zoom(max = 4)
    )
  )
}


#' Caption stating the dataset version, added to every exported figure
#' @noRd
data_caption <- function(meta) {
  if (is.null(meta) || nrow(meta) == 0) {
    return(NULL)
  }
  sprintf("DRP features v%s (%s)", meta$version, substr(meta$sha256, 1, 8))
}


#' File name for downloads that includes the dataset version
#' @noRd
download_name <- function(prefix, meta, ext) {
  version <- if (is.null(meta) || nrow(meta) == 0) "unknown" else meta$version
  sprintf(
    "%s_features-v%s_%s.%s",
    prefix,
    version,
    format(Sys.Date(), "%Y%m%d"),
    ext
  )
}


#' Download buttons for a plot (PNG, PDF) and optionally its table (CSV)
#' @noRd
download_buttons <- function(ns, table = FALSE) {
  button <- function(id, label, icon) {
    shiny::downloadButton(
      ns(id),
      label = shiny::tagList(bsicons::bs_icon(icon), label),
      class = "btn-sm btn-outline-secondary",
      icon = NULL
    )
  }
  shiny::div(
    class = "d-flex gap-1",
    button("dl_png", "PNG", "image"),
    button("dl_pdf", "PDF", "file-earmark-pdf"),
    if (table) button("dl_csv", "CSV", "table")
  )
}


#' Register the download handlers created by [download_buttons()]
#'
#' @param output Shiny output object
#' @param plot Reactive returning a ggplot
#' @param table Reactive returning a data frame, or `NULL`
#' @param meta Reactive returning the dataset version row
#' @param prefix File name prefix
#' @param width,height Figure size in inches
#' @noRd
register_downloads <- function(
  output,
  plot,
  meta,
  prefix,
  table = NULL,
  width = 10,
  height = 5.5
) {
  save_plot <- function(device) {
    function(file) {
      g <- plot() + ggplot2::labs(caption = data_caption(meta()))
      ggplot2::ggsave(
        file,
        g,
        device = device,
        width = width,
        height = height,
        dpi = 300,
        bg = "white"
      )
    }
  }
  output$dl_png <- shiny::downloadHandler(
    filename = function() download_name(prefix, meta(), "png"),
    content = save_plot("png")
  )
  output$dl_pdf <- shiny::downloadHandler(
    filename = function() download_name(prefix, meta(), "pdf"),
    content = save_plot(grDevices::cairo_pdf)
  )
  if (!is.null(table)) {
    output$dl_csv <- shiny::downloadHandler(
      filename = function() download_name(prefix, meta(), "csv"),
      content = function(file) readr::write_csv(table(), file, na = "")
    )
  }
}


#' Named choices of the metadata columns
#' @noRd
meta_choices <- function() {
  stats::setNames(names(META_LABELS), unname(META_LABELS))
}

#' Named choices of the metrics
#' @noRd
metric_choices <- function(metrics = METRIC_COLUMNS) {
  stats::setNames(metrics, unname(METRIC_LABELS[metrics]))
}

#' Named sample choices: label -> sid
#' @noRd
sample_choices <- function(features) {
  s <- sample_table(features)
  stats::setNames(as.character(s$sid), s$sample_descriptor)
}

#' Interactive table with consistent defaults
#' @noRd
stats_table <- function(tbl, digits = 3) {
  num <- names(tbl)[vapply(tbl, is.double, logical(1))]
  p_cols <- intersect(num, c("p_value", "adj_p_value", "p", "adj. p"))
  DT::datatable(
    tbl,
    rownames = FALSE,
    selection = "none",
    class = "compact hover",
    options = list(pageLength = 10, scrollX = TRUE, dom = "ftip")
  ) |>
    DT::formatSignif(p_cols, digits = 2) |>
    DT::formatRound(setdiff(num, p_cols), digits = digits)
}
