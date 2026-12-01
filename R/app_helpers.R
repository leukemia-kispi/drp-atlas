#' Render a ggplot as an interactive ggiraph widget
#'
#' @param g A ggplot built with ggiraph interactive geoms
#' @param width,height SVG size in inches
#' @param selection `"none"`, `"single"` or `"multiple"`
#' @noRd
as_girafe <- function(g, width = 10, height = 5.5, selection = "none") {
  # ggiraph in WebAssembly (0.8.x) predates font sets
  girafe <- if (in_webr()) {
    ggiraph::girafe
  } else {
    function(...) ggiraph::girafe(..., font_set = girafe_font_set())
  }
  girafe(
    ggobj = g,
    bg = "transparent",
    width_svg = width,
    height_svg = height,
    options = list(
      ggiraph::opts_sizing(rescale = TRUE),
      ggiraph::opts_hover(css = "stroke:#0071E3;stroke-width:2px;opacity:1;"),
      ggiraph::opts_hover_inv(css = "opacity:0.25;"),
      ggiraph::opts_tooltip(
        css = paste(
          "background:rgba(255,255,255,.92);color:#1d1d1f;padding:8px 11px;",
          "border-radius:10px;box-shadow:0 4px 20px rgba(0,0,0,.14);",
          "font:12px -apple-system,BlinkMacSystemFont,'Helvetica Neue',sans-serif;",
          "backdrop-filter:blur(12px);-webkit-backdrop-filter:blur(12px);"
        ),
        use_fill = FALSE,
        offx = 12,
        offy = 12
      ),
      ggiraph::opts_selection(
        type = selection,
        only_shiny = TRUE,
        css = "stroke:#0071E3;stroke-width:2.5px;"
      ),
      ggiraph::opts_toolbar(
        saveaspng = FALSE,
        hidden = c("lasso_select", "lasso_deselect")
      ),
      ggiraph::opts_zoom(max = 4)
    )
  )
}


#' Font set of the interactive plots, resolved once per R process
#'
#' [ggiraph::girafe()] otherwise resolves its default font set on every call
#' by scanning the system fonts, about a quarter of the render time.
#' @noRd
girafe_font_set <- local({
  cached <- NULL
  function() {
    if (is.null(cached)) {
      cached <<- gdtools::font_set_liberation()
    }
    cached
  }
})


#' File name for downloads: <prefix>_v<version>_<date>.<ext>
#' @noRd
download_name <- function(prefix, meta, ext) {
  version <- if (is.null(meta) || nrow(meta) == 0) "unknown" else meta$version
  sprintf(
    "%s_v%s_%s.%s",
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
      class = "btn-sm btn-quiet",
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
#' @param meta Reactive returning the dataset version row
#' @param prefix File name prefix
#' @param table Reactive returning a data frame, or `NULL`
#' @param size Reactive returning `list(width, height)` in inches (as shown
#'   in the app, see [figure_size()])
#' @noRd
register_downloads <- function(
  output,
  plot,
  meta,
  prefix,
  table = NULL,
  size = NULL
) {
  save_plot <- function(device) {
    function(file) {
      s <- if (is.null(size)) list(width = 10, height = 5.5) else size()
      ggplot2::ggsave(
        file,
        plot(),
        device = device,
        width = s$width,
        height = s$height,
        dpi = 300,
        bg = "white"
      )
    }
  }
  devices <- plot_devices()
  output$dl_png <- shiny::downloadHandler(
    filename = function() download_name(prefix, meta(), "png"),
    content = save_plot(devices$png)
  )
  output$dl_pdf <- shiny::downloadHandler(
    filename = function() download_name(prefix, meta(), "pdf"),
    content = save_plot(devices$pdf)
  )
  if (!is.null(table)) {
    output$dl_csv <- shiny::downloadHandler(
      filename = function() download_name(prefix, meta(), "csv"),
      content = function(file) readr::write_csv(table(), file, na = "")
    )
  }
}


#' Whether R runs in WebAssembly (webR, e.g. a shinylive build)
#' @noRd
in_webr <- function() {
  identical(R.version$os, "emscripten")
}


#' Graphics devices for the plot downloads
#'
#' In WebAssembly the Cairo devices crash on text layout (Pango), so PNGs are
#' drawn with ragg and PDFs with the base `pdf()` device there.
#' @noRd
plot_devices <- function() {
  if (in_webr()) {
    list(
      png = getExportedValue("ragg", "agg_png"),
      pdf = grDevices::pdf
    )
  } else {
    list(png = "png", pdf = grDevices::cairo_pdf)
  }
}


#' Inputs for the figure size (empty = automatic)
#' @noRd
figure_inputs <- function(ns) {
  shiny::div(
    class = "figure-inputs",
    shiny::div(class = "options-subtitle", "Figure (empty = automatic)"),
    shiny::div(
      class = "figure-grid",
      shiny::numericInput(
        ns("fig_width"),
        "Width (in)",
        NA,
        min = 3,
        max = 40,
        step = 0.5,
        width = "100%"
      ),
      shiny::numericInput(
        ns("fig_height"),
        "Height (in)",
        NA,
        min = 2,
        max = 30,
        step = 0.5,
        width = "100%"
      )
    ),
    shiny::selectInput(
      ns("font_family"),
      "Font",
      choices = c("System sans-serif" = "", "Arial" = "Arial"),
      width = "100%"
    )
  )
}


#' Figure size from the inputs of [figure_inputs()], with automatic defaults
#'
#' @param input Module input
#' @param auto Reactive returning `list(width, height)` used for empty
#'   inputs, optionally with the font size `font` (default 12)
#' @return Reactive returning `list(width, height, font, family)`
#' @noRd
figure_size <- function(input, auto, debounce_ms = 500) {
  # typed sizes apply once typing pauses, not on every keystroke
  typed <- shiny::reactive(list(
    width = input$fig_width,
    height = input$fig_height
  ))
  if (debounce_ms > 0) {
    typed <- shiny::debounce(typed, debounce_ms)
  }
  shiny::reactive({
    valid <- function(x) is.numeric(x) && length(x) == 1 && !is.na(x) && x > 0
    a <- auto()
    t <- typed()
    list(
      width = if (valid(t$width)) t$width else a$width,
      height = if (valid(t$height)) t$height else a$height,
      font = a$font %||% 12,
      # the base pdf() device of WebAssembly builds knows Helvetica, which has
      # the metrics of Arial
      family = if (in_webr() && identical(input$font_family, "Arial")) {
        "Helvetica"
      } else {
        input$font_family %||% ""
      }
    )
  })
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
  stats::setNames(as.character(s$sid), s$sample_label)
}

#' Feature rows for the CSV export
#'
#' @description
#' Keeps the column names and order of the feature CSV, adds the short
#' sample label `sample_label` (see [compute_sample_label()]) after `pid` and
#' `sid` and turns the "Unspecified" level back into `NA`.
#' @param data Prepared feature table
#' @param highlight Optional sample ids; adds a logical `highlighted` column
#' @noRd
export_features <- function(data, highlight = NULL) {
  csv_columns <- names(feature_spec()$cols)
  out <- data |>
    dplyr::mutate(
      dplyr::across(
        dplyr::all_of(c(META_COLUMNS, DRUG_COLUMNS)),
        \(x) dplyr::na_if(as.character(x), NA_LEVEL)
      ),
      dplyr::across(dplyr::all_of(CLASS_COLUMNS), as.character),
      drug_name = as.character(.data$drug_name)
    ) |>
    dplyr::select(
      "pid",
      "sid",
      "sample_label",
      dplyr::any_of(setdiff(csv_columns, c("pid", "sid")))
    )
  if (length(highlight) > 0) {
    out$highlighted <- out$sid %in% highlight
  }
  out
}


#' Add the drug annotations (biological process) to per-drug results
#'
#' @param tbl Table with a `drug_name` column, e.g. from
#'   [differential_response()]
#' @param features Prepared feature table
#' @noRd
add_drug_annotations <- function(tbl, features) {
  annotations <- features |>
    dplyr::distinct(
      .data$drug_name,
      dplyr::across(dplyr::all_of(DRUG_COLUMNS))
    ) |>
    dplyr::mutate(drug_name = as.character(.data$drug_name))
  tbl |>
    dplyr::select(-dplyr::any_of(DRUG_COLUMNS)) |>
    dplyr::mutate(drug_name = as.character(.data$drug_name)) |>
    dplyr::left_join(annotations, by = "drug_name")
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
    options = list(
      pageLength = 10,
      scrollX = TRUE,
      dom = "ftip",
      language = list(search = "", searchPlaceholder = "Search")
    )
  ) |>
    DT::formatSignif(p_cols, digits = 2) |>
    DT::formatRound(setdiff(num, p_cols), digits = digits)
}


#' Apple-style segmented control (styled radio buttons)
#' @noRd
segmented_input <- function(id, choices, selected = NULL) {
  shiny::div(
    class = "segmented",
    shiny::radioButtons(
      id,
      NULL,
      choices = choices,
      selected = selected,
      inline = TRUE
    )
  )
}


#' Compact line of key figures shown under a card title
#'
#' @param ... Named values; names are the labels. A value may be a length-2
#'   list `list(value, caption)`.
#' @noRd
kpi_line <- function(...) {
  items <- list(...)
  shiny::div(
    class = "card-subtitle",
    purrr::imap(items, \(v, label) {
      value <- if (is.list(v)) v[[1]] else v
      caption <- if (is.list(v) && length(v) > 1) v[[2]]
      shiny::span(
        class = "kpi-item",
        label,
        shiny::strong(format_kpi(value)),
        if (!is.null(caption)) shiny::span(class = "kpi-caption", caption)
      )
    })
  )
}

#' @noRd
format_kpi <- function(x) {
  if (is.numeric(x) && length(x) == 1 && !is.na(x)) {
    if (x == round(x)) {
      format(x, big.mark = ",")
    } else {
      format(round(x, 2), nsmall = 2)
    }
  } else {
    as.character(x)
  }
}


#' Grouped choices for "Color by": metadata, drug annotations and metrics
#'
#' @param none Label of the "no color" option (value `""`), or `NULL`
#' @param meta Include metadata columns
#' @param metrics Metric columns to include
#' @param drug Include drug annotations (e.g. biological process)
#' @param classes Include response classes (e.g. norm logAUC percentile)
#' @noRd
color_choices <- function(
  none = "None",
  meta = TRUE,
  metrics = METRIC_COLUMNS,
  drug = TRUE,
  classes = TRUE
) {
  out <- list()
  if (!is.null(none)) {
    out[[none]] <- ""
  }
  if (meta) {
    out$Metadata <- meta_choices()
  }
  if (drug) {
    out$Drug <- stats::setNames(DRUG_COLUMNS, unname(DRUG_LABELS[DRUG_COLUMNS]))
  }
  if (length(metrics) || classes) {
    out$Metric <- c(
      metric_choices(metrics),
      if (classes) {
        stats::setNames(CLASS_COLUMNS, unname(CLASS_LABELS[CLASS_COLUMNS]))
      }
    )
  }
  out
}


#' Palette that suits a "Color by" column
#'
#' The named palette of the column if it has one, else the default
#' continuous palette for metrics and the default discrete one otherwise.
#' @noRd
default_palette <- function(column) {
  if (!nzchar(column %||% "")) {
    return(NULL)
  }
  if (!is.null(resolve_palette("auto", column))) {
    "auto"
  } else if (column %in% METRIC_COLUMNS) {
    "orange_violet"
  } else {
    "tol"
  }
}


#' Input whose value follows another input
#'
#' When `trigger` changes, the value of `value()` applies at once and is sent
#' to the input with `update()`; otherwise the user's choice applies. Outputs
#' that read the returned reactive instead of `input[[id]]` therefore render
#' once, rather than first with the stale value and again when the browser
#' echoes the update.
#'
#' @param input Module input
#' @param id Id of the following input
#' @param trigger Reactive whose change resets the input
#' @param value Function returning the new value, or `NULL` to keep it
#' @param update Function sending a value to the input
#' @param ignoreInit Skip the trigger's initial value
#' @return Reactive returning the effective value of the input
#' @noRd
follow_input <- function(input, id, trigger, value, update, ignoreInit = TRUE) {
  current <- shiny::reactiveVal(NULL)
  set <- function(v) {
    # the echo of a number may come back as an integer
    if (!isTRUE(all.equal(current(), v))) current(v)
  }
  # before outputs (priority 0), so they never see the stale value
  shiny::observeEvent(input[[id]], set(input[[id]]), priority = 100)
  shiny::observeEvent(
    trigger(),
    {
      v <- value()
      if (!is.null(v)) {
        set(v)
        update(v)
      }
    },
    ignoreInit = ignoreInit,
    priority = 100
  )
  shiny::reactive(current() %||% input[[id]])
}


#' Approximate height of one panel's plotting area in inches
#'
#' For spacing the significance brackets of [plot_distribution()]: the
#' figure height less the axis labels, split over the rows of facets that
#' `facet_wrap()` uses, less each row's strip.
#' @param height Figure height in inches
#' @param n_panels Number of panels (drugs)
#' @noRd
panel_height <- function(height, n_panels) {
  facets <- n_panels > 1
  rows <- if (facets) ggplot2::wrap_dims(n_panels)[1] else 1
  max((height - 0.9) / rows - if (facets) 0.25 else 0, 0.5)
}


#' Choices of the statistical test; each test names the summary it compares
#' @noRd
test_choices <- function() {
  c(
    "Wilcoxon rank sum (medians)" = "wilcox.test",
    "Welch t-test (means)" = "t.test"
  )
}

#' Choices of the unit of analysis
#' @noRd
unit_choices <- function() {
  c("Patient (median of samples)" = "patient", "Sample" = "sample")
}

#' Choices of the p-value adjustment
#' @noRd
padj_choices <- function() {
  c("Benjamini-Hochberg" = "BH", "Bonferroni" = "bonferroni", "None" = "none")
}

#' Column label of a group summary, e.g. "Median"
#' @noRd
center_label <- function(statistic) {
  statistic <- statistic %||% "mean"
  paste0(toupper(substring(statistic, 1, 1)), substring(statistic, 2))
}


#' Evaluate a reactive expression, turning a validation message into a
#' silent stop so that only the main plot shows it
#' @noRd
quiet <- function(expr) {
  tryCatch(expr, validation = function(e) shiny::req(FALSE))
}
