#' Rank scatter page
#'
#' @description
#' [plot_scatter()] of a metric against its percentile rank, either for one
#' sample across all drugs or for one drug across all samples. Clicking a
#' point switches to the other view (drug -> that drug across samples,
#' sample -> that sample across drugs).
#'
#' @param id Module id
#' @param features Reactive returning the full feature table of the dataset
#' @param cohort Reactive returning the filtered feature table
#' @param meta Reactive returning the dataset version row
#' @noRd
mod_rank_ui <- function(id) {
  ns <- shiny::NS(id)
  bslib::layout_sidebar(
    fillable = TRUE,
    border = FALSE,
    bg = "transparent",
    fg = "#1d1d1f",
    class = "page-layout",
    sidebar = bslib::sidebar(
      width = 300,
      class = "page-sidebar",
      segmented_input(
        ns("mode"),
        c("Sample" = "sample", "Drug" = "drug")
      ),
      shiny::conditionalPanel(
        "input.mode == 'sample'",
        ns = ns,
        shiny::selectizeInput(
          ns("sample"),
          "Sample",
          choices = NULL,
          options = list(placeholder = "Search samples")
        ),
        shiny::selectInput(
          ns("color_sample"),
          "Color by",
          choices = color_choices(none = "Response (quadrant)", meta = FALSE)
        )
      ),
      shiny::conditionalPanel(
        "input.mode == 'drug'",
        ns = ns,
        shiny::selectizeInput(
          ns("drug"),
          "Drug",
          choices = NULL,
          options = list(placeholder = "Search drugs")
        ),
        shiny::selectInput(
          ns("color"),
          "Color by",
          choices = color_choices(none = NULL, drug = FALSE),
          selected = "norm_logAUC"
        ),
        shiny::selectizeInput(
          ns("highlight"),
          "Highlight samples",
          choices = NULL,
          multiple = TRUE,
          options = list(
            placeholder = "Search samples",
            plugins = list("remove_button")
          )
        )
      ),
      shiny::selectInput(
        ns("metric"),
        "Metric",
        choices = metric_choices(c("norm_logAUC", "logEC50"))
      ),
      shiny::conditionalPanel(
        "input.mode == 'drug' || input.color_sample != ''",
        ns = ns,
        shiny::selectInput(
          ns("palette"),
          "Palette",
          choices = palette_choices(),
          selected = "orange_violet"
        )
      ),
      bslib::accordion(
        open = FALSE,
        class = "options-accordion",
        bslib::accordion_panel(
          "Options",
          icon = bsicons::bs_icon("sliders"),
          shiny::radioButtons(
            ns("reference"),
            "Rank against",
            choices = c(
              "Full dataset" = "dataset",
              "Filtered cohort" = "cohort"
            )
          ),
          shiny::numericInput(
            ns("qx"),
            "Rank threshold",
            value = 0.25,
            min = 0,
            max = 1,
            step = 0.01
          ),
          shiny::numericInput(
            ns("qy"),
            "Metric threshold",
            value = 0.5,
            step = 0.01
          ),
          figure_inputs(ns)
        )
      )
    ),
    bslib::card(
      full_screen = TRUE,
      bslib::card_header(
        class = "d-flex justify-content-between align-items-start gap-3",
        shiny::div(
          shiny::textOutput(ns("title"), inline = TRUE),
          shiny::uiOutput(ns("summary"))
        ),
        download_buttons(ns, table = TRUE)
      ),
      bslib::card_body(
        ggiraph::girafeOutput(ns("plot"), height = "100%"),
        min_height = 440
      ),
      bslib::card_footer(shiny::textOutput(ns("hint"), inline = TRUE))
    ),
    bslib::accordion(
      open = FALSE,
      class = "stats-accordion",
      bslib::accordion_panel(
        shiny::textOutput(ns("table_title"), inline = TRUE),
        value = "table",
        icon = bsicons::bs_icon("table"),
        DT::DTOutput(ns("table"))
      )
    )
  )
}

mod_rank_server <- function(id, features, cohort, meta) {
  shiny::moduleServer(id, function(input, output, session) {
    shiny::observe({
      f <- cohort()
      samples <- sample_choices(f)
      drugs <- levels(droplevels(f$drug_name))
      keep_sample <- intersect(shiny::isolate(input$sample), samples)
      keep_drug <- intersect(shiny::isolate(input$drug), drugs)
      shiny::updateSelectizeInput(
        session,
        "sample",
        choices = samples,
        server = TRUE,
        selected = if (length(keep_sample)) keep_sample else samples[1]
      )
      shiny::updateSelectizeInput(
        session,
        "drug",
        choices = drugs,
        server = TRUE,
        selected = if (length(keep_drug)) {
          keep_drug
        } else if ("Venetoclax" %in% drugs) {
          "Venetoclax"
        } else {
          drugs[1]
        }
      )
      shiny::updateSelectizeInput(
        session,
        "highlight",
        choices = samples,
        server = TRUE,
        selected = intersect(shiny::isolate(input$highlight), samples)
      )
    }) |>
      shiny::bindEvent(cohort())

    # adapt the metric threshold to the range of the selected metric
    qy <- follow_input(
      input,
      "qy",
      trigger = shiny::reactive(list(features(), input$metric)),
      value = \() {
        shiny::req(input$metric)
        if (input$metric == "norm_logAUC") {
          0.5
        } else {
          round(stats::median(features()[[input$metric]], na.rm = TRUE), 1)
        }
      },
      update = \(v) {
        rng <- range(features()[[input$metric]], na.rm = TRUE)
        shiny::updateNumericInput(
          session,
          "qy",
          label = sprintf("%s threshold", column_label(input$metric)),
          min = floor(rng[1]),
          max = ceiling(rng[2]),
          value = v
        )
      },
      ignoreInit = FALSE
    )

    # rank of the metric against the selected reference
    ranked <- shiny::reactive({
      metric <- rlang::sym(input$metric)
      if (input$reference == "dataset") {
        # the dataset ranks (rank_norm_logAUC, rank_logEC50) were computed on
        # the full dataset
        ref <- features()
        ref$rank <- ref[[paste0("rank_", input$metric)]]
        ref |> dplyr::filter(.data$sid %in% cohort()$sid)
      } else {
        calculate_rank(cohort(), !!metric, name = "rank")
      }
    })

    sample_mode <- shiny::reactive(input$mode == "sample")

    # the palette follows "Color by": named palette, else continuous/discrete
    palette <- follow_input(
      input,
      "palette",
      trigger = shiny::reactive(list(input$color, input$color_sample)),
      value = \() {
        default_palette(if (sample_mode()) input$color_sample else input$color)
      },
      update = \(v) shiny::updateSelectInput(session, "palette", selected = v)
    )

    plot <- shiny::reactive({
      shiny::req(qy())
      shiny::validate(shiny::need(
        nrow(cohort()) > 0,
        "No samples match the cohort filters."
      ))
      metric <- rlang::sym(input$metric)
      quartile <- list(x = input$qx, y = qy())
      ylimits <- if (input$metric == "norm_logAUC") c(0, 1)
      if (sample_mode()) {
        shiny::req(input$sample)
        sid_sel <- as.integer(input$sample)
        plot_scatter(
          base_size = fig()$font,
          base_family = fig()$family,
          ranked(),
          .point_mask = sid == !!sid_sel,
          x = rank,
          y = !!metric,
          color_fill = !!(if (nzchar(input$color_sample %||% "")) {
            rlang::sym(input$color_sample)
          }),
          palette = if (nzchar(input$color_sample %||% "")) palette(),
          label = drug_name,
          selected_labels = rank < !!input$qx & !!metric < !!qy(),
          data_id = drug_name,
          tooltip = drug_name,
          quartile = quartile,
          ylimits = ylimits
        ) +
          ggplot2::labs(x = sprintf("rank %s", column_label(input$metric)))
      } else {
        shiny::req(input$drug)
        highlight <- as.integer(input$highlight)
        plot_scatter(
          base_size = fig()$font,
          base_family = fig()$family,
          ranked(),
          .point_mask = drug_name == !!input$drug,
          .selected_mask = sid %in% !!highlight,
          x = rank,
          y = !!metric,
          color_fill = !!rlang::sym(input$color),
          palette = palette(),
          label = sample_label,
          selected_labels = sid %in% !!highlight,
          data_id = sid,
          tooltip = sample_descriptor,
          quartile = quartile,
          ylimits = ylimits
        ) +
          ggplot2::labs(x = sprintf("rank %s", column_label(input$metric)))
      }
    })

    fig <- figure_size(input, shiny::reactive(list(width = 6.5, height = 4)))

    output$plot <- ggiraph::renderGirafe(as_girafe(
      plot() + theme_app(),
      width = fig()$width,
      height = fig()$height,
      selection = "single"
    ))

    # click: drug -> drug view highlighting this sample; sample -> sample view
    shiny::observe({
      sel <- input$plot_selected
      shiny::req(length(sel) == 1)
      if (sample_mode()) {
        shiny::updateSelectizeInput(
          session,
          "highlight",
          selected = input$sample
        )
        shiny::updateSelectizeInput(session, "drug", selected = sel)
        shiny::updateRadioButtons(session, "mode", selected = "drug")
      } else {
        shiny::updateSelectizeInput(session, "sample", selected = sel)
        shiny::updateRadioButtons(session, "mode", selected = "sample")
      }
    }) |>
      shiny::bindEvent(input$plot_selected)

    output$title <- shiny::renderText(quiet({
      if (sample_mode()) {
        s <- sample_table(cohort())
        sprintf(
          "%s across drugs",
          s$sample_descriptor[as.character(s$sid) == input$sample][1]
        )
      } else {
        sprintf("%s across samples", input$drug)
      }
    }))
    output$hint <- shiny::renderText(quiet({
      if (sample_mode()) {
        "Click a drug to see it across samples."
      } else {
        "Click a sample to see its response to all drugs."
      }
    }))

    # rank_<metric> is the dataset-wide rank; ranks within the filtered
    # cohort get their own name
    rank_column <- shiny::reactive({
      paste0("rank_", input$metric, if (input$reference == "cohort") "_cohort")
    })

    # values of the plot with the dataset's column names (CSV export)
    export <- shiny::reactive({
      shiny::req(input$qx, qy())
      metric <- input$metric
      d <- if (sample_mode()) {
        dplyr::filter(ranked(), .data$sid == as.integer(input$sample))
      } else {
        dplyr::filter(ranked(), .data$drug_name == input$drug)
      }
      d <- dplyr::filter(d, !is.na(.data[[metric]]))
      rank_name <- rank_column()
      d |>
        dplyr::select(-dplyr::any_of(METRIC_COLUMNS)) |>
        export_features() |>
        dplyr::mutate(
          "{metric}" := d[[metric]],
          "{rank_name}" := d$rank,
          sensitive = d$rank < input$qx & d[[metric]] < qy()
        ) |>
        dplyr::arrange(.data[[rank_name]])
    })

    # on-screen table
    table <- shiny::reactive({
      e <- export()
      metric <- input$metric
      first <- if (sample_mode()) {
        list(Drug = e$drug_name)
      } else {
        list(Sample = e$sample_label)
      }
      tibble::tibble(
        !!!first,
        "{column_label(metric)}" := e[[metric]],
        Rank = e[[rank_column()]],
        Sensitive = e$sensitive
      )
    })
    output$table_title <- shiny::renderText(quiet(
      if (sample_mode()) {
        "Drugs ranked for this sample"
      } else {
        "Samples ranked for this drug"
      }
    ))
    output$table <- DT::renderDT(quiet(stats_table(table())))

    output$summary <- shiny::renderUI(quiet({
      t <- table()
      unit <- if (sample_mode()) "drugs" else "samples"
      kpis <- list(
        Tested = list(nrow(t), unit),
        Sensitive = list(sum(t$Sensitive), "below both thresholds"),
        `Median rank` = round(stats::median(t$Rank), 2)
      )
      if (!sample_mode() && length(input$highlight) > 0) {
        s <- sample_table(cohort())
        idx <- match(input$highlight, as.character(s$sid))
        ranks <- t$Rank[match(s$sample_label[idx], t$Sample)]
        kpis$`Highlighted rank` <- list(
          paste(round(ranks, 2), collapse = " / "),
          paste(s$sample_label[idx], collapse = " / ")
        )
      }
      rlang::exec(kpi_line, !!!kpis)
    }))

    register_downloads(
      output,
      plot = plot,
      meta = meta,
      prefix = "rank_scatter",
      table = export,
      size = fig
    )
  })
}
