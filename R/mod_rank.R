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
    sidebar = bslib::sidebar(
      title = "Rank scatter",
      width = 300,
      shiny::radioButtons(
        ns("mode"),
        NULL,
        choices = c("One sample" = "sample", "One drug" = "drug"),
        inline = TRUE
      ),
      shiny::conditionalPanel(
        "input.mode == 'sample'",
        ns = ns,
        shiny::selectizeInput(
          ns("sample"),
          "Sample",
          choices = NULL,
          options = list(placeholder = "Search samples")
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
        shiny::selectInput(ns("color"), "Color by", choices = meta_choices()),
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
      shiny::radioButtons(
        ns("reference"),
        "Rank against",
        choices = c("Full dataset" = "dataset", "Filtered cohort" = "cohort")
      ),
      shiny::sliderInput(
        ns("qx"),
        "Rank threshold",
        min = 0,
        max = 1,
        value = 0.25,
        step = 0.05
      ),
      shiny::sliderInput(
        ns("qy"),
        "Metric threshold",
        min = 0,
        max = 1,
        value = 0.5,
        step = 0.05
      )
    ),
    bslib::card(
      full_screen = TRUE,
      bslib::card_header(
        class = "d-flex justify-content-between align-items-center",
        shiny::textOutput(ns("title"), inline = TRUE),
        download_buttons(ns, table = TRUE)
      ),
      bslib::card_body(
        ggiraph::girafeOutput(ns("plot"), height = "100%"),
        min_height = 440
      ),
      bslib::card_footer(
        class = "small text-body-secondary",
        shiny::textOutput(ns("hint"), inline = TRUE)
      )
    ),
    bslib::card(
      bslib::card_header(shiny::textOutput(ns("table_title"), inline = TRUE)),
      DT::DTOutput(ns("table"))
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
    shiny::observe({
      values <- features()[[input$metric]]
      rng <- range(values, na.rm = TRUE)
      default <- if (input$metric == "norm_logAUC") {
        0.5
      } else {
        round(stats::median(values, na.rm = TRUE), 1)
      }
      shiny::updateSliderInput(
        session,
        "qy",
        label = sprintf("%s threshold", column_label(input$metric)),
        min = floor(rng[1]),
        max = ceiling(rng[2]),
        value = default
      )
    }) |>
      shiny::bindEvent(features(), input$metric)

    # rank of the metric against the selected reference
    ranked <- shiny::reactive({
      metric <- rlang::sym(input$metric)
      if (input$reference == "dataset") {
        # the exported rank_norm_logAUC was computed on the full dataset
        ref <- if (input$metric == "norm_logAUC") {
          features()
        } else {
          calculate_rank(features(), !!metric, name = "rank")
        }
        if (input$metric == "norm_logAUC") {
          ref$rank <- ref$rank_norm_logAUC
        }
        ref |> dplyr::filter(.data$sid %in% cohort()$sid)
      } else {
        calculate_rank(cohort(), !!metric, name = "rank")
      }
    })

    sample_mode <- shiny::reactive(input$mode == "sample")

    plot <- shiny::reactive({
      shiny::req(input$qy)
      shiny::validate(shiny::need(
        nrow(cohort()) > 0,
        "No samples match the cohort filters."
      ))
      metric <- rlang::sym(input$metric)
      quartile <- list(x = input$qx, y = input$qy)
      ylimits <- if (input$metric == "norm_logAUC") c(0, 1)
      if (sample_mode()) {
        shiny::req(input$sample)
        sid_sel <- as.integer(input$sample)
        plot_scatter(
          ranked(),
          .point_mask = sid == !!sid_sel,
          x = rank,
          y = !!metric,
          label = drug_name,
          selected_labels = rank < !!input$qx & !!metric < !!input$qy,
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
          ranked(),
          .point_mask = drug_name == !!input$drug,
          .selected_mask = sid %in% !!highlight,
          x = rank,
          y = !!metric,
          color_fill = !!rlang::sym(input$color),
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

    output$plot <- ggiraph::renderGirafe(as_girafe(
      plot(),
      width = 7.5,
      height = 4.8,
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

    output$title <- shiny::renderText({
      if (sample_mode()) {
        s <- sample_table(cohort())
        sprintf(
          "%s across drugs",
          s$sample_descriptor[as.character(s$sid) == input$sample][1]
        )
      } else {
        sprintf("%s across samples", input$drug)
      }
    })
    output$hint <- shiny::renderText({
      if (sample_mode()) {
        "Labelled: drugs below both thresholds (strong and relatively strong response). Click a drug to see it across samples."
      } else {
        "Click a sample to see its response to all drugs."
      }
    })

    table <- shiny::reactive({
      shiny::req(input$qx, input$qy)
      metric <- input$metric
      if (sample_mode()) {
        ranked() |>
          dplyr::filter(
            .data$sid == as.integer(input$sample),
            !is.na(.data[[metric]])
          ) |>
          dplyr::transmute(
            Drug = as.character(.data$drug_name),
            "{column_label(metric)}" := .data[[metric]],
            Rank = .data$rank,
            Sensitive = .data$rank < input$qx & .data[[metric]] < input$qy
          ) |>
          dplyr::arrange(.data$Rank)
      } else {
        ranked() |>
          dplyr::filter(
            .data$drug_name == input$drug,
            !is.na(.data[[metric]])
          ) |>
          dplyr::transmute(
            Sample = .data$sample_descriptor,
            "{column_label(metric)}" := .data[[metric]],
            Rank = .data$rank,
            Sensitive = .data$rank < input$qx & .data[[metric]] < input$qy
          ) |>
          dplyr::arrange(.data$Rank)
      }
    })
    output$table_title <- shiny::renderText(
      if (sample_mode()) {
        "Drugs ranked for this sample"
      } else {
        "Samples ranked for this drug"
      }
    )
    output$table <- DT::renderDT(stats_table(table()))

    register_downloads(
      output,
      plot = plot,
      meta = meta,
      prefix = "rank_scatter",
      table = table,
      width = 9,
      height = 6
    )
  })
}
