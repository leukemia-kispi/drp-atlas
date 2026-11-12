#' Distribution page
#'
#' @description
#' [plot_distribution()] in two modes: several drugs across the cohort, or
#' drugs compared between groups of samples with significance brackets
#' ([compare_groups()]).
#'
#' @param id Module id
#' @param cohort Reactive returning the filtered feature table
#' @param meta Reactive returning the dataset version row
#' @noRd
mod_distribution_ui <- function(id) {
  ns <- shiny::NS(id)
  bslib::layout_sidebar(
    fillable = TRUE,
    sidebar = bslib::sidebar(
      title = "Distribution",
      width = 300,
      shiny::radioButtons(
        ns("mode"),
        NULL,
        choices = c("Compare drugs" = "drugs", "Compare groups" = "groups"),
        inline = TRUE
      ),
      shiny::selectizeInput(
        ns("drugs"),
        "Drugs",
        choices = NULL,
        multiple = TRUE,
        options = list(
          placeholder = "Search drugs",
          plugins = list("remove_button")
        )
      ),
      shiny::selectInput(ns("metric"), "Metric", choices = metric_choices()),
      shiny::conditionalPanel(
        "input.mode == 'groups'",
        ns = ns,
        shiny::selectInput(ns("x"), "Group by", choices = meta_choices()),
        shiny::selectInput(
          ns("comparisons"),
          "Comparisons",
          choices = c(
            "All pairs" = "all",
            "Versus reference" = "reference",
            "None" = "none"
          )
        ),
        shiny::conditionalPanel(
          "input.comparisons == 'reference'",
          ns = ns,
          shiny::selectInput(ns("reference"), "Reference group", choices = NULL)
        ),
        bslib::accordion(
          open = FALSE,
          bslib::accordion_panel(
            "Test settings",
            icon = bsicons::bs_icon("sliders"),
            shiny::radioButtons(
              ns("test"),
              "Test",
              choices = c(
                "Wilcoxon rank sum" = "wilcox.test",
                "Welch t-test" = "t.test"
              )
            ),
            shiny::radioButtons(
              ns("unit"),
              "Unit of analysis",
              choices = c(
                "Patient (median of samples)" = "patient",
                "Sample" = "sample"
              )
            ),
            shiny::selectInput(
              ns("padj"),
              "p-value adjustment",
              choices = c(
                "Benjamini-Hochberg" = "BH",
                "Bonferroni" = "bonferroni",
                "None" = "none"
              )
            ),
            shiny::checkboxInput(
              ns("hide_ns"),
              "Hide non-significant brackets",
              TRUE
            )
          )
        )
      ),
      shiny::selectInput(
        ns("color"),
        "Color by",
        choices = c("None" = "", meta_choices())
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
      ),
      shiny::checkboxInput(ns("labels"), "Label highlighted samples", TRUE),
      shiny::checkboxInput(ns("boxplot"), "Box plot", TRUE)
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
        min_height = 420
      )
    ),
    shiny::conditionalPanel(
      "input.mode == 'groups'",
      ns = ns,
      bslib::card(
        bslib::card_header("Group comparisons"),
        DT::DTOutput(ns("stats"))
      )
    )
  )
}

#' Drugs selected by default when available
#' @noRd
DEFAULT_DRUGS <- c(
  "Venetoclax",
  "Navitoclax",
  "Dasatinib",
  "Bortezomib",
  "Idarubicin",
  "Dexamethasone"
)

mod_distribution_server <- function(id, cohort, meta) {
  shiny::moduleServer(id, function(input, output, session) {
    # choices depend on the dataset, not on the filters
    shiny::observe({
      f <- cohort()
      drugs <- levels(droplevels(f$drug_name))
      current <- shiny::isolate(input$drugs)
      selected <- if (length(current)) {
        intersect(current, drugs)
      } else {
        intersect(DEFAULT_DRUGS, drugs)
      }
      shiny::updateSelectizeInput(
        session,
        "drugs",
        choices = drugs,
        selected = selected,
        server = TRUE
      )
      shiny::updateSelectizeInput(
        session,
        "highlight",
        choices = sample_choices(f),
        selected = intersect(
          shiny::isolate(input$highlight),
          as.character(f$sid)
        ),
        server = TRUE
      )
    }) |>
      shiny::bindEvent(cohort())

    shiny::observe({
      lv <- levels(droplevels(cohort()[[input$x]]))
      shiny::updateSelectInput(
        session,
        "reference",
        choices = lv,
        selected = lv[1]
      )
    }) |>
      shiny::bindEvent(cohort(), input$x)

    group_mode <- shiny::reactive(input$mode == "groups")

    comparisons <- shiny::reactive({
      if (!group_mode() || input$comparisons == "none") {
        return(NULL)
      }
      if (input$comparisons == "all") {
        return("all")
      }
      shiny::req(input$reference)
      lv <- levels(droplevels(cohort()[[input$x]]))
      purrr::map(setdiff(lv, input$reference), \(l) c(input$reference, l))
    })

    selection <- shiny::reactive({
      shiny::validate(
        shiny::need(nrow(cohort()) > 0, "No samples match the cohort filters."),
        shiny::need(length(input$drugs) > 0, "Select at least one drug.")
      )
      if (group_mode()) {
        shiny::validate(shiny::need(
          length(input$drugs) <= 12,
          "Select at most 12 drugs to compare groups."
        ))
      }
      cohort() |> dplyr::filter(.data$drug_name %in% input$drugs)
    })

    stats <- shiny::reactive({
      cmp <- comparisons()
      if (is.null(cmp)) {
        return(NULL)
      }
      compare_groups(
        selection(),
        x = !!rlang::sym(input$x),
        metric = !!rlang::sym(input$metric),
        comparisons = if (identical(cmp, "all")) NULL else cmp,
        test = input$test,
        unit = input$unit,
        padj_method = input$padj
      )
    })

    plot <- shiny::reactive({
      x <- if (group_mode()) rlang::sym(input$x) else rlang::sym("drug_name")
      color <- if (nzchar(input$color)) {
        rlang::sym(input$color)
      } else if (group_mode()) {
        x
      }
      highlight <- as.integer(input$highlight)
      plot_distribution(
        selection(),
        .point_mask = sid %in% !!highlight,
        x = !!x,
        metric = !!rlang::sym(input$metric),
        color_fill = !!color,
        selected_labels = !!(if (isTRUE(input$labels)) TRUE),
        add_boxplot = input$boxplot,
        add_line = !group_mode() && length(highlight) > 0,
        stats = stats(),
        hide_ns = isTRUE(input$hide_ns)
      )
    })

    plot_size <- shiny::reactive({
      n <- if (group_mode()) length(input$drugs) else 1
      list(
        width = if (group_mode()) {
          2 + 2.6 * min(n, 3)
        } else {
          min(max(6, 0.35 * length(input$drugs) + 3), 14)
        },
        height = if (group_mode()) 3.4 * ceiling(n / 3) else 4.5
      )
    })

    output$title <- shiny::renderText({
      if (group_mode()) {
        sprintf(
          "%s by %s",
          column_label(input$metric),
          tolower(column_label(input$x))
        )
      } else {
        sprintf("%s across the cohort", column_label(input$metric))
      }
    })

    output$plot <- ggiraph::renderGirafe({
      size <- plot_size()
      as_girafe(plot(), width = size$width, height = size$height)
    })

    output$stats <- DT::renderDT({
      s <- stats()
      shiny::validate(shiny::need(
        !is.null(s) && nrow(s) > 0,
        "No comparisons."
      ))
      s |>
        dplyr::rename(
          Drug = "drug_name",
          `Group 1` = "group1",
          `Group 2` = "group2",
          `Median 1` = "median1",
          `Median 2` = "median2",
          p = "p_value",
          `adj. p` = "adj_p_value",
          ` ` = "p_signif"
        ) |>
        stats_table()
    })

    register_downloads(
      output,
      plot = plot,
      meta = meta,
      prefix = "distribution",
      table = shiny::reactive(stats() %||% selection()),
      width = 10,
      height = 5.5
    )
  })
}
