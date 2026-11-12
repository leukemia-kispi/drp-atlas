#' Cohort filter module
#'
#' @description
#' One collapsible checkbox group per metadata column, with sample counts.
#' All levels are selected initially and after a dataset change.
#'
#' @param id Module id
#' @param features Reactive returning the prepared feature table
#' @param debounce_ms Delay before a filter change is applied (0 disables)
#'
#' @return The server returns a list of reactives: `filters` (named list of
#' selected levels) and `cohort` (the filtered feature table).
#' @noRd
mod_filters_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::div(
      class = "d-flex justify-content-between align-items-baseline",
      shiny::span(class = "fw-semibold", "Cohort"),
      shiny::actionLink(ns("reset"), "Reset", class = "small")
    ),
    shiny::uiOutput(ns("summary")),
    shiny::uiOutput(ns("groups"))
  )
}

mod_filters_server <- function(id, features, debounce_ms = 250) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    samples <- shiny::reactive(sample_table(features()))

    output$groups <- shiny::renderUI({
      input$reset
      s <- samples()
      panels <- purrr::map(META_COLUMNS, \(col) {
        counts <- table(s[[col]])
        counts <- counts[counts > 0]
        bslib::accordion_panel(
          title = META_LABELS[[col]],
          value = col,
          shiny::div(
            class = "filter-actions",
            shiny::actionLink(ns(paste0("all_", col)), "All"),
            shiny::actionLink(ns(paste0("none_", col)), "None")
          ),
          shiny::checkboxGroupInput(
            ns(col),
            label = NULL,
            choiceNames = purrr::map2(
              names(counts),
              as.integer(counts),
              \(lv, n) {
                shiny::span(
                  lv,
                  shiny::tags$small(class = "text-body-secondary ms-1", n)
                )
              }
            ),
            choiceValues = names(counts),
            selected = names(counts)
          )
        )
      })
      bslib::accordion(
        !!!panels,
        id = ns("accordion"),
        open = "diagnosis",
        class = "filter-accordion"
      )
    })

    purrr::walk(META_COLUMNS, \(col) {
      shiny::observeEvent(input[[paste0("all_", col)]], {
        lv <- levels(droplevels(samples()[[col]]))
        shiny::updateCheckboxGroupInput(session, col, selected = lv)
      })
      shiny::observeEvent(input[[paste0("none_", col)]], {
        shiny::updateCheckboxGroupInput(session, col, selected = character())
      })
    })

    # A column filters only once its checkboxes are bound on the client;
    # afterwards an empty selection means "no samples".
    filters <- shiny::reactive({
      bound <- intersect(META_COLUMNS, names(input))
      stats::setNames(
        purrr::map(bound, \(col) input[[col]] %||% character()),
        bound
      )
    })
    if (debounce_ms > 0) {
      # avoid re-rendering all plots while several boxes are being clicked
      filters <- shiny::debounce(filters, debounce_ms)
    }

    cohort <- shiny::reactive(filter_features(features(), filters()))

    output$summary <- shiny::renderUI({
      c <- cohort()
      shiny::p(
        class = "small text-body-secondary mb-2",
        sprintf(
          "%s samples \u00b7 %s patients \u00b7 %s drugs",
          dplyr::n_distinct(c$sid),
          dplyr::n_distinct(c$pid),
          dplyr::n_distinct(c$drug_name)
        )
      )
    })

    list(filters = filters, cohort = cohort)
  })
}
