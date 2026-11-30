#' Cohort filter module
#'
#' @description
#' One collapsible checkbox group per metadata column, with sample counts,
#' shown in a sidebar that is closed by default. Active filters are
#' summarized as removable chips above every page.
#'
#' @param id Module id
#' @param features Reactive returning the prepared feature table
#' @param debounce_ms Delay before a filter change is applied (0 disables)
#'
#' @return The server returns a list of reactives: `filters` (named list of
#' selected levels), `cohort` (the filtered feature table) and `label`
#' (short cohort description for the navbar).
#' @noRd
mod_filters_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::div(
      class = "d-flex justify-content-between align-items-baseline mb-2",
      shiny::span(class = "sidebar-title", "Cohort"),
      shiny::actionLink(ns("reset"), "Reset all", class = "small")
    ),
    shiny::uiOutput(ns("groups"))
  )
}

#' Chips of the active filters
#' @noRd
mod_filters_chips_ui <- function(id) {
  shiny::uiOutput(shiny::NS(id, "chips"), class = "chip-bar")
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
              \(lv, n) shiny::span(lv, shiny::tags$small(class = "count", n))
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

    select_all <- function(col) {
      lv <- levels(droplevels(samples()[[col]]))
      shiny::updateCheckboxGroupInput(session, col, selected = lv)
    }
    purrr::walk(META_COLUMNS, \(col) {
      shiny::observeEvent(input[[paste0("all_", col)]], select_all(col))
      shiny::observeEvent(input[[paste0("none_", col)]], {
        shiny::updateCheckboxGroupInput(session, col, selected = character())
      })
    })
    # chip removal sends the column name
    shiny::observeEvent(input$clear, select_all(input$clear))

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

    # Every view re-renders when the cohort changes, so it only changes when
    # the dataset or the set of samples does, not when the filters fire with
    # the same result (e.g. when the checkboxes bind, or on "Reset all").
    current <- shiny::reactiveVal(NULL)
    last_features <- NULL
    shiny::observe(
      {
        f <- features()
        new <- filter_features(f, filters())
        old <- shiny::isolate(current())
        if (
          is.null(old) ||
            !identical(f, last_features) ||
            !identical(new$sid, old$sid)
        ) {
          last_features <<- f
          current(new)
        }
      },
      priority = 100
    )
    cohort <- shiny::reactive(
      current() %||% filter_features(features(), filters())
    )

    active <- shiny::reactive({
      s <- samples()
      f <- filters()
      purrr::compact(purrr::map(names(f), \(col) {
        lv <- levels(droplevels(s[[col]]))
        sel <- intersect(lv, f[[col]])
        if (length(sel) == length(lv)) {
          return(NULL)
        }
        text <- if (length(sel) == 0) {
          "none"
        } else if (length(sel) <= 2) {
          paste(sel, collapse = ", ")
        } else {
          sprintf("%d of %d", length(sel), length(lv))
        }
        list(col = col, text = sprintf("%s: %s", META_LABELS[[col]], text))
      }))
    })

    output$chips <- shiny::renderUI({
      chips <- active()
      if (length(chips) == 0) {
        return(shiny::span(
          class = "chip chip-muted",
          "Cohort: all samples. Use the cohort button to filter."
        ))
      }
      purrr::map(chips, \(chip) {
        shiny::tags$button(
          type = "button",
          class = "chip",
          title = "Remove filter",
          onclick = sprintf(
            "Shiny.setInputValue('%s', '%s', {priority: 'event'})",
            ns("clear"),
            chip$col
          ),
          chip$text,
          bsicons::bs_icon("x", class = "chip-x")
        )
      })
    })

    label <- shiny::reactive({
      n <- dplyr::n_distinct(cohort()$sid)
      total <- nrow(samples())
      if (n == total) {
        sprintf("Cohort: all %s samples", format(total, big.mark = ","))
      } else {
        sprintf(
          "Cohort: %s of %s samples",
          format(n, big.mark = ","),
          format(total, big.mark = ",")
        )
      }
    })

    list(
      filters = filters,
      cohort = cohort,
      label = label,
      n_active = shiny::reactive(length(active()))
    )
  })
}
