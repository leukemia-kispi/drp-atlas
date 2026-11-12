#' Dataset version module
#'
#' @description
#' Select a version of the feature table from the board and show its
#' provenance (release notes, checksum, counts).
#'
#' @param id Module id
#' @param board A pins board (see [board_features()])
#'
#' @return The server returns a list of reactives: `features` (prepared
#' feature table) and `meta` (one-row tibble describing the version).
#' @noRd
mod_data_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::selectInput(
      ns("version"),
      "Dataset version",
      choices = NULL,
      width = "100%"
    ),
    shiny::uiOutput(ns("provenance"))
  )
}

mod_data_server <- function(id, board) {
  shiny::moduleServer(id, function(input, output, session) {
    versions <- list_feature_versions(board)

    shiny::updateSelectInput(
      session,
      "version",
      choices = stats::setNames(
        versions$pin_version,
        sprintf(
          "v%s%s",
          versions$version,
          ifelse(seq_len(nrow(versions)) == 1, " (latest)", "")
        )
      ),
      selected = versions$pin_version[1]
    )

    meta <- shiny::reactive({
      shiny::req(input$version)
      versions[versions$pin_version == input$version, ]
    })

    features <- shiny::reactive({
      shiny::req(input$version)
      shiny::withProgress(message = "Loading dataset", {
        load_features(input$version, board = board)
      })
    }) |>
      shiny::bindCache(input$version, cache = "app")

    output$provenance <- shiny::renderUI({
      m <- meta()
      shiny::div(
        class = "provenance small text-body-secondary",
        shiny::p(class = "mb-1", m$notes),
        shiny::tags$dl(
          class = "row mb-0",
          shiny::tags$dt(class = "col-5 fw-normal", "Released"),
          shiny::tags$dd(class = "col-7 mb-0", format(m$created, "%Y-%m-%d")),
          shiny::tags$dt(class = "col-5 fw-normal", "SHA-256"),
          shiny::tags$dd(
            class = "col-7 mb-0 font-monospace",
            title = m$sha256,
            substr(m$sha256, 1, 12)
          ),
          shiny::tags$dt(class = "col-5 fw-normal", "Rows"),
          shiny::tags$dd(class = "col-7 mb-0", format(m$n_rows, big.mark = ","))
        )
      )
    })

    list(features = features, meta = meta)
  })
}
