#' Dataset version module
#'
#' @description
#' Navbar pill showing the selected version of the feature table; clicking
#' it opens a popover to switch versions and see their provenance (release
#' notes, checksum, counts).
#'
#' @param id Module id
#' @param versions Result of [list_feature_versions()]
#' @param board A pins board (see [board_features()])
#'
#' @return The server returns a list of reactives: `features` (prepared
#' feature table) and `meta` (one-row tibble describing the version).
#' @noRd
mod_data_ui <- function(id, versions) {
  ns <- shiny::NS(id)
  choices <- stats::setNames(
    versions$pin_version,
    sprintf(
      "v%s%s",
      versions$version,
      ifelse(seq_len(nrow(versions)) == 1, " (latest)", "")
    )
  )
  bslib::popover(
    shiny::tags$button(
      type = "button",
      class = "btn btn-pill",
      bsicons::bs_icon("database"),
      shiny::textOutput(ns("label"), inline = TRUE)
    ),
    shiny::selectInput(
      ns("version"),
      "Dataset version",
      choices = choices,
      width = "100%"
    ),
    shiny::uiOutput(ns("provenance")),
    title = "Dataset",
    placement = "bottom"
  )
}

mod_data_server <- function(
  id,
  board,
  versions = list_feature_versions(board)
) {
  shiny::moduleServer(id, function(input, output, session) {
    # the select lives in a popover and is only bound once it is opened
    version <- shiny::reactive(input$version %||% versions$pin_version[1])

    meta <- shiny::reactive(versions[versions$pin_version == version(), ])

    features <- shiny::reactive({
      shiny::withProgress(message = "Loading dataset", {
        load_features(version(), board = board)
      })
    }) |>
      shiny::bindCache(version(), cache = "app")

    output$label <- shiny::renderText(sprintf("v%s", meta()$version))
    shiny::outputOptions(output, "label", suspendWhenHidden = FALSE)

    output$provenance <- shiny::renderUI({
      m <- meta()
      shiny::div(
        class = "provenance",
        shiny::p(m$notes),
        shiny::tags$dl(
          shiny::tags$dt("Released"),
          shiny::tags$dd(format(m$created, "%Y-%m-%d")),
          shiny::tags$dt("SHA-256"),
          shiny::tags$dd(
            class = "font-monospace",
            title = m$sha256,
            substr(m$sha256, 1, 12)
          ),
          shiny::tags$dt("Rows"),
          shiny::tags$dd(format(m$n_rows, big.mark = ",")),
          shiny::tags$dt("Samples"),
          shiny::tags$dd(format(m$n_samples, big.mark = ","))
        )
      )
    })

    list(features = features, meta = meta)
  })
}
