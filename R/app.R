#' Run the DRP explorer
#'
#' @description
#' Launch the Shiny app. The dataset versions are read from the pins board
#' resolved by [board_features()].
#'
#' @param board_path Path to the board folder; see [board_features()]
#' @param ... Passed to \link[shiny]{shinyApp} `options`, e.g. `port`
#'
#' @return A \link[shiny]{shinyApp} object
#' @export
#'
#' @examplesIf interactive()
#' run_app()
run_app <- function(board_path = NULL, ...) {
  board <- board_features(board_path)
  shiny::addResourcePath("drpdash", system.file("app/www", package = "drpdash"))
  shiny::shinyApp(
    ui = app_ui,
    server = app_server(board),
    options = list(...)
  )
}


#' bslib theme of the app
#' @noRd
app_theme <- function() {
  bslib::bs_theme(
    version = 5,
    preset = "shiny",
    primary = "#3F7E9B",
    secondary = "#5c636a",
    danger = "#C25539",
    base_font = bslib::font_collection(
      bslib::font_google("Inter", local = FALSE),
      "system-ui",
      "-apple-system",
      "Segoe UI",
      "sans-serif"
    ),
    "navbar-bg" = "#ffffff",
    "card-border-radius" = "0.75rem"
  )
}


#' App UI
#' @noRd
app_ui <- function(request) {
  bslib::page_navbar(
    title = shiny::span(
      bsicons::bs_icon("capsule", class = "text-primary me-1"),
      "DRP Explorer"
    ),
    window_title = "DRP Explorer",
    theme = app_theme(),
    fillable = TRUE,
    header = shiny::tags$head(
      shiny::tags$link(rel = "stylesheet", href = "drpdash/styles.css")
    ),
    sidebar = bslib::sidebar(
      width = 290,
      id = "global",
      mod_data_ui("data"),
      shiny::hr(class = "my-2"),
      mod_filters_ui("filters")
    ),
    bslib::nav_panel(
      "Distribution",
      icon = bsicons::bs_icon("bar-chart-steps"),
      mod_distribution_ui("distribution")
    ),
    bslib::nav_panel(
      "Volcano",
      icon = bsicons::bs_icon("radioactive"),
      mod_volcano_ui("volcano")
    ),
    bslib::nav_panel(
      "Rank scatter",
      icon = bsicons::bs_icon("crosshair"),
      mod_rank_ui("rank")
    ),
    bslib::nav_spacer(),
    bslib::nav_item(shiny::uiOutput("version_badge")),
    bslib::nav_menu(
      title = "About",
      align = "right",
      icon = bsicons::bs_icon("info-circle"),
      bslib::nav_item(
        shiny::div(
          class = "px-3 py-2 small about",
          shiny::p(shiny::strong("Metrics")),
          shiny::tags$dl(
            shiny::tags$dt("norm logAUC"),
            shiny::tags$dd(
              "Normalized log area under the dose-response curve. Lower values mean a stronger response."
            ),
            shiny::tags$dt("rank norm logAUC"),
            shiny::tags$dd(
              "Percentile rank of the sample among all samples tested with the same drug."
            ),
            shiny::tags$dt("logEC50"),
            shiny::tags$dd(
              "Log half-maximal effective concentration, capped at 6 when half-maximal response is not reached."
            )
          ),
          shiny::p(
            class = "mb-0 text-body-secondary",
            "Repeated sample x drug measurements are collapsed to their median."
          )
        )
      )
    )
  )
}


#' App server
#' @noRd
app_server <- function(board) {
  function(input, output, session) {
    data <- mod_data_server("data", board)
    cohort <- mod_filters_server("filters", data$features)$cohort

    output$version_badge <- shiny::renderUI({
      m <- data$meta()
      shiny::span(
        class = "badge rounded-pill text-bg-light border version-badge",
        title = paste("SHA-256", m$sha256),
        bsicons::bs_icon("database"),
        sprintf("features v%s", m$version)
      )
    })

    mod_distribution_server("distribution", cohort, data$meta)
    mod_volcano_server("volcano", cohort, data$meta)
    mod_rank_server("rank", data$features, cohort, data$meta)
  }
}
