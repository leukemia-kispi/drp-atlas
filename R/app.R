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
  versions <- list_feature_versions(board)
  shiny::addResourcePath("drpdash", app_www())
  shiny::shinyApp(
    ui = app_ui(versions),
    server = app_server(board, versions),
    options = list(...)
  )
}


#' Accent color of the interface (kept distinct from the data colors)
#' @noRd
ACCENT <- "#0071E3"


#' bslib theme of the app
#' @noRd
app_theme <- function() {
  bslib::bs_theme(
    version = 5,
    primary = ACCENT,
    secondary = "#6e6e73",
    success = "#34C759",
    danger = "#FF3B30",
    bg = "#ffffff",
    fg = "#1d1d1f",
    base_font = bslib::font_collection(
      "-apple-system",
      "BlinkMacSystemFont",
      "SF Pro Text",
      "Helvetica Neue",
      "system-ui",
      "Segoe UI",
      "Roboto",
      "sans-serif"
    ),
    font_scale = 0.95,
    "body-bg" = "#f5f5f7",
    "border-color" = "#e5e5ea",
    "border-radius" = "10px",
    "border-radius-sm" = "8px",
    "border-radius-lg" = "18px",
    "card-border-width" = "0",
    "card-border-radius" = "18px",
    "card-bg" = "#ffffff",
    "accordion-bg" = "#ffffff",
    "card-cap-bg" = "transparent",
    "btn-border-radius" = "999px",
    "btn-border-radius-sm" = "999px",
    "input-border-color" = "#d2d2d7",
    "input-focus-border-color" = ACCENT,
    "link-decoration" = "none",
    "accordion-border-color" = "#e5e5ea",
    "headings-font-weight" = "600"
  )
}


#' App UI
#' @noRd
app_ui <- function(versions) {
  force(versions)
  function(request) {
    bslib::page_navbar(
      title = shiny::span(
        class = "brand",
        bsicons::bs_icon("capsule", class = "text-primary"),
        "DRP Explorer"
      ),
      window_title = "DRP Explorer",
      theme = app_theme(),
      fillable = TRUE,
      header = shiny::tagList(
        shiny::tags$head(
          shiny::tags$link(rel = "stylesheet", href = stylesheet_href()),
          if (in_webr()) shiny::tags$script(src = "drpdash/webr-downloads.js")
        ),
        mod_filters_chips_ui("filters")
      ),
      sidebar = bslib::sidebar(
        id = "cohort_sidebar",
        open = "closed",
        width = 290,
        class = "cohort-sidebar",
        mod_filters_ui("filters")
      ),
      bslib::nav_panel("Distribution", mod_distribution_ui("distribution")),
      bslib::nav_panel("Volcano", mod_volcano_ui("volcano")),
      bslib::nav_panel("Rank scatter", mod_rank_ui("rank")),
      bslib::nav_spacer(),
      bslib::nav_item(
        shiny::actionButton(
          "cohort_toggle",
          label = shiny::tagList(
            bsicons::bs_icon("funnel"),
            shiny::textOutput("cohort_label", inline = TRUE)
          ),
          class = "btn-pill",
          title = "Cohort selection: samples used in all views. Click to filter."
        )
      ),
      bslib::nav_item(mod_data_ui("data", versions)),
      bslib::nav_menu(
        title = bsicons::bs_icon("info-circle", title = "About"),
        align = "right",
        bslib::nav_item(
          shiny::div(
            class = "about",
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
              class = "mb-0",
              "Repeated sample x drug measurements are collapsed to their median."
            )
          )
        )
      )
    )
  }
}


#' App server
#' @noRd
app_server <- function(board, versions = list_feature_versions(board)) {
  function(input, output, session) {
    data <- mod_data_server("data", board, versions)
    filters <- mod_filters_server("filters", data$features)
    cohort <- filters$cohort

    output$cohort_label <- shiny::renderText(filters$label())
    shiny::observeEvent(
      input$cohort_toggle,
      bslib::toggle_sidebar("cohort_sidebar")
    )

    mod_distribution_server("distribution", cohort, data$meta)
    mod_volcano_server("volcano", cohort, data$meta)
    mod_rank_server("rank", data$features, cohort, data$meta)
  }
}


#' Stylesheet URL with a version stamp, so browsers never use a stale copy
#' @noRd
stylesheet_href <- function() {
  path <- file.path(app_www(), "styles.css")
  stamp <- if (file.exists(path)) as.integer(file.mtime(path)) else 0L
  sprintf("drpdash/styles.css?v=%s", stamp)
}


#' Folder of the static web assets
#'
#' Set `options(drpdash.www = )` when the package is not installed, e.g. in a
#' shinylive build that sources the R files.
#' @noRd
app_www <- function() {
  getOption("drpdash.www") %||% system.file("app/www", package = "drpdash")
}
