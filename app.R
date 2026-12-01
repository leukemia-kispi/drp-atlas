# Entry point for Posit Connect / shinyapps.io / shiny-server.
# Locally, prefer `pkgload::load_all(); run_app()` or `drpatlas::run_app()`.
pkgload::load_all(
  export_all = FALSE,
  helpers = FALSE,
  attach_testthat = FALSE,
  quiet = TRUE
)
drpatlas::run_app()
