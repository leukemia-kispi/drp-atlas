# End-to-end test in a headless Chrome. Runs locally and in CI when Chrome is
# available; skipped on CRAN.
test_that("the app loads and the views are linked", {
  skip_on_cran()
  skip_if_not_installed("shinytest2")
  skip_if(
    is.null(tryCatch(chromote::find_chrome(), error = function(e) NULL)),
    "Chrome not found"
  )
  # the app entry point is only in the source tree, not the built package
  skip_if_not(
    file.exists(testthat::test_path("../../app.R")),
    "app.R not available"
  )

  app <- shinytest2::AppDriver$new(
    testthat::test_path("../.."),
    name = "e2e",
    load_timeout = 60000,
    timeout = 30000
  )
  withr::defer(app$stop())

  # dataset version is selected and plots render
  expect_match(app$get_value(input = "data-version"), "^\\d{8}T\\d{6}Z")
  app$wait_for_value(output = "distribution-plot", timeout = 30000)

  # clicking a drug in the sample view opens the drug view
  app$run_js("document.querySelector('a[data-value=\"Rank scatter\"]').click()")
  app$wait_for_value(output = "rank-plot", timeout = 30000)
  sample <- app$get_value(input = "rank-sample")
  app$set_inputs(
    `rank-plot_selected` = "Venetoclax",
    allow_no_input_binding_ = TRUE
  )
  app$wait_for_idle()
  expect_equal(app$get_value(input = "rank-mode"), "drug")
  expect_equal(app$get_value(input = "rank-drug"), "Venetoclax")
  expect_equal(app$get_value(input = "rank-highlight"), sample)
})
