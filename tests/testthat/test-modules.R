test_that("filter module narrows the cohort", {
  f <- fake_features()
  shiny::testServer(
    mod_filters_server,
    args = list(features = shiny::reactive(f), debounce_ms = 0),
    {
      expect_equal(nrow(cohort()), nrow(f))
      session$setInputs(diagnosis = "T-ALL")
      expect_true(all(cohort()$diagnosis == "T-ALL"))
      session$setInputs(diagnosis = character())
      expect_equal(nrow(cohort()), 0)
    }
  )
})

test_that("volcano module computes statistics for the chosen groups", {
  f <- fake_features()
  meta <- shiny::reactive(tibble::tibble(
    pin_version = "x",
    version = "0.0.0",
    sha256 = "abc"
  ))
  shiny::testServer(
    mod_volcano_server,
    args = list(cohort = shiny::reactive(f), meta = meta),
    {
      session$setInputs(
        var = "diagnosis",
        group1 = "T-ALL",
        group2 = "BCP-ALL",
        metric = "norm_logAUC",
        test = "t.test",
        unit = "sample",
        padj = "fdr",
        sig = 0.05,
        fc = 0.1
      )
      expect_equal(nrow(stats()), 4)
      expect_s3_class(plot(), "ggplot")
    }
  )
})

test_that("distribution module runs group comparisons", {
  f <- fake_features()
  meta <- shiny::reactive(tibble::tibble(
    pin_version = "x",
    version = "0.0.0",
    sha256 = "abc"
  ))
  shiny::testServer(
    mod_distribution_server,
    args = list(cohort = shiny::reactive(f), meta = meta),
    {
      session$setInputs(
        mode = "groups",
        drugs = c("DrugA", "DrugB"),
        metric = "norm_logAUC",
        x = "diagnosis",
        comparisons = "all",
        test = "wilcox.test",
        unit = "patient",
        padj = "BH",
        color = "",
        highlight = NULL,
        labels = TRUE,
        boxplot = TRUE,
        hide_ns = FALSE
      )
      expect_equal(nrow(stats()), 2)
      expect_s3_class(plot(), "ggplot")
    }
  )
})

test_that("rank module switches views on click", {
  f <- fake_features()
  meta <- shiny::reactive(tibble::tibble(
    pin_version = "x",
    version = "0.0.0",
    sha256 = "abc"
  ))
  shiny::testServer(
    mod_rank_server,
    args = list(
      features = shiny::reactive(f),
      cohort = shiny::reactive(f),
      meta = meta
    ),
    {
      session$setInputs(
        mode = "sample",
        sample = "101",
        drug = "DrugA",
        color = "diagnosis",
        highlight = NULL,
        metric = "norm_logAUC",
        reference = "cohort",
        qx = 0.25,
        qy = 0.5
      )
      expect_s3_class(plot(), "ggplot")
      expect_equal(nrow(table()), 4)
      session$setInputs(plot_selected = "DrugB")
    }
  )
})

test_that("the full UI renders", {
  html <- htmltools::renderTags(app_ui(NULL))$html
  expect_match(html, "DRP Explorer")
  expect_match(html, "distribution-plot")
  expect_match(html, "volcano-plot")
  expect_match(html, "rank-plot")
})
