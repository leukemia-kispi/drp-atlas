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

test_that("volcano module combines several features per group", {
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
        g1_diagnosis = "T-ALL",
        g1_fresh = "frozen",
        g2_diagnosis = "BCP-ALL",
        metric = "norm_logAUC",
        test = "t.test",
        unit = "sample",
        padj = "fdr",
        sig = 0.05,
        fc = 0.1
      )
      g <- groups()
      s <- sample_table(f)
      expect_setequal(
        g$sids1,
        s$sid[s$diagnosis == "T-ALL" & s$fresh == "frozen"]
      )
      expect_equal(g$label1, "T-ALL \u00b7 frozen")
      expect_equal(nrow(stats()), 4)
      expect_s3_class(plot(), "ggplot")
    }
  )
})

test_that("group helpers select and label samples", {
  s <- sample_table(fake_features())
  crit <- list(
    diagnosis = c("T-ALL", "BCP-ALL"),
    fresh = "fresh",
    subtype = NULL
  )
  expect_setequal(group_samples(s, crit), s$sid[s$fresh == "fresh"])
  expect_equal(group_label(crit), "T-ALL + BCP-ALL \u00b7 fresh")
  expect_equal(group_label(list(diagnosis = NULL)), "All samples")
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
        palette = "auto",
        highlight_color = "",
        n_groups = 1,
        highlight = NULL,
        labels = TRUE,
        boxplot = TRUE,
        show_ns = TRUE
      )
      # all selected drugs are tested, the strongest difference is shown
      expect_equal(nrow(stats_all()), 2)
      expect_equal(nrow(stats()), 1)
      expect_equal(
        group_drugs(),
        stats_all()$drug_name[which.min(stats_all()$adj_p_value)]
      )
      expect_s3_class(plot(), "ggplot")
      session$setInputs(
        mode = "drugs",
        n_drugs = 1,
        order = "desc",
        sort_by = "logEC50",
        color = "logEC50"
      )
      expect_equal(n_shown(), 1)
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
        color_sample = "logEC50",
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
  html <- htmltools::renderTags(app_ui(list_feature_versions(board_features()))(
    NULL
  ))$html
  expect_match(html, "DRP Explorer")
  expect_match(html, "distribution-plot")
  expect_match(html, "volcano-plot")
  expect_match(html, "rank-plot")
})

test_that("figure size falls back to automatic values", {
  shiny::testServer(
    function(input, output, session) {
      fig <- figure_size(input, shiny::reactive(list(width = 9, height = 5)))
    },
    {
      expect_equal(fig(), list(width = 9, height = 5, font = 12, family = ""))
      session$setInputs(fig_width = 12, fig_height = NA, font_family = "Arial")
      expect_equal(
        fig(),
        list(width = 12, height = 5, font = 12, family = "Arial")
      )
    }
  )
})

test_that("distribution hides drugs tested in few samples", {
  f <- fake_features()
  f$norm_logAUC[f$drug_name == "DrugD"][-1] <- NA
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
        mode = "drugs",
        drugs = c("DrugA", "DrugB", "DrugC", "DrugD"),
        metric = "norm_logAUC",
        min_n = 5,
        n_drugs = 30,
        order = "asc",
        sort_by = "norm_logAUC",
        color = "rank_norm_logAUC",
        palette = "orange_violet",
        highlight_color = "",
        highlight = NULL,
        labels = TRUE,
        boxplot = TRUE
      )
      expect_false("DrugD" %in% selection()$drug_name)
      expect_equal(n_shown(), 3)
      expect_s3_class(plot(), "ggplot")
    }
  )
})

test_that("quiet() turns validation messages into silent stops", {
  expect_equal(quiet(1), 1)
  err <- tryCatch(
    quiet(shiny::validate(shiny::need(FALSE, "message"))),
    condition = identity
  )
  expect_s3_class(err, "shiny.silent.error")
  expect_equal(conditionMessage(err), "")
  expect_error(quiet(stop("other")), "other")
})

test_that("the palette follows the Color by column", {
  expect_equal(default_palette("subtype"), "auto")
  expect_equal(default_palette("biological_processes"), "auto")
  expect_equal(default_palette("pctl_norm_logAUC"), "auto")
  expect_equal(default_palette("norm_logAUC"), "orange_violet")
  expect_equal(default_palette("tissue"), "tol")
  expect_null(default_palette(""))
  choices <- color_choices()
  expect_true("biological_processes" %in% unlist(choices))
  expect_true("pctl_norm_logAUC" %in% unlist(choices))
  expect_false("biological_processes" %in% unlist(color_choices(drug = FALSE)))
})
