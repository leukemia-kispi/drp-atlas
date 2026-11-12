expect_buildable <- function(g) {
  expect_s3_class(g, "ggplot")
  expect_no_error(ggplot2::ggplot_build(g))
  expect_no_error(ggiraph::girafe(ggobj = g))
}

test_that("plot_distribution draws drugs and group comparisons", {
  f <- fake_features()
  expect_buildable(plot_distribution(
    f,
    .point_mask = sid == 101,
    color_fill = diagnosis,
    selected_labels = TRUE,
    add_line = TRUE
  ))
  g <- plot_distribution(
    f,
    .drug_mask = drug_name %in% c("DrugA", "DrugB"),
    x = diagnosis,
    comparisons = "all"
  )
  expect_buildable(g)
  expect_error(
    plot_distribution(f, .drug_mask = drug_name == "none"),
    "no data"
  )
})

test_that("plot_distribution orders drugs by median response", {
  f <- fake_features()
  g <- plot_distribution(f)
  medians <- tapply(f$norm_logAUC, as.character(f$drug_name), stats::median)
  expect_equal(levels(g$data$drug_name), names(sort(medians)))
})

test_that("plot_volcano and plot_scatter build", {
  f <- fake_features()
  expect_buildable(plot_volcano(
    f,
    diagnosis == "T-ALL",
    diagnosis == "BCP-ALL"
  ))
  expect_buildable(plot_scatter(
    f,
    .point_mask = sid == 101,
    label = drug_name,
    data_id = drug_name,
    selected_labels = TRUE
  ))
  expect_buildable(plot_scatter(
    f,
    .point_mask = drug_name == "DrugA",
    .selected_mask = sid == 101,
    color_fill = diagnosis
  ))
})

test_that("discrete colors are stable across filters", {
  f <- fake_features()
  all <- scale_color_fill_custom(f, diagnosis)[[1]]
  sub <- scale_color_fill_custom(f[f$diagnosis == "T-ALL", ], diagnosis)[[1]]
  expect_equal(all$palette(2)[["T-ALL"]], sub$palette(2)[["T-ALL"]])
})
