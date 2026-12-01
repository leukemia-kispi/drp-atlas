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

test_that("plot_distribution can order drugs by the highlighted samples", {
  f <- fake_features()
  sel <- f[f$sid == 101, ]
  by_sel <- tapply(sel$norm_logAUC, as.character(sel$drug_name), stats::median)
  g <- plot_distribution(
    f,
    .point_mask = sid == 101,
    sort_samples = "highlighted"
  )
  expect_equal(
    utils::head(levels(g$data$drug_name), length(by_sel)),
    names(sort(by_sel))
  )
  # without highlighted samples the cohort is used
  g0 <- plot_distribution(
    f,
    .point_mask = sid == 0,
    sort_samples = "highlighted"
  )
  expect_equal(
    levels(g0$data$drug_name),
    levels(plot_distribution(f)$data$drug_name)
  )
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

test_that("plot_distribution limits drugs to the most sensitive or resistant", {
  f <- fake_features()
  medians <- sort(tapply(
    f$norm_logAUC,
    as.character(f$drug_name),
    stats::median
  ))
  g <- plot_distribution(f, n_levels = 2)
  expect_equal(levels(g$data$drug_name), names(medians)[1:2])
  g <- plot_distribution(f, n_levels = 2, decreasing = TRUE)
  expect_equal(levels(g$data$drug_name), rev(names(medians))[1:2])
})

test_that("plots can be colored by a metric", {
  f <- fake_features()
  expect_buildable(plot_distribution(
    f,
    color_fill = logEC50,
    .point_mask = sid == 101
  ))
  expect_buildable(plot_scatter(
    f,
    .point_mask = drug_name == "DrugA",
    color_fill = rank_norm_logAUC
  ))
})

test_that("named palettes color levels and fall back to gray", {
  f <- fake_features()
  sc <- scale_color_fill_custom(f, subtype, palette = "subtype")[[1]]
  pal <- sc$palette(3)
  expect_equal(pal[["KMT2A"]], named_palettes()$subtype[["KMT2A"]])
  expect_equal(pal[["Unspecified"]], "gray")
  # "auto" picks the palette named after the column
  auto <- scale_color_fill_custom(f, disease_stage, palette = "auto")[[1]]
  expect_equal(
    auto$palette(2)[["1st relapse"]],
    named_palettes()$disease_stage[["1st relapse"]]
  )
  expect_s3_class(show_color_tiles(named_palettes()$disease_stage), "ggplot")
})

test_that("plot_distribution sorts by name and colors highlights separately", {
  f <- fake_features()
  g <- plot_distribution(f, sort_by = drug_name, decreasing = TRUE)
  expect_equal(levels(g$data$drug_name), c("DrugD", "DrugC", "DrugB", "DrugA"))
  g <- plot_distribution(
    f,
    .point_mask = sid %in% c(101, 102),
    color_fill = diagnosis,
    highlight_fill = subtype,
    highlight_palette = "subtype"
  )
  expect_buildable(g)
  fills <- vapply(g$scales$scales, \(s) "fill" %in% s$aesthetics, logical(1))
  expect_equal(sum(fills), 1)
})

test_that("download names carry the version only", {
  meta <- tibble::tibble(version = "1.2.0")
  expect_match(
    download_name("volcano", meta, "pdf"),
    "^volcano_v1\\.2\\.0_\\d{8}\\.pdf$"
  )
})

test_that("brackets share rows only when they do not touch", {
  # ordered from narrow to wide, as significance_brackets() calls it
  rows <- pack_rows(c(1, 3, 2, 1, 1), c(2, 4, 3, 3, 4))
  # 1-2 and 3-4 share the first row; 2-3 touches both; wider ones go above
  expect_equal(rows, c(1, 1, 2, 3, 4))
})

test_that("bracket labels clear the next row", {
  f <- fake_features()
  stats <- compare_groups(f, x = fresh, unit = "sample") |>
    dplyr::mutate(p_signif = "**", adj_p_value = 0.001)
  b <- significance_brackets(
    stats,
    dplyr::mutate(f, drug_name = droplevels(drug_name)),
    "fresh",
    "norm_logAUC",
    hide_ns = FALSE,
    base_size = 10,
    panel_height = 2
  )
  expect_equal(nrow(b$paths), 4 * nrow(b$labels))
  # each bracket starts above the data of its drug
  expect_true(all(b$labels$y - b$labels$tick > b$labels$top))
  # with several rows, a label ends below the next row's bracket ticks
  three <- tibble::tibble(
    drug_name = "DrugA",
    group1 = c("BCP-ALL", "BCP-ALL", "T-ALL"),
    group2 = c("T-ALL", "X", "X"),
    n1 = 5L,
    n2 = 5L,
    adj_p_value = 0.001,
    p_signif = "**"
  )
  d <- f |>
    dplyr::filter(drug_name == "DrugA") |>
    dplyr::mutate(
      diagnosis = factor(as.character(diagnosis), c("BCP-ALL", "T-ALL", "X"))
    )
  b <- significance_brackets(three, d, "diagnosis", "norm_logAUC", FALSE, 10, 2)
  l <- b$labels[order(b$labels$row), ]
  expect_equal(l$row, 1:3)
  expect_true(all(l$label_top[-3] < l$y[-1] - l$tick[-1]))
})
