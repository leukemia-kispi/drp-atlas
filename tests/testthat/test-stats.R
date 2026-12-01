test_that("compare_groups matches wilcox.test on patient medians", {
  f <- fake_features()
  res <- compare_groups(
    f,
    x = diagnosis,
    test = "wilcox.test",
    unit = "patient",
    padj_method = "none"
  )
  expect_equal(nrow(res), 4)

  d <- f |>
    dplyr::filter(drug_name == "DrugA") |>
    dplyr::group_by(pid, diagnosis) |>
    dplyr::summarise(v = stats::median(norm_logAUC), .groups = "drop")
  expected <- stats::wilcox.test(
    d$v[d$diagnosis == "BCP-ALL"],
    d$v[d$diagnosis == "T-ALL"]
  )$p.value
  expect_equal(res$p_value[res$drug_name == "DrugA"], expected)
  expect_equal(res$n1[res$drug_name == "DrugA"], 4)
  expect_equal(unique(res$statistic), "median")
})

test_that("compare_groups honours explicit comparisons and adjusts p-values", {
  f <- fake_features()
  res <- compare_groups(
    f,
    x = disease_stage,
    comparisons = list(c("Initial diagnosis", "1st relapse")),
    unit = "sample",
    padj_method = "bonferroni"
  )
  expect_equal(unique(res$group1), "Initial diagnosis")
  expect_equal(res$adj_p_value, pmin(1, res$p_value * nrow(res)))
})

test_that("differential_response reproduces the volcano statistics", {
  f <- fake_features()
  res <- differential_response(
    f,
    diagnosis == "T-ALL",
    diagnosis == "BCP-ALL",
    test = "t.test",
    unit = "sample"
  )
  a <- f[f$drug_name == "DrugA", ]
  g1 <- a$norm_logAUC[a$diagnosis == "T-ALL"]
  g2 <- a$norm_logAUC[a$diagnosis == "BCP-ALL"]
  row <- res[res$drug_name == "DrugA", ]
  expect_equal(row$effect, log2(mean(g1) / mean(g2)))
  expect_equal(row$p_value, stats::t.test(g1, g2)$p.value)
  expect_equal(res$adj_p_value, stats::p.adjust(res$p_value, "BH"))
  expect_equal(row$effect_type, "log2FC")
  expect_equal(row$statistic, "mean")
})

test_that("differential_response uses differences for metrics with negative values", {
  f <- fake_features()
  res <- differential_response(
    f,
    diagnosis == "T-ALL",
    diagnosis == "BCP-ALL",
    metric = logEC50
  )
  expect_equal(unique(res$effect_type), "difference")
  expect_equal(res$effect, res$center1 - res$center2)
})

test_that("the volcano and the group comparisons agree", {
  f <- fake_features()
  for (test in c("wilcox.test", "t.test")) {
    vol <- differential_response(
      f,
      diagnosis == "T-ALL",
      diagnosis == "BCP-ALL",
      test = test
    )
    cmp <- compare_groups(
      f,
      x = diagnosis,
      comparisons = list(c("T-ALL", "BCP-ALL")),
      test = test
    )
    both <- dplyr::inner_join(vol, cmp, by = "drug_name")
    expect_equal(nrow(both), nrow(vol))
    expect_equal(both$p_value.x, both$p_value.y)
    expect_equal(both$center1.x, both$center1.y)
    expect_equal(both$statistic.x, both$statistic.y)
  }
  # Wilcoxon: effect of the medians (of patient medians, the default unit)
  vol <- differential_response(f, diagnosis == "T-ALL", diagnosis == "BCP-ALL")
  d <- f |>
    dplyr::filter(drug_name == "DrugA") |>
    dplyr::group_by(pid, diagnosis) |>
    dplyr::summarise(v = stats::median(norm_logAUC), .groups = "drop")
  m1 <- stats::median(d$v[d$diagnosis == "T-ALL"])
  m2 <- stats::median(d$v[d$diagnosis == "BCP-ALL"])
  expect_equal(vol$effect[vol$drug_name == "DrugA"], log2(m1 / m2))
  expect_equal(unique(vol$statistic), "median")
})

test_that("signif_stars uses the standard thresholds", {
  expect_equal(
    signif_stars(c(0.0005, 0.005, 0.03, 0.2, NA)),
    c("***", "**", "*", "ns", "")
  )
})
