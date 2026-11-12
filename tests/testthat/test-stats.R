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
    test = "t.test"
  )
  a <- f[f$drug_name == "DrugA", ]
  g1 <- a$norm_logAUC[a$diagnosis == "T-ALL"]
  g2 <- a$norm_logAUC[a$diagnosis == "BCP-ALL"]
  row <- res[res$drug_name == "DrugA", ]
  expect_equal(row$effect, log2(mean(g1) / mean(g2)))
  expect_equal(row$p_value, stats::t.test(g1, g2)$p.value)
  expect_equal(res$adj_p_value, stats::p.adjust(res$p_value, "fdr"))
  expect_equal(row$effect_type, "log2FC")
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
  expect_equal(res$effect, res$mean1 - res$mean2)
})

test_that("signif_stars uses the standard thresholds", {
  expect_equal(
    signif_stars(c(0.0005, 0.005, 0.03, 0.2, NA)),
    c("***", "**", "*", "ns", "")
  )
})
