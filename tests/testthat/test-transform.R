test_that("average_response collapses repeated measurements to the median", {
  raw <- fake_features_raw()
  avg <- average_response(raw, norm_logAUC)
  expect_equal(nrow(avg), nrow(raw) - 1)
  first <- raw[raw$sid == 101 & raw$drug_name == "DrugA", ]
  expect_equal(
    avg$norm_logAUC[avg$sid == 101 & avg$drug_name == "DrugA"],
    stats::median(first$norm_logAUC)
  )
})

test_that("average_response returns NA rather than NaN for all-missing groups", {
  tbl <- tibble::tibble(
    sid = 1,
    pid = 1,
    drug_name = "A",
    x = c(NA_real_, NA_real_)
  )
  expect_true(is.na(average_response(tbl, x, FUN = mean)$x))
  expect_false(is.nan(average_response(tbl, x, FUN = mean)$x))
})

test_that("prepare_features encodes metadata", {
  f <- fake_features()
  expect_s3_class(f$disease_stage, "factor")
  expect_equal(levels(f$disease_stage), c("Initial diagnosis", "1st relapse"))
  expect_equal(utils::tail(levels(f$subtype), 1), "Unspecified")
  expect_false(anyNA(f$subtype))
  expect_equal(f$sample_label[1], "S0101")
})

test_that("filter_features keeps selected levels and ignores absent columns", {
  f <- fake_features()
  out <- filter_features(f, list(diagnosis = "T-ALL", unknown = "x"))
  expect_true(all(out$diagnosis == "T-ALL"))
  expect_equal(nrow(filter_features(f, list(diagnosis = character()))), 0)
})

test_that("calculate_rank ranks non-responders among themselves", {
  tbl <- tibble::tibble(drug_name = "A", norm_logAUC = c(0.2, 0.5, 0.8, 1, 1))
  r <- calculate_rank(tbl)
  expect_equal(r$rank_norm_logAUC, c(1 / 3, 2 / 3, 1, 1, 1))
})
