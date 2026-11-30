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
  expect_equal(f$sample_label[1], "B-0001.0101-D")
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

test_that("compute_patient_sample_descriptor follows the patient-sample format", {
  expect_equal(
    compute_patient_sample_descriptor(
      c(25, 31, 7, 1),
      c(21, 40, 9, 2),
      c("BCP-ALL", "T-ALL", "AML", "T-LBL"),
      c("Initial diagnosis", "2nd relapse", "Higher relapse", "1st relapse")
    ),
    c("B-0025.0021-D", "T-0031.0040-R2", "M-0007.0009-R2+", "O-0001.0002-R1")
  )
})

test_that("export_features keeps the CSV column names and order", {
  f <- fake_features()
  out <- export_features(f, highlight = f$sid[1])
  csv <- names(feature_spec()$cols)
  expect_equal(
    names(out),
    c("pid", "sid", "fqid", setdiff(csv, c("pid", "sid")), "highlighted")
  )
  expect_false(any(out$diagnosis == NA_LEVEL, na.rm = TRUE))
  expect_type(out$drug_name, "character")
  expect_equal(sum(out$highlighted), sum(f$sid == f$sid[1]))
})

test_that("prepare_features fills the columns missing in older versions", {
  f <- fake_features()
  expect_true(all(OPTIONAL_COLUMNS %in% names(f)))
  expect_true(all(f$rank_logEC50 > 0 & f$rank_logEC50 <= 1))
  expect_equal(levels(f$biological_processes), NA_LEVEL)
  expect_true(all(is.na(f$pctl_norm_logAUC)))
})

test_that("prepare_features keeps the columns of newer versions", {
  raw <- fake_features_raw() |>
    dplyr::mutate(
      biological_processes = dplyr::if_else(
        drug_name %in% c("DrugA", "DrugB"),
        "Cell cycle",
        "Other"
      ),
      rank_logEC50 = 0.5,
      pctl_norm_logAUC = rep_len(c("<P10", NA, ">P90"), dplyr::n())
    )
  f <- prepare_features(raw)
  expect_equal(levels(f$biological_processes), c("Cell cycle", "Other"))
  expect_true(all(f$rank_logEC50 == 0.5))
  # the empty middle band is named
  expect_equal(levels(f$pctl_norm_logAUC), PCTL_LEVELS)
  expect_true("P33-P66" %in% f$pctl_norm_logAUC)

  out <- export_features(f)
  expect_type(out$biological_processes, "character")
  expect_type(out$pctl_norm_logAUC, "character")

  st <- tibble::tibble(drug_name = c("DrugA", "DrugD"), p = 1:2)
  ann <- add_drug_annotations(st, f)
  expect_equal(as.character(ann$biological_processes), c("Cell cycle", "Other"))
})

test_that("validate_features rejects unknown percentile classes", {
  raw <- fake_features_raw()
  raw$pctl_norm_logAUC <- "P50"
  expect_error(validate_features(raw), "pctl_norm_logAUC")
})

test_that("risk and drp_informed are optional metadata in clinical order", {
  f <- fake_features()
  expect_equal(levels(f$risk), NA_LEVEL)
  raw <- fake_features_raw() |>
    dplyr::mutate(
      risk = rep_len(c("HR", "SR", "MR"), dplyr::n()),
      drp_informed = rep_len(c("Non-DRP-informed", "DRP-informed"), dplyr::n())
    )
  f <- prepare_features(raw)
  expect_equal(levels(f$risk), c("SR", "MR", "HR"))
  expect_equal(levels(f$drp_informed), c("DRP-informed", "Non-DRP-informed"))
  expect_true(all(c("risk", "drp_informed") %in% names(sample_table(f))))
})
