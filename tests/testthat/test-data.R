test_that("read_features_csv reads and validates the export format", {
  tbl <- read_features_csv(write_fake_csv())
  expect_s3_class(tbl, "tbl_df")
  expect_type(tbl$norm_logAUC, "double")
  expect_true(anyNA(tbl$subtype))
})

test_that("validate_features rejects malformed tables", {
  tbl <- fake_features_raw()
  expect_error(validate_features(dplyr::select(tbl, -logEC50)), "logEC50")
  expect_error(validate_features(tbl[0, ]), "empty")
  bad_rank <- tbl
  bad_rank$rank_norm_logAUC[1] <- 1.5
  expect_error(validate_features(bad_rank), "rank_norm_logAUC")
  bad_sid <- tbl
  bad_sid$pid[bad_sid$sid == 101][1] <- 99L
  expect_error(validate_features(bad_sid), "pid")
})

test_that("versions are imported, listed and loaded with checksum", {
  board <- board_features(withr::local_tempdir())
  csv <- write_fake_csv()

  import_features(csv, "1.0.0", "first", board = board)
  Sys.sleep(1.1) # pins version ids have second resolution
  import_features(csv, "1.1.0", "second", board = board)

  versions <- list_feature_versions(board)
  expect_equal(versions$version, c("1.1.0", "1.0.0"))
  expect_equal(versions$n_samples, c(10L, 10L))
  expect_equal(versions$sha256[1], digest::digest(file = csv, algo = "sha256"))

  f <- load_features(versions$pin_version[2], board = board)
  expect_equal(nrow(f), 40)
})

test_that("import_features enforces increasing semantic versions", {
  board <- board_features(withr::local_tempdir())
  csv <- write_fake_csv()
  expect_error(import_features(csv, "v1", "x", board = board), "semantic")
  import_features(csv, "1.2.0", "x", board = board)
  expect_error(
    import_features(csv, "1.2.0", "x", board = board),
    "already exists"
  )
  expect_error(import_features(csv, "1.1.0", "x", board = board), "greater")
})

test_that("load_features detects tampered files", {
  dir <- withr::local_tempdir()
  board <- board_features(dir)
  import_features(write_fake_csv(), "1.0.0", "x", board = board)
  stored <- list.files(
    dir,
    pattern = "features.csv$",
    recursive = TRUE,
    full.names = TRUE
  )
  Sys.chmod(stored, "644") # pins stores files read-only
  cat("tampered\n", file = stored, append = TRUE)
  expect_error(load_features(board = board), "Checksum")
})

test_that("the shipped board contains a loadable dataset", {
  board <- board_features()
  versions <- list_feature_versions(board)
  expect_gte(nrow(versions), 1)
  expect_false(anyNA(versions$version))
})

test_that("the checksum check can be turned off", {
  board <- pins::board_temp(versioned = TRUE)
  csv <- write_fake_csv()
  import_features(csv, "1.0.0", "x", board = board)
  meta_path <- list.files(
    board$path,
    "data.txt",
    recursive = TRUE,
    full.names = TRUE
  )
  meta <- readLines(meta_path)
  writeLines(sub("sha256: .*", "sha256: wrong", meta), meta_path)
  expect_error(load_features(board = board), "Checksum")
  withr::local_options(drpatlas.verify_checksum = FALSE)
  expect_s3_class(load_features(board = board), "tbl_df")
})
