# Small synthetic feature table in the format of the exported CSV:
# 8 patients, 10 samples, 4 drugs, one duplicated plate measurement.
fake_features_raw <- function() {
  set.seed(1)
  samples <- tibble::tibble(
    pid = c(1:8, 1L, 2L),
    sid = 101:110,
    diagnosis = rep(c("BCP-ALL", "T-ALL"), length.out = 10),
    disease_stage = c(
      rep("Initial diagnosis", 8),
      "1st relapse",
      "1st relapse"
    ),
    subtype = c(
      "KMT2A",
      NA,
      "ETV6::RUNX1",
      NA,
      "KMT2A",
      NA,
      "ETV6::RUNX1",
      NA,
      "KMT2A",
      NA
    ),
    fresh = rep(c("frozen", "fresh"), each = 5),
    tissue = "Bone marrow"
  )
  drugs <- c("DrugA", "DrugB", "DrugC", "DrugD")
  tbl <- tidyr::expand_grid(samples, drug_name = drugs) |>
    dplyr::mutate(
      norm_logAUC = pmin(1, round(stats::runif(dplyr::n(), 0.2, 1.05), 3)) -
        ifelse(diagnosis == "T-ALL" & drug_name == "DrugA", 0.15, 0),
      logEC50 = round(stats::runif(dplyr::n(), -1, 6), 3)
    ) |>
    dplyr::group_by(drug_name) |>
    dplyr::mutate(rank_norm_logAUC = dplyr::cume_dist(norm_logAUC)) |>
    dplyr::ungroup()
  dup <- tbl[1, ]
  dup$norm_logAUC <- dup$norm_logAUC + 0.1
  dplyr::bind_rows(tbl, dup)
}

write_fake_csv <- function(
  dir = withr::local_tempdir(.local_envir = parent.frame())
) {
  path <- file.path(dir, "features.csv")
  readr::write_csv(fake_features_raw(), path, na = "NA")
  path
}

fake_features <- function() {
  prepare_features(fake_features_raw())
}
