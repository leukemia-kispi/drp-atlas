#' Columns of the feature table
#'
#' @description
#' Column specification of the feature CSV (one row per sample x drug x
#' plate). Used to read and validate every
#' dataset version. `biological_processes`, `rank_logEC50` and
#' `pctl_norm_logAUC` were added in version 1.1.0, `drp_informed` and `risk`
#' in version 1.2.0; they are optional.
#' @concept data
#'
#' @return A \link[readr]{cols} specification
#' @export
feature_spec <- function() {
  readr::cols(
    pid = readr::col_integer(),
    sid = readr::col_integer(),
    diagnosis = readr::col_character(),
    disease_stage = readr::col_character(),
    subtype = readr::col_character(),
    drp_informed = readr::col_character(),
    risk = readr::col_character(),
    fresh = readr::col_character(),
    tissue = readr::col_character(),
    drug_name = readr::col_character(),
    biological_processes = readr::col_character(),
    logEC50 = readr::col_double(),
    rank_logEC50 = readr::col_double(),
    norm_logAUC = readr::col_double(),
    rank_norm_logAUC = readr::col_double(),
    pctl_norm_logAUC = readr::col_character(),
    .default = readr::col_guess()
  )
}


#' Read a feature CSV
#'
#' @description
#' Read a feature CSV with the column types of [feature_spec()] and validate it.
#' @concept data
#'
#' @param file Path to the CSV file
#'
#' @return A \link[tibble]{tibble} of raw (not yet averaged) features
#' @export
read_features_csv <- function(file) {
  # older versions lack the optional columns: only specify present ones
  header <- names(readr::read_csv(
    file,
    n_max = 0,
    col_types = readr::cols(.default = readr::col_character())
  ))
  spec <- feature_spec()
  spec$cols <- spec$cols[intersect(names(spec$cols), header)]
  tbl <- readr::read_csv(
    file,
    col_types = spec,
    na = c("", "NA"),
    progress = FALSE
  )
  validate_features(tbl)
}


#' Validate a feature table
#'
#' @description
#' Check that a feature table has the required columns and plausible values.
#' Aborts with an informative message otherwise.
#' @concept data
#'
#' @param tbl A \link[tibble]{tibble} as returned by [read_features_csv()]
#'
#' @return `tbl`, invisibly
#' @export
validate_features <- function(tbl) {
  required <- setdiff(
    c("pid", "sid", "drug_name", META_COLUMNS, METRIC_COLUMNS),
    OPTIONAL_COLUMNS
  )
  missing <- setdiff(required, names(tbl))
  if (length(missing) > 0) {
    cli::cli_abort("Feature table lacks required column{?s} {.val {missing}}.")
  }
  if (nrow(tbl) == 0) {
    cli::cli_abort("Feature table is empty.")
  }
  for (col in intersect(METRIC_COLUMNS, names(tbl))) {
    if (!is.numeric(tbl[[col]])) {
      cli::cli_abort("Column {.field {col}} must be numeric.")
    }
  }
  for (col in c("pid", "sid", "drug_name")) {
    if (anyNA(tbl[[col]])) {
      cli::cli_abort("Column {.field {col}} must not contain missing values.")
    }
  }
  for (col in intersect(c("rank_norm_logAUC", "rank_logEC50"), names(tbl))) {
    rank <- tbl[[col]][!is.na(tbl[[col]])]
    if (any(rank < 0 | rank > 1)) {
      cli::cli_abort("{.field {col}} must lie within [0, 1].")
    }
  }
  pctl <- if ("pctl_norm_logAUC" %in% names(tbl)) tbl$pctl_norm_logAUC
  if (!is.null(pctl) && !all(pctl %in% c(PCTL_LEVELS, NA))) {
    cli::cli_abort(
      "{.field pctl_norm_logAUC} must be one of {.val {PCTL_LEVELS}} or empty."
    )
  }
  sample_patients <- dplyr::distinct(tbl, .data$sid, .data$pid)
  if (anyDuplicated(sample_patients$sid)) {
    cli::cli_abort("Each {.field sid} must belong to exactly one {.field pid}.")
  }
  invisible(tbl)
}


#' Board holding the versioned feature datasets
#'
#' @description
#' Open the \link[pins]{board_folder} that stores every released version of
#' the feature table. The location is resolved from (in this order) the `path`
#' argument, the `drpdash.board` option, the `DRPDASH_BOARD` environment
#' variable and finally the board shipped with the package (`inst/board`).
#' @concept data
#'
#' @param path Path to the board folder. If `NULL`, resolved as described above.
#'
#' @return A pins board
#' @export
board_features <- function(path = NULL) {
  path <- path %||%
    getOption("drpdash.board") %||%
    (if (nzchar(Sys.getenv("DRPDASH_BOARD"))) Sys.getenv("DRPDASH_BOARD")) %||%
    system.file("board", package = "drpdash")
  if (!nzchar(path) || !dir.exists(path)) {
    cli::cli_abort("Board folder {.path {path}} does not exist.")
  }
  pins::board_folder(path, versioned = TRUE)
}


#' Add a new version of the feature table
#'
#' @description
#' Validate a feature CSV and store it unchanged as a new, immutable version
#' of the `features` pin. Every version carries a semantic version label,
#' release notes and the SHA-256 of the file so that a figure can always be
#' traced back to the exact data it was drawn from.
#'
#' Bump the version following semantic versioning:
#' * major: columns renamed or removed, or metric definitions changed
#' * minor: samples or drugs added
#' * patch: corrections of individual values or metadata
#' @concept data
#'
#' @param file Path to the feature CSV
#' @param version Semantic version label of the release, e.g. `"1.1.0"`.
#'   Must be greater than the latest stored version.
#' @param notes Character string describing what changed in this release
#' @param board A pins board (see [board_features()]). To release a version
#'   with the app, use the board in the package source,
#'   `board_features("inst/board")`.
#' @param name Name of the pin
#'
#' @return The pins version identifier, invisibly
#' @examples
#' \dontrun{
#' # from the package root
#' pkgload::load_all()
#' board <- board_features("inst/board")
#' import_features(
#'   "path/to/features.csv",
#'   version = "1.1.0",
#'   notes = "Added 40 relapse samples",
#'   board = board
#' )
#' list_feature_versions(board)
#' }
#' @export
import_features <- function(
  file,
  version,
  notes,
  board = board_features(),
  name = "features"
) {
  if (!grepl("^\\d+\\.\\d+\\.\\d+$", version)) {
    cli::cli_abort(
      "{.arg version} must be a semantic version like {.val 1.2.0}."
    )
  }
  tbl <- read_features_csv(file)

  if (pins::pin_exists(board, name)) {
    existing <- list_feature_versions(board, name)
    if (version %in% existing$version) {
      cli::cli_abort("Version {.val {version}} already exists on the board.")
    }
    latest <- existing$version[1]
    if (!is.na(latest) && numeric_version(version) <= numeric_version(latest)) {
      cli::cli_abort(
        "Version {.val {version}} must be greater than the latest {.val {latest}}."
      )
    }
  }

  pins::pin_upload(
    board,
    paths = file,
    name = name,
    title = "DRP feature table",
    description = "One row per sample x drug x plate; see feature_spec().",
    metadata = list(
      version = version,
      notes = notes,
      source = basename(file),
      sha256 = digest::digest(file = file, algo = "sha256"),
      n_rows = nrow(tbl),
      n_patients = dplyr::n_distinct(tbl$pid),
      n_samples = dplyr::n_distinct(tbl$sid),
      n_drugs = dplyr::n_distinct(tbl$drug_name)
    )
  )
  pin_version <- pins::pin_versions(board, name)$version |>
    sort(decreasing = TRUE) |>
    utils::head(1)
  cli::cli_alert_success(
    "Stored features v{version} as {.val {pin_version}}."
  )
  invisible(pin_version)
}


#' List the versions of the feature table
#'
#' @description
#' Tabulate all stored versions of the feature table with their metadata,
#' newest first.
#' @concept data
#'
#' @inheritParams import_features
#'
#' @return A \link[tibble]{tibble} with one row per version
#' @export
list_feature_versions <- function(board = board_features(), name = "features") {
  versions <- pins::pin_versions(board, name)
  purrr::map(versions$version, \(v) {
    meta <- pins::pin_meta(board, name, version = v)
    user <- meta$user
    tibble::tibble(
      pin_version = v,
      version = user$version %||% NA_character_,
      created = meta$created,
      notes = user$notes %||% NA_character_,
      source = user$source %||% NA_character_,
      sha256 = user$sha256 %||% NA_character_,
      n_rows = user$n_rows %||% NA_integer_,
      n_patients = user$n_patients %||% NA_integer_,
      n_samples = user$n_samples %||% NA_integer_,
      n_drugs = user$n_drugs %||% NA_integer_
    )
  }) |>
    purrr::list_rbind() |>
    dplyr::arrange(dplyr::desc(.data$created))
}


#' Load a version of the feature table
#'
#' @description
#' Download one version of the feature CSV from the board, verify its checksum,
#' and prepare it for analysis with [prepare_features()].
#'
#' The checksum check can be turned off with
#' `options(drpdash.verify_checksum = FALSE)`. This is meant for builds in which
#' the board was verified beforehand, e.g. in WebAssembly (shinylive), where
#' `digest` returns wrong SHA-256 sums for files of this size.
#' @concept data
#'
#' @inheritParams import_features
#' @param pin_version pins version identifier (see [list_feature_versions()]).
#' If `NULL`, the newest version is used.
#'
#' @return A \link[tibble]{tibble} of prepared features
#' @export
load_features <- function(
  pin_version = NULL,
  board = board_features(),
  name = "features"
) {
  path <- pins::pin_download(board, name, version = pin_version)
  sha256 <- pins::pin_meta(board, name, version = pin_version)$user$sha256
  verify <- isTRUE(getOption("drpdash.verify_checksum", TRUE))
  if (
    verify &&
      !is.null(sha256) &&
      digest::digest(file = path, algo = "sha256") != sha256
  ) {
    cli::cli_abort(
      "Checksum of {.path {basename(path)}} does not match its metadata."
    )
  }
  read_features_csv(path) |>
    prepare_features()
}
