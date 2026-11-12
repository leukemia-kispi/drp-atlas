#' Sample metadata columns of the feature table
#' @noRd
META_COLUMNS <- c("diagnosis", "disease_stage", "subtype", "tissue", "fresh")

#' Drug response metrics of the feature table
#' @noRd
METRIC_COLUMNS <- c("norm_logAUC", "rank_norm_logAUC", "logEC50")

#' Display labels
#' @noRd
META_LABELS <- c(
  diagnosis = "Diagnosis",
  disease_stage = "Disease stage",
  subtype = "Subtype",
  tissue = "Tissue",
  fresh = "Fresh / frozen"
)

#' @noRd
METRIC_LABELS <- c(
  norm_logAUC = "norm logAUC",
  rank_norm_logAUC = "rank norm logAUC",
  logEC50 = "logEC50"
)

#' Levels that follow a clinical rather than a frequency order
#' @noRd
LEVEL_ORDER <- list(
  disease_stage = c("Initial diagnosis", "1st relapse", "Higher relapse")
)

#' Replacement for missing metadata
#' @noRd
NA_LEVEL <- "Unspecified"


#' Human readable label of a column
#'
#' @description
#' Label of a metadata or metric column for axes and legends; unknown names
#' are returned with underscores replaced by spaces.
#' @concept transforming
#'
#' @param x Character vector of column names
#'
#' @return Character vector of labels
#' @export
column_label <- function(x) {
  labels <- c(META_LABELS, METRIC_LABELS, drug_name = "Drug", group = "Group")
  out <- unname(labels[x])
  ifelse(is.na(out), stringr::str_replace_all(x, "_", " "), out)
}


#' Calculate average drug response
#'
#' @description
#' Calculate the average (mean or median) response across grouping variables,
#' e.g. Idarubicin measured on several plates of the same sample.
#' @concept transforming
#'
#' @param tbl A \link[tibble]{tibble} with at least the columns in `by` and the
#' metrics selected in `...`
#' @param ... <[`tidy-select`][dplyr::dplyr_tidy_select]> Metric columns to average
#' @param by Character vector of variables to use for grouping
#' @param FUN Function used for averaging; called with `na.rm = TRUE`
#'
#' @return A \link[tibble]{tibble} with one row per combination of `by`
#' @export
average_response <- function(
  tbl,
  ...,
  by = c("drug_name", "sid", "pid"),
  FUN = stats::median
) {
  metrics <- names(tidyselect::eval_select(rlang::expr(c(...)), tbl))
  if (length(metrics) == 0) {
    cli::cli_warn("No metric has been selected.")
  }
  avg <- function(x) {
    out <- FUN(x, na.rm = TRUE)
    if (is.nan(out)) NA_real_ else out
  }
  tbl |>
    dplyr::group_by(dplyr::across(dplyr::all_of(by))) |>
    dplyr::mutate(dplyr::across(dplyr::all_of(metrics), avg)) |>
    dplyr::ungroup() |>
    dplyr::distinct(dplyr::across(dplyr::all_of(by)), .keep_all = TRUE)
}


#' Prepare a feature table for analysis
#'
#' @description
#' Collapse repeated sample x drug measurements to their median, replace
#' missing metadata with
#' `"Unspecified"`, encode metadata as factors and add sample labels
#' ([compute_patient_sample_descriptor()]).
#' @concept transforming
#'
#' @param tbl A \link[tibble]{tibble} as returned by [read_features_csv()]
#'
#' @return A \link[tibble]{tibble} with one row per sample and drug
#' @export
prepare_features <- function(tbl) {
  tbl |>
    average_response(dplyr::all_of(METRIC_COLUMNS), FUN = stats::median) |>
    dplyr::mutate(
      dplyr::across(
        dplyr::all_of(META_COLUMNS),
        \(x) dplyr::coalesce(x, NA_LEVEL)
      ),
      dplyr::across(dplyr::all_of(META_COLUMNS), \(x) {
        order_levels(x, dplyr::cur_column())
      }),
      sample_label = compute_patient_sample_descriptor(
        .data$pid,
        .data$sid,
        .data$diagnosis,
        .data$disease_stage
      ),
      sample_descriptor = paste(
        .data$sample_label,
        .data$diagnosis,
        .data$disease_stage,
        sep = " \u00b7 "
      ),
      drug_name = factor(
        .data$drug_name,
        levels = sort(unique(.data$drug_name))
      )
    ) |>
    dplyr::arrange(.data$sid, .data$drug_name)
}

#' Order factor levels clinically if known, else by sample frequency
#' @noRd
order_levels <- function(x, column) {
  if (column %in% names(LEVEL_ORDER)) {
    lv <- LEVEL_ORDER[[column]]
    lv <- c(lv[lv %in% x], sort(setdiff(unique(x), c(lv, NA_LEVEL))))
  } else {
    lv <- names(sort(table(x), decreasing = TRUE))
    lv <- setdiff(lv, NA_LEVEL)
  }
  if (NA_LEVEL %in% x) {
    lv <- c(lv, NA_LEVEL)
  }
  factor(x, levels = lv)
}


#' One row per sample
#'
#' @description
#' Reduce a feature table to its sample metadata.
#' @concept transforming
#'
#' @param tbl A \link[tibble]{tibble} as returned by [prepare_features()]
#'
#' @return A \link[tibble]{tibble} with one row per sample
#' @export
sample_table <- function(tbl) {
  tbl |>
    dplyr::distinct(
      .data$pid,
      .data$sid,
      .data$sample_label,
      .data$sample_descriptor,
      dplyr::across(dplyr::all_of(META_COLUMNS))
    ) |>
    dplyr::arrange(.data$sid)
}


#' Filter features by metadata levels
#'
#' @description
#' Keep the samples whose metadata are within the selected levels.
#' @concept transforming
#'
#' @param tbl A \link[tibble]{tibble} as returned by [prepare_features()]
#' @param filters Named list of character vectors with the selected levels per
#' metadata column. Columns absent from `filters` are not filtered.
#'
#' @return The filtered \link[tibble]{tibble}
#' @export
filter_features <- function(tbl, filters = list()) {
  for (col in intersect(names(filters), names(tbl))) {
    tbl <- tbl[tbl[[col]] %in% filters[[col]], , drop = FALSE]
  }
  tbl
}


#' Calculate rank of a metric
#'
#' @description
#' Percentile rank (cumulative distribution) of a metric per drug: samples that do not respond (value at the
#' maximum, e.g. `norm_logAUC = 1`) are ranked among themselves, all others
#' among the responders. Used to rank samples against a filtered cohort
#' instead of the full cohort of the exported dataset.
#' @concept scoring
#'
#' @param tbl A \link[tibble]{tibble}
#' @param metric <[`data-masking`][rlang::args_data_masking]> Metric column to rank
#' @param by <[`data-masking`][rlang::args_data_masking]> Column to group by
#' @param name Name of the resulting column. Defaults to `rank_<metric>`.
#'
#' @return `tbl` with an added (or replaced) rank column
#' @export
calculate_rank <- function(
  tbl,
  metric = norm_logAUC,
  by = drug_name,
  name = NULL
) {
  name <- name %||% paste0("rank_", rlang::as_name(rlang::enquo(metric)))
  tbl |>
    dplyr::group_by({{ by }}) |>
    dplyr::mutate(
      .resistant = {{ metric }} >= safe_max({{ metric }})
    ) |>
    dplyr::group_by({{ by }}, .data$.resistant) |>
    dplyr::mutate("{name}" := dplyr::cume_dist({{ metric }})) |>
    dplyr::ungroup() |>
    dplyr::select(-".resistant")
}


#' Compute a patient-sample descriptor
#'
#' @description
#' Patient-sample descriptor in the format
#' `<diagnosis_key>-<pid_pad>.<sid_pad>-<disease_stage_key>`, e.g.
#' `B-0025.0021-D` or `T-0031.0040-R1`. The diagnosis key is `B` (BCP-ALL),
#' `T` (T-ALL), `M` (AML) or `O` (other); the disease stage key is `D`
#' (initial diagnosis), `R1` (1st relapse), `R<n>` (n-th relapse) or `R2+`
#' (higher relapse, when the relapse number is not available). The sample
#' origin suffix (`-p`, `-x1`) is omitted.
#' @concept transforming
#'
#' @param pid,sid Integer patient and sample identifiers
#' @param diagnosis Character diagnosis, e.g. `"BCP-ALL"`
#' @param disease_stage Character disease stage, e.g. `"1st relapse"`
#'
#' @return Character vector of descriptors
#' @export
#'
#' @examples
#' compute_patient_sample_descriptor(25, 21, "BCP-ALL", "Initial diagnosis")
#' compute_patient_sample_descriptor(31, 40, "T-ALL", "2nd relapse")
compute_patient_sample_descriptor <- function(
  pid,
  sid,
  diagnosis,
  disease_stage
) {
  diagnosis <- as.character(diagnosis)
  disease_stage <- as.character(disease_stage)
  diagnosis_key <- dplyr::case_when(
    diagnosis == "BCP-ALL" ~ "B",
    diagnosis == "T-ALL" ~ "T",
    diagnosis == "AML" ~ "M",
    .default = "O"
  )
  relapse_n <- suppressWarnings(as.integer(
    stringr::str_extract(disease_stage, "^\\d+(?=(st|nd|rd|th) relapse)")
  ))
  disease_stage_key <- dplyr::case_when(
    disease_stage == "Initial diagnosis" ~ "D",
    !is.na(relapse_n) ~ paste0("R", relapse_n),
    disease_stage == "Higher relapse" ~ "R2+",
    .default = "U"
  )
  sprintf(
    "%s-%04d.%04d-%s",
    diagnosis_key,
    as.integer(pid),
    as.integer(sid),
    disease_stage_key
  )
}
