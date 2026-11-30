#' Aggregate responses to the unit of analysis
#'
#' @description
#' Statistical tests should treat independent observations. Several samples of
#' the same patient (e.g. diagnosis and relapse) are not independent, so with
#' `unit = "patient"` they are summarized to their median per patient (and per
#' level of the grouping variables). With `unit = "sample"` the table is
#' returned unchanged.
#' @concept scoring
#'
#' @param tbl A \link[tibble]{tibble} as returned by [prepare_features()]
#' @param metric Character name of the metric column
#' @param by Character vector of grouping columns (kept in the output)
#' @param unit Either `"sample"` or `"patient"`
#'
#' @return A \link[tibble]{tibble}
#' @export
aggregate_response <- function(tbl, metric, by, unit = c("sample", "patient")) {
  unit <- rlang::arg_match(unit)
  if (unit == "sample") {
    return(tbl)
  }
  keys <- unique(c("pid", by))
  key <- group_ids(tbl, keys)
  values <- average_within(tbl[[metric]], key, stats::median)
  # one row per group, in sorted group order
  first <- which(!duplicated(key))
  first <- first[order(key[first])]
  out <- tibble::as_tibble(tbl[first, keys])
  out[[metric]] <- values[first]
  out[!is.na(out[[metric]]), ]
}


#' Run a two-sample test and return its p-value
#'
#' @param x,y Numeric vectors
#' @param test `"wilcox.test"` or `"t.test"`
#'
#' @return p-value or `NA` if the test cannot be computed
#' @noRd
two_sample_p <- function(x, y, test) {
  x <- x[!is.na(x)]
  y <- y[!is.na(y)]
  min_n <- if (test == "t.test") 2 else 1
  if (length(x) < min_n || length(y) < min_n) {
    return(NA_real_)
  }
  fn <- switch(test, wilcox.test = stats::wilcox.test, t.test = stats::t.test)
  tryCatch(
    suppressWarnings(fn(x, y, paired = FALSE)$p.value),
    error = function(e) NA_real_
  )
}


#' Compare drug responses between groups
#'
#' @description
#' Pairwise comparison of a metric between the levels of `x`, separately for
#' each drug. This is the statistic behind the brackets of
#' [plot_distribution()]; p-values are adjusted across all drugs and
#' comparisons.
#' @concept scoring
#'
#' @param tbl A \link[tibble]{tibble} as returned by [prepare_features()]
#' @param x <[`data-masking`][rlang::args_data_masking]> Grouping column
#' @param metric <[`data-masking`][rlang::args_data_masking]> Metric column
#' @param comparisons List of length-2 character vectors of levels of `x` to
#' compare. If `NULL`, all pairs of levels present in the data.
#' @param test `"wilcox.test"` (Wilcoxon rank sum) or `"t.test"` (Welch)
#' @param unit `"patient"` (median per patient, default) or `"sample"`
#' @param padj_method Multiple testing correction, see \link[stats]{p.adjust}
#'
#' @return A \link[tibble]{tibble} with one row per drug and comparison
#' @export
compare_groups <- function(
  tbl,
  x,
  metric = norm_logAUC,
  comparisons = NULL,
  test = c("wilcox.test", "t.test"),
  unit = c("patient", "sample"),
  padj_method = "BH"
) {
  test <- rlang::arg_match(test)
  unit <- rlang::arg_match(unit)
  x_name <- rlang::as_name(rlang::enquo(x))
  metric_name <- rlang::as_name(rlang::enquo(metric))

  data <- tbl |>
    dplyr::filter(!is.na(.data[[x_name]]), !is.na(.data[[metric_name]])) |>
    aggregate_response(metric_name, by = c("drug_name", x_name), unit = unit)

  if (is.null(comparisons)) {
    lv <- levels(droplevels(as.factor(data[[x_name]])))
    comparisons <- if (length(lv) >= 2) {
      utils::combn(lv, 2, simplify = FALSE)
    } else {
      list()
    }
  }

  empty <- tibble::tibble(
    drug_name = character(),
    group1 = character(),
    group2 = character(),
    n1 = integer(),
    n2 = integer(),
    median1 = double(),
    median2 = double(),
    p_value = double(),
    adj_p_value = double(),
    p_signif = character()
  )
  if (length(comparisons) == 0 || nrow(data) == 0) {
    return(empty)
  }

  # one result per drug and comparison, collected as vectors: building a
  # tibble per comparison would take most of the time
  drug <- data$drug_name
  if (!is.factor(drug)) {
    drug <- factor(drug, levels = sort(unique(drug), method = "radix"))
  }
  by_drug <- split(seq_len(nrow(data)), drug, drop = TRUE)
  values <- data[[metric_name]]
  groups <- as.character(data[[x_name]])
  group1 <- vapply(comparisons, \(pair) as.character(pair[[1]]), "")
  group2 <- vapply(comparisons, \(pair) as.character(pair[[2]]), "")
  res <- vapply(
    by_drug,
    \(idx) {
      v <- values[idx]
      g <- groups[idx]
      vapply(
        seq_along(comparisons),
        \(i) {
          v1 <- v[g == group1[i]]
          v2 <- v[g == group2[i]]
          c(
            length(v1),
            length(v2),
            if (length(v1)) stats::median(v1) else NA_real_,
            if (length(v2)) stats::median(v2) else NA_real_,
            two_sample_p(v1, v2, test)
          )
        },
        numeric(5)
      )
    },
    matrix(0, 5, length(comparisons))
  )
  res <- matrix(res, nrow = 5)
  n_drugs <- length(by_drug)
  tibble::tibble(
    drug_name = rep(names(by_drug), each = length(comparisons)),
    group1 = rep(group1, times = n_drugs),
    group2 = rep(group2, times = n_drugs),
    n1 = as.integer(res[1, ]),
    n2 = as.integer(res[2, ]),
    median1 = res[3, ],
    median2 = res[4, ],
    p_value = res[5, ]
  ) |>
    dplyr::mutate(
      adj_p_value = stats::p.adjust(.data$p_value, method = padj_method),
      p_signif = signif_stars(.data$adj_p_value)
    )
}


#' Differential drug response between two sample groups
#'
#' @description
#' For each drug, compare a metric between two freely defined sample groups:
#' effect size, p-value, adjusted p-value and a sensitivity call. This is the
#' statistic behind [plot_volcano()].
#'
#' The effect size is the log2 fold change of the group means
#' (group 1 / group 2) for non-negative metrics such as `norm_logAUC`.
#' For metrics that can be zero or negative (`logEC50`) a ratio is not
#' meaningful and the difference of the means is used instead.
#' @concept scoring
#'
#' @param tbl A \link[tibble]{tibble} as returned by [prepare_features()]
#' @param .group1,.group2 <[`data-masking`][rlang::args_data_masking]>
#' Expressions returning a logical vector selecting the samples of each group.
#' Samples matching both are assigned to group 1.
#' @param metric <[`data-masking`][rlang::args_data_masking]> Metric column
#' @param test `"t.test"` (Welch, default) or `"wilcox.test"`
#' @param padj_method Multiple testing correction, see \link[stats]{p.adjust}
#' @param unit `"sample"` (default) or `"patient"` (median per patient)
#' @param sig_level Significance level on the adjusted p-value
#' @param log2fc_level Minimum absolute effect size for a sensitivity call
#'
#' @return A \link[tibble]{tibble} with one row per drug
#' @export
differential_response <- function(
  tbl,
  .group1,
  .group2,
  metric = norm_logAUC,
  test = c("t.test", "wilcox.test"),
  padj_method = "fdr",
  unit = c("sample", "patient"),
  sig_level = 0.05,
  log2fc_level = 0.1
) {
  test <- rlang::arg_match(test)
  unit <- rlang::arg_match(unit)
  metric_name <- rlang::as_name(rlang::enquo(metric))

  data <- tbl |>
    dplyr::mutate(
      group = dplyr::case_when(
        {{ .group1 }} ~ "group1",
        {{ .group2 }} ~ "group2",
        .default = NA_character_
      )
    ) |>
    dplyr::filter(!is.na(.data$group), !is.na(.data[[metric_name]])) |>
    aggregate_response(metric_name, by = c("drug_name", "group"), unit = unit)

  ratio <- nrow(data) > 0 && all(data[[metric_name]] >= 0)

  data |>
    dplyr::group_by(.data$drug_name) |>
    dplyr::summarise(
      n1 = sum(.data$group == "group1"),
      n2 = sum(.data$group == "group2"),
      mean1 = mean(.data[[metric_name]][.data$group == "group1"]),
      mean2 = mean(.data[[metric_name]][.data$group == "group2"]),
      p_value = two_sample_p(
        .data[[metric_name]][.data$group == "group1"],
        .data[[metric_name]][.data$group == "group2"],
        test
      ),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      drug_name = as.character(.data$drug_name),
      n_total = .data$n1 + .data$n2,
      effect = if (ratio) {
        log2(.data$mean1 / .data$mean2)
      } else {
        .data$mean1 - .data$mean2
      },
      effect_type = if (ratio) "log2FC" else "difference"
    ) |>
    dplyr::filter(is.finite(.data$effect), !is.na(.data$p_value)) |>
    dplyr::mutate(
      adj_p_value = stats::p.adjust(.data$p_value, method = padj_method),
      sensitivity = factor(
        dplyr::case_when(
          .data$effect > log2fc_level &
            .data$adj_p_value < sig_level ~ "less sensitive",
          .data$effect < -log2fc_level &
            .data$adj_p_value < sig_level ~ "more sensitive",
          .default = "not significant"
        ),
        levels = c("more sensitive", "less sensitive", "not significant")
      )
    ) |>
    dplyr::arrange(.data$adj_p_value)
}
