#' @importFrom rlang .data := %||%
#' @importFrom stats median
NULL

utils::globalVariables(c(
  "drug_name",
  "norm_logAUC",
  "rank_norm_logAUC",
  "logEC50",
  "sid",
  "pid",
  "sample_label",
  ".tooltip",
  ".data_id",
  ".x",
  ".y",
  "group",
  "sensitivity",
  "effect",
  "adj_p_value",
  "n_total",
  "drug_label",
  "xmin",
  "xmax",
  "annotation",
  "y_position",
  ".label",
  ".highlight",
  "rank",
  "sample_descriptor"
))

#' Maximum that returns NA instead of -Inf for all-missing input
#' @noRd
safe_max <- function(x) {
  if (all(is.na(x))) NA_real_ else max(x, na.rm = TRUE)
}

#' Significance stars for p-values
#'
#' @param p Numeric vector of p-values
#'
#' @return Character vector
#' @export
signif_stars <- function(p) {
  dplyr::case_when(
    is.na(p) ~ "",
    p < 0.001 ~ "***",
    p < 0.01 ~ "**",
    p < 0.05 ~ "*",
    TRUE ~ "ns"
  )
}

#' Format p-values for tables and tooltips
#' @noRd
format_p <- function(p) {
  ifelse(is.na(p), "n/a", format.pval(p, digits = 2, eps = 1e-4))
}

#' HTML-escape tooltip content
#' @noRd
esc <- function(x) {
  htmltools::htmlEscape(as.character(x))
}

#' Name of this package
#'
#' A constant rather than a literal in `system.file(package = )`, which
#' shinylive's dependency scan would take for a package to install in
#' WebAssembly builds, where the R files are sourced instead.
#' @noRd
PACKAGE <- "drpatlas"
