#' Custom color palettes
#'
#' @description
#' The color palettes used by the plots of this app.
#' @concept coloring
#'
#' @return Named list of HEX color vectors
#' @export
custom_palettes <- function() {
  list(
    orange_blue = c("#C25539", "#F0F0F0", "#3F7E9B"),
    orange_violet = c("#C25539", "#F0F0F0", "#694a82"),
    purple_turquoise = c("#942A4E", "#F0F0F0", "#00687D"),
    green_blue = c("#A5CD91", "#37878D", "#2B3270"),
    sunset = c("#1D457F", "#61599D", "#C36377", "#EB7F54", "#F2AF4A"),
    miller = c(
      "#4F6980",
      "#7DA099",
      "#A8BB98",
      "#CE9F61",
      "#C66B51",
      "#A72B55"
    ),
    tol = c(
      "#332288",
      "#6699CC",
      "#88CCEE",
      "#44AA99",
      "#117733",
      "#999933",
      "#DDCC77",
      "#e89643",
      "#e85243",
      "#A72B55",
      "#a3a3a3"
    ),
    miller_bright = c(
      "#5B4082",
      "#1a6299",
      "#1a8699",
      "#1a9988",
      "#1a9957",
      "#59991a",
      "#cbd152",
      "#e8bb25",
      "#e88725",
      "#e82525",
      "#A72B55",
      "#a3a3a3"
    )
  )
}


#' HEX colors from a palette
#'
#' @description
#' Extract `n` HEX colors from a named palette: a palette from
#' [custom_palettes()], an \link[RColorBrewer]{RColorBrewer} palette, `"hue"`,
#' or a vector of colors. Append `_r` to the name to reverse the palette.
#' @concept coloring
#'
#' @param name Palette name or character vector of colors
#' @param n Number of colors
#'
#' @return Character vector of HEX colors
#' @export
#'
#' @examples
#' get_hex_colors("orange_blue", 5)
#' get_hex_colors("Set2_r", 3)
get_hex_colors <- function(name, n = 3) {
  if (
    length(name) > 1 || startsWith(name, "#") || name %in% grDevices::colors()
  ) {
    return(grDevices::colorRampPalette(name)(n))
  }
  reverse <- endsWith(name, "_r")
  base <- if (reverse) substr(name, 1, nchar(name) - 2) else name
  palettes <- custom_palettes()

  cols <- if (base %in% names(palettes)) {
    palettes[[base]]
  } else if (base == "hue") {
    scales::hue_pal()(n)
  } else if (base %in% rownames(RColorBrewer::brewer.pal.info)) {
    RColorBrewer::brewer.pal(
      RColorBrewer::brewer.pal.info[base, "maxcolors"],
      base
    )
  } else {
    cli::cli_abort("Unknown palette {.val {name}}.")
  }
  if (reverse) {
    cols <- rev(cols)
  }
  if (length(cols) >= n && base != "hue") {
    # discrete palettes: use the first n distinct colors instead of interpolating
    is_diverging <- base %in%
      c("orange_blue", "orange_violet", "purple_turquoise")
    if (!is_diverging) {
      return(cols[seq_len(n)])
    }
  }
  grDevices::colorRampPalette(cols)(n)
}


#' Add a custom color and fill scale
#'
#' @description
#' Choose a continuous or discrete color/fill scale depending on the type of
#' the mapped variable. Discrete colors
#' are assigned on all factor levels so they stay stable when filters change.
#' @concept coloring
#'
#' @param data \link[tibble]{tibble} passed to \link[ggplot2]{ggplot}
#' @param color_fill <[`data-masking`][rlang::args_data_masking]> Column mapped
#' to color and/or fill
#' @param aesthetics Aesthetics the scale applies to
#' @param palette Palette name or vector of colors (see [get_hex_colors()]).
#' Defaults to `"orange_blue"` (continuous) and `"tol"` (discrete).
#' @param limits Numeric limits of a continuous scale
#' @param midpoint Midpoint of a continuous scale
#' @param color_fill_name Legend title
#' @param na.value Color of missing values
#'
#' @return A list of ggplot2 scales
#' @export
scale_color_fill_custom <- function(
  data,
  color_fill,
  aesthetics = c("colour", "fill"),
  palette = NULL,
  limits = NULL,
  midpoint = NULL,
  color_fill_name = NULL,
  na.value = "gray"
) {
  values <- dplyr::pull(data, {{ color_fill }})
  color_fill_name <- color_fill_name %||%
    column_label(rlang::as_name(rlang::enquo(color_fill)))

  if (is.numeric(values)) {
    cmap <- get_hex_colors(palette %||% "orange_blue", 3)
    limits <- limits %||% range(values, na.rm = TRUE)
    if (!all(is.finite(limits)) || limits[1] == limits[2]) {
      limits <- c(0, 1)
    }
    return(list(ggplot2::scale_colour_gradientn(
      name = color_fill_name,
      colours = cmap,
      values = scales::rescale(c(
        limits[1],
        midpoint %||% mean(limits),
        limits[2]
      )),
      limits = limits,
      oob = scales::oob_squish,
      aesthetics = aesthetics,
      na.value = na.value
    )))
  }

  lev <- levels(as.factor(values))
  cols <- get_hex_colors(palette %||% "tol", max(length(lev), 1))
  cols <- stats::setNames(cols[seq_along(lev)], lev)
  cols[lev == NA_LEVEL] <- na.value
  # colors are assigned on all levels (stable across filters), the legend
  # only lists the levels present
  present <- lev[lev %in% as.character(values)]
  list(ggplot2::scale_colour_manual(
    name = color_fill_name,
    values = cols,
    limits = present,
    aesthetics = aesthetics,
    na.value = na.value
  ))
}
