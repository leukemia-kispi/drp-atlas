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
  column <- rlang::as_name(rlang::enquo(color_fill))
  color_fill_name <- color_fill_name %||% column_label(column)
  palette <- resolve_palette(palette, column)

  if (is.numeric(values)) {
    if (is.null(palette) || !is.null(names(palette))) {
      palette <- "orange_blue"
    }
    limits <- limits %||% range(values, na.rm = TRUE)
    if (!all(is.finite(limits)) || limits[1] == limits[2]) {
      limits <- c(0, 1)
    }
    diverging <- length(palette) == 1 && palette %in% DIVERGING_PALETTES
    return(list(ggplot2::scale_colour_gradientn(
      name = color_fill_name,
      colours = if (diverging) {
        get_hex_colors(palette, 3)
      } else {
        get_hex_colors(palette, 9)
      },
      values = if (diverging) {
        scales::rescale(c(limits[1], midpoint %||% mean(limits), limits[2]))
      },
      limits = limits,
      oob = scales::oob_squish,
      aesthetics = aesthetics,
      na.value = na.value
    )))
  }

  lev <- levels(as.factor(values))
  if (!is.null(names(palette))) {
    # named palette: colors by level, unlisted levels in gray
    cols <- stats::setNames(unname(palette[lev]), lev)
    cols[is.na(cols)] <- na.value
  } else {
    cols <- get_hex_colors(palette %||% "tol", max(length(lev), 1))
    cols <- stats::setNames(cols[seq_along(lev)], lev)
  }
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


#' Palettes centered on a midpoint when used for continuous values
#' @noRd
DIVERGING_PALETTES <- c(
  "orange_blue",
  "orange_violet",
  "purple_turquoise",
  "RdBu",
  "Spectral",
  "PuOr"
)


#' Named color palettes
#'
#' @description
#' Fixed colors per level for features with established color codes. With
#' `palette = "auto"`, a feature uses the named palette of the same name.
#' Levels missing from a palette are drawn in gray.
#' @concept coloring
#'
#' @return Named list of named character vectors
#' @export
named_palettes <- function() {
  list(
    subtype = c(
      `TCF3::HLF` = "#B398C8",
      `TCF3::PBX1` = "#6e689f",
      `ETV6::RUNX1` = "#474174",
      KMT2A = "#d277b4ff",
      `BCR::ABL1` = "#b02f48",
      `Ph-like` = "#e18868",
      PAX5alt = "#f2b5c4",
      Hyperdiploidy = "#8ace8b",
      Hypodiploidy = "#48857d",
      iAMP21 = "#5e8c1f",
      `PICALM::MLLT10` = "#54b5dc",
      TAL1 = "#2570b5",
      TLX3 = "#1d4e5f",
      `NKX2-1` = "#adcde2",
      `NUP214::ABL1` = "#eecb93",
      ZNF384 = "#e8cd37",
      MEF2D = "#a0522d",
      `B-Other` = "#7d7d7d"
    ),
    disease_stage = c(
      `Initial diagnosis` = "#619CFF",
      `1st relapse` = "#C77CFF",
      `Higher relapse` = "#e67db0"
    ),
    risk = c(
      SR = "#7FB3A0",
      MR = "#E0A55A",
      HR = "#C25539"
    ),
    drp_informed = c(
      `DRP-informed` = "#694A82",
      `Non-DRP-informed` = "#BDBDBD"
    ),
    biological_process = c(
      `ABL signaling` = "#FF64B0",
      `Cell cycle` = "#F564DE",
      `Cell death` = "#CE78FA",
      `Differentiation/Epigenetic regulation` = "#7A94FF",
      `DNA replication/damage/repair` = "#20ACF4",
      `Immune regulation` = "#00BAD6",
      `JAK/STAT signaling` = "#00BFA7",
      Metabolism = "#00BD68",
      `PI3K/mTOR/AKT signaling` = "#29B625",
      `Protein transport` = "#8AAA00",
      `Protein turnover` = "#BD9B00",
      `RAS/RAF/MAPK signaling` = "#E08A09",
      `RTK signaling` = "#F8766D",
      Transcription = "#6B4C9A",
      Translation = "#8C564B",
      Other = "gray"
    ),
    pctl_norm_logAUC = c(
      `<P10` = "#C25539",
      `<P33` = "#E0A28F",
      `P33-P66` = "#E5E5E5",
      `>P66` = "#A592B4",
      `>P90` = "#694A82"
    )
  )
}


#' Resolve a palette specification
#'
#' @param palette `NULL`/`"auto"` (named palette of `column` if one exists,
#'   else the default), the name of a named palette, a palette name for
#'   [get_hex_colors()], or a vector of colors
#' @param column Name of the mapped column
#' @return `NULL`, a palette name, or a (named) color vector
#' @noRd
resolve_palette <- function(palette, column = NULL) {
  named <- named_palettes()
  named$biological_processes <- named$biological_process
  if (
    is.null(palette) || identical(palette, "auto") || identical(palette, "")
  ) {
    return(if (!is.null(column) && column %in% names(named)) named[[column]])
  }
  if (length(palette) == 1 && palette %in% names(named)) {
    return(named[[palette]])
  }
  palette
}


#' Plot a named color vector as tiles
#'
#' @param named_colors Named character vector of colors
#'
#' @return A \link[ggplot2]{ggplot} object
#' @export
#'
#' @examples
#' show_color_tiles(named_palettes()$disease_stage)
show_color_tiles <- function(named_colors) {
  tiles <- tibble::tibble(
    name = factor(names(named_colors), levels = rev(names(named_colors))),
    color = unname(named_colors)
  )
  ggplot2::ggplot(
    tiles,
    ggplot2::aes(x = 1, y = .data$name, fill = .data$color)
  ) +
    ggplot2::geom_tile(colour = "white", linewidth = 1) +
    ggplot2::geom_text(
      ggplot2::aes(x = 1.6, label = .data$color),
      hjust = 0,
      size = 3.2
    ) +
    ggplot2::scale_fill_identity() +
    ggplot2::scale_x_continuous(limits = c(0.5, 2.6)) +
    ggplot2::labs(x = NULL, y = NULL) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      axis.text.x = ggplot2::element_blank(),
      panel.grid = ggplot2::element_blank()
    )
}


#' Choices of the palette selectors
#' @noRd
palette_choices <- function() {
  list(
    Automatic = c("Automatic" = "auto"),
    Categorical = c(
      "Subtype colors" = "subtype",
      "Disease stage colors" = "disease_stage",
      "Risk group colors" = "risk",
      "DRP-informed colors" = "drp_informed",
      "Biological process colors" = "biological_process",
      "Percentile colors" = "pctl_norm_logAUC",
      "Tol" = "tol",
      "Miller" = "miller",
      "Miller bright" = "miller_bright",
      "Set 2" = "Set2",
      "Dark 2" = "Dark2",
      "Paired" = "Paired",
      "Hue" = "hue"
    ),
    Continuous = c(
      "Orange - blue" = "orange_blue",
      "Orange - violet" = "orange_violet",
      "Purple - turquoise" = "purple_turquoise",
      "Green - blue" = "green_blue",
      "Sunset" = "sunset",
      "Red - blue" = "RdBu",
      "Spectral" = "Spectral",
      "Viridis-like (YlGnBu)" = "YlGnBu"
    )
  )
}
