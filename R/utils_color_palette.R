#' Named palette choices for the global app selector
#'
#' @return A named character vector suitable for `selectInput` choices.
#'
#' @noRd
palette_choices <- function() {
  c(
    "Default" = "default",
    "Viridis" = "viridis",
    "Plasma" = "plasma",
    "Inferno" = "inferno",
    "Set2" = "set2",
    "Plotly" = "plotly",
    "RdBu (diverging)" = "rdbu"
  )
}

#' Resolve palette name from shared reactive state
#'
#' @param r Shared reactive values.
#'
#' @return A palette name string.
#'
#' @noRd
resolve_color_palette <- function(r) {
  r$color_palette %||% "default"
}

#' Original association-matrix blues (sequential)
#'
#' @noRd
.default_assoc_colorscale <- function() {
  list(
    c(0.0, "#f7fbff"),
    c(0.25, "#9ecae1"),
    c(0.5, "#4292c6"),
    c(0.75, "#2171b5"),
    c(1.0, "#084594")
  )
}

#' Original correlation diverging scale (ColorBrewer RdBu)
#'
#' @noRd
.default_correlation_colorscale <- function() {
  list(
    c(0.0, "#67001f"),
    c(0.1, "#b2182b"),
    c(0.2, "#d6604d"),
    c(0.3, "#f4a582"),
    c(0.4, "#fddbc7"),
    c(0.5, "#f7f7f7"),
    c(0.6, "#d1e5f0"),
    c(0.7, "#92c5de"),
    c(0.8, "#4393c3"),
    c(0.9, "#2166ac"),
    c(1.0, "#053061")
  )
}

#' Discrete colors for native plotly traces
#'
#' @param n Number of colors required.
#' @param palette Palette name from [palette_choices()].
#'
#' @return Character vector of hex colors.
#'
#' @noRd
get_discrete_palette <- function(n, palette = "default") {
  n <- max(as.integer(n), 1L)

  if (identical(palette, "default") || identical(palette, "plotly")) {
    base <- c(
      "#636EFA",
      "#EF553B",
      "#00CC96",
      "#AB63FA",
      "#FFA15A",
      "#19D3F3",
      "#FF6692",
      "#B6E880",
      "#FF97FF",
      "#FECB52"
    )
    return(base[((seq_len(n) - 1L) %% length(base)) + 1L])
  }

  if (identical(palette, "set2")) {
    base <- c(
      "#66C2A5",
      "#FC8D62",
      "#8DA0CB",
      "#E78AC3",
      "#A6D854",
      "#FFD92F",
      "#E5C494",
      "#B3B3B3"
    )
    return(base[((seq_len(n) - 1L) %% length(base)) + 1L])
  }

  option <- if (
    palette %in% c("viridis", "plasma", "inferno", "magma", "cividis")
  ) {
    palette
  } else {
    "viridis"
  }

  viridis::viridis(n, option = option)
}

#' Continuous colorscale for native plotly heatmaps
#'
#' @param palette Palette name from [palette_choices()].
#' @param diverging Logical. If `TRUE`, use a diverging scale anchored at zero.
#'
#' @return A plotly colorscale list.
#'
#' Count distinct values for a palette scale (minimum 1)
#'
#' @noRd
palette_level_count <- function(x) {
  max(1L, dplyr::n_distinct(x, na.rm = TRUE))
}

#' Apply global discrete palette scales to a ggplot object (pre-ggplotly)
#'
#' @param p A ggplot object.
#' @param palette Palette name from [palette_choices()].
#' @param n_fill Levels for `scale_fill_manual()`; `NULL` to skip.
#' @param n_color Levels for `scale_color_manual()`; `NULL` to skip.
#'
#' @noRd
add_ggplot_discrete_palette <- function(
  p,
  palette = "default",
  n_fill = NULL,
  n_color = NULL
) {
  if (identical(palette, "default")) {
    return(p)
  }
  if (!is.null(n_fill)) {
    p <- p +
      ggplot2::scale_fill_manual(
        values = get_discrete_palette(as.integer(n_fill), palette),
        drop = FALSE
      )
  }
  if (!is.null(n_color)) {
    p <- p +
      ggplot2::scale_color_manual(
        values = get_discrete_palette(as.integer(n_color), palette),
        drop = FALSE
      )
  }
  p
}

get_continuous_colorscale <- function(palette = "default", diverging = FALSE) {
  if (identical(palette, "default")) {
    return(
      if (isTRUE(diverging)) {
        .default_correlation_colorscale()
      } else {
        .default_assoc_colorscale()
      }
    )
  }

  if (isTRUE(diverging) || identical(palette, "rdbu")) {
    return(.default_correlation_colorscale())
  }

  option <- if (
    palette %in% c("viridis", "plasma", "inferno", "magma", "cividis")
  ) {
    palette
  } else {
    "viridis"
  }

  cols <- viridis::viridis(11, option = option)
  purrr::map2(
    seq(0, 1, length.out = length(cols)),
    cols,
    \(pos, col) c(pos, col)
  )
}
