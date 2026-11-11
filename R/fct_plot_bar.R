#' Build a bar chart plotly object
#'
#' @param data A data frame.
#' @param x Name of the categorical variable for the x-axis.
#' @param fill_by Name of a categorical variable to fill by, or `""` / `NULL`
#'   for no fill grouping.
#' @param facet_by Name of a categorical variable to facet by, or `""` / `NULL`
#'   for no faceting.
#' @param position Bar position: `"stack"`, `"dodge"`, or `"fill"`.
#' @param flip Logical. If `TRUE`, flip coordinates.
#' @param palette Palette name from the global settings (see
#'   [palette_choices()]). `"default"` keeps ggplot2's built-in fill scale.
#'
#' @return A plotly object.
#'
#' @noRd
fct_plot_bar <- function(
  data,
  x,
  fill_by = NULL,
  facet_by = NULL,
  position = "stack",
  flip = FALSE,
  palette = "default"
) {
  use_fill <- !is.null(fill_by) && nzchar(fill_by)
  use_facet <- !is.null(facet_by) && nzchar(facet_by)
  use_custom_palette <- !identical(palette, "default")

  plot_data <- recode_missing_groups(
    data,
    c(if (use_fill) fill_by, if (use_facet) facet_by)
  )

  p <- ggplot2::ggplot(
    plot_data,
    ggplot2::aes(
      x = .data[[x]],
      text = glue::glue("{x}: {.data[[x]]}")
    )
  )

  if (use_fill) {
    p <- p + ggplot2::aes(fill = .data[[fill_by]])
  } else {
    p <- p + ggplot2::aes(fill = .data[[x]])
  }

  p <- p +
    ggplot2::geom_bar(position = position) +
    ggplot2::theme_minimal() +
    ggplot2::labs(
      x = x,
      y = if (identical(position, "fill")) "Proportion" else "Count",
      fill = if (use_fill) fill_by else NULL
    )

  if (use_custom_palette) {
    fill_var <- if (use_fill) fill_by else x
    p <- add_ggplot_discrete_palette(
      p,
      palette = palette,
      n_fill = palette_level_count(plot_data[[fill_var]])
    )
  }

  if (!use_fill) {
    p <- p + ggplot2::guides(fill = "none")
  }

  if (use_facet) {
    p <- p + ggplot2::facet_wrap(ggplot2::vars(.data[[facet_by]]))
  }
  if (isTRUE(flip)) {
    p <- p + ggplot2::coord_flip()
  }

  plotly::ggplotly(p, tooltip = "text") |>
    normalize_plotly_legend_names() |>
    apply_plotly_theme(show_legend = use_fill)
}
