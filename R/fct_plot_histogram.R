#' Build a histogram plotly object
#'
#' @param data A data frame.
#' @param x Name of the numeric variable for the x-axis.
#' @param fill_by Name of a categorical variable to fill by, or `""` / `NULL`.
#' @param facet_by Name of a categorical variable to facet by, or `""` / `NULL`.
#' @param bins Number of histogram bins.
#' @param palette Palette name from global settings. `"default"` keeps ggplot2 hues.
#'
#' @return A plotly object.
#'
#' @noRd
fct_plot_histogram <- function(
  data,
  x,
  fill_by = NULL,
  facet_by = NULL,
  bins = 30L,
  palette = "default"
) {
  use_fill <- !is.null(fill_by) && nzchar(fill_by)
  use_facet <- !is.null(facet_by) && nzchar(facet_by)
  use_custom_palette <- !identical(palette, "default")

  group_vars <- c(
    if (use_fill) fill_by,
    if (use_facet) facet_by
  )
  plot_data <- if (length(group_vars) > 0L) {
    recode_missing_groups(data, group_vars)
  } else {
    data
  }

  p <- ggplot2::ggplot(
    plot_data,
    ggplot2::aes(x = .data[[x]])
  )

  if (use_fill) {
    p <- p + ggplot2::aes(fill = .data[[fill_by]])
  }

  p <- p +
    ggplot2::geom_histogram(
      bins = bins,
      position = if (use_fill) "stack" else "identity",
      alpha = 0.85,
      color = if (use_fill) "white" else NA,
      linewidth = if (use_fill) 0.15 else 0
    ) +
    ggplot2::theme_minimal() +
    ggplot2::labs(
      x = x,
      y = "Count",
      fill = if (use_fill) fill_by else NULL
    )

  if (use_custom_palette && use_fill) {
    p <- add_ggplot_discrete_palette(
      p,
      palette = palette,
      n_fill = palette_level_count(plot_data[[fill_by]])
    )
  }

  if (use_facet) {
    p <- p + ggplot2::facet_wrap(ggplot2::vars(.data[[facet_by]]))
  }

  plotly::ggplotly(
    p,
    tooltip = if (use_fill) {
      c("x", "y", "fill")
    } else {
      c("x", "y")
    }
  ) |>
    normalize_plotly_legend_names() |>
    apply_plotly_theme(show_legend = use_fill)
}
