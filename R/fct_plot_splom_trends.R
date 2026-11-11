#' Long-format panel data for a full SPLOM grid (blank diagonal panels)
#'
#' @noRd
prep_splom_trends_long <- function(data, vars, color_var = NULL) {
  vars <- as.character(vars)
  panel_levels <- factor(vars, levels = vars)

  grids <- tidyr::expand_grid(
    panel_row = panel_levels,
    panel_col = panel_levels
  ) |>
    dplyr::filter(
      as.character(.data$panel_row) != as.character(.data$panel_col)
    )

  use_color <- !is.null(color_var) &&
    nzchar(color_var) &&
    color_var %in% names(data)

  purrr::pmap_dfr(
    list(grids$panel_row, grids$panel_col),
    function(panel_row, panel_col) {
      pr <- as.character(panel_row)
      pc <- as.character(panel_col)
      out <- data.frame(
        panel_row = panel_row,
        panel_col = panel_col,
        x = data[[pc]],
        y = data[[pr]],
        stringsAsFactors = FALSE
      )
      if (use_color) {
        out$group <- data[[color_var]]
      }
      out
    }
  )
}

#' @noRd
check_splom_trends_layers <- function(
  show_points,
  show_smooth_overall,
  show_smooth_by_strata,
  color_var
) {
  strata_active <- isTRUE(show_smooth_by_strata) &&
    !is.null(color_var) &&
    nzchar(color_var)
  if (isTRUE(show_smooth_by_strata) && !strata_active) {
    return("Stratified smooth requires Color by to be set.")
  }
  if (
    !isTRUE(show_points) &&
      !isTRUE(show_smooth_overall) &&
      !strata_active
  ) {
    return(
      "Enable points, an overall smooth, and/or a stratified smooth."
    )
  }
  NULL
}

#' @noRd
validate_splom_trends_layers <- function(
  show_points,
  show_smooth_overall,
  show_smooth_by_strata,
  color_var
) {
  err <- check_splom_trends_layers(
    show_points,
    show_smooth_overall,
    show_smooth_by_strata,
    color_var
  )
  if (!is.null(err)) {
    rlang::abort(err, arg = "show_smooth_by_strata")
  }
}

#' Build a scatterplot matrix with optional smooths (ggplotly)
#'
#' @param data A data frame.
#' @param vars Character vector of numeric variable names (≥2).
#' @param color_var Name of a categorical variable to colour by, or `""` / `NULL`.
#' @param show_points Show scatter points.
#' @param show_smooth_overall Show one smooth line per panel (all data).
#' @param show_smooth_by_strata Show smooth lines by strata (`color_var`).
#' @param show_confidence Show 95% confidence bands on smooths (`se = TRUE`).
#' @param point_alpha Alpha transparency for scatter points (`0`–`1`).
#'
#' @return A plotly object.
#'
#' @noRd
fct_plot_splom_trends <- function(
  data,
  vars,
  color_var = NULL,
  show_points = FALSE,
  show_smooth_overall = TRUE,
  show_smooth_by_strata = FALSE,
  show_confidence = TRUE,
  point_alpha = 0.3,
  palette = "default"
) {
  color_var <- color_var %||% ""
  validate_splom_trends_layers(
    show_points,
    show_smooth_overall,
    show_smooth_by_strata,
    color_var
  )

  plot_data <- prep_splom_trends_long(data, vars, color_var)
  use_color <- nzchar(color_var) && color_var %in% names(data)
  if (use_color) {
    plot_data <- recode_missing_groups(plot_data, "group")
  }

  p <- ggplot2::ggplot(
    plot_data,
    ggplot2::aes(x = .data$x, y = .data$y)
  ) +
    ggplot2::theme_minimal() +
    ggplot2::facet_grid(
      rows = ggplot2::vars(.data$panel_row),
      cols = ggplot2::vars(.data$panel_col),
      scales = "free"
    )

  if (isTRUE(show_points) && use_color) {
    p <- p +
      ggplot2::geom_point(
        ggplot2::aes(color = .data$group),
        alpha = point_alpha,
        size = 1
      )
  } else if (isTRUE(show_points)) {
    p <- p + ggplot2::geom_point(alpha = point_alpha, size = 1)
  }

  se <- isTRUE(show_confidence)

  if (isTRUE(show_smooth_overall)) {
    p <- p +
      ggplot2::geom_smooth(
        ggplot2::aes(x = .data$x, y = .data$y),
        inherit.aes = FALSE,
        se = se,
        colour = "black",
        fill = I(scales::alpha("black", 0.2)),
        linewidth = 0.7
      )
  }

  if (isTRUE(show_smooth_by_strata) && use_color) {
    p <- p +
      ggplot2::geom_smooth(
        ggplot2::aes(
          x = .data$x,
          y = .data$y,
          colour = .data$group,
          fill = .data$group
        ),
        inherit.aes = FALSE,
        se = se,
        linewidth = 0.7
      ) +
      ggplot2::guides(fill = "none")
  }

  if (use_color) {
    p <- p + ggplot2::labs(colour = NULL, fill = NULL)
    n_groups <- palette_level_count(plot_data[["group"]])
    p <- add_ggplot_discrete_palette(
      p,
      palette = palette,
      n_fill = if (isTRUE(show_smooth_by_strata)) n_groups else NULL,
      n_color = n_groups
    )
  }

  show_legend <- use_color &&
    (isTRUE(show_points) || isTRUE(show_smooth_by_strata))

  p <- plotly::ggplotly(p) |>
    normalize_plotly_legend_names() |>
    apply_plotly_theme(show_legend = show_legend, top_margin = 80L)

  if (isTRUE(show_points)) {
    p <- plotly::toWebGL(p)
  }

  p
}
