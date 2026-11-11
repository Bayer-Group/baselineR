#' Build a distribution profile plotly object (violin + box + optional points)
#'
#' @param data A data frame.
#' @param var Name of the numeric or Date variable to plot.
#' @param color_by Name of a categorical variable to colour by, or `""` / `NULL`.
#' @param facet_by Name of a categorical variable to split by (x-axis panels),
#'   or `""` / `NULL`.
#' @param show_points Logical. If `TRUE`, jittered data points are overlaid.
#' @param compact Logical. If `TRUE`, use tighter group spacing (Overview cards).
#'
#' @return A plotly object.
#'
#' @noRd
fct_plot_dist_profile <- function(
  data,
  var,
  color_by = NULL,
  facet_by = NULL,
  show_points = TRUE,
  palette = "default",
  compact = FALSE
) {
  use_color <- !is.null(color_by) && nzchar(color_by)
  use_split <- !is.null(facet_by) && nzchar(facet_by)
  points_arg <- if (isTRUE(show_points)) "all" else FALSE
  is_date_var <- inherits(data[[var]], "Date")

  x_levels <- if (use_split) {
    group_levels_with_missing(data[[facet_by]])
  } else {
    character(0)
  }

  col_levels <- if (use_color) {
    group_levels_with_missing(data[[color_by]])
  } else {
    character(0)
  }

  n_colors <- max(length(col_levels), 1L)
  plotly_colors <- get_discrete_palette(n_colors, palette = palette)

  col_palette <- if (use_color) {
    purrr::set_names(plotly_colors[seq_along(col_levels)], col_levels)
  } else {
    plotly_colors
  }

  p <- plotly::plot_ly()

  x_iter <- if (use_split) x_levels else NA_character_
  col_iter <- if (use_color) col_levels else NA_character_

  filter_group <- function(slice, col, level) {
    if (is_missing_level(level)) {
      slice[is.na(slice[[col]]), , drop = FALSE]
    } else {
      slice[!is.na(slice[[col]]) & slice[[col]] == level, , drop = FALSE]
    }
  }

  for (xl in x_iter) {
    for (cl in col_iter) {
      slice <- data
      if (use_split) {
        slice <- filter_group(slice, facet_by, xl)
      }
      if (use_color) {
        slice <- filter_group(slice, color_by, cl)
      }

      y_vals <- slice[[var]]
      y_vals <- y_vals[!is.na(y_vals)]
      if (length(y_vals) < 2L) {
        next
      }

      y_plot <- if (is_date_var) as.numeric(y_vals) else y_vals

      trace_name <- if (use_color) safe_trace_name(cl) else var
      x_label <- if (use_split) safe_trace_name(xl) else var
      col <- if (use_color) col_palette[[cl]] else col_palette[[1L]]
      show_leg <- if (!use_color) {
        FALSE
      } else if (use_split) {
        xl == x_iter[[1L]]
      } else {
        cl == col_iter[[1L]]
      }

      p <- plotly::add_trace(
        p,
        type = "violin",
        x = rep(x_label, length(y_vals)),
        y = y_plot,
        name = trace_name,
        legendgroup = trace_name,
        showlegend = show_leg,
        box = list(visible = TRUE),
        meanline = list(visible = TRUE),
        points = points_arg,
        jitter = 0.3,
        pointpos = 0,
        marker = list(color = col, size = 3, opacity = 0.5),
        line = list(color = col),
        fillcolor = paste0(substr(col, 1L, 7L), "4D"),
        opacity = 0.75
      )
    }
  }

  yaxis <- list(title = var)
  if (is_date_var) {
    all_y <- as.numeric(data[[var]])
    all_y <- all_y[!is.na(all_y)]
    if (length(all_y) > 0L) {
      br <- pretty(range(all_y))
      yaxis$tickvals <- br
      yaxis$ticktext <- format(
        as.Date(br, origin = "1970-01-01"),
        "%Y-%m-%d"
      )
    }
  }

  layout_args <- list(
    yaxis = yaxis,
    xaxis = list(
      title = if (use_split) {
        facet_by
      } else if (use_color) {
        color_by
      } else {
        ""
      }
    ),
    violinmode = "group",
    showlegend = use_color
  )

  if (isTRUE(compact)) {
    layout_args$violingap <- 0.05
    layout_args$violingroupgap <- 0.02
    layout_args$bargap <- 0.05
  }

  p <- rlang::exec(plotly::layout, p, !!!layout_args)

  if (isTRUE(compact) && use_color) {
    p <- apply_plotly_theme(p, show_legend = use_color, top_margin = 40L)
  } else {
    p <- apply_plotly_theme(p, show_legend = use_color)
  }

  p
}
