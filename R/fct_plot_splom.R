#' Default layout options for native Plotly SPLOM traces
#'
#' @noRd
splom_layout_defaults <- function() {
  list(
    show_diagonal = FALSE,
    show_upper_half = TRUE,
    show_lower_half = TRUE
  )
}

#' Plotly SPLOM trace layout list (diagonal / upper / lower triangle)
#'
#' @noRd
splom_trace_layout <- function(
  show_diagonal = FALSE,
  show_upper_half = TRUE,
  show_lower_half = TRUE
) {
  list(
    diagonal = list(visible = isTRUE(show_diagonal)),
    showupperhalf = isTRUE(show_upper_half),
    showlowerhalf = isTRUE(show_lower_half)
  )
}

#' @noRd
validate_splom_layout <- function(
  show_upper_half,
  show_lower_half,
  arg = rlang::caller_arg(show_upper_half)
) {
  if (!isTRUE(show_upper_half) && !isTRUE(show_lower_half)) {
    rlang::abort(
      "At least one of upper or lower triangle must be shown.",
      arg = arg
    )
  }
}

#' Build a scatterplot matrix (SPLOM) plotly object
#'
#' @param data A data frame.
#' @param vars Character vector of numeric variable names (≥2).
#' @param color_var Name of a categorical variable to colour by, or `""` / `NULL`.
#' @param palette Palette name for discrete group colors.
#' @param show_diagonal Show univariate plots on the matrix diagonal.
#' @param show_upper_half Show scatter plots above the diagonal.
#' @param show_lower_half Show scatter plots below the diagonal.
#'
#' @return A plotly object.
#'
#' @noRd
fct_plot_splom <- function(
  data,
  vars,
  color_var = NULL,
  palette = "default",
  show_diagonal = FALSE,
  show_upper_half = TRUE,
  show_lower_half = TRUE
) {
  validate_splom_layout(show_upper_half, show_lower_half)

  layout <- splom_trace_layout(
    show_diagonal = show_diagonal,
    show_upper_half = show_upper_half,
    show_lower_half = show_lower_half
  )

  use_color <- !is.null(color_var) &&
    nzchar(color_var) &&
    color_var %in% names(data)

  dims <- purrr::map(vars, function(v) {
    list(label = v, values = data[[v]])
  })

  if (use_color) {
    raw <- data[[color_var]]
    color_vec <- ifelse(
      is.na(raw),
      MISSING_GROUP_LABEL,
      as.character(raw)
    )
    color_vec <- factor(color_vec)
    groups <- levels(color_vec)
    colors <- get_discrete_palette(length(groups), palette = palette)

    p <- plotly::plot_ly()
    for (i in seq_along(groups)) {
      grp <- groups[[i]]
      idx <- which(color_vec == grp)
      grp_dims <- purrr::map(vars, function(v) {
        list(label = v, values = data[[v]][idx])
      })
      p <- plotly::add_trace(
        p,
        type = "splom",
        dimensions = grp_dims,
        name = safe_trace_name(grp),
        showlegend = TRUE,
        marker = list(size = 4, opacity = 0.7, color = colors[[i]]),
        diagonal = layout$diagonal,
        showupperhalf = layout$showupperhalf,
        showlowerhalf = layout$showlowerhalf
      )
    }
    p |>
      plotly::layout(dragmode = "select", hovermode = "closest") |>
      apply_plotly_theme(show_legend = TRUE, top_margin = 80L)
  } else {
    plotly::plot_ly(
      type = "splom",
      dimensions = dims,
      showlegend = FALSE,
      marker = list(size = 4, opacity = 0.7),
      diagonal = layout$diagonal,
      showupperhalf = layout$showupperhalf,
      showlowerhalf = layout$showlowerhalf
    ) |>
      plotly::layout(dragmode = "select", hovermode = "closest") |>
      apply_plotly_theme(show_legend = FALSE)
  }
}
