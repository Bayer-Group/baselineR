#' Build a mixed association (eta / eta²) matrix plotly heatmap
#'
#' @param data A data frame.
#' @param num_vars Character vector of numeric variable names (rows).
#' @param cat_vars Character vector of categorical variable names (columns).
#' @param method `"eta"` or `"eta_squared"`. With `"eta"`, hover shows estimate
#'   and p-value only (no CI — intervals are computed for eta-squared only).
#' @param palette Palette name for the colorscale.
#'
#' @return A plotly object.
#'
#' @noRd
fct_plot_mixed_assoc <- function(
  data,
  num_vars,
  cat_vars,
  method = "eta",
  palette = "default"
) {
  squared <- identical(method, "eta_squared")
  colorbar_title <- if (squared) "Eta\u00b2" else "Eta"

  conf.level <- 0.95
  stats <- mixed_assoc_cell_stats(
    data,
    num_vars,
    cat_vars,
    squared = squared,
    conf.level = conf.level
  )

  m_round <- round(stats$estimate, 2)

  plotly::plot_ly(
    x = colnames(m_round),
    y = rownames(m_round),
    z = m_round,
    text = mixed_assoc_hover_text(
      stats,
      squared = squared,
      conf.level = conf.level
    ),
    type = "heatmap",
    colorscale = get_continuous_colorscale(palette, diverging = FALSE),
    zmin = 0,
    zmax = 1,
    xgap = 0,
    ygap = 0,
    hovertemplate = "%{text}<extra></extra>",
    colorbar = plotly_top_colorbar(colorbar_title)
  ) |>
    plotly::layout(
      xaxis = list(
        title = "Categorical variables",
        tickangle = -45,
        showgrid = FALSE,
        zeroline = FALSE,
        showline = FALSE,
        ticks = ""
      ),
      yaxis = list(
        title = "Numeric variables",
        autorange = "reversed",
        showgrid = FALSE,
        zeroline = FALSE,
        showline = FALSE,
        ticks = ""
      )
    ) |>
    apply_plotly_theme(show_legend = FALSE, top_margin = 90L)
}
