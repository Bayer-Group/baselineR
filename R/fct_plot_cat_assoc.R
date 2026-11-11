#' Build a categorical association (Cramér's V) matrix plotly heatmap
#'
#' @param data A data frame.
#' @param vars Character vector of categorical variable names (≥2).
#' @param cluster Logical. If `TRUE`, reorder variables by hierarchical
#'   clustering on `1 - V`.
#' @param palette Palette name for the colorscale.
#'
#' @return A plotly object.
#'
#' @noRd
fct_plot_cat_assoc <- function(
  data,
  vars,
  cluster = FALSE,
  palette = "default"
) {
  conf.level <- 0.95
  stats <- cat_assoc_cell_stats(data, vars, conf.level = conf.level)

  if (isTRUE(cluster)) {
    m_fill <- stats$estimate
    m_fill[is.na(m_fill)] <- 0
    d <- stats::as.dist(1 - m_fill)
    ord <- stats::hclust(d)$order
    keys <- c("estimate", "n", "p", "ci_low", "ci_high")
    stats[keys] <- purrr::map(stats[keys], \(mat) mat[ord, ord, drop = FALSE])
  }

  m_round <- round(stats$estimate, 2)
  var_names <- rownames(stats$estimate)

  plotly::plot_ly(
    x = var_names,
    y = var_names,
    z = m_round,
    text = cat_assoc_hover_text(stats, conf.level = conf.level),
    type = "heatmap",
    colorscale = get_continuous_colorscale(palette, diverging = FALSE),
    zmin = 0,
    zmax = 1,
    xgap = 0,
    ygap = 0,
    hovertemplate = "%{text}<extra></extra>",
    colorbar = plotly_top_colorbar("Cram\u00e9r's V")
  ) |>
    plotly::layout(
      xaxis = list(
        title = "",
        tickangle = -45,
        showgrid = FALSE,
        zeroline = FALSE,
        showline = FALSE,
        ticks = ""
      ),
      yaxis = list(
        title = "",
        autorange = "reversed",
        showgrid = FALSE,
        zeroline = FALSE,
        showline = FALSE,
        ticks = ""
      )
    ) |>
    apply_plotly_theme(show_legend = FALSE, top_margin = 90L)
}
