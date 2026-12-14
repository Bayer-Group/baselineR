#' Build a Jaccard similarity matrix plotly heatmap with optional dendrograms
#'
#' @param data A data frame.
#' @param vars Character vector of categorical variable names (at least one).
#' @param id Optional identifier column for observational-unit aggregation.
#' @param min_n Minimum feature frequency.
#' @param cluster If `TRUE`, reorder by average-linkage hierarchical clustering
#'   on Jaccard distance and attach dendrograms when `show_dendro` is `TRUE`.
#' @param show_dendro Show dendrograms when clustering is enabled and there are
#'   at least two features.
#' @param palette Palette name for the colorscale.
#'
#' @return A plotly object.
#'
#' @noRd
fct_plot_jaccard <- function(
  data,
  vars,
  id = NULL,
  min_n = 1L,
  cluster = TRUE,
  show_dendro = TRUE,
  palette = "default"
) {
  incidence <- categorical_incidence(data, vars = vars, id = id, min_n = min_n)
  sim <- categorical_similarity(incidence, method = "jaccard")
  n_feat <- nrow(sim$similarity)

  if (n_feat == 0L) {
    rlang::abort(
      "No categorical levels meet the minimum frequency with the current selection.",
      call = NULL
    )
  }

  use_dendro <- isTRUE(cluster) &&
    isTRUE(show_dendro) &&
    n_feat >= 2L

  if (isTRUE(cluster) && n_feat >= 2L) {
    sim <- jaccard_cluster_order(sim, method = "average")
  }

  labels <- rownames(sim$similarity)
  z <- round(sim$similarity, 3)
  hover <- jaccard_hover_text(sim)

  if (use_dendro) {
    dendro_frac <- 0.14
    heat_x <- c(0.02, 0.98 - dendro_frac)
    heat_y <- c(0.02, 0.90 - dendro_frac)
    dendro_top_x <- c(0.02, 0.98 - dendro_frac)
    dendro_top_y <- c(0.91 - dendro_frac, 0.98)
    dendro_row_x <- c(0.98 - dendro_frac, 0.98)
    idx <- seq_len(n_feat) - 1L

    dendro_top <- hclust_plotly_segments(sim$hclust, orient = "top")
    dendro_row <- hclust_plotly_segments(sim$hclust, orient = "left")

    dendro_top$y0 <- dendro_top$y0 * dendro_frac
    dendro_top$y1 <- dendro_top$y1 * dendro_frac

    # Row dendrogram on the right: leaves at the heatmap, root toward the margin.
    dendro_row$x0 <- dendro_row$x0 * dendro_frac
    dendro_row$x1 <- dendro_row$x1 * dendro_frac

    path_top <- dendro_plotly_path(dendro_top)
    path_row <- dendro_plotly_path(dendro_row)

    plotly::plot_ly() |>
      plotly::add_heatmap(
        x = idx,
        y = idx,
        z = z,
        text = hover,
        type = "heatmap",
        colorscale = get_continuous_colorscale(palette, diverging = FALSE),
        zmin = 0,
        zmax = 1,
        xgap = 0,
        ygap = 0,
        hovertemplate = "%{text}<extra></extra>",
        colorbar = plotly_top_colorbar("Jaccard similarity"),
        xaxis = "x",
        yaxis = "y"
      ) |>
      plotly::add_trace(
        type = "scatter",
        mode = "lines",
        x = path_top$x,
        y = path_top$y,
        line = list(color = "#444444", width = 1),
        connectgaps = FALSE,
        hoverinfo = "none",
        showlegend = FALSE,
        xaxis = "x2",
        yaxis = "y2"
      ) |>
      plotly::add_trace(
        type = "scatter",
        mode = "lines",
        x = path_row$x,
        y = path_row$y,
        line = list(color = "#444444", width = 1),
        connectgaps = FALSE,
        hoverinfo = "none",
        showlegend = FALSE,
        xaxis = "x3",
        yaxis = "y3"
      ) |>
      plotly::layout(
        xaxis = list(
          title = "",
          tickangle = -45,
          showgrid = FALSE,
          zeroline = FALSE,
          showline = FALSE,
          ticks = "",
          domain = heat_x,
          anchor = "y",
          tickmode = "array",
          tickvals = idx,
          ticktext = labels
        ),
        yaxis = list(
          title = "",
          autorange = "reversed",
          showgrid = FALSE,
          zeroline = FALSE,
          showline = FALSE,
          ticks = "",
          domain = heat_y,
          anchor = "x",
          tickmode = "array",
          tickvals = idx,
          ticktext = labels
        ),
        xaxis2 = list(
          showticklabels = FALSE,
          showgrid = FALSE,
          zeroline = FALSE,
          showline = FALSE,
          ticks = "",
          domain = dendro_top_x,
          anchor = "y2",
          range = c(-0.5, n_feat - 0.5)
        ),
        yaxis2 = list(
          showticklabels = FALSE,
          showgrid = FALSE,
          zeroline = FALSE,
          showline = FALSE,
          ticks = "",
          domain = dendro_top_y,
          anchor = "x2",
          range = c(0, dendro_frac)
        ),
        xaxis3 = list(
          showticklabels = FALSE,
          showgrid = FALSE,
          zeroline = FALSE,
          showline = FALSE,
          ticks = "",
          domain = dendro_row_x,
          anchor = "y3",
          range = c(0, dendro_frac)
        ),
        yaxis3 = list(
          showticklabels = FALSE,
          showgrid = FALSE,
          zeroline = FALSE,
          showline = FALSE,
          ticks = "",
          domain = heat_y,
          anchor = "x3",
          range = c(-0.5, n_feat - 0.5),
          autorange = "reversed"
        )
      ) |>
      apply_plotly_theme(show_legend = FALSE, top_margin = 90L)
  } else {
    plotly::plot_ly(
      x = labels,
      y = labels,
      z = z,
      text = hover,
      type = "heatmap",
      colorscale = get_continuous_colorscale(palette, diverging = FALSE),
      zmin = 0,
      zmax = 1,
      xgap = 0,
      ygap = 0,
      hovertemplate = "%{text}<extra></extra>",
      colorbar = plotly_top_colorbar("Jaccard similarity")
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
}
