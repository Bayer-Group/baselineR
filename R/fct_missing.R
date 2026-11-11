#' Build matrices for a plotly missing-data heatmap
#'
#' @description Wraps [visdat::data_vis_miss()] and [naniar::miss_var_summary()]
#' to produce the matrices and labels needed to draw a `vis_miss`-style
#' heatmap in plotly. Encapsulating the prep keeps the plot module thin and
#' makes the logic testable in isolation.
#'
#' @param data A data frame.
#' @param cluster Logical scalar. If `TRUE`, rows are reordered via
#'   hierarchical clustering on missingness (delegated to
#'   `visdat::data_vis_miss(cluster = TRUE)`).
#' @param sort_miss Logical scalar. If `TRUE`, columns are reordered by
#'   descending percent missing (computed via `naniar::miss_var_summary()`).
#'
#' @return A list with:
#' \describe{
#'   \item{`z`}{Numeric matrix (`n_rows` x `n_vars`); 1 = missing, 0 = present.}
#'   \item{`hover`}{Character matrix matching `z`; per-cell hover text.}
#'   \item{`x_labels`}{Character vector of x-axis labels with per-column percent missing (e.g. `"bill_length_mm\n(2.0\%)"`).}
#'   \item{`overall_pct_miss`}{Numeric scalar; percent of all cells that are missing.}
#' }
#'
#' @noRd
build_missing_heatmap_data <- function(
  data,
  cluster = FALSE,
  sort_miss = FALSE
) {
  if (!is.data.frame(data)) {
    rlang::abort("`data` must be a data frame.")
  }
  if (!rlang::is_bool(cluster)) {
    rlang::abort("`cluster` must be `TRUE` or `FALSE`.")
  }
  if (!rlang::is_bool(sort_miss)) {
    rlang::abort("`sort_miss` must be `TRUE` or `FALSE`.")
  }

  long <- visdat::data_vis_miss(data, cluster = cluster) |>
    dplyr::mutate(is_missing = .data$valueType == "TRUE") |>
    dplyr::select("rows", "variable", "is_missing", "value")

  var_summary <- naniar::miss_var_summary(data)

  # Final column order:
  # - sort_miss = TRUE   -> by descending % missing (always wins for columns)
  # - sort_miss = FALSE & cluster = TRUE -> order produced by data_vis_miss
  # - both FALSE         -> original column order
  var_levels <- if (sort_miss) {
    var_summary$variable
  } else if (cluster) {
    unique(long$variable)
  } else {
    names(data)
  }

  # `data_vis_miss` returns one row per (row, variable) pair. After arranging
  # by (variable, rows), the `is_missing` and `value` vectors are in
  # column-major order matching a (n_rows x n_vars) matrix. This avoids the
  # cost of `tidyr::pivot_wider` on potentially large frames.
  long <- long |>
    dplyr::mutate(
      variable = factor(.data$variable, levels = var_levels)
    ) |>
    dplyr::arrange(.data$variable, .data$rows)

  n_rows <- nrow(data)
  n_vars <- length(var_levels)

  z <- matrix(
    as.integer(long$is_missing),
    nrow = n_rows,
    ncol = n_vars
  )

  hover_text <- dplyr::if_else(
    long$is_missing,
    sprintf(
      "Row: %s<br>Variable: %s<br><b>Missing</b>",
      long$rows,
      long$variable
    ),
    sprintf(
      "Row: %s<br>Variable: %s<br>Present<br>Value: %s",
      long$rows,
      long$variable,
      long$value
    )
  )
  hover <- matrix(hover_text, nrow = n_rows, ncol = n_vars)

  pct_lookup <- purrr::set_names(var_summary$pct_miss, var_summary$variable)
  x_labels <- var_levels |>
    purrr::map_chr(\(v) sprintf("%s\n(%.1f%%)", v, pct_lookup[[v]]))

  overall_pct_miss <- mean(is.na(data)) * 100

  list(
    z = z,
    hover = hover,
    x_labels = x_labels,
    overall_pct_miss = overall_pct_miss
  )
}

#' Build a missing-data plotly heatmap
#'
#' Thin wrapper around [build_missing_heatmap_data()] that produces the plotly
#' object used by both `mod_plot_missing` and the overview dashboard.
#'
#' @param data A data frame (already column-filtered to the desired variables).
#' @param cluster Logical. Passed to [build_missing_heatmap_data()].
#' @param sort_miss Logical. Passed to [build_missing_heatmap_data()].
#'
#' @return A plotly object.
#'
#' @importFrom utils modifyList
#' @noRd
fct_plot_missing <- function(data, cluster = FALSE, sort_miss = FALSE) {
  hm <- build_missing_heatmap_data(
    data,
    cluster = cluster,
    sort_miss = sort_miss
  )

  plotly::plot_ly(
    z = hm$z,
    x = hm$x_labels,
    type = "heatmap",
    colorscale = list(
      c(0, "#cccccc"),
      c(0.5, "#cccccc"),
      c(0.5, "#1a1a1a"),
      c(1, "#1a1a1a")
    ),
    zmin = 0,
    zmax = 1,
    xgap = 0,
    ygap = 0,
    text = hm$hover,
    hovertemplate = "%{text}<extra></extra>",
    showscale = TRUE,
    colorbar = plotly_top_colorbar("Missing") |>
      modifyList(list(
        tickmode = "array",
        tickvals = c(0.25, 0.75),
        ticktext = c("Present", "Missing"),
        ticks = ""
      ))
  ) |>
    plotly::layout(
      title = list(
        text = sprintf("Missing: %.1f%%", hm$overall_pct_miss),
        x = 0,
        font = list(size = 12)
      ),
      xaxis = list(
        title = "",
        tickangle = -45,
        side = "top",
        showgrid = FALSE,
        zeroline = FALSE,
        showline = FALSE,
        ticks = ""
      ),
      yaxis = list(
        title = "Observations",
        autorange = "reversed",
        showgrid = FALSE,
        zeroline = FALSE,
        showline = FALSE,
        ticks = ""
      )
    ) |>
    apply_plotly_theme(show_legend = FALSE, top_margin = 100L)
}
