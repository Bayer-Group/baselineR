#' Apply shared layout defaults for native plotly plots
#'
#' @param p A plotly object.
#' @param show_legend Logical. If `FALSE`, legend positioning is omitted.
#' @param top_margin Top margin in pixels when legend or colorbar needs space.
#'
#' @return A plotly object.
#'
#' @noRd
apply_plotly_theme <- function(p, show_legend = TRUE, top_margin = 60L) {
  legend <- if (isTRUE(show_legend)) {
    list(
      orientation = "h",
      yanchor = "bottom",
      y = 1.02,
      xanchor = "center",
      x = 0.5
    )
  } else {
    NULL
  }

  p <- plotly::layout(
    p,
    autosize = TRUE,
    paper_bgcolor = "transparent",
    plot_bgcolor = "transparent",
    legend = legend,
    margin = list(t = top_margin)
  )

  # ggplotly drops legend/margin from plotly::layout(); patch the built object.
  if (!is.null(p$x$layout)) {
    p$x$layout$paper_bgcolor <- "transparent"
    p$x$layout$plot_bgcolor <- "transparent"
    if (is.null(p$x$layout$margin)) {
      p$x$layout$margin <- list()
    }
    p$x$layout$margin$t <- top_margin
    if (isTRUE(show_legend) && !is.null(legend)) {
      if (is.null(p$x$layout$legend)) {
        p$x$layout$legend <- list()
      }
      for (nm in names(legend)) {
        p$x$layout$legend[[nm]] <- legend[[nm]]
      }
    }
  }

  plotly::config(p, responsive = TRUE)
}

#' Top-oriented colorbar defaults for heatmaps
#'
#' @param title Colorbar title text.
#'
#' @return A list suitable for plotly `colorbar`.
#'
#' @noRd
plotly_top_colorbar <- function(title) {
  list(
    title = list(text = title, side = "top"),
    orientation = "h",
    len = 0.35,
    thickness = 12,
    x = 0.5,
    xanchor = "center",
    y = 1.12,
    yanchor = "bottom",
    outlinewidth = 0
  )
}
