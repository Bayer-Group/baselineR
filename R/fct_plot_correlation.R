#' Pairwise correlation, sample size, p-value, and confidence interval
#'
#' Sample size is the number of pairwise complete observations. The diagonal
#' sample size is the number of non-missing values in that variable.
#'
#' p-values use [stats::cor.test()] with `exact = FALSE` (package defaults).
#' p-values and confidence intervals on the diagonal are `NA`, because that
#' correlation is 1 by definition.
#'
#' Confidence intervals use [stats::cor.test()] for Pearson (Fisher z).
#' Spearman and Kendall use [correlation::cor_to_ci()] with
#' `correction = "fieller"` (see easystats `correlation` — Fieller / related
#' asymptotic intervals; not identical to other published implementations).
#'
#' @param data A data frame.
#' @param vars Character vector of numeric variable names.
#' @param method `"pearson"`, `"spearman"`, or `"kendall"`.
#' @param conf.level Confidence level in (0, 1). Defaults to 0.95.
#'
#' @return A list of named matrices: `estimate`, `n`, `p`, `ci_low`, `ci_high`.
#'
#' @noRd
correlation_cell_stats <- function(
  data,
  vars,
  method = "spearman",
  conf.level = 0.95
) {
  method <- rlang::arg_match(
    method,
    values = c("pearson", "spearman", "kendall")
  )
  if (
    length(conf.level) != 1L ||
      !is.numeric(conf.level) ||
      !is.finite(conf.level) ||
      conf.level <= 0 ||
      conf.level >= 1
  ) {
    rlang::abort(
      "`conf.level` must be a single number strictly between 0 and 1."
    )
  }

  x <- data |>
    dplyr::select(dplyr::all_of(vars)) |>
    as.matrix()

  estimate <- stats::cor(x, method = method, use = "pairwise.complete.obs")
  n <- crossprod(!is.na(x))
  dimnames(n) <- dimnames(estimate)

  p <- array(NA_real_, dim = dim(estimate), dimnames = dimnames(estimate))
  ci_low <- array(NA_real_, dim = dim(estimate), dimnames = dimnames(estimate))
  ci_high <- array(NA_real_, dim = dim(estimate), dimnames = dimnames(estimate))

  n_vars <- ncol(x)
  if (n_vars >= 2L) {
    pairs <- utils::combn(n_vars, 2L)
    for (k in seq_len(ncol(pairs))) {
      i <- pairs[[1L, k]]
      j <- pairs[[2L, k]]
      xy <- x[stats::complete.cases(x[, i], x[, j]), c(i, j), drop = FALSE]
      if (nrow(xy) < 3L) {
        next
      }

      ct <- stats::cor.test(
        xy[, 1L],
        xy[, 2L],
        method = method,
        exact = FALSE,
        conf.level = conf.level
      )
      pval <- ct$p.value
      if (!is.finite(pval)) {
        pval <- NA_real_
      }
      p[[i, j]] <- pval
      p[[j, i]] <- pval

      ci <- correlation_pair_ci(xy[, 1L], xy[, 2L], method, conf.level)
      ci_low[[i, j]] <- ci[[1L]]
      ci_low[[j, i]] <- ci[[1L]]
      ci_high[[i, j]] <- ci[[2L]]
      ci_high[[j, i]] <- ci[[2L]]
    }
  }

  list(
    estimate = estimate,
    n = n,
    p = p,
    ci_low = ci_low,
    ci_high = ci_high
  )
}

#' Confidence interval for one pair of complete observations
#'
#' Pearson uses [stats::cor.test()] (Fisher z). Spearman and Kendall use
#' [correlation::cor_to_ci()] with `correction = "fieller"`.
#'
#' Returns `c(NA_real_, NA_real_)` when the pair is too small or the interval
#' cannot be computed.
#'
#' @noRd
correlation_pair_ci <- function(x, y, method, conf.level) {
  na2 <- c(NA_real_, NA_real_)

  if (identical(method, "pearson")) {
    ct <- stats::cor.test(x, y, method = "pearson", conf.level = conf.level)
    ci <- ct$conf.int
    if (is.null(ci) || length(ci) < 2L) {
      return(na2)
    }
    return(as.numeric(ci[1:2]))
  }

  if (identical(method, "spearman")) {
    ok <- stats::complete.cases(x, y)
    x <- x[ok]
    y <- y[ok]
    n <- length(x)
    if (n < 3L) {
      return(na2)
    }
    r <- stats::cor(x, y, method = "spearman")
    ci <- correlation::cor_to_ci(
      cor = r,
      n = n,
      ci = conf.level,
      method = "spearman",
      correction = "fieller"
    )
    low <- ci[["CI_low"]]
    high <- ci[["CI_high"]]
    if (
      length(low) != 1L ||
        length(high) != 1L ||
        !all(is.finite(c(low, high)))
    ) {
      return(na2)
    }
    return(c(low, high))
  }

  # kendall
  ok <- stats::complete.cases(x, y)
  x <- x[ok]
  y <- y[ok]
  n <- length(x)
  if (n < 3L) {
    return(na2)
  }
  r <- stats::cor(x, y, method = "kendall")
  ci <- correlation::cor_to_ci(
    cor = r,
    n = n,
    ci = conf.level,
    method = "kendall",
    correction = "fieller"
  )
  low <- ci[["CI_low"]]
  high <- ci[["CI_high"]]
  if (
    length(low) != 1L ||
      length(high) != 1L ||
      !all(is.finite(c(low, high)))
  ) {
    return(na2)
  }
  c(low, high)
}

#' @noRd
format_correlation_estimate <- function(x) {
  out <- rep("\u2014", length(x))
  ok <- is.finite(x)
  out[ok] <- sprintf("%.2f", x[ok])
  out
}

#' @noRd
format_correlation_n <- function(n) {
  out <- rep("\u2014", length(n))
  ok <- is.finite(n)
  out[ok] <- sprintf("%d", as.integer(round(n[ok])))
  out
}

#' @noRd
format_correlation_p <- function(p) {
  out <- rep("\u2014", length(p))
  ok <- is.finite(p)
  tiny <- ok & p < 0.001
  out[tiny] <- "< 0.001"
  show <- ok & !tiny
  out[show] <- sprintf("%.3f", p[show])
  out
}

#' @noRd
format_correlation_ci <- function(low, high) {
  out <- rep("\u2014", length(low))
  ok <- is.finite(low) & is.finite(high)
  out[ok] <- sprintf(
    "[%s, %s]",
    format_correlation_estimate(low[ok]),
    format_correlation_estimate(high[ok])
  )
  out
}

#' Hover text aligned with a correlation matrix
#'
#' @noRd
correlation_hover_text <- function(stats, method, conf.level = 0.95) {
  estimate <- stats$estimate
  labels <- as.character(htmltools::htmlEscape(rownames(estimate)))

  matrix(
    sprintf(
      paste0(
        "<b>%s</b> vs <b>%s</b><br>",
        "%s correlation: %s<br>",
        "Sample size: %s<br>",
        "p-value: %s<br>",
        "%.0f%% CI: %s"
      ),
      labels[row(estimate)],
      labels[col(estimate)],
      tools::toTitleCase(method),
      format_correlation_estimate(round(estimate, 2)),
      format_correlation_n(stats$n),
      format_correlation_p(stats$p),
      conf.level * 100,
      format_correlation_ci(stats$ci_low, stats$ci_high)
    ),
    nrow = nrow(estimate),
    ncol = ncol(estimate),
    dimnames = dimnames(estimate)
  )
}

#' Build a correlation matrix plotly heatmap
#'
#' Hover text for each cell reports the correlation, pairwise sample size,
#' p-value, and CI. See [correlation_cell_stats()] for definitions.
#'
#' @param data A data frame.
#' @param vars Character vector of numeric variable names (≥2).
#' @param method Correlation method: `"pearson"`, `"spearman"`, or `"kendall"`.
#' @param cluster Logical. If `TRUE`, reorder variables by hierarchical
#'   clustering on `1 - |cor|`.
#' @param palette Palette name for the colorscale.
#'
#' @return A plotly object.
#'
#' @noRd
fct_plot_correlation <- function(
  data,
  vars,
  method = "spearman",
  cluster = FALSE,
  palette = "default"
) {
  stats <- correlation_cell_stats(data, vars, method = method)

  if (isTRUE(cluster)) {
    ord <- stats::hclust(stats::as.dist(1 - abs(stats$estimate)))$order
    keys <- c("estimate", "n", "p", "ci_low", "ci_high")
    stats[keys] <- purrr::map(stats[keys], \(mat) mat[ord, ord, drop = FALSE])
  }

  m_round <- round(stats$estimate, 2)
  var_names <- rownames(stats$estimate)

  plotly::plot_ly(
    x = var_names,
    y = var_names,
    z = m_round,
    text = correlation_hover_text(stats, method = method),
    type = "heatmap",
    colorscale = get_continuous_colorscale(palette, diverging = TRUE),
    zmin = -1,
    zmax = 1,
    zmid = 0,
    xgap = 0,
    ygap = 0,
    hovertemplate = "%{text}<extra></extra>",
    colorbar = plotly_top_colorbar(tools::toTitleCase(method))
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
