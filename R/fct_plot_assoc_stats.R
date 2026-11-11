#' Format a scalar for hover (finite values only)
#'
#' @noRd
format_assoc_scalar <- function(x) {
  out <- rep("\u2014", length(x))
  ok <- is.finite(x)
  out[ok] <- sprintf("%.2f", x[ok])
  out
}

#' @noRd
format_assoc_n <- function(n) {
  out <- rep("\u2014", length(n))
  ok <- is.finite(n)
  out[ok] <- sprintf("%d", as.integer(round(n[ok])))
  out
}

#' @noRd
format_assoc_p <- function(p) {
  out <- rep("\u2014", length(p))
  ok <- is.finite(p)
  tiny <- ok & p < 0.001
  out[tiny] <- "< 0.001"
  show <- ok & !tiny
  out[show] <- sprintf("%.3f", p[show])
  out
}

#' @noRd
format_assoc_ci <- function(low, high) {
  out <- rep("\u2014", length(low))
  ok <- is.finite(low) & is.finite(high)
  out[ok] <- sprintf(
    "[%s, %s]",
    format_assoc_scalar(low[ok]),
    format_assoc_scalar(high[ok])
  )
  out
}

#' Pairwise Cramér's V with sample size, chi-squared p-value, and CI
#'
#' p-values use [stats::chisq.test()] (`correct = FALSE`, package defaults).
#' CIs use [effectsize::cramers_v()] with `adjust = FALSE` (matches the
#' unadjusted V in the heatmap) and package defaults for interval type.
#'
#' @param data A data frame.
#' @param vars Character vector of categorical variable names.
#' @param conf.level Confidence level in (0, 1). Defaults to 0.95.
#'
#' @return List: `estimate`, `n`, `p`, `ci_low`, `ci_high` (off-diagonal; diagonal
#'   p and CIs are `NA`).
#'
#' @noRd
cat_assoc_cell_stats <- function(data, vars, conf.level = 0.95) {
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

  p <- length(vars)
  estimate <- matrix(
    NA_real_,
    nrow = p,
    ncol = p,
    dimnames = list(vars, vars)
  )
  n <- estimate
  pval <- estimate
  ci_low <- estimate
  ci_high <- estimate
  diag(estimate) <- 1
  diag(n) <- vapply(
    vars,
    function(v) {
      sum(!is.na(data[[v]]))
    },
    numeric(1L)
  )

  if (p < 2L) {
    return(list(
      estimate = estimate,
      n = n,
      p = pval,
      ci_low = ci_low,
      ci_high = ci_high
    ))
  }

  pairs <- utils::combn(p, 2L)
  for (k in seq_len(ncol(pairs))) {
    i <- pairs[[1L, k]]
    j <- pairs[[2L, k]]
    vn <- vars[[i]]
    wm <- vars[[j]]
    xi <- data[[vn]]
    yi <- data[[wm]]
    ok <- stats::complete.cases(xi, yi)
    n_ij <- sum(ok)
    n[[vn, wm]] <- n_ij
    n[[wm, vn]] <- n_ij

    xi <- xi[ok]
    yi <- yi[ok]
    if (n_ij < 2L) {
      next
    }
    if (length(unique(xi)) < 2L || length(unique(yi)) < 2L) {
      next
    }

    tbl <- table(xi, yi)
    ct <- suppressWarnings(stats::chisq.test(tbl, correct = FALSE))
    pv <- unname(ct$p.value)
    if (!is.finite(pv)) {
      pv <- NA_real_
    }
    pval[[vn, wm]] <- pv
    pval[[wm, vn]] <- pv

    v_est <- cramers_v(xi, yi)
    estimate[[vn, wm]] <- v_est
    estimate[[wm, vn]] <- v_est

    es <- tryCatch(
      effectsize::cramers_v(xi, yi, adjust = FALSE, ci = conf.level),
      error = function(e) NULL
    )
    if (!is.null(es) && nrow(es) >= 1L) {
      low <- es[["CI_low"]][[1L]]
      high <- es[["CI_high"]][[1L]]
      if (is.finite(low) && is.finite(high)) {
        ci_low[[vn, wm]] <- low
        ci_low[[wm, vn]] <- low
        ci_high[[vn, wm]] <- high
        ci_high[[wm, vn]] <- high
      }
    }
  }

  list(
    estimate = estimate,
    n = n,
    p = pval,
    ci_low = ci_low,
    ci_high = ci_high
  )
}

#' Numeric × categorical eta / eta² with ANOVA p-value and eta² CI
#'
#' Estimates match [eta_ratio()]. p-values use the omnibus F-test for
#' `lm(numeric ~ factor(categorical))` (package defaults). When `squared`
#' is `TRUE`, CIs use [effectsize::eta_squared()] with `partial = FALSE` and
#' package defaults. When `squared` is `FALSE`, CIs are omitted.
#'
#' @noRd
mixed_assoc_cell_stats <- function(
  data,
  num_vars,
  cat_vars,
  squared = FALSE,
  conf.level = 0.95
) {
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

  estimate <- matrix(
    NA_real_,
    nrow = length(num_vars),
    ncol = length(cat_vars),
    dimnames = list(num_vars, cat_vars)
  )
  n <- estimate
  pval <- estimate
  ci_low <- estimate
  ci_high <- estimate

  for (nv in num_vars) {
    for (cv in cat_vars) {
      y <- data[[nv]]
      x <- data[[cv]]
      ok <- stats::complete.cases(y, x)
      n_ij <- sum(ok)
      n[[nv, cv]] <- n_ij
      y <- y[ok]
      x <- x[ok]
      if (n_ij < 2L) {
        next
      }
      groups <- unique(x)
      if (length(groups) < 2L) {
        next
      }

      eta_pt <- eta_ratio(y, x, squared = squared)
      estimate[[nv, cv]] <- eta_pt

      df <- data.frame(
        y = y,
        x = factor(x),
        stringsAsFactors = FALSE
      )
      fit <- stats::lm(y ~ x, data = df)
      f <- stats::summary.lm(fit)$fstatistic
      if (!is.null(f) && length(f) >= 3L) {
        pf <- stats::pf(
          f[[1L]],
          f[[2L]],
          f[[3L]],
          lower.tail = FALSE
        )
        pval[[nv, cv]] <- unname(pf)
      }

      if (isTRUE(squared)) {
        es <- tryCatch(
          effectsize::eta_squared(
            fit,
            partial = FALSE,
            generalized = FALSE,
            ci = conf.level,
            verbose = FALSE
          ),
          error = function(e) NULL
        )
        if (!is.null(es) && nrow(es) >= 1L) {
          low <- es[["CI_low"]][[1L]]
          high <- es[["CI_high"]][[1L]]
          if (is.finite(low) && is.finite(high)) {
            ci_low[[nv, cv]] <- low
            ci_high[[nv, cv]] <- high
          }
        }
      }
    }
  }

  list(
    estimate = estimate,
    n = n,
    p = pval,
    ci_low = ci_low,
    ci_high = ci_high
  )
}

#' @noRd
cat_assoc_hover_text <- function(stats, conf.level = 0.95) {
  est <- stats$estimate
  labels <- as.character(htmltools::htmlEscape(rownames(est)))

  matrix(
    sprintf(
      paste0(
        "<b>%s</b> vs <b>%s</b><br>",
        "Method: Cram\u00e9r's V<br>",
        "Estimate: %s<br>",
        "Sample size: %s<br>",
        "p-value: %s<br>",
        "%.0f%% CI: %s"
      ),
      labels[row(est)],
      labels[col(est)],
      format_assoc_scalar(est),
      format_assoc_n(stats$n),
      format_assoc_p(stats$p),
      conf.level * 100,
      format_assoc_ci(stats$ci_low, stats$ci_high)
    ),
    nrow = nrow(est),
    ncol = ncol(est),
    dimnames = dimnames(est)
  )
}

#' @noRd
mixed_assoc_hover_text <- function(
  stats,
  squared,
  conf.level = 0.95
) {
  est <- stats$estimate
  row_lab <- as.character(htmltools::htmlEscape(rownames(est)))
  col_lab <- as.character(htmltools::htmlEscape(colnames(est)))
  method_lbl <- if (isTRUE(squared)) {
    "Eta\u00b2 (proportion of variance explained)"
  } else {
    "Eta (correlation ratio)"
  }
  if (isTRUE(squared)) {
    out <- sprintf(
      paste0(
        "Numeric: <b>%s</b><br>",
        "Categorical: <b>%s</b><br>",
        "Method: %s<br>",
        "Estimate: %s<br>",
        "Sample size: %s<br>",
        "p-value: %s<br>",
        "%.0f%% CI: %s"
      ),
      row_lab[row(est)],
      col_lab[col(est)],
      method_lbl,
      format_assoc_scalar(est),
      format_assoc_n(stats$n),
      format_assoc_p(stats$p),
      conf.level * 100,
      format_assoc_ci(stats$ci_low, stats$ci_high)
    )
  } else {
    out <- sprintf(
      paste0(
        "Numeric: <b>%s</b><br>",
        "Categorical: <b>%s</b><br>",
        "Method: %s<br>",
        "Estimate: %s<br>",
        "Sample size: %s<br>",
        "p-value: %s"
      ),
      row_lab[row(est)],
      col_lab[col(est)],
      method_lbl,
      format_assoc_scalar(est),
      format_assoc_n(stats$n),
      format_assoc_p(stats$p)
    )
  }
  matrix(out, nrow = nrow(est), ncol = ncol(est), dimnames = dimnames(est))
}
