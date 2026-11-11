#' Compute Cramér's V for two categorical variables
#'
#' @param x,y Vectors (factor, character, or logical). Missing values are
#'   dropped pairwise.
#'
#' @return A single numeric value in [0, 1], or `NA_real_` when the pair
#'   cannot be computed (fewer than 2 observed levels in either variable,
#'   empty after dropping NAs, or a degenerate contingency table).
#'
#' @noRd
cramers_v <- function(x, y) {
  complete <- stats::complete.cases(x, y)
  x <- x[complete]
  y <- y[complete]

  n <- length(x)
  if (n == 0L) {
    return(NA_real_)
  }

  # Need at least 2 observed levels in each variable
  if (length(unique(x)) < 2L || length(unique(y)) < 2L) {
    return(NA_real_)
  }

  tbl <- table(x, y)
  r <- nrow(tbl)
  c <- ncol(tbl)
  denom <- n * (min(r, c) - 1L)
  if (denom <= 0) {
    return(NA_real_)
  }

  chi2 <- suppressWarnings(stats::chisq.test(tbl, correct = FALSE)$statistic)
  sqrt(chi2 / denom)
}

#' Compute eta (correlation ratio) for a numeric and a categorical variable
#'
#' @param y Numeric vector.
#' @param x Categorical vector (factor, character, or logical). Missing values
#'   are dropped pairwise.
#' @param squared Logical. If `TRUE`, return eta² (proportion of variance
#'   explained); if `FALSE` (default), return eta (the square root).
#'
#' @return A single numeric value in [0, 1], or `NA_real_` when the pair
#'   cannot be computed (fewer than 2 groups, zero total variance, or fewer
#'   than 2 complete cases).
#'
#' @noRd
eta_ratio <- function(y, x, squared = FALSE) {
  complete <- stats::complete.cases(y, x)
  y <- y[complete]
  x <- x[complete]

  n <- length(y)
  if (n < 2L) {
    return(NA_real_)
  }

  groups <- unique(x)
  if (length(groups) < 2L) {
    return(NA_real_)
  }

  grand_mean <- mean(y)
  ss_total <- sum((y - grand_mean)^2)
  if (ss_total == 0) {
    return(NA_real_)
  }

  ss_between <- sum(vapply(
    groups,
    function(g) {
      yg <- y[x == g]
      length(yg) * (mean(yg) - grand_mean)^2
    },
    numeric(1L)
  ))

  eta2 <- ss_between / ss_total
  if (isTRUE(squared)) eta2 else sqrt(eta2)
}

#' Build a symmetric Cramér's V matrix for a set of categorical variables
#'
#' @param data A data frame.
#' @param vars Character vector of column names (must be categorical).
#'
#' @return A named numeric matrix with 1s on the diagonal and Cramér's V
#'   (or `NA_real_`) for off-diagonal pairs.
#'
#' @noRd
assoc_matrix_cat <- function(data, vars) {
  p <- length(vars)
  mat <- matrix(NA_real_, nrow = p, ncol = p, dimnames = list(vars, vars))
  diag(mat) <- 1

  if (p < 2L) {
    return(mat)
  }

  pairs <- utils::combn(vars, 2L, simplify = FALSE)
  for (pair in pairs) {
    v <- cramers_v(data[[pair[[1L]]]], data[[pair[[2L]]]])
    mat[pair[[1L]], pair[[2L]]] <- v
    mat[pair[[2L]], pair[[1L]]] <- v
  }
  mat
}

#' Build a rectangular eta matrix for numeric × categorical variable pairs
#'
#' @param data A data frame.
#' @param num_vars Character vector of numeric column names (rows).
#' @param cat_vars Character vector of categorical column names (columns).
#'
#' @return A named numeric matrix with eta values (or `NA_real_`).
#'   Rows = numeric variables, columns = categorical variables.
#'
#' @noRd
assoc_matrix_mixed <- function(data, num_vars, cat_vars, squared = FALSE) {
  mat <- matrix(
    NA_real_,
    nrow = length(num_vars),
    ncol = length(cat_vars),
    dimnames = list(num_vars, cat_vars)
  )

  for (nv in num_vars) {
    for (cv in cat_vars) {
      mat[nv, cv] <- eta_ratio(data[[nv]], data[[cv]], squared = squared)
    }
  }
  mat
}
