# Spearman/Kendall CIs use easystats correlation::cor_to_ci()
# (see R/fct_plot_correlation.R); values differ from previous DescTools CIs.

pairwise_cor_test <- function(x, y, method) {
  ok <- stats::complete.cases(x, y)
  exact <- if (identical(method, "pearson")) NULL else FALSE
  stats::cor.test(x[ok], y[ok], method = method, exact = exact)
}

test_that("sample size counts pairwise complete observations", {
  df <- data.frame(
    a = c(1, 2, 3, 4, NA, NA),
    b = c(1, 2, NA, 4, 5, NA),
    c = c(NA, 2, 3, 4, 5, 6)
  )
  stats <- correlation_cell_stats(df, c("a", "b", "c"), method = "pearson")

  expect_equal(stats$n["a", "a"], 4)
  expect_equal(stats$n["b", "b"], 4)
  expect_equal(stats$n["c", "c"], 5)
  expect_equal(stats$n["a", "b"], 3)
  expect_equal(stats$n["a", "c"], 3)
  expect_equal(stats$n["b", "c"], 3)
  expect_equal(stats$n, t(stats$n))
})

test_that("Pearson p-value and CI match cor.test", {
  df <- data.frame(
    a = c(1, 2, NA, 4, 5, 6, 7, 8, 9, 10),
    b = c(2, NA, 3, 5, 4, 8, 9, 7, 6, 11)
  )
  stats <- correlation_cell_stats(df, c("a", "b"), method = "pearson")
  ct <- pairwise_cor_test(df$a, df$b, "pearson")

  expect_equal(stats$estimate["a", "b"], unname(ct$estimate))
  expect_equal(stats$p["a", "b"], ct$p.value)
  expect_equal(
    c(stats$ci_low["a", "b"], stats$ci_high["a", "b"]),
    as.numeric(ct$conf.int)
  )
  expect_true(is.na(stats$p["a", "a"]))
  expect_true(is.na(stats$ci_low["a", "a"]))
  expect_true(is.na(stats$ci_high["a", "a"]))
})

test_that("Pearson CI is withheld when fewer than 4 pairs are complete", {
  df <- data.frame(a = 1:3, b = c(1, 2, 4))
  stats <- correlation_cell_stats(df, c("a", "b"), method = "pearson")
  ct <- pairwise_cor_test(df$a, df$b, "pearson")

  expect_equal(stats$p["a", "b"], ct$p.value)
  expect_null(ct$conf.int)
  expect_true(is.na(stats$ci_low["a", "b"]))
  expect_true(is.na(stats$ci_high["a", "b"]))
})

test_that("Spearman p-value matches cor.test and CI uses correlation::cor_to_ci", {
  x <- c(67, 28, 30, 28, 52, 40, 25, 37, 44, 10, 14, 20, 28, 40, 51)
  y <- c(21, 4, 9, 12, 35, 18, 10, 22, 24, 1, 6, 8, 13, 16, 19)
  df <- data.frame(x = x, y = y)
  stats <- correlation_cell_stats(df, c("x", "y"), method = "spearman")
  ct <- pairwise_cor_test(x, y, "spearman")
  ok <- stats::complete.cases(x, y)
  n <- sum(ok)
  r <- stats::cor(x[ok], y[ok], method = "spearman")
  expected_ci <- correlation::cor_to_ci(
    cor = r,
    n = n,
    ci = 0.95,
    method = "spearman",
    correction = "fieller"
  )

  expect_equal(stats$p["x", "y"], ct$p.value)
  expect_equal(
    stats$ci_low["x", "y"],
    expected_ci[["CI_low"]],
    tolerance = 1e-6
  )
  expect_equal(
    stats$ci_high["x", "y"],
    expected_ci[["CI_high"]],
    tolerance = 1e-6
  )
})

test_that("Spearman p-value accounts for ties", {
  df <- data.frame(
    x = c(1, 2, 2, 3, 4, 4, 5, 6, 7, 8, NA),
    y = c(2, 1, 2, 4, 3, 5, 7, 6, 9, 8, 1)
  )
  stats <- correlation_cell_stats(df, c("x", "y"), method = "spearman")
  ct <- pairwise_cor_test(df$x, df$y, "spearman")

  expect_equal(stats$n["x", "y"], 10)
  expect_equal(stats$p["x", "y"], ct$p.value)
})

test_that("Kendall p-value matches cor.test and CI uses correlation::cor_to_ci", {
  df <- data.frame(
    x = c(1, 2, 2, 3, 4, 4, 5, 6, 7, 8, 8, 9),
    y = c(2, 1, 3, 3, 5, 4, 6, 8, 7, 9, 10, 9)
  )
  stats <- correlation_cell_stats(df, c("x", "y"), method = "kendall")
  ct <- pairwise_cor_test(df$x, df$y, "kendall")
  ok <- stats::complete.cases(df$x, df$y)
  n <- sum(ok)
  r <- stats::cor(df$x[ok], df$y[ok], method = "kendall")
  expected_ci <- correlation::cor_to_ci(
    cor = r,
    n = n,
    ci = 0.95,
    method = "kendall",
    correction = "fieller"
  )

  expect_equal(stats$estimate["x", "y"], unname(ct$estimate))
  expect_equal(stats$p["x", "y"], ct$p.value)
  expect_equal(
    stats$ci_low["x", "y"],
    expected_ci[["CI_low"]],
    tolerance = 1e-6
  )
  expect_equal(
    stats$ci_high["x", "y"],
    expected_ci[["CI_high"]],
    tolerance = 1e-6
  )
})

test_that("Kendall CI from correlation::cor_to_ci matches for n=4", {
  df <- data.frame(a = 1:4, b = c(1, 3, 2, 4))
  stats <- correlation_cell_stats(df, c("a", "b"), method = "kendall")
  ct <- pairwise_cor_test(df$a, df$b, "kendall")
  ok <- stats::complete.cases(df$a, df$b)
  n <- sum(ok)
  r <- stats::cor(df$a[ok], df$b[ok], method = "kendall")
  expected_ci <- correlation::cor_to_ci(
    cor = r,
    n = n,
    ci = 0.95,
    method = "kendall",
    correction = "fieller"
  )

  expect_equal(stats$n["a", "b"], 4)
  expect_equal(stats$p["a", "b"], ct$p.value)
  expect_equal(
    stats$ci_low["a", "b"],
    expected_ci[["CI_low"]],
    tolerance = 1e-6
  )
  expect_equal(
    stats$ci_high["a", "b"],
    expected_ci[["CI_high"]],
    tolerance = 1e-6
  )
})

test_that("undefined correlations leave p-value and CI blank", {
  df <- data.frame(a = c(1, 1, 1, 1, 1), b = 1:5)
  stats <- correlation_cell_stats(df, c("a", "b"), method = "pearson")

  expect_true(is.na(stats$estimate["a", "b"]))
  expect_equal(stats$n["a", "b"], 5)
  expect_true(is.na(stats$p["a", "b"]))
  expect_true(is.na(stats$ci_low["a", "b"]))
})

test_that("hover text reports sample size, p-value, and confidence interval", {
  df <- data.frame(
    age = c(1, 2, 3, 4, 5, 6, 7, 8),
    wt = c(1, 2, NA, 4, 5, 6, 8, 7)
  )
  stats <- correlation_cell_stats(df, c("age", "wt"), method = "spearman")
  hover <- correlation_hover_text(stats, method = "spearman")
  cell <- hover["age", "wt"]

  expect_match(cell, "Spearman correlation:", fixed = TRUE)
  expect_match(cell, "Sample size: 7", fixed = TRUE)
  expect_match(cell, "p-value:", fixed = TRUE)
  expect_match(cell, "95% CI: [", fixed = TRUE)
  expect_match(hover["age", "age"], "Sample size: 8", fixed = TRUE)
  expect_match(hover["age", "age"], "p-value: \u2014", fixed = TRUE)
  expect_match(hover["age", "age"], "95% CI: \u2014", fixed = TRUE)
})

test_that("p-values below 0.001 are censored in the hover text", {
  df <- data.frame(a = 1:30, b = 1:30)
  stats <- correlation_cell_stats(df, c("a", "b"), method = "pearson")
  hover <- correlation_hover_text(stats, method = "pearson")

  expect_true(stats$p["a", "b"] < 0.001)
  expect_match(hover["a", "b"], "p-value: < 0.001", fixed = TRUE)
  expect_match(hover["a", "b"], "95% CI: [1.00, 1.00]", fixed = TRUE)
})

test_that("correlation heatmap carries the cell statistics in hover text", {
  df <- data.frame(
    age = c(1, 2, 3, 4, 5, 6, 7, 8),
    wt = c(2, 1, 4, 3, 6, 5, 8, 7)
  )
  p <- fct_plot_correlation(df, c("age", "wt"), method = "pearson")
  built <- plotly::plotly_build(p)
  text <- paste(unlist(built$x$data[[1]]$text), collapse = "\n")

  expect_match(text, "Sample size: 8", fixed = TRUE)
  expect_match(text, "p-value:", fixed = TRUE)
  expect_match(text, "95% CI:", fixed = TRUE)
  expect_match(text, "Pearson correlation:", fixed = TRUE)
})

test_that("clustering keeps each pair's hover text with that pair", {
  set.seed(1)
  a <- stats::rnorm(40)
  df <- data.frame(
    a = a,
    b = a + stats::rnorm(40, sd = 0.05),
    c = stats::rnorm(40)
  )
  p <- fct_plot_correlation(
    df,
    c("a", "b", "c"),
    method = "pearson",
    cluster = TRUE
  )
  built <- plotly::plotly_build(p)
  x <- built$x$data[[1]]$x

  expect_equal(abs(diff(match(c("a", "b"), x))), 1)

  stats <- correlation_cell_stats(df, c("a", "b", "c"), method = "pearson")
  hover <- correlation_hover_text(stats, method = "pearson")
  text <- paste(unlist(built$x$data[[1]]$text), collapse = "\n")
  expect_match(text, hover["a", "b"], fixed = TRUE)
})
