test_that("cat_assoc_cell_stats matches cramers_v estimate and chisq p-value", {
  df <- data.frame(
    x = rep(c("a", "b"), 30),
    y = rep(c("p", "q", "r"), 20)
  )
  stats <- cat_assoc_cell_stats(df, c("x", "y"))
  tbl <- table(df$x, df$y)
  ct <- suppressWarnings(stats::chisq.test(tbl, correct = FALSE))

  expect_equal(
    stats$estimate["x", "y"],
    unname(internal_cramers_v(df$x, df$y))
  )
  expect_equal(stats$p["x", "y"], unname(ct$p.value))
  expect_equal(stats$n["x", "y"], sum(tbl))

  es <- effectsize::cramers_v(df$x, df$y, adjust = FALSE, ci = 0.95)
  expect_equal(stats$ci_low["x", "y"], es[["CI_low"]][[1L]], tolerance = 1e-6)
  expect_equal(stats$ci_high["x", "y"], es[["CI_high"]][[1L]], tolerance = 1e-6)
})

test_that("mixed_assoc_cell_stats matches eta_ratio and lm F p-value when squared", {
  df <- data.frame(
    y = c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10),
    g = rep(c("a", "b", "c"), length.out = 10)
  )
  stats <- mixed_assoc_cell_stats(
    df,
    num_vars = "y",
    cat_vars = "g",
    squared = TRUE
  )
  fit <- stats::lm(y ~ factor(g), data = df)
  f <- stats::summary.lm(fit)$fstatistic

  expect_equal(
    stats$estimate["y", "g"],
    unname(internal_eta_ratio(df$y, df$g, squared = TRUE))
  )
  expect_equal(
    stats$p["y", "g"],
    unname(stats::pf(f[[1L]], f[[2L]], f[[3L]], lower.tail = FALSE))
  )
  expect_equal(stats$n["y", "g"], nrow(df))

  es <- effectsize::eta_squared(
    fit,
    partial = FALSE,
    generalized = FALSE,
    ci = 0.95,
    verbose = FALSE
  )
  expect_equal(stats$ci_low["y", "g"], es[["CI_low"]][[1L]], tolerance = 1e-6)
  expect_equal(stats$ci_high["y", "g"], es[["CI_high"]][[1L]], tolerance = 1e-6)
})

test_that("mixed_assoc_hover_text has no CI line when eta is not squared", {
  df <- data.frame(
    y = c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10),
    g = rep(c("a", "b", "c"), length.out = 10)
  )
  stats <- mixed_assoc_cell_stats(
    df,
    num_vars = "y",
    cat_vars = "g",
    squared = FALSE
  )
  hover <- mixed_assoc_hover_text(stats, squared = FALSE)
  cell <- hover["y", "g"]
  expect_false(grepl("CI", cell, fixed = TRUE))
})

test_that("mixed_assoc_cell_stats matches eta_ratio when not squared", {
  df <- data.frame(
    y = c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10),
    g = rep(c("a", "b", "c"), length.out = 10)
  )
  stats <- mixed_assoc_cell_stats(
    df,
    num_vars = "y",
    cat_vars = "g",
    squared = FALSE
  )
  expect_equal(
    stats$estimate["y", "g"],
    unname(internal_eta_ratio(df$y, df$g, squared = FALSE))
  )
  expect_true(is.na(stats$ci_low["y", "g"]))
})
