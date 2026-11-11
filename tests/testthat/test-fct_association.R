test_that("cramers_v returns a value in [0, 1] for a valid pair", {
  data <- demo_data
  v <- cramers_v(data$SEX, data$RACE)
  expect_true(is.numeric(v))
  expect_true(v >= 0 && v <= 1)
})

test_that("cramers_v returns NA when a variable has fewer than 2 levels", {
  x <- rep("a", 10)
  y <- sample(c("b", "c"), 10, replace = TRUE)
  expect_true(is.na(cramers_v(x, y)))
})

test_that("cramers_v returns NA when n = 0 after dropping NAs", {
  x <- rep(NA_character_, 5)
  y <- rep(NA_character_, 5)
  expect_true(is.na(cramers_v(x, y)))
})

test_that("cramers_v handles NAs pairwise", {
  x <- c("a", "b", NA, "a", "b")
  y <- c("x", "y", "x", NA, "y")
  # Only 2 complete cases remain: ("a","x") and ("b","y") — still 2 levels each
  v <- cramers_v(x, y)
  expect_true(is.numeric(v))
})

test_that("eta_ratio returns a value in [0, 1] for a valid pair", {
  data <- demo_data
  e <- eta_ratio(data$AGE, data$ARM)
  expect_true(is.numeric(e))
  expect_true(e >= 0 && e <= 1)
})

test_that("eta_ratio returns NA when fewer than 2 groups", {
  y <- c(1, 2, 3, 4, 5)
  x <- rep("a", 5)
  expect_true(is.na(eta_ratio(y, x)))
})

test_that("eta_ratio returns NA when y has zero variance", {
  y <- rep(5, 10)
  x <- rep(c("a", "b"), 5)
  expect_true(is.na(eta_ratio(y, x)))
})

test_that("eta_ratio returns NA when fewer than 2 complete cases", {
  y <- c(1, NA, NA, NA)
  x <- c("a", "b", "a", "b")
  expect_true(is.na(eta_ratio(y, x)))
})

test_that("assoc_matrix_cat returns a symmetric matrix with 1s on diagonal", {
  data <- demo_data
  vars <- c("SEX", "RACE", "ARM")
  m <- assoc_matrix_cat(data, vars)

  expect_equal(dim(m), c(3L, 3L))
  expect_equal(rownames(m), vars)
  expect_equal(colnames(m), vars)
  expect_equal(unname(diag(m)), c(1, 1, 1))

  # Symmetry
  expect_equal(m["SEX", "RACE"], m["RACE", "SEX"])
  expect_equal(m["SEX", "ARM"], m["ARM", "SEX"])
})

test_that("assoc_matrix_cat values are in [0, 1] or NA", {
  data <- demo_data
  m <- assoc_matrix_cat(data, c("SEX", "RACE", "ARM"))
  off_diag <- m[lower.tri(m)]
  valid <- off_diag[!is.na(off_diag)]
  expect_true(all(valid >= 0 & valid <= 1))
})

test_that("assoc_matrix_mixed returns correct dimensions", {
  data <- demo_data
  num_vars <- c("AGE", "BMIBL")
  cat_vars <- c("SEX", "ARM")
  m <- assoc_matrix_mixed(data, num_vars, cat_vars)

  expect_equal(dim(m), c(2L, 2L))
  expect_equal(rownames(m), num_vars)
  expect_equal(colnames(m), cat_vars)
})

test_that("assoc_matrix_mixed values are in [0, 1] or NA", {
  data <- demo_data
  num_vars <- c("AGE", "BMIBL", "WEIGHTBL")
  cat_vars <- c("SEX", "ARM")
  m <- assoc_matrix_mixed(data, num_vars, cat_vars)
  valid <- m[!is.na(m)]
  expect_true(all(valid >= 0 & valid <= 1))
})
