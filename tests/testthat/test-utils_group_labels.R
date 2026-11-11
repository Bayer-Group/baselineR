test_that("group_levels_with_missing appends Missing when NA present", {
  x <- c("A", "B", NA, "A")
  expect_equal(
    group_levels_with_missing(x),
    c("A", "B", MISSING_GROUP_LABEL)
  )
})

test_that("group_levels_with_missing omits Missing when no NA", {
  x <- c("A", "B", "A")
  expect_equal(group_levels_with_missing(x), c("A", "B"))
})

test_that("is_missing_level identifies Missing bucket", {
  expect_true(is_missing_level(MISSING_GROUP_LABEL))
  expect_false(is_missing_level("A"))
})

test_that("safe_trace_name coerces NA and empty to Missing", {
  expect_equal(safe_trace_name(NA_character_), MISSING_GROUP_LABEL)
  expect_equal(safe_trace_name("NA"), MISSING_GROUP_LABEL)
  expect_equal(safe_trace_name(""), MISSING_GROUP_LABEL)
  expect_equal(safe_trace_name("Placebo"), "Placebo")
})

test_that("recode_missing_groups recodes NA in grouping columns", {
  data <- data.frame(
    x = c("a", "b", NA),
    fill = c("X", NA, "Y")
  )
  out <- recode_missing_groups(data, "fill")
  expect_equal(as.character(out$fill), c("X", MISSING_GROUP_LABEL, "Y"))
})

test_that("normalize_plotly_legend_names fixes unhelpful trace names", {
  p <- plotly::plot_ly() |>
    plotly::add_trace(y = 1:3, type = "scatter", mode = "markers", name = "NA")
  p <- plotly::plotly_build(p)
  p <- normalize_plotly_legend_names(p)
  expect_equal(p$x$data[[1]]$name, MISSING_GROUP_LABEL)
})
