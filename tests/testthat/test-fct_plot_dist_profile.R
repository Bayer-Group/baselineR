test_that("fct_plot_dist_profile handles Date columns", {
  data <- demo_data
  skip_if_not_installed("lubridate")

  p <- fct_plot_dist_profile(
    data = data,
    var = "TRTSDT",
    show_points = FALSE
  )

  expect_s3_class(p, "plotly")
})

test_that("fct_plot_dist_profile compact layout uses tighter spacing", {
  data <- demo_data

  p <- fct_plot_dist_profile(
    data = data,
    var = "AGE",
    color_by = "ARM",
    facet_by = "SEX",
    show_points = FALSE,
    compact = TRUE
  )
  pb <- plotly::plotly_build(p)

  expect_equal(pb$x$layout$violingap, 0.05)
  expect_equal(pb$x$layout$violingroupgap, 0.02)
  expect_equal(pb$x$layout$bargap, 0.05)
})

test_that("fct_plot_dist_profile non-compact layout omits spacing overrides", {
  data <- demo_data

  p <- fct_plot_dist_profile(
    data = data,
    var = "AGE",
    color_by = "ARM",
    facet_by = "SEX",
    show_points = FALSE,
    compact = FALSE
  )
  pb <- plotly::plotly_build(p)

  expect_null(pb$x$layout$violingap)
  expect_null(pb$x$layout$violingroupgap)
})

test_that("fct_plot_dist_profile includes Missing group in legend", {
  data <- demo_data
  data$grp <- data$ARM
  data$grp[seq_len(50L)] <- NA

  p <- fct_plot_dist_profile(
    data = data,
    var = "AGE",
    color_by = "grp",
    show_points = FALSE
  )
  pb <- plotly::plotly_build(p)
  legend_names <- unique(purrr::map_chr(
    pb$x$data,
    function(tr) tr$name %||% ""
  ))

  expect_true(MISSING_GROUP_LABEL %in% legend_names)
  expect_false("NA" %in% legend_names)
})
