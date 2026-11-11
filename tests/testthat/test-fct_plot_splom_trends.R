test_that("prep_splom_trends_long excludes diagonal panels", {
  long <- prep_splom_trends_long(
    demo_data,
    vars = c("AGE", "HEIGHTBL", "WEIGHTBL")
  )

  expect_false(any(
    as.character(long$panel_row) == as.character(long$panel_col)
  ))
  expect_equal(
    nrow(long),
    nrow(demo_data) * 3L * 2L
  )
})

test_that("fct_plot_splom_trends returns plotly with points only", {
  p <- fct_plot_splom_trends(
    demo_data,
    vars = c("AGE", "HEIGHTBL", "WEIGHTBL"),
    show_points = TRUE,
    show_smooth_overall = FALSE,
    show_smooth_by_strata = FALSE
  )

  expect_s3_class(p, "plotly")
})

test_that("fct_plot_splom_trends supports smooth layers", {
  p <- fct_plot_splom_trends(
    demo_data,
    vars = c("AGE", "HEIGHTBL"),
    color_var = "ARM",
    show_points = TRUE,
    show_smooth_overall = TRUE,
    show_smooth_by_strata = TRUE,
    show_confidence = TRUE
  )

  expect_s3_class(p, "plotly")
})

test_that("fct_plot_splom_trends places legend at top when coloured", {
  p <- fct_plot_splom_trends(
    demo_data,
    vars = c("AGE", "HEIGHTBL"),
    color_var = "ARM",
    show_points = TRUE,
    show_smooth_overall = FALSE,
    show_smooth_by_strata = FALSE
  )
  pb <- plotly::plotly_build(p)

  expect_equal(pb$x$layout$legend$orientation, "h")
  expect_equal(pb$x$layout$legend$y, 1.02)
})

test_that("fct_plot_splom_trends validates layer toggles", {
  expect_error(
    fct_plot_splom_trends(
      demo_data,
      vars = c("AGE", "HEIGHTBL"),
      show_points = FALSE,
      show_smooth_overall = FALSE,
      show_smooth_by_strata = FALSE
    ),
    "Enable points"
  )

  expect_error(
    fct_plot_splom_trends(
      demo_data,
      vars = c("AGE", "HEIGHTBL"),
      show_smooth_by_strata = TRUE
    ),
    "Stratified smooth requires"
  )

  expect_equal(
    check_splom_trends_layers(
      show_points = FALSE,
      show_smooth_overall = FALSE,
      show_smooth_by_strata = TRUE,
      color_var = ""
    ),
    "Stratified smooth requires Color by to be set."
  )
})
