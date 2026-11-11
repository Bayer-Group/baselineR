test_that("fct_plot_splom hides diagonal panels by default", {
  p <- fct_plot_splom(
    demo_data,
    vars = c("AGE", "HEIGHTBL", "WEIGHTBL")
  )
  pb <- plotly::plotly_build(p)
  tr <- pb$x$data[[1L]]

  expect_false(tr$diagonal$visible)
  expect_true(tr$showupperhalf)
  expect_true(tr$showlowerhalf)
})

test_that("fct_plot_splom respects layout flags", {
  p <- fct_plot_splom(
    demo_data,
    vars = c("AGE", "HEIGHTBL"),
    show_diagonal = TRUE,
    show_upper_half = FALSE,
    show_lower_half = TRUE
  )
  pb <- plotly::plotly_build(p)
  tr <- pb$x$data[[1L]]

  expect_true(tr$diagonal$visible)
  expect_false(tr$showupperhalf)
  expect_true(tr$showlowerhalf)
})

test_that("fct_plot_splom rejects both triangles hidden", {
  expect_error(
    fct_plot_splom(
      demo_data,
      vars = c("AGE", "HEIGHTBL"),
      show_upper_half = FALSE,
      show_lower_half = FALSE
    ),
    "At least one of upper or lower triangle"
  )
})
