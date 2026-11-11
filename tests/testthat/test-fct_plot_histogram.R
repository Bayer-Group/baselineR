test_that("fct_plot_histogram places legend at top when fill_by is set", {
  p <- fct_plot_histogram(demo_data, x = "AGE", fill_by = "ARM")
  pb <- plotly::plotly_build(p)

  expect_equal(pb$x$layout$legend$orientation, "h")
  expect_equal(pb$x$layout$legend$y, 1.02)
})
