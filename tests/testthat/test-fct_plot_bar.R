test_that("fct_plot_bar uses Missing label for NA fill groups", {
  data <- demo_data
  data$grp <- data$ARM
  data$grp[seq_len(50L)] <- NA

  p <- fct_plot_bar(data, x = "SEX", fill_by = "grp")
  pb <- plotly::plotly_build(p)
  legend_names <- unique(purrr::map_chr(
    pb$x$data,
    function(tr) tr$name %||% ""
  ))

  expect_true(MISSING_GROUP_LABEL %in% legend_names)
  expect_false("NA" %in% legend_names)
})

test_that("fct_plot_bar places legend at top when fill_by is set", {
  p <- fct_plot_bar(demo_data, x = "SEX", fill_by = "ARM")
  pb <- plotly::plotly_build(p)

  expect_equal(pb$x$layout$legend$orientation, "h")
  expect_equal(pb$x$layout$legend$y, 1.02)
})
