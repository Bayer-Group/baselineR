test_that("add_ggplot_discrete_palette adds fill scale", {
  p <- ggplot2::ggplot(
    mtcars,
    ggplot2::aes(x = factor(cyl), fill = factor(cyl))
  ) +
    ggplot2::geom_bar()
  p2 <- add_ggplot_discrete_palette(p, palette = "set2", n_fill = 3L)
  expect_s3_class(p2, "ggplot")
  scales <- ggplot2::ggplot_build(p2)$plot$scales$scales
  fill_scale <- purrr::detect(scales, ~ inherits(.x, "ScaleDiscretePosition"))
  expect_false(is.null(fill_scale))
})

test_that("fct_plot_bar accepts palette without error", {
  p <- fct_plot_bar(
    demo_data,
    x = "SEX",
    fill_by = "ARM",
    palette = "viridis"
  )
  expect_s3_class(p, "plotly")
})
