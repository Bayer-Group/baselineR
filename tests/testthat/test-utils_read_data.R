test_that("shinydataviewer summarizes time-of-day difftime columns", {
  data <- data.frame(
    trt_time = as.difftime(c("08:30:00", "14:15:00"), format = "%H:%M:%S"),
    stringsAsFactors = FALSE
  )

  expect_s3_class(data$trt_time, "difftime")
  expect_no_error(shinydataviewer::summarize_columns(data))
})

test_that("shinydataviewer summarizes all-missing categorical columns", {
  data <- data.frame(
    empty_flag = c(NA_character_, NA_character_),
    stringsAsFactors = FALSE
  )

  expect_no_error(shinydataviewer::summarize_columns(data))
})

test_that("normalize_blanks_to_na converts empty strings", {
  data <- data.frame(
    flag = c("Y", "", "  ", "N"),
    value = c(1, 2, 3, 4)
  )

  out <- normalize_blanks_to_na(data)

  expect_equal(out$flag, c("Y", NA_character_, NA_character_, "N"))
  expect_equal(out$value, c(1, 2, 3, 4))
})

test_that("fct_plot_dist_profile renders without color or facet grouping", {
  data <- demo_data
  skip_if_not_installed("lubridate")

  p <- fct_plot_dist_profile(
    data = data,
    var = "AGE",
    show_points = FALSE
  )

  expect_s3_class(p, "plotly")
})

test_that("fct_plot_dist_profile renders with a color grouping", {
  data <- demo_data

  p <- fct_plot_dist_profile(
    data = data,
    var = "AGE",
    color_by = "SEX",
    show_points = FALSE
  )

  expect_s3_class(p, "plotly")
})
