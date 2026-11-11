test_that("build_overview_run assigns distribution and association sections", {
  d <- demo_data
  vars <- c("AGE", "SEX", "TRT01A", "AVGDD")
  run <- build_overview_run(d, vars, group_by = "SEX", run = 1L)

  expect_identical(run$run, 1L)
  expect_length(run$sections$distributions$plots, 4L)
  expect_true("associations" %in% names(run$sections))
  expect_true("splom" %in% names(run$sections))
  expect_equal(run$sections$splom$plots[[1L]]$type, "splom_trends")
  expect_equal(overview_default_section(run), "distributions")

  dist_types <- purrr::map_chr(run$sections$distributions$plots, "type")
  expect_true("dist_profile" %in% dist_types)
  expect_true("bar" %in% dist_types)
})

test_that("build_overview_run omits association and splom tabs when too few vars", {
  d <- demo_data
  run <- build_overview_run(d, "AGE", group_by = NULL, run = 2L)

  expect_null(run$sections$associations)
  expect_null(run$sections$splom)
  expect_identical(overview_section_ids(run), c("distributions", "missing"))
})

test_that("overview_safe_var_id sanitizes special characters", {
  expect_equal(overview_safe_var_id("A/B"), "A_B")
})
