test_that("apply_app_dataset sets shared reactive state", {
  server <- function(input, output, session) {
    r <- shiny::reactiveValues(
      data_raw = NULL,
      data = NULL,
      data_name = NULL
    )
    apply_app_dataset(r, iris, "iris")
  }

  shiny::testServer(server, {
    expect_equal(r$data_name, "iris")
    expect_equal(nrow(r$data_raw), 150L)
    expect_identical(r$data, r$data_raw)
  })
})

test_that("apply_app_dataset rejects non-data.frames", {
  server <- function(input, output, session) {
    r <- shiny::reactiveValues(
      data_raw = NULL,
      data = NULL,
      data_name = NULL
    )
    expect_error(apply_app_dataset(r, list(x = 1), "bad"), "data frame")
  }

  shiny::testServer(server, {})
})
