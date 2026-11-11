test_that("Plot Builder renders committed settings on the first and subsequent Updates", {
  server <- function(input, output, session) {
    plot_state <- shiny::reactiveVal(NULL)
    session$userData$renders <- 0L
    session$clientData <- shiny::reactiveValues(
      output_plot_width = 600,
      output_plot_height = 400
    )

    # Register the render first to exercise rendering before the commit flushes.
    output$plot <- bind_plot_builder_update(
      shiny::renderText({
        state <- plot_state()
        shiny::req(state)
        session$userData$renders <- session$userData$renders + 1L
        state$value
      }),
      input,
      defaults = NULL,
      plot_state = plot_state
    )
    shiny::observeEvent(
      input$update,
      plot_state(list(value = input$control)),
      ignoreInit = TRUE
    )
  }

  shiny::testServer(server, {
    session$setInputs(
      update = 0,
      control = "first",
      plot_card_full_screen = FALSE
    )
    expect_error(output$plot, class = "shiny.silent.error")
    expect_null(plot_state())
    expect_equal(session$userData$renders, 0L)

    session$setInputs(update = 1)
    expect_equal(output$plot, "first")
    expect_identical(plot_state(), list(value = "first"))
    expect_gt(session$userData$renders, 0L)
    renders <- session$userData$renders

    session$setInputs(control = "second", plot_card_full_screen = TRUE)
    expect_equal(output$plot, "first")
    expect_identical(plot_state(), list(value = "first"))
    expect_equal(session$userData$renders, renders)

    session$clientData$output_plot_width <- 1200
    session$clientData$output_plot_height <- 800
    session$flushReact()
    expect_equal(output$plot, "first")
    expect_equal(session$userData$renders, renders)

    session$setInputs(plot_card_full_screen = FALSE)
    expect_equal(output$plot, "first")
    expect_equal(session$userData$renders, renders)

    session$setInputs(update = 2)
    expect_equal(output$plot, "second")
    expect_identical(plot_state(), list(value = "second"))
    expect_gt(session$userData$renders, renders)
    renders <- session$userData$renders

    # An identical state does not invalidate reactiveVal, but Update still must.
    session$setInputs(update = 3)
    expect_equal(output$plot, "second")
    expect_identical(plot_state(), list(value = "second"))
    expect_gt(session$userData$renders, renders)
    renders <- session$userData$renders

    plot_state(list(value = "committed directly"))
    session$flushReact()
    expect_equal(output$plot, "committed directly")
    expect_gt(session$userData$renders, renders)
  })
})

test_that("Overview reacts to committed settings and data, not fullscreen or dimensions", {
  server <- function(input, output, session) {
    defaults <- list(value = "seeded")
    plot_state <- shiny::reactiveVal(defaults)
    data <- shiny::reactiveVal("original data")
    session$userData$renders <- 0L
    session$clientData <- shiny::reactiveValues(
      output_plot_width = 600,
      output_plot_height = 400
    )

    output$plot <- bind_plot_builder_update(
      shiny::renderText({
        state <- plot_state()
        shiny::req(state)
        session$userData$renders <- session$userData$renders + 1L
        paste(state$value, data(), sep = " / ")
      }),
      input,
      defaults = defaults,
      plot_state = plot_state
    )
  }

  for (initial_fullscreen in list(NULL, FALSE)) {
    shiny::testServer(server, {
      session$setInputs(
        control = "uncommitted",
        plot_card_full_screen = initial_fullscreen
      )
      expect_equal(output$plot, "seeded / original data")
      expect_equal(session$userData$renders, 1L)
      renders <- session$userData$renders

      session$setInputs(
        control = "another choice",
        plot_card_full_screen = TRUE
      )
      expect_equal(output$plot, "seeded / original data")
      expect_equal(session$userData$renders, renders)

      session$clientData$output_plot_width <- 1200
      session$clientData$output_plot_height <- 800
      session$flushReact()
      expect_equal(output$plot, "seeded / original data")
      expect_equal(session$userData$renders, renders)

      session$setInputs(plot_card_full_screen = FALSE)
      expect_equal(output$plot, "seeded / original data")
      expect_equal(session$userData$renders, renders)

      plot_state(list(value = "committed"))
      session$flushReact()
      expect_equal(output$plot, "committed / original data")
      expect_gt(session$userData$renders, renders)
      renders <- session$userData$renders

      data("filtered data")
      session$flushReact()
      expect_equal(output$plot, "committed / filtered data")
      expect_gt(session$userData$renders, renders)
    })
  }
})
