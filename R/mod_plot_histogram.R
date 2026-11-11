#' plot_histogram UI Function (plot output only)
#'
#' @noRd
mod_plot_histogram_ui <- function(
  id,
  toolbar = TRUE,
  title = "Histogram",
  height = NULL,
  full_screen = TRUE,
  card_class = NULL,
  card_style = NULL,
  plot_body_style = NULL,
  plot_body_class = NULL
) {
  ns <- NS(id)
  plot_module_card(
    title = title,
    toolbar = if (toolbar) mod_plot_histogram_toolbar_ui(ns("toolbar")),
    plot_output = plotly::plotlyOutput(
      ns("plot"),
      width = "100%",
      height = "100%"
    ),
    full_screen = full_screen,
    card_class = card_class,
    card_style = card_style,
    plot_body_style = plot_body_style,
    plot_body_class = plot_body_class,
    card_height = height,
    card_id = plot_card_shiny_id(ns)
  )
}

#' @noRd
mod_plot_histogram_toolbar_ui <- function(id) {
  shiny::uiOutput(id)
}

#' @noRd
histogram_toolbar_markup <- function(
  ns,
  profile_vars,
  categorical_vars,
  selected = list()
) {
  bslib::toolbar(
    align = "right",
    bslib::toolbar_input_select(
      ns("x"),
      "Variable",
      show_label = TRUE,
      choices = profile_vars,
      selected = selected$x
    ),
    bslib::toolbar_input_select(
      ns("fill_by"),
      "Fill by",
      show_label = TRUE,
      choices = c("None" = "", categorical_vars),
      selected = selected$fill_by %||% ""
    ),
    bslib::toolbar_input_select(
      ns("facet_by"),
      "Facet by",
      show_label = TRUE,
      choices = c("None" = "", categorical_vars),
      selected = selected$facet_by %||% ""
    ),
    bslib::toolbar_input_button(
      ns("update"),
      label = "Update",
      icon = bsicons::bs_icon("arrow-clockwise"),
      tooltip = "Update plot"
    )
  )
}

#' @noRd
mod_plot_histogram_controls_ui <- function(id) {
  ns <- NS(id)
  shiny::uiOutput(ns("controls"))
}

#' @noRd
mod_plot_histogram_server <- function(id, r, defaults = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    df <- shiny::reactive({
      req(r$data)
      r$data
    })

    numeric_vars <- shiny::reactive(get_vars_numeric(df()))
    date_vars <- shiny::reactive(get_vars_date(df()))
    profile_vars <- shiny::reactive(c(numeric_vars(), date_vars()))
    categorical_vars <- shiny::reactive(get_vars_categorical(df()))

    plot_state <- shiny::reactiveVal(NULL)

    toolbar_selected <- function() {
      state <- plot_state()
      if (!is.null(state)) {
        return(list(
          x = state$x,
          fill_by = state$fill_by %||% "",
          facet_by = state$facet_by %||% ""
        ))
      }
      if (!is.null(defaults)) {
        return(list(
          x = defaults$x,
          fill_by = defaults$fill_by %||% "",
          facet_by = defaults$facet_by %||% ""
        ))
      }
      list(x = NULL, fill_by = "", facet_by = "")
    }

    observeEvent(
      input$update,
      {
        req(input$x)
        plot_state(list(
          x = input$x,
          fill_by = input$fill_by %||% "",
          facet_by = input$facet_by %||% "",
          bins = as.integer(input$bins %||% 30L)
        ))
      },
      ignoreInit = TRUE
    )

    if (!is.null(defaults)) {
      defaults_seeded <- shiny::reactiveVal(FALSE)
      shiny::observe({
        req(!defaults_seeded())
        x <- defaults$x
        req(!is.null(x), x %in% profile_vars())
        plot_state(list(
          x = x,
          fill_by = defaults$fill_by %||% "",
          facet_by = defaults$facet_by %||% "",
          bins = as.integer(defaults$bins %||% 30L)
        ))
        defaults_seeded(TRUE)
      })
    }

    output$controls <- renderUI({
      shiny::tagList(
        shiny::selectizeInput(
          ns("x"),
          "Variable",
          choices = profile_vars()
        ),
        shiny::selectizeInput(
          ns("fill_by"),
          "Fill by (optional)",
          choices = c("None" = "", categorical_vars())
        ),
        shiny::selectizeInput(
          ns("facet_by"),
          "Facet by (optional)",
          choices = c("None" = "", categorical_vars())
        ),
        shiny::sliderInput(
          ns("bins"),
          "Bins",
          min = 5L,
          max = 100L,
          value = 30L,
          step = 1L
        ),
        bslib::input_task_button(
          ns("update"),
          "Update plot",
          class = "mt-2 w-100",
          label_busy = "Updating plot..."
        )
      )
    })

    output$toolbar <- renderUI({
      plot_state()
      histogram_toolbar_markup(
        ns,
        profile_vars(),
        categorical_vars(),
        selected = toolbar_selected()
      )
    })

    output$plot <- bind_plot_builder_update(
      plotly::renderPlotly({
        state <- plot_state()
        req(state, state$x)
        fct_plot_histogram(
          df(),
          x = state$x,
          fill_by = state$fill_by,
          facet_by = state$facet_by,
          bins = state$bins,
          palette = resolve_color_palette(r)
        ) |>
          use_plotly_container_size()
      }),
      input,
      defaults,
      plot_state
    )
  })
}
