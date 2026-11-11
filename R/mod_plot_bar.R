#' plot_bar UI Function (plot output only)
#'
#' @param id Internal parameters for {shiny}.
#' @param toolbar Show toolbar in card header.
#' @param title Card header title.
#' @param height Card height in pixels (e.g. `"350px"`); plot fills the card body.
#'
#' @noRd
mod_plot_bar_ui <- function(
  id,
  toolbar = TRUE,
  title = "Bar chart",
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
    toolbar = if (toolbar) mod_plot_bar_toolbar_ui(ns("toolbar")),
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

#' plot_bar toolbar shell — content rendered by server
#'
#' @noRd
mod_plot_bar_toolbar_ui <- function(id) {
  shiny::uiOutput(id)
}

#' Shared bar chart toolbar markup
#'
#' @param selected Named list with optional `x`, `fill_by`, `facet_by`, `position`.
#'
#' @noRd
bar_toolbar_markup <- function(ns, categorical_vars, selected = list()) {
  bslib::toolbar(
    align = "right",
    bslib::toolbar_input_select(
      ns("x"),
      "Category",
      show_label = TRUE,
      choices = categorical_vars,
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
    bslib::toolbar_input_select(
      ns("position"),
      "Bar position",
      show_label = TRUE,
      choices = c(
        "Stacked" = "stack",
        "Dodged" = "dodge",
        "Filled / proportional" = "fill"
      ),
      selected = selected$position %||% "stack"
    ),
    bslib::toolbar_input_button(
      ns("advanced"),
      label = "Advanced",
      icon = bsicons::bs_icon("gear"),
      tooltip = "More options"
    ),
    bslib::toolbar_input_button(
      ns("update"),
      label = "Update",
      icon = bsicons::bs_icon("arrow-clockwise"),
      tooltip = "Update plot"
    )
  )
}

#' Advanced options modal — pre-filled from committed plot state
#'
#' @noRd
bar_advanced_modal <- function(ns, state) {
  shiny::modalDialog(
    title = "Bar chart \u2014 advanced options",
    easyClose = TRUE,
    size = "m",
    footer = shiny::tagList(
      shiny::modalButton("Cancel"),
      shiny::actionButton(
        ns("advanced_apply"),
        "Apply",
        class = "btn-primary"
      )
    ),
    bslib::input_switch(
      ns("flip_modal"),
      "Flip coordinates",
      value = isTRUE(state$flip)
    )
  )
}

#' plot_bar controls rendered by server with populated choices
#'
#' @noRd
mod_plot_bar_controls_ui <- function(id) {
  ns <- NS(id)
  shiny::uiOutput(ns("controls"))
}

#' plot_bar Server Functions
#'
#' @param defaults Optional list with `x`, `fill_by`, and/or `flip` to seed the
#'   plot on load (used by Overview).
#'
#' @noRd
mod_plot_bar_server <- function(id, r, defaults = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    logger::log_debug("[bar/{id}] server initialised")

    df <- reactive({
      req(r$data)
      r$data
    })

    categorical_vars <- shiny::reactive(get_vars_categorical(df()))

    plot_state <- shiny::reactiveVal(NULL)

    toolbar_selected <- function() {
      state <- plot_state()
      if (!is.null(state)) {
        return(list(
          x = state$x,
          fill_by = state$fill_by %||% "",
          facet_by = state$facet_by %||% "",
          position = state$position %||% "stack"
        ))
      }
      if (!is.null(defaults)) {
        return(list(
          x = defaults$x,
          fill_by = defaults$fill_by %||% "",
          facet_by = defaults$facet_by %||% "",
          position = defaults$position %||% "stack"
        ))
      }
      list(
        x = NULL,
        fill_by = "",
        facet_by = "",
        position = "stack"
      )
    }

    resolve_flip <- function(fallback = FALSE) {
      if (!is.null(input$flip)) {
        return(isTRUE(input$flip))
      }
      prev <- plot_state()
      if (!is.null(prev)) {
        return(isTRUE(prev$flip))
      }
      fallback
    }

    commit_toolbar_state <- function(flip = resolve_flip()) {
      req(input$x)
      list(
        x = input$x,
        fill_by = input$fill_by %||% "",
        facet_by = input$facet_by %||% "",
        position = input$position %||% "stack",
        flip = flip
      )
    }

    observeEvent(
      input$update,
      plot_state(commit_toolbar_state()),
      ignoreInit = TRUE
    )

    observeEvent(
      input$advanced,
      {
        state <- plot_state() %||% list(flip = FALSE)
        shiny::showModal(bar_advanced_modal(ns, state))
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$advanced_apply,
      {
        req(input$x)
        shiny::removeModal()
        plot_state(commit_toolbar_state(isTRUE(input$flip_modal)))
      },
      ignoreInit = TRUE
    )

    if (!is.null(defaults)) {
      defaults_seeded <- shiny::reactiveVal(FALSE)
      shiny::observe({
        req(!defaults_seeded())
        x <- defaults$x
        fill_by <- defaults$fill_by %||% ""
        req(!is.null(x), x %in% categorical_vars())
        plot_state(list(
          x = x,
          fill_by = fill_by,
          facet_by = defaults$facet_by %||% "",
          position = defaults$position %||% "stack",
          flip = isTRUE(defaults$flip)
        ))
        defaults_seeded(TRUE)
      })
    }

    output$controls <- renderUI({
      logger::log_debug("[bar/{id}] rendering controls with choices")
      shiny::tagList(
        shiny::selectizeInput(
          ns("x"),
          "Category",
          choices = categorical_vars()
        ),
        shiny::selectizeInput(
          ns("fill_by"),
          "Fill by",
          choices = c("None" = "", categorical_vars())
        ),
        shiny::selectizeInput(
          ns("facet_by"),
          "Facet by",
          choices = c("None" = "", categorical_vars())
        ),
        shiny::selectizeInput(
          ns("position"),
          "Bar position",
          choices = c(
            "Stacked" = "stack",
            "Dodged" = "dodge",
            "Filled / proportional" = "fill"
          ),
          selected = "stack"
        ),
        shiny::checkboxInput(ns("flip"), "Flip coordinates", value = FALSE),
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
      logger::log_debug("[bar/{id}] rendering toolbar controls with choices")
      bar_toolbar_markup(
        ns,
        categorical_vars(),
        selected = toolbar_selected()
      )
    })

    output$plot <- bind_plot_builder_update(
      plotly::renderPlotly({
        state <- plot_state()
        req(state)
        logger::log_debug("[bar/{id}] rendering plot (x={state$x})")
        fct_plot_bar(
          df(),
          x = state$x,
          fill_by = state$fill_by,
          facet_by = state$facet_by,
          position = state$position,
          flip = state$flip,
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

## To be copied in the UI
# mod_plot_bar_ui("plot_bar_1")

## To be copied in the server
# mod_plot_bar_server("plot_bar_1")
