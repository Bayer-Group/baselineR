#' plot_dist_profile UI Function (plot output only)
#'
#' @param id Internal parameters for {shiny}.
#' @param toolbar Show toolbar in card header.
#' @param title Card header title.
#' @param height Plot output height (optional).
#'
#' @noRd
mod_plot_dist_profile_ui <- function(
  id,
  toolbar = TRUE,
  title = "Distribution profile",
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
    toolbar = if (toolbar) mod_plot_dist_profile_toolbar_ui(ns("toolbar")),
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
    card_height = height %||% "500px",
    card_id = plot_card_shiny_id(ns)
  )
}

#' plot_dist_profile toolbar shell — content rendered by server
#'
#' @noRd
mod_plot_dist_profile_toolbar_ui <- function(id) {
  shiny::uiOutput(id)
}

#' Shared distribution profile toolbar markup
#'
#' @param selected Named list with optional `var`, `color_by`, `facet_by`.
#'
#' @noRd
dist_profile_toolbar_markup <- function(
  ns,
  numeric_vars,
  categorical_vars,
  selected = list()
) {
  bslib::toolbar(
    align = "right",
    bslib::toolbar_input_select(
      ns("var"),
      "Variable",
      show_label = TRUE,
      choices = numeric_vars,
      selected = selected$var
    ),
    bslib::toolbar_input_select(
      ns("color_by"),
      "Color by",
      show_label = TRUE,
      choices = c("None" = "", categorical_vars),
      selected = selected$color_by %||% ""
    ),
    bslib::toolbar_input_select(
      ns("facet_by"),
      "Split by",
      show_label = TRUE,
      choices = c("None" = "", categorical_vars),
      selected = selected$facet_by %||% ""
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
dist_profile_advanced_modal <- function(ns, state) {
  shiny::modalDialog(
    title = "Distribution profile \u2014 advanced options",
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
      ns("show_points_modal"),
      "Show data points",
      value = isTRUE(state$show_points)
    )
  )
}

#' plot_dist_profile controls rendered by server with populated choices
#'
#' @noRd
mod_plot_dist_profile_controls_ui <- function(id) {
  ns <- NS(id)
  shiny::uiOutput(ns("controls"))
}

#' plot_dist_profile Server Functions
#'
#' @param defaults Optional list with `var`, `color_by`, and/or `show_points`
#'   to seed the plot on load (used by Overview). Subsequent toolbar changes
#'   require Update; advanced options require Apply in the modal.
#' @param compact If `TRUE`, use tighter group spacing (Overview cards).
#'
#' @noRd
mod_plot_dist_profile_server <- function(
  id,
  r,
  defaults = NULL,
  compact = FALSE
) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    logger::log_debug("[dist_profile/{id}] server initialised")

    df <- shiny::reactive({
      req(r$data)
      r$data
    })

    numeric_vars <- shiny::reactive(get_vars_numeric(df()))
    date_vars <- shiny::reactive(get_vars_date(df()))
    profile_vars <- shiny::reactive({
      c(numeric_vars(), date_vars())
    })
    categorical_vars <- shiny::reactive(get_vars_categorical(df()))

    plot_state <- shiny::reactiveVal(NULL)

    toolbar_selected <- function() {
      state <- plot_state()
      if (!is.null(state)) {
        return(list(
          var = state$var,
          color_by = state$color_by %||% "",
          facet_by = state$facet_by %||% ""
        ))
      }
      if (!is.null(defaults)) {
        return(list(
          var = defaults$var,
          color_by = defaults$color_by %||% "",
          facet_by = defaults$facet_by %||% ""
        ))
      }
      list(var = NULL, color_by = "", facet_by = "")
    }

    resolve_show_points <- function(fallback = TRUE) {
      if (!is.null(input$show_points)) {
        return(isTRUE(input$show_points))
      }
      prev <- plot_state()
      if (!is.null(prev)) {
        return(isTRUE(prev$show_points))
      }
      fallback
    }

    commit_toolbar_state <- function(show_points = resolve_show_points()) {
      req(input$var)
      list(
        var = input$var,
        color_by = input$color_by %||% "",
        facet_by = input$facet_by %||% "",
        show_points = show_points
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
        state <- plot_state() %||% list(show_points = TRUE)
        shiny::showModal(dist_profile_advanced_modal(ns, state))
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$advanced_apply,
      {
        req(input$var)
        shiny::removeModal()
        plot_state(commit_toolbar_state(isTRUE(input$show_points_modal)))
      },
      ignoreInit = TRUE
    )

    if (!is.null(defaults)) {
      defaults_seeded <- shiny::reactiveVal(FALSE)
      shiny::observe({
        req(!defaults_seeded())
        var <- defaults$var
        color_by <- defaults$color_by %||% ""
        show_points <- defaults$show_points %||% TRUE
        req(!is.null(var), var %in% profile_vars())
        plot_state(list(
          var = var,
          color_by = color_by,
          facet_by = defaults$facet_by %||% "",
          show_points = show_points
        ))
        defaults_seeded(TRUE)
      })
    }

    output$controls <- renderUI({
      logger::log_debug("[dist_profile/{id}] rendering controls with choices")
      shiny::tagList(
        shiny::selectizeInput(
          ns("var"),
          "Variable",
          choices = profile_vars()
        ),
        shiny::selectizeInput(
          ns("color_by"),
          "Color by (optional)",
          choices = c("None" = "", categorical_vars())
        ),
        shiny::selectizeInput(
          ns("facet_by"),
          "Split by (optional)",
          choices = c("None" = "", categorical_vars())
        ),
        shiny::checkboxInput(
          ns("show_points"),
          "Show data points",
          value = TRUE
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
      logger::log_debug("[dist_profile/{id}] rendering toolbar with choices")
      dist_profile_toolbar_markup(
        ns,
        profile_vars(),
        categorical_vars(),
        selected = toolbar_selected()
      )
    })

    output$plot <- bind_plot_builder_update(
      plotly::renderPlotly({
        state <- plot_state()
        req(state)
        logger::log_debug(
          "[dist_profile/{id}] rendering plot (var={state$var})"
        )
        with_plot_progress(
          glue::glue("Building distribution profile for {state$var}..."),
          fct_plot_dist_profile(
            df(),
            var = state$var,
            color_by = state$color_by,
            facet_by = state$facet_by,
            show_points = state$show_points,
            palette = resolve_color_palette(r),
            compact = compact
          )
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
# mod_plot_dist_profile_ui("plot_dist_profile_1")

## To be copied in the server
# mod_plot_dist_profile_server("plot_dist_profile_1")
