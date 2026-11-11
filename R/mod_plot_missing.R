#' plot_missing UI Function (plot output only)
#'
#' @param id Internal parameters for {shiny}.
#' @param toolbar Show toolbar in card header.
#' @param title Card header title.
#' @param height Plot output height (optional).
#'
#' @noRd
mod_plot_missing_ui <- function(
  id,
  toolbar = TRUE,
  title = "Missing data",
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
    toolbar = if (toolbar) mod_plot_missing_toolbar_ui(ns("toolbar")),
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

#' plot_missing toolbar shell — content rendered by server
#'
#' @noRd
mod_plot_missing_toolbar_ui <- function(id) {
  shiny::uiOutput(id)
}

#' Shared missing-data toolbar markup
#'
#' @noRd
missing_toolbar_markup <- function(ns) {
  bslib::toolbar(
    align = "right",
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
missing_advanced_modal <- function(ns, all_vars, state) {
  shiny::modalDialog(
    title = "Missing data \u2014 advanced options",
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
    select_all_clear_links(ns, "vars_modal"),
    shiny::selectizeInput(
      ns("vars_modal"),
      "Variables",
      choices = all_vars,
      selected = state$vars,
      multiple = TRUE
    ),
    bslib::input_switch(
      ns("cluster_modal"),
      "Cluster rows",
      value = isTRUE(state$cluster)
    ),
    bslib::input_switch(
      ns("sort_miss_modal"),
      "Sort columns by % missing",
      value = isTRUE(state$sort_miss)
    )
  )
}

#' plot_missing controls rendered by server with populated choices
#'
#' @noRd
mod_plot_missing_controls_ui <- function(id) {
  ns <- NS(id)
  shiny::uiOutput(ns("controls"))
}

#' plot_missing Server Functions
#'
#' @param defaults Optional list with `vars`, `cluster`, and/or `sort_miss`.
#'
#' @noRd
mod_plot_missing_server <- function(id, r, defaults = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    logger::log_debug("[missing/{id}] server initialised")

    df <- shiny::reactive({
      req(r$data)
      r$data
    })

    all_vars <- shiny::reactive(names(df()))

    plot_state <- shiny::reactiveVal(NULL)

    observe_select_all_clear(session, "vars_modal", all_vars)

    observeEvent(
      input$update,
      {
        vars <- input$vars
        if (is.null(vars) || length(vars) < 1) {
          vars <- plot_state()$vars
        }
        req(!is.null(vars), length(vars) >= 1)
        cluster <- if (!is.null(input$cluster)) {
          isTRUE(input$cluster)
        } else {
          plot_state()$cluster %||% FALSE
        }
        sort_miss <- if (!is.null(input$sort_miss)) {
          isTRUE(input$sort_miss)
        } else {
          plot_state()$sort_miss %||% FALSE
        }
        plot_state(list(
          vars = vars,
          cluster = cluster,
          sort_miss = sort_miss
        ))
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$advanced,
      {
        vars <- all_vars()
        state <- plot_state() %||%
          list(
            vars = defaults$vars %||% vars,
            cluster = FALSE,
            sort_miss = FALSE
          )
        shiny::showModal(missing_advanced_modal(ns, vars, state))
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$advanced_apply,
      {
        vars <- input$vars_modal
        req(length(vars) >= 1)
        shiny::removeModal()
        plot_state(list(
          vars = vars,
          cluster = isTRUE(input$cluster_modal),
          sort_miss = isTRUE(input$sort_miss_modal)
        ))
      },
      ignoreInit = TRUE
    )

    if (!is.null(defaults)) {
      defaults_seeded <- shiny::reactiveVal(FALSE)
      shiny::observe({
        req(!defaults_seeded())
        vars <- defaults$vars %||% all_vars()
        req(length(vars) >= 1)
        plot_state(list(
          vars = vars,
          cluster = isTRUE(defaults$cluster),
          sort_miss = isTRUE(defaults$sort_miss)
        ))
        defaults_seeded(TRUE)
      })
    }

    output$controls <- renderUI({
      logger::log_debug("[missing/{id}] rendering controls with choices")
      shiny::tagList(
        select_all_clear_links(ns, "vars"),
        shiny::selectizeInput(
          ns("vars"),
          "Variables",
          choices = all_vars(),
          selected = all_vars(),
          multiple = TRUE
        ),
        bslib::input_switch(
          ns("cluster"),
          "Cluster rows",
          value = FALSE
        ),
        bslib::input_switch(
          ns("sort_miss"),
          "Sort columns by % missing",
          value = FALSE
        ),
        bslib::input_task_button(
          ns("update"),
          "Update plot",
          class = "mt-2 w-100",
          label_busy = "Updating plot..."
        )
      )
    })

    observe_select_all_clear(session, "vars", all_vars)

    output$toolbar <- renderUI({
      plot_state()
      missing_toolbar_markup(ns)
    })

    output$plot <- bind_plot_builder_update(
      plotly::renderPlotly({
        state <- plot_state()
        req(state, length(state$vars) >= 1)
        logger::log_debug(
          "[missing/{id}] rendering plot (n_vars={length(state$vars)}, cluster={state$cluster}, sort_miss={state$sort_miss})"
        )

        if (length(state$vars) > 50) {
          toast_warning(glue::glue(
            "Rendering missing-data plot for {length(state$vars)} variables; ",
            "plot may be slow or hard to read."
          ))
        }

        d <- df() |> dplyr::select(dplyr::all_of(state$vars))
        with_plot_progress(
          glue::glue(
            "Building missing-data plot ({length(state$vars)} variables)..."
          ),
          fct_plot_missing(
            d,
            cluster = isTRUE(state$cluster),
            sort_miss = isTRUE(state$sort_miss)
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
# mod_plot_missing_ui("plot_missing_1")

## To be copied in the server
# mod_plot_missing_server("plot_missing_1")
