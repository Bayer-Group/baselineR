#' plot_cat_assoc UI Function (plot output only)
#'
#' @param id Internal parameters for {shiny}.
#' @param toolbar Show toolbar in card header.
#' @param title Card header title.
#' @param height Plot output height (optional).
#'
#' @noRd
mod_plot_cat_assoc_ui <- function(
  id,
  toolbar = TRUE,
  title = "Categorical association matrix",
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
    toolbar = if (toolbar) mod_plot_cat_assoc_toolbar_ui(ns("toolbar")),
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

#' plot_cat_assoc toolbar shell — content rendered by server
#'
#' @noRd
mod_plot_cat_assoc_toolbar_ui <- function(id) {
  shiny::uiOutput(id)
}

#' Shared categorical association toolbar markup
#'
#' @noRd
cat_assoc_toolbar_markup <- function(ns) {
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
cat_assoc_advanced_modal <- function(ns, cat_vars, state) {
  shiny::modalDialog(
    title = "Categorical association \u2014 advanced options",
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
      "Categorical variables",
      choices = cat_vars,
      selected = state$vars,
      multiple = TRUE
    ),
    bslib::input_switch(
      ns("cluster_modal"),
      "Reorder by hierarchical clustering",
      value = isTRUE(state$cluster)
    )
  )
}

#' plot_cat_assoc controls rendered by server with populated choices
#'
#' @noRd
mod_plot_cat_assoc_controls_ui <- function(id) {
  ns <- NS(id)
  shiny::uiOutput(ns("controls"))
}

#' plot_cat_assoc Server Functions
#'
#' @param defaults Optional list with `vars` and/or `cluster`.
#'
#' @noRd
mod_plot_cat_assoc_server <- function(id, r, defaults = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    logger::log_debug("[cat_assoc/{id}] server initialised")

    df <- shiny::reactive({
      req(r$data)
      r$data
    })

    cat_vars <- shiny::reactive(get_vars_categorical(df()))

    plot_state <- shiny::reactiveVal(NULL)

    observe_select_all_clear(session, "vars_modal", cat_vars)

    observeEvent(
      input$update,
      {
        vars <- input$vars
        if (is.null(vars) || length(vars) < 2) {
          vars <- plot_state()$vars
        }
        req(!is.null(vars), length(vars) >= 2)
        cluster <- if (!is.null(input$cluster)) {
          isTRUE(input$cluster)
        } else {
          plot_state()$cluster %||% FALSE
        }
        plot_state(list(
          vars = vars,
          cluster = cluster
        ))
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$advanced,
      {
        cats <- cat_vars()
        state <- plot_state() %||%
          list(
            vars = defaults$vars %||% cats,
            cluster = FALSE
          )
        shiny::showModal(cat_assoc_advanced_modal(ns, cats, state))
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$advanced_apply,
      {
        vars <- input$vars_modal
        shiny::validate(
          shiny::need(
            length(vars) >= 2,
            "Please select at least 2 categorical variables."
          )
        )
        shiny::removeModal()
        plot_state(list(
          vars = vars,
          cluster = isTRUE(input$cluster_modal)
        ))
      },
      ignoreInit = TRUE
    )

    if (!is.null(defaults)) {
      defaults_seeded <- shiny::reactiveVal(FALSE)
      shiny::observe({
        req(!defaults_seeded())
        cats <- cat_vars()
        vars <- defaults$vars %||% cats
        req(length(vars) >= 2)
        plot_state(list(
          vars = vars,
          cluster = isTRUE(defaults$cluster)
        ))
        defaults_seeded(TRUE)
      })
    }

    output$controls <- renderUI({
      logger::log_debug("[cat_assoc/{id}] rendering controls with choices")
      shiny::tagList(
        select_all_clear_links(ns, "vars"),
        shiny::selectizeInput(
          ns("vars"),
          "Categorical variables",
          choices = cat_vars(),
          selected = cat_vars(),
          multiple = TRUE
        ),
        bslib::input_switch(
          ns("cluster"),
          "Reorder by hierarchical clustering",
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

    observe_select_all_clear(session, "vars", cat_vars)

    output$toolbar <- renderUI({
      plot_state()
      cat_assoc_toolbar_markup(ns)
    })

    output$plot <- bind_plot_builder_update(
      plotly::renderPlotly({
        state <- plot_state()
        req(state, length(state$vars) >= 2)
        logger::log_debug(
          "[cat_assoc/{id}] rendering plot (n_vars={length(state$vars)})"
        )
        with_plot_progress(
          glue::glue(
            "Computing categorical associations ({length(state$vars)} variables)..."
          ),
          fct_plot_cat_assoc(
            df(),
            vars = state$vars,
            cluster = isTRUE(state$cluster),
            palette = resolve_color_palette(r)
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
# mod_plot_cat_assoc_ui("plot_cat_assoc_1")

## To be copied in the server
# mod_plot_cat_assoc_server("plot_cat_assoc_1")
