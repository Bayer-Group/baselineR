#' plot_correlation UI Function (plot output only)
#'
#' @param id Internal parameters for {shiny}.
#' @param toolbar Show toolbar in card header.
#' @param title Card header title.
#' @param height Card height in pixels (e.g. `"480px"`); plot fills the card body.
#'
#' @noRd
mod_plot_correlation_ui <- function(
  id,
  toolbar = TRUE,
  title = "Correlation matrix",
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
    toolbar = if (toolbar) mod_plot_correlation_toolbar_ui(ns("toolbar")),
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

#' plot_correlation toolbar shell — content rendered by server
#'
#' @noRd
mod_plot_correlation_toolbar_ui <- function(id) {
  shiny::uiOutput(id)
}

#' Shared correlation toolbar markup
#'
#' @noRd
correlation_toolbar_markup <- function(ns, selected = list()) {
  bslib::toolbar(
    align = "right",
    bslib::toolbar_input_select(
      ns("method"),
      "Method",
      show_label = TRUE,
      choices = c(
        "Pearson" = "pearson",
        "Spearman" = "spearman",
        "Kendall" = "kendall"
      ),
      selected = selected$method %||% "spearman"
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
correlation_advanced_modal <- function(ns, numeric_vars, state) {
  shiny::modalDialog(
    title = "Correlation matrix \u2014 advanced options",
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
      "Numeric variables",
      choices = numeric_vars,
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

#' plot_correlation controls rendered by server with populated choices
#'
#' @noRd
mod_plot_correlation_controls_ui <- function(id) {
  ns <- NS(id)
  shiny::uiOutput(ns("controls"))
}

#' plot_correlation Server Functions
#'
#' @param defaults Optional list with `vars`, `method`, and/or `cluster`.
#'
#' @noRd
mod_plot_correlation_server <- function(id, r, defaults = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    logger::log_debug("[correlation/{id}] server initialised")

    df <- shiny::reactive({
      req(r$data)
      r$data
    })

    numeric_vars <- shiny::reactive(get_vars_numeric(df()))

    plot_state <- shiny::reactiveVal(NULL)

    toolbar_selected <- function() {
      state <- plot_state()
      if (!is.null(state)) {
        return(list(method = state$method %||% "spearman"))
      }
      if (!is.null(defaults)) {
        return(list(method = defaults$method %||% "spearman"))
      }
      list(method = "spearman")
    }

    commit_toolbar_state <- function(
      vars = plot_state()$vars,
      cluster = plot_state()$cluster %||% FALSE
    ) {
      list(
        vars = vars,
        method = input$method %||% plot_state()$method %||% "spearman",
        cluster = cluster
      )
    }

    observe_select_all_clear(session, "vars_modal", numeric_vars)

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
          method = input$method %||% plot_state()$method %||% "spearman",
          cluster = cluster
        ))
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$advanced,
      {
        nums <- numeric_vars()
        state <- plot_state() %||%
          list(
            vars = defaults$vars %||% nums,
            cluster = FALSE
          )
        shiny::showModal(correlation_advanced_modal(ns, nums, state))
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
            "Please select at least 2 numeric variables."
          )
        )
        shiny::removeModal()
        plot_state(commit_toolbar_state(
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
        nums <- numeric_vars()
        vars <- defaults$vars %||% nums
        req(length(vars) >= 2)
        plot_state(list(
          vars = vars,
          method = defaults$method %||% "spearman",
          cluster = isTRUE(defaults$cluster)
        ))
        defaults_seeded(TRUE)
      })
    }

    output$controls <- renderUI({
      logger::log_debug("[correlation/{id}] rendering controls with choices")
      shiny::tagList(
        select_all_clear_links(ns, "vars"),
        shiny::selectizeInput(
          ns("vars"),
          "Numeric variables",
          choices = numeric_vars(),
          selected = numeric_vars(),
          multiple = TRUE
        ),
        shiny::selectizeInput(
          ns("method"),
          "Method",
          choices = c(
            "Pearson" = "pearson",
            "Spearman" = "spearman",
            "Kendall" = "kendall"
          ),
          selected = "spearman"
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

    observe_select_all_clear(session, "vars", numeric_vars)

    output$toolbar <- renderUI({
      plot_state()
      correlation_toolbar_markup(ns, selected = toolbar_selected())
    })

    output$plot <- bind_plot_builder_update(
      plotly::renderPlotly({
        state <- plot_state()
        req(state, length(state$vars) >= 2, state$method)
        logger::log_debug(
          "[correlation/{id}] rendering plot (n_vars={length(state$vars)}, method={state$method})"
        )
        with_plot_progress(
          glue::glue(
            "Computing {state$method} correlations ({length(state$vars)} variables)..."
          ),
          fct_plot_correlation(
            df(),
            vars = state$vars,
            method = state$method,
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
# mod_plot_correlation_ui("plot_correlation_1")

## To be copied in the server
# mod_plot_correlation_server("plot_correlation_1")
