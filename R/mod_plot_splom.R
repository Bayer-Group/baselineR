#' plot_splom UI Function (plot output only)
#'
#' @param id Internal parameters for {shiny}.
#' @param toolbar Show toolbar in card header.
#' @param title Card header title.
#' @param height Plot output height (optional).
#'
#' @noRd
mod_plot_splom_ui <- function(
  id,
  toolbar = TRUE,
  title = "Scatterplot matrix",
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
    toolbar = if (toolbar) mod_plot_splom_toolbar_ui(ns("toolbar")),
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
    card_height = height %||% "600px",
    card_id = plot_card_shiny_id(ns)
  )
}

#' plot_splom toolbar shell — content rendered by server
#'
#' @noRd
mod_plot_splom_toolbar_ui <- function(id) {
  shiny::uiOutput(id)
}

#' Selected numeric variables for SPLOM sidebar controls
#'
#' @noRd
splom_controls_var_selection <- function(num_vars, state = NULL) {
  if (!is.null(state) && !is.null(state$vars) && length(state$vars) >= 2L) {
    vars <- state$vars[state$vars %in% num_vars]
    if (length(vars) >= 2L) {
      return(vars)
    }
  }
  num_vars[seq_len(min(5L, length(num_vars)))]
}

#' Shared SPLOM toolbar markup
#'
#' @noRd
splom_toolbar_markup <- function(ns, cat_vars, selected = list()) {
  bslib::toolbar(
    align = "right",
    bslib::toolbar_input_select(
      ns("color_var"),
      "Color by",
      show_label = TRUE,
      choices = c("None" = "", cat_vars),
      selected = selected$color_var %||% ""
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

#' Matrix layout switches (sidebar or advanced modal)
#'
#' @noRd
splom_layout_switches <- function(ns, layout, id_suffix = "") {
  shiny::tagList(
    bslib::input_switch(
      ns(paste0("show_diagonal", id_suffix)),
      "Diagonal panels",
      value = isTRUE(layout$show_diagonal)
    ),
    bslib::input_switch(
      ns(paste0("show_upper_half", id_suffix)),
      "Upper triangle",
      value = isTRUE(layout$show_upper_half)
    ),
    bslib::input_switch(
      ns(paste0("show_lower_half", id_suffix)),
      "Lower triangle",
      value = isTRUE(layout$show_lower_half)
    )
  )
}

#' @noRd
read_splom_layout <- function(
  input,
  suffix = "",
  fallback = splom_layout_defaults()
) {
  list(
    show_diagonal = isTRUE(
      input[[paste0("show_diagonal", suffix)]] %||% fallback$show_diagonal
    ),
    show_upper_half = isTRUE(
      input[[paste0("show_upper_half", suffix)]] %||% fallback$show_upper_half
    ),
    show_lower_half = isTRUE(
      input[[paste0("show_lower_half", suffix)]] %||% fallback$show_lower_half
    )
  )
}

#' Advanced options modal — pre-filled from committed plot state
#'
#' @noRd
splom_advanced_modal <- function(ns, num_vars, state) {
  layout <- splom_layout_defaults()
  if (!is.null(state$show_diagonal)) {
    layout <- list(
      show_diagonal = state$show_diagonal,
      show_upper_half = state$show_upper_half,
      show_lower_half = state$show_lower_half
    )
  }
  shiny::modalDialog(
    title = "Scatterplot matrix \u2014 advanced options",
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
      choices = num_vars,
      selected = state$vars,
      multiple = TRUE
    ),
    splom_layout_switches(ns, layout, id_suffix = "_modal")
  )
}

#' plot_splom controls rendered by server with populated choices
#'
#' @noRd
mod_plot_splom_controls_ui <- function(id) {
  ns <- NS(id)
  shiny::uiOutput(ns("controls"))
}

#' plot_splom Server Functions
#'
#' @param defaults Optional list with `vars` and/or `color_var`.
#'
#' @noRd
mod_plot_splom_server <- function(id, r, defaults = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    logger::log_debug("[splom/{id}] server initialised")

    df <- shiny::reactive({
      req(r$data)
      r$data
    })

    num_vars <- shiny::reactive(get_vars_numeric(df()))
    cat_vars <- shiny::reactive(get_vars_categorical(df()))

    plot_state <- shiny::reactiveVal(NULL)

    toolbar_selected <- function() {
      state <- plot_state()
      if (!is.null(state)) {
        return(list(color_var = state$color_var %||% ""))
      }
      if (!is.null(defaults)) {
        return(list(color_var = defaults$color_var %||% ""))
      }
      list(color_var = "")
    }

    commit_plot_state <- function(
      vars,
      color_var,
      layout = NULL
    ) {
      prev <- plot_state()
      layout <- layout %||%
        {
          if (!is.null(prev)) {
            list(
              show_diagonal = prev$show_diagonal,
              show_upper_half = prev$show_upper_half,
              show_lower_half = prev$show_lower_half
            )
          } else {
            splom_layout_defaults()
          }
        }
      validate_splom_layout(
        layout$show_upper_half,
        layout$show_lower_half
      )
      list(
        vars = vars,
        color_var = color_var,
        show_diagonal = layout$show_diagonal,
        show_upper_half = layout$show_upper_half,
        show_lower_half = layout$show_lower_half
      )
    }

    commit_toolbar_state <- function(vars = plot_state()$vars) {
      commit_plot_state(
        vars = vars,
        color_var = input$color_var %||% plot_state()$color_var %||% "",
        layout = read_splom_layout(
          input,
          suffix = "_modal",
          fallback = plot_state()
        )
      )
    }

    observe_select_all_clear(session, "vars_modal", num_vars)

    observeEvent(
      input$update,
      {
        vars <- input$vars
        if (is.null(vars) || length(vars) < 2) {
          vars <- plot_state()$vars
        }
        req(!is.null(vars), length(vars) >= 2)
        layout <- read_splom_layout(input, suffix = "", fallback = plot_state())
        plot_state(commit_plot_state(
          vars = vars,
          color_var = input$color_var %||% plot_state()$color_var %||% "",
          layout = layout
        ))
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$advanced,
      {
        nums <- num_vars()
        state <- plot_state() %||% list(vars = defaults$vars %||% nums)
        shiny::showModal(splom_advanced_modal(ns, nums, state))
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
        plot_state(commit_toolbar_state(vars = vars))
      },
      ignoreInit = TRUE
    )

    if (!is.null(defaults)) {
      defaults_seeded <- shiny::reactiveVal(FALSE)
      shiny::observe({
        req(!defaults_seeded())
        nums <- num_vars()
        vars <- defaults$vars %||% nums
        req(length(vars) >= 2)
        def_layout <- splom_layout_defaults()
        plot_state(list(
          vars = vars,
          color_var = defaults$color_var %||% "",
          show_diagonal = defaults$show_diagonal %||% def_layout$show_diagonal,
          show_upper_half = defaults$show_upper_half %||%
            def_layout$show_upper_half,
          show_lower_half = defaults$show_lower_half %||%
            def_layout$show_lower_half
        ))
        defaults_seeded(TRUE)
      })
    }

    output$controls <- renderUI({
      logger::log_debug("[splom/{id}] rendering controls with choices")
      state <- shiny::isolate(plot_state())
      layout <- splom_layout_defaults()
      if (!is.null(state)) {
        layout <- list(
          show_diagonal = state$show_diagonal,
          show_upper_half = state$show_upper_half,
          show_lower_half = state$show_lower_half
        )
      }
      shiny::tagList(
        select_all_clear_links(ns, "vars"),
        shiny::selectizeInput(
          ns("vars"),
          "Numeric variables",
          choices = num_vars(),
          selected = splom_controls_var_selection(num_vars(), state),
          multiple = TRUE
        ),
        shiny::selectizeInput(
          ns("color_var"),
          "Color by (optional)",
          choices = c("None" = "", cat_vars()),
          selected = if (!is.null(state)) state$color_var %||% "" else ""
        ),
        splom_layout_switches(ns, layout),
        bslib::input_task_button(
          ns("update"),
          "Update plot",
          class = "mt-2 w-100",
          label_busy = "Updating plot..."
        )
      )
    })

    observe_select_all_clear(session, "vars", num_vars)

    output$toolbar <- renderUI({
      plot_state()
      splom_toolbar_markup(
        ns,
        cat_vars(),
        selected = toolbar_selected()
      )
    })

    output$plot <- bind_plot_builder_update(
      plotly::renderPlotly({
        state <- plot_state()
        req(state, length(state$vars) >= 2)
        logger::log_debug(
          "[splom/{id}] rendering plot (n_vars={length(state$vars)})"
        )
        layout_def <- splom_layout_defaults()
        with_plot_progress(
          glue::glue(
            "Building scatterplot matrix ({length(state$vars)} variables)..."
          ),
          fct_plot_splom(
            df(),
            vars = state$vars,
            color_var = state$color_var,
            palette = resolve_color_palette(r),
            show_diagonal = state$show_diagonal %||% layout_def$show_diagonal,
            show_upper_half = state$show_upper_half %||%
              layout_def$show_upper_half,
            show_lower_half = state$show_lower_half %||%
              layout_def$show_lower_half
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
# mod_plot_splom_ui("plot_splom_1")

## To be copied in the server
# mod_plot_splom_server("plot_splom_1")
