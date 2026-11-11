#' plot_mixed_assoc UI Function (plot output only)
#'
#' @param id Internal parameters for {shiny}.
#' @param toolbar Show toolbar in card header.
#' @param title Card header title.
#' @param height Plot output height (optional).
#'
#' @noRd
mod_plot_mixed_assoc_ui <- function(
  id,
  toolbar = TRUE,
  title = "Mixed association matrix",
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
    toolbar = if (toolbar) mod_plot_mixed_assoc_toolbar_ui(ns("toolbar")),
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

#' plot_mixed_assoc toolbar shell — content rendered by server
#'
#' @noRd
mod_plot_mixed_assoc_toolbar_ui <- function(id) {
  shiny::uiOutput(id)
}

#' Shared mixed association toolbar markup
#'
#' @noRd
mixed_assoc_toolbar_markup <- function(ns, selected = list()) {
  bslib::toolbar(
    align = "right",
    bslib::toolbar_input_select(
      ns("method"),
      "Method",
      show_label = TRUE,
      choices = c(
        "Eta (correlation ratio)" = "eta",
        "Eta\u00b2 (proportion of variance explained)" = "eta_squared"
      ),
      selected = selected$method %||% "eta"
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
mixed_assoc_advanced_modal <- function(ns, num_vars, cat_vars, state) {
  shiny::modalDialog(
    title = "Mixed association \u2014 advanced options",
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
    select_all_clear_links(ns, "num_vars_modal"),
    shiny::selectizeInput(
      ns("num_vars_modal"),
      "Numeric variables (rows)",
      choices = num_vars,
      selected = state$num_vars,
      multiple = TRUE
    ),
    select_all_clear_links(ns, "cat_vars_modal"),
    shiny::selectizeInput(
      ns("cat_vars_modal"),
      "Categorical variables (columns)",
      choices = cat_vars,
      selected = state$cat_vars,
      multiple = TRUE
    )
  )
}

#' plot_mixed_assoc controls rendered by server with populated choices
#'
#' @noRd
mod_plot_mixed_assoc_controls_ui <- function(id) {
  ns <- NS(id)
  shiny::uiOutput(ns("controls"))
}

#' plot_mixed_assoc Server Functions
#'
#' @param defaults Optional list with `num_vars`, `cat_vars`, and/or `method`.
#'
#' @noRd
mod_plot_mixed_assoc_server <- function(id, r, defaults = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    logger::log_debug("[mixed_assoc/{id}] server initialised")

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
        return(list(method = state$method %||% "eta"))
      }
      if (!is.null(defaults)) {
        return(list(method = defaults$method %||% "eta"))
      }
      list(method = "eta")
    }

    commit_toolbar_state <- function(
      num = plot_state()$num_vars,
      cat = plot_state()$cat_vars
    ) {
      list(
        num_vars = num,
        cat_vars = cat,
        method = input$method %||% plot_state()$method %||% "eta"
      )
    }

    observe_select_all_clear(session, "num_vars_modal", num_vars)
    observe_select_all_clear(session, "cat_vars_modal", cat_vars)

    observeEvent(
      input$update,
      {
        num <- input$num_vars
        cat <- input$cat_vars
        if (is.null(num) || length(num) < 1) {
          num <- plot_state()$num_vars
        }
        if (is.null(cat) || length(cat) < 1) {
          cat <- plot_state()$cat_vars
        }
        req(length(num) >= 1, length(cat) >= 1)
        plot_state(list(
          num_vars = num,
          cat_vars = cat,
          method = input$method %||% plot_state()$method %||% "eta"
        ))
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$advanced,
      {
        nums <- num_vars()
        cats <- cat_vars()
        state <- plot_state() %||%
          list(
            num_vars = defaults$num_vars %||% nums,
            cat_vars = defaults$cat_vars %||% cats
          )
        shiny::showModal(mixed_assoc_advanced_modal(ns, nums, cats, state))
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$advanced_apply,
      {
        num <- input$num_vars_modal
        cat <- input$cat_vars_modal
        shiny::validate(
          shiny::need(
            length(num) >= 1,
            "Please select at least 1 numeric variable."
          ),
          shiny::need(
            length(cat) >= 1,
            "Please select at least 1 categorical variable."
          )
        )
        shiny::removeModal()
        plot_state(commit_toolbar_state(num = num, cat = cat))
      },
      ignoreInit = TRUE
    )

    if (!is.null(defaults)) {
      defaults_seeded <- shiny::reactiveVal(FALSE)
      shiny::observe({
        req(!defaults_seeded())
        nums <- num_vars()
        cats <- cat_vars()
        num <- defaults$num_vars %||% nums
        cat <- defaults$cat_vars %||% cats
        req(length(num) >= 1, length(cat) >= 1)
        plot_state(list(
          num_vars = num,
          cat_vars = cat,
          method = defaults$method %||% "eta"
        ))
        defaults_seeded(TRUE)
      })
    }

    output$controls <- renderUI({
      logger::log_debug("[mixed_assoc/{id}] rendering controls with choices")
      shiny::tagList(
        select_all_clear_links(ns, "num_vars"),
        shiny::selectizeInput(
          ns("num_vars"),
          "Numeric variables (rows)",
          choices = num_vars(),
          selected = num_vars(),
          multiple = TRUE
        ),
        select_all_clear_links(ns, "cat_vars"),
        shiny::selectizeInput(
          ns("cat_vars"),
          "Categorical variables (columns)",
          choices = cat_vars(),
          selected = cat_vars(),
          multiple = TRUE
        ),
        shiny::selectizeInput(
          ns("method"),
          "Method",
          choices = c(
            "Eta (correlation ratio)" = "eta",
            "Eta\u00b2 (proportion of variance explained)" = "eta_squared"
          ),
          selected = "eta"
        ),
        bslib::input_task_button(
          ns("update"),
          "Update plot",
          class = "mt-2 w-100",
          label_busy = "Updating plot..."
        )
      )
    })

    observe_select_all_clear(session, "num_vars", num_vars)
    observe_select_all_clear(session, "cat_vars", cat_vars)

    output$toolbar <- renderUI({
      plot_state()
      mixed_assoc_toolbar_markup(ns, selected = toolbar_selected())
    })

    output$plot <- bind_plot_builder_update(
      plotly::renderPlotly({
        state <- plot_state()
        req(
          state,
          length(state$num_vars) >= 1,
          length(state$cat_vars) >= 1
        )
        logger::log_debug(
          "[mixed_assoc/{id}] rendering plot (n_num={length(state$num_vars)}, n_cat={length(state$cat_vars)})"
        )
        with_plot_progress(
          "Computing mixed association matrix...",
          fct_plot_mixed_assoc(
            df(),
            num_vars = state$num_vars,
            cat_vars = state$cat_vars,
            method = state$method,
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
# mod_plot_mixed_assoc_ui("plot_mixed_assoc_1")

## To be copied in the server
# mod_plot_mixed_assoc_server("plot_mixed_assoc_1")
