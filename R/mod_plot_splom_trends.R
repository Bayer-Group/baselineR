#' @noRd
splom_trends_layer_defaults <- function() {
  list(
    show_points = FALSE,
    show_smooth_overall = TRUE,
    show_smooth_by_strata = FALSE,
    show_confidence = TRUE,
    point_alpha = 0.3
  )
}

#' plot_splom_trends UI Function (plot output only)
#'
#' @noRd
mod_plot_splom_trends_ui <- function(
  id,
  toolbar = TRUE,
  title = "Scatterplot matrix (trends)",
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
    toolbar = if (toolbar) mod_plot_splom_trends_toolbar_ui(ns("toolbar")),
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

#' @noRd
mod_plot_splom_trends_toolbar_ui <- function(id) {
  shiny::uiOutput(id)
}

#' @noRd
splom_trends_point_alpha_slider <- function(ns, value, id_suffix = "") {
  shiny::sliderInput(
    ns(paste0("point_alpha", id_suffix)),
    "Point transparency",
    min = 0,
    max = 1,
    value = value,
    step = 0.01
  )
}

#' @noRd
splom_trends_layer_switches <- function(ns, layers, id_suffix = "") {
  sfx <- id_suffix
  shiny::tagList(
    bslib::input_switch(
      ns(paste0("show_points", sfx)),
      "Points",
      value = isTRUE(layers$show_points)
    ),
    splom_trends_point_alpha_slider(
      ns,
      layers$point_alpha,
      id_suffix = sfx
    ),
    bslib::input_switch(
      ns(paste0("show_smooth_overall", sfx)),
      "Overall smooth",
      value = isTRUE(layers$show_smooth_overall)
    ),
    bslib::input_switch(
      ns(paste0("show_smooth_by_strata", sfx)),
      "Stratified smooth",
      value = isTRUE(layers$show_smooth_by_strata)
    ),
    bslib::input_switch(
      ns(paste0("show_confidence", sfx)),
      "95% confidence band",
      value = isTRUE(layers$show_confidence)
    )
  )
}

#' @noRd
read_splom_trends_layers <- function(
  input,
  suffix = "",
  fallback = splom_trends_layer_defaults()
) {
  list(
    show_points = isTRUE(
      input[[paste0("show_points", suffix)]] %||% fallback$show_points
    ),
    show_smooth_overall = isTRUE(
      input[[paste0("show_smooth_overall", suffix)]] %||%
        fallback$show_smooth_overall
    ),
    show_smooth_by_strata = isTRUE(
      input[[paste0("show_smooth_by_strata", suffix)]] %||%
        fallback$show_smooth_by_strata
    ),
    show_confidence = isTRUE(
      input[[paste0("show_confidence", suffix)]] %||% fallback$show_confidence
    ),
    point_alpha = {
      raw <- input[[paste0("point_alpha", suffix)]]
      if (is.null(raw)) {
        fallback$point_alpha %||% splom_trends_layer_defaults()$point_alpha
      } else {
        as.numeric(raw)
      }
    }
  )
}

#' @noRd
splom_trends_toolbar_markup <- function(ns, cat_vars, selected = list()) {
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

#' @noRd
splom_trends_advanced_modal <- function(ns, num_vars, state) {
  layers <- splom_trends_layer_defaults()
  if (!is.null(state$show_points)) {
    layer_defs <- splom_trends_layer_defaults()
    layers <- list(
      show_points = state$show_points,
      show_smooth_overall = state$show_smooth_overall,
      show_smooth_by_strata = state$show_smooth_by_strata,
      show_confidence = state$show_confidence,
      point_alpha = state$point_alpha %||% layer_defs$point_alpha
    )
  }
  shiny::modalDialog(
    title = "Scatterplot matrix (trends) \u2014 advanced options",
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
    splom_trends_layer_switches(ns, layers, id_suffix = "_modal")
  )
}

#' @noRd
mod_plot_splom_trends_controls_ui <- function(id) {
  ns <- NS(id)
  shiny::uiOutput(ns("controls"))
}

#' @noRd
mod_plot_splom_trends_server <- function(id, r, defaults = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    logger::log_debug("[splom_trends/{id}] server initialised")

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
      layers = NULL
    ) {
      prev <- plot_state()
      layer_defs <- splom_trends_layer_defaults()
      layers <- layers %||%
        {
          if (!is.null(prev)) {
            list(
              show_points = prev$show_points,
              show_smooth_overall = prev$show_smooth_overall,
              show_smooth_by_strata = prev$show_smooth_by_strata,
              show_confidence = prev$show_confidence,
              point_alpha = prev$point_alpha %||% layer_defs$point_alpha
            )
          } else {
            layer_defs
          }
        }
      list(
        vars = vars,
        color_var = color_var,
        show_points = layers$show_points,
        show_smooth_overall = layers$show_smooth_overall,
        show_smooth_by_strata = layers$show_smooth_by_strata,
        show_confidence = layers$show_confidence,
        point_alpha = layers$point_alpha
      )
    }

    commit_toolbar_state <- function(vars = plot_state()$vars) {
      layers <- read_splom_trends_layers(
        input,
        suffix = "_modal",
        fallback = plot_state()
      )
      commit_plot_state(
        vars = vars,
        color_var = input$color_var %||% plot_state()$color_var %||% "",
        layers = layers
      )
    }

    observe_select_all_clear(session, "vars_modal", num_vars)

    apply_plot_state <- function(state) {
      err <- check_splom_trends_layers(
        state$show_points,
        state$show_smooth_overall,
        state$show_smooth_by_strata,
        state$color_var
      )
      if (!is.null(err)) {
        shiny::showNotification(err, type = "error", duration = 8)
        return(invisible(NULL))
      }
      plot_state(state)
    }

    observeEvent(
      input$update,
      {
        vars <- input$vars
        if (is.null(vars) || length(vars) < 2) {
          vars <- plot_state()$vars
        }
        req(!is.null(vars), length(vars) >= 2)
        layers <- read_splom_trends_layers(
          input,
          suffix = "",
          fallback = plot_state()
        )
        apply_plot_state(commit_plot_state(
          vars = vars,
          color_var = input$color_var %||% plot_state()$color_var %||% "",
          layers = layers
        ))
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$advanced,
      {
        nums <- num_vars()
        state <- plot_state() %||% list(vars = defaults$vars %||% nums)
        shiny::showModal(splom_trends_advanced_modal(ns, nums, state))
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
        apply_plot_state(commit_toolbar_state(vars = vars))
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
        layer_defs <- splom_trends_layer_defaults()
        plot_state(list(
          vars = vars,
          color_var = defaults$color_var %||% "",
          show_points = defaults$show_points %||% layer_defs$show_points,
          show_smooth_overall = defaults$show_smooth_overall %||%
            layer_defs$show_smooth_overall,
          show_smooth_by_strata = defaults$show_smooth_by_strata %||%
            layer_defs$show_smooth_by_strata,
          show_confidence = defaults$show_confidence %||%
            layer_defs$show_confidence,
          point_alpha = defaults$point_alpha %||% layer_defs$point_alpha
        ))
        defaults_seeded(TRUE)
      })
    }

    output$controls <- renderUI({
      state <- shiny::isolate(plot_state())
      layers <- splom_trends_layer_defaults()
      if (!is.null(state)) {
        layers <- list(
          show_points = state$show_points,
          show_smooth_overall = state$show_smooth_overall,
          show_smooth_by_strata = state$show_smooth_by_strata,
          show_confidence = state$show_confidence,
          point_alpha = state$point_alpha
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
        splom_trends_layer_switches(ns, layers),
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
      splom_trends_toolbar_markup(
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
          "[splom_trends/{id}] rendering plot (n_vars={length(state$vars)})"
        )
        with_plot_progress(
          glue::glue(
            "Building scatterplot matrix with trends ({length(state$vars)} variables)..."
          ),
          fct_plot_splom_trends(
            df(),
            vars = state$vars,
            color_var = state$color_var,
            show_points = state$show_points,
            show_smooth_overall = state$show_smooth_overall,
            show_smooth_by_strata = state$show_smooth_by_strata,
            show_confidence = state$show_confidence,
            point_alpha = state$point_alpha,
            palette = resolve_color_palette(r)
          )
        ) |>
          use_plotly_container_size()
      }) |>
        shiny::bindCache(
          rlang::hash(df()),
          rlang::hash(plot_state()),
          resolve_color_palette(r)
        ),
      input,
      defaults,
      plot_state
    )
  })
}
