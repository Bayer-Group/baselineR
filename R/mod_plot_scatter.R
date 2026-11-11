#' plot_scatter UI Function (plot output only)
#'
#' @param id Internal parameters for {shiny}.
#' @param toolbar Show toolbar in card header.
#' @param title Card header title.
#' @param height Card height in pixels (e.g. `"350px"`); plot fills the card body.
#'
#' @noRd
mod_plot_scatter_ui <- function(
  id,
  toolbar = TRUE,
  title = "Scatterplot",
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
    toolbar = if (toolbar) mod_plot_scatter_toolbar_ui(ns("toolbar")),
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

#' plot_scatter toolbar shell — content rendered by server
#'
#' @noRd
mod_plot_scatter_toolbar_ui <- function(id) {
  shiny::uiOutput(id)
}

#' Shared scatterplot toolbar markup
#'
#' @noRd
scatter_toolbar_markup <- function(
  ns,
  numeric_vars,
  all_vars,
  selected = list()
) {
  bslib::toolbar(
    align = "right",
    bslib::toolbar_input_select(
      ns("x"),
      "X",
      show_label = TRUE,
      choices = numeric_vars,
      selected = selected$x
    ),
    bslib::toolbar_input_select(
      ns("y"),
      "Y",
      show_label = TRUE,
      choices = numeric_vars,
      selected = selected$y
    ),
    bslib::toolbar_input_select(
      ns("color_by"),
      "Color by",
      show_label = TRUE,
      choices = c("None" = "", all_vars),
      selected = selected$color_by %||% ""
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
scatter_advanced_modal <- function(ns, categorical_vars, all_vars, state) {
  shiny::modalDialog(
    title = "Scatterplot \u2014 advanced options",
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
    shiny::selectizeInput(
      ns("facet_by_modal"),
      "Facet by",
      choices = c("None" = "", categorical_vars),
      selected = state$facet_by %||% ""
    ),
    shiny::selectizeInput(
      ns("tooltip_vars_modal"),
      "Tooltip variables",
      choices = all_vars,
      selected = state$tooltip_vars %||% character(),
      multiple = TRUE
    ),
    bslib::input_switch(
      ns("smooth_modal"),
      "Add smooth line",
      value = isTRUE(state$smooth)
    )
  )
}

#' plot_scatter controls rendered by server with populated choices
#'
#' @noRd
mod_plot_scatter_controls_ui <- function(id) {
  ns <- NS(id)
  shiny::uiOutput(ns("controls"))
}

#' plot_scatter Server Functions
#'
#' @param defaults Optional list to seed the plot on load.
#'
#' @noRd
mod_plot_scatter_server <- function(id, r, defaults = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    logger::log_debug("[scatter/{id}] server initialised")

    df <- shiny::reactive({
      req(r$data)
      r$data
    })

    numeric_vars <- shiny::reactive(get_vars_numeric(df()))
    categorical_vars <- shiny::reactive(get_vars_categorical(df()))
    all_vars <- shiny::reactive(names(df()))

    plot_state <- shiny::reactiveVal(NULL)

    toolbar_selected <- function() {
      state <- plot_state()
      if (!is.null(state)) {
        return(list(
          x = state$x,
          y = state$y,
          color_by = state$color_by %||% ""
        ))
      }
      if (!is.null(defaults)) {
        return(list(
          x = defaults$x,
          y = defaults$y,
          color_by = defaults$color_by %||% ""
        ))
      }
      list(x = NULL, y = NULL, color_by = "")
    }

    resolve_advanced <- function() {
      prev <- plot_state()
      list(
        facet_by = prev$facet_by %||% "",
        tooltip_vars = prev$tooltip_vars %||% character(),
        smooth = isTRUE(prev$smooth)
      )
    }

    commit_toolbar_state <- function(
      facet_by = NULL,
      tooltip_vars = NULL,
      smooth = NULL
    ) {
      req(input$x, input$y)
      adv <- resolve_advanced()
      if (is.null(facet_by) && !is.null(input$facet_by)) {
        facet_by <- input$facet_by
      }
      if (is.null(facet_by)) {
        facet_by <- adv$facet_by
      }
      if (is.null(tooltip_vars) && !is.null(input$tooltip_vars)) {
        tooltip_vars <- input$tooltip_vars
      }
      if (is.null(tooltip_vars)) {
        tooltip_vars <- adv$tooltip_vars
      }
      if (is.null(smooth) && !is.null(input$smooth)) {
        smooth <- isTRUE(input$smooth)
      }
      if (is.null(smooth)) {
        smooth <- adv$smooth
      }
      list(
        x = input$x,
        y = input$y,
        color_by = input$color_by %||% "",
        facet_by = facet_by,
        tooltip_vars = tooltip_vars,
        smooth = smooth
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
        state <- plot_state() %||%
          c(
            list(x = NULL, y = NULL, color_by = ""),
            resolve_advanced()
          )
        shiny::showModal(scatter_advanced_modal(
          ns,
          categorical_vars(),
          all_vars(),
          state
        ))
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$advanced_apply,
      {
        req(input$x, input$y)
        shiny::removeModal()
        plot_state(commit_toolbar_state(
          facet_by = input$facet_by_modal %||% "",
          tooltip_vars = input$tooltip_vars_modal %||% character(),
          smooth = isTRUE(input$smooth_modal)
        ))
      },
      ignoreInit = TRUE
    )

    if (!is.null(defaults)) {
      defaults_seeded <- shiny::reactiveVal(FALSE)
      shiny::observe({
        req(!defaults_seeded())
        nums <- numeric_vars()
        x <- defaults$x
        y <- defaults$y
        req(!is.null(x), !is.null(y), x %in% nums, y %in% nums)
        plot_state(list(
          x = x,
          y = y,
          color_by = defaults$color_by %||% "",
          facet_by = defaults$facet_by %||% "",
          tooltip_vars = defaults$tooltip_vars %||% character(),
          smooth = isTRUE(defaults$smooth)
        ))
        defaults_seeded(TRUE)
      })
    }

    output$controls <- renderUI({
      logger::log_debug("[scatter/{id}] rendering controls with choices")
      shiny::tagList(
        shiny::selectizeInput(ns("x"), "X variable", choices = numeric_vars()),
        shiny::selectizeInput(ns("y"), "Y variable", choices = numeric_vars()),
        shiny::selectizeInput(
          ns("color_by"),
          "Color by",
          choices = c("None" = "", all_vars())
        ),
        shiny::selectizeInput(
          ns("facet_by"),
          "Facet by",
          choices = c("None" = "", categorical_vars())
        ),
        shiny::selectizeInput(
          ns("tooltip_vars"),
          "Tooltip variables",
          choices = all_vars(),
          multiple = TRUE
        ),
        shiny::checkboxInput(ns("smooth"), "Add smooth line", value = FALSE),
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
      scatter_toolbar_markup(
        ns,
        numeric_vars(),
        all_vars(),
        selected = toolbar_selected()
      )
    })

    output$plot <- bind_plot_builder_update(
      plotly::renderPlotly({
        state <- plot_state()
        req(state, state$x, state$y)
        logger::log_debug(
          "[scatter/{id}] rendering plot (x={state$x}, y={state$y})"
        )

        palette <- resolve_color_palette(r)
        plot_data <- recode_missing_groups(
          df(),
          c(state$color_by, state$facet_by)
        )
        use_color <- !is.null(state$color_by) && nzchar(state$color_by)
        hover_vars <- unique(c(
          state$x,
          state$y,
          state$tooltip_vars %||% character()
        ))
        hover_vars <- hover_vars[nzchar(hover_vars)]
        plot_data$.hover <- ggplot_hover_text(plot_data, hover_vars)

        p <- ggplot2::ggplot(
          plot_data,
          ggplot2::aes(
            x = .data[[state$x]],
            y = .data[[state$y]]
          )
        ) +
          ggplot2::theme_minimal()

        if (use_color) {
          p <- p +
            ggplot2::aes(color = .data[[state$color_by]]) +
            ggplot2::geom_point(
              ggplot2::aes(text = .hover),
              alpha = 0.75
            )
        } else {
          p <- p +
            ggplot2::geom_point(
              ggplot2::aes(text = .hover),
              alpha = 0.75,
              color = get_discrete_palette(1L, palette)[[1L]]
            )
        }
        if (isTRUE(state$smooth)) {
          p <- p + ggplot2::geom_smooth(se = FALSE)
        }
        if (!is.null(state$facet_by) && nzchar(state$facet_by)) {
          p <- p + ggplot2::facet_wrap(ggplot2::vars(.data[[state$facet_by]]))
        }
        if (use_color) {
          p <- add_ggplot_discrete_palette(
            p,
            palette = palette,
            n_color = palette_level_count(plot_data[[state$color_by]])
          )
        }

        plotly::ggplotly(p, tooltip = "text") |>
          normalize_plotly_legend_names() |>
          apply_plotly_theme(show_legend = use_color) |>
          use_plotly_container_size()
      }),
      input,
      defaults,
      plot_state
    )
  })
}

## To be copied in the UI
# mod_plot_scatter_ui("plot_scatter_1")

## To be copied in the server
# mod_plot_scatter_server("plot_scatter_1")
