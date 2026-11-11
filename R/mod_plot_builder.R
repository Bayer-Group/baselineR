#' plot_builder Controls UI Function
#'
#' @description Renders the plot-type selector + dynamic controls for one plot.
#'
#' @param id Internal parameters for {shiny}.
#'
#' @noRd
mod_plot_builder_controls_ui <- function(id) {
  ns <- NS(id)
  registry <- get_plot_registry()
  # Build a data frame of choices so selectize can render descriptions.
  # Each list element has value (registry key), label, and description.
  choices_df <- purrr::map(
    names(registry),
    function(key) {
      list(
        value = key,
        label = registry[[key]]$label,
        description = registry[[key]]$description %||% ""
      )
    }
  )
  shiny::tagList(
    shiny::selectizeInput(
      ns("plot_type"),
      "Plot type",
      choices = NULL,
      options = list(
        options = choices_df,
        valueField = "value",
        labelField = "label",
        searchField = c("label", "description"),
        render = I(
          "{
          option: function(item, escape) {
            return '<div title=\"' + escape(item.description || '') + '\">' +
              escape(item.label) +
              '</div>';
          },
          item: function(item, escape) {
            return '<div>' + escape(item.label) + '</div>';
          }
        }"
        )
      )
    ),
    shiny::uiOutput(ns("controls_ui"))
  )
}

#' plot_builder Plot UI Function
#'
#' @description Renders the plot output area for one plot.
#'
#' @param id Internal parameters for {shiny}.
#'
#' @noRd
mod_plot_builder_plot_ui <- function(id) {
  ns <- NS(id)
  shiny::uiOutput(ns("plot_ui"))
}

#' plot_builder Server Functions
#'
#' @noRd
mod_plot_builder_server <- function(id, r) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    logger::log_info("[plot_builder/{id}] server initialised")

    registry <- get_plot_registry()

    active_type <- shiny::reactive({
      req(input$plot_type)
      logger::log_debug("[plot_builder/{id}] active_type -> {input$plot_type}")
      input$plot_type
    })

    # Lazy-init: each plot type's module server is started the first time
    # that type is selected, then cached. Avoids spinning up reactive work
    # for plot types the user never picks. Child ids are prefixed with the
    # plot instance id to keep them unique across multiple plot instances
    # (e.g. "plot_1-scatter", "plot_2-scatter").
    server_cache <- new.env(parent = emptyenv())
    server_cache$initialised <- character()
    ensure_server_started <- function(key) {
      if (key %in% server_cache$initialised) {
        return(invisible())
      }
      child_id <- glue::glue("{id}-{key}")
      logger::log_debug(
        "[plot_builder/{id}] initialising child server: {child_id}"
      )
      registry[[key]]$server(id = child_id, r = r)
      server_cache$initialised <- c(server_cache$initialised, key)
    }

    output$controls_ui <- renderUI({
      key <- active_type()
      ensure_server_started(key)
      child_id <- glue::glue("{id}-{key}")
      logger::log_debug("[plot_builder/{id}] rendering controls_ui for {key}")
      registry[[key]]$controls_ui(ns(child_id))
    })

    output$plot_ui <- renderUI({
      key <- active_type()
      ensure_server_started(key)
      child_id <- glue::glue("{id}-{key}")
      logger::log_debug("[plot_builder/{id}] rendering plot_ui for {key}")
      bslib::as_fill_carrier(
        registry[[key]]$plot_ui(ns(child_id), toolbar = FALSE)
      )
    })
  })
}

## To be copied in the UI
# mod_plot_builder_controls_ui("plot_builder_1")
# mod_plot_builder_plot_ui("plot_builder_1")

## To be copied in the server
# mod_plot_builder_server("plot_builder_1")
