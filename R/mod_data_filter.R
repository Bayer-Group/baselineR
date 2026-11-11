#' Global data filter and settings navbar buttons
#'
#' @param id Module id.
#'
#' @return UI for navbar filter and settings buttons.
#'
#' @noRd
mod_data_filter_nav_ui <- function(id) {
  ns <- NS(id)
  nav_btn_style <- "font-size: 1.75rem; line-height: 1; padding: 0.25rem 0.5rem;"
  nav_btn_class <- "nav-link btn btn-link border-0 text-body"

  shinyjs::hidden(
    shiny::tags$div(
      id = ns("controls_wrap"),
      class = "d-inline-flex align-items-center",
      shiny::actionButton(
        ns("open_filter"),
        label = bsicons::bs_icon("funnel"),
        class = nav_btn_class,
        title = "Filter data",
        style = nav_btn_style
      ),
      shiny::actionButton(
        ns("open_settings"),
        label = bsicons::bs_icon("gear"),
        class = nav_btn_class,
        title = "Settings",
        style = nav_btn_style
      )
    )
  )
}

#' Global data filter and settings modals
#'
#' @param id Module id.
#'
#' @return Bootstrap modal UI (mount at app root, outside the navbar).
#'
#' @noRd
mod_data_filter_modal_ui <- function(id) {
  ns <- NS(id)
  shiny::tagList(
    shiny::tags$div(
      class = "modal fade",
      id = ns("filter_modal"),
      tabindex = "-1",
      `aria-labelledby` = ns("filter_modal_title"),
      `aria-hidden` = "true",
      shiny::tags$div(
        class = "modal-dialog modal-xl global-filter-modal",
        shiny::tags$div(
          class = "modal-content",
          shiny::tags$div(
            class = "modal-header",
            shiny::tags$h5(
              class = "modal-title",
              id = ns("filter_modal_title"),
              "Filter data"
            ),
            shiny::tags$button(
              type = "button",
              class = "btn-close",
              `data-bs-dismiss` = "modal",
              `aria-label` = "Close"
            )
          ),
          shiny::tags$div(
            class = "modal-body global-app-controls",
            shiny::tags$div(
              class = "global-filter-panel idea-filter-small",
              IDEAFilter::IDEAFilter_ui(ns("data_filter"))
            )
          ),
          shiny::tags$div(
            class = "modal-footer",
            shiny::tags$button(
              type = "button",
              class = "btn btn-secondary",
              `data-bs-dismiss` = "modal",
              "Close"
            )
          )
        )
      ),
      shiny::tags$style(glue::glue(
        "#{ns('data_filter')} {{ font-size: 0.875rem; }}"
      ))
    ),
    shiny::tags$div(
      class = "modal fade",
      id = ns("settings_modal"),
      tabindex = "-1",
      `aria-labelledby` = ns("settings_modal_title"),
      `aria-hidden` = "true",
      shiny::tags$div(
        class = "modal-dialog modal-lg global-settings-modal",
        shiny::tags$div(
          class = "modal-content",
          shiny::tags$div(
            class = "modal-header",
            shiny::tags$h5(
              class = "modal-title",
              id = ns("settings_modal_title"),
              "Settings"
            ),
            shiny::tags$button(
              type = "button",
              class = "btn-close",
              `data-bs-dismiss` = "modal",
              `aria-label` = "Close"
            )
          ),
          shiny::tags$div(
            class = "modal-body global-app-controls",
            shiny::selectInput(
              ns("color_palette"),
              "Color palette",
              choices = palette_choices(),
              selected = "default"
            )
          ),
          shiny::tags$div(
            class = "modal-footer",
            shiny::tags$button(
              type = "button",
              class = "btn btn-secondary",
              `data-bs-dismiss` = "modal",
              "Close"
            )
          )
        )
      )
    )
  )
}

#' Global data filter and app settings server
#'
#' @param id Module id.
#' @param r Shared reactive values. Expects `data_raw`, writes filtered `data`
#'   and `color_palette`.
#'
#' @noRd
mod_data_filter_server <- function(id, r) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    filter_modal_id <- ns("filter_modal")
    settings_modal_id <- ns("settings_modal")

    show_modal <- function(modal_id) {
      shinyjs::runjs(glue::glue(
        "bootstrap.Modal.getOrCreateInstance(",
        "document.getElementById('{modal_id}')",
        ").show();"
      ))
    }

    raw_data <- shiny::reactive({
      req(r$data_raw)
      r$data_raw
    })

    filtered_data <- IDEAFilter::IDEAFilter(
      "data_filter",
      data = raw_data,
      verbose = TRUE
    )

    shiny::observeEvent(
      input$color_palette,
      {
        r$color_palette <- input$color_palette
      },
      ignoreInit = FALSE
    )

    shiny::observeEvent(input$open_filter, {
      show_modal(filter_modal_id)
    })

    shiny::observeEvent(input$open_settings, {
      show_modal(settings_modal_id)
    })

    shiny::observe({
      req(r$data_raw)
      shinyjs::show("controls_wrap")
      r$data <- filtered_data()
    })

    shiny::observe({
      if (is.null(r$data_raw)) {
        shinyjs::hide("controls_wrap")
        r$data <- NULL
      }
    })
  })
}
