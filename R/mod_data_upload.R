#' data_upload UI Function
#'
#' @description Data preview tab (upload happens on Home).
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
mod_data_upload_ui <- function(id) {
  ns <- NS(id)
  bslib::page_sidebar(
    sidebar = bslib::sidebar(
      bslib::card(
        bslib::card_header("Dataset"),
        bslib::card_body(
          shiny::uiOutput(ns("dataset_meta"))
        )
      ),
      width = 350
    ),
    bslib::card(
      fill = TRUE,
      full_screen = TRUE,
      title = "Data Preview",
      bslib::card_body(
        shinydataviewer::data_viewer_ui(
          ns("viewer"),
          standalone = FALSE
        )
      )
    )
  )
}

#' data_upload Server Functions
#'
#' @noRd
mod_data_upload_server <- function(id, r) {
  moduleServer(id, function(input, output, session) {
    output$dataset_meta <- shiny::renderUI({
      if (is.null(r$data_raw)) {
        return(
          shiny::tags$p(
            class = "text-body-secondary mb-0",
            "No dataset loaded. Use ",
            shiny::tags$strong("Home"),
            " to upload a file or load demo data."
          )
        )
      }
      shiny::tagList(
        shiny::tags$p(
          class = "mb-1",
          shiny::tags$strong(r$data_name %||% "Dataset")
        ),
        shiny::tags$p(
          class = "text-body-secondary small mb-0",
          nrow(r$data_raw),
          " rows \u00d7 ",
          ncol(r$data_raw),
          " columns"
        )
      )
    })

    shinydataviewer::data_viewer_server(
      "viewer",
      data = shiny::reactive({
        req(r$data)
        r$data
      }),
      default_page_size = 25,
      page_size_options = c(10, 25, 50, 100)
    )
  })
}
