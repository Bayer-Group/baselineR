#' One step in the home getting-started list
#'
#' @noRd
baseline_home_step <- function(number, icon, title, ...) {
  shiny::tags$li(
    class = "baseline-home-step d-flex gap-3",
    shiny::tags$span(
      class = "baseline-home-step-num",
      number
    ),
    shiny::div(
      class = "baseline-home-step-body",
      shiny::div(
        class = "d-flex align-items-center gap-2 mb-1",
        icon,
        shiny::tags$strong(title)
      ),
      shiny::div(
        class = "text-body-secondary small",
        ...
      )
    )
  )
}

#' Home / landing UI
#'
#' @noRd
mod_home_ui <- function(id) {
  ns <- NS(id)

  nav_icon <- function(name) {
    bsicons::bs_icon(name, size = "1.1rem", class = "text-body-secondary")
  }

  shiny::div(
    class = "baseline-home-page",
    shiny::div(
      class = "baseline-home-inner text-center d-flex flex-column align-items-center",
      shiny::img(
        src = "www/baseliner_lightmode_col_001.svg",
        alt = "baselineR logo",
        style = paste0(
          "width: 220px; max-width: 50vw; height: auto; ",
          "object-fit: contain; margin-bottom: 1.25rem;"
        )
      ),
      shiny::h1(
        "baselineR",
        class = "mb-2",
        style = "font-size: clamp(1.8rem, 5vw, 2.6rem); font-weight: 700;"
      ),
      shiny::p(
        class = "text-body-secondary mb-4",
        style = "font-size: 1.1rem;",
        "Interactive baseline data explorer for clinical trial datasets."
      ),
      shiny::tags$ol(
        class = "baseline-home-steps list-unstyled text-start w-100 mb-0",
        baseline_home_step(
          "1",
          nav_icon("cloud-upload"),
          "Upload dataset",
          "Choose a file or load demo data below. Other tabs unlock once a dataset is loaded."
        ),
        baseline_home_step(
          "2",
          nav_icon("table"),
          "Data preview",
          "Review rows and columns, and confirm the dataset looks correct."
        ),
        baseline_home_step(
          "3",
          nav_icon("bar-chart-line"),
          "Explore",
          shiny::tags$span(
            "Open ",
            shiny::tags$strong("Overview"),
            " for a quick multi-variable dashboard, or ",
            shiny::tags$strong("Plot Builder"),
            " to add individual charts. Use ",
            nav_icon("funnel"),
            " to filter rows and ",
            nav_icon("gear"),
            " for color palette settings (navbar, after upload)."
          )
        )
      ),
      shiny::div(
        class = "baseline-home-upload mt-4 d-flex flex-column align-items-center",
        shiny::fileInput(
          inputId = ns("file"),
          label = "Upload dataset",
          width = "100%"
        ) |>
          bslib::tooltip(
            "Browse for CSV, Excel, SAS, or other supported files"
          ),
        shiny::actionButton(
          ns("demo_data"),
          "Load demo data",
          class = "btn-outline-primary align-self-center"
        ) |>
          bslib::tooltip("Load the CDISC pilot ADSL example dataset")
      )
    )
  )
}

#' Home server — primary data entry point for the app
#'
#' @param r Shared reactive values.
#'
#' @noRd
mod_home_server <- function(id, r) {
  moduleServer(id, function(input, output, session) {
    nav <- app_nav_ids()

    queue_data_preview_tab <- function() {
      r$nav_select_after_load <- nav$data
    }

    shiny::observeEvent(input$file, {
      shiny::req(input$file$datapath)
      file_name <- input$file$name %||% "uploaded_data"

      toast_info("Reading uploaded file...")
      logger::log_info("starting file: {file_name}")

      data <- read_uploaded_dataset(input$file$datapath, file_name)
      if (is.null(data)) {
        return(invisible(NULL))
      }
      if (!is.data.frame(data)) {
        toast_error("Invalid file format: reader did not return a data frame.")
        return(invisible(NULL))
      }

      queue_data_preview_tab()
      apply_app_dataset(r, data, file_name)
      logger::log_info(
        "Successfully uploaded file {file_name} with {nrow(data)} rows and {ncol(data)} columns."
      )
      toast_success("File uploaded successfully.")
    })

    shiny::observeEvent(input$demo_data, {
      queue_data_preview_tab()
      apply_app_dataset(r, demo_data, "ADSL (CDISC pilot)")
      logger::log_info(
        "Loaded demo dataset: ADSL ({nrow(demo_data)} rows x {ncol(demo_data)} columns)."
      )
      toast_success("Loaded demo dataset: ADSL (CDISC pilot)")
    })
  })
}
