#' The application server-side
#'
#' @param input,output,session Internal parameters for {shiny}.
#'     DO NOT REMOVE.
#' @import shiny
#' @noRd
app_server <- function(input, output, session) {
  # Increase allowed file size to 10GB
  base::options(shiny.maxRequestSize = 10 * 1024^3) # 10GB

  if (!isTRUE(getOption("golem.app.prod"))) {
    logger::log_threshold(logger::DEBUG)
  }

  r <- reactiveValues(
    data = NULL,
    data_raw = NULL,
    data_name = NULL,
    color_palette = "default",
    nav_select_after_load = NULL
  )

  observe_app_data_nav(input, r, session)

  mod_data_filter_server(id = "mod_data_filter", r)
  mod_home_server(id = "mod_home", r)
  mod_data_upload_server(id = "mod_data_upload", r)
  mod_overview_server(id = "mod_overview", r)
  mod_graphics_server(id = "mod_graphics", r)
}
