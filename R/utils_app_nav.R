#' Navbar tab values for progressive disclosure
#'
#' @noRd
app_nav_ids <- function() {
  list(
    home = "home",
    data = "data",
    overview = "overview",
    plot_builder = "plot_builder"
  )
}

#' Tabs that require an uploaded dataset (Home is always available)
#'
#' @noRd
app_nav_gated_targets <- function() {
  nav <- app_nav_ids()
  c(nav$data, nav$overview, nav$plot_builder)
}

#' Gate navbar tabs until `r$data_raw` is set
#'
#' Tabs stay visible; gated tabs are not clickable until data is loaded.
#' Uses a body CSS class plus [bslib::nav_select()] if the user reaches a
#' gated tab without data. Must run from the root app session.
#'
#' @param r Shared reactive values. Reads `r$data_raw`; optional
#'   `r$nav_select_after_load` selects a tab once after the first load.
#' @param input Shiny `input` from `app_server()`.
#' @param session Root Shiny session from `app_server()`.
#' @param nav_id Navbar id (default `main_tabs`).
#'
#' @noRd
observe_app_data_nav <- function(input, r, session, nav_id = "main_tabs") {
  nav <- app_nav_ids()
  gated <- app_nav_gated_targets()

  shiny::observe({
    if (is.null(r$data_raw)) {
      shinyjs::addClass(selector = "body", class = "baseline-nav-gated")
    } else {
      shinyjs::removeClass(selector = "body", class = "baseline-nav-gated")
    }
  })

  shiny::observeEvent(
    r$data_raw,
    {
      if (is.null(r$data_raw)) {
        return(invisible(NULL))
      }
      select <- shiny::isolate(r$nav_select_after_load %||% NULL)
      if (!is.null(select)) {
        r$nav_select_after_load <- NULL
        bslib::nav_select(nav_id, select, session = session)
      }
    },
    ignoreInit = TRUE,
    ignoreNULL = FALSE
  )

  shiny::observeEvent(
    input[[nav_id]],
    {
      if (!is.null(r$data_raw)) {
        return(invisible(NULL))
      }
      selected <- input[[nav_id]]
      if (!is.null(selected) && selected %in% gated) {
        bslib::nav_select(nav_id, nav$home, session = session)
      }
    },
    ignoreInit = TRUE
  )
}
