#' Bind plot render to Update in Plot Builder only
#'
#' Overview modules pass `defaults` and auto-render when plot state changes.
#' Plot Builder passes `defaults = NULL` and users click Update to render.
#'
#' Plot Builder commits state in `observeEvent(input$update)` and reads it in
#' the render. Binding only `input$update` can run the render before that
#' observer flushes, so the plot stays empty until another click. Also bind
#' `plot_state()` so the render runs again once state is committed.
#'
#' @param rendered A render expression object (e.g. from `renderPlotly()`).
#' @param input Module `input`.
#' @param defaults `defaults` argument from the plot module server.
#' @param plot_state Reactive value accessor for committed plot state.
#'
#' @noRd
bind_plot_builder_update <- function(rendered, input, defaults, plot_state) {
  if (is.null(defaults)) {
    shiny::bindEvent(rendered, input$update, plot_state())
  } else {
    rendered
  }
}
