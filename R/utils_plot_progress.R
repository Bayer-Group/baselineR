#' Run a plot build with Shiny progress feedback
#'
#' @param message Primary progress message.
#' @param expr Expression to evaluate (the plot build).
#'
#' @return Value of `expr`.
#'
#' @noRd
with_plot_progress <- function(message, expr) {
  shiny::withProgress(
    message = message,
    min = 0,
    max = 1,
    value = 0,
    {
      on.exit(shiny::incProgress(1, detail = "Done"))
      force(expr)
    }
  )
}
