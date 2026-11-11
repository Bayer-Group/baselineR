#' Render "Select all" / "Clear" links for a multi-select selectizeInput
#'
#' @description Returns a small UI fragment with two action links, intended to
#' sit just above a multi-select `selectizeInput`. The server-side counterpart
#' [observe_select_all_clear()] wires them up to update the target input.
#'
#' @param ns The module's namespace function (e.g. `session$ns`).
#' @param target_id The (un-namespaced) id of the selectizeInput to control.
#'
#' @noRd
select_all_clear_links <- function(ns, target_id) {
  shiny::div(
    class = "d-flex gap-2 small mb-1",
    shiny::actionLink(
      ns(paste0(target_id, "_select_all")),
      "Select all"
    ),
    shiny::span("|", class = "text-muted"),
    shiny::actionLink(
      ns(paste0(target_id, "_clear")),
      "Clear"
    )
  )
}

#' Wire up "Select all" / "Clear" links to a selectizeInput
#'
#' @description Sets up the two `observeEvent`s that drive the links rendered
#' by [select_all_clear_links()]. The `choices_reactive` argument should be a
#' reactive expression that returns the full vector of available choices.
#'
#' @param session The current Shiny session.
#' @param target_id The (un-namespaced) id of the selectizeInput to control.
#' @param choices_reactive A reactive expression returning the full character
#'   vector of available choices.
#'
#' @noRd
observe_select_all_clear <- function(session, target_id, choices_reactive) {
  input <- session$input

  shiny::observeEvent(input[[paste0(target_id, "_select_all")]], {
    shiny::updateSelectizeInput(
      session,
      target_id,
      selected = choices_reactive()
    )
  })

  shiny::observeEvent(input[[paste0(target_id, "_clear")]], {
    shiny::updateSelectizeInput(
      session,
      target_id,
      selected = character()
    )
  })
}
