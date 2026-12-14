#' Build navbar brand content (logos + app title)
#'
#' @param app_name Application display name.
#' @param app_logo Optional app-specific logo path under `inst/app/www/`.
#' @export
dig_navbar_brand <- function(app_name, app_logo = NULL) {
  logos <- list()

  corp_logo <- dig_asset("Logo_Corp.png")
  if (!is.null(corp_logo)) {
    logos <- c(
      logos,
      list(shiny::tags$img(src = corp_logo, class = "dig-brand-logo"))
    )
  }

  if (!is.null(app_logo)) {
    logos <- c(
      logos,
      list(shiny::tags$img(src = app_logo, class = "dig-brand-logo"))
    )
  }

  shiny::tags$div(
    class = "dig-brand",
    logos,
    shiny::tags$span(app_name, class = "dig-brand-title")
  )
}

#' Build navbar right-side content (action icons + DIG logo)
#'
#' Action links use [bsicons::bs_icon()] and
#' `--dig-navbar-action-icon-size` (see [dig_page()]'s
#' `navbar_action_icon_size` and class `dig-navbar-app-action`).
#'
#' @param docs Documentation URL or `NULL` to omit.
#' @param contact Contact mailto URL or `NULL` to omit.
#' @param repo Repository URL or `NULL` to omit.
#' @export
dig_navbar_right <- function(docs = NULL, contact = NULL, repo = NULL) {
  shiny::tags$div(
    class = "dig-navbar-right",
    dig_navbar_actions(docs = docs, contact = contact, repo = repo),
    dig_navbar_logo()
  )
}

#' Build navbar action icon links
#'
#' @inheritParams dig_navbar_right
#' @export
dig_navbar_actions <- function(docs = NULL, contact = NULL, repo = NULL) {
  items <- list()

  if (!is.null(docs)) {
    items <- c(items, list(action_link("Documentation", "book", docs)))
  }
  if (!is.null(contact)) {
    items <- c(items, list(action_link("Contact", "envelope", contact)))
  }
  if (!is.null(repo)) {
    items <- c(items, list(action_link("Repository", "github", repo)))
  }

  shiny::tags$div(class = "dig-navbar-actions", items)
}

#' DIG logo for the right side of the navbar (internal mode only)
#' @export
dig_navbar_logo <- function() {
  logo <- dig_asset("dig_logo.png")
  if (is.null(logo)) {
    return(NULL)
  }

  shiny::tags$img(src = logo, class = "dig-navbar-right-logo")
}

action_link <- function(title, icon_name, href) {
  shiny::tags$a(
    class = "nav-link dig-navbar-action-link",
    title = title,
    href = href,
    bsicons::bs_icon(icon_name, title = title, a11y = "sem")
  )
}
