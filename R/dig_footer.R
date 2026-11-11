#' Build the DIG app footer
#'
#' @param app_name Application display name.
#' @param contact Contact mailto URL. Default: `get_dig_setting("contact")`.
#' @param version Optional version string (e.g. from `packageVersion()`). Shown
#'   as a badge beside the app name.
#' @param app_logo Optional app logo web path (same as `dig_page(app_logo = )`).
#'   Used in [dig_navbar_brand()] in all modes. Footer left corner matches the
#'   reference skeleton in internal mode (Corporate + SI + app name); public mode
#'   uses `app_logo` instead of SI when set. A version badge is appended after
#'   the app name when a version is available.
#' @export
dig_app_footer <- function(
  app_name,
  contact = NULL,
  version = NULL,
  app_logo = NULL
) {
  contact <- contact %||% get_dig_setting("contact")
  disclaimer <- get_dig_setting("disclaimer")
  support_label <- get_dig_setting("support_label")

  left_items <- list()
  corp_logo <- dig_asset("Logo_Corp.svg")
  if (!is.null(corp_logo)) {
    left_items <- c(
      left_items,
      list(shiny::tags$img(src = corp_logo, height = "24px"))
    )
  }

  mode <- get_app_mode()
  secondary_logo <- if (identical(mode, "internal")) {
    dig_asset("si_logo.png")
  } else {
    app_logo
  }
  if (!is.null(secondary_logo)) {
    left_items <- c(
      left_items,
      list(shiny::tags$img(
        src = secondary_logo,
        height = "24px",
        class = "dig-footer-secondary-logo"
      ))
    )
  }

  title_items <- list(shiny::tags$span(app_name, class = "dig-footer-app-name"))
  version_badge <- dig_version_badge(version = resolve_dig_version(version))
  if (!is.null(version_badge)) {
    title_items <- c(title_items, list(version_badge))
  }
  left_items <- c(left_items, title_items)

  center <- if (!is.null(disclaimer)) {
    shiny::tags$div(class = "dig-footer-center", disclaimer)
  }

  right <- if (!is.null(contact) && !is.null(support_label)) {
    shiny::tags$div(
      class = "dig-footer-right",
      shiny::tags$span(
        "Support: ",
        shiny::tags$a(support_label, href = contact)
      )
    )
  }

  shiny::tags$footer(
    class = "dig-app-footer",
    shiny::tags$div(class = "dig-footer-left", !!!left_items),
    center,
    right
  )
}
