#' DIG-branded page wrapper for Shiny / golem apps
#'
#' Drop-in replacement for [bslib::page_navbar()] with DIG layout, theme,
#' logos, and footer defaults. Pass the same navbar content you would give
#' `page_navbar()` - `nav_panel()`, `nav_spacer()`, `nav_item()`, etc. -
#' as unnamed arguments after `app_name`.
#'
#' Contact, docs, and repo default from `inst/dig-config.yml` based on
#' `APP_MODE`. Pass arguments to override per app or per call.
#'
#' @section Golem integration:
#'
#' Call from `app_ui()` after `golem_add_external_resources()`. Pass
#' `nav_panel()`, `nav_spacer()`, and `nav_item()` as unnamed arguments after
#' `app_name`. See `dev/golem_app_ui_example.R` in the skeleton repo for a
#' full copy-paste example.
#'
#' DIG action icons (docs, contact, repo) and the DIG logo are appended
#' automatically after your navbar content. Set `include_dig_navbar = FALSE`
#' to omit them. Put `bslib::nav_spacer()` before any custom `nav_item()`
#' controls you want on the right - they will sit just left of the DIG icons.
#'
#' @param app_name Application display name.
#' @param app_logo Optional app-specific logo path under `inst/app/www/`.
#'   Navbar when set. Footer left: internal uses Corporate + SI + app name (reference
#'   layout); public uses `app_logo` + app name when set. Version badge follows
#'   the app name in the footer when available.
#' @param ... Navbar content: `nav_panel()`, `nav_spacer()`, `nav_item()`, etc.
#' @param id Navbar id (same as `page_navbar()`).
#' @param docs Documentation URL. Default: `get_dig_setting("docs")`.
#' @param contact Contact mailto URL. Default: `get_dig_setting("contact")`.
#' @param repo Repository URL. Default: `get_dig_setting("repo")`.
#' @param banner Include banner image styling in internal mode.
#' @param brand Path to `_brand.yml`. Default: `inst/app/www/_brand.yml`.
#' @param version Optional version string for the footer badge beside the app
#'   name. When `NULL` (default), [dig_app_version()] is used automatically.
#' @param include_dig_navbar Append DIG action icons and logo after `...`.
#' @export
dig_page <- function(
  app_name,
  app_logo = NULL,
  ...,
  id = "main_tabs",
  docs = NULL,
  contact = NULL,
  repo = NULL,
  banner = TRUE,
  brand = NULL,
  version = NULL,
  include_dig_navbar = TRUE
) {
  if (!is.character(app_name) || length(app_name) != 1L || !nzchar(app_name)) {
    rlang::abort(c(
      "`app_name` must be a single non-empty string.",
      "i" = "Pass `app_name = \"Your App\"` before your `nav_panel()` calls.",
      "x" = sprintf(
        "Got %s instead - the first `nav_panel()` may have been matched to `app_name`.",
        paste(class(app_name), collapse = "/")
      )
    ))
  }

  docs <- docs %||% get_dig_setting("docs")
  contact <- contact %||% get_dig_setting("contact")
  repo <- repo %||% get_dig_setting("repo")

  mode <- get_app_mode()
  use_banner <- isTRUE(banner) &&
    identical(mode, "internal") &&
    !is.null(dig_asset("app_banner.png"))

  page_classes <- if (use_banner) {
    c("dig-page", "dig-page-banner")
  } else {
    "dig-page"
  }

  nav_tail <- if (isTRUE(include_dig_navbar)) {
    list(
      bslib::nav_item(dig_navbar_right(
        docs = docs,
        contact = contact,
        repo = repo
      ))
    )
  } else {
    list()
  }

  page_args <- c(
    list(...),
    nav_tail,
    list(
      id = id,
      title = dig_navbar_brand(app_name, app_logo = app_logo),
      theme = dig_bs_theme(brand = brand),
      navbar_options = bslib::navbar_options(
        bg = "#10384F",
        theme = "dark",
        underline = FALSE
      ),
      footer = dig_app_footer(
        app_name = app_name,
        contact = contact,
        version = version,
        app_logo = app_logo
      ),
      header = shiny::tags$link(
        rel = "stylesheet",
        type = "text/css",
        href = "www/styles/skeleton.css"
      )
    )
  )

  page <- do.call(bslib::page_navbar, page_args)

  htmltools::tagQuery(page)$addClass(page_classes)$allTags()
}
