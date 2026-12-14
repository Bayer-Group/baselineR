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
#' automatically after your navbar content (without an extra spacer). Set
#' `include_dig_navbar = FALSE` to omit them.
#'
#' Right alignment uses a single app-level `bslib::nav_spacer()` in `...`:
#' put it after your `nav_panel()` tabs and before any right-side
#' `nav_item()` controls. Custom items and the DIG block then move together
#' to the navbar's right edge. Apps with no custom right controls still
#' pass `bslib::nav_spacer()` once before `dig_page()` closes so DIG icons
#' align right without CSS pinning on `.dig-navbar-right`.
#'
#' DIG docs/contact/repo actions use [bsicons::bs_icon()]. For custom right
#' `nav_item()` controls after `nav_spacer()`, wrap one or more
#' [shiny::actionLink()] calls in `tags$div(class = "dig-navbar-app-actions")`
#' with `class = "nav-link dig-navbar-app-action"` (prefer **`actionLink`**
#' over `actionButton` + `btn btn-link` for alignment with DIG
#' `dig-navbar-action-link`). Use [bsicons::bs_icon()] at default `1em`; icon
#' size comes from `--dig-navbar-action-icon-size` (default `1.5rem`); horizontal
#' spacing from `--dig-navbar-action-gap` (default `0.35rem`) — tune in app CSS
#' on `.dig-page`, not per-control padding. Set **`navbar_action_icon_size`** on
#' `dig_page()` to scale DIG and app icons together.
#'
#' To hide app navbar icon groups until prerequisites are met (e.g. data loaded),
#' toggle a **body class** and hide `.dig-navbar-app-actions` in app CSS — avoid
#' `shinyjs::hidden()` on navbar `nav_item` inside modules (namespaced ids are
#' unreliable there).
#'
#' Global `nav.navbar .navbar-brand` padding and `height: auto` rules in
#' `app_ui.R` fight the DIG 60px bar; scope them away from `.dig-page` or rely on
#' skeleton overrides under `.dig-page nav.navbar .navbar-brand`.
#'
#' Page content theming uses [dig_bs_theme()] from `inst/app/www/_brand.yml`
#' by default. Pass `theme` with a [bslib::bs_theme()] object to keep an
#' app-specific palette (e.g. after migrating from `page_navbar(theme = ...)`).
#' Navbar colours stay on `navbar_options()` / skeleton CSS, not on `theme`.
#'
#' @section Fixed footer and scrollable content:
#'
#' [dig_app_footer()] is **fixed** at the bottom of the viewport; skeleton CSS
#' does not put it in the document flow. `skeleton.css` defines
#' `--dig-footer-reserve` on `body.dig-page`, `body:has(.dig-page)`, and
#' `.dig-page` (bslib puts `dig-page` on `<body>`). Body padding alone is
#' insufficient for **fill** layouts: scrolling happens inside `.main`,
#' `.sidebar`, and `.tab-content`, which get matching bottom reserve. Do **not**
#' duplicate generic footer padding in `app_ui.R`. Override
#' `--dig-footer-reserve` on `body.dig-page` or `.dig-page` (use `0` when the
#' DIG footer is disabled). Default matches footer block height (~`3rem`), not
#' an extra large margin. Reserve applies once per scrollport (e.g.
#' `.tab-content`, page sidebar column) — not on every fill wrapper.
#'
#' Supported layout patterns (same CSS for both):
#' \itemize{
#'   \item **Tabs with nested sidebars** — `nav_panel(..., page_sidebar(...))`
#'     inside `dig_page()` (content in `.tab-content` / nested
#'     `.bslib-page-sidebar`).
#'   \item **Page-level sidebar** — `dig_page(..., sidebar = sidebar(...), ...)`
#'     (`has-page-sidebar`, `.bslib-sidebar-layout` with scroll on `.main` and
#'     `.sidebar-content`).
#' }
#'
#' If content is still clipped, use devtools to find which element scrolls
#' (`overflow: auto`) and check for app CSS that removes padding or uses
#' full-viewport height without accounting for the footer.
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
#' @param theme Optional [bslib::bs_theme()] for page content. When `NULL`
#'   (default), [dig_bs_theme()] is used (`brand` applies only in that case).
#' @param version Optional version string for the footer badge beside the app
#'   name. When `NULL` (default), [dig_app_version()] is used automatically.
#' @param include_dig_navbar Append DIG action icons and logo after `...`.
#' @param navbar_action_icon_size Optional CSS length (e.g. `"1.75rem"`,
#'   `"24px"`). Sets `--dig-navbar-action-icon-size` on `.dig-page` for DIG
#'   action links and elements with class `dig-navbar-app-action`. `NULL` uses
#'   the skeleton CSS default (`1.5rem`).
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
  theme = NULL,
  version = NULL,
  include_dig_navbar = TRUE,
  navbar_action_icon_size = NULL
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

  icon_size <- if (!is.null(navbar_action_icon_size)) {
    dig_validate_navbar_action_icon_size(navbar_action_icon_size)
  } else {
    NULL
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
      theme = theme %||% dig_bs_theme(brand = brand),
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
      header = dig_page_header(icon_size)
    )
  )

  page <- do.call(bslib::page_navbar, page_args)

  htmltools::tagQuery(page)$addClass(page_classes)$allTags()
}

dig_validate_navbar_action_icon_size <- function(x) {
  if (!is.character(x) || length(x) != 1L || !nzchar(trimws(x))) {
    rlang::abort(c(
      "`navbar_action_icon_size` must be a single non-empty CSS length string.",
      "i" = 'Examples: "1rem", "1.75rem", "24px".'
    ))
  }
  x <- trimws(x)
  if (grepl("[;{}<>\n\r\\]", x)) {
    rlang::abort(c(
      "`navbar_action_icon_size` must be a single CSS length.",
      "x" = sprintf("Invalid value: %s", x)
    ))
  }
  if (!grepl("^[0-9.]+[a-zA-Z%]+$", x)) {
    rlang::abort(c(
      "`navbar_action_icon_size` must look like a CSS length (e.g. \"1.75rem\").",
      "x" = sprintf("Got: %s", x)
    ))
  }
  x
}

dig_page_header <- function(navbar_action_icon_size = NULL) {
  css <- shiny::tags$link(
    rel = "stylesheet",
    type = "text/css",
    href = "www/styles/skeleton.css"
  )
  if (is.null(navbar_action_icon_size)) {
    return(css)
  }
  htmltools::tagList(
    css,
    shiny::tags$style(htmltools::HTML(sprintf(
      ".dig-page { --dig-navbar-action-icon-size: %s; }",
      navbar_action_icon_size
    )))
  )
}
