#' Resolve app mode (internal vs public)
#'
#' Mode is controlled by the `APP_MODE` environment variable. Set this on
#' Posit Connect (or in `.Renviron` for local dev):
#'
#' - Internal deployment: `APP_MODE=internal`
#' - Public deployment:  `APP_MODE=public`
#'
#' When unset or empty, defaults to `"public"`. Set `APP_MODE=internal` for
#' full Corporate branding (e.g. internal Connect deployments).
#'
#' @return `"internal"` or `"public"`.
#' @export
get_app_mode <- function() {
  mode <- tolower(Sys.getenv("APP_MODE", unset = ""))
  if (nzchar(mode)) {
    return(match.arg(mode, c("internal", "public")))
  }
  "public"
}

#' Resolve the golem package name when available
#' @keywords internal
dig_pkg_name <- function() {
  if (!requireNamespace("golem", quietly = TRUE)) {
    return(NULL)
  }
  tryCatch(golem::get_golem_name(), error = function(e) NULL)
}

#' Resolve a path under `inst/` for golem apps or vendored/demo layouts
#'
#' Uses `system.file()` with [golem::get_golem_name()] inside golem apps.
#' When that fails (for example during `R CMD check` with working directory
#' `tests/testthat/`), walks up from the working directory to find `inst/...`.
#'
#' @param ... Path segments relative to `inst/`.
#' @keywords internal
dig_inst_path <- function(...) {
  rel <- do.call(file.path, list(...))
  fallback <- file.path("inst", rel)

  pkg <- dig_pkg_name()
  if (!is.null(pkg) && nzchar(pkg)) {
    path <- system.file(rel, package = pkg)
    if (nzchar(path)) {
      return(path)
    }
  }

  dir <- getwd()
  for (i in seq_len(20)) {
    candidate <- file.path(dir, fallback)
    if (file.exists(candidate)) {
      return(normalizePath(candidate, winslash = "/", mustWork = TRUE))
    }
    parent <- dirname(dir)
    if (identical(parent, dir)) {
      break
    }
    dir <- parent
  }

  fallback
}
