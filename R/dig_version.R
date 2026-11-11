#' Read the app version from DESCRIPTION
#'
#' Uses the golem package name when available, otherwise falls back to
#' `DESCRIPTION` in the working directory (development mode).
#'
#' @return Character version string, or `"Unknown Version"` when not found.
#' @export
dig_app_version <- function() {
  if (requireNamespace("golem", quietly = TRUE)) {
    pkg <- tryCatch(golem::get_golem_name(), error = function(e) NULL)
    if (!is.null(pkg) && nzchar(pkg)) {
      desc_file <- system.file("DESCRIPTION", package = pkg)
      if (file.exists(desc_file)) {
        return(as.character(read.dcf(desc_file)[1, "Version"]))
      }
    }
  }

  desc_file <- file.path(getwd(), "DESCRIPTION")
  if (file.exists(desc_file)) {
    return(as.character(read.dcf(desc_file)[1, "Version"]))
  }

  "Unknown Version"
}

#' Version badge for footer or navbar display
#'
#' @param version Version string. Defaults to [dig_app_version()].
#' @return A `shiny` tag (`span`) styled as a Bootstrap badge.
#' @export
dig_version_badge <- function(version = NULL) {
  version <- version %||% dig_app_version()
  if (!nzchar(as.character(version)) || identical(version, "Unknown Version")) {
    return(NULL)
  }

  version_label <- gsub("^v", "", as.character(version), ignore.case = TRUE)
  shiny::tags$span(
    paste0("v", version_label),
    class = "badge bg-secondary dig-footer-version"
  )
}

#' @keywords internal
resolve_dig_version <- function(version) {
  if (!is.null(version)) {
    return(version)
  }
  v <- dig_app_version()
  if (identical(v, "Unknown Version") || !nzchar(v)) {
    return(NULL)
  }
  v
}
