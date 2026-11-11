#' Resolve a static asset URL for the current app mode
#'
#' Assets are installed to `inst/app/www/assets/internal/` or
#' `inst/app/www/assets/public/`. Golem serves these automatically when
#' `golem_add_external_resources()` is called in `app_ui()`.
#'
#' Returns `NULL` when a file is missing (typical on public deployments where
#' the `internal/` folder was stripped), so UI code can omit Corporate branding.
#'
#' @param filename Asset file name (not a full path).
#' @return Web path (e.g. `"www/assets/internal/Logo_Corp.svg"`) or `NULL`.
#' @export
dig_asset <- function(filename) {
  mode <- get_app_mode()
  web_path <- file.path("www/assets", mode, filename)
  fs_path <- asset_path(mode, filename)

  if (file.exists(fs_path)) {
    return(web_path)
  }

  if (mode == "public") {
    return(NULL)
  }

  web_path
}

asset_path <- function(mode, filename) {
  dig_inst_path("app", "www", "assets", mode, filename)
}
