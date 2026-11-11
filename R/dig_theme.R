#' Build a bslib theme from the project brand file
#'
#' Uses `inst/app/www/_brand.yml` (Corporate palette and typography). Keeping the
#' brand file under `inst/` avoids `R CMD check` notes about non-standard
#' files at the project root.
#'
#' @param brand Path to `_brand.yml`. Defaults to [dig_brand_path()].
#' @export
dig_bs_theme <- function(brand = NULL) {
  brand <- brand %||% dig_brand_path()
  if (!file.exists(brand)) {
    return(bslib::bs_theme(
      version = 5,
      "navbar-bg" = "#10384F"
    ))
  }
  brand <- normalizePath(brand, winslash = "/", mustWork = TRUE)
  bslib::bs_theme(
    version = 5,
    brand = brand,
    "navbar-bg" = "#10384F"
  )
}

#' Resolve path to the installed brand file
#' @keywords internal
dig_brand_path <- function() {
  dig_inst_path("app", "www", "_brand.yml")
}
