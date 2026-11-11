#' Get App Version
#'
#' @description Retrieves the version number from the Description file.
#'   Thin wrapper around [dig_app_version()] for backward compatibility.
#'
#' @return Character string with the version number
#'
#' @export
get_app_version <- function() {
  dig_app_version()
}

#' Format Version for Display
#'
#' Creates a formatted version badge for UI display.
#' Thin wrapper around [dig_version_badge()] for backward compatibility.
#'
#' @return HTML span element with version info, or `NULL` if unknown.
#' @export
format_version_display <- function() {
  dig_version_badge()
}
