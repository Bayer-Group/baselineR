#' Show a standardized toast notification
#'
#' @description Internal helper for displaying a \pkg{bslib} toast notification with
#' optional logging via \pkg{logger}. This function is intended to centralize toast
#' behavior across the app.
#'
#' @param message A message to display in the toast. Can be plain text or UI content accepted by [bslib::toast()].
#' @param type Toast type. One of `"info"`, `"success"`, `"warning"` or `"danger"`.
#' @param duration_s Number of seconds to display the toast.
#' @param session A Shiny session object. Defaults to the current reactive domain via [shiny::getDefaultReactiveDomain()].
#' @param log_level Logging leve. If `NULL`, a default level is inferred from `type`. One of `"info"`, `"success"`, `"warn"`, `"error"`, or `"none"`.
#'
#' @return Invisibly returns NULL
#'
#' @details
#' If `session` is `NULL`, the function returns silently without attempting to display a toast.
#' This makes it safe to call in contexts where no active Shiny session is available.
#'
#' Toast duration is specified in seconds and converted internally to the milliseconds expected by [bslib::toast()].
#'
#' @keywords internal
#' @noRd
baselineR_toast <- function(
  message,
  type = c("info", "success", "warning", "danger"),
  duration_s = 4,
  session = shiny::getDefaultReactiveDomain(),
  log_level = NULL
) {
  type <- rlang::arg_match(type)

  if (is.null(log_level)) {
    log_level <- switch(
      type,
      info = "info",
      success = "success",
      warning = "warn",
      danger = "error"
    )
  }
  message_chr <- paste(as.character(message), collapse = "")

  switch(
    log_level,
    info = logger::log_info("[toast/{type}] {message_chr}"),
    success = logger::log_success("[toast/{type}] {message_chr}"),
    warn = logger::log_warn("[toast/{type}] {message_chr}"),
    error = logger::log_error("[toast/{type}] {message_chr}"),
    none = NULL
  )

  if (is.null(session)) {
    return(invisible(NULL))
  }
  bslib::show_toast(
    bslib::toast(
      title = NULL,
      bslib::card_body(message),
      type = type,
      duration = duration_s * 1000
    ),
    session = session
  )
  invisible(NULL)
}

#' Toast notification helpers
#'
#' Convenience wrappers for displaying standardized toast notifications in a Shiny app
#'
#' @param message A message to display in the toast. Can be plain text or UI content accepted by [bslib::toast()].
#' @param duration_s Number of seconds to display the toast.
#' @param session A Shiny session object. Defaults to the current reactive domain via [shiny::getDefaultReactiveDomain()].
#'
#' @return Invisibly returns `NULL`.
#'
#' @name toast_helpers
NULL

#' @rdname toast_helpers
#' @export
toast_success <- function(
  message,
  duration_s = 4,
  session = shiny::getDefaultReactiveDomain()
) {
  baselineR_toast(
    message,
    type = "success",
    duration_s = duration_s,
    session = session
  )
}

#' @rdname toast_helpers
#' @export
toast_warning <- function(
  message,
  duration_s = 4,
  session = shiny::getDefaultReactiveDomain()
) {
  baselineR_toast(
    message,
    type = "warning",
    duration_s = duration_s,
    session = session
  )
}

#' @rdname toast_helpers
#' @export
toast_error <- function(
  message,
  duration_s = 6,
  session = shiny::getDefaultReactiveDomain()
) {
  baselineR_toast(
    message,
    type = "danger",
    duration_s = duration_s,
    session = session
  )
}

#' @rdname toast_helpers
#' @export
toast_info <- function(
  message,
  duration_s = 4,
  session = shiny::getDefaultReactiveDomain()
) {
  baselineR_toast(
    message,
    type = "info",
    duration_s = duration_s,
    session = session
  )
}
