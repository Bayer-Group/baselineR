#' Get variable names by type
#'
#' @description A utils function
#'
#' @param data A data frame.
#' @param predicate A predicate function used inside "tidyselect::where()".
#'
#' @return A character vector of column names.
#'
#' @noRd
get_vars_where <- function(data, predicate) {
  if (!is.data.frame(data)) {
    rlang::abort("`data` must be a data frame.")
  }

  if (!rlang::is_function(predicate)) {
    rlang::abort("`predicate` must be a function.")
  }

  data |>
    dplyr::select(tidyselect::where(predicate)) |>
    names()
}

#' Get numeric variable names
#'
#' @param data A data frame.
#'
#' @return A character vector of numeric column names.
get_vars_numeric <- function(data) {
  if (!is.data.frame(data)) {
    rlang::abort("`data` must be a data frame.")
  }

  get_vars_where(data, is.numeric)
}

#' Get categorical variable names
#'
#' @param data A data frame.
#'
#' @return A character vector of categorical column names.
get_vars_categorical <- function(data) {
  if (!is.data.frame(data)) {
    rlang::abort("`data` must be a data frame.")
  }

  vars <- c(
    get_vars_where(data, is.factor),
    get_vars_where(data, is.character),
    get_vars_where(data, is.logical)
  )

  unique(vars)
}

#' Get date variable names
#'
#' @param data A data frame.
#'
#' @return A character vector of date column names.
get_vars_date <- function(data) {
  rlang::check_installed("lubridate")
  if (!is.data.frame(data)) {
    rlang::abort("`data` must be a data frame.")
  }

  get_vars_where(data, lubridate::is.Date)
}
