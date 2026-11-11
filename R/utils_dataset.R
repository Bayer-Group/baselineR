#' Write uploaded or demo data into shared app state
#'
#' @param r Shared `reactiveValues` (expects `data_raw`, `data`, `data_name`).
#' @param data Data frame.
#' @param data_name Display name for the dataset.
#'
#' @noRd
apply_app_dataset <- function(r, data, data_name) {
  if (!is.data.frame(data)) {
    rlang::abort("`data` must be a data frame.", arg = "data")
  }
  if (
    !is.character(data_name) || length(data_name) != 1L || !nzchar(data_name)
  ) {
    rlang::abort(
      "`data_name` must be a single non-empty string.",
      arg = "data_name"
    )
  }
  r$data_raw <- as.data.frame(data, stringsAsFactors = FALSE)
  r$data <- r$data_raw
  r$data_name <- data_name
  invisible(NULL)
}

#' Read an uploaded file path into a data frame (or NULL on failure)
#'
#' @param file_path Path from [shiny::fileInput()].
#' @param file_name Original file name (for messages).
#'
#' @noRd
read_uploaded_dataset <- function(file_path, file_name = "uploaded_data") {
  tryCatch(
    read_data(file_path),
    error = function(e) {
      logger::log_error(
        "Failed to read uploaded file {file_name}: {conditionMessage(e)}"
      )
      toast_error(glue::glue("Error reading file: {conditionMessage(e)}"))
      NULL
    }
  )
}
