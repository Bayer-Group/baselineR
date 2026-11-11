#' Reads datasets in various formats
#'
#' @description Imports data in various formats and coerces known ID columns to character. Uses 'rio' package.
#'
#' @param path Character Path to a tabular dataset.
#' @return A data.frame
#'
#' @noRd
read_data <- function(path) {
  if (!rlang::is_string(path) || rlang::is_na(path)) {
    logger::log_error("read_data() called with invalid `path`")
    rlang::abort("`path` must be a single non-missing string.")
  }

  logger::log_info("Starting file import: {path}")

  if (!file.exists(path)) {
    logger::log_error("File does not exist: {path}")
    rlang::abort(glue::glue("File does not exist: {path}"))
  }

  ext <- tolower(tools::file_ext(path))
  logger::log_info("Detected file extension: {ext}")

  supported <- c(
    "csv",
    "csv2",
    "txt",
    "tsv",
    "xlsx",
    "xls",
    "sas7bdat",
    "rds",
    "rda",
    "dta",
    "parquet",
    "feather"
  )

  if (!ext %in% supported) {
    logger::log_warn("Unsupported file format: .{ext}")
    rlang::abort(
      glue::glue(
        "Unsupported file format: .{ext}. Supported formats are: {glue::glue_collapse(supported, sep = ', ', last = ' and ' )}"
      )
    )
  }

  data <- tryCatch(
    rio::import(path, trust = TRUE),
    error = function(e) {
      logger::log_error("Import failed for {path}: {conditionMessage(e)}")
      rlang::abort(glue::glue(
        "Failed to import file: {conditionMessage(e)}",
        parent = e
      ))
    }
  )

  data <- as.data.frame(data, stringsAsFactors = FALSE)
  data <- coerce_ids_to_char(data)
  data <- normalize_blanks_to_na(data)

  logger::log_info(
    "Successfully imported file {path}: {nrow(data)} rows x {ncol(data)} columns"
  )

  data
}


#' Converts known ID variables to characters
#'
#' @description Certain file formats have no column type metadata. This function converts known ID variables to character.
#'
#' @param data data.frame A dataset to transform
#' @return A data.frame of the modified dataset.
#'
#' @noRd
#'
coerce_ids_to_char <- function(data) {
  stopifnot(is.data.frame(data))

  data |>
    dplyr::mutate(
      dplyr::across(
        .cols = tidyselect::matches(
          "^(STUDYID|USUBJID|SUBJID|SITEID)$",
          ignore.case = TRUE
        ),
        .fns = \(x) as.character(x)
      )
    )
}


#' Convert blank character values to missing
#'
#' @description Treats empty strings and whitespace-only strings as `NA` in
#'   character columns. Common in CDISC ADaM exports (e.g. death flags).
#'
#' @param data A data frame.
#' @return A data frame with normalized character columns.
#'
#' @noRd
normalize_blanks_to_na <- function(data) {
  stopifnot(is.data.frame(data))

  data |>
    dplyr::mutate(
      dplyr::across(
        .cols = tidyselect::where(is.character),
        .fns = \(x) {
          out <- trimws(x)
          out[out == ""] <- NA_character_
          out
        }
      )
    )
}
