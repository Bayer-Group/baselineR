#' Read a mode-specific DIG setting
#'
#' Settings come from `inst/dig-config.yml`, keyed by the current `APP_MODE`.
#' Environment variables override the YAML (useful for Posit Connect deployments):
#'
#' - `DIG_CONTACT`
#' - `DIG_DOCS`
#' - `DIG_REPO`
#' - `DIG_SUPPORT_LABEL`
#' - `DIG_DISCLAIMER`
#'
#' Set an env var to an empty string to force omission (e.g. hide contact on public).
#'
#' @param key Setting name (e.g. `"contact"`, `"docs"`, `"repo"`).
#' @param default Fallback when the setting is absent or empty.
#' @return Character value or `NULL`.
#' @export
get_dig_setting <- function(key, default = NULL) {
  env_key <- paste0("DIG_", toupper(key))

  if (env_key %in% names(Sys.getenv())) {
    env_val <- Sys.getenv(env_key)
    return(if (nzchar(env_val)) env_val else NULL)
  }

  config <- dig_config_for_mode()
  value <- config[[key]]

  if (is.null(value) || (is.character(value) && !nzchar(value))) {
    return(default)
  }

  value
}

dig_config_for_mode <- function() {
  mode <- get_app_mode()
  cache_key <- paste0("dig_config_", mode)

  if (exists(cache_key, envir = .dig_config_cache, inherits = FALSE)) {
    return(get(cache_key, envir = .dig_config_cache))
  }

  path <- dig_config_path()
  if (!file.exists(path)) {
    config <- list()
  } else if (!requireNamespace("yaml", quietly = TRUE)) {
    warning(
      "Package 'yaml' is required to read inst/dig-config.yml.",
      call. = FALSE
    )
    config <- list()
  } else {
    all_config <- yaml::read_yaml(path)
    config <- all_config[[mode]] %||% list()
  }

  assign(cache_key, config, envir = .dig_config_cache)
  config
}

dig_config_path <- function() {
  dig_inst_path("dig-config.yml")
}

.dig_config_cache <- new.env(parent = emptyenv())
