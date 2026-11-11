#' Start plot module servers for an overview section (once per run)
#'
#' @param run Overview manifest from [build_overview_run()].
#' @param section_id Section id (`distributions`, `associations`, etc.).
#' @param registry Plot registry from [get_plot_registry()].
#' @param r Shared reactive values.
#' @param initialized Character vector of section ids already started; updated
#'   in place via the reactive value accessor `initialized`.
#'
#' @noRd
ensure_overview_section_started <- function(
  run,
  section_id,
  registry,
  r,
  initialized
) {
  if (section_id %in% initialized()) {
    return(invisible(NULL))
  }

  section <- run$sections[[section_id]]
  if (is.null(section)) {
    rlang::abort(
      "Unknown or empty overview section: {section_id}",
      arg = "section_id"
    )
  }

  purrr::walk(section$plots, function(spec) {
    entry <- registry[[spec$type]]
    if (is.null(entry) || is.null(entry$server)) {
      rlang::abort("Registry has no server for plot type: {spec$type}")
    }
    args <- c(
      list(
        id = spec$child_id,
        r = r,
        defaults = spec$defaults
      ),
      spec$server_args %||% list()
    )
    do.call(entry$server, args)
  })

  initialized(c(initialized(), section_id))
  logger::log_info(
    "[overview] started section {section_id} (run={run$run}, n_plots={length(section$plots)})"
  )
  invisible(NULL)
}
