#' Sanitize a variable name for Shiny module ids
#'
#' @param var Variable name.
#'
#' @noRd
overview_safe_var_id <- function(var) {
  gsub("[^A-Za-z0-9]", "_", var)
}

#' Build an overview dashboard manifest (UI + lazy server wiring)
#'
#' @param data Filtered data frame.
#' @param vars Selected variable names.
#' @param group_by Optional grouping variable name, or `NULL`.
#' @param run Monotonic run id (unique child module ids per Generate click).
#'
#' @return A list describing sections, plot specs, and layout metadata.
#'
#' @noRd
build_overview_run <- function(data, vars, group_by, run) {
  if (!is.data.frame(data)) {
    rlang::abort("`data` must be a data frame.", arg = "data")
  }
  if (length(vars) < 1L) {
    rlang::abort("Select at least one variable.", arg = "vars")
  }
  if (!rlang::is_scalar_integerish(run) || run < 1L) {
    rlang::abort("`run` must be a positive integer.", arg = "run")
  }

  num_vars <- intersect(vars, get_vars_numeric(data))
  cat_vars <- intersect(vars, get_vars_categorical(data))
  date_vars <- intersect(vars, get_vars_date(data))
  has_mixed <- length(num_vars) >= 1L && length(cat_vars) >= 1L
  group_by <- group_by %||% ""

  dist_plots <- purrr::map(
    vars,
    function(v) {
      if (v %in% num_vars || v %in% date_vars) {
        list(
          type = "dist_profile",
          child_id = paste0("uv_dist_", run, "_", overview_safe_var_id(v)),
          defaults = list(
            var = v,
            color_by = group_by,
            show_points = FALSE
          ),
          server_args = list(compact = TRUE)
        )
      } else {
        list(
          type = "bar",
          child_id = paste0("uv_bar_", run, "_", overview_safe_var_id(v)),
          defaults = list(
            x = v,
            fill_by = group_by
          ),
          server_args = list()
        )
      }
    }
  )

  assoc_plots <- list()
  if (length(num_vars) >= 2L) {
    assoc_plots <- c(
      assoc_plots,
      list(
        list(
          type = "correlation",
          child_id = paste0("corr_", run),
          defaults = list(
            vars = num_vars,
            method = "spearman"
          ),
          server_args = list()
        )
      )
    )
  }
  if (length(cat_vars) >= 2L) {
    assoc_plots <- c(
      assoc_plots,
      list(
        list(
          type = "cat_assoc",
          child_id = paste0("cat_", run),
          defaults = list(vars = cat_vars),
          server_args = list()
        )
      )
    )
  }
  if (has_mixed) {
    assoc_plots <- c(
      assoc_plots,
      list(
        list(
          type = "mixed_assoc",
          child_id = paste0("mixed_", run),
          defaults = list(
            num_vars = num_vars,
            cat_vars = cat_vars
          ),
          server_args = list()
        )
      )
    )
  }

  splom_plots <- list()
  if (length(num_vars) >= 2L) {
    splom_plots <- list(
      list(
        type = "splom_trends",
        child_id = paste0("splom_", run),
        defaults = list(
          vars = num_vars,
          color_var = group_by
        ),
        server_args = list()
      )
    )
  }

  missing_plots <- list(
    list(
      type = "missing",
      child_id = paste0("miss_", run),
      defaults = list(vars = vars),
      server_args = list()
    )
  )

  sections <- list(
    distributions = list(
      id = "distributions",
      label = glue::glue("Distributions ({length(vars)})"),
      plots = dist_plots
    )
  )

  if (length(assoc_plots) > 0L) {
    sections$associations <- list(
      id = "associations",
      label = glue::glue("Associations ({length(assoc_plots)})"),
      plots = assoc_plots
    )
  }

  if (length(splom_plots) > 0L) {
    sections$splom <- list(
      id = "splom",
      label = "Scatterplot matrix",
      plots = splom_plots
    )
  }

  sections$missing <- list(
    id = "missing",
    label = "Missing data",
    plots = missing_plots
  )

  list(
    run = as.integer(run),
    vars = vars,
    group_by = if (nzchar(group_by)) group_by else NULL,
    num_vars = num_vars,
    cat_vars = cat_vars,
    date_vars = date_vars,
    sections = sections
  )
}

#' Ordered section ids present in a run manifest
#'
#' @param run Result of [build_overview_run()].
#'
#' @noRd
overview_section_ids <- function(run) {
  c("distributions", "associations", "splom", "missing") |>
    purrr::keep(\(id) !is.null(run$sections[[id]]))
}

#' Default (first) overview tab to open after Generate
#'
#' @param run Result of [build_overview_run()].
#'
#' @noRd
overview_default_section <- function(run) {
  ids <- overview_section_ids(run)
  if (length(ids) == 0L) {
    rlang::abort("Overview run has no sections.")
  }
  ids[[1L]]
}

#' Overview plot card layout class (grid column sizing only)
#'
#' @noRd
overview_plot_card_class <- function() {
  "align-self-start w-100"
}

#' Build plot UI for one overview plot spec
#'
#' `height` sets bslib card height; plotly fills the card body (see bslib cards article).
#'
#' @noRd
overview_plot_ui <- function(spec, ns, registry) {
  card_class <- overview_plot_card_class()
  entry <- registry[[spec$type]]
  child_ns <- ns(spec$child_id)

  switch(
    spec$type,
    dist_profile = entry$plot_ui(
      id = child_ns,
      toolbar = TRUE,
      title = spec$defaults$var,
      height = "350px",
      card_class = card_class
    ),
    bar = entry$plot_ui(
      id = child_ns,
      toolbar = TRUE,
      title = spec$defaults$x,
      height = "350px",
      card_class = card_class
    ),
    correlation = entry$plot_ui(
      id = child_ns,
      toolbar = TRUE,
      title = "Correlation matrix (Spearman)",
      height = "480px",
      card_class = card_class
    ),
    cat_assoc = entry$plot_ui(
      id = child_ns,
      toolbar = TRUE,
      title = "Categorical association (Cram\u00e9r's V)",
      height = "480px",
      card_class = card_class
    ),
    mixed_assoc = entry$plot_ui(
      id = child_ns,
      toolbar = TRUE,
      title = "Mixed association (Eta)",
      height = "480px",
      card_class = card_class
    ),
    splom_trends = entry$plot_ui(
      id = child_ns,
      toolbar = TRUE,
      title = "Scatterplot matrix",
      height = "600px",
      card_class = card_class
    ),
    missing = entry$plot_ui(
      id = child_ns,
      toolbar = TRUE,
      title = "Missing data",
      height = "400px",
      card_class = card_class
    ),
    rlang::abort("Unknown overview plot type: {spec$type}", arg = "spec")
  )
}

#' Section body UI (plot cards for one tab)
#'
#' @noRd
overview_section_body_ui <- function(section, ns, registry) {
  cards <- purrr::map(
    section$plots,
    overview_plot_ui,
    ns = ns,
    registry = registry
  )

  if (section$id == "distributions") {
    bslib::layout_columns(
      col_widths = 3,
      class = "g-3 align-items-start",
      !!!cards
    )
  } else if (section$id == "associations") {
    bslib::layout_columns(
      col_widths = switch(
        as.character(length(cards)),
        "1" = 12,
        "2" = 6,
        "3" = 4
      ),
      class = "g-3 align-items-start",
      !!!cards
    )
  } else {
    shiny::tagList(!!!cards)
  }
}

#' Tabbed overview dashboard UI
#'
#' @param run Result of [build_overview_run()].
#' @param ns Module namespace function.
#' @param registry Plot registry from [get_plot_registry()].
#'
#' @noRd
overview_dashboard_ui <- function(run, ns, registry) {
  section_ids <- overview_section_ids(run)
  panels <- purrr::map(section_ids, function(section_id) {
    section <- run$sections[[section_id]]
    bslib::nav_panel(
      title = section$label,
      value = section_id,
      overview_section_body_ui(section, ns, registry)
    )
  })

  do.call(
    bslib::navset_tab,
    c(
      list(
        id = ns("dashboard_tabs"),
        selected = overview_default_section(run)
      ),
      panels
    )
  )
}
