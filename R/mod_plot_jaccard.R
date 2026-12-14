#' Maximum features before the Jaccard plot warns in the UI
#'
#' @noRd
jaccard_max_features <- function() {
  200L
}

#' Label for a Jaccard control with an info-tooltip icon
#'
#' @noRd
jaccard_control_label <- function(label, help) {
  htmltools::tags$label(
    class = "form-label d-flex align-items-center gap-1 mb-1",
    label,
    bslib::tooltip(
      bsicons::bs_icon("info-circle", size = "0.9em", class = "text-muted"),
      help,
      placement = "right"
    )
  )
}

#' Label with tooltip for switch inputs
#'
#' @noRd
jaccard_switch_label <- function(label, help) {
  htmltools::span(
    class = "d-inline-flex align-items-center gap-1",
    label,
    bslib::tooltip(
      bsicons::bs_icon("info-circle", size = "0.9em", class = "text-muted"),
      help,
      placement = "right"
    )
  )
}

jaccard_help <- list(
  vars = paste(
    "Each variable expands into its observed levels.",
    "With multiple variables, every variable\u2013level combination is a",
    "separate feature in the matrix."
  ),
  id = paste(
    "Optional column that defines observational units (e.g. a subject ID).",
    "Repeated rows with the same ID are one unit; each level counts at most",
    "once per unit. Leave empty to treat every row as its own unit."
  ),
  min_n = paste(
    "Exclude levels that appear in fewer than this many observational units",
    "after applying the aggregation identifier."
  ),
  cluster = paste(
    "Reorder rows and columns using average-linkage hierarchical clustering",
    "on Jaccard distance (1 minus similarity)."
  ),
  dendro = paste(
    "When clustering is on and there are at least two features, show trees",
    "above the columns and to the right of the rows."
  )
)

#' Guess an aggregation identifier column when common ID names exist
#'
#' @noRd
guess_aggregation_id <- function(data) {
  candidates <- c("USUBJID", "SUBJID", "STUDYID")
  intersect(candidates, names(data))[[1L]]
}

#' plot_jaccard UI Function (plot output only)
#'
#' @noRd
mod_plot_jaccard_ui <- function(
  id,
  toolbar = TRUE,
  title = "Jaccard similarity matrix",
  height = NULL,
  full_screen = TRUE,
  card_class = NULL,
  card_style = NULL,
  plot_body_style = NULL,
  plot_body_class = NULL
) {
  ns <- NS(id)
  plot_module_card(
    title = title,
    toolbar = if (toolbar) mod_plot_jaccard_toolbar_ui(ns("toolbar")),
    plot_output = plotly::plotlyOutput(
      ns("plot"),
      width = "100%",
      height = "100%"
    ),
    full_screen = full_screen,
    card_class = card_class,
    card_style = card_style,
    plot_body_style = plot_body_style,
    plot_body_class = plot_body_class,
    card_height = height,
    card_id = plot_card_shiny_id(ns)
  )
}

#' @noRd
mod_plot_jaccard_toolbar_ui <- function(id) {
  shiny::uiOutput(id)
}

#' @noRd
jaccard_toolbar_markup <- function(ns) {
  bslib::toolbar(
    align = "right",
    bslib::toolbar_input_button(
      ns("advanced"),
      label = "Advanced",
      icon = bsicons::bs_icon("gear"),
      tooltip = "More options"
    ),
    bslib::toolbar_input_button(
      ns("update"),
      label = "Update",
      icon = bsicons::bs_icon("arrow-clockwise"),
      tooltip = "Update plot"
    )
  )
}

#' @noRd
jaccard_advanced_modal <- function(ns, cat_vars, id_choices, state) {
  shiny::modalDialog(
    title = "Jaccard similarity \u2014 advanced options",
    easyClose = TRUE,
    size = "m",
    footer = shiny::tagList(
      shiny::modalButton("Cancel"),
      shiny::actionButton(
        ns("advanced_apply"),
        "Apply",
        class = "btn-primary"
      )
    ),
    select_all_clear_links(ns, "vars_modal"),
    jaccard_control_label(
      "Categorical variables",
      jaccard_help$vars
    ),
    shiny::selectizeInput(
      ns("vars_modal"),
      label = NULL,
      choices = cat_vars,
      selected = state$vars,
      multiple = TRUE
    ),
    jaccard_control_label(
      "Aggregation identifier",
      jaccard_help$id
    ),
    shiny::selectizeInput(
      ns("id_modal"),
      label = NULL,
      choices = stats::setNames(
        c("", id_choices),
        c("None (each row is one unit)", id_choices)
      ),
      selected = state$id %||% "",
      multiple = FALSE
    ),
    jaccard_control_label(
      "Minimum feature frequency",
      jaccard_help$min_n
    ),
    shiny::numericInput(
      ns("min_n_modal"),
      label = NULL,
      value = state$min_n %||% 1L,
      min = 1,
      step = 1
    ),
    bslib::input_switch(
      ns("cluster_modal"),
      jaccard_switch_label("Hierarchical clustering", jaccard_help$cluster),
      value = isTRUE(state$cluster %||% TRUE)
    ),
    bslib::input_switch(
      ns("dendro_modal"),
      jaccard_switch_label("Show dendrograms", jaccard_help$dendro),
      value = isTRUE(state$show_dendro %||% TRUE)
    )
  )
}

#' @noRd
mod_plot_jaccard_controls_ui <- function(id) {
  ns <- NS(id)
  shiny::uiOutput(ns("controls"))
}

#' @param defaults Optional list with `vars`, `id`, `min_n`, `cluster`,
#'   `show_dendro`.
#'
#' @noRd
mod_plot_jaccard_server <- function(id, r, defaults = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    logger::log_debug("[jaccard/{id}] server initialised")

    df <- shiny::reactive({
      req(r$data)
      r$data
    })

    cat_vars <- shiny::reactive(get_vars_categorical(df()))
    id_choices <- shiny::reactive(names(df()))

    plot_state <- shiny::reactiveVal(NULL)

    id_select_choices <- shiny::reactive({
      stats::setNames(
        c("", id_choices()),
        c("None (each row is one unit)", id_choices())
      )
    })

    observe_select_all_clear(session, "vars_modal", cat_vars)

    normalise_id <- function(x) {
      if (is.null(x) || length(x) == 0L || !nzchar(x[[1L]])) {
        NULL
      } else {
        x[[1L]]
      }
    }

    observeEvent(
      input$update,
      {
        vars <- input$vars
        if (is.null(vars) || length(vars) < 1L) {
          vars <- plot_state()$vars
        }
        req(!is.null(vars), length(vars) >= 1L)
        plot_state(list(
          vars = vars,
          id = normalise_id(input$id),
          min_n = as.integer(input$min_n %||% plot_state()$min_n %||% 1L),
          cluster = isTRUE(input$cluster),
          show_dendro = isTRUE(input$dendro)
        ))
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$advanced,
      {
        cats <- cat_vars()
        state <- plot_state() %||%
          list(
            vars = defaults$vars %||% cats,
            id = defaults$id %||% guess_aggregation_id(df()),
            min_n = defaults$min_n %||% 1L,
            cluster = TRUE,
            show_dendro = TRUE
          )
        shiny::showModal(
          jaccard_advanced_modal(ns, cats, id_select_choices(), state)
        )
      },
      ignoreInit = TRUE
    )

    observeEvent(
      input$advanced_apply,
      {
        vars <- input$vars_modal
        shiny::validate(
          shiny::need(length(vars) >= 1L, "Please select at least 1 variable.")
        )
        shiny::removeModal()
        plot_state(list(
          vars = vars,
          id = normalise_id(input$id_modal),
          min_n = as.integer(input$min_n_modal %||% 1L),
          cluster = isTRUE(input$cluster_modal),
          show_dendro = isTRUE(input$dendro_modal)
        ))
      },
      ignoreInit = TRUE
    )

    if (!is.null(defaults)) {
      defaults_seeded <- shiny::reactiveVal(FALSE)
      shiny::observe({
        req(!defaults_seeded())
        cats <- cat_vars()
        vars <- defaults$vars %||% cats
        req(length(vars) >= 1L)
        plot_state(list(
          vars = vars,
          id = defaults$id %||% guess_aggregation_id(df()),
          min_n = as.integer(defaults$min_n %||% 1L),
          cluster = isTRUE(defaults$cluster %||% TRUE),
          show_dendro = isTRUE(defaults$show_dendro %||% TRUE)
        ))
        defaults_seeded(TRUE)
      })
    }

    output$controls <- renderUI({
      guessed <- guess_aggregation_id(df())
      shiny::tagList(
        select_all_clear_links(ns, "vars"),
        jaccard_control_label("Categorical variables", jaccard_help$vars),
        shiny::selectizeInput(
          ns("vars"),
          label = NULL,
          choices = cat_vars(),
          selected = cat_vars(),
          multiple = TRUE
        ),
        jaccard_control_label("Aggregation identifier", jaccard_help$id),
        shiny::selectizeInput(
          ns("id"),
          label = NULL,
          choices = id_select_choices(),
          selected = if (!is.null(defaults)) {
            defaults$id %||% guessed %||% ""
          } else {
            guessed %||% ""
          },
          multiple = FALSE
        ),
        jaccard_control_label(
          "Minimum feature frequency",
          jaccard_help$min_n
        ),
        shiny::numericInput(
          ns("min_n"),
          label = NULL,
          value = 1L,
          min = 1,
          step = 1
        ),
        bslib::input_switch(
          ns("cluster"),
          jaccard_switch_label("Hierarchical clustering", jaccard_help$cluster),
          value = TRUE
        ),
        bslib::input_switch(
          ns("dendro"),
          jaccard_switch_label("Show dendrograms", jaccard_help$dendro),
          value = TRUE
        ),
        bslib::input_task_button(
          ns("update"),
          "Update plot",
          class = "mt-2 w-100",
          label_busy = "Updating plot..."
        )
      )
    })

    observe_select_all_clear(session, "vars", cat_vars)

    output$toolbar <- renderUI({
      plot_state()
      jaccard_toolbar_markup(ns)
    })

    output$plot <- bind_plot_builder_update(
      plotly::renderPlotly({
        state <- plot_state()
        req(state, length(state$vars) >= 1L)
        logger::log_debug(
          "[jaccard/{id}] rendering plot (n_vars={length(state$vars)})"
        )

        preview <- categorical_incidence(
          df(),
          vars = state$vars,
          id = state$id,
          min_n = state$min_n
        )
        n_feat <- nrow(preview$features)
        shiny::validate(
          shiny::need(
            n_feat >= 1L,
            "No levels meet the minimum frequency for the current selection."
          )
        )
        if (n_feat > jaccard_max_features()) {
          shiny::validate(
            shiny::need(
              FALSE,
              paste0(
                "Too many features (",
                n_feat,
                "). Reduce variables, raise minimum frequency, or filter data."
              )
            )
          )
        }

        with_plot_progress(
          if (n_feat == 1L) {
            "Computing Jaccard similarity (1 feature)..."
          } else {
            glue::glue("Computing Jaccard similarity ({n_feat} features)...")
          },
          fct_plot_jaccard(
            df(),
            vars = state$vars,
            id = state$id,
            min_n = state$min_n,
            cluster = isTRUE(state$cluster),
            show_dendro = isTRUE(state$show_dendro),
            palette = resolve_color_palette(r)
          )
        ) |>
          use_plotly_container_size()
      }),
      input,
      defaults,
      plot_state
    )
  })
}
