#' overview UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
mod_overview_ui <- function(id) {
  ns <- NS(id)
  bslib::page_sidebar(
    sidebar = bslib::sidebar(
      title = "Overview",
      width = 300,
      select_all_clear_links(ns, "vars"),
      shiny::selectizeInput(
        ns("vars"),
        "Variables",
        choices = NULL,
        multiple = TRUE,
        options = list(placeholder = "Select variables...")
      ),
      shiny::selectizeInput(
        ns("group_by"),
        "Group by (optional)",
        choices = NULL,
        options = list(placeholder = "None")
      ),
      bslib::input_task_button(
        ns("generate"),
        "Generate dashboard",
        class = "w-100 mt-2",
        icon = shiny::icon("chart-bar"),
        label_busy = "Building dashboard..."
      )
    ),
    shiny::uiOutput(ns("dashboard"))
  )
}

#' overview Server Functions
#'
#' @noRd
mod_overview_server <- function(id, r) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    logger::log_debug("[overview] server initialised")

    df <- shiny::reactive({
      req(r$data)
      r$data
    })

    all_vars <- shiny::reactive({
      names(df())
    })

    observe_select_all_clear(session, "vars", all_vars)

    # Populate variable pickers once data is available
    shiny::observe({
      d <- df()
      cat_vars <- get_vars_categorical(d)

      shiny::updateSelectizeInput(
        session,
        "vars",
        choices = all_vars(),
        selected = character(0),
        server = TRUE
      )
      shiny::updateSelectizeInput(
        session,
        "group_by",
        choices = c("None" = "", cat_vars),
        selected = "",
        server = TRUE
      )
    })

    render_counter <- shiny::reactiveVal(0L)
    overview_run <- shiny::reactiveVal(NULL)
    initialized_sections <- shiny::reactiveVal(character())

    start_overview_section <- function(section_id) {
      run <- overview_run()
      req(run, section_id)
      ensure_overview_section_started(
        run,
        section_id,
        get_plot_registry(),
        r,
        initialized_sections
      )
    }

    shiny::observeEvent(
      input$dashboard_tabs,
      {
        start_overview_section(input$dashboard_tabs)
      },
      ignoreInit = TRUE
    )

    output$dashboard <- shiny::renderUI({
      run <- overview_run()
      if (is.null(run)) {
        return(
          bslib::card(
            fill = FALSE,
            bslib::card_body(
              shiny::p(
                shiny::icon("arrow-left"),
                "Select variables and click \u2018Generate dashboard\u2019 to begin."
              )
            )
          )
        )
      }
      shiny::div(
        class = "overview-dashboard",
        overview_dashboard_ui(run, ns, get_plot_registry())
      )
    })

    shiny::observeEvent(input$generate, {
      req(length(input$vars) > 0)

      d <- df()
      vars <- input$vars
      group_by <- if (!is.null(input$group_by) && nzchar(input$group_by)) {
        input$group_by
      } else {
        NULL
      }

      n <- render_counter() + 1L
      render_counter(n)

      run <- build_overview_run(d, vars, group_by, n)
      overview_run(run)
      initialized_sections(character())

      logger::log_info(
        "[overview] generating dashboard (n_vars={length(vars)}, group_by={group_by %||% 'none'}, run={n})"
      )

      start_overview_section(overview_default_section(run))

      logger::log_success(
        "[overview] dashboard shell rendered (run={n}, lazy sections)"
      )
    })
  })
}

## To be copied in the UI
# mod_overview_ui("mod_overview")

## To be copied in the server
# mod_overview_server("mod_overview", r)
