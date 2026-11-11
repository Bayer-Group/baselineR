#' plot_table1 UI Function (table output only)
#'
#' @param id Internal parameters for {shiny}.
#'
#' @noRd
mod_plot_table1_ui <- function(id, toolbar = FALSE) {
  ns <- NS(id)
  bslib::card(
    full_screen = TRUE,
    bslib::card_header("Table 1"),
    bslib::card_body(
      shiny::htmlOutput(ns("table"))
    )
  )
}

#' plot_table1 controls rendered by server with populated choices
#'
#' @noRd
mod_plot_table1_controls_ui <- function(id) {
  ns <- NS(id)
  shiny::uiOutput(ns("controls"))
}

#' plot_table1 Server Functions
#'
#' @noRd
mod_plot_table1_server <- function(id, r) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    logger::log_debug("[table1/{id}] server initialised")

    df <- shiny::reactive({
      req(r$data)
      r$data
    })

    all_vars <- shiny::reactive(names(df()))
    categorical_vars <- shiny::reactive(get_vars_categorical(df()))

    output$controls <- renderUI({
      logger::log_debug("[table1/{id}] rendering controls with choices")
      shiny::tagList(
        select_all_clear_links(ns, "vars"),
        shiny::selectizeInput(
          ns("vars"),
          "Variables to summarise",
          choices = all_vars(),
          selected = all_vars(),
          multiple = TRUE
        ),
        shiny::selectizeInput(
          ns("by"),
          "Stratify by (optional)",
          choices = c("None" = "", categorical_vars())
        ),
        shiny::checkboxInput(
          ns("add_overall"),
          "Add overall column",
          value = TRUE
        ),
        shiny::checkboxInput(
          ns("add_difference"),
          "Show differences (when stratified)",
          value = FALSE
        ),
        shiny::tags$hr(),
        shiny::tags$strong("Continuous variable statistics"),
        shiny::checkboxGroupInput(
          ns("cont_stats"),
          label = NULL,
          choices = c(
            "N" = "N",
            "Mean (SD)" = "mean_sd",
            "Median [Q1, Q3]" = "median_iqr",
            "Range (min, max)" = "range",
            "N missing" = "n_miss"
          ),
          selected = c("N", "mean_sd", "median_iqr", "range", "n_miss")
        ),
        shiny::tags$hr(),
        shiny::tags$strong("Categorical variable statistics"),
        shiny::checkboxGroupInput(
          ns("cat_stats"),
          label = NULL,
          choices = c(
            "n (%)" = "n_pct",
            "N missing" = "n_miss"
          ),
          selected = "n_pct"
        ),
        bslib::input_task_button(
          ns("update"),
          "Update table",
          class = "mt-2 w-100",
          label_busy = "Updating table..."
        )
      )
    })

    observe_select_all_clear(session, "vars", all_vars)

    # Map checkbox values to gtsummary statistic strings
    cont_stat_map <- c(
      "N" = "{N_obs}",
      "mean_sd" = "{mean} ({sd})",
      "median_iqr" = "{median} [{p25}, {p75}]",
      "range" = "{min}, {max}",
      "n_miss" = "{N_miss} ({p_miss}%)"
    )

    cat_stat_map <- c(
      "n_pct" = "{n} ({p}%)",
      "n_miss" = "{N_miss} ({p_miss}%)"
    )

    output$table <- shiny::renderUI({
      req(input$vars)
      logger::log_debug(
        "[table1/{id}] rendering table (n_vars={length(input$vars)})"
      )

      data <- df() |>
        dplyr::select(dplyr::all_of(input$vars))

      use_by <- !is.null(input$by) && nzchar(input$by)

      # Build statistic argument for tbl_summary
      cont_selected <- input$cont_stats %||% character()
      cat_selected <- input$cat_stats %||% character()

      cont_fmt <- cont_stat_map[cont_selected[
        cont_selected %in% names(cont_stat_map)
      ]]
      cat_fmt <- cat_stat_map[cat_selected[
        cat_selected %in% names(cat_stat_map)
      ]]

      # gtsummary expects a character vector of stat strings joined by "\n"
      # for continuous2 (one row per statistic)
      cont_statistic <- if (length(cont_fmt) > 0L) {
        list(
          gtsummary::all_continuous() ~ unname(cont_fmt)
        )
      } else {
        list(gtsummary::all_continuous() ~ "{median} [{p25}, {p75}]")
      }

      cat_statistic <- if (length(cat_fmt) > 0L) {
        list(
          gtsummary::all_categorical() ~ paste(unname(cat_fmt), collapse = "\n")
        )
      } else {
        list(gtsummary::all_categorical() ~ "{n} ({p}%)")
      }

      statistic_arg <- c(cont_statistic, cat_statistic)

      if (use_by) {
        by_col <- input$by
        if (!by_col %in% names(data)) {
          data <- dplyr::bind_cols(
            data,
            df() |> dplyr::select(dplyr::all_of(by_col))
          )
        }
        tbl <- gtsummary::tbl_summary(
          data,
          by = dplyr::all_of(by_col),
          type = list(gtsummary::all_continuous() ~ "continuous2"),
          statistic = statistic_arg,
          missing = "ifany"
        )
        if (isTRUE(input$add_overall)) {
          tbl <- gtsummary::add_overall(tbl)
        }
        if (isTRUE(input$add_difference)) {
          n_levels <- length(unique(stats::na.omit(data[[by_col]])))
          if (n_levels == 2L) {
            tbl <- tbl |>
              gtsummary::add_difference() |>
              gtsummary::modify_column_hide("p.value")
          } else {
            toast_warning(
              "Differences require exactly 2 levels in the stratification variable; skipped."
            )
          }
        }
      } else {
        tbl <- gtsummary::tbl_summary(
          data,
          type = list(gtsummary::all_continuous() ~ "continuous2"),
          statistic = statistic_arg,
          missing = "ifany"
        )
      }

      html <- tbl |>
        gtsummary::as_gt() |>
        gt::as_raw_html()

      shiny::HTML(html)
    }) |>
      bindEvent(input$update)
  })
}

## To be copied in the UI
# mod_plot_table1_ui("plot_table1_1")

## To be copied in the server
# mod_plot_table1_server("plot_table1_1")
