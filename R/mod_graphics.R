#' graphics UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
mod_graphics_ui <- function(id) {
  ns <- NS(id)
  bslib::page_sidebar(
    sidebar = bslib::sidebar(
      title = "Graphics",
      shiny::actionButton(ns("add_plot"), "Add plot", class = "btn-primary"),
      # Static accordion shell — panels are inserted incrementally via
      # bslib::accordion_panel_insert / removed via accordion_panel_remove
      bslib::accordion(id = ns("controls_acc"), open = TRUE)
    ),
    # Static plot list container — cards are inserted incrementally via insertUI
    shiny::div(
      id = ns("plots_container"),
      bslib::card(
        bslib::card_body(shiny::p(
          "No plots yet. Click Add plot to create one."
        ))
      )
    )
  )
}

#' graphics Server Functions
#'
#' @noRd
mod_graphics_server <- function(id, r) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    plot_ids <- reactiveVal(character())
    plot_counter <- reactiveVal(0L)

    observeEvent(input$add_plot, {
      n <- plot_counter() + 1L
      plot_counter(n)
      new_id <- glue::glue("plot_{n}")
      logger::log_info("[graphics] adding plot: {new_id}")

      # Remove the empty-state placeholder on first plot
      if (length(plot_ids()) == 0) {
        logger::log_debug("[graphics] removing empty-state placeholder")
        shiny::removeUI(selector = glue::glue("#{ns('plots_container')} .card"))
      }

      card_wrapper_id <- glue::glue("card_{new_id}")

      # Use bslib's first-class dynamic-update helpers for the controls
      # accordion. Inserting an accordion_panel via shiny::insertUI does
      # not properly slot it into the bslib-managed accordion DOM, so a
      # later removeUI on a wrapper div leaves the controls behind.
      logger::log_debug(
        "[graphics] inserting controls panel: value={new_id}"
      )
      # IMPORTANT: do NOT put interactive content (buttons, selects, etc.)
      # inside `title =`. bslib renders the title inside a real <button
      # class="accordion-button">, and the HTML5 parser will auto-lift any
      # interactive descendants out of that <button>, reparenting them as
      # siblings of the accordion-item. The result: when the panel is
      # later removed via accordion_panel_remove(), those orphaned inputs
      # remain in the DOM. Keep `title =` as plain phrasing content and
      # put the remove button at the top of the panel body instead.
      bslib::accordion_panel_insert(
        id = "controls_acc",
        panel = bslib::accordion_panel(
          title = glue::glue("Plot {n}"),
          value = new_id,
          shiny::div(
            class = "d-flex justify-content-end mb-2",
            shiny::actionButton(
              ns(glue::glue("{new_id}_remove")),
              label = "Remove plot",
              icon = shiny::icon("trash"),
              class = "btn-sm btn-outline-danger"
            )
          ),
          mod_plot_builder_controls_ui(ns(new_id))
        )
      )

      logger::log_debug(
        "[graphics] inserting plot card: #{ns(card_wrapper_id)}"
      )
      shiny::insertUI(
        selector = glue::glue("#{ns('plots_container')}"),
        where = "beforeEnd",
        ui = shiny::div(
          id = ns(card_wrapper_id),
          mod_plot_builder_plot_ui(ns(new_id))
        ),
        immediate = TRUE
      )

      plot_ids(c(plot_ids(), new_id))
      logger::log_debug(
        "[graphics] starting plot_builder server for {new_id}"
      )
      mod_plot_builder_server(id = new_id, r = r)
      logger::log_success(
        "[graphics] plot added: {new_id} (active plots: {length(plot_ids())})"
      )
      toast_success(glue::glue("Plot {n} added."))

      local({
        pid <- new_id
        card_dom_id <- ns(card_wrapper_id)
        remove_btn <- glue::glue("{new_id}_remove")

        observeEvent(
          input[[remove_btn]],
          {
            logger::log_info("[graphics] remove requested: {pid}")
            # Controls panel is owned by the bslib accordion, so use the
            # bslib helper to remove it (matches accordion_panel_insert on
            # the add side). Plot card lives in a plain div, so removeUI
            # on its wrapper id is correct.
            logger::log_debug(
              "[graphics] removing controls panel: value={pid}"
            )
            bslib::accordion_panel_remove(
              id = "controls_acc",
              target = pid
            )
            logger::log_debug(
              "[graphics] removing plot card: #{card_dom_id}"
            )
            shiny::removeUI(
              selector = paste0("#", card_dom_id),
              multiple = FALSE,
              immediate = TRUE
            )
            plot_ids(setdiff(plot_ids(), pid))
            logger::log_success(
              "[graphics] plot removed: {pid} (active plots: {length(plot_ids())})"
            )
            if (length(plot_ids()) == 0) {
              logger::log_debug(
                "[graphics] re-inserting empty-state placeholder"
              )
              shiny::insertUI(
                selector = glue::glue("#{ns('plots_container')}"),
                where = "beforeEnd",
                ui = bslib::card(
                  bslib::card_body(shiny::p(
                    "No plots yet. Click Add plot to create one."
                  ))
                )
              )
            }
            toast_info("Plot removed.")
          },
          ignoreInit = TRUE,
          once = TRUE
        )
      })
    })
  })
}

## To be copied in the UI
# mod_graphics_ui("mod_graphics")

## To be copied in the server
# mod_graphics_server("mod_graphics")
