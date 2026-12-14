#' The application User-Interface
#'
#' @param request Internal parameter for `{shiny}`.
#'     DO NOT REMOVE.
#' @import shiny
#' @noRd
app_ui <- function(request) {
  tagList(
    # Leave this function for adding external resources
    golem_add_external_resources(),
    shinyjs::useShinyjs(),
    dig_page(
      app_name = "baselineR",
      # app_logo = "www/baseliner_lightmode_col_001.svg",
      app_logo = "www/baseliner_darkmode_col_001.svg",
      id = "main_tabs",
      selected = "home",
      bslib::nav_panel(
        "Home",
        mod_home_ui("mod_home"),
        value = "home"
      ),
      bslib::nav_panel(
        "Data preview",
        mod_data_upload_ui("mod_data_upload"),
        value = "data"
      ),
      bslib::nav_panel(
        "Overview",
        mod_overview_ui("mod_overview"),
        value = "overview"
      ),
      bslib::nav_panel(
        "Plot Builder",
        mod_graphics_ui("mod_graphics"),
        value = "plot_builder"
      ),
      bslib::nav_spacer(),
      bslib::nav_item(mod_data_filter_nav_ui("mod_data_filter"))
    ),
    mod_data_filter_modal_ui("mod_data_filter"),
    tags$style(
      HTML(
        "
        body.baseline-nav-gated nav.navbar .nav-link[data-value='data'],
        body.baseline-nav-gated nav.navbar .nav-link[data-value='overview'],
        body.baseline-nav-gated nav.navbar .nav-link[data-value='plot_builder'] {
          pointer-events: none;
          opacity: 0.55;
          cursor: not-allowed;
        }
        .tab-pane[data-value='home'] {
          width: 100%;
          display: flex;
          justify-content: center;
        }
        .baseline-home-page {
          width: 100%;
          flex: 1 1 auto;
          min-height: calc(100vh - 12rem);
          display: flex;
          align-items: center;
          justify-content: center;
          padding: 2rem 1.5rem;
          box-sizing: border-box;
        }
        .baseline-home-inner {
          width: 100%;
          max-width: 760px;
          margin-left: auto;
          margin-right: auto;
        }
        .baseline-home-steps {
          max-width: 520px;
          margin-left: auto;
          margin-right: auto;
        }
        .baseline-home-step {
          padding: 0.85rem 0;
          border-bottom: 1px solid var(--bs-border-color-translucent, rgba(0,0,0,.08));
        }
        .baseline-home-step:last-child {
          border-bottom: none;
          padding-bottom: 0;
        }
        .baseline-home-step-num {
          flex: 0 0 auto;
          width: 1.75rem;
          height: 1.75rem;
          border-radius: 50%;
          font-size: 0.85rem;
          font-weight: 600;
          line-height: 1.75rem;
          text-align: center;
          color: var(--bs-primary);
          background: rgba(var(--bs-primary-rgb, 13, 110, 253), 0.12);
        }
        .baseline-home-step-body .small .bs-icon {
          vertical-align: -0.15em;
        }
        .baseline-home-upload {
          width: 100%;
          max-width: 420px;
        }
        .baseline-home-upload .form-group,
        .baseline-home-upload .shiny-input-container {
          width: 100%;
          margin-bottom: 0.75rem;
        }
        .baseline-home-upload .input-group-btn,
        .baseline-home-upload .input-group .form-control {
          width: auto;
        }
        /* Plot cards: flex chain so plotlyOutput height=100% works in bslib full screen */
        .baseline-plot-card {
          display: flex;
          flex-direction: column;
        }
        .baseline-plot-card > .card-body.baseline-plot-card-body {
          flex: 1 1 auto;
          min-height: 0;
          display: flex;
          flex-direction: column;
        }
        .baseline-plot-card-body .shiny-bound-output,
        .baseline-plot-card-body .html-widget.plotly {
          flex: 1 1 auto;
          min-height: 0;
          width: 100% !important;
          height: 100% !important;
        }
        .bslib-card.baseline-plot-card[data-full-screen='true'],
        .card.baseline-plot-card[data-full-screen='true'] {
          display: flex !important;
          flex-direction: column !important;
          align-self: stretch !important;
          height: auto !important;
          max-height: none !important;
        }
        .bslib-card.baseline-plot-card[data-full-screen='true'] > .card-body,
        .card.baseline-plot-card[data-full-screen='true'] > .card-body {
          flex: 1 1 auto !important;
          min-height: 0 !important;
          display: flex !important;
          flex-direction: column !important;
        }
        /* bslib fullscreen cards sit at popover z-index (~1070); default modals are ~1055 */
        body.bslib-has-full-screen .modal-backdrop {
          z-index: 1075;
        }
        body.bslib-has-full-screen .modal {
          z-index: 1080;
        }
        "
      )
    )
  )
}

#' Add external Resources to the Application
#'
#' This function is internally used to add external
#' resources inside the Shiny application.
#'
#' @import shiny
#' @importFrom golem add_resource_path activate_js favicon bundle_resources
#' @noRd
golem_add_external_resources <- function() {
  add_resource_path(
    "www",
    app_sys("app/www")
  )

  tags$head(
    favicon(),
    bundle_resources(
      path = app_sys("app/www"),
      app_title = "baselineR",
      version = "0.0.3"
    )
  )
}
