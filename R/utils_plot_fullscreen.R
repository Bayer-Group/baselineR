#' Default Shiny id for plot module cards (enables `input$plot_card_full_screen`)
#'
#' @noRd
plot_card_shiny_id <- function(ns) {
  ns("plot_card")
}

#' Keep plotly widgets sized to their Shiny output container
#'
#' Plotly relayout mutates widget data. Rebinding that data can cache old
#' dimensions in the output binding. ggplotly in particular may ignore container
#' resizes unless Plotly is relayouted. This hook clears cached sizes and
#' relayouts from the bound output rectangle (never card/body inline styles).
#' @noRd
use_plotly_container_size <- function(p) {
  htmlwidgets::onRender(
    p,
    htmlwidgets::JS(
      "function(el, x) {
        this.width = null;
        this.height = null;
        if (!window.Plotly) return;
        var plot = el.querySelector('.js-plotly-plot');
        if (!plot && el.classList && el.classList.contains('js-plotly-plot')) {
          plot = el;
        }
        if (!plot) return;
        var output = plot.closest('.shiny-bound-output') || plot;
        var fit = function() {
          if (!plot.isConnected) return;
          var rect = output.getBoundingClientRect();
          if (rect.width <= 0 || rect.height <= 0) return;
          Plotly.relayout(plot, {
            width: Math.floor(rect.width),
            height: Math.floor(rect.height),
            autosize: true
          });
        };
        var scheduleFit = function() {
          fit();
          requestAnimationFrame(fit);
          setTimeout(fit, 200);
        };
        scheduleFit();
        if (window.ResizeObserver) {
          new ResizeObserver(scheduleFit).observe(output);
        }
        window.addEventListener('resize', scheduleFit);
        var card = plot.closest('.bslib-card, .card');
        if (card) {
          card.addEventListener('bslib.card', scheduleFit);
        }
      }"
    )
  )
}
