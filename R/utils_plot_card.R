#' Shared bslib card wrapper for plot modules
#'
#' Card height comes from `card_height`; plot uses `plotlyOutput(..., height = "100%")`.
#' bslib and the htmlwidget output binding resize the existing plot on the client.
#'
#' @noRd
plot_module_card <- function(
  title,
  toolbar = NULL,
  plot_output,
  full_screen = TRUE,
  card_class = NULL,
  card_style = NULL,
  plot_body_style = NULL,
  plot_body_class = NULL,
  card_height = NULL,
  card_id = NULL
) {
  header <- if (is.null(toolbar)) {
    bslib::card_header(title)
  } else {
    bslib::card_header(title, toolbar)
  }

  body_class <- paste(
    c("p-0", "baseline-plot-card-body", plot_body_class),
    collapse = " "
  )

  body_args <- list(
    class = body_class,
    style = plot_body_style,
    plot_output
  )

  height_px <- parse_card_height_px(card_height)
  if (!is.null(height_px)) {
    body_args$min_height <- max(180L, height_px - 100L)
  }

  card_args <- list(
    full_screen = full_screen,
    class = paste(c("baseline-plot-card", card_class), collapse = " "),
    style = card_style,
    header,
    rlang::exec(bslib::card_body, !!!body_args)
  )

  if (!is.null(height_px)) {
    card_args$height <- height_px
  } else {
    card_args$height <- 400L
  }

  if (!is.null(card_id)) {
    card_args$id <- card_id
  }

  rlang::exec(bslib::card, !!!card_args)
}

#' Parse overview / module height into pixels for [bslib::card()]
#'
#' @noRd
parse_card_height_px <- function(height) {
  if (is.null(height)) {
    return(NULL)
  }
  if (rlang::is_scalar_integerish(height)) {
    return(as.integer(height))
  }
  if (is.character(height) && length(height) == 1L && nzchar(height)) {
    m <- regmatches(height, regexpr("^[0-9]+", height))
    if (length(m) == 1L && nzchar(m)) {
      return(as.integer(m))
    }
  }
  rlang::abort(
    "`height` / `card_height` must be NULL, integer pixels, or a length like \"350px\"."
  )
}
