#' Label used in plot legends for missing grouping values
#'
#' @noRd
MISSING_GROUP_LABEL <- "Missing"

#' Sorted group levels, appending Missing when the column has NA values
#'
#' @param x A vector (typically a data frame column).
#'
#' @noRd
group_levels_with_missing <- function(x) {
  has_na <- anyNA(x)
  lvls <- as.character(sort(unique(stats::na.omit(x))))
  if (has_na) {
    lvls <- c(lvls, MISSING_GROUP_LABEL)
  }
  lvls
}

#' Whether a level represents the missing group bucket
#'
#' @noRd
is_missing_level <- function(level, label = MISSING_GROUP_LABEL) {
  identical(as.character(level), label)
}

#' Safe plotly trace name — never returns NA, NULL, empty, or "NA"
#'
#' @noRd
safe_trace_name <- function(x) {
  if (length(x) == 0L || is.null(x)) {
    return(MISSING_GROUP_LABEL)
  }
  nm <- as.character(x[[1L]])
  if (length(nm) == 0L || is.na(nm) || !nzchar(nm) || identical(nm, "NA")) {
    return(MISSING_GROUP_LABEL)
  }
  nm
}

#' Recode NA values in grouping columns to Missing (for ggplotly inputs)
#'
#' @param data A data frame.
#' @param cols Character vector of column names to recode.
#'
#' @noRd
recode_missing_groups <- function(data, cols) {
  cols <- unique(cols[!is.null(cols) & nzchar(cols)])
  if (length(cols) == 0L) {
    return(data)
  }

  out <- data
  for (col in cols) {
    if (!col %in% names(out)) {
      next
    }
    x <- out[[col]]
    if (anyNA(x)) {
      recoded <- as.character(x)
      recoded[is.na(x)] <- MISSING_GROUP_LABEL
      out[[col]] <- factor(recoded)
    }
  }
  out
}

#' Line-broken hover labels for ggplot `aes(text = )` → plotly tooltips
#'
#' @param data Data frame.
#' @param vars Column names to include (in order).
#'
#' @noRd
ggplot_hover_text <- function(data, vars) {
  vars <- vars[vars %in% names(data)]
  vars <- unique(vars)
  if (length(vars) == 0L) {
    return(rep("", nrow(data)))
  }
  apply(data[, vars, drop = FALSE], 1L, function(row) {
    paste(paste0(names(row), ": ", row), collapse = "<br>")
  })
}

#' Replace unhelpful ggplotly trace names with Missing
#'
#' @noRd
normalize_plotly_legend_names <- function(p) {
  if (is.null(p$x$data) || length(p$x$data) == 0L) {
    return(p)
  }

  for (i in seq_along(p$x$data)) {
    nm <- p$x$data[[i]]$name
    if (
      is.null(nm) ||
        is.na(nm) ||
        !nzchar(as.character(nm)) ||
        identical(as.character(nm), "NA")
    ) {
      p$x$data[[i]]$name <- MISSING_GROUP_LABEL
    }
  }
  p
}
