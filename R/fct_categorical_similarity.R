#' Build a binary observational-unit × feature incidence matrix
#'
#' Jaccard similarity compares sets of observational units that carry each
#' categorical level (optionally aggregated by an identifier column).
#'
#' @param data A data frame.
#' @param vars Character vector of categorical column names.
#' @param id Optional column name defining observational units. When `NULL`,
#'   each row is treated as one unit.
#' @param min_n Minimum number of units with a feature for it to be retained.
#'
#' @return A list with `matrix`, `features`, `counts`, `n_units`, and
#'   `id_collected` (logical — whether an identifier column was used).
#'
#' @noRd
categorical_incidence <- function(data, vars, id = NULL, min_n = 1L) {
  if (!is.data.frame(data)) {
    rlang::abort("`data` must be a data frame.")
  }
  if (length(vars) < 1L) {
    rlang::abort("`vars` must contain at least one column name.")
  }
  missing_vars <- setdiff(vars, names(data))
  if (length(missing_vars) > 0L) {
    rlang::abort(
      paste0("Unknown variable(s): ", paste(missing_vars, collapse = ", "))
    )
  }
  if (length(min_n) != 1L || !is.numeric(min_n) || !is.finite(min_n)) {
    rlang::abort("`min_n` must be a single finite number.")
  }
  min_n <- as.integer(ceiling(min_n))
  if (min_n < 1L) {
    rlang::abort("`min_n` must be at least 1.")
  }

  id_collected <- !is.null(id)
  if (id_collected) {
    if (length(id) != 1L || is.na(id) || !nzchar(id)) {
      rlang::abort("`id` must be a single non-empty column name or NULL.")
    }
    if (!id %in% names(data)) {
      rlang::abort(paste0("Unknown identifier column: ", id))
    }
  }

  work <- data
  if (id_collected) {
    work <- work[!is.na(work[[id]]), , drop = FALSE]
    work$.unit_id <- as.character(work[[id]])
  } else {
    work$.unit_id <- as.character(seq_len(nrow(work)))
  }

  if (nrow(work) == 0L) {
    return(list(
      matrix = matrix(
        numeric(),
        nrow = 0L,
        ncol = 0L
      ),
      features = features_empty_df(),
      counts = integer(),
      n_units = 0L,
      id_collected = id_collected
    ))
  }

  long <- purrr::map_dfr(vars, function(v) {
    val <- work[[v]]
    if (is.factor(val)) {
      val <- as.character(val)
    } else if (is.logical(val)) {
      val <- ifelse(is.na(val), NA_character_, ifelse(val, "TRUE", "FALSE"))
    } else {
      val <- as.character(val)
    }
    data.frame(
      unit_id = work$.unit_id,
      variable = v,
      level = val,
      stringsAsFactors = FALSE
    ) |>
      dplyr::filter(!is.na(.data$level), nzchar(.data$level))
  })

  if (nrow(long) == 0L) {
    return(list(
      matrix = matrix(
        numeric(),
        nrow = 0L,
        ncol = 0L
      ),
      features = features_empty_df(),
      counts = integer(),
      n_units = dplyr::n_distinct(work$.unit_id),
      id_collected = id_collected
    ))
  }

  long <- dplyr::distinct(long, .data$unit_id, .data$variable, .data$level)

  multi_var <- length(vars) > 1L
  long <- dplyr::mutate(
    long,
    feature_id = paste(.data$variable, .data$level, sep = "\x1e"),
    label = if (multi_var) {
      paste(.data$variable, .data$level, sep = ": ")
    } else {
      .data$level
    }
  )

  feat_counts <- long |>
    dplyr::count(
      .data$feature_id,
      .data$label,
      .data$variable,
      .data$level,
      name = "n_units"
    ) |>
    dplyr::filter(.data$n_units >= min_n)

  if (nrow(feat_counts) == 0L) {
    return(list(
      matrix = matrix(
        numeric(),
        nrow = 0L,
        ncol = 0L
      ),
      features = features_empty_df(),
      counts = integer(),
      n_units = dplyr::n_distinct(long$unit_id),
      id_collected = id_collected
    ))
  }

  units <- sort(unique(long$unit_id))
  keep <- feat_counts$feature_id
  long_keep <- dplyr::filter(long, .data$feature_id %in% keep)

  mat <- matrix(
    0,
    nrow = length(units),
    ncol = nrow(feat_counts),
    dimnames = list(NULL, feat_counts$label)
  )
  storage.mode(mat) <- "double"

  unit_idx <- match(long_keep$unit_id, units)
  feat_idx <- match(long_keep$feature_id, feat_counts$feature_id)
  mat[cbind(unit_idx, feat_idx)] <- 1

  features <- feat_counts |>
    dplyr::transmute(
      feature_id = .data$feature_id,
      variable = .data$variable,
      level = .data$level,
      label = .data$label,
      n_units = .data$n_units
    )

  list(
    matrix = mat,
    features = features,
    counts = features$n_units,
    n_units = length(units),
    id_collected = id_collected
  )
}

#' @noRd
features_empty_df <- function() {
  data.frame(
    feature_id = character(),
    variable = character(),
    level = character(),
    label = character(),
    n_units = integer(),
    stringsAsFactors = FALSE
  )
}

#' Pairwise Jaccard similarity from a categorical incidence structure
#'
#' @param incidence Result of [categorical_incidence()], or a numeric binary
#'   incidence matrix with `features` attribute or list wrapper.
#' @param method Similarity measure; only `"jaccard"` is implemented.
#'
#' @return A list with similarity and distance matrices, intersections, unions,
#'   marginal counts, feature metadata, and `n_units`.
#'
#' @noRd
categorical_similarity <- function(incidence, method = "jaccard") {
  method <- rlang::arg_match(method, values = "jaccard")

  if (is.list(incidence) && !is.null(incidence$matrix)) {
    x <- incidence$matrix
    features <- incidence$features
    n_units <- incidence$n_units
    id_collected <- incidence$id_collected %||% FALSE
  } else {
    rlang::abort("`incidence` must be a list from categorical_incidence().")
  }

  if (ncol(x) == 0L) {
    return(list(
      method = method,
      similarity = matrix(
        numeric(),
        nrow = 0L,
        ncol = 0L
      ),
      distance = stats::as.dist(numeric()),
      intersection = matrix(
        numeric(),
        nrow = 0L,
        ncol = 0L
      ),
      union = matrix(
        numeric(),
        nrow = 0L,
        ncol = 0L
      ),
      counts = numeric(),
      features = features,
      n_units = n_units,
      id_collected = id_collected
    ))
  }

  counts <- colSums(x)
  intersection <- crossprod(x)
  union <- outer(counts, counts, "+") - intersection

  similarity <- intersection / union
  dimnames(similarity) <- list(features$label, features$label)
  dimnames(intersection) <- dimnames(similarity)
  dimnames(union) <- dimnames(similarity)
  names(counts) <- features$label

  list(
    method = method,
    similarity = similarity,
    distance = stats::as.dist(1 - similarity),
    intersection = intersection,
    union = union,
    counts = counts,
    features = features,
    n_units = n_units,
    id_collected = id_collected
  )
}

#' Reorder a similarity result by hierarchical clustering
#'
#' @param sim Result of [categorical_similarity()].
#' @param method Linkage method for [stats::hclust()].
#'
#' @return `sim` with reordered matrices and optional `$hclust` object.
#'
#' @noRd
jaccard_cluster_order <- function(sim, method = "average") {
  n <- nrow(sim$similarity)
  if (n < 2L) {
    return(sim)
  }
  hc <- stats::hclust(sim$distance, method = method)
  ord <- hc$order
  labels <- rownames(sim$similarity)
  keys <- c("similarity", "intersection", "union")
  for (k in keys) {
    sim[[k]] <- sim[[k]][ord, ord, drop = FALSE]
  }
  sim$counts <- sim$counts[ord]
  sim$features <- sim$features[ord, , drop = FALSE]
  sim$hclust <- hc
  sim
}

#' Line segments for a Plotly dendrogram from an hclust object
#'
#' Leaf coordinates are in display order (0..n - 1) at heatmap cell centers.
#'
#' @noRd
hclust_plotly_segments <- function(hc, orient = c("top", "left")) {
  orient <- rlang::arg_match(orient, values = c("top", "left"))
  merge <- hc$merge
  height <- hc$height
  n <- length(hc$order)
  if (n < 2L) {
    return(data.frame(
      x0 = numeric(),
      y0 = numeric(),
      x1 = numeric(),
      y1 = numeric()
    ))
  }

  order <- hc$order
  leaf_pos <- stats::setNames(seq_along(order) - 1L, order)
  x_center <- numeric(n + nrow(merge))
  cluster_height <- numeric(n + nrow(merge))

  for (i in seq_len(n)) {
    x_center[i] <- unname(leaf_pos[[as.character(i)]])
    cluster_height[i] <- 0
  }

  x0 <- y0 <- x1 <- y1 <- numeric()

  for (k in seq_len(nrow(merge))) {
    l <- merge[k, 1L]
    r <- merge[k, 2L]
    id_l <- if (l < 0L) -l else n + l
    id_r <- if (r < 0L) -r else n + r
    h <- height[k]
    xl <- x_center[id_l]
    xr <- x_center[id_r]
    hl <- cluster_height[id_l]
    hr <- cluster_height[id_r]
    x_center[n + k] <- (xl + xr) / 2
    cluster_height[n + k] <- h

    x0 <- c(x0, xl, xl, xr)
    y0 <- c(y0, hl, h, hr)
    x1 <- c(x1, xl, xr, xr)
    y1 <- c(y1, h, h, h)
  }

  h_max <- max(height)
  if (h_max <= 0) {
    h_max <- 1
  }

  if (identical(orient, "top")) {
    data.frame(
      x0 = x0,
      y0 = y0 / h_max,
      x1 = x1,
      y1 = y1 / h_max
    )
  } else {
    data.frame(
      x0 = y0 / h_max,
      y0 = x0,
      x1 = y1 / h_max,
      y1 = x1
    )
  }
}

#' Convert dendrogram segments to a single broken line for Plotly
#'
#' Inserts `NA` between segments so one `lines` trace does not connect them.
#'
#' @param segments A data frame with columns `x0`, `y0`, `x1`, `y1`.
#'
#' @noRd
dendro_plotly_path <- function(segments) {
  m <- nrow(segments)
  if (m == 0L) {
    return(list(x = numeric(), y = numeric()))
  }
  x <- as.vector(rbind(segments$x0, segments$x1, rep(NA_real_, m)))
  y <- as.vector(rbind(segments$y0, segments$y1, rep(NA_real_, m)))
  n <- length(x)
  list(x = x[seq_len(n - 1L)], y = y[seq_len(n - 1L)])
}

#' Hover text for Jaccard similarity heatmap cells
#'
#' @noRd
jaccard_hover_text <- function(sim) {
  labels <- rownames(sim$similarity)
  n <- length(labels)
  unit_label <- if (isTRUE(sim$id_collected)) {
    "Observational units"
  } else {
    "Records"
  }

  mat <- matrix(
    character(),
    nrow = n,
    ncol = n,
    dimnames = list(labels, labels)
  )

  if (n == 0L) {
    return(mat)
  }

  for (i in seq_len(n)) {
    for (j in seq_len(n)) {
      a <- labels[[i]]
      b <- labels[[j]]
      jacc <- sim$similarity[[i, j]]
      cnt_a <- sim$counts[[i]]
      cnt_b <- sim$counts[[j]]
      both <- sim$intersection[[i, j]]
      either <- sim$union[[i, j]]
      mat[[i, j]] <- sprintf(
        paste0(
          "<b>%s</b> vs <b>%s</b><br>",
          "Jaccard similarity: %s<br>",
          "%s with %s: %s<br>",
          "%s with %s: %s<br>",
          "%s with both: %s<br>",
          "%s with either: %s"
        ),
        a,
        b,
        format_assoc_scalar(jacc),
        unit_label,
        a,
        format_assoc_n(cnt_a),
        unit_label,
        b,
        format_assoc_n(cnt_b),
        unit_label,
        format_assoc_n(both),
        unit_label,
        format_assoc_n(either)
      )
    }
  }
  mat
}
