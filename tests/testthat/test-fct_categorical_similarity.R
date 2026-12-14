test_that("Jaccard similarity matches binary dist on transposed incidence", {
  df <- data.frame(
    id = c("A", "A", "B", "B", "C"),
    event = c("Nausea", "Headache", "Nausea", "Fatigue", "Headache")
  )
  inc <- categorical_incidence(df, vars = "event", id = "id", min_n = 1L)
  sim <- categorical_similarity(inc, method = "jaccard")

  expected <- 1 -
    as.matrix(
      stats::dist(t(inc$matrix), method = "binary")
    )
  dimnames(expected) <- list(inc$features$label, inc$features$label)

  expect_equal(unname(sim$similarity), unname(expected), tolerance = 1e-9)
  expect_equal(unname(diag(sim$similarity)), rep(1, nrow(sim$similarity)))
})

test_that("duplicate rows do not inflate Jaccard when id is supplied", {
  df <- data.frame(
    id = rep("S1", 3),
    x = c("a", "a", "b")
  )
  inc <- categorical_incidence(df, vars = "x", id = "id", min_n = 1L)
  sim <- categorical_similarity(inc)

  expect_equal(nrow(inc$matrix), 1L)
  expect_equal(ncol(inc$matrix), 2L)
  expect_equal(sim$counts[["a"]], 1L)
  expect_equal(sim$counts[["b"]], 1L)
  expect_equal(sim$similarity["a", "b"], 1)
})

test_that("row-level analysis without identifier treats each row as a unit", {
  df <- data.frame(x = c("a", "b", "a"))
  inc <- categorical_incidence(df, vars = "x", id = NULL, min_n = 1L)
  sim <- categorical_similarity(inc)

  expect_equal(inc$n_units, 3L)
  expect_equal(sim$counts[["a"]], 2L)
  expect_equal(sim$counts[["b"]], 1L)
  expect_equal(sim$similarity["a", "b"], 0)
})

test_that("multiple variables use distinct labels for identical level text", {
  df <- data.frame(
    id = c("1", "2"),
    a = c("yes", "no"),
    b = c("no", "yes")
  )
  inc <- categorical_incidence(df, vars = c("a", "b"), id = "id", min_n = 1L)
  labels <- inc$features$label

  expect_true(all(grepl(": ", labels)))
  expect_equal(length(unique(labels)), 4L)
})

test_that("missing values and missing identifiers are excluded", {
  df <- data.frame(
    id = c("A", NA, "B", "B"),
    x = c("a", "b", NA, "a")
  )
  inc <- categorical_incidence(df, vars = "x", id = "id", min_n = 1L)

  expect_equal(inc$n_units, 2L)
  expect_equal(nrow(inc$features), 1L)
  expect_equal(inc$features$label[[1L]], "a")
})

test_that("minimum frequency filtering removes rare features", {
  df <- data.frame(
    id = paste0("S", rep(1:5, each = 1)),
    x = c("common", "common", "common", "rare", "common")
  )
  inc <- categorical_incidence(df, vars = "x", id = "id", min_n = 2L)

  expect_equal(nrow(inc$features), 1L)
  expect_equal(inc$features$level[[1L]], "common")
})

test_that("identical and disjoint feature sets yield expected Jaccard values", {
  df <- data.frame(
    id = c("1", "2", "3", "4"),
    g = c("a", "a", "b", "b")
  )
  inc <- categorical_incidence(df, vars = "g", id = "id", min_n = 1L)
  sim <- categorical_similarity(inc)

  expect_equal(sim$similarity["a", "b"], 0)
  expect_equal(sim$intersection["a", "b"], 0)
  expect_true(sim$union["a", "b"] > 0)

  only_a <- data.frame(id = "1", g = "a")
  inc_one <- categorical_incidence(only_a, "g", id = "id")
  sim_one <- categorical_similarity(inc_one)
  expect_equal(nrow(sim_one$similarity), 1L)
  expect_equal(sim_one$similarity[[1L, 1L]], 1)
})

test_that("intersection and union counts are consistent", {
  df <- data.frame(
    id = c("1", "2", "3", "4", "5"),
    x = c("a", "a", "a", "b", "b")
  )
  inc <- categorical_incidence(df, vars = "x", id = "id", min_n = 1L)
  sim <- categorical_similarity(inc)
  a <- "a"
  b <- "b"

  expect_equal(
    sim$intersection[a, b],
    sum(inc$matrix[, a] == 1 & inc$matrix[, b] == 1)
  )
  expect_equal(
    sim$union[a, b],
    sum(inc$matrix[, a] == 1 | inc$matrix[, b] == 1)
  )
})

test_that("results are invariant to input row order", {
  df1 <- data.frame(
    id = c("1", "2", "3"),
    x = c("a", "b", "a")
  )
  df2 <- df1[rev(seq_len(nrow(df1))), ]

  sim1 <- categorical_similarity(
    categorical_incidence(df1, "x", id = "id")
  )$similarity
  sim2 <- categorical_similarity(
    categorical_incidence(df2, "x", id = "id")
  )$similarity

  expect_equal(sim1, sim2)
})

test_that("hclust dendrogram segments use three orthogonal lines per merge", {
  hc <- stats::hclust(
    stats::dist(matrix(stats::rnorm(12), 4, 3)),
    method = "average"
  )
  segs <- hclust_plotly_segments(hc, orient = "top")

  expect_equal(nrow(segs), 3L * (length(hc$order) - 1L))
  for (k in seq_len(nrow(segs))) {
    horiz <- segs$x0[k] != segs$x1[k]
    vert <- segs$y0[k] != segs$y1[k]
    expect_true(xor(horiz, vert))
  }
  leaf_x <- unique(c(segs$x0[segs$y0 == 0], segs$x1[segs$y1 == 0]))
  expect_setequal(leaf_x, seq_len(length(hc$order)) - 1L)
})

test_that("row dendrogram distance grows rightward from the heatmap edge", {
  hc <- stats::hclust(stats::dist(1:4), method = "average")
  raw <- hclust_plotly_segments(hc, orient = "left")
  frac <- 0.14
  scaled <- raw$x0 * frac

  expect_true(max(scaled, na.rm = TRUE) <= frac + 1e-9)
  expect_true(min(scaled, na.rm = TRUE) >= 0)
  vert_at_leaf <- raw$y0[raw$x0 < 0.001 | raw$x1 < 0.001]
  expect_setequal(vert_at_leaf, seq_len(length(hc$order)) - 1L)
})

test_that("dendro_plotly_path breaks segments with NA", {
  segs <- data.frame(
    x0 = c(0, 1),
    y0 = c(0, 0),
    x1 = c(0, 2),
    y1 = c(1, 1)
  )
  path <- dendro_plotly_path(segs)

  expect_true(anyNA(path$x))
  expect_true(anyNA(path$y))
})

test_that("clustering orders features by average linkage on Jaccard distance", {
  df <- data.frame(
    id = paste0("S", 1:6),
    term = c("A", "A", "B", "B", "C", "D")
  )
  sim <- categorical_similarity(
    categorical_incidence(df, "term", id = "id")
  )
  ordered <- jaccard_cluster_order(sim, method = "average")
  hc <- stats::hclust(ordered$distance, method = "average")

  expect_equal(rownames(ordered$similarity), colnames(ordered$similarity))
  expect_equal(ordered$features$label, rownames(ordered$similarity))
  expect_equal(ordered$hclust$order, hc$order)
})

test_that("hover text reports overlap counts", {
  df <- data.frame(
    id = c("1", "2", "3"),
    x = c("a", "a", "b")
  )
  sim <- categorical_similarity(categorical_incidence(df, "x", id = "id"))
  hover <- jaccard_hover_text(sim)
  cell <- hover["a", "b"]

  expect_match(cell, "Jaccard similarity:", fixed = TRUE)
  expect_match(cell, "Observational units with both: 0", fixed = TRUE)
  expect_match(cell, "Observational units with either: 3", fixed = TRUE)
})

test_that("clustered Jaccard heatmap keeps dendrogram leaf order aligned", {
  df <- data.frame(
    id = paste0("S", 1:8),
    term = c(
      "Nausea",
      "Nausea",
      "Vomiting",
      "Vomiting",
      "Headache",
      "Fatigue",
      "Rash",
      "Rash"
    )
  )
  p <- fct_plot_jaccard(
    df,
    vars = "term",
    id = "id",
    cluster = TRUE,
    show_dendro = TRUE
  )
  built <- plotly::plotly_build(p)
  heat <- built$x$data[[1L]]
  seg <- built$x$data[[2L]]

  expect_equal(length(heat$x), nrow(heat$z))
  expect_equal(length(heat$y), ncol(heat$z))
  expect_equal(seg$type, "scatter")
  expect_gt(length(seg$x), 0L)
  ordered <- jaccard_cluster_order(
    categorical_similarity(categorical_incidence(df, "term", id = "id"))
  )
  ticktext <- built$x$layout$xaxis$ticktext
  expect_equal(ticktext, ordered$features$label)
})
