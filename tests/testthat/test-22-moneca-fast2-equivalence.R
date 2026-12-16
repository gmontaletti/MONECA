# moneca_fast2() Equivalence Tests
# ================================
#
# moneca_fast2() claims to reproduce moneca() without enumerating cliques.
# These tests verify the claim against the reference implementation and do
# not assume it: weights, segments, aggregated matrices, edge cases, options
# shared with moneca_fast(), output structure and input validation.
#
# Comparison rule: discrete output (segment.list, NA patterns) is compared
# with expect_identical(); continuous output (weights, mat.list) with
# expect_equal(tolerance = ...). Both sides of every comparison are computed
# in the same session, so no value is pinned to the build machine.

# 1. Local helpers -----

# Segments of one level from the reference find.segments(), with the cliques
# of the graph that moneca() builds from the weight matrix.
reference_find_segments <- function(w, cut.off, maximal = FALSE) {
  w_graph <- w
  w_graph[is.na(w_graph)] <- 0
  graph <- moneca:::moneca_graph_from_adjacency(
    adjmatrix = w_graph,
    mode = "undirected",
    weighted = TRUE,
    diag = FALSE
  )
  cliques <- if (maximal) {
    moneca:::moneca_max_cliques(graph)
  } else {
    moneca:::moneca_cliques(graph)
  }
  quiet_moneca(moneca:::find.segments(w, cliques, cut.off = cut.off))
}

# Symmetric weight matrix from the values of its lower triangle
symmetric_weights <- function(lower_values, n, node_names = letters[1:n]) {
  w <- matrix(NA_real_, n, n, dimnames = list(node_names, node_names))
  w[lower.tri(w)] <- lower_values
  w[upper.tri(w)] <- t(w)[upper.tri(w)]
  w
}

# Mobility matrix with small integer counts, hence many tied weights
small_integer_matrix <- function(n, seed, max_count = 3) {
  set.seed(seed)
  add_test_margins(matrix(sample(0:max_count, n * n, replace = TRUE), n, n))
}

# Runs moneca() and moneca_fast2() over a grid of seeds, cut-offs and small
# cell reductions; segment.levels cycles over 2, 3 and 4.
expect_grid_parity <- function(n, seeds, use_maximal_cliques, make_data) {
  grid <- expand.grid(
    seed = seeds,
    cut.off = c(0.5, 1, 2),
    small.cell.reduction = c(0, 5)
  )
  for (g in seq_len(nrow(grid))) {
    levels_g <- 2 + (g %% 3)
    mx <- make_data(n, grid$seed[g])
    reference <- quiet_moneca(moneca(
      mx,
      segment.levels = levels_g,
      cut.off = grid$cut.off[g],
      small.cell.reduction = grid$small.cell.reduction[g],
      use_maximal_cliques = use_maximal_cliques
    ))
    result <- moneca_fast2(
      mx,
      segment.levels = levels_g,
      cut.off = grid$cut.off[g],
      small.cell.reduction = grid$small.cell.reduction[g]
    )
    expect_moneca_identical(
      result,
      reference,
      info = sprintf(
        "n=%d seed=%d levels=%d cut.off=%s scr=%s",
        n,
        grid$seed[g],
        levels_g,
        grid$cut.off[g],
        grid$small.cell.reduction[g]
      )
    )
  }
}

synthetic_data <- function(n, seed) {
  generate_mobility_data(n_classes = n, seed = seed)
}

# 2. Weights: weight_matrix_nogc() against weight.matrix() -----

test_that("weight_matrix_nogc matches weight.matrix across arguments", {
  nogc <- moneca:::weight_matrix_nogc
  inputs <- list(
    synthetic = generate_mobility_data(n_classes = 8, seed = 42),
    small_integers = small_integer_matrix(7, seed = 3)
  )
  grid <- expand.grid(
    cut.off = c(0, 0.5, 1, 2),
    small.cell.reduction = c(0, 2, 5),
    symmetric = c(TRUE, FALSE)
  )

  for (input_name in names(inputs)) {
    mx <- inputs[[input_name]]
    for (g in seq_len(nrow(grid))) {
      info <- sprintf(
        "%s cut.off=%s scr=%s symmetric=%s",
        input_name,
        grid$cut.off[g],
        grid$small.cell.reduction[g],
        grid$symmetric[g]
      )
      reference <- weight.matrix(
        mx,
        cut.off = grid$cut.off[g],
        symmetric = grid$symmetric[g],
        small.cell.reduction = grid$small.cell.reduction[g]
      )
      result <- nogc(
        mx,
        cut.off = grid$cut.off[g],
        symmetric = grid$symmetric[g],
        small.cell.reduction = grid$small.cell.reduction[g]
      )
      expect_identical(is.na(result), is.na(reference), info = info)
      expect_equal(result, reference, tolerance = 1e-12, info = info)
      # The documentation states bit-identity. The two functions apply the
      # same operations to the same input in the same session, so this does
      # not pin a platform-specific value: it fails only if the order of the
      # operations diverges, which is the regression to catch.
      expect_identical(result, reference, info = info)
    }
  }
})

test_that("weight_matrix_nogc reproduces NaN and Inf from zero margins", {
  nogc <- moneca:::weight_matrix_nogc

  # A category with an empty row and column: expected count 0, weight 0/0
  core <- matrix(
    c(5, 3, 0, 1, 2, 6, 0, 4, 0, 0, 0, 0, 1, 5, 0, 7),
    nrow = 4,
    byrow = TRUE
  )
  mx_nan <- add_test_margins(core)

  # A row total set to zero while the row has counts: weight x/0
  mx_inf <- add_test_margins(matrix(c(5, 3, 2, 1, 6, 4, 2, 5, 7), 3))
  mx_inf[2, 4] <- 0

  for (mx in list(mx_nan, mx_inf)) {
    for (symmetric in c(TRUE, FALSE)) {
      reference <- weight.matrix(mx, cut.off = 1, symmetric = symmetric)
      result <- nogc(mx, cut.off = 1, symmetric = symmetric)
      expect_identical(is.na(result), is.na(reference))
      expect_identical(is.nan(result), is.nan(reference))
      expect_identical(is.infinite(result), is.infinite(reference))
      expect_equal(result, reference, tolerance = 1e-12)
    }
  }

  # The fixtures do produce the special values they are meant to produce
  expect_true(any(is.nan(nogc(mx_nan))))
  expect_true(any(is.infinite(nogc(mx_inf))))
})

test_that("weight_matrix_nogc honours diagonal and data frame input", {
  nogc <- moneca:::weight_matrix_nogc
  mx <- generate_mobility_data(n_classes = 6, seed = 7)

  kept <- nogc(mx, diagonal = TRUE)
  expect_false(anyNA(diag(kept)))
  expect_equal(kept, weight.matrix(mx, diagonal = TRUE), tolerance = 1e-12)
  expect_true(all(is.na(diag(nogc(mx)))))

  expect_equal(
    nogc(as.data.frame(mx)),
    weight.matrix(as.data.frame(mx)),
    tolerance = 1e-12
  )
})

test_that("weight_matrix_nogc rejects the inputs weight.matrix rejects", {
  nogc <- moneca:::weight_matrix_nogc
  expect_error(nogc(NULL), "cannot be NULL")
  expect_error(nogc(matrix(1, 1, 1)), "at least 2 rows")
  expect_error(nogc(matrix(1:6, 2, 3)), "must be square")
  expect_error(nogc(globalenv()), "convertible to a matrix")

  expect_error(weight.matrix(NULL), "cannot be NULL")
  expect_error(weight.matrix(matrix(1, 1, 1)), "at least 2 rows")
  expect_error(weight.matrix(matrix(1:6, 2, 3)), "must be square")
})

# 3. Clique-free segmentation of one level -----

test_that("adjacency treats cut-off weights and Inf as edges, NaN and 0 not", {
  w <- symmetric_weights(c(1, Inf, NaN, 0, NA, 2.5), 4)
  adj <- moneca:::.mf2_adjacency(w)

  expect_identical(dim(adj), c(4L, 4L))
  expect_true(is.logical(adj))
  expect_false(any(diag(adj)))
  expect_identical(adj, t(adj))
  # Lower triangle, column-major: b-a, c-a, d-a, c-b, d-b, d-c
  expect_identical(
    adj[lower.tri(adj)],
    c(TRUE, TRUE, FALSE, FALSE, FALSE, TRUE)
  )
})

test_that("sorted edges are strictly above cut-off, by decreasing weight", {
  sorted_edges <- moneca:::.mf2_sorted_edges
  # b-a = 2, c-a = 1 (equal to the cut-off), d-a = 5, c-b = 5, d-b = NA, d-c = 2
  w <- symmetric_weights(c(2, 1, 5, 5, NA, 2), 4)
  edges <- sorted_edges(w, cut.off = 1)

  expect_identical(nrow(edges), 4L)
  # Ties keep the column-major order of the lower triangle
  expect_identical(unname(edges[, 1]), c(4L, 3L, 2L, 4L))
  expect_identical(unname(edges[, 2]), c(1L, 2L, 1L, 3L))
  expect_true(all(edges[, 1] > edges[, 2]))

  expect_null(sorted_edges(w, cut.off = 5))
  expect_null(sorted_edges(matrix(NA_real_, 3, 3), cut.off = 1))
})

test_that("a weight equal to cut.off closes a group without starting one", {
  find_segments <- moneca:::.mf2_find_segments

  # Minimal known case: a-b 3, a-c 2, b-c 1 with cut.off = 1. The pair b-c is
  # not processed by the merge loop but it is an edge of the graph, so c
  # joins {a, b}.
  w <- symmetric_weights(c(3, 2, 1), 3)
  result <- find_segments(w, cut.off = 1)
  expect_identical(result$cliques, list(1:3))
  expect_identical(nlevels(result$membership), 1L)
  expect_identical(result, reference_find_segments(w, cut.off = 1))

  # Without the b-c tie the merge is refused
  w_open <- symmetric_weights(c(3, 2, NA), 3)
  result_open <- find_segments(w_open, cut.off = 1)
  expect_identical(
    result_open$cliques,
    list(1:2, 3L)
  )
  expect_identical(result_open, reference_find_segments(w_open, cut.off = 1))

  # Only weights equal to the cut-off: no edge is processed, single segment
  w_flat <- symmetric_weights(c(1, 1, 1), 3)
  result_flat <- find_segments(w_flat, cut.off = 1)
  expect_identical(result_flat$cliques, list(1:3))
  expect_identical(result_flat, reference_find_segments(w_flat, cut.off = 1))
})

test_that("merge keeps the larger group and the smaller id on equal size", {
  merge <- moneca:::.mf2_merge
  n <- 5
  adj <- matrix(TRUE, n, n)
  diag(adj) <- FALSE

  # Edges in processing order: (2,1) and (4,3) create groups 1 and 2, (3,1)
  # joins them (equal size: id 1 wins), (5,4) adds a free node.
  edges <- cbind(row = c(2L, 4L, 3L, 5L), col = c(1L, 3L, 1L, 4L))
  expect_identical(merge(edges, adj, n), rep(1, n))

  # Groups of different size: {1,2,3} has id 2 and absorbs {4,5} with id 1
  edges <- cbind(row = c(5L, 2L, 3L, 4L), col = c(4L, 1L, 1L, 1L))
  expect_identical(merge(edges, adj, n), rep(2, n))

  # A missing cross pair blocks the merge
  adj_blocked <- adj
  adj_blocked[4, 2] <- adj_blocked[2, 4] <- FALSE
  edges <- cbind(row = c(2L, 4L, 3L), col = c(1L, 3L, 1L))
  expect_identical(merge(edges, adj_blocked, n), c(1, 1, 2, 2, 0))
})

test_that("one-level segmentation matches find.segments on tied weights", {
  find_segments <- moneca:::.mf2_find_segments
  set.seed(2024)

  for (iteration in 1:60) {
    n <- sample(4:9, 1)
    cut.off <- sample(c(1, 2), 1)
    values <- sample(
      c(NA, 0:4, Inf, NaN),
      n * (n - 1) / 2,
      replace = TRUE,
      prob = c(3, 1, 2, 2, 2, 2, 0.3, 0.3)
    )
    w <- symmetric_weights(values, n)
    # As weight.matrix() does: nothing below the cut-off survives
    w[!is.na(w) & w < cut.off] <- NA
    info <- sprintf("iteration %d, n=%d, cut.off=%s", iteration, n, cut.off)

    result <- find_segments(w, cut.off)
    expect_identical(
      result,
      reference_find_segments(w, cut.off, maximal = FALSE),
      info = paste(info, "- all cliques")
    )
    expect_identical(
      result,
      reference_find_segments(w, cut.off, maximal = TRUE),
      info = paste(info, "- maximal cliques")
    )

    # Independent of the reference: every segment is a complete subgraph and
    # the segments partition the nodes.
    adj <- !is.na(w) & w != 0
    for (members in result$cliques) {
      if (length(members) > 1 && length(result$cliques) > 1) {
        sub <- adj[members, members]
        expect_true(all(sub[row(sub) != col(sub)]), info = info)
      }
    }
    expect_identical(
      sort(unlist(result$cliques, use.names = FALSE)),
      seq_len(n),
      info = info
    )
  }
})

# 4. Parity with moneca() -----

test_that("moneca_fast2 matches moneca with all cliques for n = 5 and 8", {
  expect_grid_parity(5, c(11, 23), FALSE, synthetic_data)
  expect_grid_parity(8, c(11, 23), FALSE, synthetic_data)
})

test_that("moneca_fast2 matches moneca with all cliques for n = 12", {
  skip_on_cran()
  expect_grid_parity(12, c(11, 23), FALSE, synthetic_data)
})

test_that("moneca_fast2 matches moneca with maximal cliques for n = 15 and 30", {
  skip_on_cran()
  expect_grid_parity(15, c(5, 17), TRUE, synthetic_data)
  expect_grid_parity(30, c(5, 17), TRUE, synthetic_data)
})

test_that("moneca_fast2 matches moneca with maximal cliques for n = 60", {
  skip_on_cran()
  mx <- get_large_test_data()
  for (cut.off in c(1, 2)) {
    reference <- quiet_moneca(moneca(
      mx,
      segment.levels = 4,
      cut.off = cut.off,
      use_maximal_cliques = TRUE
    ))
    result <- moneca_fast2(mx, segment.levels = 4, cut.off = cut.off)
    expect_moneca_identical(result, reference, info = paste("n=60", cut.off))
  }
})

test_that("moneca_fast2 matches moneca on hand-built matrices with ties", {
  # Two blocks of three categories; within a block all pairs tie
  block <- matrix(1, 6, 6)
  block[1:3, 1:3] <- 4
  block[4:6, 4:6] <- 4
  diag(block) <- 9
  # A chain: each category exchanges with the next one only
  chain <- diag(8, 5)
  for (k in 1:4) {
    chain[k, k + 1] <- chain[k + 1, k] <- 3
  }
  # Asymmetric flows with repeated counts
  skewed <- matrix(
    c(
      6,
      2,
      0,
      1,
      2,
      2,
      6,
      2,
      0,
      1,
      0,
      2,
      6,
      2,
      0,
      1,
      0,
      2,
      6,
      2,
      2,
      1,
      0,
      2,
      6
    ),
    nrow = 5,
    byrow = TRUE
  )
  hand_built <- list(
    block = add_test_margins(block),
    chain = add_test_margins(chain),
    skewed = add_test_margins(skewed)
  )

  for (name in names(hand_built)) {
    mx <- hand_built[[name]]
    validate_mobility_matrix(mx)
    for (cut.off in c(0.5, 1, 2)) {
      reference <- quiet_moneca(moneca(
        mx,
        segment.levels = 3,
        cut.off = cut.off
      ))
      result <- moneca_fast2(mx, segment.levels = 3, cut.off = cut.off)
      expect_moneca_identical(result, reference, info = paste(name, cut.off))
    }
  }

  # The block matrix must give the two blocks, not an artefact of the ties
  blocks <- moneca_fast2(hand_built$block, segment.levels = 2)
  expect_identical(
    lapply(blocks$segment.list[[2]], unname),
    list(1:3, 4:6)
  )
})

test_that("moneca_fast2 matches moneca on random small-integer matrices", {
  skip_on_cran()
  grid <- expand.grid(seed = 1:6, n = c(6, 10))
  for (g in seq_len(nrow(grid))) {
    mx <- small_integer_matrix(grid$n[g], grid$seed[g])
    cut.off <- c(0.5, 1, 2)[1 + g %% 3]
    small.cell.reduction <- c(0, 2)[1 + g %% 2]
    levels_g <- 2 + (g %% 3)
    reference <- quiet_moneca(moneca(
      mx,
      segment.levels = levels_g,
      cut.off = cut.off,
      small.cell.reduction = small.cell.reduction
    ))
    result <- moneca_fast2(
      mx,
      segment.levels = levels_g,
      cut.off = cut.off,
      small.cell.reduction = small.cell.reduction
    )
    expect_moneca_identical(
      result,
      reference,
      info = sprintf("small integers n=%d seed=%d", grid$n[g], grid$seed[g])
    )
  }
})

# 5. Edge cases -----

test_that("a single segment at the first level keeps the mat.list of moneca", {
  mx <- add_test_margins(matrix(c(1, 5, 5, 5, 1, 5, 5, 5, 1), 3))
  reference <- quiet_moneca(moneca(mx, segment.levels = 3))
  result <- moneca_fast2(mx, segment.levels = 3)

  expect_moneca_identical(result, reference, info = "single segment")
  expect_identical(lapply(result$segment.list[[2]], unname), list(1:3))
  expect_identical(length(result$mat.list), 3L)

  # moneca_fast() stops one level earlier: the lengths differ by design
  fast <- quiet_moneca(moneca_fast(mx, segment.levels = 3, progress = FALSE))
  expect_identical(fast$segment.list, result$segment.list)
  expect_identical(length(fast$mat.list), length(result$mat.list) - 1L)
})

test_that("segment.levels = 1 returns one level as moneca", {
  mx <- generate_mobility_data(n_classes = 8, seed = 4)
  reference <- quiet_moneca(moneca(mx, segment.levels = 1))
  result <- moneca_fast2(mx, segment.levels = 1)

  expect_moneca_identical(result, reference, info = "segment.levels = 1")
  expect_identical(length(result$mat.list), 2L)
  expect_identical(length(result$segment.list), 2L)
})

test_that("no edge above cut.off gives a single segment as moneca", {
  mx <- generate_mobility_data(n_classes = 6, seed = 4)
  reference <- quiet_moneca(moneca(mx, cut.off = 1e6))
  result <- moneca_fast2(mx, cut.off = 1e6)

  expect_moneca_identical(result, reference, info = "no edges")
  expect_identical(result$segment.list[[2]], list(1:6))
})

test_that("a 3x3 table with two categories is handled as in moneca", {
  mx <- get_minimal_test_data()
  reference <- quiet_moneca(moneca(mx))
  result <- moneca_fast2(mx)
  expect_moneca_identical(result, reference, info = "3x3")

  # A 2x2 core is too small to hold totals: "auto" appends them
  from_core <- moneca_fast2(mx[1:2, 1:2], has_margins = "auto")
  expect_true(from_core$margins_added)
  expect_moneca_identical(from_core, reference, info = "2x2 core")
})

test_that("a fully connected matrix is handled as in moneca", {
  mx <- add_test_margins(get_fully_connected_data(6))
  for (cut.off in c(0.5, 1)) {
    reference <- quiet_moneca(moneca(mx, cut.off = cut.off))
    result <- moneca_fast2(mx, cut.off = cut.off)
    expect_moneca_identical(result, reference, info = "fully connected")
  }

  # Uniform counts: every weight is the same
  uniform <- add_test_margins(matrix(10, 4, 4))
  for (cut.off in c(1, 2, 3)) {
    reference <- quiet_moneca(moneca(uniform, cut.off = cut.off))
    result <- moneca_fast2(uniform, cut.off = cut.off)
    expect_moneca_identical(result, reference, info = paste("uniform", cut.off))
  }
})

test_that("a mobility weight exactly equal to cut.off behaves as in moneca", {
  # Symmetric counts with all margins equal to 16 and a total of 64: every
  # expected count is (16/64) * (16/64) * 64 = 4, exact in binary floating
  # point, so the weights are a-b 3, a-c 2, b-c 1 and 0.5 towards d.
  core <- matrix(
    c(5, 6, 4, 1, 6, 7, 2, 1, 4, 2, 9, 1, 1, 1, 1, 13),
    nrow = 4,
    byrow = TRUE,
    dimnames = list(letters[1:4], letters[1:4])
  )
  mx <- add_test_margins(core)
  w <- weight.matrix(mx, cut.off = 1)
  expect_true(w["c", "b"] == 1)
  expect_true(w["b", "a"] > 1 && w["c", "a"] > 1)
  expect_true(all(is.na(w["d", ])))

  reference <- quiet_moneca(moneca(mx, segment.levels = 2, cut.off = 1))
  result <- moneca_fast2(mx, segment.levels = 2, cut.off = 1)
  expect_moneca_identical(result, reference, info = "weight == cut.off")
  # c joins {a, b} only because the b-c weight, equal to cut.off, is an edge
  expect_identical(
    lapply(result$segment.list[[2]], unname),
    list(1:3)
  )
})

test_that("empty rows and columns are handled as in moneca", {
  core <- matrix(
    c(5, 3, 0, 1, 2, 6, 0, 4, 0, 0, 0, 0, 1, 5, 0, 7),
    nrow = 4,
    byrow = TRUE
  )
  mx <- add_test_margins(core)
  for (cut.off in c(0.5, 1)) {
    reference <- quiet_moneca(moneca(mx, segment.levels = 4, cut.off = cut.off))
    result <- moneca_fast2(mx, segment.levels = 4, cut.off = cut.off)
    expect_moneca_identical(result, reference, info = "empty row and column")
  }

  # Empty row only: the category receives but never sends
  core_row <- core
  core_row[, 3] <- c(2, 1, 0, 3)
  mx_row <- add_test_margins(core_row)
  reference <- quiet_moneca(moneca(mx_row, segment.levels = 4))
  result <- moneca_fast2(mx_row, segment.levels = 4)
  expect_moneca_identical(result, reference, info = "empty row")
})

test_that("inconsistent totals producing Inf weights are handled as in moneca", {
  mx <- add_test_margins(matrix(
    c(5, 3, 2, 1, 1, 6, 4, 2, 2, 5, 7, 1, 1, 2, 3, 8),
    4
  ))
  mx[2, 5] <- 0
  expect_true(any(is.infinite(weight.matrix(mx))))

  reference <- quiet_moneca(moneca(mx, segment.levels = 3))
  result <- moneca_fast2(mx, segment.levels = 3)
  expect_moneca_identical(result, reference, info = "Inf weights")
})

test_that("a matrix without dimnames is handled as in moneca", {
  mx <- unname(add_test_margins(
    matrix(c(9, 1, 6, 0, 2, 9, 0, 5, 7, 0, 9, 1, 0, 6, 2, 9), 4)
  ))
  expect_null(dimnames(mx))

  reference <- quiet_moneca(moneca(mx))
  result <- moneca_fast2(mx)
  expect_moneca_identical(result, reference, info = "no dimnames")
  expect_null(names(result$segment.list[[2]][[1]]))
})

# 6. use_maximal_cliques has no effect -----

test_that("use_maximal_cliques TRUE and FALSE give identical objects", {
  inputs <- list(
    generate_mobility_data(n_classes = 10, seed = 8),
    small_integer_matrix(9, seed = 5),
    get_medium_large_test_data()
  )
  for (mx in inputs) {
    with_all <- moneca_fast2(mx, use_maximal_cliques = FALSE)
    with_maximal <- moneca_fast2(mx, use_maximal_cliques = TRUE)
    # Same function, same input, same code path: the whole object is equal
    expect_identical(with_maximal, with_all)
  }
})

# 7. Options shared with moneca_fast() -----

test_that("symmetric_method = 'min' matches moneca_fast", {
  for (n in c(6, 10, 15)) {
    for (seed in 1:2) {
      mx <- generate_mobility_data(n_classes = n, seed = seed)
      reference <- quiet_moneca(moneca_fast(
        mx,
        symmetric_method = "min",
        reduce_density = FALSE,
        progress = FALSE
      ))
      result <- moneca_fast2(mx, symmetric_method = "min")
      expect_moneca_identical(result, reference, info = paste("min", n, seed))
      expect_identical(result$symmetric_method, "min")
      expect_identical(reference$symmetric_method, "min")
    }
  }
})

test_that("symmetric_method = 'min' differs from 'sum' on asymmetric flows", {
  # a sends to b and d sends to a, never the reverse: b is tied to c and d
  # by the sum of the two directions, but its tie to d is one-way, so the
  # min-reciprocity weight of b-d is zero and b stays out of {c, d}.
  core <- matrix(
    c(8, 8, 0, 0, 0, 8, 4, 4, 0, 4, 8, 4, 8, 0, 4, 4),
    nrow = 4,
    byrow = TRUE,
    dimnames = list(letters[1:4], letters[1:4])
  )
  mx <- add_test_margins(core)
  by_sum <- moneca_fast2(mx, segment.levels = 1, symmetric_method = "sum")
  by_min <- moneca_fast2(mx, segment.levels = 1, symmetric_method = "min")

  expect_false(identical(by_sum$segment.list, by_min$segment.list))
  in_segment <- function(seg, node) {
    any(vapply(seg$segment.list[[2]], function(s) node %in% s, logical(1)))
  }
  expect_true(in_segment(by_sum, 2L))
  expect_false(in_segment(by_min, 2L))
  expect_true(in_segment(by_min, 3L) && in_segment(by_min, 4L))

  reference <- quiet_moneca(moneca_fast(
    mx,
    segment.levels = 1,
    symmetric_method = "min",
    reduce_density = FALSE,
    progress = FALSE
  ))
  expect_identical(by_min$segment.list, reference$segment.list)
})

test_that("'min' with a single first-level segment: common prefix of mat.list", {
  mx <- add_test_margins(matrix(10, 4, 4))
  reference <- quiet_moneca(moneca_fast(
    mx,
    symmetric_method = "min",
    reduce_density = FALSE,
    progress = FALSE
  ))
  result <- moneca_fast2(mx, symmetric_method = "min")

  expect_identical(result$segment.list, reference$segment.list)
  n_common <- length(reference$mat.list)
  expect_identical(length(result$mat.list), n_common + 1L)
  for (k in seq_len(n_common)) {
    expect_equal(
      result$mat.list[[k]],
      reference$mat.list[[k]],
      tolerance = 1e-10
    )
  }
})

test_that("has_margins = 'auto' and FALSE append the totals", {
  with_totals <- generate_mobility_data(n_classes = 8, seed = 5)
  core <- with_totals[1:8, 1:8]
  reference <- quiet_moneca(moneca(with_totals))

  for (has_margins in list("auto", FALSE)) {
    result <- moneca_fast2(core, has_margins = has_margins)
    expect_moneca_identical(result, reference, info = "core matrix")
    expect_true(result$margins_added)
  }

  # Totals already present: "auto" leaves the matrix alone
  detected <- moneca_fast2(with_totals, has_margins = "auto")
  expect_false(detected$margins_added)
  expect_moneca_identical(detected, reference, info = "totals detected")
  expect_false(moneca_fast2(with_totals)$margins_added)

  # Same handling as moneca_fast(), which appends totals by default
  fast <- quiet_moneca(moneca_fast(
    core,
    reduce_density = FALSE,
    progress = FALSE
  ))
  expect_true(fast$margins_added)
  expect_moneca_identical(
    moneca_fast2(core, has_margins = FALSE),
    fast,
    info = "moneca_fast margins"
  )
})

test_that("has_margins = FALSE names the categories of an unnamed core", {
  core <- unname(generate_mobility_data(n_classes = 5, seed = 6)[1:5, 1:5])
  result <- moneca_fast2(core, has_margins = FALSE)
  expect_identical(
    rownames(result$mat.list[[1]]),
    c(paste0("Cat", 1:5), "Total")
  )
  expect_identical(
    colnames(result$mat.list[[1]]),
    rownames(result$mat.list[[1]])
  )
  expect_identical(dim(result$mat.list[[1]]), c(6L, 6L))
})

test_that("reduce_density = 'auto' matches moneca_fast defaults when dense", {
  mx <- generate_mobility_data(
    n_classes = 35,
    n_total = 50000,
    immobility_strength = 0.3,
    class_clustering = 0.2,
    noise_level = 0.5,
    seed = 9
  )
  expect_gt(mean(mx[1:35, 1:35] > 0), 0.7)

  reference <- quiet_moneca(moneca_fast(mx, progress = FALSE))
  result <- moneca_fast2(mx, reduce_density = "auto")

  expect_false(is.null(reference$density_reduction))
  expect_false(is.null(result$density_reduction))
  expect_moneca_identical(result, reference, info = "reduce_density auto")
  expect_equal(
    result$density_reduction,
    reference$density_reduction,
    tolerance = 1e-10
  )
  # mat.list aggregates the original counts, not the reduced ones
  expect_equal(result$mat.list[[1]], mx, tolerance = 1e-10)
  last <- result$mat.list[[length(result$mat.list)]]
  expect_equal(last[nrow(last), ncol(last)], mx[36, 36], tolerance = 1e-10)

  # The reduction changes the topology: without it the segments differ
  plain <- moneca_fast2(mx)
  expect_null(plain$density_reduction)
  expect_false(identical(plain$segment.list, result$segment.list))
})

test_that("reduce_density = 'auto' is inactive below the thresholds", {
  # Fewer than 30 categories
  small <- generate_mobility_data(n_classes = 10, seed = 2)
  auto_small <- moneca_fast2(small, reduce_density = "auto")
  expect_null(auto_small$density_reduction)
  expect_identical(auto_small, moneca_fast2(small))

  # 60 categories but fewer than 70% non-zero cells
  sparse <- get_large_test_data()
  expect_lt(mean(sparse[1:60, 1:60] > 0), 0.7)
  auto_sparse <- moneca_fast2(sparse, reduce_density = "auto")
  expect_null(auto_sparse$density_reduction)
  reference <- quiet_moneca(moneca_fast(sparse, progress = FALSE))
  expect_null(reference$density_reduction)
  expect_moneca_identical(auto_sparse, reference, info = "below density")
})

test_that("reduce_density = TRUE with density_params matches moneca_fast", {
  mx <- get_medium_large_test_data()
  params <- list(method = "svd", k = 5)
  reference <- quiet_moneca(moneca_fast(
    mx,
    reduce_density = TRUE,
    density_params = params,
    progress = FALSE
  ))
  result <- moneca_fast2(mx, reduce_density = TRUE, density_params = params)

  expect_moneca_identical(result, reference, info = "reduce_density TRUE")
  expect_identical(result$density_reduction$method, "svd")
  expect_equal(result$density_reduction$k, 5)
  expect_equal(
    result$density_reduction,
    reference$density_reduction,
    tolerance = 1e-10
  )
})

test_that("symmetric_method = 'min' with reduce_density = 'auto' matches moneca_fast", {
  mx <- generate_mobility_data(
    n_classes = 35,
    n_total = 50000,
    immobility_strength = 0.3,
    class_clustering = 0.2,
    noise_level = 0.5,
    seed = 9
  )
  reference <- quiet_moneca(moneca_fast(
    mx,
    symmetric_method = "min",
    progress = FALSE
  ))
  result <- moneca_fast2(
    mx,
    symmetric_method = "min",
    reduce_density = "auto"
  )

  expect_false(is.null(result$density_reduction))
  expect_moneca_identical(result, reference, info = "min + reduce_density")
  expect_equal(
    result$density_reduction,
    reference$density_reduction,
    tolerance = 1e-10
  )
  expect_identical(result$symmetric_method, "min")

  # Core matrix as input: the three options together
  core <- mx[1:35, 1:35]
  reference_core <- quiet_moneca(moneca_fast(
    core,
    symmetric_method = "min",
    progress = FALSE
  ))
  result_core <- moneca_fast2(
    core,
    has_margins = "auto",
    symmetric_method = "min",
    reduce_density = "auto"
  )
  expect_moneca_identical(result_core, reference_core, info = "three options")
  expect_identical(result_core$segment.list, result$segment.list)
})

# 8. Auto-tuning -----

test_that("auto_tune uses the tuned small.cell.reduction at every level", {
  skip_if(
    utils::packageVersion("testthat") < "3.2.0",
    "local_mocked_bindings() requires testthat >= 3.2.0"
  )
  # The tuner is replaced by a constant so that the path is fast and
  # deterministic: the result must equal an explicit small.cell.reduction.
  testthat::local_mocked_bindings(
    auto_tune_small_cell_reduction = function(...) list(optimal_value = 3),
    .package = "moneca"
  )
  mx <- small_integer_matrix(10, seed = 1, max_count = 6)

  for (method in c("sum", "min")) {
    tuned <- moneca_fast2(mx, auto_tune = TRUE, symmetric_method = method)
    explicit <- moneca_fast2(
      mx,
      small.cell.reduction = 3,
      symmetric_method = method
    )
    expect_identical(tuned$segment.list, explicit$segment.list)
    expect_equal(tuned$mat.list, explicit$mat.list, tolerance = 1e-10)
    # As moneca(): the stored value is the argument, not the tuned one
    expect_identical(tuned$small.cell.reduction, 0)
  }

  reference <- quiet_moneca(moneca(mx, auto_tune = TRUE))
  expect_moneca_identical(
    moneca_fast2(mx, auto_tune = TRUE),
    reference,
    info = "mocked auto_tune"
  )
  # The tuned value does change the segments of this matrix: the comparison
  # above would be vacuous otherwise
  expect_false(identical(
    moneca_fast2(mx, auto_tune = TRUE)$segment.list,
    moneca_fast2(mx)$segment.list
  ))
})

test_that("auto_tune matches moneca when both start from the same seed", {
  skip_on_cran()
  mx <- generate_mobility_data(n_classes = 4, seed = 1)

  # tune_method = "quality" on purpose. "performance" scores the candidates
  # on measured run time, so two calls from the same seed can select different
  # values, also between two runs of moneca(); "stability" takes about 13 s a
  # call on this matrix.
  set.seed(1)
  reference <- quiet_moneca(moneca(
    mx,
    segment.levels = 1,
    auto_tune = TRUE,
    tune_method = "quality"
  ))
  set.seed(1)
  result <- quiet_moneca(moneca_fast2(
    mx,
    segment.levels = 1,
    auto_tune = TRUE,
    tune_method = "quality"
  ))
  expect_moneca_identical(result, reference, info = "auto_tune, same seed")
})

# 9. Output structure and downstream functions -----

test_that("the output is a moneca object without segment_metadata", {
  mx <- generate_mobility_data(n_classes = 8, seed = 42)
  result <- moneca_fast2(mx)

  validate_moneca_object(result)
  expect_identical(class(result), "moneca")
  expect_identical(
    names(result),
    c(
      "segment.list",
      "mat.list",
      "small.cell.reduction",
      "margins_added",
      "density_reduction",
      "symmetric_method"
    )
  )
  expect_false("segment_metadata" %in% names(result))
  expect_null(result$segment_metadata)
  expect_identical(result$margins_added, FALSE)
  expect_null(result$density_reduction)
  expect_identical(result$symmetric_method, "sum")
  expect_identical(result$small.cell.reduction, 0)
  expect_identical(result$mat.list[[1]], mx)

  # First level: one singleton per category
  expect_identical(result$segment.list[[1]], as.list(1:8))
  expect_identical(
    moneca_fast2(mx, small.cell.reduction = 3)$small.cell.reduction,
    3
  )
  expect_output(print(result))
})

test_that("mode and delete.upper.tri have no effect, as in moneca", {
  mx <- generate_mobility_data(n_classes = 8, seed = 42)
  default <- moneca_fast2(mx)
  expect_identical(moneca_fast2(mx, mode = "Mutual"), default)
  expect_identical(moneca_fast2(mx, delete.upper.tri = FALSE), default)

  reference <- quiet_moneca(moneca(
    mx,
    mode = "Mutual",
    delete.upper.tri = FALSE
  ))
  expect_moneca_identical(default, reference, info = "mode ignored")
})

test_that("downstream functions give the results obtained from moneca", {
  mx <- generate_mobility_data(n_classes = 10, seed = 7)
  reference <- quiet_moneca(moneca(mx))
  result <- moneca_fast2(mx)

  expect_identical(segment.membership(result), segment.membership(reference))
  expect_equal(
    segment.membership.dataframe(result),
    segment.membership.dataframe(reference),
    tolerance = 1e-10
  )
  expect_equal(
    quiet_moneca(segment.quality(result)),
    quiet_moneca(segment.quality(reference)),
    tolerance = 1e-10
  )

  metadata <- moneca_segments(result)
  expect_s3_class(metadata, "moneca_segments")
  expect_equal(metadata, moneca_segments(reference), tolerance = 1e-10)

  expect_equal(
    quiet_moneca(segment.edges(result)),
    quiet_moneca(segment.edges(reference)),
    tolerance = 1e-10
  )
})

# 10. Input validation -----

test_that("moneca_fast2 rejects invalid mobility tables", {
  expect_error(moneca_fast2(), "square numeric matrix")
  expect_error(moneca_fast2(NULL), "square numeric matrix")
  expect_error(moneca_fast2("a"), "numeric matrix")
  expect_error(moneca_fast2(matrix(letters[1:9], 3)), "numeric matrix")
  expect_error(moneca_fast2(matrix(TRUE, 3, 3)), "numeric matrix")
  expect_error(moneca_fast2(list(1, "a")), "numeric matrix")
  expect_error(moneca_fast2(globalenv()), "convertible to a matrix")
  expect_error(
    moneca_fast2(matrix(1:6, 2, 3)),
    "must be square, got 2 rows and 3 columns"
  )
  expect_error(moneca_fast2(matrix(1:4, 2)), "at least 2 categories")
  expect_error(
    moneca_fast2(matrix(1, 1, 1), has_margins = FALSE),
    "at least 2 categories"
  )
})

test_that("moneca_fast2 rejects sparse matrices", {
  skip_if_not_installed("Matrix")
  mx <- generate_mobility_data(n_classes = 5, seed = 1)
  expect_error(
    moneca_fast2(Matrix::Matrix(mx, sparse = TRUE)),
    "does not support sparse matrices"
  )
})

test_that("moneca_fast2 rejects invalid arguments", {
  mx <- generate_mobility_data(n_classes = 5, seed = 1)

  expect_error(moneca_fast2(mx, segment.levels = 0), "at least 1")
  expect_error(moneca_fast2(mx, segment.levels = -2), "at least 1")
  expect_error(
    moneca_fast2(mx, segment.levels = NA),
    "segment.levels must be a single non-missing number"
  )
  expect_error(
    moneca_fast2(mx, segment.levels = "3"),
    "segment.levels must be a single non-missing number"
  )
  expect_error(
    moneca_fast2(mx, segment.levels = c(2, 3)),
    "segment.levels must be a single non-missing number"
  )
  expect_error(
    moneca_fast2(mx, cut.off = "a"),
    "cut.off must be a single non-missing number"
  )
  expect_error(
    moneca_fast2(mx, cut.off = NA_real_),
    "cut.off must be a single non-missing number"
  )
  expect_error(
    moneca_fast2(mx, small.cell.reduction = c(1, 2)),
    "small.cell.reduction must be a single non-missing number"
  )
  expect_error(
    moneca_fast2(mx, auto_tune = NA),
    "auto_tune must be TRUE or FALSE"
  )
  expect_error(
    moneca_fast2(mx, auto_tune = "yes"),
    "auto_tune must be TRUE or FALSE"
  )

  expect_error(
    moneca_fast2(mx, symmetric_method = "max"),
    "symmetric_method must be 'sum' or 'min', got: 'max'"
  )
  expect_error(
    moneca_fast2(mx, symmetric_method = c("sum", "min")),
    "symmetric_method must be 'sum' or 'min'"
  )
  expect_error(
    moneca_fast2(mx, symmetric_method = 1),
    "symmetric_method must be 'sum' or 'min'"
  )

  expect_error(
    moneca_fast2(mx, has_margins = "yes"),
    "has_margins must be TRUE, FALSE or \"auto\""
  )
  expect_error(
    moneca_fast2(mx, has_margins = NA),
    "has_margins must be TRUE, FALSE or \"auto\""
  )
  expect_error(
    moneca_fast2(mx, reduce_density = "always"),
    "reduce_density must be TRUE, FALSE or \"auto\""
  )
  expect_error(
    moneca_fast2(mx, reduce_density = 1),
    "reduce_density must be TRUE, FALSE or \"auto\""
  )
  expect_error(
    moneca_fast2(mx, density_params = 3),
    "density_params must be a list"
  )
})

test_that("a data frame is accepted and stored as a matrix", {
  mx <- generate_mobility_data(n_classes = 6, seed = 3)
  mx_df <- as.data.frame(mx)

  result <- moneca_fast2(mx_df)
  reference <- quiet_moneca(moneca(mx_df))

  expect_identical(result$segment.list, reference$segment.list)
  expect_identical(length(result$mat.list), length(reference$mat.list))
  for (k in seq_along(result$mat.list)[-1]) {
    expect_equal(
      result$mat.list[[k]],
      reference$mat.list[[k]],
      tolerance = 1e-10
    )
  }

  # Actual behaviour: moneca_fast2() converts the input, so mat.list[[1]] is
  # a matrix with the values of the data frame; moneca() stores the data
  # frame as given. The first element therefore differs in class only.
  expect_true(is.matrix(result$mat.list[[1]]))
  expect_equal(
    result$mat.list[[1]],
    as.matrix(reference$mat.list[[1]]),
    tolerance = 1e-10
  )
  expect_equal(result, moneca_fast2(mx), tolerance = 1e-10)
})

# 11. Real matrix from the data lake -----

test_that("moneca_fast2 matches the references on the real 127x127 matrix", {
  skip_on_cran()
  # The skip declares the missing precondition (helper-lake-fixture.R)
  skip_if(!lake_fixture_available(), lake_fixture_reason())

  mx_raw <- load_lake_profession_matrix()
  n <- nrow(mx_raw)
  # The lake matrix has 130 professions and no totals. Drop the 3 trailing
  # armed-forces rows, as test-21 does, then append the totals: moneca()
  # always reads the last row/column as totals.
  core <- mx_raw[1:(n - 3), 1:(n - 3)]
  expect_identical(dim(core), c(127L, 127L))
  mx <- add_test_margins(core)
  validate_mobility_matrix(mx)

  # Maximal cliques only: all cliques exceed the available memory here
  reference <- quiet_moneca(moneca(
    mx,
    segment.levels = 3,
    use_maximal_cliques = TRUE
  ))
  result <- moneca_fast2(mx, segment.levels = 3)
  expect_moneca_identical(result, reference, info = "real matrix vs moneca")
  expect_gt(length(result$segment.list[[2]]), 1)

  from_core <- moneca_fast2(core, has_margins = FALSE, segment.levels = 3)
  expect_identical(from_core$segment.list, result$segment.list)

  # Dense real data: moneca_fast() applies density reduction by default
  reference_fast <- quiet_moneca(moneca_fast(
    core,
    segment.levels = 3,
    progress = FALSE
  ))
  result_reduced <- moneca_fast2(
    core,
    segment.levels = 3,
    has_margins = "auto",
    reduce_density = "auto"
  )
  expect_false(is.null(reference_fast$density_reduction))
  expect_moneca_identical(
    result_reduced,
    reference_fast,
    info = "real matrix vs moneca_fast"
  )
  expect_equal(
    result_reduced$density_reduction,
    reference_fast$density_reduction,
    tolerance = 1e-10
  )
})
