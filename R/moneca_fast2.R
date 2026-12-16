# moneca_fast2(): clique-free implementation of the moneca() segmentation.
#
# The clique test of find.segments() ("is the candidate set contained in a
# clique of the graph?") is equivalent to "is the candidate set a complete
# subgraph?". Because every group built by the merge loop is already a clique,
# the test on the union of two groups reduces to checking that all cross pairs
# are adjacent. No clique enumeration and no igraph call are needed.

# 1. Weight matrix without garbage collection -----

#' Relative Risk Matrix Without Forced Garbage Collection
#'
#' Internal counterpart of \code{\link{weight.matrix}} that performs the same
#' operations in the same order but skips the explicit \code{gc()} call, which
#' dominates the run time on small and medium matrices. The result is
#' bit-identical to \code{weight.matrix()} for the same arguments. Auto-tuning
#' is not handled here: callers delegate to \code{weight.matrix()} in that case.
#'
#' @param mx Square numeric matrix with totals in the last row/column.
#' @param cut.off Numeric threshold; weights below it are set to \code{NA}.
#' @param symmetric Logical; if \code{TRUE} the matrix is symmetrized as
#'   \code{w + t(w)}.
#' @param diagonal If \code{NULL} the diagonal is set to \code{NA}.
#' @param small.cell.reduction Cells below this count are set to 0 before the
#'   relative risks are computed.
#'
#' @return Numeric matrix of relative risks, as \code{weight.matrix()}.
#' @keywords internal
#' @noRd
weight_matrix_nogc <- function(
  mx,
  cut.off = 1,
  symmetric = TRUE,
  diagonal = NULL,
  small.cell.reduction = 0
) {
  if (is.null(mx)) {
    stop("Input cannot be NULL")
  }
  if (!is.matrix(mx)) {
    mx <- tryCatch(
      as.matrix(mx),
      error = function(e) {
        stop("Input must be convertible to a matrix: ", e$message)
      }
    )
  }
  l <- nrow(mx)
  if (l < 2) {
    stop("Matrix must have at least 2 rows and columns")
  }
  if (nrow(mx) != ncol(mx)) {
    stop("Matrix must be square (same number of rows and columns)")
  }

  # Same expressions as weight.matrix(), in the same order
  o.r.s <- mx[-l, l]
  o.c.s <- mx[l, -l]
  total.total <- mx[l, l]
  total.mobility <- sum(mx[-l, -l])

  mx.1_exp <- (o.r.s / total.total) %*% t(o.c.s / total.total) * total.mobility

  mx.1i <- mx[-l, -l]
  if (small.cell.reduction > 0) {
    mx.1i[mx.1i < small.cell.reduction] <- 0
  }
  mx.1i <- mx.1i / mx.1_exp

  if (identical(symmetric, TRUE)) {
    mx.1i <- mx.1i + t(mx.1i)
  }

  mx.1i[mx.1i < cut.off] <- NA
  if (is.null(diagonal)) {
    diag(mx.1i) <- NA
  }

  mx.1i
}

# Weight matrix of one segmentation level. Mirrors make.segments() of moneca()
# for symmetric_method = "sum" and make.segments.fast() of moneca_fast() for
# symmetric_method = "min".
.mf2_level_weights <- function(
  mx,
  cut.off,
  small.cell.reduction,
  symmetric_method,
  auto_tune,
  tune_method,
  tune_verbose
) {
  if (identical(symmetric_method, "min")) {
    if (auto_tune) {
      w <- weight.matrix(
        mx,
        cut.off = 0,
        symmetric = FALSE,
        small.cell.reduction = small.cell.reduction,
        auto_tune = auto_tune,
        tune_method = tune_method,
        tune_verbose = tune_verbose
      )
    } else {
      w <- weight_matrix_nogc(
        mx,
        cut.off = 0,
        symmetric = FALSE,
        small.cell.reduction = small.cell.reduction
      )
    }
    w <- pmin(w, t(w)) * 2
    w[w < cut.off] <- NA
    diag(w) <- NA
    return(w)
  }

  if (auto_tune) {
    return(weight.matrix(
      mx,
      cut.off,
      small.cell.reduction = small.cell.reduction,
      auto_tune = auto_tune,
      tune_method = tune_method,
      tune_verbose = tune_verbose
    ))
  }
  weight_matrix_nogc(mx, cut.off, small.cell.reduction = small.cell.reduction)
}

# 2. Clique-free segmentation of one level -----

# Adjacency of the graph that moneca() builds from the weight matrix: NA and
# NaN become 0 and an edge exists wherever the weight is non-zero. Weights
# exactly equal to cut.off are therefore edges, although the merge loop does
# not process them; Inf is an edge; NaN is not.
.mf2_adjacency <- function(w) {
  adj <- !is.na(w) & w != 0
  diag(adj) <- FALSE
  adj
}

# Edges processed by the merge loop: lower triangle, weight > cut.off, in
# decreasing order of weight. Ties keep the column-major order of
# which(arr.ind = TRUE), as in find.segments().
.mf2_sorted_edges <- function(w, cut.off) {
  w[upper.tri(w)] <- NA
  edge_idx <- which(!is.na(w) & w > cut.off, arr.ind = TRUE)
  if (nrow(edge_idx) == 0L) {
    return(NULL)
  }
  edge_order <- order(w[edge_idx], decreasing = TRUE)
  edge_idx[edge_order, , drop = FALSE]
}

# Merge loop. group[v] is the id of the group of node v (the rank of the edge
# that created the group) or 0 for a free node; members[[g]] holds the nodes of
# group g. Two groups merge when all their cross pairs are adjacent; the larger
# group keeps its id and, on equal size, the smaller id wins.
.mf2_merge <- function(sorted_edges, adj, n) {
  n_edges <- nrow(sorted_edges)
  edge_row <- sorted_edges[, 1L]
  edge_col <- sorted_edges[, 2L]
  group <- numeric(n)
  members <- vector("list", n_edges)

  for (i in seq_len(n_edges)) {
    a <- edge_row[i]
    b <- edge_col[i]
    ga <- group[a]
    gb <- group[b]

    # Both nodes free: a new group is created without any test
    if (ga == 0 && gb == 0) {
      group[c(a, b)] <- i
      members[[i]] <- c(a, b)
      next
    }
    # Already in the same group: nothing changes
    if (ga == gb) {
      next
    }

    nodes_a <- if (ga == 0) a else members[[ga]]
    nodes_b <- if (gb == 0) b else members[[gb]]

    if (!all(adj[nodes_a, nodes_b])) {
      next
    }

    # A free node counts as size 0, as in the reference implementation
    size_a <- if (ga == 0) 0L else length(nodes_a)
    size_b <- if (gb == 0) 0L else length(nodes_b)
    if (size_a > size_b || (size_a == size_b && ga < gb)) {
      win <- ga
      lose <- gb
    } else {
      win <- gb
      lose <- ga
    }
    merged <- c(nodes_a, nodes_b)
    group[merged] <- win
    members[[win]] <- merged
    if (lose != 0) {
      members[lose] <- list(NULL)
    }
  }

  group
}

# Closing step, as the tail of find.segments(): free nodes become singleton
# groups, group ids are relabelled 1..k in increasing order of id.
.mf2_finalize <- function(group, w) {
  names(group) <- rownames(w)
  is_free <- group == 0
  n_free <- sum(is_free)
  if (n_free > 0L) {
    group[is_free] <- seq_len(n_free) + max(group)
  }
  membership <- as.factor(group)
  levels(membership) <- seq_len(nlevels(membership))

  lev <- levels(membership)
  cliques <- vector("list", length(lev))
  for (i in seq_along(lev)) {
    cliques[[i]] <- which(membership == lev[i])
  }
  list(membership = membership, cliques = cliques)
}

# Segments of one level from its weight matrix
.mf2_find_segments <- function(w, cut.off) {
  n <- nrow(w)
  sorted_edges <- .mf2_sorted_edges(w, cut.off)
  if (is.null(sorted_edges)) {
    # No edge above the cut-off: find.segments() returns a single segment
    return(list(membership = as.factor(rep(1, n)), cliques = list(1:n)))
  }
  group <- .mf2_merge(sorted_edges, .mf2_adjacency(w), n)
  .mf2_finalize(group, w)
}

# 3. Level bookkeeping -----

# Aggregation of a mobility table by segments; same as segment.matrix() of
# moneca(). The totals row/column forms its own group.
.mf2_segment_matrix <- function(mx, segments) {
  groups <- c(segments$membership, length(segments$membership) + 1)
  mx_r <- rowsum(mx, groups)
  t(rowsum(t(mx_r), groups))
}

# Maps the segments of a level down to the indices of the level below
.mf2_level_down <- function(level_current, level_below) {
  level_current <- level_current[lengths(level_current) > 1]
  ud <- list()
  for (i in seq_along(level_current)) {
    ud[[i]] <- unlist(level_below[level_current[[i]]])
  }
  ud
}

# Builds segment.list from the per-level results; same as create.segments()
# of moneca().
.mf2_create_segments <- function(out_put, mx, segment.levels) {
  seg_list <- list()
  seg_list[[1]] <- as.list(1:(nrow(mx) - 1))

  level_current <- out_put[[1]]$segments$cliques
  seg_list[[2]] <- level_current[lengths(level_current) > 1]

  actual_levels <- min(segment.levels, length(out_put))
  if (actual_levels > 1) {
    for (n in 2:actual_levels) {
      level_current <- out_put[[n]]$segments$cliques
      for (below in (n - 1):1) {
        level_current <- .mf2_level_down(
          level_current,
          out_put[[below]]$segments$cliques
        )
      }
      if (length(level_current) > 0) {
        seg_list[[n + 1]] <- level_current
      }
    }
  }
  seg_list
}

# 4. Margins -----

# TRUE when the last row/column hold the totals of the core matrix; same rule
# as the detection in moneca_fast() (dense input only).
.mf2_detect_margins <- function(mx) {
  n <- nrow(mx)
  if (n < 3 || nrow(mx) != ncol(mx)) {
    return(FALSE)
  }
  core <- mx[1:(n - 1), 1:(n - 1)]
  tol <- max(sum(core) * 1e-6, 1)
  last_row_matches <- all(
    abs(as.numeric(mx[n, 1:(n - 1)]) - colSums(core)) < tol
  )
  last_col_matches <- all(
    abs(as.numeric(mx[1:(n - 1), n]) - rowSums(core)) < tol
  )
  corner_matches <- abs(as.numeric(mx[n, n]) - sum(core)) < tol
  last_row_matches && last_col_matches && corner_matches
}

# Appends the totals row/column to a core matrix; same as moneca_fast()
.mf2_add_margins <- function(core) {
  rs <- rowSums(core)
  cs <- colSums(core)
  gt <- sum(core)
  cat_names <- rownames(core)
  if (is.null(cat_names)) {
    cat_names <- paste0("Cat", seq_len(nrow(core)))
  }
  full_names <- c(cat_names, "Total")
  mx <- rbind(cbind(core, rs), c(cs, gt))
  rownames(mx) <- full_names
  colnames(mx) <- full_names
  mx
}

# 5. Input validation -----

.mf2_check_flag <- function(x, name, allowed_string) {
  ok <- identical(x, TRUE) ||
    identical(x, FALSE) ||
    identical(x, allowed_string)
  if (!ok) {
    stop(
      name,
      " must be TRUE, FALSE or \"",
      allowed_string,
      "\"",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

.mf2_check_number <- function(x, name) {
  if (!is.numeric(x) || length(x) != 1L || is.na(x)) {
    stop(name, " must be a single non-missing number", call. = FALSE)
  }
  invisible(TRUE)
}

# 6. Exported function -----

#' Clique-Free moneca - Fast Mobility Network Clustering Analysis
#'
#' Performs the hierarchical segmentation of \code{\link{moneca}} without
#' enumerating the cliques of the mobility network. With default arguments the
#' result has the same \code{segment.list} and \code{mat.list} as
#' \code{moneca()}, at a fraction of the run time and memory of
#' \code{moneca()} and \code{\link{moneca_fast}}. The implementation is pure R
#' and does not call igraph.
#'
#' @param mx A mobility table (square numeric matrix). By default the last
#'   row/column must hold the row and column totals, as in \code{moneca()};
#'   see \code{has_margins}. Row names should identify the categories. Data
#'   frames are converted with \code{as.matrix()}.
#' @param segment.levels Integer specifying the number of hierarchical
#'   segmentation levels to compute. Default is 3. Fewer levels are returned
#'   when no further segmentation is possible.
#' @param cut.off Numeric threshold for the minimum relative risk to be
#'   considered a significant tie. Default is 1.
#' @param mode Character string specifying edge mode. Accepted for
#'   compatibility with \code{moneca()}, where it has no effect: the symmetric
#'   mode is always used.
#' @param delete.upper.tri Logical. Accepted for compatibility with
#'   \code{moneca()}, where it has no effect: only the lower triangle of the
#'   weight matrix is always used.
#' @param small.cell.reduction Numeric value to handle small cell counts. Cells
#'   with counts below this threshold are set to 0 before the relative risks
#'   are computed. Default is 0 (no reduction).
#' @param auto_tune Logical indicating whether to tune
#'   \code{small.cell.reduction} automatically at each level. When \code{TRUE}
#'   the weight matrix is computed by \code{\link{weight.matrix}}, as in
#'   \code{moneca()}; this path is not optimized. Auto-tuning draws random
#'   numbers, so the result depends on the state of the random number
#'   generator: parity with \code{moneca(auto_tune = TRUE)} holds only when
#'   both calls start from the same seed. Parity does not hold with
#'   \code{tune_method = "performance"} even from the same seed: that method
#'   selects the candidate from run times measured on the current machine, so
#'   the selection can differ between two calls of the same function. Default
#'   is \code{FALSE}.
#' @param tune_method Character string specifying the auto-tuning method when
#'   \code{auto_tune = TRUE}: \code{"stability"} (default), \code{"quality"} or
#'   \code{"performance"}. See \code{\link{auto_tune_small_cell_reduction}}.
#' @param tune_verbose Logical indicating whether to print messages during
#'   auto-tuning. Default is \code{FALSE}.
#' @param use_maximal_cliques Accepted for compatibility with \code{moneca()}
#'   and \code{moneca_fast()}; it has no effect. No cliques are enumerated, and
#'   the result is the one \code{moneca()} returns with either setting.
#' @param has_margins Controls whether \code{mx} includes the totals
#'   row/column.
#'   \itemize{
#'     \item \code{TRUE} (default): the last row/column hold the totals, as
#'       \code{moneca()} assumes.
#'     \item \code{FALSE}: \code{mx} is a core matrix; totals are appended.
#'     \item \code{"auto"}: totals are appended unless the last row/column
#'       already match the row/column sums of the core matrix.
#'   }
#' @param reduce_density Controls density reduction preprocessing with
#'   \code{\link{reduce_density}}.
#'   \itemize{
#'     \item \code{FALSE} (default): no density reduction.
#'     \item \code{TRUE}: always apply density reduction.
#'     \item \code{"auto"}: apply it when the matrix has 30 or more categories
#'       and more than 70\% of the core cells are non-zero, as
#'       \code{moneca_fast()} does by default.
#'   }
#' @param density_params Named list of additional arguments passed to
#'   \code{\link{reduce_density}}, for example
#'   \code{list(method = "nmf", normalization = "ppmi", k = 20)}.
#'   \code{verbose} defaults to \code{FALSE}.
#' @param symmetric_method Character string controlling how the relative risk
#'   matrix is symmetrized.
#'   \itemize{
#'     \item \code{"sum"} (default): \code{w + t(w)}, as in \code{moneca()}.
#'     \item \code{"min"}: min-reciprocity, \code{pmin(w, t(w)) * 2}, as in
#'       \code{moneca_fast(symmetric_method = "min")}.
#'   }
#'
#' @return An object of class \code{"moneca"} containing:
#'   \describe{
#'     \item{segment.list}{A list of segment memberships for each hierarchical
#'       level. Each element is a list of vectors containing the original row
#'       indices.}
#'     \item{mat.list}{A list of aggregated mobility matrices for each level.
#'       The first element is \code{mx} (with totals).}
#'     \item{small.cell.reduction}{The small cell reduction parameter used.}
#'     \item{margins_added}{Logical indicating whether totals were appended.}
#'     \item{density_reduction}{\code{NULL} if no density reduction was
#'       applied, otherwise a list with the metadata of the reduction.}
#'     \item{symmetric_method}{The symmetrization method used.}
#'   }
#'   Unlike \code{moneca_fast()}, the object does not carry a
#'   \code{segment_metadata} element: downstream functions compute it on
#'   demand with \code{\link{moneca_segments}}, as they do for \code{moneca()}
#'   objects.
#'
#' @details
#' \strong{Algorithm.} At each level \code{moneca()} builds an undirected
#' graph from the relative risk matrix, enumerates its cliques and merges two
#' groups of categories when their union is contained in a clique. A set of
#' nodes is contained in a clique exactly when it is a complete subgraph, and
#' the groups built by the merge loop are always complete subgraphs. The test
#' therefore reduces to checking that every pair made of one node from each
#' group is adjacent. \code{moneca_fast2()} applies this check directly on a
#' logical adjacency matrix, so the cost of clique enumeration, which grows
#' exponentially on dense graphs, disappears. Edges are processed in the same
#' order and with the same tie-breaking rules as in \code{moneca()}. The
#' relative risks are computed with the same operations as
#' \code{\link{weight.matrix}}, without its forced garbage collection.
#'
#' \strong{Parity with \code{moneca()}.} With \code{has_margins = TRUE},
#' \code{reduce_density = FALSE} and \code{symmetric_method = "sum"} (the
#' defaults) the function returns the same \code{segment.list} and
#' \code{mat.list} as \code{moneca()} called with the same \code{mx},
#' \code{segment.levels}, \code{cut.off} and \code{small.cell.reduction},
#' whatever the value of \code{use_maximal_cliques}. The number of levels and
#' the stopping rule follow \code{moneca()}: when a single segment remains,
#' \code{mat.list} has the same length as in \code{moneca()}, which is one
#' element more than \code{moneca_fast()} returns when the single segment
#' appears at the first level.
#'
#' \strong{Options that break parity.} \code{symmetric_method = "min"} and
#' \code{reduce_density = TRUE} or \code{"auto"} change the topology on
#' purpose and reproduce the corresponding options of \code{moneca_fast()}.
#' When density reduction is active the reduced matrix determines which
#' categories group together, while \code{mat.list} always aggregates the
#' original counts. \code{has_margins = FALSE} or \code{"auto"} changes the
#' input that is analysed, not the algorithm: the result equals
#' \code{moneca()} run on the matrix with totals appended.
#'
#' \strong{Unsupported options.} The \code{moneca_fast()} arguments
#' \code{max.clique.size}, \code{use.sparse}, \code{min.density},
#' \code{isolates} and \code{progress} are not available, and sparse
#' (\code{Matrix}) input is rejected. Use \code{moneca_fast()} when these are
#' needed.
#'
#' @examples
#' # Generate synthetic mobility data
#' mobility_data <- generate_mobility_data(n_classes = 8, seed = 42)
#'
#' # Clique-free segmentation
#' seg <- moneca_fast2(mobility_data, segment.levels = 3)
#' print(seg)
#'
#' # Same segments as the reference implementation
#' seg_ref <- moneca(mobility_data, segment.levels = 3)
#' identical(seg$segment.list, seg_ref$segment.list)
#'
#' # Core matrix without totals, min-reciprocity symmetrization
#' core <- mobility_data[1:8, 1:8]
#' seg_min <- moneca_fast2(core, has_margins = FALSE, symmetric_method = "min")
#' segment.membership(seg_min)
#'
#' @seealso \code{\link{moneca}} for the reference implementation,
#'   \code{\link{moneca_fast}} for the clique-based implementation with sparse
#'   matrix support, \code{\link{weight.matrix}} for the relative risks,
#'   \code{\link{reduce_density}} for density reduction,
#'   \code{\link{segment.membership}} and \code{\link{plot_moneca_ggraph}} for
#'   working with the result.
#'
#' @export
moneca_fast2 <- function(
  mx,
  segment.levels = 3,
  cut.off = 1,
  mode = "symmetric",
  delete.upper.tri = TRUE,
  small.cell.reduction = 0,
  auto_tune = FALSE,
  tune_method = "stability",
  tune_verbose = FALSE,
  use_maximal_cliques = FALSE,
  has_margins = TRUE,
  reduce_density = FALSE,
  density_params = list(),
  symmetric_method = "sum"
) {
  # 6.1 Validation -----
  if (missing(mx) || is.null(mx)) {
    stop("mx must be a square numeric matrix", call. = FALSE)
  }
  if (inherits(mx, "sparseMatrix")) {
    stop(
      "moneca_fast2() does not support sparse matrices; ",
      "use moneca_fast() or convert with as.matrix()",
      call. = FALSE
    )
  }
  if (!is.matrix(mx)) {
    mx <- tryCatch(
      as.matrix(mx),
      error = function(e) {
        stop("mx must be convertible to a matrix: ", e$message, call. = FALSE)
      }
    )
  }
  if (!is.numeric(mx)) {
    stop("mx must be a numeric matrix", call. = FALSE)
  }
  if (nrow(mx) != ncol(mx)) {
    stop(
      "mx must be square, got ",
      nrow(mx),
      " rows and ",
      ncol(mx),
      " columns",
      call. = FALSE
    )
  }

  .mf2_check_number(segment.levels, "segment.levels")
  if (segment.levels < 1) {
    stop("segment.levels must be at least 1", call. = FALSE)
  }
  .mf2_check_number(cut.off, "cut.off")
  .mf2_check_number(small.cell.reduction, "small.cell.reduction")
  if (!identical(auto_tune, TRUE) && !identical(auto_tune, FALSE)) {
    stop("auto_tune must be TRUE or FALSE", call. = FALSE)
  }
  if (
    !is.character(symmetric_method) ||
      length(symmetric_method) != 1L ||
      !symmetric_method %in% c("sum", "min")
  ) {
    stop(
      "symmetric_method must be 'sum' or 'min', got: '",
      paste(format(symmetric_method), collapse = ", "),
      "'",
      call. = FALSE
    )
  }
  .mf2_check_flag(has_margins, "has_margins", "auto")
  .mf2_check_flag(reduce_density, "reduce_density", "auto")
  if (!is.list(density_params)) {
    stop("density_params must be a list", call. = FALSE)
  }

  # 6.2 Margins -----
  margins_added <- FALSE
  needs_margins <- identical(has_margins, FALSE) ||
    (identical(has_margins, "auto") && !.mf2_detect_margins(mx))
  if (needs_margins) {
    mx <- .mf2_add_margins(mx)
    margins_added <- TRUE
  }
  if (nrow(mx) < 3) {
    stop(
      "mx must have at least 2 categories in addition to the totals ",
      "row/column",
      call. = FALSE
    )
  }

  # 6.3 Density reduction -----
  density_reduction_info <- NULL
  mx_topo <- NULL

  apply_reduction <- identical(reduce_density, TRUE)
  if (identical(reduce_density, "auto")) {
    n_categories <- nrow(mx) - 1
    if (n_categories >= 30) {
      core_check <- mx[1:n_categories, 1:n_categories]
      count_density <- sum(core_check > 0) / (n_categories * n_categories)
      apply_reduction <- count_density > 0.7
    }
  }

  if (apply_reduction) {
    rd_args <- c(list(mx = mx), density_params)
    if (is.null(rd_args$verbose)) {
      rd_args$verbose <- FALSE
    }
    # The argument 'reduce_density' shadows the function of the same name
    reduce_density_fn <- get(
      "reduce_density",
      envir = parent.env(environment()),
      mode = "function"
    )
    reduced_mx <- do.call(reduce_density_fn, rd_args)

    density_reduction_info <- list(
      method = attr(reduced_mx, "method"),
      normalization = attr(reduced_mx, "normalization"),
      k = attr(reduced_mx, "k"),
      variance_explained = attr(reduced_mx, "variance_explained"),
      filter_quantile = attr(reduced_mx, "filter_quantile"),
      original_total = attr(reduced_mx, "original_total"),
      reduced_total = attr(reduced_mx, "reduced_total")
    )

    # Topology matrix: the reduced counts without the class and metadata
    mx_topo <- unclass(reduced_mx)
    for (nm in c(
      "method",
      "normalization",
      "k",
      "variance_explained",
      "filter_quantile",
      "threshold_applied",
      "original_dims",
      "original_total",
      "reduced_total"
    )) {
      attr(mx_topo, nm) <- NULL
    }
  }

  # 6.4 Segmentation -----
  level_segments <- function(m) {
    w <- .mf2_level_weights(
      m,
      cut.off = cut.off,
      small.cell.reduction = small.cell.reduction,
      symmetric_method = symmetric_method,
      auto_tune = auto_tune,
      tune_method = tune_method,
      tune_verbose = tune_verbose
    )
    .mf2_find_segments(w, cut.off)
  }

  # mat.list always aggregates the original counts; the reduced matrix, when
  # present, is aggregated in parallel and used for the topology only.
  mat.list <- list()
  mat.list[[1]] <- mx
  segments <- level_segments(if (is.null(mx_topo)) mx else mx_topo)
  mx.2g <- .mf2_segment_matrix(mx, segments)
  topo.2g <- if (is.null(mx_topo)) {
    NULL
  } else {
    .mf2_segment_matrix(mx_topo, segments)
  }
  mat.list[[2]] <- mx.2g
  out_put <- list()
  out_put[[1]] <- list(segments = segments, mat = mx.2g)

  # Level structure and stopping rule of moneca(): the single-segment check is
  # made after each level from the second onwards.
  if (segment.levels > 1) {
    for (i in 2:segment.levels) {
      segments <- level_segments(if (is.null(topo.2g)) mx.2g else topo.2g)
      mx.2g <- .mf2_segment_matrix(mx.2g, segments)
      if (!is.null(topo.2g)) {
        topo.2g <- .mf2_segment_matrix(topo.2g, segments)
      }
      mat.list[[i + 1]] <- mx.2g
      out_put[[i]] <- list(segments = segments, mat = mx.2g)
      if (length(segments$cliques) <= 1) {
        break
      }
    }
  }

  # 6.5 Output -----
  out <- list(
    segment.list = .mf2_create_segments(out_put, mx, segment.levels),
    mat.list = mat.list,
    small.cell.reduction = small.cell.reduction,
    margins_added = margins_added,
    density_reduction = density_reduction_info,
    symmetric_method = symmetric_method
  )
  class(out) <- "moneca"
  out
}
