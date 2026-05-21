# Label-Mobility Detection and Merging
#
# Tools for distinguishing real professional mobility from "label mobility"
# (the same worker recoded under different occupational codes without any
# real change in work content). The detection step is a post-processor on
# the raw asymmetric relative-risk matrix; the merge step collapses pairs
# flagged by the user into super-codes for downstream clustering.

# 1. detect_label_twins -----

#' Detect Candidate Label-Twin Code Pairs
#'
#' Scores every pair `(i, j)` of observed codes for the joint signature of
#' label mobility: high bidirectional relative risk, low directional
#' asymmetry, and (optionally) a shared position in a code hierarchy.
#' Returns the ranked pairs as a `data.frame` for downstream merging or
#' inspection.
#'
#' @param x Either a mobility matrix in moneca format (square, with the
#'   final row and column carrying margins) or a `moneca` object as
#'   returned by [moneca()] or [moneca_fast()]. For a `moneca` object the
#'   underlying matrix `x$mat.list[[1]]` is used.
#' @param hierarchy Optional named character vector mapping each observed
#'   code (names) to its parent in an external hierarchy (values). For
#'   example, a 2-digit CP2011 parent for each 3-digit code. When supplied,
#'   pairs that share a parent receive a hierarchy bonus on their twin
#'   score.
#' @param hierarchy_bonus Numeric multiplier applied to `twin_score` when
#'   both codes of a pair share the same parent in `hierarchy`. Default
#'   `1.5`.
#' @param reciprocity_min Minimum value of `pmin(RR_ij, RR_ji)` for a pair
#'   to be retained (default `NULL`, treated as `1.0`, i.e. both directions
#'   stronger than expected by chance).
#' @param asymmetry_max Maximum value of the pairwise asymmetry
#'   `|RR_ij - RR_ji| / (RR_ij + RR_ji)` for a pair to be retained. Default
#'   `0.3`.
#' @param score_threshold Optional minimum `twin_score`. If `NULL`, all
#'   pairs that pass the `reciprocity_min` and `asymmetry_max` filters are
#'   returned.
#'
#' @return A `data.frame` sorted by `twin_score` (descending) with columns:
#'   \describe{
#'     \item{from, to}{Names of the two observed codes (`from` < `to`
#'       lexicographically by row-major index in the original matrix).}
#'     \item{rr_ij, rr_ji}{Asymmetric relative risks from [weight.matrix()]
#'       with `symmetric = FALSE` and `cut.off = 0`.}
#'     \item{asym}{Pairwise asymmetry in `[0, 1]`.}
#'     \item{reciprocity}{`pmin(rr_ij, rr_ji)`.}
#'     \item{hierarchy_match}{`TRUE` when both codes share a parent in
#'       `hierarchy`, `FALSE` otherwise, or `NA` when `hierarchy` is
#'       `NULL`.}
#'     \item{twin_score}{Composite score; see Details.}
#'   }
#'   The input parameters are carried in `attr(., "params")`.
#'
#' @details
#' For every pair `(i, j)` with `i < j` the function computes:
#'
#' \deqn{\text{reciprocity}_{ij} = \min(RR_{ij}, RR_{ji})}
#' \deqn{\text{asym}_{ij} = \frac{|RR_{ij} - RR_{ji}|}{RR_{ij} + RR_{ji}}}
#' \deqn{\text{twin\_score}_{ij} = \text{reciprocity}_{ij} \cdot
#'   (1 - \text{asym}_{ij}) \cdot \text{hierarchy\_factor}_{ij}}
#'
#' where `hierarchy_factor` equals `hierarchy_bonus` when both codes share a
#' parent in `hierarchy` and `1` otherwise (or always `1` when `hierarchy`
#' is `NULL`). The score is therefore high when both directions are strong
#' and balanced, and is boosted when external evidence (the code
#' hierarchy) suggests the two codes are close.
#'
#' Pairs with `pmin(RR_ij, RR_ji) < reciprocity_min` or with
#' `asym > asymmetry_max` are dropped. `RR` values that come back as `NA`
#' from [weight.matrix()] (e.g. the masked diagonal) are treated as `0` and
#' will normally fail the reciprocity floor.
#'
#' @examples
#' set.seed(1)
#' mob <- generate_mobility_data(
#'   n_classes = 4,
#'   n_total = 2000,
#'   seed = 1,
#'   emission_noise = list(
#'     n_labels_per_class = 2,
#'     emission_strength = 0.25,
#'     twin_naming = "suffix"
#'   )
#' )
#' twins <- detect_label_twins(mob, reciprocity_min = 1, asymmetry_max = 0.5)
#' head(twins)
#'
#' @seealso [compute_asymmetry_scores()] for the underlying asymmetry
#'   measure, [weight.matrix()] for the relative-risk construction,
#'   [generate_mobility_data()] for synthetic data with planted label
#'   noise, [merge_label_twins()] for collapsing detected pairs.
#'
#' @export
detect_label_twins <- function(
  x,
  hierarchy = NULL,
  hierarchy_bonus = 1.5,
  reciprocity_min = NULL,
  asymmetry_max = 0.3,
  score_threshold = NULL
) {
  # Input handling: accept either a moneca object or a raw matrix
  if (inherits(x, "moneca")) {
    mat <- x$mat.list[[1L]]
  } else {
    mat <- x
  }
  if (!is.matrix(mat)) {
    stop(
      "'x' must be a moneca object or a mobility matrix.",
      call. = FALSE
    )
  }
  if (nrow(mat) != ncol(mat)) {
    stop("Mobility matrix must be square (with margins).", call. = FALSE)
  }
  if (nrow(mat) < 3L) {
    stop(
      "Mobility matrix must have at least 2 categories plus margins.",
      call. = FALSE
    )
  }

  if (!is.numeric(hierarchy_bonus) || length(hierarchy_bonus) != 1L) {
    stop("'hierarchy_bonus' must be a single numeric value.", call. = FALSE)
  }
  if (
    !is.numeric(asymmetry_max) ||
      length(asymmetry_max) != 1L ||
      asymmetry_max < 0 ||
      asymmetry_max > 1
  ) {
    stop(
      "'asymmetry_max' must be a single numeric value in [0, 1].",
      call. = FALSE
    )
  }
  if (is.null(reciprocity_min)) {
    reciprocity_min <- 1
  }
  if (
    !is.numeric(reciprocity_min) ||
      length(reciprocity_min) != 1L ||
      reciprocity_min < 0
  ) {
    stop(
      "'reciprocity_min' must be NULL or a single non-negative number.",
      call. = FALSE
    )
  }
  if (
    !is.null(score_threshold) &&
      (!is.numeric(score_threshold) || length(score_threshold) != 1L)
  ) {
    stop(
      "'score_threshold' must be NULL or a single numeric value.",
      call. = FALSE
    )
  }
  if (!is.null(hierarchy)) {
    if (!is.character(hierarchy) || is.null(names(hierarchy))) {
      stop(
        "'hierarchy' must be a named character vector (names = code, ",
        "value = parent).",
        call. = FALSE
      )
    }
  }

  # Asymmetric RR matrix (raw, all values retained)
  rr_asym <- weight.matrix(mat, cut.off = 0, symmetric = FALSE)

  # Reuse the internal pairwise builder from directed_analysis.R
  pw <- .pairwise_asymmetry(rr_asym)

  if (nrow(pw) == 0L) {
    out <- data.frame(
      from = character(0),
      to = character(0),
      rr_ij = numeric(0),
      rr_ji = numeric(0),
      asym = numeric(0),
      reciprocity = numeric(0),
      hierarchy_match = logical(0),
      twin_score = numeric(0),
      stringsAsFactors = FALSE
    )
    attr(out, "params") <- list(
      hierarchy_bonus = hierarchy_bonus,
      reciprocity_min = reciprocity_min,
      asymmetry_max = asymmetry_max,
      score_threshold = score_threshold,
      hierarchy_supplied = !is.null(hierarchy)
    )
    return(out)
  }

  reciprocity <- pmin(pw$rr_ij, pw$rr_ji)

  # Hierarchy match
  if (!is.null(hierarchy)) {
    parent_from <- unname(hierarchy[pw$from])
    parent_to <- unname(hierarchy[pw$to])
    hierarchy_match <- !is.na(parent_from) &
      !is.na(parent_to) &
      parent_from == parent_to
    hierarchy_factor <- ifelse(hierarchy_match, hierarchy_bonus, 1)
  } else {
    hierarchy_match <- rep(NA, nrow(pw))
    hierarchy_factor <- rep(1, nrow(pw))
  }

  twin_score <- reciprocity * (1 - pw$asym) * hierarchy_factor

  out <- data.frame(
    from = pw$from,
    to = pw$to,
    rr_ij = pw$rr_ij,
    rr_ji = pw$rr_ji,
    asym = pw$asym,
    reciprocity = reciprocity,
    hierarchy_match = hierarchy_match,
    twin_score = twin_score,
    stringsAsFactors = FALSE
  )

  # Filter by reciprocity floor and asymmetry ceiling
  keep <- out$reciprocity >= reciprocity_min & out$asym <= asymmetry_max
  out <- out[keep, , drop = FALSE]

  # Optional score threshold
  if (!is.null(score_threshold)) {
    out <- out[out$twin_score >= score_threshold, , drop = FALSE]
  }

  # Sort by twin_score descending
  out <- out[order(out$twin_score, decreasing = TRUE), , drop = FALSE]
  rownames(out) <- NULL

  attr(out, "params") <- list(
    hierarchy_bonus = hierarchy_bonus,
    reciprocity_min = reciprocity_min,
    asymmetry_max = asymmetry_max,
    score_threshold = score_threshold,
    hierarchy_supplied = !is.null(hierarchy)
  )
  out
}

# 2. Helper: union-find over twin pairs -----

#' Union-Find Closure Over a Set of Twin Pairs
#'
#' Internal helper that groups a list of code pairs into connected
#' components using a simple integer-indexed union-find. Pairs `(A, B)` and
#' `(B, C)` collapse `{A, B, C}` into a single component.
#'
#' @param codes Character vector of all codes (universe of the union-find).
#' @param pairs_from Character vector of "from" endpoints (same length as
#'   `pairs_to`); all entries must be in `codes`.
#' @param pairs_to Character vector of "to" endpoints.
#'
#' @return Integer vector of component ids, one per code in `codes`.
#'
#' @keywords internal
.union_find_components <- function(codes, pairs_from, pairs_to) {
  n <- length(codes)
  parent <- seq_len(n)
  rank_v <- integer(n)
  names_idx <- setNames(seq_len(n), codes)

  find_root <- function(i) {
    # Iterative path compression to avoid deep recursion on long chains.
    root <- i
    while (parent[root] != root) {
      root <- parent[root]
    }
    while (parent[i] != root) {
      nxt <- parent[i]
      parent[i] <<- root
      i <- nxt
    }
    root
  }

  union_idx <- function(a, b) {
    ra <- find_root(a)
    rb <- find_root(b)
    if (ra == rb) {
      return(invisible(NULL))
    }
    if (rank_v[ra] < rank_v[rb]) {
      parent[ra] <<- rb
    } else if (rank_v[ra] > rank_v[rb]) {
      parent[rb] <<- ra
    } else {
      parent[rb] <<- ra
      rank_v[ra] <<- rank_v[ra] + 1L
    }
    invisible(NULL)
  }

  for (k in seq_along(pairs_from)) {
    a <- names_idx[[pairs_from[k]]]
    b <- names_idx[[pairs_to[k]]]
    if (is.na(a) || is.na(b)) {
      next
    }
    union_idx(a, b)
  }

  vapply(seq_len(n), find_root, integer(1L))
}

# 3. merge_label_twins -----

#' Collapse Label-Twin Pairs into Super-Codes
#'
#' Aggregates a mobility matrix by merging code pairs flagged as label
#' twins. The merge is transitive: if `(A, B)` and `(B, C)` are both in
#' `twins`, all three codes collapse into a single super-code. The result
#' is a smaller square mobility matrix (with margins) that can be passed
#' directly to [moneca()] or [moneca_fast()].
#'
#' @param mat A mobility matrix in moneca format (square, with margins in
#'   the final row and column).
#' @param twins A `data.frame` as returned by [detect_label_twins()],
#'   already filtered to the pairs the caller wants to merge. Must contain
#'   at least the columns `from` and `to`.
#' @param super_code_naming Character; one of `"union"` (default; the
#'   merged code is the concatenation of its members joined by `"+"`),
#'   `"primary"` (the lexicographically smallest member name), or
#'   `"first"` (the first member encountered in the merge map).
#' @param max_group_size Positive integer scalar or `Inf` (default).
#'   Upper bound on the number of original codes allowed in any single
#'   super-code. When finite, merges are applied greedily in decreasing
#'   `twin_score` order and any edge whose acceptance would push the
#'   resulting component beyond `max_group_size` is dropped. Requires the
#'   `twins` data.frame to carry a `twin_score` column. See Details.
#'
#' @return A square mobility matrix with margins on the super-codes. The
#'   result carries two attributes:
#'   \describe{
#'     \item{`merge_map`}{Named character vector mapping every original
#'       code to its super-code (codes not merged map to themselves).}
#'     \item{`merged_pairs`}{The input `twins` data.frame.}
#'   }
#'   When `max_group_size` is finite and at least one pair was dropped to
#'   honour the cap, the result also carries `attr(., "dropped_pairs")`,
#'   a data.frame with the same columns as `twins` listing the discarded
#'   pairs in the order they were encountered.
#'
#' @details
#' The default transitive closure can chain marginal reciprocities into
#' a single super-code that spans semantically distant occupational
#' areas, especially when `twins` is generated from a permissive
#' `twin_score` cutoff. On real Italian COB data, lowering twin_score
#' cutoffs without this cap chained marginal reciprocities into
#' super-codes spanning multiple 2-digit categories; the cap restores
#' tractable merging at lower cutoffs.
#'
#' When `max_group_size` is finite the algorithm is greedy and
#' Kruskal-like: edges in `twins` are sorted by `twin_score` in
#' decreasing order (ties broken lexicographically by `(from, to)` for
#' determinism) and applied one at a time to a union-find structure
#' tracking component sizes. An edge is accepted only when the union of
#' the two component sizes does not exceed `max_group_size`; otherwise it
#' is recorded in `dropped_pairs` and skipped. This is equivalent to
#' keeping the strongest non-violating edges and is deterministic for a
#' given input.
#'
#' @examples
#' set.seed(1)
#' mob <- generate_mobility_data(
#'   n_classes = 4,
#'   n_total = 2000,
#'   seed = 1,
#'   emission_noise = list(
#'     n_labels_per_class = 2,
#'     emission_strength = 0.3
#'   )
#' )
#' twins <- detect_label_twins(mob, reciprocity_min = 1, asymmetry_max = 0.5)
#' merged <- merge_label_twins(mob, twins, super_code_naming = "union")
#' dim(mob)
#' dim(merged)
#'
#' # Bound the size of any super-code at 2 codes
#' merged_capped <- merge_label_twins(
#'   mob, twins,
#'   super_code_naming = "union",
#'   max_group_size = 2
#' )
#' attr(merged_capped, "dropped_pairs")
#'
#' @seealso [detect_label_twins()] for producing `twins`,
#'   [generate_mobility_data()] for synthetic data with planted noise,
#'   [moneca_fast()] for downstream clustering.
#'
#' @export
merge_label_twins <- function(
  mat,
  twins,
  super_code_naming = c("union", "primary", "first"),
  max_group_size = Inf
) {
  super_code_naming <- match.arg(super_code_naming)

  # Input validation
  if (!is.matrix(mat)) {
    stop("'mat' must be a mobility matrix in moneca format.", call. = FALSE)
  }
  if (nrow(mat) != ncol(mat)) {
    stop("'mat' must be square (with margins).", call. = FALSE)
  }
  n <- nrow(mat)
  if (n < 3L) {
    stop(
      "'mat' must have at least 2 categories plus margins.",
      call. = FALSE
    )
  }
  if (!is.data.frame(twins)) {
    stop("'twins' must be a data.frame.", call. = FALSE)
  }
  if (!all(c("from", "to") %in% names(twins))) {
    stop("'twins' must contain columns 'from' and 'to'.", call. = FALSE)
  }

  # Validate max_group_size: positive integer scalar or Inf, no NA
  if (length(max_group_size) != 1L || !is.numeric(max_group_size)) {
    stop(
      "'max_group_size' must be a single numeric value (positive integer or Inf).",
      call. = FALSE
    )
  }
  if (is.na(max_group_size)) {
    stop("'max_group_size' must not be NA.", call. = FALSE)
  }
  if (!is.infinite(max_group_size)) {
    if (max_group_size <= 0 || max_group_size != trunc(max_group_size)) {
      stop(
        "'max_group_size' must be a positive integer or Inf.",
        call. = FALSE
      )
    }
  } else if (max_group_size < 0) {
    stop("'max_group_size' must be a positive integer or Inf.", call. = FALSE)
  }
  cap_active <- is.finite(max_group_size)

  all_names <- rownames(mat)
  if (is.null(all_names)) {
    stop("'mat' must have row/column names.", call. = FALSE)
  }
  codes <- all_names[-n]
  margin_name <- all_names[n]

  # Validate twin endpoints
  missing_codes <- setdiff(union(twins$from, twins$to), codes)
  if (length(missing_codes) > 0L) {
    stop(
      "Some twin endpoints are not present in 'mat': ",
      paste(missing_codes, collapse = ", "),
      call. = FALSE
    )
  }

  # Short-circuit when nothing to merge: return mat with identity map
  if (nrow(twins) == 0L) {
    merge_map <- setNames(codes, codes)
    attr(mat, "merge_map") <- merge_map
    attr(mat, "merged_pairs") <- twins
    return(mat)
  }

  dropped_pairs <- NULL

  if (cap_active) {
    if (!"twin_score" %in% names(twins)) {
      stop(
        "'max_group_size' requires 'twins' to carry a 'twin_score' column. ",
        "Use detect_label_twins() to produce it.",
        call. = FALSE
      )
    }

    # Greedy size-capped union-find on a stable ordering: twin_score
    # descending, then lexicographic (from, to) for ties.
    ord <- order(
      -twins$twin_score,
      as.character(twins$from),
      as.character(twins$to),
      method = "radix"
    )
    twins_sorted <- twins[ord, , drop = FALSE]

    n_codes <- length(codes)
    code_idx <- setNames(seq_len(n_codes), codes)
    parent <- seq_len(n_codes)
    size_v <- rep(1L, n_codes)

    find_root <- function(i) {
      root <- i
      while (parent[root] != root) {
        root <- parent[root]
      }
      while (parent[i] != root) {
        nxt <- parent[i]
        parent[i] <<- root
        i <- nxt
      }
      root
    }

    drop_idx <- integer(0)
    for (k in seq_len(nrow(twins_sorted))) {
      a <- code_idx[[as.character(twins_sorted$from[k])]]
      b <- code_idx[[as.character(twins_sorted$to[k])]]
      ra <- find_root(a)
      rb <- find_root(b)
      if (ra == rb) {
        # Same component already; nothing to apply and nothing to drop.
        next
      }
      if ((size_v[ra] + size_v[rb]) > max_group_size) {
        drop_idx <- c(drop_idx, k)
        next
      }
      # Union by size to keep the find_root chains short.
      if (size_v[ra] < size_v[rb]) {
        parent[ra] <- rb
        size_v[rb] <- size_v[rb] + size_v[ra]
      } else {
        parent[rb] <- ra
        size_v[ra] <- size_v[ra] + size_v[rb]
      }
    }

    components <- vapply(seq_len(n_codes), find_root, integer(1L))

    if (length(drop_idx) > 0L) {
      dropped_pairs <- twins_sorted[drop_idx, , drop = FALSE]
      rownames(dropped_pairs) <- NULL
    }
  } else {
    # Default: standard transitive closure over the pair list
    components <- .union_find_components(
      codes = codes,
      pairs_from = as.character(twins$from),
      pairs_to = as.character(twins$to)
    )
  }

  # Derive super-code label per component
  unique_components <- unique(components)
  super_label <- character(length(unique_components))
  names(super_label) <- as.character(unique_components)
  for (c_id in unique_components) {
    members <- codes[components == c_id]
    super_label[as.character(c_id)] <- switch(
      super_code_naming,
      union = paste(members, collapse = "+"),
      primary = sort(members)[1L],
      first = members[1L]
    )
  }

  # Disambiguate any colliding super-code names (defensive: "primary" or
  # "first" could in principle collide if two components happened to pick
  # the same anchor; append a numeric suffix in that case).
  if (anyDuplicated(super_label) > 0L) {
    super_label <- make.unique(super_label, sep = "_")
  }

  merge_map <- setNames(super_label[as.character(components)], codes)

  # Aggregate the inner matrix using rowsum() twice (mirrors the pattern
  # used in refine_segments() in directed_analysis.R).
  inner <- mat[seq_len(n - 1L), seq_len(n - 1L), drop = FALSE]
  groups <- merge_map[codes]

  agg_rows <- rowsum(as.matrix(inner), group = groups, reorder = FALSE)
  agg <- t(rowsum(t(agg_rows), group = groups, reorder = FALSE))

  super_codes <- rownames(agg_rows)
  n_super <- length(super_codes)

  # Recompute margins on the aggregated matrix
  row_totals <- rowSums(agg)
  col_totals <- colSums(agg)
  grand_total <- sum(agg)

  out <- matrix(
    0,
    nrow = n_super + 1L,
    ncol = n_super + 1L,
    dimnames = list(
      c(super_codes, margin_name),
      c(super_codes, margin_name)
    )
  )
  out[seq_len(n_super), seq_len(n_super)] <- agg
  out[seq_len(n_super), n_super + 1L] <- row_totals
  out[n_super + 1L, seq_len(n_super)] <- col_totals
  out[n_super + 1L, n_super + 1L] <- grand_total

  attr(out, "merge_map") <- merge_map
  attr(out, "merged_pairs") <- twins
  if (!is.null(dropped_pairs)) {
    attr(out, "dropped_pairs") <- dropped_pairs
  }
  out
}
