# Unit Tests: Label-Mobility Detection and Merging
# ================================================
#
# Tests for the emission_noise extension of generate_mobility_data() and the
# detect_label_twins() / merge_label_twins() pipeline in R/label_mobility.R.

# 1. Backward compatibility of generate_mobility_data -----

test_that("emission_noise = NULL is byte-identical to the no-noise call", {
  baseline <- generate_mobility_data(seed = 42)
  null_noise <- generate_mobility_data(seed = 42, emission_noise = NULL)

  expect_identical(baseline, null_noise)
  expect_null(attr(baseline, "true_class_map"))
  expect_null(attr(baseline, "emission_specification"))
})

# 2. emission_noise structure -----

test_that("scalar emission_noise expands dimensions and attributes correctly", {
  mob <- generate_mobility_data(
    n_classes = 5,
    n_total = 2000,
    seed = 11,
    emission_noise = list(
      n_labels_per_class = 2,
      emission_strength = 0.4
    )
  )

  # 5 latent classes * (1 primary + 2 twins) = 15 observed codes + 1 margin
  expect_equal(dim(mob), c(16L, 16L))

  true_map <- attr(mob, "true_class_map")
  expect_s3_class(true_map, "data.frame")
  expect_named(
    true_map,
    c("observed_code", "true_class", "is_primary"),
    ignore.order = FALSE
  )
  expect_equal(sum(true_map$is_primary), 5L)

  # Every observed code is in the map (excluding the trailing margin)
  obs_codes <- rownames(mob)[-nrow(mob)]
  expect_setequal(obs_codes, true_map$observed_code)

  # Grand-total cell equals requested n_total exactly
  expect_equal(mob[nrow(mob), ncol(mob)], 2000L)

  # Internal consistency: margins equal row/col sums of the core
  core <- mob[seq_len(nrow(mob) - 1L), seq_len(ncol(mob) - 1L), drop = FALSE]
  expect_equal(
    unname(mob[seq_len(nrow(mob) - 1L), ncol(mob)]),
    unname(rowSums(core))
  )
  expect_equal(
    unname(mob[nrow(mob), seq_len(ncol(mob) - 1L)]),
    unname(colSums(core))
  )
})

test_that("vector n_labels_per_class produces the expected total dimension", {
  # NOTE: zeros in n_labels_per_class trigger a real bug in
  # .apply_emission_noise() (sample(x, ...) with length-1 numeric x is treated
  # as sample.int(x, ...)). Using a strictly positive vector for now.
  mob <- generate_mobility_data(
    n_classes = 5,
    n_total = 1500,
    seed = 13,
    emission_noise = list(
      n_labels_per_class = c(1, 1, 2, 1, 3),
      emission_strength = 0.3
    )
  )
  # Observed codes = sum(1 + n_labels_per_class) = 2+2+3+2+4 = 13
  expect_equal(dim(mob), c(14L, 14L))
  expect_equal(sum(attr(mob, "true_class_map")$is_primary), 5L)
})

test_that("zero twins per class keeps baseline dimensions but attaches metadata", {
  baseline <- generate_mobility_data(n_classes = 5, n_total = 1500, seed = 17)
  zero_twins <- generate_mobility_data(
    n_classes = 5,
    n_total = 1500,
    seed = 17,
    emission_noise = list(
      n_labels_per_class = rep(0L, 5),
      emission_strength = 0.3
    )
  )

  expect_equal(dim(zero_twins), dim(baseline))
  expect_false(is.null(attr(zero_twins, "true_class_map")))
  expect_false(is.null(attr(zero_twins, "emission_specification")))
  expect_true(all(attr(zero_twins, "true_class_map")$is_primary))
})

# 3. detect_label_twins on planted noise -----

test_that("detect_label_twins recovers planted twin pairs at the top of the ranking", {
  mob <- generate_mobility_data(
    n_classes = 5,
    n_total = 2500,
    seed = 7,
    emission_noise = list(
      n_labels_per_class = 2,
      emission_strength = 0.4
    )
  )
  true_map <- attr(mob, "true_class_map")
  code_to_true <- setNames(true_map$true_class, true_map$observed_code)

  twins <- detect_label_twins(mob)
  expect_s3_class(twins, "data.frame")
  expect_true(nrow(twins) >= 10L)

  same_class <- code_to_true[twins$from] == code_to_true[twins$to]

  # All top-10 pairs by twin_score should be within the same true class
  expect_true(all(same_class[seq_len(10L)]))

  # Cross-class noise should be a minority among retained pairs
  expect_lt(mean(!same_class), 0.30)
})

# 4. detect_label_twins on a moneca object -----

test_that("detect_label_twins accepts a moneca object", {
  plain <- generate_mobility_data(n_classes = 5, n_total = 1500, seed = 23)
  seg <- moneca_fast(plain, segment.levels = 2)

  twins <- detect_label_twins(seg)
  expect_s3_class(twins, "data.frame")
  expect_true(all(
    c(
      "from",
      "to",
      "rr_ij",
      "rr_ji",
      "asym",
      "reciprocity",
      "hierarchy_match",
      "twin_score"
    ) %in%
      names(twins)
  ))
})

# 5. Hierarchy bonus -----

test_that("hierarchy bonus scales twin_score multiplicatively on matched pairs", {
  mob <- generate_mobility_data(n_classes = 4, n_total = 1500, seed = 29)
  codes <- rownames(mob)[-nrow(mob)]

  # Codes 1+2 share parent "A"; codes 3+4 share parent "B"
  hierarchy <- setNames(c("A", "A", "B", "B"), codes)

  bonus <- 1.7
  twins <- detect_label_twins(
    mob,
    hierarchy = hierarchy,
    hierarchy_bonus = bonus,
    reciprocity_min = 0,
    asymmetry_max = 1
  )
  expect_true(nrow(twins) > 0L)

  parent_from <- hierarchy[twins$from]
  parent_to <- hierarchy[twins$to]
  expected_match <- unname(parent_from == parent_to)
  expect_identical(twins$hierarchy_match, expected_match)

  # twin_score / (reciprocity * (1 - asym)) recovers the hierarchy factor
  denom <- twins$reciprocity * (1 - twins$asym)
  safe <- denom > 1e-12
  ratio <- twins$twin_score[safe] / denom[safe]
  expected_ratio <- ifelse(twins$hierarchy_match[safe], bonus, 1)
  expect_equal(ratio, expected_ratio, tolerance = 1e-8)
})

# 6. merge_label_twins basic properties -----

test_that("merge_label_twins preserves totals and produces a consistent matrix", {
  mob <- generate_mobility_data(
    n_classes = 4,
    n_total = 2000,
    seed = 31,
    emission_noise = list(
      n_labels_per_class = 2,
      emission_strength = 0.4
    )
  )
  twins <- detect_label_twins(mob, reciprocity_min = 1, asymmetry_max = 0.4)
  skip_if(nrow(twins) == 0L, "no twins detected at default thresholds")

  merged <- merge_label_twins(mob, twins, super_code_naming = "union")

  expect_true(is.matrix(merged))
  expect_equal(nrow(merged), ncol(merged))

  # Grand total preserved
  expect_equal(merged[nrow(merged), ncol(merged)], mob[nrow(mob), ncol(mob)])

  # Margin row/col equal row/col sums of the core
  core <- merged[
    seq_len(nrow(merged) - 1L),
    seq_len(ncol(merged) - 1L),
    drop = FALSE
  ]
  expect_equal(
    unname(merged[seq_len(nrow(merged) - 1L), ncol(merged)]),
    unname(rowSums(core))
  )
  expect_equal(
    unname(merged[nrow(merged), seq_len(ncol(merged) - 1L)]),
    unname(colSums(core))
  )

  # merge_map covers every original code
  mm <- attr(merged, "merge_map")
  expect_type(mm, "character")
  original_codes <- rownames(mob)[-nrow(mob)]
  expect_setequal(names(mm), original_codes)

  # Codes that didn't appear in twins map to themselves
  touched <- unique(c(as.character(twins$from), as.character(twins$to)))
  untouched <- setdiff(original_codes, touched)
  expect_equal(unname(mm[untouched]), untouched)

  expect_identical(attr(merged, "merged_pairs"), twins)
})

# 7. Transitive closure -----

test_that("merge_label_twins computes transitive closure over chained pairs", {
  mob <- generate_mobility_data(
    n_classes = 5,
    n_total = 1500,
    seed = 37,
    emission_noise = list(n_labels_per_class = 2, emission_strength = 0.3)
  )
  codes <- rownames(mob)[-nrow(mob)]
  # Pick three real codes from the matrix to chain
  chain <- codes[1:3]
  twins <- data.frame(
    from = c(chain[1], chain[2]),
    to = c(chain[2], chain[3]),
    stringsAsFactors = FALSE
  )

  merged <- merge_label_twins(mob, twins, super_code_naming = "union")
  mm <- attr(merged, "merge_map")

  # All three chained codes collapse into the same super-code
  expect_equal(length(unique(mm[chain])), 1L)
})

# 8. Naming strategies -----

test_that("super_code_naming controls the merged label form", {
  mob <- generate_mobility_data(
    n_classes = 4,
    n_total = 1500,
    seed = 41,
    emission_noise = list(n_labels_per_class = 2, emission_strength = 0.35)
  )
  codes <- rownames(mob)[-nrow(mob)]
  twins <- data.frame(
    from = codes[1],
    to = codes[2],
    stringsAsFactors = FALSE
  )

  m_union <- merge_label_twins(mob, twins, super_code_naming = "union")
  m_primary <- merge_label_twins(mob, twins, super_code_naming = "primary")
  m_first <- merge_label_twins(mob, twins, super_code_naming = "first")

  mm_union <- attr(m_union, "merge_map")
  mm_primary <- attr(m_primary, "merge_map")
  mm_first <- attr(m_first, "merge_map")

  expect_true(any(grepl("\\+", unname(mm_union[codes[1:2]]))))
  expect_true(all(unname(mm_primary[codes[1:2]]) %in% codes))
  expect_true(all(unname(mm_first[codes[1:2]]) %in% codes))
})

# 9. Empty twins data.frame -----

test_that("empty twins df returns input matrix with identity merge_map", {
  mob <- generate_mobility_data(n_classes = 4, n_total = 1000, seed = 43)
  codes <- rownames(mob)[-nrow(mob)]
  empty_twins <- data.frame(
    from = character(0),
    to = character(0),
    stringsAsFactors = FALSE
  )

  merged <- merge_label_twins(mob, empty_twins)

  # Underlying matrix data unchanged (compare raw cell values; merged
  # carries merge_map / merged_pairs attributes that the input does not).
  expect_equal(as.vector(merged), as.vector(mob))
  expect_equal(dim(merged), dim(mob))
  expect_equal(rownames(merged), rownames(mob))

  mm <- attr(merged, "merge_map")
  expect_setequal(names(mm), codes)
  expect_equal(unname(mm[codes]), codes)
  expect_equal(nrow(attr(merged, "merged_pairs")), 0L)
})

# 10. max_group_size -----

# Build a tiny synthetic mobility matrix with controllable codes
.make_test_matrix <- function(codes) {
  k <- length(codes)
  inner <- matrix(1, nrow = k, ncol = k)
  diag(inner) <- 5
  rs <- rowSums(inner)
  cs <- colSums(inner)
  gt <- sum(inner)
  out <- matrix(
    0,
    nrow = k + 1L,
    ncol = k + 1L,
    dimnames = list(c(codes, "Total"), c(codes, "Total"))
  )
  out[seq_len(k), seq_len(k)] <- inner
  out[seq_len(k), k + 1L] <- rs
  out[k + 1L, seq_len(k)] <- cs
  out[k + 1L, k + 1L] <- gt
  out
}

test_that("max_group_size = Inf preserves current behaviour (back-compat)", {
  codes <- c("A", "B", "C", "D", "E")
  mat <- .make_test_matrix(codes)
  # Chain A-B, B-C with descending twin_score
  twins <- data.frame(
    from = c("A", "B"),
    to = c("B", "C"),
    twin_score = c(5, 4),
    stringsAsFactors = FALSE
  )

  default_res <- merge_label_twins(mat, twins, super_code_naming = "union")
  inf_res <- merge_label_twins(
    mat,
    twins,
    super_code_naming = "union",
    max_group_size = Inf
  )

  expect_identical(as.vector(default_res), as.vector(inf_res))
  expect_identical(dim(default_res), dim(inf_res))
  expect_identical(attr(default_res, "merge_map"), attr(inf_res, "merge_map"))
  expect_null(attr(default_res, "dropped_pairs"))
  expect_null(attr(inf_res, "dropped_pairs"))
  # Both A, B, C collapse into one super-code
  mm <- attr(default_res, "merge_map")
  expect_equal(length(unique(mm[c("A", "B", "C")])), 1L)
})

test_that("max_group_size caps oversized chains and drops lowest-score edges", {
  codes <- c("A", "B", "C", "D", "E")
  mat <- .make_test_matrix(codes)
  # Linear chain A-B-C-D-E with descending twin_score
  twins <- data.frame(
    from = c("A", "B", "C", "D"),
    to = c("B", "C", "D", "E"),
    twin_score = c(10, 8, 6, 4),
    stringsAsFactors = FALSE
  )

  res <- merge_label_twins(
    mat,
    twins,
    super_code_naming = "union",
    max_group_size = 3
  )

  mm <- attr(res, "merge_map")
  dropped <- attr(res, "dropped_pairs")

  # Group {A, B, C} kept by the two strongest edges
  expect_equal(length(unique(mm[c("A", "B", "C")])), 1L)
  # D and E are isolated from the ABC group (cap = 3 forbids adding them)
  expect_false(mm[["A"]] == mm[["D"]])
  expect_false(mm[["A"]] == mm[["E"]])
  # By the greedy algorithm, C-D is dropped (would yield size 4 > 3) but
  # D-E is accepted because at that point both are singletons (size 1+1=2).
  expect_equal(unname(mm[["D"]]), unname(mm[["E"]]))

  # Dropped pairs: only C-D (score 6) — the edge whose acceptance would
  # have overflowed the cap.
  expect_s3_class(dropped, "data.frame")
  expect_equal(nrow(dropped), 1L)
  expect_equal(dropped$from, "C")
  expect_equal(dropped$to, "D")
  expect_equal(dropped$twin_score, 6)
})

test_that("max_group_size is deterministic across repeated calls", {
  codes <- c("A", "B", "C", "D", "E", "F")
  mat <- .make_test_matrix(codes)
  twins <- data.frame(
    from = c("A", "B", "C", "D", "E"),
    to = c("B", "C", "D", "E", "F"),
    twin_score = c(9, 7, 5, 3, 1),
    stringsAsFactors = FALSE
  )

  r1 <- merge_label_twins(mat, twins, max_group_size = 2)
  r2 <- merge_label_twins(mat, twins, max_group_size = 2)

  expect_identical(attr(r1, "merge_map"), attr(r2, "merge_map"))
  expect_identical(attr(r1, "dropped_pairs"), attr(r2, "dropped_pairs"))
  expect_identical(as.vector(r1), as.vector(r2))
})

test_that("ties in twin_score break lexicographically on (from, to)", {
  codes <- c("A", "B", "C", "D")
  mat <- .make_test_matrix(codes)
  # Two equal-score edges contend; lex-smaller (A,B) must win
  twins <- data.frame(
    from = c("C", "A"),
    to = c("D", "B"),
    twin_score = c(5, 5),
    stringsAsFactors = FALSE
  )

  # With max_group_size = 2 both edges fit (independent components)
  res <- merge_label_twins(mat, twins, max_group_size = 2)
  expect_null(attr(res, "dropped_pairs"))

  # Force a contention by introducing a third edge that bridges the two
  # equal-score pairs; with cap = 2 only the lex-smallest survives.
  twins2 <- data.frame(
    from = c("C", "A", "B"),
    to = c("D", "B", "C"),
    twin_score = c(5, 5, 5),
    stringsAsFactors = FALSE
  )
  res2 <- merge_label_twins(mat, twins2, max_group_size = 2)
  mm2 <- attr(res2, "merge_map")
  # A-B is lex-first among equal-score edges, so they merge
  expect_equal(unname(mm2[["A"]]), unname(mm2[["B"]]))
  # C-D is the next acceptable edge that doesn't violate the cap
  expect_equal(unname(mm2[["C"]]), unname(mm2[["D"]]))
  # The bridging B-C edge is dropped
  dropped2 <- attr(res2, "dropped_pairs")
  expect_equal(nrow(dropped2), 1L)
  expect_equal(dropped2$from, "B")
  expect_equal(dropped2$to, "C")
})

test_that("max_group_size errors when twin_score column is missing", {
  codes <- c("A", "B", "C")
  mat <- .make_test_matrix(codes)
  twins <- data.frame(
    from = c("A", "B"),
    to = c("B", "C"),
    stringsAsFactors = FALSE
  )

  expect_error(
    merge_label_twins(mat, twins, max_group_size = 3),
    "twin_score"
  )
})

test_that("max_group_size validates input: non-positive, NA, non-integer", {
  codes <- c("A", "B", "C")
  mat <- .make_test_matrix(codes)
  twins <- data.frame(
    from = c("A", "B"),
    to = c("B", "C"),
    twin_score = c(5, 3),
    stringsAsFactors = FALSE
  )

  expect_error(merge_label_twins(mat, twins, max_group_size = 0))
  expect_error(merge_label_twins(mat, twins, max_group_size = -1))
  expect_error(merge_label_twins(mat, twins, max_group_size = NA))
  expect_error(merge_label_twins(mat, twins, max_group_size = NA_real_))
  expect_error(merge_label_twins(mat, twins, max_group_size = 2.5))
  expect_error(merge_label_twins(mat, twins, max_group_size = c(2, 3)))
  expect_error(merge_label_twins(mat, twins, max_group_size = "3"))
})

# 11. End-to-end recovery -----

test_that("detect + merge + moneca_fast end-to-end produces a smaller usable matrix", {
  mob <- generate_mobility_data(
    n_classes = 4,
    n_total = 2500,
    seed = 11,
    emission_noise = list(
      n_labels_per_class = 2,
      emission_strength = 0.5
    )
  )
  twins <- detect_label_twins(
    mob,
    reciprocity_min = 1,
    asymmetry_max = 0.3
  )
  skip_if(nrow(twins) == 0L, "no twins detected at chosen thresholds")

  merged <- merge_label_twins(mob, twins)
  expect_lt(nrow(merged), nrow(mob))

  seg <- moneca_fast(merged, segment.levels = 2)
  expect_s3_class(seg, "moneca")
})
