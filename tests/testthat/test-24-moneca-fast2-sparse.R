# Tests for sparse (Matrix) input to moneca_fast2()
#
# The sparse path must return the same segment.list as the dense path of
# moneca_fast2() and, with the default options, as moneca(). Segments are
# discrete and compared with expect_identical(); the aggregated matrices come
# from sums and are compared with expect_equal() and a tolerance.

# 1. Helpers -----

as_sparse <- function(mx) Matrix::Matrix(mx, sparse = TRUE)

# Sparse and dense moneca_fast2() on the same matrix, compared level by level
expect_sparse_matches_dense <- function(mx, ..., info = NULL) {
  dense <- moneca_fast2(mx, ...)
  sparse <- moneca_fast2(as_sparse(mx), ...)
  expect_identical(
    sparse$segment.list,
    dense$segment.list,
    info = paste(info, "- segment.list")
  )
  expect_identical(
    length(sparse$mat.list),
    length(dense$mat.list),
    info = paste(info, "- length of mat.list")
  )
  for (k in seq_along(dense$mat.list)) {
    expect_s4_class(sparse$mat.list[[k]], "dgCMatrix")
    expect_equal(
      as.matrix(sparse$mat.list[[k]]),
      dense$mat.list[[k]],
      tolerance = 1e-10,
      info = paste(info, sprintf("- mat.list[[%d]]", k))
    )
  }
  expect_identical(sparse$margins_added, dense$margins_added)
  invisible(sparse)
}

# Core matrix with a band structure: all band weights tie
banded_core <- function(n = 12) {
  core <- matrix(1, n, n)
  diag(core) <- 100
  for (i in seq_len(n - 1)) {
    core[i, i + 1] <- 20
    core[i + 1, i] <- 20
  }
  dimnames(core) <- list(paste0("b", 1:n), paste0("b", 1:n))
  core
}

# 2. Parity with the dense path and with moneca() -----

test_that("sparse input gives the segments of moneca() with defaults", {
  skip_if_not_installed("Matrix")
  for (seed in 1:3) {
    mx <- generate_mobility_data(n_classes = 25, seed = seed)
    sparse <- expect_sparse_matches_dense(
      mx,
      segment.levels = 4,
      info = paste("seed", seed)
    )
    ref <- quiet_moneca(moneca(mx, segment.levels = 4))
    expect_identical(sparse$segment.list, ref$segment.list)
  }
})

test_that("sparse input matches dense on a larger matrix (NaN reciprocals)", {
  skip_if_not_installed("Matrix")
  mx <- generate_mobility_data(n_classes = 300, seed = 303)
  expect_sparse_matches_dense(mx, segment.levels = 4)
})

test_that("sparse input matches moneca() with small.cell.reduction > 0", {
  skip_if_not_installed("Matrix")
  mx <- get_custom_test_data(n_classes = 20, n_total = 5000, seed = 11)
  sparse <- expect_sparse_matches_dense(
    mx,
    segment.levels = 3,
    small.cell.reduction = 10
  )
  ref <- quiet_moneca(moneca(mx, segment.levels = 3, small.cell.reduction = 10))
  expect_identical(sparse$segment.list, ref$segment.list)
})

test_that("sparse input matches dense with symmetric_method = 'min'", {
  skip_if_not_installed("Matrix")
  for (seed in c(3, 303)) {
    mx <- generate_mobility_data(n_classes = 60, seed = seed)
    expect_sparse_matches_dense(
      mx,
      segment.levels = 3,
      symmetric_method = "min",
      info = paste("seed", seed)
    )
  }
})

test_that("sparse input handles has_margins = FALSE and 'auto'", {
  skip_if_not_installed("Matrix")
  mx <- generate_mobility_data(n_classes = 30, seed = 7)
  core <- mx[1:30, 1:30]

  no_margins <- expect_sparse_matches_dense(core, has_margins = FALSE)
  expect_true(no_margins$margins_added)
  expect_identical(rownames(no_margins$mat.list[[1]])[31], "Total")

  auto_core <- expect_sparse_matches_dense(core, has_margins = "auto")
  expect_true(auto_core$margins_added)

  auto_full <- expect_sparse_matches_dense(mx, has_margins = "auto")
  expect_false(auto_full$margins_added)

  ref <- quiet_moneca(moneca(mx))
  expect_identical(no_margins$segment.list, ref$segment.list)
})

test_that("sparse input keeps the tie order of moneca()", {
  skip_if_not_installed("Matrix")
  # Band of equal weights: the merge order depends only on the tie-breaking
  mx <- add_test_margins(banded_core(12))
  sparse <- expect_sparse_matches_dense(mx, segment.levels = 3)
  ref <- quiet_moneca(moneca(mx, segment.levels = 3))
  expect_identical(sparse$segment.list, ref$segment.list)

  # All off-diagonal weights equal
  mx_full <- add_test_margins(get_fully_connected_data(6))
  sparse_full <- expect_sparse_matches_dense(mx_full, segment.levels = 3)
  ref_full <- quiet_moneca(moneca(mx_full, segment.levels = 3))
  expect_identical(sparse_full$segment.list, ref_full$segment.list)
})

test_that("a row with zero margin gives the dense result (0/0 reciprocal)", {
  skip_if_not_installed("Matrix")
  core <- banded_core(10)
  # Category 4 never leaves (zero row) but receives flows: the reciprocal
  # relative risks of its inflows are 0/0 in the dense weight matrix
  core[4, ] <- 0
  core[c(2, 6, 9), 4] <- 40
  mx <- add_test_margins(core)
  expect_identical(unname(mx[4, 11]), 0)

  sparse <- expect_sparse_matches_dense(mx, segment.levels = 3)
  ref <- quiet_moneca(moneca(mx, segment.levels = 3))
  expect_identical(sparse$segment.list, ref$segment.list)
})

test_that("no edge above the cut-off gives a single segment, as moneca()", {
  skip_if_not_installed("Matrix")
  mx <- generate_mobility_data(n_classes = 10, seed = 5)
  sparse <- expect_sparse_matches_dense(mx, cut.off = 1e6, segment.levels = 3)
  ref <- quiet_moneca(moneca(mx, cut.off = 1e6, segment.levels = 3))
  expect_identical(sparse$segment.list, ref$segment.list)
  expect_identical(length(sparse$mat.list), length(ref$mat.list))
})

test_that("early stop at a single segment follows moneca()", {
  skip_if_not_installed("Matrix")
  mx <- add_test_margins(get_fully_connected_data(5))
  sparse <- expect_sparse_matches_dense(mx, segment.levels = 5)
  ref <- quiet_moneca(moneca(mx, segment.levels = 5))
  expect_identical(sparse$segment.list, ref$segment.list)
  expect_identical(length(sparse$mat.list), length(ref$mat.list))
})

test_that("cut.off = 0 gives the dense result", {
  skip_if_not_installed("Matrix")
  mx <- generate_mobility_data(n_classes = 20, seed = 9)
  expect_sparse_matches_dense(mx, cut.off = 0, segment.levels = 3)
})

test_that("other sparse storage classes are accepted", {
  skip_if_not_installed("Matrix")
  mx <- generate_mobility_data(n_classes = 15, seed = 2)
  dense <- moneca_fast2(mx)
  triplet <- methods::as(as_sparse(mx), "TsparseMatrix")
  expect_identical(moneca_fast2(triplet)$segment.list, dense$segment.list)
})

# 3. Downstream functions -----

test_that("downstream functions give the same output on the sparse result", {
  skip_if_not_installed("Matrix")
  mx <- generate_mobility_data(n_classes = 20, seed = 4)
  dense <- moneca_fast2(mx, segment.levels = 3)
  sparse <- moneca_fast2(as_sparse(mx), segment.levels = 3)

  expect_identical(segment.membership(sparse), segment.membership(dense))
  expect_equal(
    segment.quality(sparse),
    segment.quality(dense),
    tolerance = 1e-10
  )
  expect_identical(
    moneca_segments(sparse)$levels,
    moneca_segments(dense)$levels
  )
})

# 4. Unsupported options -----

test_that("options that need dense computations raise an error", {
  skip_if_not_installed("Matrix")
  mx_sparse <- as_sparse(generate_mobility_data(n_classes = 8, seed = 1))
  expect_error(moneca_fast2(mx_sparse, cut.off = -1), "as\\.matrix")
  expect_error(moneca_fast2(mx_sparse, auto_tune = TRUE), "as\\.matrix")
  expect_error(moneca_fast2(mx_sparse, reduce_density = TRUE), "as\\.matrix")
  expect_error(moneca_fast2(mx_sparse, reduce_density = "auto"), "as\\.matrix")
  expect_error(
    moneca_fast2(Matrix::Matrix(0, 3, 4, sparse = TRUE)),
    "square"
  )
})

# 5. Memory -----

test_that("the sparse path does not allocate n x n objects", {
  # Memory profiling with utils::Rprofmem(): only allocations at or above the
  # threshold are logged. A logical n x n matrix takes 4 * n^2 bytes (36 MB at
  # n = 3000); the threshold is a sixteenth of that.
  skip_on_cran()
  skip_if_not_installed("Matrix")
  skip_if_not(capabilities("profmem"), "memory profiling unavailable")

  n <- 3000L
  set.seed(6)
  core <- Matrix::rsparsematrix(
    n,
    n,
    density = 0.002,
    rand.x = function(k) round(stats::runif(k, 1, 50))
  )
  Matrix::diag(core) <- round(stats::runif(n, 50, 200))
  dimnames(core) <- list(paste0("c", 1:n), paste0("c", 1:n))

  threshold <- n * n / 4
  log_file <- tempfile(fileext = ".txt")
  on.exit(unlink(log_file), add = TRUE)
  utils::Rprofmem(log_file, threshold = threshold)
  seg <- tryCatch(
    moneca_fast2(core, has_margins = FALSE, segment.levels = 2),
    finally = utils::Rprofmem(NULL)
  )
  expect_s3_class(seg, "moneca")

  log_lines <- if (file.exists(log_file)) readLines(log_file) else character()
  alloc_bytes <- as.numeric(sub("^([0-9]+) :.*$", "\\1", grep(
    "^[0-9]+ :",
    log_lines,
    value = TRUE
  )))
  expect_identical(sum(alloc_bytes >= threshold), 0L)
})
