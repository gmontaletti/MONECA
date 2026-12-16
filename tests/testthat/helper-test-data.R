# Helper Functions for Test Data Generation
# ==========================================
#
# This file contains shared test data generation functions used across
# the moneca test suite. All functions use standardized parameters to
# ensure consistency across tests.

# 1. Standard Test Data Generators -----

#' Generate test data of standard sizes
#'
#' @param size Character string: "small", "medium", or "large"
#' @param seed Optional seed for reproducibility
#' @return A mobility matrix with totals row/column
get_test_data <- function(size = "small", seed = 42) {
  sizes <- list(
    small = 5,
    medium = 10,
    large = 20
  )

  if (!size %in% names(sizes)) {
    stop("size must be 'small', 'medium', or 'large'")
  }

  n <- sizes[[size]]
  generate_mobility_data(n_classes = n, seed = seed)
}

#' Generate test data with custom parameters
#'
#' @param n_classes Number of classes (default 5)
#' @param n_total Total number of observations (default 1000)
#' @param immobility_strength Diagonal dominance (default 0.7)
#' @param class_clustering Clustering strength (default 0.7)
#' @param noise_level Amount of noise (default 0.1)
#' @param seed Random seed (default 123)
#' @return A mobility matrix with totals row/column
get_custom_test_data <- function(
  n_classes = 5,
  n_total = 1000,
  immobility_strength = 0.7,
  class_clustering = 0.7,
  noise_level = 0.1,
  seed = 123
) {
  generate_mobility_data(
    n_classes = n_classes,
    n_total = n_total,
    immobility_strength = immobility_strength,
    class_clustering = class_clustering,
    noise_level = noise_level,
    seed = seed
  )
}

#' Generate named test data with custom class names
#'
#' @param class_names Character vector of class names
#' @param seed Random seed (default 123)
#' @return A mobility matrix with custom row/column names
get_named_test_data <- function(
  class_names = c("Upper", "Middle", "Lower"),
  seed = 123
) {
  generate_mobility_data(
    n_classes = length(class_names),
    class_names = class_names,
    seed = seed
  )
}

# 2. Specialized Test Data Generators -----

#' Generate sparse mobility data (high immobility)
#'
#' @param n_classes Number of classes (default 5)
#' @param seed Random seed (default 456)
#' @return A sparse mobility matrix
get_sparse_test_data <- function(n_classes = 5, seed = 456) {
  generate_mobility_data(
    n_classes = n_classes,
    immobility_strength = 0.9,
    class_clustering = 0.9,
    noise_level = 0.05,
    seed = seed
  )
}

#' Generate dense mobility data (low immobility, high mobility)
#'
#' @param n_classes Number of classes (default 5)
#' @param seed Random seed (default 789)
#' @return A dense mobility matrix
get_dense_test_data <- function(n_classes = 5, seed = 789) {
  generate_mobility_data(
    n_classes = n_classes,
    immobility_strength = 0.1,
    class_clustering = 0.9,
    noise_level = 0.2,
    seed = seed
  )
}

#' Generate fully connected test data (pathological case)
#'
#' @param n_classes Number of classes (default 5)
#' @return A fully connected mobility matrix
get_fully_connected_data <- function(n_classes = 5) {
  dense_matrix <- matrix(100, nrow = n_classes, ncol = n_classes)
  diag(dense_matrix) <- 500
  rownames(dense_matrix) <- paste0("Class", 1:n_classes)
  colnames(dense_matrix) <- paste0("Class", 1:n_classes)
  dense_matrix
}

#' Generate minimal test data (2x2 matrix)
#'
#' @return A minimal 2x2 mobility matrix
get_minimal_test_data <- function() {
  min_data <- matrix(
    c(10, 2, 12, 1, 10, 11, 11, 12, 23),
    nrow = 3,
    byrow = TRUE
  )
  rownames(min_data) <- colnames(min_data) <- c("A", "B", "Total")
  min_data
}

# 3. Test Matrix Creation Helpers -----

#' Create a simple weight matrix for testing
#'
#' @param n_classes Number of classes (default 3)
#' @param with_totals Add totals row/column (default TRUE)
#' @return A test matrix
create_simple_test_matrix <- function(n_classes = 3, with_totals = TRUE) {
  if (n_classes == 3) {
    test_matrix <- matrix(
      c(
        50,
        10,
        5,
        15,
        60,
        10,
        8,
        12,
        40
      ),
      nrow = 3,
      byrow = TRUE
    )
  } else {
    test_matrix <- matrix(
      runif(n_classes^2, min = 5, max = 50),
      nrow = n_classes
    )
    diag(test_matrix) <- diag(test_matrix) * 3
  }

  if (with_totals) {
    row_totals <- rowSums(test_matrix)
    col_totals <- colSums(test_matrix)
    test_matrix <- rbind(
      cbind(test_matrix, row_totals),
      c(col_totals, sum(test_matrix))
    )
  }

  rownames(test_matrix) <- colnames(test_matrix) <-
    c(paste0("Class", 1:n_classes), if (with_totals) "Total" else NULL)

  test_matrix
}

#' Create an adjacency matrix for testing
#'
#' @param n Number of nodes (default 3)
#' @param type Type of graph: "simple", "directed", "weighted" (default "simple")
#' @return An adjacency matrix
create_test_adjacency <- function(n = 3, type = "simple") {
  if (type == "simple") {
    adj_matrix <- matrix(
      c(
        0,
        1,
        0,
        1,
        0,
        1,
        0,
        1,
        0
      ),
      nrow = 3,
      byrow = TRUE
    )
  } else if (type == "directed") {
    adj_matrix <- matrix(
      c(
        0,
        1,
        0,
        0,
        0,
        1,
        1,
        0,
        0
      ),
      nrow = 3,
      byrow = TRUE
    )
  } else if (type == "weighted") {
    adj_matrix <- matrix(
      c(
        0,
        2.5,
        0,
        1.2,
        0,
        3.8,
        0,
        0.7,
        0
      ),
      nrow = 3,
      byrow = TRUE
    )
  } else {
    stop("type must be 'simple', 'directed', or 'weighted'")
  }

  if (nrow(adj_matrix) != n || ncol(adj_matrix) != n) {
    adj_matrix <- matrix(runif(n^2), nrow = n)
    diag(adj_matrix) <- 0
  }

  adj_matrix
}

# 4. Test Result Validation Helpers -----

#' Validate MONECA object structure
#'
#' @param seg A moneca object
#' @return TRUE if valid, otherwise throws error
validate_moneca_object <- function(seg) {
  expect_s3_class(seg, "moneca")
  expect_true("segment.list" %in% names(seg))
  expect_true("mat.list" %in% names(seg))
  expect_true(is.list(seg$segment.list))
  expect_true(is.list(seg$mat.list))
  expect_true(length(seg$segment.list) >= 1)
  expect_true(length(seg$mat.list) >= 1)
  invisible(TRUE)
}

#' Check that mobility matrix has valid totals
#'
#' @param mx A mobility matrix with totals
#' @return TRUE if valid, otherwise throws error
validate_mobility_matrix <- function(mx) {
  n_classes <- nrow(mx) - 1

  # Check row totals
  calculated_row_totals <- rowSums(mx[1:n_classes, 1:n_classes])
  actual_row_totals <- mx[1:n_classes, n_classes + 1]
  expect_equal(calculated_row_totals, actual_row_totals)

  # Check column totals
  calculated_col_totals <- colSums(mx[1:n_classes, 1:n_classes])
  actual_col_totals <- mx[n_classes + 1, 1:n_classes]
  expect_equal(calculated_col_totals, actual_col_totals)

  # Check grand total
  expect_equal(
    sum(mx[1:n_classes, 1:n_classes]),
    mx[n_classes + 1, n_classes + 1]
  )

  invisible(TRUE)
}

# 5. Comparative Testing Helpers -----

#' Compare two MONECA results for equivalence
#'
#' @param result1 First moneca object
#' @param result2 Second moneca object
#' @param info Optional info message for expect calls
#' @return TRUE if equivalent, otherwise throws error
expect_moneca_equivalent <- function(result1, result2, info = NULL) {
  # Check structure
  expect_equal(
    length(result1$segment.list),
    length(result2$segment.list),
    info = paste(info, "- same number of levels")
  )

  # Check segment counts at each level
  for (level in seq_along(result1$segment.list)) {
    expect_equal(
      length(result1$segment.list[[level]]),
      length(result2$segment.list[[level]]),
      info = paste(info, sprintf("- Level %d segment count", level))
    )
  }

  # Check exact segment membership
  expect_equal(
    result1$segment.list,
    result2$segment.list,
    info = paste(info, "- segment lists should be identical")
  )

  invisible(TRUE)
}

# 6. No-Margins Test Data Generator -----

#' Generate test data without margins (totals row/column stripped)
#'
#' @param size Character string: "small", "medium", or "large" (or integer for n_classes)
#' @param seed Random seed (default 42)
#' @return A core mobility matrix without totals row/column
get_test_data_no_margins <- function(size = "small", seed = 42) {
  if (is.numeric(size)) {
    mx <- generate_mobility_data(n_classes = size, seed = seed)
  } else {
    mx <- get_test_data(size = size, seed = seed)
  }
  n <- nrow(mx) - 1
  core <- mx[1:n, 1:n]
  core
}

# 7. Large Data Generators (for density reduction tests) -----

#' Generate large mobility data for density reduction testing
#'
#' @param n_classes Number of classes (default 60)
#' @param n_total Total observations (default 30000)
#' @param seed Random seed (default 123)
#' @return A large mobility matrix with totals
get_large_test_data <- function(n_classes = 60, n_total = 30000, seed = 123) {
  generate_mobility_data(
    n_classes = n_classes,
    n_total = n_total,
    immobility_strength = 0.5,
    class_clustering = 0.3,
    noise_level = 0.2,
    seed = seed
  )
}

#' Generate medium-large mobility data for quick density tests
#'
#' @param n_classes Number of classes (default 30)
#' @param n_total Total observations (default 10000)
#' @param seed Random seed (default 456)
#' @return A medium-large mobility matrix
get_medium_large_test_data <- function(
  n_classes = 30,
  n_total = 10000,
  seed = 456
) {
  generate_mobility_data(
    n_classes = n_classes,
    n_total = n_total,
    immobility_strength = 0.6,
    class_clustering = 0.3,
    noise_level = 0.15,
    seed = seed
  )
}

#' Generate very large mobility data (for stress testing)
#'
#' @param n_classes Number of classes (default 100)
#' @param n_total Total observations (default 50000)
#' @param seed Random seed (default 789)
#' @return A very large mobility matrix
get_very_large_test_data <- function(
  n_classes = 100,
  n_total = 50000,
  seed = 789
) {
  generate_mobility_data(
    n_classes = n_classes,
    n_total = n_total,
    immobility_strength = 0.4,
    class_clustering = 0.25,
    noise_level = 0.25,
    seed = seed
  )
}

#' Validate density_reduced object structure
#'
#' @param reduced A density_reduced object
#' @return TRUE if valid, otherwise throws error
validate_density_reduced <- function(reduced) {
  expect_s3_class(reduced, "density_reduced")
  expect_true(inherits(reduced, "matrix"))
  expect_true(!is.null(attr(reduced, "method")))
  expect_true(!is.null(attr(reduced, "normalization")))
  expect_true(!is.null(attr(reduced, "k")))
  expect_true(!is.null(attr(reduced, "original_dims")))
  expect_true(!is.null(attr(reduced, "original_total")))
  expect_true(!is.null(attr(reduced, "reduced_total")))

  # Check matrix structure
  n <- nrow(reduced) - 1
  expect_equal(nrow(reduced), ncol(reduced), info = "Matrix should be square")

  # Check totals consistency
  core_mx <- reduced[1:n, 1:n]
  expect_equal(
    rowSums(core_mx),
    reduced[1:n, n + 1],
    info = "Row totals should match"
  )
  expect_equal(
    colSums(core_mx),
    reduced[n + 1, 1:n],
    info = "Column totals should match"
  )
  expect_equal(
    sum(core_mx),
    reduced[n + 1, n + 1],
    info = "Grand total should match"
  )

  invisible(TRUE)
}

# 8. moneca_fast2() Parity Helpers -----

#' Evaluate an expression discarding printed output and messages
#'
#' moneca() draws a text progress bar at every level; this keeps the test log
#' readable without changing the value returned.
#'
#' @param expr Expression to evaluate
#' @return The value of the expression
quiet_moneca <- function(expr) {
  value <- NULL
  invisible(utils::capture.output(value <- suppressMessages(expr)))
  value
}

#' Append the totals row/column to a core mobility matrix
#'
#' @param core Square matrix of counts without totals
#' @param cat_names Category names (default: row names, or c1..cn)
#' @return The matrix with a "Total" row and column
add_test_margins <- function(core, cat_names = rownames(core)) {
  if (is.null(cat_names)) {
    cat_names <- paste0("c", seq_len(nrow(core)))
  }
  mx <- rbind(cbind(core, rowSums(core)), c(colSums(core), sum(core)))
  dimnames(mx) <- list(c(cat_names, "Total"), c(cat_names, "Total"))
  mx
}

#' Strict comparison of two moneca objects
#'
#' Discrete output (segment.list) is compared with expect_identical();
#' continuous output (mat.list) with expect_equal() and a tight tolerance, so
#' that the test does not depend on the BLAS of the build machine. Dimnames
#' are part of the comparison.
#'
#' @param result The moneca object under test
#' @param reference The reference moneca object
#' @param info Optional label for the failure messages
#' @return TRUE invisibly
expect_moneca_identical <- function(result, reference, info = NULL) {
  expect_identical(
    result$segment.list,
    reference$segment.list,
    info = paste(info, "- segment.list")
  )
  expect_identical(
    length(result$mat.list),
    length(reference$mat.list),
    info = paste(info, "- length of mat.list")
  )
  n_common <- min(length(result$mat.list), length(reference$mat.list))
  for (k in seq_len(n_common)) {
    expect_equal(
      result$mat.list[[k]],
      reference$mat.list[[k]],
      tolerance = 1e-10,
      info = paste(info, sprintf("- mat.list[[%d]]", k))
    )
  }
  expect_equal(
    result$small.cell.reduction,
    reference$small.cell.reduction,
    info = paste(info, "- small.cell.reduction")
  )
  invisible(TRUE)
}
