#' Generate Realistic Synthetic Mobility Data
#'
#' Creates synthetic social mobility tables with configurable patterns that mimic
#' real-world mobility structures. This function is essential for testing moneca
#' algorithms, creating examples, and understanding how different mobility patterns
#' affect segmentation results.
#'
#' @param n_classes Integer specifying the number of social classes or occupational
#'   categories. Must be at least 2. Default is 10.
#' @param n_total Integer specifying the total sample size (number of individuals).
#'   Must be at least as large as n_classes. Default is 10000.
#' @param immobility_strength Numeric value (0-1) controlling the strength of
#'   diagonal immobility (tendency to remain in origin class). Higher values create
#'   more rigid class structures. Default is 0.6.
#' @param class_clustering Numeric value (0-1) controlling the tendency for mobility
#'   between adjacent classes in the social hierarchy. Higher values create more
#'   gradual, short-distance mobility. Default is 0.3.
#' @param noise_level Numeric value (0-1) controlling the amount of random mobility
#'   between non-adjacent classes. Higher values create more chaotic mobility patterns.
#'   Default is 0.1.
#' @param class_names Character vector of names for the social classes. If NULL,
#'   classes are named "Class 1", "Class 2", etc. Length must equal n_classes.
#' @param seed Integer for random seed to ensure reproducible results. Default is NULL
#'   (no seed set).
#' @param emission_noise Optional list controlling injection of label-mobility
#'   noise. When `NULL` (default) the function is byte-identical to the
#'   no-noise version. When supplied, must be a list with optional elements:
#'   * `n_labels_per_class`: integer scalar or integer vector of length
#'     `n_classes` giving the number of additional twin codes per latent class
#'     (default 1).
#'   * `emission_strength`: numeric scalar in `[0, 1)` giving the probability
#'     that an individual is observed under a twin code rather than the
#'     primary code of its latent class (default 0.3).
#'   * `twin_naming`: character, one of `"suffix"` (default; produces e.g.
#'     `"Class 1.a"`, `"Class 1.b"`) or `"numeric"` (e.g. `"Class 1_1"`).
#'   See Details for the conceptual model.
#'
#' @return A square matrix in moneca format with:
#'   \describe{
#'     \item{Core matrix}{Upper-left (n_classes x n_classes) contains mobility flows}
#'     \item{Row margins}{Last column contains origin class totals}
#'     \item{Column margins}{Last row contains destination class totals}
#'     \item{Grand total}{Bottom-right cell contains total sample size}
#'   }
#'   The matrix includes row and column names for easy interpretation. When
#'   `emission_noise` is supplied, the matrix is expanded to the full set of
#'   observed codes and carries two attributes:
#'   * `true_class_map`: a `data.frame` with columns `observed_code` (matching
#'     row/colnames), `true_class` (the latent class name), and `is_primary`
#'     (`TRUE` for the primary code of each latent class).
#'   * `emission_specification`: the (defaulted) `emission_noise` list, for
#'     auditability.
#'
#' @details
#' This function generates mobility data using a hierarchical model that reflects
#' common patterns in social mobility research:
#'
#' \enumerate{
#'   \item \strong{Diagonal Dominance}: Most people remain in their origin class
#'   \item \strong{Distance Effects}: Mobility is more likely between adjacent classes
#'   \item \strong{Marginal Heterogeneity}: Class sizes vary realistically
#'   \item \strong{Random Component}: Some unpredictable mobility occurs
#' }
#'
#' The generated data can be used to test how different mobility regimes affect
#' moneca segmentation and to create realistic examples for demonstrations.
#'
#' Parameter combinations:
#' \itemize{
#'   \item High immobility + low clustering = rigid class boundaries
#'   \item Low immobility + high clustering = fluid but structured mobility
#'   \item High noise = chaotic mobility patterns
#'   \item Balanced parameters = realistic social mobility
#' }
#'
#' **Label-mobility model.** When `emission_noise` is supplied, the matrix is
#' first computed on `n_classes` latent (true) classes exactly as in the
#' no-noise case, and only the final step is augmented: each latent class
#' \eqn{k} is expanded into `1 + n_labels_per_class[k]` observed codes (one
#' primary and one or more "twins"). For every individual whose latent origin
#' is \eqn{k}, the observed origin code is drawn independently as
#' \eqn{P(\text{primary}_k) = 1 - \text{emission\_strength}} and
#' \eqn{P(\text{twin}_{k,t}) = \text{emission\_strength} /
#' \text{n\_twins}_k}; the observed destination code is drawn analogously
#' from the destination latent class. The resulting matrix on observed codes
#' therefore contains both genuine inter-class transitions (smeared across
#' each latent class's emission cluster) and spurious within-latent-class
#' transitions, the latter being the "label-mobility" signal that downstream
#' detectors such as [detect_label_twins()] aim to recover.
#'
#' @examples
#' # Basic synthetic data with default parameters
#' basic_data <- generate_mobility_data()
#' print(basic_data[1:6, 1:6])  # Show first 5 classes plus totals
#'
#' # Small example for quick testing
#' test_data <- generate_mobility_data(
#'   n_classes = 5,
#'   n_total = 1000,
#'   immobility_strength = 0.7,
#'   class_clustering = 0.2,
#'   seed = 42
#' )
#'
#' # Professional class structure with custom names
#' professional_data <- generate_mobility_data(
#'   n_classes = 6,
#'   n_total = 5000,
#'   class_names = c("Upper", "Upper-Middle", "Middle",
#'                   "Lower-Middle", "Working", "Lower"),
#'   immobility_strength = 0.5,
#'   class_clustering = 0.4,
#'   seed = 123
#' )
#'
#' # Highly fluid mobility regime
#' fluid_data <- generate_mobility_data(
#'   n_classes = 8,
#'   immobility_strength = 0.3,
#'   class_clustering = 0.1,
#'   noise_level = 0.3
#' )
#'
#' # With label-mobility noise: each true class spawns 2 twin codes
#' noisy_data <- generate_mobility_data(
#'   n_classes = 4,
#'   n_total = 2000,
#'   seed = 42,
#'   emission_noise = list(
#'     n_labels_per_class = 2,
#'     emission_strength = 0.25,
#'     twin_naming = "suffix"
#'   )
#' )
#' true_map <- attr(noisy_data, "true_class_map")
#' head(true_map)
#'
#' # Use in moneca analysis
#' seg <- moneca(test_data, segment.levels = 3)
#' \dontrun{
#' plot_moneca_ggraph(seg, title = "Synthetic Mobility Analysis")
#' }
#'
#' @seealso
#' \code{\link{moneca}} for analyzing the generated data,
#' \code{\link{generate_example_datasets}} for predefined examples,
#' \code{\link{plot_moneca_ggraph}} for visualizing results,
#' \code{\link{detect_label_twins}} for recovering planted label-twin pairs
#'
#' @export
generate_mobility_data <- function(
  n_classes = 10,
  n_total = 10000,
  immobility_strength = 0.6,
  class_clustering = 0.3,
  noise_level = 0.1,
  class_names = NULL,
  seed = NULL,
  emission_noise = NULL
) {
  if (!is.null(seed)) {
    set.seed(seed)
  }

  # Validate parameters
  if (n_classes < 2) {
    stop("n_classes must be at least 2")
  }
  if (n_total < n_classes) {
    stop("n_total must be at least as large as n_classes")
  }
  if (immobility_strength < 0 || immobility_strength > 1) {
    stop("immobility_strength must be between 0 and 1")
  }
  if (class_clustering < 0 || class_clustering > 1) {
    stop("class_clustering must be between 0 and 1")
  }
  if (noise_level < 0 || noise_level > 1) {
    stop("noise_level must be between 0 and 1")
  }

  # Create class names if not provided
  if (is.null(class_names)) {
    class_names <- paste("Class", 1:n_classes)
  } else if (length(class_names) != n_classes) {
    stop("Length of class_names must equal n_classes")
  }

  # Initialize mobility matrix
  mobility_matrix <- matrix(0, nrow = n_classes, ncol = n_classes)

  # Generate marginal distributions (class sizes)
  # Use a slightly skewed distribution to make it more realistic
  class_probs <- rgamma(n_classes, shape = 2, rate = 1)
  class_probs <- class_probs / sum(class_probs)

  # Origin class sizes
  origin_sizes <- as.integer(n_total * class_probs)
  # Adjust for rounding
  origin_sizes[1] <- origin_sizes[1] + (n_total - sum(origin_sizes))

  # Generate mobility for each origin class
  for (i in 1:n_classes) {
    n_from_class <- origin_sizes[i]

    # Base probability for staying in same class
    probs <- rep(noise_level / n_classes, n_classes)

    # Increase probability of staying in same class
    probs[i] <- probs[i] + immobility_strength

    # Add clustering effect (mobility to adjacent classes)
    if (class_clustering > 0) {
      # Adjacent classes get higher probabilities
      if (i > 1) {
        probs[i - 1] <- probs[i - 1] + class_clustering / 2
      }
      if (i < n_classes) {
        probs[i + 1] <- probs[i + 1] + class_clustering / 2
      }

      # Second-order adjacent classes get smaller boost
      if (i > 2) {
        probs[i - 2] <- probs[i - 2] + class_clustering / 4
      }
      if (i < n_classes - 1) probs[i + 2] <- probs[i + 2] + class_clustering / 4
    }

    # Normalize probabilities
    probs <- probs / sum(probs)

    # Generate mobility from this class
    destinations <- sample(
      1:n_classes,
      n_from_class,
      prob = probs,
      replace = TRUE
    )
    mobility_counts <- table(factor(destinations, levels = 1:n_classes))
    mobility_matrix[i, ] <- as.integer(mobility_counts)
  }

  # Add row and column totals (moneca format requirement)
  row_totals <- rowSums(mobility_matrix)
  col_totals <- colSums(mobility_matrix)
  total_total <- sum(mobility_matrix)

  # Create final matrix with margins
  final_matrix <- matrix(0, nrow = n_classes + 1, ncol = n_classes + 1)
  final_matrix[1:n_classes, 1:n_classes] <- mobility_matrix
  final_matrix[1:n_classes, n_classes + 1] <- row_totals
  final_matrix[n_classes + 1, 1:n_classes] <- col_totals
  final_matrix[n_classes + 1, n_classes + 1] <- total_total

  # Add names
  all_names <- c(class_names, "Total")
  rownames(final_matrix) <- all_names
  colnames(final_matrix) <- all_names

  # Optional label-mobility emission noise
  # When emission_noise is NULL, the function returns here so the result is
  # byte-identical to the no-noise implementation (no extra RNG draws, no
  # attributes attached).
  if (is.null(emission_noise)) {
    return(final_matrix)
  }

  .apply_emission_noise(
    final_matrix = final_matrix,
    class_names = class_names,
    n_classes = n_classes,
    emission_noise = emission_noise
  )
}

# Helper: expand a latent-class mobility matrix into observed codes -----

#' Expand a Latent-Class Mobility Matrix into Observed Codes
#'
#' Internal helper that injects label-mobility noise into a finished
#' latent-class mobility matrix (with margins) by expanding each latent class
#' into a primary code and one or more twin codes, then re-drawing the
#' observed origin and destination codes for every transition.
#'
#' @param final_matrix Square mobility matrix with margins on the latent
#'   classes (as produced by [generate_mobility_data()] without
#'   `emission_noise`).
#' @param class_names Character vector of latent class names (length
#'   `n_classes`).
#' @param n_classes Integer number of latent classes.
#' @param emission_noise List as documented in [generate_mobility_data()].
#'
#' @return The expanded mobility matrix on observed codes (with margins),
#'   carrying `true_class_map` and `emission_specification` attributes.
#'
#' @keywords internal
.apply_emission_noise <- function(
  final_matrix,
  class_names,
  n_classes,
  emission_noise
) {
  if (!is.list(emission_noise)) {
    stop("'emission_noise' must be a list or NULL.", call. = FALSE)
  }

  # Resolve emission parameters with defaults
  n_labels_per_class <- emission_noise$n_labels_per_class
  if (is.null(n_labels_per_class)) {
    n_labels_per_class <- 1L
  }
  if (length(n_labels_per_class) == 1L) {
    n_labels_per_class <- rep(as.integer(n_labels_per_class), n_classes)
  } else {
    n_labels_per_class <- as.integer(n_labels_per_class)
  }
  if (length(n_labels_per_class) != n_classes) {
    stop(
      "'n_labels_per_class' must be a scalar or a vector of length n_classes.",
      call. = FALSE
    )
  }
  if (any(n_labels_per_class < 0)) {
    stop("'n_labels_per_class' values must be non-negative.", call. = FALSE)
  }

  emission_strength <- emission_noise$emission_strength
  if (is.null(emission_strength)) {
    emission_strength <- 0.3
  }
  if (
    !is.numeric(emission_strength) ||
      length(emission_strength) != 1L ||
      emission_strength < 0 ||
      emission_strength >= 1
  ) {
    stop(
      "'emission_strength' must be a single number in [0, 1).",
      call. = FALSE
    )
  }

  twin_naming <- emission_noise$twin_naming
  if (is.null(twin_naming)) {
    twin_naming <- "suffix"
  }
  twin_naming <- match.arg(twin_naming, c("suffix", "numeric"))

  # Build observed-code labels per latent class
  observed_per_class <- vector("list", n_classes)
  is_primary_per_class <- vector("list", n_classes)
  for (k in seq_len(n_classes)) {
    n_total_codes_k <- 1L + n_labels_per_class[k]
    base <- class_names[k]
    codes_k <- character(n_total_codes_k)
    codes_k[1] <- base
    if (n_total_codes_k > 1L) {
      if (identical(twin_naming, "suffix")) {
        # Use ".a", ".b", ... up to the 26th twin, then fall back to ".aa",
        # ".ab", ... in lockstep with base R's letter helpers.
        twin_idx <- seq_len(n_labels_per_class[k])
        suffix <- vapply(
          twin_idx,
          function(t) {
            if (t <= 26L) {
              letters[t]
            } else {
              # Two-letter excedent: ".aa", ".ab", ...
              q <- (t - 1L) %/% 26L
              r <- ((t - 1L) %% 26L) + 1L
              paste0(letters[q], letters[r])
            }
          },
          character(1L)
        )
        codes_k[-1] <- paste0(base, ".", suffix)
      } else {
        codes_k[-1] <- paste0(base, "_", seq_len(n_labels_per_class[k]))
      }
    }
    observed_per_class[[k]] <- codes_k
    is_primary_per_class[[k]] <- c(TRUE, rep(FALSE, n_labels_per_class[k]))
  }

  # Flat lookup tables
  observed_codes <- unlist(observed_per_class, use.names = FALSE)
  true_class_vec <- rep(
    class_names,
    vapply(observed_per_class, length, integer(1L))
  )
  is_primary_vec <- unlist(is_primary_per_class, use.names = FALSE)

  n_obs <- length(observed_codes)
  if (anyDuplicated(observed_codes) > 0L) {
    stop(
      "Generated observed codes are not unique; rename class_names or change ",
      "twin_naming.",
      call. = FALSE
    )
  }

  # Inner latent-class mobility (excluding the margin row/col)
  inner <- final_matrix[seq_len(n_classes), seq_len(n_classes), drop = FALSE]

  # Per-class emission probability vectors:
  #   primary: 1 - emission_strength
  #   each twin: emission_strength / n_twins (if any twins exist)
  emission_probs <- vector("list", n_classes)
  for (k in seq_len(n_classes)) {
    n_twins_k <- n_labels_per_class[k]
    if (n_twins_k == 0L) {
      emission_probs[[k]] <- 1
    } else {
      emission_probs[[k]] <- c(
        1 - emission_strength,
        rep(emission_strength / n_twins_k, n_twins_k)
      )
    }
  }

  # Map each latent class to the indices of its observed codes in
  # the flat observed_codes vector.
  code_offsets <- c(0L, cumsum(vapply(observed_per_class, length, integer(1L))))
  class_to_obs_idx <- vector("list", n_classes)
  for (k in seq_len(n_classes)) {
    class_to_obs_idx[[k]] <- seq.int(
      from = code_offsets[k] + 1L,
      length.out = length(observed_per_class[[k]])
    )
  }

  # Expand: redistribute each cell of the latent matrix across observed codes
  obs_inner <- matrix(0L, nrow = n_obs, ncol = n_obs)
  for (i in seq_len(n_classes)) {
    p_i <- emission_probs[[i]]
    idx_i <- class_to_obs_idx[[i]]
    for (j in seq_len(n_classes)) {
      n_ij <- inner[i, j]
      if (n_ij == 0L) {
        next
      }
      p_j <- emission_probs[[j]]
      idx_j <- class_to_obs_idx[[j]]

      # Draw the observed origin and destination independently for each of
      # the n_ij individuals. Use sample.int() on positional indices to avoid
      # the base-R sample() length-1 quirk when idx_i has a single element.
      origins <- idx_i[sample.int(
        length(idx_i),
        size = n_ij,
        replace = TRUE,
        prob = p_i
      )]
      destinations <- idx_j[sample.int(
        length(idx_j),
        size = n_ij,
        replace = TRUE,
        prob = p_j
      )]

      # Accumulate counts via factor/table for vectorised aggregation
      pair_counts <- table(
        factor(origins, levels = idx_i),
        factor(destinations, levels = idx_j)
      )
      obs_inner[idx_i, idx_j] <- obs_inner[idx_i, idx_j] +
        as.matrix(pair_counts)
    }
  }

  # Reassemble with margins
  row_totals <- rowSums(obs_inner)
  col_totals <- colSums(obs_inner)
  grand_total <- sum(obs_inner)

  out <- matrix(0L, nrow = n_obs + 1L, ncol = n_obs + 1L)
  out[seq_len(n_obs), seq_len(n_obs)] <- obs_inner
  out[seq_len(n_obs), n_obs + 1L] <- row_totals
  out[n_obs + 1L, seq_len(n_obs)] <- col_totals
  out[n_obs + 1L, n_obs + 1L] <- grand_total

  all_names <- c(observed_codes, "Total")
  rownames(out) <- all_names
  colnames(out) <- all_names

  # Attach metadata
  true_class_map <- data.frame(
    observed_code = observed_codes,
    true_class = true_class_vec,
    is_primary = is_primary_vec,
    stringsAsFactors = FALSE
  )
  attr(out, "true_class_map") <- true_class_map
  attr(out, "emission_specification") <- list(
    n_labels_per_class = n_labels_per_class,
    emission_strength = emission_strength,
    twin_naming = twin_naming
  )
  out
}

#' Generate Predefined Example Datasets
#'
#' Creates a collection of predefined mobility datasets with different structural
#' characteristics. These examples are useful for tutorials, testing different
#' moneca parameters, and demonstrating various mobility regime types.
#'
#' @return A named list containing mobility matrices with different characteristics:
#'   \describe{
#'     \item{simple}{Small 4-class example with clear segmentation}
#'     \item{complex}{Larger 8-class example with hierarchical structure}
#'     \item{rigid}{High immobility example showing strong class boundaries}
#'     \item{fluid}{Low immobility example with extensive mobility}
#'     \item{polarized}{Example with strong upper/lower class divide}
#'     \item{gradual}{Example with smooth class transitions}
#'   }
#'   Each matrix is in standard moneca format with row/column totals.
#'
#' @details
#' This function provides ready-to-use examples that demonstrate different types
#' of social mobility structures:
#'
#' \itemize{
#'   \item \strong{Simple}: Good for learning moneca basics
#'   \item \strong{Complex}: Tests algorithm performance on larger structures
#'   \item \strong{Rigid}: Shows segmentation in low-mobility societies
#'   \item \strong{Fluid}: Tests segmentation in high-mobility contexts
#'   \item \strong{Polarized}: Demonstrates class divide patterns
#'   \item \strong{Gradual}: Shows continuous mobility gradients
#' }
#'
#' These examples are particularly useful for:
#' \itemize{
#'   \item Tutorial and teaching materials
#'   \item Comparing moneca parameters across mobility types
#'   \item Testing visualization functions
#'   \item Benchmarking algorithm performance
#' }
#'
#' @examples
#' \dontrun{
#' # Load all example datasets
#' examples <- generate_example_datasets()
#' names(examples)
#'
#' # Examine the simple example
#' print(examples$simple)
#'
#' # Compare different mobility regimes
#' rigid_seg <- moneca(examples$rigid, segment.levels = 3)
#' fluid_seg <- moneca(examples$fluid, segment.levels = 3)
#'
#' # Visualize different structures
#' plot_moneca_ggraph(rigid_seg, title = "Rigid Class Structure")
#' plot_moneca_ggraph(fluid_seg, title = "Fluid Mobility Regime")
#' }
#'
#' @seealso
#' \code{\link{generate_mobility_data}} for custom synthetic data,
#' \code{\link{moneca}} for analysis,
#' \code{\link{plot_moneca_ggraph}} for visualization
#'
#' @keywords internal
generate_example_datasets <- function() {
  list(
    # Simple 5-class system
    simple = generate_mobility_data(
      n_classes = 5,
      n_total = 2000,
      immobility_strength = 0.7,
      class_clustering = 0.2,
      class_names = c("Upper", "Upper-Mid", "Middle", "Lower-Mid", "Working"),
      seed = 42
    ),

    # Complex 8-class system with strong clustering
    complex = generate_mobility_data(
      n_classes = 8,
      n_total = 5000,
      immobility_strength = 0.5,
      class_clustering = 0.4,
      noise_level = 0.1,
      class_names = paste("Occupation", 1:8),
      seed = 123
    ),

    # Highly mobile society
    fluid = generate_mobility_data(
      n_classes = 6,
      n_total = 3000,
      immobility_strength = 0.3,
      class_clustering = 0.1,
      noise_level = 0.6,
      class_names = c(
        "Elite",
        "Professional",
        "Managerial",
        "Skilled",
        "Semi-skilled",
        "Unskilled"
      ),
      seed = 456
    ),

    # Rigid class system
    rigid = generate_mobility_data(
      n_classes = 4,
      n_total = 1500,
      immobility_strength = 0.9,
      class_clustering = 0.05,
      noise_level = 0.05,
      class_names = c(
        "Aristocracy",
        "Bourgeoisie",
        "Petite-Bourgeoisie",
        "Proletariat"
      ),
      seed = 789
    )
  )
}
