#' Sample Points from Probability Surface with Multiple Realizations
#'
#' @description
#' Generates multiple realizations of point patterns from a probability mass function (PMF)
#' surface using a vectorized approach. The function supports both deterministic sampling
#' with fixed sample sizes and probabilistic sampling based on population parameters.
#'
#' @param x Single-layer SpatRaster representing spatial distribution. Can be either:
#'   - A PMF where values sum to 1
#'   - Raw density values that will be converted to PMF (except in snap mode)
#' @param n Integer or NULL. Fixed number of samples for deterministic sampling.
#'   Sample counts per iteration must fit in a non-negative R integer.
#'   If specified, overrides probabilistic sampling parameters.
#' @param size Positive finite population size or NULL. For binomial sampling
#'   this must be a whole number.
#'   If NULL and input is density (not PMF), the rounded total of the data
#'   is used.
#' @param prob Numeric between 0 and 1. Probability parameter for sampling methods
#'   (e.g., disease prevalence, detection probability). Negative binomial
#'   sampling requires a strictly positive probability.
#' @param method Character string or function specifying sampling method:
#'   - `"poisson"`: Random size with mean `size * prob`
#'   - `"binomial"`: Random size from binomial(`size`, `prob`)
#'   - `"nbinom"`: Random size from negative binomial(`size`, `prob`)
#'   - custom function: Must return vector of length `iterations`
#' @param iterations Integer. Number of realizations to generate (default = 1)
#' @param evolve_prop Numeric between 0 and 1. Controls sample evolution between iterations:
#'   - 1 (default): Independent sampling, all new samples each iteration
#'   - 0: No new samples, returns only first iteration
#'   - Between 0 and 1: Proportion of samples that evolve each iteration
#' @param seed Integer or NULL. Random seed for reproducibility
#' @param replace_0 Logical. If TRUE, replaces zero values with NA (default = TRUE)
#' @param snap Logical. If TRUE, enters fast mode with minimal validation (default = FALSE)
#' @param ... Additional arguments passed to custom sampling function
#'
#' @return SpatRaster with one layer per realization (or single layer if `evolve_prop = 0`),
#'   containing counts of samples per cell. If `replace_0 = TRUE`, cells with zero
#'   counts contain NA.
#'
#' @examples
#' # Population density on a small grid
#' r <- terra::rast(nrows = 10, ncols = 10)
#' set.seed(1)
#' terra::values(r) <- runif(100) * 100
#'
#' # Independent samples of 50 cases, five iterations
#' samples1 <- sample_pmf(r, n = 50, iterations = 5)
#'
#' # Evolving samples: 30% of cases are redrawn at each iteration
#' samples2 <- sample_pmf(r, n = 50, iterations = 5, evolve_prop = 0.3)
#'
#' # Poisson counts with an expected prevalence of 0.1%
#' samples3 <- sample_pmf(r,
#'   size = 10000,
#'   prob = 0.001,
#'   method = "poisson",
#'   iterations = 10,
#'   evolve_prop = 0.2
#' )
#'
#' @export
#' @md
sample_pmf <- function(x, n = NULL, size = NULL, prob = NULL,
                       method = "poisson", iterations = 1,
                       evolve_prop = 1, seed = NULL, replace_0 = TRUE,
                       snap = FALSE, ...) {
  if (!snap) {
    .chck_sample_pmf(x, n, prob, method, iterations, evolve_prop, seed, replace_0)
    pmf_result <- .chck_n_convert_pmf(x)
    x <- pmf_result$pmf
    if (is.null(size) && is.null(n) && !is.null(pmf_result$total)) {
      size <- round(pmf_result$total)
      if (is.numeric(size) && !is.na(size) && size > 0) {
        message("Using total population ", format(round(size), scientific = FALSE), " as size parameter")
      }
    }
    if (is.null(n) && is.character(method) && is.null(size)) {
      .stop("size must be given when x is already a PMF; it is taken from the ",
           "total only for raw density input")
    }
  } else {
    # Quick check in snap mode
    sum_check <- terra::global(x, "sum", na.rm = TRUE)$sum
    if (abs(sum_check - 1) > 1e-10) {
      message("Input must be PMF in snap mode")
    }
  }

  if (is.null(seed)) {
    # Use the current random stream (R seeds it on first use)
    result <- .sample_pmf_internal(
      x, n, size, prob, method, iterations,
      evolve_prop, replace_0, snap, ...
    )
  } else {
    # Use specified seed via withr
    result <- withr::with_seed(
      seed = seed,
      code = .sample_pmf_internal(
        x, n, size, prob, method, iterations,
        evolve_prop, replace_0, snap, ...
      )
    )
  }

  return(result)
}
#' Internal sampling function (moved from main body)
#' @noRd
.sample_pmf_internal <- function(x, n, size, prob, method, iterations,
                                 evolve_prop, replace_0, snap, ...) {
  # Compute sample sizes (a fixed n takes precedence and is validated there)
  n_samples <- .help_gen_sample_size(
    n = n, size = size, prob = prob,
    method = method, iterations = iterations, ...
  )

  if (evolve_prop == 0) {
    warning("evolve_prop = 0 means no new samples, returning first iteration only")
    # Return single layer with first sample size
    .sample_pmf_core_indp(
      x = x,
      n_samples = n_samples[1],
      iterations = 1,
      replace_0 = replace_0,
      snap = snap
    )
  } else if (evolve_prop == 1) {
    # Use independent sampling
    .sample_pmf_core_indp(
      x = x,
      n_samples = n_samples,
      iterations = iterations,
      replace_0 = replace_0,
      snap = snap
    )
  } else {
    # Use evolving sampling
    .sample_pmf_core_evlv(
      x = x,
      n_samples = n_samples,
      iterations = iterations,
      evolve_prop = evolve_prop,
      replace_0 = replace_0,
      snap = snap
    )
  }
}

#' Validate inputs for sample_pmf
#'
#' @param x SpatRaster input
#' @param n Sample size
#' @param prob Probability parameter
#' @param method Sampling method
#' @param iterations Number of iterations
#' @param evolve_prop Evolution proportion
#' @param seed Optional integer seed
#' @param replace_0 Whether to replace zero counts with NA
#' @noRd
.chck_sample_pmf <- function(x, n, prob, method, iterations, evolve_prop, seed, replace_0) {
  if (!inherits(x, "SpatRaster")) {
    .stop("Input 'x' must be a SpatRaster object")
  }
  if (terra::nlyr(x) != 1) {
    .stop("Input 'x' must have a single layer")
  }

  .chck_positive_integer(iterations, "iterations")
  if (!is.function(method) && !.is_method_name(method, c("poisson", "binomial", "nbinom"))) {
    .stop("Unknown method string. Use 'poisson', 'binomial', 'nbinom', or provide a function")
  }
  if (is.null(n) && is.character(method) && is.null(prob)) {
    .stop("Either n or prob (with size, unless x holds raw density) must be ",
         "specified for built-in methods")
  }
  if (!is.null(prob) && !.is_probability(prob)) {
    .stop("prob must be between 0 and 1")
  }
  if (!.is_probability(evolve_prop)) {
    .stop("evolve_prop must be between 0 and 1")
  }
  if (!is.null(seed) && (!is.numeric(seed) || length(seed) != 1L || !is.finite(seed) ||
                        abs(seed) > .Machine$integer.max || seed != floor(seed))) {
    .stop("seed must be a single integer in the R integer range")
  }
  if (!is.logical(replace_0) || length(replace_0) != 1L || is.na(replace_0)) {
    .stop("replace_0 must be TRUE or FALSE")
  }
}

.is_probability <- function(x) {
  is.numeric(x) && length(x) == 1L && is.finite(x) && x >= 0 && x <= 1
}

#' Check and convert input to PMF
#'
#' @param x SpatRaster input
#' @return List with PMF raster and total population
#' @noRd
.chck_n_convert_pmf <- function(x) {
  total <- .pmf_totals(x)
  if (abs(total - 1) <= 1e-10) {
    return(list(pmf = x, total = NULL))
  }
  list(pmf = x / total, total = total)
}


#' Compute sample sizes for each iteration
#'
#' @param n Fixed sample size
#' @param size Population size
#' @param prob Probability parameter
#' @param method Sampling method
#' @param iterations Number of iterations
#' @param ... Additional arguments for custom methods
#' @return Vector of sample sizes
#' @noRd
.help_gen_sample_size <- function(n = NULL, size = NULL, prob = NULL,
                                  method = "poisson", iterations = 1, ...) {
  # Fixed sample size takes precedence
  if (!is.null(n)) {
    if (!is.numeric(n) || length(n) != 1 || !is.finite(n) || n < 0 || n > .Machine$integer.max ||
        n != round(n)) {
      .stop("n must be a non-negative integer")
    }
    return(rep(n, iterations))
  }

  # Handle custom function first
  if (is.function(method)) {
    result <- do.call(method, list(...))
    if (!is.numeric(result)) {
      .stop("Custom method must return numeric values")
    }
    if (length(result) != iterations) {
      .stop(sprintf("Custom method must return %d values (one per iteration)", iterations))
    }
    if (.any_nonfinite(result) || any(result < 0) || any(result > .Machine$integer.max) ||
        any(result != floor(result))) {
      .stop("Custom method must return non-negative integer values")
    }
    return(result)
  }

  # For built-in methods, we need size and prob
  if (!is.numeric(size) || length(size) != 1L || !is.finite(size) || size <= 0) {
    .stop("Valid size parameter required for probabilistic sampling")
  }

  if (!.is_probability(prob)) {
    .stop("Valid probability parameter (between 0 and 1) required for probabilistic sampling")
  }

  if (method == "binomial" && size != floor(size)) {
    .stop("size must be a whole number for binomial sampling")
  }
  if (method == "nbinom" && (prob == 0 || !is.finite((1 - prob) / prob))) {
    .stop("prob must be positive and give finite odds for negative binomial sampling")
  }
  counts <- switch(method,
    "poisson" = rpois(iterations, lambda = size * prob),
    "binomial" = rbinom(iterations, size = size, prob = prob),
    "nbinom" = rnbinom(iterations, size = size, prob = prob)
  )
  if (.any_nonfinite(counts) || any(counts > .Machine$integer.max)) {
    .stop("Generated sample counts must fit in a non-negative R integer")
  }
  counts
}

#' Generate spatial samples
#'
#' @param x PMF raster
#' @param n_samples Vector of sample sizes
#' @param iterations Number of iterations
#' @param replace_0 Logical for NA replacement
#' @param snap Logical for snap mode
#' @return Multi-layer SpatRaster of samples
#' @noRd
.sample_pmf_core_indp <- function(x, n_samples, iterations, replace_0 = TRUE, snap = FALSE) {
  # Create empty multi-layer template for results
  result <- rast(x, nlyrs = iterations)
  values(result) <- 0

  # Total number of samples across all iterations
  total_n <- sum(n_samples)

  if (total_n > 0) {
    # Sample all points at once with replacement
    sampled_cells <- spatSample(x,
      size = total_n,
      method = "weights",
      cells = TRUE,
      replace = TRUE
    )$cell

    # Generate layer indices corresponding to each sample
    layer_indices <- rep(1:iterations, times = n_samples)

    # Compute linear indices for (cell, layer) pairs
    ncells <- ncell(x)
    linear_index <- sampled_cells + (layer_indices - 1) * ncells

    # Tabulate counts for each (cell, layer) pair
    counts <- tabulate(linear_index, nbins = ncells * iterations)

    # Reshape counts into a matrix with ncells rows and iterations columns
    dim(counts) <- c(ncells, iterations)

    # Replace zero values with NA if requested
    if (replace_0) {
      counts[counts == 0] <- NA
    }

    # Assign counts to the result raster
    values(result) <- counts
  } else if (replace_0) {
    # If no samples and replace_0 is TRUE, set all values to NA
    values(result) <- NA
  }

  return(result)
}

#' Estimate new sample
#' @noRd
.help_est_new_sample <- function(input_vector, evolve_prop) {
  # Round retained samples from previous iteration
  retained <- round(c(0, head(input_vector, -1)) * (1 - evolve_prop))

  # New samples needed = target - retained
  new_n <- pmax(input_vector - retained, 0)

  # Old samples to keep = target - new samples
  old_n <- input_vector - new_n

  list(new_n = new_n, old_n = old_n)
}

#' Generate evolving spatial samples across iterations
#' @noRd
.sample_pmf_core_evlv <- function(x, n_samples, iterations,
                                  evolve_prop = 0.1,
                                  replace_0 = TRUE, snap = FALSE) {
  # Create empty multi-layer template for results
  result <- rast(x, nlyrs = iterations)

  total_n <- sum(n_samples)
  if (total_n == 0) {
    values(result) <- if (replace_0) NA_real_ else 0
    return(result)
  }

  # Calculate new and retained sample counts
  sample_est <- .help_est_new_sample(n_samples, evolve_prop)
  new_n <- sample_est$new_n
  old_n <- sample_est$old_n

  total_new_n <- sum(new_n)

  # Initialize storage for all cell indices
  all_cells <- rep(NA_real_, total_n)

  # Sample new points according to weights
  if (total_new_n > 0) {
    sampled_cells <- spatSample(x,
      size = total_new_n,
      method = "weights",
      cells = TRUE,
      replace = TRUE
    )$cell
    # Assign new samples
    all_cells[1:total_new_n] <- sampled_cells
  }

  # 1. Indices for new samples
  layer_indices_1 <- rep(1:iterations, times = new_n)

  # 2. Indices for old (retained) samples
  layer_indices_2 <- rep(1:iterations, times = old_n)

  # Combine the two sets of indices
  layer_indices <- c(layer_indices_1, layer_indices_2)
  # Handle sample retention for iterations > 1
  if (iterations > 1) {
    for (i in 2:iterations) {
      # Identify unfilled positions for current iteration
      idx_current <- which(layer_indices == i & is.na(all_cells))
      if (length(idx_current) > 0) {
        # Get samples from previous iteration
        idx_previous <- which(layer_indices == (i - 1))
        retained <- sample.int(length(idx_previous), size = length(idx_current))
        all_cells[idx_current] <- all_cells[idx_previous[retained]]
      }
    }
  }

  # Compute linear indices and counts in one pass
  ncells <- ncell(x)
  linear_index <- all_cells + (layer_indices - 1) * ncells
  counts <- tabulate(linear_index, nbins = ncells * iterations)
  dim(counts) <- c(ncells, iterations)

  # Replace zeros with NA if requested
  if (replace_0) {
    counts[counts == 0] <- NA
  }

  # Assign counts to result raster
  values(result) <- counts

  return(result)
}
