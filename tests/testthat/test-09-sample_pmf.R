# sample_pmf(): count realizations drawn from a PMF raster.

# A fixed 5 x 5 PMF (or the raw weights behind it); no random draws.
sample_test_pmf <- function(normalized = TRUE, nrows = 5, ncols = 5) {
  w <- seq_len(nrows * ncols) %% 7 + 1
  toy_rast(if (normalized) w / sum(w) else w, nrows, ncols)
}

layer_sums <- function(x) unname(colSums(terra::values(x), na.rm = TRUE))

test_that("sample_pmf validates its inputs", {
  pmf <- sample_test_pmf()

  expect_error(sample_pmf(as.matrix(terra::values(pmf)), n = 10),
               "must be a SpatRaster")
  expect_error(sample_pmf(pmf, method = "poisson"), "Either n or prob")
  # size comes from the total only for raw density input
  expect_error(sample_pmf(pmf, prob = 0.1), "size must be given when x is already a PMF")
  expect_error(sample_pmf(pmf, size = 100, prob = 1.5), "prob must be between 0 and 1")
  expect_error(sample_pmf(pmf, n = 10, evolve_prop = 2),
               "evolve_prop must be between 0 and 1")
  expect_error(sample_pmf(pmf, n = 10, iterations = 0),
               "iterations must be a positive integer")
  expect_error(sample_pmf(pmf, n = 10, method = "invalid"), "Unknown method string")
  for (method in list(factor("binomial"), 1L, c("poisson", "binomial"))) {
    expect_error(sample_pmf(pmf, size = 10, prob = 1, method = method), "Unknown method string")
  }
  expect_error(sample_pmf(pmf, n = 10, iterations = 2^31), "iterations must be a positive integer")
  expect_error(sample_pmf(pmf, n = 10, seed = 1.9), "seed must be a single integer")
  expect_error(sample_pmf(pmf, n = 10, replace_0 = NA), "replace_0 must be")
  expect_error(sample_pmf(pmf, n = 10, evolve_prop = NA_real_), "evolve_prop must be")
  expect_error(sample_pmf(pmf, size = 10, prob = c(0, 1)), "prob must be")
  expect_error(sample_pmf(pmf, size = Inf, prob = 1), "Valid size")
  expect_error(sample_pmf(pmf, size = 1.5, prob = 1, method = "binomial"), "whole number")
  expect_error(sample_pmf(pmf, size = 10, prob = 0, method = "nbinom"), "prob must be positive")
  expect_error(sample_pmf(toy_rast(0, 5, 5), n = 10), "Sum of all values")
  expect_error(sample_pmf(toy_rast(NA_real_, 5, 5), n = 10), "only NA values")
  expect_error(sample_pmf(toy_rast(c(-1, 2), 1, 2), n = 0), "values in x must be >= 0")
  for (n in list(-1, 2.5, NA_real_, Inf, 2^31, c(1, 2), TRUE)) {
    expect_error(sample_pmf(pmf, n = n), "n must be a non-negative integer")
  }
  expect_error(sample_pmf(pmf, n = -1, snap = TRUE), "n must be a non-negative integer")
  expect_error(sample_pmf(c(pmf, pmf), n = 10), "single layer")

  bad_method <- function(value) function() value
  expect_error(sample_pmf(pmf, method = bad_method("a")), "must return numeric")
  expect_error(sample_pmf(pmf, method = bad_method(c(1, 2))), "must return 1 values")
  expect_error(sample_pmf(pmf, method = bad_method(-1)), "non-negative integer")
  expect_error(sample_pmf(pmf, method = bad_method(1.5)), "non-negative integer")
  expect_error(sample_pmf(pmf, method = bad_method(NA_real_)), "non-negative integer")
  expect_error(.help_gen_sample_size(method = bad_method(2^31)), "non-negative integer")
  expect_error(.help_gen_sample_size(size = 2^31, prob = 1, method = "binomial"), "Generated sample counts")
})

test_that("each realization holds the drawn number of samples", {
  pmf <- sample_test_pmf()
  seed <- 42

  fixed <- sample_pmf(pmf, n = 50, iterations = 3, seed = seed)
  expect_equal(terra::nlyr(fixed), 3)
  expect_equal(layer_sums(fixed), c(50, 50, 50))

  # Built-in methods draw one sample size per iteration from their law.
  draws <- list(
    poisson = withr::with_seed(seed, rpois(4, 1000 * 0.05)),
    binomial = withr::with_seed(seed, rbinom(4, 1000, 0.05)),
    nbinom = withr::with_seed(seed, rnbinom(4, 1000, 0.05))
  )
  for (method in names(draws)) {
    sampled <- sample_pmf(pmf, size = 1000, prob = 0.05, method = method,
                          iterations = 4, seed = seed)
    expect_equal(layer_sums(sampled), draws[[method]], info = method)
  }

  # A custom method sets the sample size directly; with raw weights the total
  # is reported as the size parameter.
  expect_message(
    custom <- sample_pmf(sample_test_pmf(normalized = FALSE),
                         method = function(k) k, k = 30, seed = seed),
    "Using total population"
  )
  expect_equal(layer_sums(custom), 30)

  # A fractional total is rounded before it is used as a binomial size.
  expect_message(
    rounded <- sample_pmf(toy_rast(c(0.5, 2, 3), 1, 3), prob = 0.5,
                          method = "binomial", seed = seed),
    "Using total population 6"
  )
  expect_true(layer_sums(rounded) <= 6)

  # Raw density with only prob: the total is the size parameter.
  raw <- sample_test_pmf(normalized = FALSE)
  expect_message(
    from_total <- sample_pmf(raw, prob = 0.5, method = "binomial", seed = seed),
    "Using total population"
  )
  expect_equal(
    layer_sums(from_total),
    layer_sums(sample_pmf(sample_test_pmf(), size = sum(terra::values(raw)),
                          prob = 0.5, method = "binomial", seed = seed))
  )
})

test_that("zero cells are NA unless replace_0 = FALSE", {
  pmf <- sample_test_pmf()

  sparse <- terra::values(sample_pmf(pmf, n = 3, seed = 1))[, 1]
  kept <- terra::values(sample_pmf(pmf, n = 3, replace_0 = FALSE, seed = 1))[, 1]
  expect_true(all(is.na(sparse) | sparse > 0))
  expect_equal(kept, ifelse(is.na(sparse), 0, sparse))

  for (prop in c(1, 0.1)) {
    empty <- sample_pmf(pmf, n = 0, iterations = 2, evolve_prop = prop)
    zeros <- sample_pmf(pmf, n = 0, iterations = 2, evolve_prop = prop, replace_0 = FALSE)
    expect_equal(unname(is.na(terra::values(empty))), matrix(TRUE, terra::ncell(pmf), 2))
    expect_equal(unname(terra::values(zeros)), matrix(0, terra::ncell(pmf), 2))
  }
  expect_equal(layer_sums(sample_pmf(sample_test_pmf(nrows = 1, ncols = 1),
                                     n = 10, seed = 1)), 10)
})

test_that("evolve_prop controls how samples carry over between iterations", {
  pmf <- sample_test_pmf()

  expect_warning(
    frozen <- sample_pmf(pmf, n = 100, iterations = 5, evolve_prop = 0, seed = 1),
    "evolve_prop = 0"
  )
  expect_equal(terra::nlyr(frozen), 1)
  expect_equal(layer_sums(frozen), 100)

  # A single retained draw stays in the only cell with positive probability.
  point_mass <- toy_rast(c(0, 0, 0, 1), 1, 4)
  retained <- sample_pmf(point_mass, n = 1, iterations = 4, evolve_prop = 0.1,
                         replace_0 = FALSE, seed = 42)
  expect_equal(unname(terra::values(retained)), matrix(c(0, 0, 0, 1), 4, 4))

  for (prop in c(0.001, 0.5, 0.999)) {
    evolving <- sample_pmf(pmf, n = 100, iterations = 5, evolve_prop = prop,
                           seed = 1)
    expect_equal(layer_sums(evolving), rep(100, 5), info = prop)
  }

  # Retained samples make consecutive realizations positively correlated.
  partial <- terra::values(sample_pmf(pmf, n = 100, iterations = 5,
                                      evolve_prop = 0.5, replace_0 = FALSE,
                                      seed = 42))
  expect_true(all(diag(cor(partial[, -5], partial[, -1])) > 0))
})

test_that("samples follow the PMF and seeds reproduce them", {
  pmf <- transform_pmf(toy_rast(seq(0.1, 1, length.out = 100), 10, 10))
  many <- sample_pmf(pmf, n = 10000, replace_0 = FALSE, seed = 42)
  expect_gt(cor(terra::values(many)[, 1] / 10000, terra::values(pmf)[, 1]), 0.7)

  small <- sample_test_pmf()
  first <- sample_pmf(small, n = 100, seed = 42)
  expect_equal(terra::values(sample_pmf(small, n = 100, seed = 42)),
               terra::values(first))
  expect_false(identical(terra::values(sample_pmf(small, n = 100, seed = 43)),
                         terra::values(first)))

  # A given seed leaves the caller's random stream untouched.
  local_test_seed(1)
  before <- .Random.seed
  sample_pmf(small, n = 10, seed = 42)
  expect_identical(.Random.seed, before)

  # In snap mode the input is not converted, only flagged.
  expect_message(sample_pmf(sample_test_pmf(normalized = FALSE), n = 5,
                            snap = TRUE, seed = 1),
                 "must be PMF in snap mode")
})
