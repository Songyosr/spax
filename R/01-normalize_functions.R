#' Normalize Spatial Weights
#'
#' @description
#' Normalizes weights using different methods with support for outside options.
#'
#' @param x Numeric vector, matrix, or SpatRaster of weights. The built-in
#'   methods require non-negative weights; a custom method receives `x` as is.
#' @param method Character string specifying normalization method:
#'   * `"standard"`: divide by sum + a0 (default)
#'   * `"semi"`: normalize only if sum + a0 > 1
#'   * `"reference"`: normalize by reference value
#'   * `"identity"`: return unchanged
#'   * or a custom `function(x, ...)`
#' @param ref_value Optional reference value for "reference" method. When
#'   `NULL`, the maximum of `x` is used; for a SpatRaster that is each cell's
#'   maximum across layers.
#' @param a0 Non-negative numeric value representing outside option weight (default = 0)
#' @param snap Logical; if TRUE, avoid input validation
#' @param ... Additional arguments passed to custom normalization function
#' @return Object of the same class as input containing normalized weights.
#'   A SpatRaster is normalized cell by cell across its layers.
#' @examples
#' library(terra)
#'
#' # Example 1: Basic vector normalization
#' weights <- c(2, 3, 5)
#' calc_normalize(weights) # Returns c(0.2, 0.3, 0.5)
#'
#' # Example 2: Semi-normalization with vector
#' small_weights <- c(0.2, 0.3, 0.4)
#' calc_normalize(small_weights, method = "semi") # Returns original values
#'
#' large_weights <- c(0.5, 0.7, 0.9)
#' calc_normalize(large_weights, method = "semi") # Normalizes since sum > 1
#'
#' # Example 3: Working with raster data
#' r <- rast(nrows = 10, ncols = 10)
#' values(r) <- runif(100) # Random weights
#' norm_rast <- calc_normalize(r) # Values sum to 1
#'
#' # Example 4: Using outside option (a0)
#' weights_with_outside <- c(2, 3, 5)
#' calc_normalize(weights_with_outside, a0 = 10) # Includes outside option weight
#'
#' # Example 5: Reference normalization
#' values <- c(10, 15, 25)
#' calc_normalize(values, method = "reference", ref_value = 20)
#'
#' # Example 6: Custom normalization function
#' custom_norm <- function(x) {
#'   x / (max(x, na.rm = TRUE) + min(x, na.rm = TRUE))
#' }
#' calc_normalize(values, method = custom_norm)
#'
#' # Example 7: Multi-layer raster normalization
#' r_stack <- c(r, r * 2, r * 0.5) # Create 3-layer raster
#' names(r_stack) <- c("layer1", "layer2", "layer3")
#' norm_stack <- calc_normalize(r_stack) # Normalizes each cell across layers
#'
#' # Example 8: Handling NA values
#' weights_with_na <- c(2, NA, 5, 3)
#' calc_normalize(weights_with_na) # NA values are handled appropriately
#' @export
#' @md
calc_normalize <- function(x, method = "standard", ref_value = NULL,
                           a0 = 0, snap = FALSE, ...) {
  if (!snap) .chck_normalize(x, method, ref_value, a0)
  .normalize_core(x, method, ref_value, a0, ...)
}

#' @noRd
.chck_normalize <- function(x, method, ref_value = NULL, a0 = 0) {
  # Input existence check
  if (length(x) == 0) {
    .stop("Input weights cannot be empty")
  }

  # Built-in methods need non-negative weights; a custom method gets x as is
  if (!is.function(method)) {
    if (!.is_method_name(method, c("identity", "standard", "semi", "reference"))) {
      .stop("Invalid normalization method specified")
    }
    .chck_nonnegative_weights(x, "weights")
    # ref_value validation
    if ((method == "reference") && !is.null(ref_value)) {
      .chck_is_numeric(ref_value, "ref_value")
      .chck_length(length(ref_value), 1, "ref_value")
      if (is.na(ref_value)) {
        .stop("ref_value must not be missing")
      }
      if (!is.finite(ref_value)) .stop("ref_value must be finite")
    }
  }
  # a0 validation
  .chck_is_numeric(a0, "a0")
  .chck_length(length(a0), 1, "a0")
  .chck_positive(a0, allow_zero = TRUE, "a0")

  invisible(TRUE)
}

#' @noRd
.normalize_core <- function(x, method, ref_value = NULL, a0 = 0, ...) {
  # Handle custom function first
  if (is.function(method)) {
    return(method(x, ...))
  }

  if (method == "identity") return(x)
  raster <- inherits(x, "SpatRaster")
  if (method == "reference") {
    if (raster) {
      result <- if (is.null(ref_value)) {
        peak <- max(x, na.rm = TRUE)
        terra::ifel(peak > 0, x / peak, NA_real_)
      } else if (ref_value > 0) x / ref_value else terra::init(x, NA_real_)
      names(result) <- names(x)
      return(result)
    }
    if (is.null(ref_value)) ref_value <- max(0, x, na.rm = TRUE)
    if (ref_value > 0) return(x / ref_value)
    x[] <- NA_real_
    return(x)
  }
  if (!method %in% c("standard", "semi")) return(NULL)
  threshold <- if (method == "semi") 1 else 0
  # An integer sum plus an integer outside weight can overflow before division.
  total <- sum(x, na.rm = TRUE) + as.double(a0)
  if (!raster) {
    if (total == Inf) {
      x <- x / 2^512
      total <- sum(x, na.rm = TRUE) + a0 / 2^512
    }
    return(if (total > threshold) x / total else x)
  }

  result <- terra::ifel(total > threshold, x / total, if (threshold == 1) x else 0 * x)
  # Rescale only overflowing cells. Scaling all cells would erase tiny weights.
  if (any(terra::minmax(total, compute = TRUE) == Inf, na.rm = TRUE)) {
    scaled <- x / 2^512
    denom <- sum(scaled, na.rm = TRUE) + a0 / 2^512
    if (any(terra::minmax(denom, compute = TRUE) == Inf, na.rm = TRUE)) {
      .stop("Choice weights must be finite after applying attractiveness")
    }
    result <- terra::ifel(total == Inf, scaled / denom, result)
  }
  names(result) <- names(x)
  result
}
