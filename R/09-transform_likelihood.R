#' Core computation for likelihood transformation
#' @noRd
.help_transform_likelihood_core <- function(x, method, ref_value, snap) {
  ref <- switch(method,
    mean = terra::global(x, "mean", na.rm = TRUE)[[1]],
    sum = terra::global(x, "sum", na.rm = TRUE)[[1]],
    custom = ref_value,
    .stop("Invalid method specified")
  )
  if (!snap && (!is.numeric(ref) || !is.null(dim(ref)) ||
                !length(ref) %in% c(1L, terra::nlyr(x)) ||
                .any_nonfinite(ref) || any(ref <= 0))) {
    .stop("The likelihood reference must be positive and finite, with one value or one per layer")
  }
  x / ref
}

#' Transform Input to Likelihood Surface
#'
#' @description
#' Creates a likelihood surface representing the relative intensity of values
#' compared to what would be expected under a reference distribution. This is
#' useful for Bayesian updating of spatial probability distributions.
#'
#' The likelihood surface shows where values are higher or lower than expected:
#' - Values > 1 indicate higher than expected
#' - Values = 1 indicate as expected
#' - Values < 1 indicate lower than expected
#'
#' @param x SpatRaster or SpatVector containing observed values. Point values
#'   in the same cell add up (missing values are ignored); a polygon's value is
#'   copied to every cell it covers.
#' @param value_col Character; name of column if x is SpatVector
#' @param template SpatRaster; template for rasterization if x is SpatVector
#' @param method Character; method to compute reference value:
#'   - `"mean"`: Compare to mean value (default)
#'   - `"sum"`: Compare to sum
#'   - `"custom"`: Compare to provided `ref_value`
#' @param ref_value A custom reference for `method = "custom"`, either one
#'   number or one per layer. All references, including computed means and
#'   sums, must be positive and finite.
#' @param standardize Logical. If TRUE return z-scores instead of ratios.
#'   Each layer needs a positive, finite standard deviation.
#' @param snap Logical; if TRUE skip validation
#' @return SpatRaster of likelihood values
#'
#' @examples
#' # From raster input
#' pop <- read_spax_example("cornwall_pop.tif")
#' lik1 <- transform_likelihood(pop)
#'
#' # From vector input: density of residents aged 65+ by small area. Rasterizing
#' # copies a polygon's value to every cell it covers, so use a density, not a count.
#' areas <- terra::vect(cornwall_lsoa)
#' areas$dens_65 <- areas$pop_65p / terra::expanse(areas, unit = "km")
#' lik2 <- transform_likelihood(
#'   areas,
#'   value_col = "dens_65",
#'   template = pop
#' )
#'
#' # With custom reference
#' lik3 <- transform_likelihood(
#'   pop,
#'   method = "custom",
#'   ref_value = 100
#' )
#' @export
#' @md
transform_likelihood <- function(x, value_col = NULL, template = NULL,
                                 method = "mean", ref_value = NULL,
                                 standardize = FALSE, snap = FALSE) {
  # Input validation
  if (!snap) {
    if (inherits(x, "SpatRaster")) {
      .chck_raster_input(x, template)
    } else if (inherits(x, "SpatVector")) {
      .chck_vector_input(x, value_col, template)
    } else {
      .stop("Input must be either SpatRaster or SpatVector")
    }

    # Method validation
    if (!.is_method_name(method, c("mean", "sum", "custom"))) {
      .stop("Invalid method specified")
    }
    if (method == "custom" && is.null(ref_value)) {
      .stop("ref_value must be provided when method = 'custom'")
    }
  }

  # Convert vector to raster if needed
  if (inherits(x, "SpatVector")) {
    x <- .rasterize_values(x, template, value_col)
  }

  # Core computation
  result <- if (standardize) {
    # Compute z-scores
    x_mean <- terra::global(x, "mean", na.rm = TRUE)[[1]]
    x_sd <- terra::global(x, "sd", na.rm = TRUE)[[1]]
    if (!snap && (.any_nonfinite(x_sd) || any(x_sd <= 0))) {
      .stop("Each layer must have a positive, finite standard deviation for z-scores")
    }
    (x - x_mean) / x_sd
  } else {
    .help_transform_likelihood_core(x, method, ref_value, snap)
  }

  return(result)
}
