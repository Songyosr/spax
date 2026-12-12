# Use the same per-layer totals for validation, normalization and sampling.
# terra can compute these summaries without loading all cells into R.
.pmf_totals <- function(x, snap = FALSE) {
  if (snap) {
    total <- terra::global(x, "sum", na.rm = TRUE)$sum
  } else {
    stats <- terra::global(x, c("min", "sum"), na.rm = TRUE)
    if (all(is.na(stats$min))) {
      .stop("Input raster 'x' contains only NA values")
    }
    if (any(stats$min < 0, na.rm = TRUE)) {
      .stop("values in x must be >= 0")
    }
    total <- stats$sum
  }
  if (any(is.infinite(total))) {
    .stop("PMF weights and their total must be finite in every layer")
  }
  if (!isTRUE(all(total > 0))) {
    .stop("Sum of all values in 'x' (or in one of its layers) is zero - ",
         "cannot create PMF")
  }
  total
}

#' Transform input into a probability mass function (PMF)
#'
#' Converts raster or vector inputs into a probability mass function where all
#' values sum to 1. Raster inputs are normalized directly, each layer of a
#' multi-layer raster separately, while vector inputs are first rasterized
#' using a supplied template: points in the same cell add up (missing values
#' are ignored, and each part of a multipoint carries the feature's full
#' value), and a polygon's value is copied to every cell it covers.
#'
#' @param x A `SpatRaster` containing values to normalize, or a `SpatVector`
#'   whose attribute values will be rasterized. Each layer must have finite,
#'   non-negative weights with a positive, finite total. Missing cells are
#'   excluded from the total and stay missing.
#' @param value_col Character name of the attribute column to use when `x` is a
#'   `SpatVector`. Ignored for raster inputs.
#' @param template `SpatRaster` providing geometry for rasterizing vector
#'   inputs. Required when `x` is a `SpatVector`.
#' @param return_total Logical; when `TRUE`, return both the PMF raster and the
#'   total sum of the input values. Default is `FALSE`.
#' @param snap Logical; skip validation checks when `TRUE`. Default is `FALSE`.
#'
#' @return If `return_total = FALSE`, returns a `SpatRaster` whose cells sum to
#'   1 in each layer. If `return_total = TRUE`, returns a list with components:
#'   \describe{
#'     \item{pmf}{`SpatRaster` of probabilities}
#'     \item{total}{Numeric total of the original values, one per layer}
#'   }
#'
#' @examples
#' pop <- read_spax_example("cornwall_pop.tif")
#'
#' # Basic PMF
#' pmf <- transform_pmf(pop)
#'
#' # Include total for later reuse
#' result <- transform_pmf(pop, return_total = TRUE)
#' result$total
#'
#' @export
#' @md
transform_pmf <- function(x, value_col = NULL, template = NULL,
                          return_total = FALSE, snap = FALSE) {
  if (inherits(x, "SpatVector")) {
    if (!snap) .chck_vector_input(x, value_col, template)
    x <- .rasterize_values(x, template, value_col)
  } else if (!snap) {
    .chck_class(x, "SpatRaster", "x")
  }

  total <- .pmf_totals(x, snap)
  pmf <- x / total

  if (return_total) {
    list(
      pmf = pmf,
      total = total
    )
  } else {
    pmf
  }
}
