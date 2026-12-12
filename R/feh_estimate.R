# ============================================================ #
# Tool:         feh_estimate
# Description:  A flood estimate with its interval and its provenance, so no number leaves a
#               method without the record of how it was made
# Flode Module: reach.hydro
# Author:       Forecasting and Warning Team
# Created:      2026-12-07
# Tier:         1
# Inputs:       A quantity, its value, optional interval and a provenance record
# Outputs:      A validated FloodEstimate object
# Dependencies: S7
# ============================================================ #

#' A flood estimate
#'
#' One estimated quantity, such as QMED or a design flood, with an optional interval and the
#' provenance record that says how it was made. The methods in the package return these.
#'
#' @param quantity What is estimated, such as `"QMED"` or `"100-year flood"`.
#' @param value The estimate or estimates.
#' @param unit The unit, such as `"m3/s"`.
#' @param provenance A [feh_provenance()] record.
#' @param lower,upper The ends of the interval, the same length as `value`, or `NULL` for none.
#' @param level The confidence level of the interval, between 0 and 1. Needed with an interval.
#' @return A `FloodEstimate` object. `x@value`, `x@lower`, `x@upper` and `x@provenance` hold its
#'   parts.
#' @examples
#' p <- feh_provenance("example", "example generation")
#' flood_estimate("QMED", 12.4, "m3/s", p, lower = 8, upper = 19, level = 0.95)
#' @export
flood_estimate <- function(quantity, value, unit, provenance, lower = NULL, upper = NULL,
                           level = NA_real_) {
  .check(is.character(quantity) && length(quantity) == 1L, "quantity must be one piece of text")
  .check(is.numeric(value) && length(value) >= 1L && !anyNA(value), "value must be numbers")
  .check(is.character(unit) && length(unit) == 1L, "unit must be one piece of text")
  .check(inherits(provenance, "feh_provenance"), "provenance must be a feh_provenance record")
  has_interval <- !is.null(lower) || !is.null(upper)
  if (has_interval) {
    .check(!is.null(lower) && !is.null(upper), "give both ends of the interval, or neither")
  }
  FloodEstimate(quantity = quantity, value = value, unit = unit,
                lower = if (is.null(lower)) numeric(0) else lower,
                upper = if (is.null(upper)) numeric(0) else upper,
                level = as.numeric(level), provenance = provenance)
}

#' @rdname flood_estimate
#' @export
FloodEstimate <- S7::new_class(
  "FloodEstimate", package = "reach.hydro",
  properties = list(quantity = S7::class_character, value = S7::class_numeric,
                    unit = S7::class_character, lower = S7::class_numeric,
                    upper = S7::class_numeric, level = S7::class_numeric,
                    provenance = S7::class_any),
  validator = function(self) {
    if (!inherits(self@provenance, "feh_provenance")) {
      return("provenance must be a feh_provenance record")
    }
    n <- length(self@value)
    interval <- length(self@lower) + length(self@upper)
    if (interval > 0L) {
      if (length(self@lower) != n || length(self@upper) != n) {
        return("lower and upper must be the same length as value")
      }
      if (anyNA(self@lower) || anyNA(self@upper) || any(self@lower > self@upper)) {
        return("the interval must have lower at or below upper, with no missing values")
      }
      if (length(self@level) != 1L || is.na(self@level) || self@level <= 0 || self@level >= 1) {
        return("an interval needs a level between 0 and 1")
      }
      if (any(self@value < self@lower | self@value > self@upper)) {
        return("the estimate must lie inside its interval")
      }
    }
    NULL
  }
)

#' @exportS3Method print reach.hydro::FloodEstimate
`print.reach.hydro::FloodEstimate` <- function(x, ...) {
  cat(x@quantity, "\n", sep = "")
  has <- length(x@lower) > 0L
  for (i in seq_along(x@value)) {
    cat("  ", format(x@value[i], digits = 4), " ", x@unit, sep = "")
    if (has) {
      cat("  (", format(100 * x@level), "% interval ", format(x@lower[i], digits = 4), " to ",
          format(x@upper[i], digits = 4), ")", sep = "")
    }
    cat("\n")
  }
  print(x@provenance)
  invisible(x)
}
