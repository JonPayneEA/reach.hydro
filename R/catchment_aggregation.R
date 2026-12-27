# =============================================================================
# Tool:        reach.hydro — catchment aggregation
# Description: Weighted spatial mean of catchment data. Gauge weights are in
#              reach.basin, and catchment rain from them in reach.forcing.
# Flode Module: reach.hydro
# Author:      Forecasting and Warning Team
# Created:     2026-02-01
# Modified:    2026-02-23 - JP: initial skeleton
# Tier:        2
# Inputs:      Sub-catchment values and their weights
# Outputs:     The weighted mean
# Dependencies: checkmate
# =============================================================================

#' Weighted spatial mean of a catchment variable
#'
#' General-purpose weighted mean for any spatially distributed variable
#' (e.g., temperature, PET, land-cover fraction) across sub-catchments.
#'
#' @param values  Numeric vector of sub-catchment values.
#' @param weights Numeric vector of weights (e.g., sub-catchment areas).
#'               Does not need to sum to 1; normalised internally.
#' @param na.rm   Logical. Default `TRUE`.
#'
#' @return Weighted mean scalar.
#'
#' @export
catchment_weighted_mean <- function(values, weights, na.rm = TRUE) {
  checkmate::assert_numeric(values)
  checkmate::assert_numeric(weights, lower = 0)
  if (length(values) != length(weights))
    stop("catchment_weighted_mean: `values` and `weights` must be the same length.",
         call. = FALSE)
  if (na.rm) {
    v <- !is.na(values) & !is.na(weights)
    values  <- values[v]
    weights <- weights[v]
  }
  if (sum(weights) == 0) return(NA_real_)
  sum(values * weights) / sum(weights)
}
