# =============================================================================
# Tool:        reach.hydro — FEH design rainfall
# Description: The design rainfall that goes into the FSR rainfall-runoff method: the FEH
#              depth-duration-frequency (DDF) model, the areal reduction factor, and the design
#              storm profiles. The coefficients are in inst/feh/design_rainfall_fd1913.yml
#
# Flode Module: reach.hydro
# Author:      Forecasting and Warning Team
# Created:     2026-02-23
# Modified:    2026-12-29 - rebuilt from the published equations
# Tier:        2
# Inputs:      The six DDF parameters of a catchment, or a rainfall depth
# Outputs:     Rainfall depth [mm]; design hyetograph [data.table]
# Dependencies: checkmate, data.table
# References:
#   Faulkner, D. (1999). Rainfall frequency estimation. FEH Volume 2.
#   Houghton-Carr, H. (1999). Restatement and application of the Flood Studies Report
#     rainfall-runoff method. FEH Volume 4.
#   Kjeldsen, T.R. and others (2005). Revitalisation of the FSR/FEH rainfall-runoff method.
#     Defra/Environment Agency R&D Technical Report FD1913/TR.
# =============================================================================

.ddf_names <- c("c", "d1", "d2", "d3", "e", "f")

# The six DDF parameters as a named numeric vector, whatever their order.
.ddf_parameters <- function(ddf) {
  ddf <- unlist(ddf)
  .check(is.numeric(ddf) && !is.null(names(ddf)) && all(.ddf_names %in% names(ddf)) &&
           all(is.finite(ddf[.ddf_names])),
         "ddf must give the six FEH parameters by name: c, d1, d2, d3, e and f")
  ddf[.ddf_names]
}

#' Design rainfall depth from the FEH DDF model
#'
#' The point rainfall depth for a duration and return period, from the depth-duration-frequency
#' model of FEH Volume 2 (the FEH99 rainfall model). The model has six parameters, which come
#' with a catchment's descriptors. With `y = -ln(-ln(1 - 1/T))`:
#'
#' - up to 12 hours, `ln R = (c y + d1) ln D + e y + f`;
#' - from 12 to 48 hours, `ln R = ln R12 + (c y + d2)(ln D - ln 12)`;
#' - beyond 48 hours, `ln R = ln R48 + (c y + d3)(ln D - ln 48)`.
#'
#' The later FEH13 and FEH22 rainfall models have no such parameters. Take their depths from the
#' FEH Web Service and give them to [feh_design_storm()].
#'
#' @param duration_hr Storm duration, hours. One or more.
#' @param return_period Return period, years, above 1. One or more, recycled with `duration_hr`.
#' @param ddf The six parameters by name: `c`, `d1`, `d2`, `d3`, `e` and `f`.
#' @return A `data.table` with columns `duration_hr`, `return_period` and `rainfall_mm`. The
#'   model is meant for 30 minutes to 8 days, and a duration outside that gives a warning.
#' @examples
#' # Made-up parameters
#' ddf <- c(c = -0.025, d1 = 0.35, d2 = 0.40, d3 = 0.30, e = 0.30, f = 2.40)
#' feh_ddf(c(1, 6, 24), return_period = 100, ddf = ddf)
#' @seealso [feh_arf()], [feh_design_storm()]
#' @export
feh_ddf <- function(duration_hr, return_period, ddf) {
  checkmate::assert_numeric(duration_hr, finite = TRUE, any.missing = FALSE, min.len = 1L)
  checkmate::assert_numeric(return_period, finite = TRUE, any.missing = FALSE, min.len = 1L)
  .check(all(duration_hr > 0), "duration_hr must be above 0")
  .check(all(return_period > 1), "return_period must be above 1 year")
  p <- .ddf_parameters(ddf)
  if (any(duration_hr < 0.5 | duration_hr > 192)) {
    warning("The FEH DDF model is meant for durations of 30 minutes to 8 days.", call. = FALSE)
  }
  n <- max(length(duration_hr), length(return_period))
  d <- rep_len(duration_hr, n)
  y <- -log(-log(1 - 1 / rep_len(return_period, n)))
  log_r <- (p[["c"]] * y + p[["d1"]]) * log(pmin(d, 12)) + p[["e"]] * y + p[["f"]] +
    (p[["c"]] * y + p[["d2"]]) * log(pmin(pmax(d, 12), 48) / 12) +
    (p[["c"]] * y + p[["d3"]]) * log(pmax(d, 48) / 48)
  data.table::data.table(duration_hr = d, return_period = rep_len(return_period, n),
                         rainfall_mm = exp(log_r))
}

#' The ratio of 60-minute to 2-day rainfall
#'
#' The 5-year rainfall depths for 60 minutes and 2 days from [feh_ddf()], and their ratio `r`,
#' which the Flood Studies Report used to map rainfall growth.
#'
#' @inheritParams feh_ddf
#' @return Named numeric vector: `m5_60min`, `m5_2day` (mm) and `r_value`.
#' @export
feh_m5_ratios <- function(ddf) {
  m5 <- feh_ddf(c(1, 48), 5, ddf)$rainfall_mm
  c(m5_60min = m5[1L], m5_2day = m5[2L], r_value = m5[1L] / m5[2L])
}

#' Areal reduction factor
#'
#' Turns a point rainfall depth into the depth over a catchment of the same duration and return
#' period: `ARF = 1 - b D^-a`, where `a` and `b` depend on the area (Keers and Wescott, 1977).
#' This is the equation behind Figure 3.4 of FEH Volume 4. The handbook neglects the small effect
#' of return period.
#'
#' @param area_km2 Catchment area, km2.
#' @param duration_hr Storm duration, hours. One or more.
#' @return The factor, one for each duration. The figure covers up to 1000 km2 and 15 minutes to
#'   8 days; anything outside gives a warning.
#' @examples
#' feh_arf(386.19, 13) # 0.896, example 3.1b of the handbook
#' @export
feh_arf <- function(area_km2, duration_hr) {
  checkmate::assert_number(area_km2, lower = 0, finite = TRUE)
  checkmate::assert_numeric(duration_hr, finite = TRUE, any.missing = FALSE, min.len = 1L)
  .check(all(duration_hr > 0), "duration_hr must be above 0")
  if (area_km2 == 0) return(rep(1, length(duration_hr)))
  if (area_km2 > 1000 || any(duration_hr < 0.25 | duration_hr > 192)) {
    warning("The areal reduction factors are for up to 1000 km2 and 15 minutes to 8 days.",
            call. = FALSE)
  }
  v <- .feh_coef("design_rainfall_fd1913")$values$arf
  away <- v$a_centre - log(area_km2)
  a <- v$a_constant - if (area_km2 > v$a_breaks[1L] && area_km2 < v$a_breaks[2L]) {
    v$a_square * away^2
  } else {
    v$a_log * log(abs(away))
  }
  i <- findInterval(area_km2, v$b_breaks) + 1L
  pmax(0, 1 - v$b_factor[i] * area_km2^v$b_power[i] * duration_hr^-a)
}

#' Design storm
#'
#' Spreads a rainfall depth over a storm with the profile the FSR rainfall-runoff method uses.
#' Both profiles are symmetrical with a single peak: the 75% winter profile, for rural catchments,
#' and the more peaked 50% summer profile, for urban ones (URBEXT of 0.125 or more).
#'
#' The peak is one time step, so the duration must be an odd number of steps.
#' [fsr_storm_duration()] gives one.
#'
#' @param depth_mm Storm depth over the catchment, mm: a point depth from [feh_ddf()] or the FEH
#'   Web Service, times [feh_arf()].
#' @param duration_hr Storm duration, hours, an odd number of steps.
#' @param dt_min Time step, minutes. Default 15.
#' @param season `"winter"` (default) or `"summer"`.
#' @return A `data.table` with one row per step: `time_min` and `time_hr`, the start of the step,
#'   and `rainfall_mm`, the depth that falls in it.
#' @examples
#' feh_design_storm(63.4, duration_hr = 13, dt_min = 60)
#' @seealso [feh_ddf()], [feh_arf()], [fsr_run()]
#' @export
feh_design_storm <- function(depth_mm, duration_hr, dt_min = 15,
                             season = c("winter", "summer")) {
  season <- match.arg(season)
  checkmate::assert_number(depth_mm, lower = 0, finite = TRUE)
  checkmate::assert_number(duration_hr, finite = TRUE)
  checkmate::assert_number(dt_min, finite = TRUE)
  .check(duration_hr > 0 && dt_min > 0, "duration_hr and dt_min must be above 0")
  n <- duration_hr * 60 / dt_min
  odd <- .nearest_odd(n)
  .check(abs(n - odd) < 1e-6, sprintf(
    "The storm must last an odd number of steps. The nearest to %g hours is %g hours.",
    duration_hr, odd * dt_min / 60))
  v <- .feh_coef("design_rainfall_fd1913")$values$profile[[season]]
  # The share of the depth in the central 1, 3, 5 ... steps, then each pair of steps outwards.
  x <- seq(1, odd, by = 2) / odd
  inside <- (1 - v$a^(x^v$b)) / (1 - v$a)
  ring <- diff(c(0, inside)) / c(1, rep(2, length(x) - 1L))
  time_min <- (seq_len(odd) - 1) * dt_min
  data.table::data.table(time_min = time_min, time_hr = time_min / 60,
                         rainfall_mm = depth_mm * c(rev(ring), ring[-1L]))
}

# The odd whole number nearest to n, and at least 1.
.nearest_odd <- function(n) max(1, 2 * round((n - 1) / 2) + 1)
