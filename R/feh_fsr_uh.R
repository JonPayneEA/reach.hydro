# =============================================================================
# Tool:        reach.hydro — FSR rainfall-runoff method (unit hydrograph)
# Description: The Flood Studies Report rainfall-runoff method as restated in FEH Volume 4: a
#              triangular unit hydrograph, a constant percentage runoff and a constant baseflow,
#              with parameters from catchment descriptors or from the user. The coefficients are
#              in inst/feh/fsr_rainfall_runoff_1999.yml
#
# Flode Module: reach.hydro
# Author:      Forecasting and Warning Team
# Created:     2026-02-23
# Modified:    2026-12-29 - rebuilt from the published equations
# Tier:        2
# Inputs:      FEH catchment descriptors; design storm rainfall
# Outputs:     Design hydrograph [data.table]; percentage runoff
# Dependencies: checkmate, data.table
# References:
#   Houghton-Carr, H. (1999). Restatement and application of the Flood Studies Report
#     rainfall-runoff method. FEH Volume 4.
# =============================================================================

.fsr_values <- function() .feh_coef("fsr_rainfall_runoff_1999")$values

.check_urbext <- function(urbext) {
  checkmate::assert_number(urbext, lower = 0, upper = 1)
  if (urbext > .fsr_values()$urbext_max) {
    warning("FEH Volume 4 leaves catchments with URBEXT above 0.5 to sewer design methods.",
            call. = FALSE)
  }
}

#' Parameters of the FSR rainfall-runoff method
#'
#' The time to peak, standard percentage runoff, design wetness and baseflow of a catchment, by
#' the equations of FEH Volume 4. Values from observed floods are better than any of these, so
#' give them where you have them: `tp0`, `spr`, `cwi` and `baseflow` are used as given.
#'
#' - Time to peak of the instantaneous unit hydrograph (equation 2.10):
#'   `Tp(0) = 4.270 DPSBAR^-0.35 PROPWET^-0.80 DPLBAR^0.54 (1 + URBEXT)^-5.77`.
#' - Design wetness from SAAR (Figure 3.7). The handbook gives only a graph, so this reads points
#'   measured from it, to about 0.5 mm.
#' - Baseflow (equation 2.19): `BF = {33 (CWI - 125) + 3.0 SAAR + 5.5} 10^-5 AREA`, and never
#'   below 0.
#'
#' @param area Catchment area, km2.
#' @param spr Standard percentage runoff, %: the SPRHOST descriptor, or a value from observed
#'   floods.
#' @param saar Standard average annual rainfall 1961-90, mm.
#' @param dpsbar Mean drainage path slope, m/km. Not needed with `tp0`, nor are the next two.
#' @param propwet Proportion of time the soils are wet, 0 to 1.
#' @param dplbar Mean drainage path length, km.
#' @param urbext Urban extent. The equations were fitted to URBEXT1990. Default 0.
#' @param tp0 Time to peak of the instantaneous unit hydrograph, hours, in place of the equation.
#' @param cwi Catchment wetness index, mm, in place of the design value.
#' @param baseflow Baseflow, m3/s, in place of the equation.
#' @return A list of class `FsrParams`: `area`, `spr`, `tp0`, `cwi`, `baseflow`, `saar` and
#'   `urbext`.
#' @examples
#' # The Rhymney at Gilfach Bargoed, examples 2.3a to 2.3c of the handbook
#' fsr_params(area = 58.31, spr = 39.0, saar = 1507, dpsbar = 101.40, propwet = 0.54,
#'            dplbar = 8.50, urbext = 0.026)
#' @seealso [fsr_run()], [fsr_storm_duration()]
#' @export
fsr_params <- function(area, spr, saar, dpsbar = NULL, propwet = NULL, dplbar = NULL,
                       urbext = 0, tp0 = NULL, cwi = NULL, baseflow = NULL) {
  checkmate::assert_number(area, finite = TRUE)
  .check(area > 0, "area must be above 0")
  checkmate::assert_number(spr, lower = 0, upper = 100)
  checkmate::assert_number(saar, lower = 0, finite = TRUE)
  .check_urbext(urbext)
  v <- .fsr_values()
  if (is.null(tp0)) {
    .check(!is.null(dpsbar) && !is.null(propwet) && !is.null(dplbar),
           "Give dpsbar, propwet and dplbar, or the time to peak as tp0")
    checkmate::assert_number(dpsbar, finite = TRUE)
    checkmate::assert_number(propwet, upper = 1)
    checkmate::assert_number(dplbar, finite = TRUE)
    .check(dpsbar > 0 && propwet > 0 && dplbar > 0, "dpsbar, propwet and dplbar must be above 0")
    tp0 <- v$tp$constant * dpsbar^v$tp$dpsbar * propwet^v$tp$propwet * dplbar^v$tp$dplbar *
      (1 + urbext)^v$tp$urbext
  }
  checkmate::assert_number(tp0, finite = TRUE)
  .check(tp0 > 0, "tp0 must be above 0")
  if (is.null(cwi)) cwi <- .design_cwi(saar, lapply(v$design_cwi, unlist))
  checkmate::assert_number(cwi, lower = 0, finite = TRUE)
  if (is.null(baseflow)) {
    b <- v$baseflow
    baseflow <- max(0, (b$cwi * (cwi - v$percentage_runoff$cwi_reference) + b$saar * saar +
                          b$constant) * 1e-5 * area)
  }
  checkmate::assert_number(baseflow, lower = 0, finite = TRUE)
  structure(list(area = area, spr = spr, tp0 = tp0, cwi = cwi, baseflow = baseflow, saar = saar,
                 urbext = urbext), class = "FsrParams")
}

# The design CWI for a SAAR, read off Figure 3.7.
.design_cwi <- function(saar, curve) {
  .check(saar >= min(curve$saar) && saar <= max(curve$saar), sprintf(
    "The handbook gives a design CWI for SAAR of %g to %g mm only. Give cwi yourself.",
    min(curve$saar), max(curve$saar)))
  stats::approx(curve$saar, curve$cwi, saar)$y
}

#' @export
print.FsrParams <- function(x, ...) {
  cat(sprintf("FSR rainfall-runoff parameters: %g km2, SAAR %g mm, URBEXT %g\n",
              x$area, x$saar, x$urbext))
  cat(sprintf("  Tp(0) %.2f h; SPR %.1f%%; CWI %.1f mm; baseflow %.3g m3/s\n",
              x$tp0, x$spr, x$cwi, x$baseflow))
  invisible(x)
}

#' The design storm's duration and return period
#'
#' `fsr_storm_duration()` gives the duration that yields about the largest flood,
#' `D = Tp (1 + SAAR / 1000)` (equation 3.1 of FEH Volume 4), rounded to an odd number of steps.
#'
#' `fsr_storm_return_period()` gives the return period of the rain that yields a flood of the
#' return period wanted. On a rural catchment the rain is the rarer: an 81-year storm for the
#' 50-year flood (Table 3.1, interpolated between its points on logarithmic scales). On an urban
#' one (URBEXT of 0.125 or more) the two are equal.
#'
#' @param params The parameters from [fsr_params()].
#' @param dt_min Time step, minutes. A tenth to a fifth of the time to peak suits.
#' @return `fsr_storm_duration()`: hours. `fsr_storm_return_period()`: years.
#' @examples
#' p <- fsr_params(area = 386.19, spr = 51.8, saar = 892, tp0 = 6.47, urbext = 0.034)
#' fsr_storm_duration(p, dt_min = 60)
#' fsr_storm_return_period(50, urbext = 0.034)
#' @export
fsr_storm_duration <- function(params, dt_min = 15) {
  .check(inherits(params, "FsrParams"), "params must come from fsr_params()")
  checkmate::assert_number(dt_min, finite = TRUE)
  .check(dt_min > 0, "dt_min must be above 0")
  dt <- dt_min / 60
  .nearest_odd((params$tp0 + dt / 2) * (1 + params$saar / 1000) / dt) * dt
}

#' @param flood_return_period Return period of the flood, years: 2.33 to 1000 on a rural
#'   catchment.
#' @param urbext Urban extent.
#' @rdname fsr_storm_duration
#' @export
fsr_storm_return_period <- function(flood_return_period, urbext = 0) {
  checkmate::assert_numeric(flood_return_period, lower = 1, finite = TRUE, any.missing = FALSE)
  .check_urbext(urbext)
  v <- .fsr_values()
  if (urbext >= v$urbext_urban) return(flood_return_period)
  t <- lapply(v$storm_return_period, unlist)
  .check(all(flood_return_period >= min(t$flood) & flood_return_period <= max(t$flood)),
         "The handbook relates flood and storm return periods from 2.33 to 1000 years only")
  exp(stats::approx(log(t$flood), log(t$rain), log(flood_return_period))$y)
}

#' Percentage runoff of a storm
#'
#' The share of the rain that runs off quickly, by equations 2.12 to 2.15 of FEH Volume 4. For a
#' rural catchment it is `SPR + 0.25 (CWI - 125)`, plus `0.45 (P - 40)^0.7` for a storm above
#' 40 mm. The urban part then runs off 70% from 61.5% of its area.
#'
#' @param spr Standard percentage runoff, %.
#' @param cwi Catchment wetness index before the storm, mm.
#' @param storm_depth Storm depth over the catchment, mm.
#' @param urbext Urban extent. Default 0.
#' @return Percentage runoff, kept within 0 to 100.
#' @examples
#' fsr_percentage_runoff(51.8, cwi = 121.8, storm_depth = 63.4, urbext = 0.034) # 55.4
#' @export
fsr_percentage_runoff <- function(spr, cwi, storm_depth, urbext = 0) {
  checkmate::assert_number(spr, lower = 0, upper = 100)
  checkmate::assert_number(cwi, lower = 0, finite = TRUE)
  checkmate::assert_number(storm_depth, lower = 0, finite = TRUE)
  .check_urbext(urbext)
  v <- .fsr_values()$percentage_runoff
  rural <- spr + v$cwi_slope * (cwi - v$cwi_reference) +
    v$rain_factor * max(0, storm_depth - v$rain_threshold)^v$rain_power
  urban <- v$urban_impervious * urbext
  min(100, max(0, rural * (1 - urban) + v$urban_runoff * urban))
}

#' The FSR triangular unit hydrograph
#'
#' The flow from 10 mm of net rain falling evenly over one time step. The peak is `2.2 AREA / Tp`
#' and the time base `2.52 Tp`, where `Tp` is `Tp(0)` plus half a step (equations 2.4 and 2.6 to
#' 2.8 of FEH Volume 4).
#'
#' @param tp0 Time to peak of the instantaneous unit hydrograph, hours.
#' @param area Catchment area, km2.
#' @param dt_hr Time step, hours. A tenth to a fifth of `tp0` suits.
#' @return A `data.table` of `time_hr`, from the start of the rain, and `flow_m3s`.
#' @examples
#' fsr_unit_hydrograph(tp0 = 6.47, area = 386.19, dt_hr = 1)
#' @export
fsr_unit_hydrograph <- function(tp0, area, dt_hr) {
  checkmate::assert_number(tp0, finite = TRUE)
  checkmate::assert_number(area, finite = TRUE)
  checkmate::assert_number(dt_hr, finite = TRUE)
  .check(tp0 > 0 && area > 0 && dt_hr > 0, "tp0, area and dt_hr must be above 0")
  v <- .fsr_values()$unit_hydrograph
  tp <- tp0 + dt_hr / 2
  base <- v$base * tp
  t <- seq(0, ceiling(base / dt_hr)) * dt_hr
  flow <- v$peak * area / tp * ifelse(t <= tp, t / tp, pmax(0, (base - t) / (base - tp)))
  data.table::data.table(time_hr = t, flow_m3s = flow)
}

#' Run the FSR rainfall-runoff method
#'
#' Takes the percentage runoff from each step of a storm, routes it through the unit hydrograph
#' and adds the baseflow, as section 3.3 of FEH Volume 4 does. The result runs on past the storm
#' until the flood has gone.
#'
#' @param storm A table with `time_min` and `rainfall_mm`, at even steps, such as
#'   [feh_design_storm()] gives.
#' @param params The parameters from [fsr_params()].
#' @param pr_override Percentage runoff to use, %, in place of [fsr_percentage_runoff()].
#' @return A `data.table` with one row per step: `time_min` and `time_hr`, from the start of the
#'   storm; `rainfall_mm` and `net_rain_mm`, the rain in the step that starts then; and
#'   `response_m3s`, `baseflow_m3s` and `flow_m3s`, the flow at that time. Attributes `PR`,
#'   `params` and `peak_flow_m3s`.
#' @examples
#' # The 50-year flood of the Almond at Craigiehall, example 3.1 of the handbook
#' p <- fsr_params(area = 386.19, spr = 51.8, saar = 892, urbext = 0.034, tp0 = 6.47,
#'                 cwi = 121.8, baseflow = 7.26)
#' hours <- fsr_storm_duration(p, dt_min = 60)
#' depth <- 70.8 * feh_arf(386.19, hours)
#' flood <- fsr_run(feh_design_storm(depth, hours, dt_min = 60), p)
#' max(flood$flow_m3s)
#' @seealso [fsr_params()], [feh_design_storm()], [fsr_unit_hydrograph()]
#' @export
fsr_run <- function(storm, params, pr_override = NULL) {
  .check(inherits(params, "FsrParams"), "params must come from fsr_params()")
  .check(is.data.frame(storm) && all(c("time_min", "rainfall_mm") %in% names(storm)) &&
           nrow(storm) >= 2L, "storm must have columns time_min and rainfall_mm, and two rows")
  rain <- storm$rainfall_mm
  checkmate::assert_numeric(rain, lower = 0, finite = TRUE, any.missing = FALSE)
  dt_min <- diff(storm$time_min)
  .check(all(is.finite(dt_min)) && dt_min[1L] > 0 && all(abs(dt_min - dt_min[1L]) < 1e-6),
         "storm must have even time steps")
  dt_min <- dt_min[1L]
  pr <- pr_override %||%
    fsr_percentage_runoff(params$spr, params$cwi, sum(rain), params$urbext)
  checkmate::assert_number(pr, lower = 0, upper = 100)

  unit <- fsr_unit_hydrograph(params$tp0, params$area, dt_min / 60)$flow_m3s
  n <- length(rain) + length(unit) - 1L
  rain <- c(rain, numeric(n - length(rain)))
  net <- rain * pr / 100
  response <- numeric(n)
  # The unit hydrograph is for 10 mm of net rain.
  for (i in which(net > 0)) {
    k <- seq_along(unit) + i - 1L
    response[k] <- response[k] + net[i] / 10 * unit
  }
  time_min <- storm$time_min[1L] + (seq_len(n) - 1) * dt_min
  out <- data.table::data.table(
    time_min = time_min, time_hr = time_min / 60, rainfall_mm = rain, net_rain_mm = net,
    response_m3s = response, baseflow_m3s = params$baseflow,
    flow_m3s = response + params$baseflow
  )
  data.table::setattr(out, "PR", pr)
  data.table::setattr(out, "params", params)
  data.table::setattr(out, "peak_flow_m3s", max(out$flow_m3s))
  out
}
