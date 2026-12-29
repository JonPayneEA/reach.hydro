# =============================================================================
# Tool:        reach.hydro series inputs
# Description: Takes the rainfall, flow, level and potential evaporation series of reach.utils
#              (from reach.io or read_hydro_series()) and gives the model, the calibration and
#              the FEH functions the plain vectors and tables they need, and back again.
# Flode Module: reach.hydro
# Author:      Forecasting and Warning Team
# Created:     2026-02-23
# Modified:    2026-12-28 - the classes come from reach.utils, so none is known by its name
# Tier:        1
# Inputs:      Series objects of reach.utils
# Outputs:     Numeric vectors; data.tables; series objects
# Dependencies: S7, data.table, reach.utils
# =============================================================================

# ---- What a series is --------------------------------------------------------

.is_series <- function(x) {
  S7::S7_inherits(x, FlodeHydroData) || S7::S7_inherits(x, FlodePotEvapData)
}

# "rainfall", "flow", "level", "pe" or another quantity; NA where a file was read without one.
.series_quantity <- function(x) {
  if (S7::S7_inherits(x, FlodePotEvapData)) "pe" else x@parameter
}

# The step in minutes: 1440 for daily; NA if not known.
.timestep_min <- function(x) as.integer(round(series_step_minutes(x)))

.assert_series <- function(x, arg_name) {
  .check(.is_series(x), sprintf(
    "%s: expected a series, such as reach.io or read_hydro_series() returns; got %s.",
    arg_name, paste(class(x), collapse = "/")
  ))
  invisible(x)
}

# Stops unless `x` is a series of `quantity`.
.assert_quantity <- function(x, quantity, arg_name) {
  .assert_series(x, arg_name)
  got <- .series_quantity(x)
  if (got %in% quantity) return(invisible(x))
  if (is.na(got)) {
    got <- sprintf("one that does not say what it holds. Read it with parameter = \"%s\"",
                   quantity)
  }
  stop(sprintf("%s: expected a %s series; got %s.", arg_name, quantity, got), call. = FALSE)
}

.assert_rainfall <- function(x, arg_name = "x") .assert_quantity(x, "rainfall", arg_name)

.assert_flow <- function(x, arg_name = "x") .assert_quantity(x, "flow", arg_name)

# Mismatched steps would give wrong model output without complaint.
.assert_same_timestep <- function(x, y) {
  steps <- c(.timestep_min(x), .timestep_min(y))
  label <- function(m) if (is.na(m)) "of unknown step" else sprintf("%d minutes", m)
  .check(!anyNA(steps) && steps[1] == steps[2], sprintf(
    "timestep mismatch: one series is %s and the other is %s. The model needs one step for both.",
    label(steps[1]), label(steps[2])
  ))
  invisible(TRUE)
}

# ---- Taking values out -------------------------------------------------------

#' The values, times and dates of a series
#'
#' @param x A series object, such as [reach.utils::FlodeFlow_15min]: what `reach.io` returns, and
#'   what [reach.utils::read_hydro_series()] returns.
#' @param na_quality Quality flags whose values become `NA`, where the readings have a `quality`
#'   column. `character(0)` keeps every value.
#' @return `hydrodata_values()` gives a numeric vector named by time, `hydrodata_datetimes()` the
#'   times (POSIXct) and `hydrodata_dates()` the dates.
#' @export
hydrodata_values <- function(x, na_quality = c("Missing", "Suspect")) {
  .assert_series(x, "x")
  readings <- x@readings
  values <- readings$value
  if ("quality" %in% names(readings)) values[readings$quality %in% na_quality] <- NA_real_
  stats::setNames(values, as.character(readings$dateTime))
}

#' @rdname hydrodata_values
#' @export
hydrodata_datetimes <- function(x) {
  .assert_series(x, "x")
  x@readings$dateTime
}

#' @rdname hydrodata_values
#' @export
hydrodata_dates <- function(x) {
  .assert_series(x, "x")
  x@readings$date
}

# ---- Inputs for the model ----------------------------------------------------

#' A rainfall series as a numeric vector for the PDM
#'
#' Extracts rainfall depths, applies quality filtering, and aligns the series
#' to a regular time grid. Returns a plain numeric vector in mm/timestep,
#' ready to pass as `rainfall_mm` to [sim_pdm()].
#'
#' @param x          A rainfall series, such as [reach.utils::FlodeRainfall_15min].
#' @param na_quality Quality flags to replace with `NA`. Default
#'                   `c("Missing", "Suspect")`.
#'
#' @return Numeric vector of rainfall depths \[mm/timestep\].
#' @seealso [as_pet_input()], [as_pdm_input()], [sim_pdm()]
#' @export
as_rain_input <- function(x, na_quality = c("Missing", "Suspect")) {
  .assert_rainfall(x, "x")
  hydrodata_values(x, na_quality)
}

#' A PET series as a numeric vector for the PDM
#'
#' Takes a potential evaporation series, such as [reach.utils::FlodePotEvap_Daily], or a
#' level or flow series holding PET (gridded PET imported as a flow-unit series, say). For the
#' common case of estimating PET from temperature, use a separate PET
#' estimation function and pass the result directly to [sim_pdm()].
#'
#' @param x          A series holding PET \[mm/timestep\].
#' @param na_quality Quality flags to replace with `NA`.
#'
#' @return Numeric vector \[mm/timestep\].
#' @seealso [as_rain_input()], [as_pdm_input()]
#' @export
as_pet_input <- function(x, na_quality = c("Missing", "Suspect")) {
  .assert_series(x, "x")
  hydrodata_values(x, na_quality)
}

#' Rainfall and PET series as inputs for the PDM
#'
#' Checks that the two share a step, aligns them by time (inner join), applies the quality
#' flags, and returns what [sim_pdm()] and the calibration functions take: the `rain` and `pet` vectors,
#' the timestep in minutes, and a `forcing` table.
#'
#' The PDM cannot run with gaps in its forcing. If any rainfall or PET value is
#' `NA` after the quality flags are applied, the function stops and says where
#' the gaps are. Nothing is filled in. Fill the gaps deliberately, for example
#' from another gauge, and run again.
#'
#' The `datetimes` are the series' `dateTime` values, unchanged. [sim_pdm()]
#' labels its rows with interval-end times, so check that the
#' series' convention matches before comparing output with other series. [as_obs_flow()]
#' aligns to the same values, so the pair stays consistent.
#'
#' @param rainfall  A rainfall series, such as [reach.utils::FlodeRainfall_15min].
#' @param pet       A series holding PET \[mm/timestep\].
#' @param na_quality Quality flags to replace with `NA`.
#'
#' @return A named list: `rain` (numeric), `pet` (numeric), `dates` (Date),
#'   `datetimes` (POSIXct), `n` (integer), `timestep_min` (integer, 1440 for
#'   daily data) and `forcing` (a data.frame with columns
#'   `rain`, `pet` and `time`, for [calibrate_pdm()] and [run_pdm()]).
#'
#' @examples
#' \dontrun{
#' inputs <- as_pdm_input(rainfall_obj, pet_obj)
#' res <- sim_pdm(inputs$rain, inputs$pet, pdm_presets("standard"),
#'                inputs$timestep_min, datetime = inputs$datetimes)
#'
#' # Calibration: observed flow on the same timesteps
#' obs <- as_obs_flow(flow_obj, inputs$datetimes)
#' cal <- calibrate_pdm(config, inputs$forcing, obs, lower, upper)
#' }
#'
#' @seealso [sim_pdm()], [as_rain_input()], [as_obs_flow()]
#' @export
as_pdm_input <- function(rainfall, pet, na_quality = c("Missing", "Suspect")) {
  .assert_rainfall(rainfall, "rainfall")
  .assert_series(pet, "pet")
  .assert_same_timestep(rainfall, pet)

  rain_dt <- rainfall@readings
  pet_dt  <- pet@readings

  # Daily series are matched on the calendar date, so a PET series stamped at a
  # different hour of the day still lines up. Sub-daily series match on dateTime.
  key <- if (.timestep_min(rainfall) %in% 1440L) "date" else "dateTime"
  .stop_on_repeated_steps(rain_dt[[key]], "rainfall")
  .stop_on_repeated_steps(pet_dt[[key]], "pet")

  rain_sel <- data.table::data.table(
    dateTime     = rain_dt$dateTime,
    date         = rain_dt$date,
    rain         = rain_dt$value,
    rain_quality = if ("quality" %in% names(rain_dt)) rain_dt$quality else NA_character_
  )
  pet_sel <- data.table::data.table(
    step        = pet_dt[[key]],
    pet         = pet_dt$value,
    pet_quality = if ("quality" %in% names(pet_dt)) pet_dt$quality else NA_character_
  )
  data.table::setnames(pet_sel, "step", key)
  merged <- merge(rain_sel, pet_sel, by = key)

  if (nrow(merged) == 0L)
    stop("as_pdm_input: no overlapping timesteps between rainfall and pet series.",
         call. = FALSE)

  # Apply quality flags
  if (length(na_quality) > 0) {
    merged[rain_quality %in% na_quality, rain := NA_real_]
    merged[pet_quality  %in% na_quality, pet  := NA_real_]
  }

  .stop_on_forcing_gaps(merged)

  list(
    rain         = merged$rain,
    pet          = merged$pet,
    dates        = merged$date,
    datetimes    = merged$dateTime,
    n            = nrow(merged),
    timestep_min = .timestep_min(rainfall),
    forcing      = data.frame(rain = merged$rain, pet = merged$pet,
                              time = merged$dateTime)
  )
}

# A series can hold several measures. Two readings for one timestep would
# multiply rows in the join, so stop and ask for one measure.
.stop_on_repeated_steps <- function(steps, what) {
  if (anyDuplicated(steps))
    stop(sprintf(paste0(
      "as_pdm_input: the %s series has more than one reading for some timesteps, ",
      "which happens when the series holds several measures. Keep one measure ",
      "(for example one gauge) and try again."), what), call. = FALSE)
  invisible(TRUE)
}

# Stop, naming the gaps, when rainfall or PET has NA left after quality filtering.
# The PDM engine rejects NA, and filling would put invented rainfall into a
# calibration, so the caller fills gaps on purpose.
.stop_on_forcing_gaps <- function(merged) {
  bad <- is.na(merged$rain) | is.na(merged$pet)
  if (!any(bad)) return(invisible(TRUE))
  runs  <- rle(bad)
  ends  <- cumsum(runs$lengths)
  start <- ends - runs$lengths + 1L
  gap   <- which(runs$values)
  first <- gap[1L]
  long  <- gap[which.max(runs$lengths[gap])]
  stamp <- function(i) format(merged$dateTime[i], "%Y-%m-%d %H:%M")
  stop(sprintf(paste0(
    "as_pdm_input: the PDM cannot run with gaps in its forcing. After quality ",
    "filtering, rainfall has %d NA and PET has %d NA, out of %d timesteps, in %d gap(s). ",
    "First gap: %s to %s (%d steps). Longest gap: %s to %s (%d steps). ",
    "Fill the gaps deliberately, for example from another gauge, then run again."),
    sum(is.na(merged$rain)), sum(is.na(merged$pet)), nrow(merged), length(gap),
    stamp(start[first]), stamp(ends[first]), runs$lengths[first],
    stamp(start[long]), stamp(ends[long]), runs$lengths[long]),
    call. = FALSE)
}

#' A flow series as annual maxima for the FEH methods
#'
#' Extracts annual maximum flows from a flow series, using [annual_maxima()] internally.
#' Returns a numeric vector of annual maxima ready to pass to [feh_single_site()], [feh_pooled()], or [fit_glo()].
#' Years with too little flow data are left out, with a warning that names them.
#'
#' @param x               A flow series, such as [reach.utils::FlodeFlow_15min].
#' @param water_year_start Integer month that starts the water year. Default 10.
#' @param na_quality      Quality flags to replace with `NA`.
#' @param complete        Least share of a water year that must have a flow. Default 0.9.
#' @param min_years       Minimum number of complete water years required.
#'                        Stops with an error if the record is shorter.
#'                        Default 5.
#'
#' @return Numeric vector of annual maximum flows \[m³/s or original units\],
#'   one value per water year. Attribute `water_years` gives the year integers.
#'
#' @examples
#' \dontrun{
#' amax <- as_amax(flow_obj)
#' fit  <- feh_single_site(amax)
#' }
#'
#' @seealso [feh_single_site()], [feh_pooled()], [annual_maxima()]
#' @export
as_amax <- function(x,
                    water_year_start = 10L,
                    na_quality       = c("Missing", "Suspect"),
                    min_years        = 5L,
                    complete         = 0.9) {
  .assert_flow(x, "x")

  checkmate::assert_number(complete, lower = 0, upper = 1)

  vals  <- hydrodata_values(x, na_quality)
  dates <- hydrodata_datetimes(x)

  am <- annual_maxima(vals, dates, water_year_start = water_year_start)

  # Worked out first: inside am[...], `complete` would be the column.
  whole <- am$complete >= complete
  short <- am$water_year[!whole]
  if (length(short))
    warning(sprintf("as_amax: left out %d water year(s) with flow for less than %g%% of the year: %s.",
                    length(short), 100 * complete, paste(short, collapse = ", ")), call. = FALSE)
  am <- am[whole, ]

  n_complete <- nrow(am)
  if (n_complete < min_years)
    stop(sprintf(paste("as_amax: only %d complete water years in record; min_years = %d.",
                       "Extend the record or reduce min_years."),
                 n_complete, min_years), call. = FALSE)

  result <- am$annual_max
  attr(result, "water_years") <- am$water_year
  result
}

#' A flow series as peaks over a threshold for feh_pot()
#'
#' Extracts independent peaks over a threshold from a flow
#' series using [peaks_over_threshold()].
#'
#' @param x         A flow series, such as [reach.utils::FlodeFlow_15min].
#' @param threshold Flow threshold \[same units as x\].
#' @param min_sep_days,trough What makes two peaks separate floods, as in
#'                  [peaks_over_threshold()].
#' @param na_quality Quality flags to replace with `NA`.
#'
#' @return A `data.table` with columns `date`, `peak_flow`, `peak_index`, and
#'   attribute `n_years` (record length in years, for use in [feh_pot()]).
#'
#' @examples
#' \dontrun{
#' peaks   <- as_pot(flow_obj, threshold = 150)
#' fit_pot <- feh_pot(peaks$peak_flow, threshold = 150,
#'                    n_years = attr(peaks, "n_years"))
#' }
#'
#' @seealso [feh_pot()], [peaks_over_threshold()]
#' @export
as_pot <- function(x, threshold, min_sep_days = 3, trough = 2 / 3,
                   na_quality = c("Missing", "Suspect")) {
  .assert_flow(x, "x")
  checkmate::assert_number(threshold, lower = 0)

  vals  <- hydrodata_values(x, na_quality)
  dates <- hydrodata_datetimes(x)

  # Record length in years (approximate from date range)
  n_years <- diff(range(.as_days(dates), na.rm = TRUE)) / 365.25

  peaks <- peaks_over_threshold(vals, dates, threshold = threshold,
                                min_sep_days = min_sep_days, trough = trough)
  attr(peaks, "n_years")   <- n_years
  attr(peaks, "threshold") <- threshold
  peaks
}

#' A flow series as the observed flow for calibration
#'
#' Extracts the value vector from a flow series, aligning to a supplied date
#' vector so the observed series lines up with model output from [sim_pdm()]
#' and with the `forcing` from [as_pdm_input()]. Unlike the forcing, observed
#' flow may hold `NA`: the calibration functions leave those steps out of the
#' score.
#'
#' @param x          A flow series, such as [reach.utils::FlodeFlow_15min].
#' @param datetimes  POSIXct vector of model timesteps (from [as_pdm_input()]).
#' @param na_quality Quality flags to replace with `NA`.
#'
#' @return Numeric vector, same length as `datetimes`, with NA for any
#'   timesteps not present in the flow record.
#'
#' @seealso [calibrate_pdm()], [as_pdm_input()]
#' @export
as_obs_flow <- function(x, datetimes, na_quality = c("Missing", "Suspect")) {
  .assert_flow(x, "x")

  # A new table: the object's own keeps every value.
  flow <- data.table::data.table(dateTime = hydrodata_datetimes(x),
                                 value = unname(hydrodata_values(x, na_quality)))
  merge(data.table::data.table(dateTime = datetimes), flow, by = "dateTime", all.x = TRUE)$value
}

#' Turn PDM output into a flow series
#'
#' Holds the simulated flow from [sim_pdm()] in the class observed flow has, so it can go to
#' `monthly_flow_stats()`, `baseflow_separate()`, `q_n_day()` and the others that take a series.
#' `flow_stats()` takes plain numbers only. The class follows the simulation's step:
#' [reach.utils::FlodeFlow_Daily], [reach.utils::FlodeFlow_15min], or
#' [reach.utils::FlodeSeries] for any other.
#'
#' The simulation needs times. Run [sim_pdm()] with `datetime`, or pass it series, which supply
#' them. The `date` column holds the UTC date of each time. No `quality` column is written, so
#' simulated values are never mistaken for flagged observations.
#'
#' @param sim  The data.table returned by [sim_pdm()].
#' @param flow Which flow column to use: `"qsim_cms"` (mean flow over the
#'   interval) or `"qsim_end_cms"` (flow at the end of the interval).
#' @param measure_notation Label for the series in the `measure_notation`
#'   column. Default `"pdm_sim"`.
#'
#' @return A flow series.
#'
#' @examples
#' time <- as.POSIXct("2026-01-01", tz = "UTC") + 3600 * 1:3
#' sim <- sim_pdm(c(0, 10, 5), rep(0.05, 3), pdm_presets("standard"), 60L, datetime = time)
#' pdm_to_hydrodata(sim)
#'
#' @seealso [sim_pdm()], [as_pdm_input()], [as_obs_flow()]
#' @export
pdm_to_hydrodata <- function(sim, flow = c("qsim_cms", "qsim_end_cms"),
                             measure_notation = "pdm_sim") {
  flow <- match.arg(flow)
  .check(is.data.frame(sim) && all(c("datetime", flow) %in% names(sim)),
         paste0("pdm_to_hydrodata: sim must be the output of sim_pdm(), with a datetime column ",
                "and a ", flow, " column."))
  .check(!anyNA(sim$datetime),
         paste("pdm_to_hydrodata: the simulation has no timestamps. Run sim_pdm() with",
               "datetime = ..., or give it series, which supply them."))
  .check(nrow(sim) >= 2L, "pdm_to_hydrodata: need at least two timesteps to find the timestep.")
  hydro_series(data.table::data.table(dateTime = sim$datetime, value = sim[[flow]]), "flow",
               measure_notation = measure_notation)
}

# ---- What a run log records --------------------------------------------------

#' Summarise a series for a run log
#'
#' @param x A series object, such as [reach.utils::FlodeFlow_15min].
#' @return Named list: `class`, `parameter`, `period_name`, `from_date`,
#'   `to_date`, `n_rows`, `n_measures`, `downloaded_at`. What a potential evaporation series
#'   does not have is `NA`.
#' @export
hydrodata_provenance <- function(x) {
  .assert_series(x, "x")
  pe <- S7::S7_inherits(x, FlodePotEvapData)
  list(
    class         = class(x)[1],
    parameter     = if (pe) NA else x@parameter,
    period_name   = x@period_name,
    from_date     = x@from_date,
    to_date       = x@to_date,
    n_rows        = x@n_rows,
    n_measures    = if (pe) NA else x@n_measures,
    downloaded_at = if (pe) x@created_at else x@downloaded_at
  )
}
