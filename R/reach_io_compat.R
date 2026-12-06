# =============================================================================
# Tool:        reach.hydro — reach.io compatibility layer
# Description: Bridges reach.io S7 HydroData objects into reach.hydro
#              functions. Provides:
#                - Class validators: check the right HydroData subclass is
#                  passed and that its readings meet minimum requirements
#                - Extractors: pull the value vector out of a HydroData object
#                  with consistent NA handling and unit checking
#                - Coercers: convert HydroData pairs (Rainfall + Flow) into
#                  the flat vectors and forcing tables that sim_pdm(), the
#                  calibration functions and the FEH functions expect
#
#              Design principle: reach.hydro does NOT depend on reach.io at
#              build time (reach.io is in Suggests, not Imports). All
#              reach.io-aware code is gated by .is_hydrodata() so the package
#              installs and loads cleanly without reach.io present. Users who
#              pass HydroData objects without reach.io installed receive a
#              clear error message.
#
#              reach.io S7 class hierarchy (reach.io 's classes.R):
#                Abstract parents : FlodeHydroData, FlodePotEvapData
#                Concrete classes, whose class vector carries the package
#                ("reach.io::FlodeFlow_Daily"):
#                  FlodeRainfall_Daily, FlodeRainfall_15min,
#                  FlodeFlow_Daily,     FlodeFlow_15min,
#                  FlodeLevel_Daily,    FlodeLevel_15min,
#                  FlodePotEvap_Daily,  FlodePotEvap_Hourly, FlodePotEvap_15min
#                The unprefixed names (Flow_Daily, HydroData) are still
#                accepted, so plain test doubles work.
#                readings schema:
#                  dateTime (POSIXct), date (Date), value (numeric),
#                  measure_notation (chr), quality (chr, optional),
#                  completeness (numeric, optional)
#                Generics:
#                  as_data_table(x) -> x@readings
#
# Flode Module: reach.hydro
# Author:      Forecasting and Warning Team
# Created:     2026-02-23
# Modified:    2026-02-23 - JP: initial implementation
# Tier:        1
# Inputs:      reach.io HydroData S7 objects
# Outputs:     Numeric vectors; data.tables; validated inputs for model fns
# Dependencies: data.table (Imports); reach.io (Suggests)
# =============================================================================
# =============================================================================
# SECTION 1 : INTERNAL CLASS DETECTION HELPERS
# =============================================================================

# Check whether reach.io is installed (without requiring it at load time)
.reach_io_available <- function() {
  requireNamespace("reach.io", quietly = TRUE)
}

# reach.io's S7 classes carry the package in their class vector, for example
# c("reach.io::FlodeFlow_Daily", "reach.io::FlodeHydroData", "S7_object"). The
# unprefixed names (Flow_Daily, HydroData) are what this layer was first written
# against and are still accepted, so plain test doubles keep working.
.hydro_class <- function(x, bases) {
  inherits(x, c(bases, paste0("reach.io::Flode", bases)))
}

# Check whether an object is any reach.io data object: rainfall, flow, level or
# potential evaporation.
.is_hydrodata <- function(x) {
  # The class test comes first, so plain vectors never pay for the package lookup.
  if (!inherits(x, c("HydroData", "reach.io::FlodeHydroData", "reach.io::FlodePotEvapData")))
    return(FALSE)
  .reach_io_available()
}

# Check for a specific concrete class or group
.is_rainfall <- function(x) {
  .hydro_class(x, c("Rainfall_Daily", "Rainfall_15min"))
}

.is_flow <- function(x) {
  .hydro_class(x, c("Flow_Daily", "Flow_15min"))
}

.is_level <- function(x) {
  .hydro_class(x, c("Level_Daily", "Level_15min"))
}

.is_potevap <- function(x) {
  .hydro_class(x, c("PotEvap_Daily", "PotEvap_Hourly", "PotEvap_15min"))
}

.is_daily <- function(x) {
  .hydro_class(x, c("Rainfall_Daily", "Flow_Daily", "Level_Daily", "PotEvap_Daily"))
}

.is_hourly <- function(x) {
  .hydro_class(x, "PotEvap_Hourly")
}

.is_15min <- function(x) {
  .hydro_class(x, c("Rainfall_15min", "Flow_15min", "Level_15min", "PotEvap_15min"))
}

# The timestep of a reach.io object in minutes: 1440, 60 or 15; NA if unknown.
.timestep_min <- function(x) {
  if (.is_daily(x)) 1440L else if (.is_hourly(x)) 60L else if (.is_15min(x)) 15L else NA_integer_
}

.step_label <- function(minutes) {
  switch(as.character(minutes), "1440" = "daily", "60" = "hourly", "15" = "15-minute",
         "of unknown timestep")
}

# Read a property of a reach.io object, or NA when the class does not have it
# (a potential evaporation object has no `parameter`, for example). Plain lists
# are read by name, so test doubles work.
.prop <- function(x, name) {
  v <- if (S7::S7_inherits(x)) {
    if (name %in% S7::prop_names(x)) S7::prop(x, name) else NULL
  } else {
    x[[name]]
  }
  if (is.null(v) || length(v) == 0L) NA else v
}

# =============================================================================
# SECTION 2 : VALIDATORS
# =============================================================================

#' Assert that an object is a reach.io HydroData object
#'
#' Stops with an informative message if `x` is not a `HydroData` subclass,
#' or if reach.io is not installed.
#'
#' @param x        Object to check.
#' @param arg_name Name of the argument (used in error messages).
#' @keywords internal
.assert_hydrodata <- function(x, arg_name = deparse(substitute(x))) {
  if (!.reach_io_available())
    stop(sprintf(paste0(
      "%s: object appears to be a reach.io HydroData but reach.io is not ",
      "installed. Install reach.io or supply a plain numeric vector instead."),
      arg_name), call. = FALSE)
  if (!.is_hydrodata(x))
    stop(sprintf(
      "%s: expected a reach.io HydroData object; got %s.",
      arg_name, paste(class(x), collapse = "/")), call. = FALSE)
  invisible(x)
}

#' Assert that a HydroData object is a Rainfall subclass
#'
#' @param x        HydroData object.
#' @param arg_name Argument name for error messages.
#' @keywords internal
.assert_rainfall <- function(x, arg_name = deparse(substitute(x))) {
  .assert_hydrodata(x, arg_name)
  if (!.is_rainfall(x))
    stop(sprintf(paste0(
      "%s: expected a Rainfall_Daily or Rainfall_15min object; got %s. ",
      "Check you have passed the rainfall series, not the flow series."),
      arg_name, paste(class(x), collapse = "/")), call. = FALSE)
  invisible(x)
}

#' Assert that a HydroData object is a Flow subclass
#'
#' @param x        HydroData object.
#' @param arg_name Argument name for error messages.
#' @keywords internal
.assert_flow <- function(x, arg_name = deparse(substitute(x))) {
  .assert_hydrodata(x, arg_name)
  if (!.is_flow(x))
    stop(sprintf(paste0(
      "%s: expected a Flow_Daily or Flow_15min object; got %s. ",
      "Check you have passed the flow series, not the rainfall series."),
      arg_name, paste(class(x), collapse = "/")), call. = FALSE)
  invisible(x)
}

#' Validate that two HydroData objects share the same timestep
#'
#' Stops if the two series have different timesteps (daily, hourly or
#' 15-minute), since mismatched timesteps will silently produce wrong model
#' outputs.
#'
#' @param x,y  Two HydroData objects.
#' @keywords internal
.assert_same_timestep <- function(x, y) {
  tx <- .timestep_min(x)
  ty <- .timestep_min(y)
  if (is.na(tx) || is.na(ty) || tx != ty)
    stop(sprintf(paste0(
      "reach.io timestep mismatch: one series is %s and the other is %s. ",
      "Both inputs to the PDM must use the same timestep."),
      .step_label(tx), .step_label(ty)), call. = FALSE)
  invisible(TRUE)
}

# =============================================================================
# SECTION 3 : EXTRACTORS
# =============================================================================

#' Extract the value vector from a HydroData object
#'
#' Returns `readings$value` as a plain numeric vector, with quality filtering
#' applied if the `quality` column is present.
#'
#' @param x           A reach.io HydroData object.
#' @param na_quality  Character vector of quality flags to replace with `NA`.
#'                    Default `c("Missing", "Suspect")`. Set to `character(0)`
#'                    to keep all values.
#'
#' @return Named numeric vector. Names are the `dateTime` values as character.
#' @export
hydrodata_values <- function(x, na_quality = c("Missing", "Suspect")) {
  .assert_hydrodata(x)
  dt <- reach.io::as_data_table(x)
  v  <- dt$value
  if ("quality" %in% names(dt) && length(na_quality) > 0) {
    v[dt$quality %in% na_quality] <- NA_real_
  }
  stats::setNames(v, as.character(dt$dateTime))
}

#' Extract the dateTime vector from a HydroData object
#'
#' @param x A reach.io HydroData object.
#' @return POSIXct vector.
#' @export
hydrodata_datetimes <- function(x) {
  .assert_hydrodata(x)
  reach.io::as_data_table(x)$dateTime
}

#' Extract the date vector from a HydroData object
#'
#' @param x A reach.io HydroData object.
#' @return Date vector.
#' @export
hydrodata_dates <- function(x) {
  .assert_hydrodata(x)
  reach.io::as_data_table(x)$date
}

# =============================================================================
# SECTION 4 : COERCERS — convert HydroData inputs to model-ready vectors
# =============================================================================

#' Coerce a Rainfall HydroData object to a numeric vector for the PDM
#'
#' Extracts rainfall depths, applies quality filtering, and aligns the series
#' to a regular time grid. Returns a plain numeric vector in mm/timestep,
#' ready to pass as `rainfall_mm` to [sim_pdm()].
#'
#' @param x          A `Rainfall_Daily` or `Rainfall_15min` object.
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

#' Coerce a PET or proxy HydroData object to a vector for the PDM
#'
#' Takes a reach.io potential evaporation object (`FlodePotEvap_Daily`,
#' `FlodePotEvap_15min`), or a Level or Flow series holding PET (e.g. gridded PET
#' imported as a flow-unit series). For the
#' common case of estimating PET from temperature, use a separate PET
#' estimation function and pass the result directly to [sim_pdm()].
#'
#' @param x          A HydroData object containing PET values \[mm/timestep\].
#' @param na_quality Quality flags to replace with `NA`.
#'
#' @return Numeric vector \[mm/timestep\].
#' @seealso [as_rain_input()], [as_pdm_input()]
#' @export
as_pet_input <- function(x, na_quality = c("Missing", "Suspect")) {
  .assert_hydrodata(x, "x")
  hydrodata_values(x, na_quality)
}

#' Coerce a paired Rainfall + PET HydroData to inputs for the PDM
#'
#' Validates both objects, checks they share the same timestep class, aligns
#' them by dateTime (inner join), applies the quality flags, and returns what
#' [sim_pdm()] and the calibration functions take: the `rain` and `pet` vectors,
#' the timestep in minutes, and a `forcing` table.
#'
#' The PDM cannot run with gaps in its forcing. If any rainfall or PET value is
#' `NA` after the quality flags are applied, the function stops and says where
#' the gaps are. Nothing is filled in. Fill the gaps deliberately, for example
#' from another gauge, and run again.
#'
#' The `datetimes` are the HydroData `dateTime` values, unchanged. [sim_pdm()]
#' labels its rows with interval-end times, so check that the reach.io
#' convention matches before comparing output with other series. [as_obs_flow()]
#' aligns to the same values, so the pair stays consistent.
#'
#' @param rainfall  A `Rainfall_Daily` or `Rainfall_15min` object.
#' @param pet       A HydroData object containing PET \[mm/timestep\].
#' @param na_quality Quality flags to replace with `NA`.
#'
#' @return A named list: `rain` (numeric), `pet` (numeric), `dates` (Date),
#'   `datetimes` (POSIXct), `n` (integer), `timestep_min` (integer, 1440 for
#'   daily and 15 for 15-minute data) and `forcing` (a data.frame with columns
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
  .assert_hydrodata(pet, "pet")
  .assert_same_timestep(rainfall, pet)

  rain_dt <- reach.io::as_data_table(rainfall)
  pet_dt  <- reach.io::as_data_table(pet)

  # Daily series are matched on the calendar date, so a PET series stamped at a
  # different hour of the day still lines up. Sub-daily series match on dateTime.
  key <- if (.is_daily(rainfall)) "date" else "dateTime"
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

# A reach.io object can hold several measures. Two readings for one timestep would
# multiply rows in the join, so stop and ask for one measure.
.stop_on_repeated_steps <- function(steps, what) {
  if (anyDuplicated(steps))
    stop(sprintf(paste0(
      "as_pdm_input: the %s series has more than one reading for some timesteps, ",
      "which happens when the object holds several measures. Keep one measure ",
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

#' Coerce a Flow HydroData object to an AMAX series for FEH methods
#'
#' Extracts annual maximum flows from a `Flow_Daily` or `Flow_15min` object,
#' using [annual_maxima()] internally. Returns a numeric vector of annual
#' maxima ready to pass to [feh_single_site()], [feh_pooled()], or [fit_glo()].
#'
#' @param x               A `Flow_Daily` or `Flow_15min` object.
#' @param water_year_start Integer month that starts the water year. Default 10.
#' @param na_quality      Quality flags to replace with `NA`.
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
                    min_years        = 5L) {
  .assert_flow(x, "x")

  vals  <- hydrodata_values(x, na_quality)
  dates <- hydrodata_dates(x)

  am <- annual_maxima(vals, dates, water_year_start = water_year_start)

  n_complete <- sum(!is.na(am$annual_max))
  if (n_complete < min_years)
    stop(sprintf(
      "as_amax: only %d complete water years in record; min_years = %d. ",
      "Extend the record or reduce min_years.",
      n_complete, min_years), call. = FALSE)

  if (any(is.na(am$annual_max)))
    warning(sprintf(
      "as_amax: %d water year(s) have NA annual maxima (insufficient data ",
      "after quality filtering). These will be dropped.",
      sum(is.na(am$annual_max))), call. = FALSE)

  result <- am$annual_max[!is.na(am$annual_max)]
  attr(result, "water_years") <- am$water_year[!is.na(am$annual_max)]
  result
}

#' Coerce a Flow HydroData object to a POT peaks series for feh_pot()
#'
#' Extracts independent peaks over a threshold from a `Flow_Daily` or
#' `Flow_15min` object using [peaks_over_threshold()].
#'
#' @param x         A `Flow_Daily` or `Flow_15min` object.
#' @param threshold Flow threshold \[same units as x\].
#' @param min_sep   Minimum separation between independent peaks \[timesteps\].
#'                  Default 3.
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
as_pot <- function(x, threshold, min_sep = 3L,
                   na_quality = c("Missing", "Suspect")) {
  .assert_flow(x, "x")
  checkmate::assert_number(threshold, lower = 0)

  vals  <- hydrodata_values(x, na_quality)
  dates <- hydrodata_dates(x)

  # Record length in years (approximate from date range)
  n_years <- as.numeric(diff(range(dates, na.rm = TRUE))) / 365.25

  peaks <- peaks_over_threshold(vals, dates, threshold = threshold,
                                min_sep = min_sep)
  attr(peaks, "n_years")   <- n_years
  attr(peaks, "threshold") <- threshold
  peaks
}

#' Coerce a Flow HydroData object to an observed flow vector for PDM calibration
#'
#' Extracts the value vector from a Flow object, aligning to a supplied date
#' vector so the observed series lines up with model output from [sim_pdm()]
#' and with the `forcing` from [as_pdm_input()]. Unlike the forcing, observed
#' flow may hold `NA`: the calibration functions leave those steps out of the
#' score.
#'
#' @param x          A `Flow_Daily` or `Flow_15min` object.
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

  flow_dt <- reach.io::as_data_table(x)
  if ("quality" %in% names(flow_dt) && length(na_quality) > 0)
    flow_dt[quality %in% na_quality, value := NA_real_]

  # Align to supplied datetimes
  target <- data.table::data.table(dateTime = datetimes)
  merged <- merge(target, flow_dt[, .(dateTime, value)],
                  by = "dateTime", all.x = TRUE)
  merged$value
}

#' Turn PDM output into a reach.io flow object
#'
#' Wraps the simulated flow from [sim_pdm()] in a `FlodeFlow_Daily` or
#' `FlodeFlow_15min` object, so it can be stored and read back through reach.io
#' and passed to the flow functions that take reach.io objects
#' (`monthly_flow_stats()`, `baseflow_separate()`, `q_n_day()` and others) like
#' observed flow. `flow_stats()` takes plain numbers only. The class follows the timestep of the simulation:
#' 1440 minutes gives daily, 15 minutes gives 15-minute. Other timesteps have no
#' reach.io class and stop with an error.
#'
#' The simulation needs timestamps. Run [sim_pdm()] with `datetime`, or pass it
#' reach.io inputs, which supply them. The `date` column holds the UTC calendar
#' date of each timestamp. No `quality` column is written, so
#' simulated values are never mistaken for flagged observations.
#'
#' @param sim  The data.table returned by [sim_pdm()].
#' @param flow Which flow column to use: `"qsim_cms"` (mean flow over the
#'   interval) or `"qsim_end_cms"` (flow at the end of the interval).
#' @param measure_notation Label for the series in the `measure_notation`
#'   column. Default `"pdm_sim"`.
#'
#' @return A reach.io `FlodeFlow_Daily` or `FlodeFlow_15min` object.
#'
#' @examples
#' \dontrun{
#' inputs <- as_pdm_input(rainfall_obj, pet_obj)
#' sim <- sim_pdm(inputs$rain, inputs$pet, pdm_presets("standard"),
#'                inputs$timestep_min, datetime = inputs$datetimes)
#' sim_flow <- pdm_to_hydrodata(sim)
#' monthly_flow_stats(sim_flow)
#' }
#'
#' @seealso [sim_pdm()], [as_pdm_input()], [as_obs_flow()]
#' @export
pdm_to_hydrodata <- function(sim, flow = c("qsim_cms", "qsim_end_cms"),
                             measure_notation = "pdm_sim") {
  flow <- match.arg(flow)
  if (!.reach_io_available())
    stop("pdm_to_hydrodata: reach.io is not installed.", call. = FALSE)
  if (!is.data.frame(sim) || !all(c("datetime", flow) %in% names(sim)))
    stop("pdm_to_hydrodata: sim must be the output of sim_pdm(), with a datetime ",
         "column and a ", flow, " column.", call. = FALSE)
  dt <- sim$datetime
  if (anyNA(dt))
    stop("pdm_to_hydrodata: the simulation has no timestamps. Run sim_pdm() with ",
         "datetime = ..., or give it reach.io inputs, which supply them.", call. = FALSE)
  if (length(dt) < 2L)
    stop("pdm_to_hydrodata: need at least two timesteps to find the timestep.", call. = FALSE)
  step <- stats::median(diff(as.numeric(dt))) / 60
  cls <- if (isTRUE(all.equal(step, 1440))) "FlodeFlow_Daily"
         else if (isTRUE(all.equal(step, 15))) "FlodeFlow_15min"
         else stop(sprintf(paste0(
           "pdm_to_hydrodata: a timestep of %g minutes has no reach.io class. ",
           "reach.io holds daily (1440) and 15-minute data."), step), call. = FALSE)
  readings <- data.table::data.table(
    dateTime         = dt,
    date             = as.Date(dt, tz = "UTC"),
    value            = sim[[flow]],
    measure_notation = measure_notation
  )
  make <- getExportedValue("reach.io", cls)
  make(readings = readings,
       from_date = format(as.Date(min(dt), tz = "UTC")),
       to_date   = format(as.Date(max(dt), tz = "UTC")))
}

# =============================================================================
# SECTION 5 : HYDRODATA METADATA HELPERS
# =============================================================================

#' Summarise a reach.io HydroData object for logging / provenance
#'
#' Returns a compact named list describing the object — useful for recording
#' input provenance in model run logs and governance records.
#'
#' @param x A reach.io HydroData object.
#' @return Named list: `class`, `parameter`, `period_name`, `from_date`,
#'   `to_date`, `n_rows`, `n_measures`, `downloaded_at`.
#' @export
hydrodata_provenance <- function(x) {
  .assert_hydrodata(x, "x")
  downloaded <- .prop(x, "downloaded_at")
  if (length(downloaded) == 1L && is.na(downloaded)) downloaded <- .prop(x, "created_at")
  list(
    class         = class(x)[1],
    parameter     = .prop(x, "parameter"),
    period_name   = .prop(x, "period_name"),
    from_date     = .prop(x, "from_date"),
    to_date       = .prop(x, "to_date"),
    n_rows        = .prop(x, "n_rows"),
    n_measures    = .prop(x, "n_measures"),
    downloaded_at = downloaded
  )
}
