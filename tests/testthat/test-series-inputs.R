# The series of reach.utils as model inputs, and simulated flow as a series.
library(testthat)
library(reach.hydro)

# =============================================================================
# CLASS DETECTION
# =============================================================================

test_that("a series is known by its class, and its quantity by what it holds", {
  is_series <- reach.hydro:::.is_series
  quantity <- reach.hydro:::.series_quantity
  for (name in c("Flow_Daily", "Flow_15min", "Rainfall_Daily", "PotEvap_Hourly")) {
    expect_true(is_series(.make_mock_hydrodata(name)))
  }
  expect_equal(quantity(.make_mock_hydrodata("Flow_15min")), "flow")
  expect_equal(quantity(.make_mock_hydrodata("Rainfall_Daily")), "rainfall")
  expect_equal(quantity(.make_mock_hydrodata("PotEvap_Daily")), "pe")
  for (x in list(c(1, 2, 3), list(a = 1), data.frame(), "reach.utils::FlodeFlow_Daily")) {
    expect_false(is_series(x))
  }
  # The name alone is not enough: this is what the old test for text let through.
  expect_false(is_series(structure(list(), class = "HydroData")))
})

test_that(".assert_same_timestep catches daily/15min mismatch", {
  f_daily <- .make_mock_hydrodata("Flow_Daily")
  r_15min <- .make_mock_hydrodata("Rainfall_15min")
  expect_error(reach.hydro:::.assert_same_timestep(f_daily, r_15min),
               "timestep mismatch")
})

test_that(".assert_same_timestep passes for matching timesteps", {
  f_daily <- .make_mock_hydrodata("Flow_Daily")
  r_daily <- .make_mock_hydrodata("Rainfall_Daily")
  expect_no_error(reach.hydro:::.assert_same_timestep(f_daily, r_daily))
})

# =============================================================================
# feh_single_site() / feh_pooled() / feh_pot() — error on wrong class
# =============================================================================

test_that(".assert_flow stops with informative message for wrong class", {
  rainfall <- .make_mock_hydrodata("Rainfall_Daily")
  expect_error(reach.hydro:::.assert_flow(rainfall, "x"),
               "expected a flow series; got rainfall")
})

test_that(".assert_rainfall stops with informative message for wrong class", {
  flow <- .make_mock_hydrodata("Flow_Daily")
  expect_error(reach.hydro:::.assert_rainfall(flow, "x"),
               "expected a rainfall series; got flow")
})

# =============================================================================
# Values out
# =============================================================================


test_that("hydrodata_values extracts values and applies quality filter", {
  mock <- .make_mock_hydrodata("Flow_Daily", n = 50L)
  vals <- hydrodata_values(mock)
  n_bad <- sum(mock@readings$quality %in% c("Missing", "Suspect"))
  expect_equal(sum(is.na(vals)), n_bad)
  expect_equal(length(vals), 50L)
})

test_that("hydrodata_values with na_quality = character(0) keeps all values", {
  mock <- .make_mock_hydrodata("Flow_Daily", n = 50L)
  vals <- hydrodata_values(mock, na_quality = character(0))
  expect_equal(sum(is.na(vals)), 0L)
})

test_that("as_rain_input errors on non-Rainfall object", {
  flow <- .make_mock_hydrodata("Flow_Daily")
  expect_error(as_rain_input(flow), "expected a rainfall series; got flow")
})

test_that("as_pdm_input aligns series and returns correct structure", {
  rain <- .make_mock_hydrodata("Rainfall_Daily", n = 100L)
  pet  <- .make_mock_hydrodata("Flow_Daily",     n = 100L)  # PET as flow proxy
  inp  <- as_pdm_input(rain, pet, na_quality = character(0))
  expect_named(inp, c("rain", "pet", "dates", "datetimes", "n", "timestep_min", "forcing"))
  expect_equal(inp$n, 100L)
  expect_equal(length(inp$rain), length(inp$pet))
})

test_that("as_pdm_input gives the timestep in minutes and a forcing table", {
  rain <- .make_mock_hydrodata("Rainfall_Daily", n = 50L)
  pet  <- .make_mock_hydrodata("Flow_Daily",     n = 50L)
  inp  <- as_pdm_input(rain, pet, na_quality = character(0))
  expect_identical(inp$timestep_min, 1440L)
  expect_s3_class(inp$forcing, "data.frame")
  expect_named(inp$forcing, c("rain", "pet", "time"))
  expect_equal(inp$forcing$rain, inp$rain)
  expect_equal(inp$forcing$pet, inp$pet)
  expect_equal(inp$forcing$time, inp$datetimes)
})

test_that("as_pdm_input stops, naming the gaps, when NA is left in the forcing", {
  set.seed(3)
  vals <- rep(3, 100L)
  vals[c(3:5, 20L)] <- NA_real_
  rain <- .make_mock_hydrodata("Rainfall_Daily", values = vals, quality = "Good")
  pet  <- .make_mock_hydrodata("Flow_Daily",     n = 100L, quality = "Good")
  expect_error(as_pdm_input(rain, pet, na_quality = character(0)),
               "gaps in its forcing")
  expect_error(as_pdm_input(rain, pet, na_quality = character(0)),
               "rainfall has 4 NA and PET has 0 NA")
  expect_error(as_pdm_input(rain, pet, na_quality = character(0)),
               "Longest gap: .*\\(3 steps\\)")
})

test_that("as_pdm_input stops when the quality flags leave gaps", {
  flags <- c(rep("Good", 9L), "Suspect")
  rain  <- .make_mock_hydrodata("Rainfall_Daily", n = 100L, quality = flags)
  pet   <- .make_mock_hydrodata("Flow_Daily",     n = 100L, quality = "Good")
  expect_error(as_pdm_input(rain, pet), "gaps in its forcing")
})

test_that("as_pdm_input output runs through sim_pdm", {
  set.seed(5)
  rain <- .make_mock_hydrodata("Rainfall_Daily", n = 200L, quality = "Good")
  pet  <- .make_mock_hydrodata("Flow_Daily",     n = 200L, quality = "Good")
  inp  <- as_pdm_input(rain, pet, na_quality = character(0))
  res  <- sim_pdm(inp$rain, inp$pet, pdm_presets("standard"), inp$timestep_min,
                  datetime = inp$datetimes)
  expect_equal(nrow(res), 200L)
  expect_true(all(is.finite(res$qsim_cms)))
})

test_that(".stop_on_forcing_gaps passes complete forcing and names the gaps otherwise", {
  merged <- data.frame(
    dateTime = as.POSIXct("2020-01-01", tz = "UTC") + 86400 * (0:9),
    rain     = c(1, 2, NA, NA, NA, 3, 4, NA, 5, 6),
    pet      = rep(2, 10)
  )
  expect_error(reach.hydro:::.stop_on_forcing_gaps(merged), "gaps in its forcing")
  expect_error(reach.hydro:::.stop_on_forcing_gaps(merged), "rainfall has 4 NA and PET has 0 NA")
  expect_error(reach.hydro:::.stop_on_forcing_gaps(merged), "in 2 gap\\(s\\)")
  expect_error(reach.hydro:::.stop_on_forcing_gaps(merged),
               "First gap: 2020-01-03 00:00 to 2020-01-05 00:00 \\(3 steps\\)")
  merged$rain[is.na(merged$rain)] <- 0
  expect_true(reach.hydro:::.stop_on_forcing_gaps(merged))
})

test_that("as_pdm_input errors on timestep mismatch", {
  rain <- .make_mock_hydrodata("Rainfall_Daily")
  pet  <- .make_mock_hydrodata("Flow_15min")
  expect_error(as_pdm_input(rain, pet), "timestep mismatch")
})

test_that("as_amax errors on non-Flow object", {
  rain <- .make_mock_hydrodata("Rainfall_Daily")
  expect_error(as_amax(rain), "expected a flow series; got rainfall")
})

test_that("as_amax returns numeric vector with water_years attribute", {
  flow <- .make_mock_hydrodata("Flow_Daily", n = 365 * 5L,
                               start = "2015-10-01", quality = "Good")
  am   <- as_amax(flow, min_years = 3L)
  expect_true(is.numeric(am))
  expect_true(!is.null(attr(am, "water_years")))
  expect_equal(length(am), length(attr(am, "water_years")))
})

test_that("as_pot returns data.table with n_years attribute", {
  # Values high enough to get some exceedances
  flow <- .make_mock_hydrodata("Flow_Daily", start = "2018-10-01",
                               values = pmax(0, rnorm(365 * 3L, 5, 2)) * 5 + 3)
  pot <- as_pot(flow, threshold = 5)
  expect_true(data.table::is.data.table(pot))
  expect_gt(attr(pot, "n_years"), 0)
})

test_that("as_obs_flow aligns flow to supplied datetimes", {
  flow  <- .make_mock_hydrodata("Flow_Daily", n = 100L)
  dts   <- flow@readings$dateTime[1:80]  # subset of datetimes
  obs   <- as_obs_flow(flow, datetimes = dts, na_quality = character(0))
  expect_equal(length(obs), 80L)
})

test_that("hydrodata_provenance returns named list with expected fields", {
  flow <- .make_mock_hydrodata("Flow_Daily")
  prov <- hydrodata_provenance(flow)
  expect_named(prov, c("class", "parameter", "period_name", "from_date",
                        "to_date", "n_rows", "n_measures", "downloaded_at"))
  expect_match(prov$class, "Flow_Daily")
})

test_that("feh_single_site() accepts a Flow HydroData object", {
  flow <- .make_mock_hydrodata("Flow_Daily", start = "2005-10-01",
                               values = pmax(5, abs(rnorm(365 * 15, 80, 30))),
                               quality = "Good")
  fit <- feh_single_site(flow, n_boot = 0L)
  expect_s3_class(fit, "FehStatFit")
})

# =============================================================================
# PET series and steps
# =============================================================================

test_that(".timestep_min gives minutes for each class", {
  expect_identical(reach.hydro:::.timestep_min(.make_mock_hydrodata("Flow_Daily")), 1440L)
  expect_identical(reach.hydro:::.timestep_min(.make_mock_hydrodata("Rainfall_15min")), 15L)
  expect_identical(reach.hydro:::.timestep_min(.make_mock_hydrodata("PotEvap_Hourly")), 60L)
  expect_true(is.na(reach.hydro:::.timestep_min(c(1, 2, 3))))
})

test_that(".assert_same_timestep refuses hourly against 15-minute", {
  hourly <- .make_mock_hydrodata("PotEvap_Hourly")
  r15    <- .make_mock_hydrodata("Rainfall_15min")
  expect_error(reach.hydro:::.assert_same_timestep(hourly, r15), "timestep mismatch")
})

test_that("as_pdm_input takes a potential evaporation object as pet", {
  rain <- .make_mock_hydrodata("Rainfall_Daily", n = 60L, quality = "Good")
  pet  <- .make_mock_hydrodata("PotEvap_Daily",  n = 60L, quality = "Good")
  inp  <- as_pdm_input(rain, pet)
  expect_equal(inp$n, 60L)
  expect_identical(inp$timestep_min, 1440L)
})

test_that("daily series are matched on the date, not the hour", {
  rain <- .make_mock_hydrodata("Rainfall_Daily", n = 40L, start = "2020-01-01 00:00:00",
                               quality = "Good")
  pet  <- .make_mock_hydrodata("PotEvap_Daily",  n = 40L, start = "2020-01-01 09:00:00",
                               quality = "Good")
  inp  <- as_pdm_input(rain, pet)
  expect_equal(inp$n, 40L)
})

test_that("as_pdm_input stops when an object holds several readings per step", {
  rain <- .make_mock_hydrodata("Rainfall_Daily", n = 20L, quality = "Good")
  pet  <- .make_mock_hydrodata("PotEvap_Daily",  n = 20L, quality = "Good")
  twice <- reach.utils::FlodeRainfall_Daily(
    readings = rbind(rain@readings, rain@readings))
  expect_error(as_pdm_input(twice, pet), "more than one reading")
})

test_that("hydrodata_provenance copes with a potential evaporation object", {
  pet  <- .make_mock_hydrodata("PotEvap_Daily", n = 10L, quality = "Good")
  prov <- hydrodata_provenance(pet)
  expect_named(prov, c("class", "parameter", "period_name", "from_date",
                       "to_date", "n_rows", "n_measures", "downloaded_at"))
  expect_equal(prov$n_rows, 10L)
  expect_true(is.na(prov$parameter))
})

test_that("15-minute inputs give a timestep of 15 and a 15-minute flow object", {
  set.seed(6)
  rain <- .make_mock_hydrodata("Rainfall_15min", n = 96L, quality = "Good")
  pet  <- .make_mock_hydrodata("PotEvap_15min",  n = 96L, quality = "Good")
  inp  <- as_pdm_input(rain, pet)
  expect_identical(inp$timestep_min, 15L)
  sim  <- sim_pdm(inp$rain, inp$pet, pdm_presets("standard"), inp$timestep_min,
                  datetime = inp$datetimes)
  out  <- pdm_to_hydrodata(sim)
  expect_true("reach.utils::FlodeFlow_15min" %in% class(out))
})

# =============================================================================
# sim_pdm() with series
# =============================================================================

test_that("sim_pdm takes series and matches the vector call", {
  set.seed(7)
  rain <- .make_mock_hydrodata("Rainfall_Daily", n = 120L, quality = "Good")
  pet  <- .make_mock_hydrodata("PotEvap_Daily",  n = 120L, quality = "Good")
  direct <- sim_pdm(rain, pet, pdm_presets("standard"))
  inp    <- as_pdm_input(rain, pet)
  by_vec <- sim_pdm(inp$rain, inp$pet, pdm_presets("standard"), 1440L,
                    datetime = inp$datetimes)
  expect_equal(direct$qsim_cms, by_vec$qsim_cms)
  expect_equal(direct$datetime, by_vec$datetime)
})

test_that("sim_pdm refuses one series and one plain vector", {
  rain <- .make_mock_hydrodata("Rainfall_Daily", n = 20L, quality = "Good")
  expect_error(sim_pdm(rain, rep(2, 20L), pdm_presets("standard"), 1440L),
               "must both be series")
})

test_that("sim_pdm refuses a timestep_min that disagrees with the series", {
  rain <- .make_mock_hydrodata("Rainfall_Daily", n = 20L, quality = "Good")
  pet  <- .make_mock_hydrodata("PotEvap_Daily",  n = 20L, quality = "Good")
  expect_error(sim_pdm(rain, pet, pdm_presets("standard"), timestep_min = 60L),
               "does not match the series")
})

test_that("sim_pdm still reports a missing timestep_min for plain vectors", {
  expect_error(sim_pdm(c(0, 1, 2), rep(0.05, 3), pdm_presets("standard")),
               "timestep_min must be a positive integer")
})

# =============================================================================
# pdm_to_hydrodata()
# =============================================================================

test_that("pdm_to_hydrodata returns a daily flow object with the simulated values", {
  set.seed(8)
  rain <- .make_mock_hydrodata("Rainfall_Daily", n = 90L, quality = "Good")
  pet  <- .make_mock_hydrodata("PotEvap_Daily",  n = 90L, quality = "Good")
  sim  <- sim_pdm(rain, pet, pdm_presets("standard"))
  out  <- pdm_to_hydrodata(sim)
  expect_true("reach.utils::FlodeFlow_Daily" %in% class(out))
  dt <- out@readings
  expect_equal(dt$value, sim$qsim_cms)
  expect_equal(dt$dateTime, sim$datetime)
  expect_false("quality" %in% names(dt))
  expect_equal(nrow(dt), 90L)
  end <- pdm_to_hydrodata(sim, flow = "qsim_end_cms", measure_notation = "run_1")
  expect_equal(end@readings$value, sim$qsim_end_cms)
  expect_equal(unique(end@readings$measure_notation), "run_1")
})

test_that("pdm_to_hydrodata output goes through the HydroData flow functions", {
  set.seed(9)
  rain <- .make_mock_hydrodata("Rainfall_Daily", n = 400L, quality = "Good")
  pet  <- .make_mock_hydrodata("PotEvap_Daily",  n = 400L, quality = "Good")
  sim  <- sim_pdm(rain, pet, pdm_presets("standard"))
  stats <- monthly_flow_stats(pdm_to_hydrodata(sim))
  expect_true(data.table::is.data.table(stats))
  expect_equal(nrow(stats), 12L)
})

test_that("pdm_to_hydrodata stops when the simulation has no timestamps", {
  sim <- sim_pdm(c(0, 5, 2, 0), rep(0.05, 4), pdm_presets("standard"), 1440L)
  expect_error(pdm_to_hydrodata(sim), "no timestamps")
})

test_that("pdm_to_hydrodata gives a flow series at any step", {
  dts <- seq(as.POSIXct("2020-01-01", tz = "UTC"), by = "hour", length.out = 6L)
  sim <- sim_pdm(c(0, 5, 2, 0, 1, 0), rep(0.05, 6), pdm_presets("standard"), 60L,
                 datetime = dts)
  out <- pdm_to_hydrodata(sim)
  expect_true(S7::S7_inherits(out, reach.utils::FlodeSeries))
  expect_equal(c(out@parameter, out@period_name), c("flow", "hourly"))
  expect_equal(hydrodata_values(out), sim$qsim_cms, ignore_attr = TRUE)
})

# =============================================================================
# Series read from a file
# =============================================================================

series_file <- function(values, step = 3600) {
  f <- tempfile(fileext = ".csv")
  time <- as.POSIXct("2020-01-01", tz = "UTC") + step * (seq_along(values) - 1)
  data.table::fwrite(data.frame(time = format(time, "%Y-%m-%d %H:%M"), value = values), f)
  f
}

test_that("series read from files run the model as those of reach.io do", {
  rain <- reach.utils::read_hydro_series(series_file(c(0, 5, 2, 0, 1, 0)), parameter = "rainfall")
  pet <- reach.utils::read_hydro_series(series_file(rep(0.05, 6)), parameter = "pe")
  sim <- sim_pdm(rain, pet, pdm_presets("standard"))
  by_vector <- sim_pdm(c(0, 5, 2, 0, 1, 0), rep(0.05, 6), pdm_presets("standard"), 60L)
  expect_equal(sim$qsim_cms, by_vector$qsim_cms)
})

test_that("a series that does not say what it holds is refused, with what to do", {
  x <- reach.utils::read_hydro_series(series_file(1:6))
  expect_error(as_rain_input(x), "parameter = \"rainfall\"")
  expect_error(as_obs_flow(x, hydrodata_datetimes(x)), "parameter = \"flow\"")
})

# =============================================================================
# Faults fixed when the classes moved
# =============================================================================

test_that("as_obs_flow leaves the series it is given alone", {
  flow <- .make_mock_hydrodata("Flow_Daily", values = c(1, 2, 3),
                               quality = c("Good", "Suspect", "Good"))
  obs <- as_obs_flow(flow, hydrodata_datetimes(flow))
  expect_equal(obs, c(1, NA, 3))
  expect_equal(flow@readings$value, c(1, 2, 3))
})

test_that("as_amax says how short the record is", {
  flow <- .make_mock_hydrodata("Flow_Daily", n = 365L * 2L, start = "2015-10-01", quality = "Good")
  expect_error(as_amax(flow, min_years = 5L), "min_years = 5")
})
