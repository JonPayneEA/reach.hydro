# =============================================================================
# reach.hydro — reach.io compatibility layer tests
# Description: Tests for the reach.io compat layer. Two categories:
#              1. Tests that run without reach.io (mock objects, error paths)
#              2. Tests skipped unless reach.io is installed
# Author:      Forecasting and Warning Team
# Created:     2026-02-23
# =============================================================================

library(testthat)
library(reach.hydro)

# The mock HydroData helpers and skip_if_not_installed() live in
# helper-hydrodata.R, which testthat loads before the tests run.

# Mock reach.io::as_data_table generic for tests
# (only registered if reach.io is NOT available, to avoid conflicts)
if (!requireNamespace("reach.io", quietly = TRUE)) {
  # Register a minimal as_data_table that works with our mocks
  reach.io_as_data_table_mock <- function(x) x$readings
}

# =============================================================================
# CLASS DETECTION
# =============================================================================

test_that(".is_hydrodata detects HydroData subclasses", {
  mock <- .make_mock_hydrodata("Flow_Daily")
  expect_true(reach.hydro:::.is_hydrodata(mock))
})

test_that(".is_hydrodata returns FALSE for plain objects", {
  expect_false(reach.hydro:::.is_hydrodata(c(1, 2, 3)))
  expect_false(reach.hydro:::.is_hydrodata(list(a = 1)))
  expect_false(reach.hydro:::.is_hydrodata(data.frame()))
})

test_that(".is_rainfall correctly identifies Rainfall subclasses", {
  r_daily <- .make_mock_hydrodata("Rainfall_Daily")
  r_15min <- .make_mock_hydrodata("Rainfall_15min")
  f_daily <- .make_mock_hydrodata("Flow_Daily")
  expect_true(reach.hydro:::.is_rainfall(r_daily))
  expect_true(reach.hydro:::.is_rainfall(r_15min))
  expect_false(reach.hydro:::.is_rainfall(f_daily))
})

test_that(".is_flow correctly identifies Flow subclasses", {
  f_daily <- .make_mock_hydrodata("Flow_Daily")
  f_15min <- .make_mock_hydrodata("Flow_15min")
  r_daily <- .make_mock_hydrodata("Rainfall_Daily")
  expect_true(reach.hydro:::.is_flow(f_daily))
  expect_true(reach.hydro:::.is_flow(f_15min))
  expect_false(reach.hydro:::.is_flow(r_daily))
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
               "Flow_Daily or Flow_15min")
})

test_that(".assert_rainfall stops with informative message for wrong class", {
  flow <- .make_mock_hydrodata("Flow_Daily")
  expect_error(reach.hydro:::.assert_rainfall(flow, "x"),
               "Rainfall_Daily or Rainfall_15min")
})

# =============================================================================
# Tests requiring reach.io
# =============================================================================


test_that("hydrodata_values extracts values and applies quality filter", {
  skip_if_not_installed()
  mock <- .make_mock_hydrodata("Flow_Daily", n = 50L)
  vals <- hydrodata_values(mock)
  n_bad <- sum(mock$readings$quality %in% c("Missing", "Suspect"))
  expect_equal(sum(is.na(vals)), n_bad)
  expect_equal(length(vals), 50L)
})

test_that("hydrodata_values with na_quality = character(0) keeps all values", {
  skip_if_not_installed()
  mock <- .make_mock_hydrodata("Flow_Daily", n = 50L)
  vals <- hydrodata_values(mock, na_quality = character(0))
  expect_equal(sum(is.na(vals)), 0L)
})

test_that("as_rain_input errors on non-Rainfall object", {
  skip_if_not_installed()
  flow <- .make_mock_hydrodata("Flow_Daily")
  expect_error(as_rain_input(flow), "Rainfall_Daily or Rainfall_15min")
})

test_that("as_pdm_input aligns series and returns correct structure", {
  skip_if_not_installed()
  rain <- .make_mock_hydrodata("Rainfall_Daily", n = 100L)
  pet  <- .make_mock_hydrodata("Flow_Daily",     n = 100L)  # PET as flow proxy
  inp  <- as_pdm_input(rain, pet, na_quality = character(0))
  expect_named(inp, c("rain", "pet", "dates", "datetimes", "n", "timestep_min", "forcing"))
  expect_equal(inp$n, 100L)
  expect_equal(length(inp$rain), length(inp$pet))
})

test_that("as_pdm_input gives the timestep in minutes and a forcing table", {
  skip_if_not_installed()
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
  skip_if_not_installed()
  set.seed(3)
  rain <- .make_mock_hydrodata("Rainfall_Daily", n = 100L)
  pet  <- .make_mock_hydrodata("Flow_Daily",     n = 100L)
  rain$readings[c(3:5, 20L), value := NA_real_]
  expect_error(as_pdm_input(rain, pet, na_quality = character(0)),
               "gaps in its forcing")
  expect_error(as_pdm_input(rain, pet, na_quality = character(0)),
               "rainfall has 4 NA and PET has 0 NA")
  expect_error(as_pdm_input(rain, pet, na_quality = character(0)),
               "Longest gap: .*\\(3 steps\\)")
})

test_that("as_pdm_input stops when the quality flags leave gaps", {
  skip_if_not_installed()
  set.seed(4)
  rain <- .make_mock_hydrodata("Rainfall_Daily", n = 100L)
  pet  <- .make_mock_hydrodata("Flow_Daily",     n = 100L)
  # The mock flags about 15 per cent of values as Suspect or Missing.
  expect_error(as_pdm_input(rain, pet), "gaps in its forcing")
})

test_that("as_pdm_input output runs through sim_pdm", {
  skip_if_not_installed()
  set.seed(5)
  rain <- .make_mock_hydrodata("Rainfall_Daily", n = 200L)
  pet  <- .make_mock_hydrodata("Flow_Daily",     n = 200L)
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
  skip_if_not_installed()
  rain <- .make_mock_hydrodata("Rainfall_Daily")
  pet  <- .make_mock_hydrodata("Flow_15min")
  expect_error(as_pdm_input(rain, pet), "timestep mismatch")
})

test_that("as_amax errors on non-Flow object", {
  skip_if_not_installed()
  rain <- .make_mock_hydrodata("Rainfall_Daily")
  expect_error(as_amax(rain), "Flow_Daily or Flow_15min")
})

test_that("as_amax returns numeric vector with water_years attribute", {
  skip_if_not_installed()
  flow <- .make_mock_hydrodata("Flow_Daily", n = 365 * 5L,
                               start = "2015-10-01")
  am   <- as_amax(flow, min_years = 3L)
  expect_true(is.numeric(am))
  expect_true(!is.null(attr(am, "water_years")))
  expect_equal(length(am), length(attr(am, "water_years")))
})

test_that("as_pot returns data.table with n_years attribute", {
  skip_if_not_installed()
  flow <- .make_mock_hydrodata("Flow_Daily", n = 365 * 3L,
                               start = "2018-10-01")
  # Set values high enough to get some exceedances
  flow$readings[, value := abs(value) * 5 + 3]
  pot <- as_pot(flow, threshold = 5)
  expect_true(data.table::is.data.table(pot))
  expect_gt(attr(pot, "n_years"), 0)
})

test_that("as_obs_flow aligns flow to supplied datetimes", {
  skip_if_not_installed()
  flow  <- .make_mock_hydrodata("Flow_Daily", n = 100L)
  dts   <- flow$readings$dateTime[1:80]  # subset of datetimes
  obs   <- as_obs_flow(flow, datetimes = dts, na_quality = character(0))
  expect_equal(length(obs), 80L)
})

test_that("hydrodata_provenance returns named list with expected fields", {
  skip_if_not_installed()
  flow <- .make_mock_hydrodata("Flow_Daily")
  prov <- hydrodata_provenance(flow)
  expect_named(prov, c("class", "parameter", "period_name", "from_date",
                        "to_date", "n_rows", "n_measures", "downloaded_at"))
  expect_equal(prov$class, "Flow_Daily")
})

test_that("feh_single_site() accepts a Flow HydroData object", {
  skip_if_not_installed()
  flow <- .make_mock_hydrodata("Flow_Daily", n = 365 * 15L,
                               start = "2005-10-01")
  flow$readings[, value := pmax(5, abs(rnorm(365 * 15, 80, 30)))]
  fit <- feh_single_site(flow, n_boot = 0L)
  expect_s3_class(fit, "FehStatFit")
})
