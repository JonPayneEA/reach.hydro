# ============================================================ #
# Tool:         test_rain_rating
# Description:  The rating steps where the balance fails: why the record cannot be checked, the
#               stage downloaded, the gaugings and ratings read, and the candidate's band
# Flode Module: standalone; target reach.forcing
# Author:       reach.hydro contributors
# Created:      2026-11-30
# Tier:         1
# Inputs:       Hand-built station lists, readings and files in a temporary folder
# Outputs:      testthat expectations
# Dependencies: testthat
# ============================================================ #

# Guards: why the record cannot be checked, by the first thing missing
test_that("why the flow record is not checked", {
  expect_match(.rain_record_skip(NULL, 0.25, TRUE), "neither stage_file")
  expect_match(.rain_record_skip("stage.csv", 1, TRUE), "needs 15-minute data")
  expect_match(.rain_record_skip("stage.csv", 0.25, FALSE), "needs the reach.rate package")
  expect_null(.rain_record_skip("stage.csv", 0.25, TRUE))
})

# Guards: the station's qualified level, downloaded and written whole, Missing as gaps
test_that("the stage downloaded", {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  find <- function(id) {
    data.frame(parameter = c("level", "level", "flow"), period = "15min",
               measure_notation = c("st-level", "st-level-qualified", "st-flow"))
  }
  asked <- character(0)
  fetch <- function(measure, from, to) {
    asked <<- c(asked, measure)
    data.frame(dateTime = as.POSIXct("2020-01-01", tz = "UTC") + 900 * (0:2),
               value = c(0.5, 9, 0.6), quality = c("Good", "Missing", "Good"))
  }
  chunks <- function(from, to) data.frame(chunk_from = c(from, from), chunk_to = c(to, to))
  .rain_download_stage("4032", path, "2020-01-01", "2020-03-01", find, chunks, fetch)
  # The qualified measure first, asked once per window: twice.
  expect_identical(asked, c("st-level-qualified", "st-level-qualified"))
  written <- data.table::fread(path)
  expect_identical(nrow(written), 6L)
  expect_equal(written$value[1:3], c(0.5, NA, 0.6))
  expect_error(.rain_download_stage("1", path, "2020-01-01", "2020-03-01",
                                    function(id) find(id)[3, ], chunks, fetch),
               "No 15-minute level")
})

# Guards: a file read, a data frame read, one already read taken as it is
test_that("the gaugings and ratings read or taken", {
  read <- function(x) if (is.character(x)) paste("read", basename(x)) else "read frame"
  expect_identical(.rain_read_or_take("g.csv", read, "stage_m", "data"), "read g.csv")
  expect_identical(.rain_read_or_take(data.frame(a = 1), read, "stage_m", "data"),
                   "read frame")
  done <- data.frame(stage_m = 1)
  expect_identical(.rain_read_or_take(done, read, "stage_m", "data"), done)
  g <- data.frame(station_id = c("a", "a", "b"), stage_m = c(1, NA, 2),
                  discharge_cms = c(3, 4, 5))
  # Station a's gaugings with both a stage and a flow: the first only.
  expect_identical(nrow(.rain_gaugings(g, "a")), 1L)
  expect_error(.rain_gaugings(g, "c"), "No gaugings")
  limbs <- data.frame(rating_key = c("r1", "r1", "r2"),
                      start_date = as.Date(c("2001-01-01", "2010-01-01", "2005-01-01")))
  # r1's latest limb starts in 2010, after r2's: r1 is in force, if it could be built.
  expect_identical(.rain_in_force(limbs, list(r1 = 1, r2 = 2)), "r1")
  expect_identical(.rain_in_force(limbs, list(r2 = 2)), "r2")
})

# Guards: the candidate's band at the record's stages, the bootstrap's or a failure noted
test_that("the candidate rating's band", {
  gaugings <- data.frame(stage_m = c(0.2, 0.8))
  stage <- c(0.5, 0.5, 0.6, NA)
  rr <- list(rating_bootstrap = function(candidate) data.frame(draw = 1),
             apply_rating_interval = function(stage, boot) {
               data.frame(discharge_lower = stage$stage, discharge_median = 2 * stage$stage,
                          discharge_upper = 3 * stage$stage)
             })
  # The record's stages, 0.5 twice and 0.6 once; the bootstrap's interval at each.
  b <- .rain_candidate_band("candidate", stage, gaugings, has_e2 = FALSE, candidate_boot = 50,
                            rr = rr)
  expect_equal(b$hs, c(0.5, 0.6))
  expect_equal(b$n_at, c(2, 1))
  expect_equal(b$gauged, c(0.2, 0.8))
  expect_equal(b$lims$median, c(1, 1.2))
  expect_identical(b$band_source, "sampling (bootstrap)")
  expect_match(b$notes, "no rating_uncertainty")
  # Without a stage record, the gauged range by the centimetre: 0.20 to 0.80, 61 stages.
  expect_identical(length(.rain_candidate_band("c", NULL, gaugings, FALSE, 50, rr = rr)$hs), 61L)
  # rating_uncertainty() failing: no band, and why.
  rr$rating_uncertainty <- function(...) stop("too few gaugings")
  f <- .rain_candidate_band("c", stage, gaugings, has_e2 = TRUE, candidate_boot = 50, rr = rr)
  expect_null(f$lims)
  expect_identical(f$notes, "The candidate's band could not be made: too few gaugings")
})
