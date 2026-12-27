# ============================================================ #
# Tool:         test_catchment
# Description:  One folder a catchment, one folder a module: where the rain module's files
#               go, the hand-off read under its new name and its old, catchment_status() and
#               index.md, and site.yml finding 1_rain beside it
# Flode Module: standalone; target reach.forcing
# Author:       reach.hydro contributors
# Created:      2026-12-05
# Tier:         1
# Inputs:       Temporary folders, made in each test
# Outputs:      testthat expectations
# Dependencies: testthat, yaml
# ============================================================ #

# A rain module's hand-off in a catchment folder: one series, hourly, its file in series/.
fake_rain_module <- function(catchment, headline = "thiessen recommended; 0 warnings") {
  module <- file.path(catchment, "1_rain")
  dir.create(file.path(module, "series"), recursive = TRUE, showWarnings = FALSE)
  writeLines(c("time,value", "2010-10-01 00:00:00,0"), file.path(module, "series", "thiessen.csv"))
  reach.forcing::write_calibration_inputs(file.path(module, "handoff.yml"), c(thiessen = "series/thiessen.csv"),
                           period = c("2010-10-01", "2012-10-01"), step_hours = 1,
                           module = module_record("1_rain", headline, "reach.hydro"))
  module
}

test_that("the hand-off is read as handoff.yml, or as calibration_inputs.yml in an old folder", {
  folder <- tempfile("catchment-")
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  module <- fake_rain_module(folder)
  ci <- reach.forcing::read_calibration_inputs(module)
  expect_identical(basename(ci$file), "handoff.yml")
  expect_identical(ci$module$name, "1_rain")
  expect_identical(ci$rain$thiessen, file.path(normalizePath(module), "series", "thiessen.csv"))
  # An old folder holds calibration_inputs.yml and catchment_rain/.
  old <- tempfile("rain_comparison-")
  on.exit(unlink(old, recursive = TRUE), add = TRUE)
  dir.create(file.path(old, "catchment_rain"), recursive = TRUE)
  file.create(file.path(old, "catchment_rain", "thiessen.csv"))
  reach.forcing::write_calibration_inputs(file.path(old, "calibration_inputs.yml"),
                           c(thiessen = "catchment_rain/thiessen.csv"),
                           period = c("2010-10-01", "2012-10-01"), step_hours = 1)
  ci_old <- reach.forcing::read_calibration_inputs(old)
  expect_identical(basename(ci_old$file), "calibration_inputs.yml")
  expect_null(ci_old$module)
  expect_error(reach.forcing::read_calibration_inputs(tempdir()), "No handoff.yml at")
})

test_that("a catchment's site.yml takes its rain from 1_rain beside it", {
  folder <- tempfile("catchment-")
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  file <- small_site_file(folder)
  # Before the comparison has run, there is no rain to take.
  expect_error(read_site_settings(file), "Give a rain file")
  module <- fake_rain_module(folder)
  s <- read_site_settings(file)
  expect_identical(names(s$rain), "thiessen")
  expect_identical(normalizePath(s$rain_comparison), normalizePath(module))
  # Rain given in site.yml wins: 1_rain is not read.
  reach.utils::set_yaml_setting(file, "rain", "rain.csv", group = "data")
  given <- read_site_settings(file)
  expect_null(given$calibration_inputs)
  expect_identical(basename(given$rain[[1]]), "rain.csv")
})
