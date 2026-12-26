# Tests for check_inputs(), and the preparation notes reaching the log through register_data().
# The functions that prepare the series are in reach.utils, with their tests.

# Guards: the input check flags implausible totals, gaps, negative rain and runoff ratios
test_that("check_inputs reports totals, ratios and flags", {
  n <- 24 * 365
  forcing <- data.frame(time = seq(as.POSIXct("2021-01-01", tz = "UTC"), by = 3600,
                                   length.out = n),
                        rain = rep(c(0, 0, 0, 0.45), n / 4), pet = 0.06)
  ok <- check_inputs(forcing, observed = rep(0.3, n), area_km2 = 20)
  expect_s3_class(ok, "pdm_input_check")
  expect_equal(ok$table$annual[1], 0.1125 * 8766, tolerance = 1e-9)
  expect_equal(ok$runoff_ratio, 0.3 * 3.6 * 8766 / 20 / (0.1125 * 8766), tolerance = 1e-9)
  expect_length(ok$flags, 0)
  expect_output(print(ok), "Nothing implausible")
  bad <- forcing
  bad$rain <- bad$rain * 8
  bad$rain[5] <- NA
  bad$rain[9] <- -1
  flagged <- check_inputs(bad, observed = rep(30, n), area_km2 = 20)
  expect_true(any(grepl("rain totals", flagged$flags)))
  expect_true(any(grepl("gaps", flagged$flags)))
  expect_true(any(grepl("negative", flagged$flags)))
  expect_true(any(grepl("runoff is", flagged$flags)))
  expect_output(print(flagged), "CHECK:")
  expect_error(check_inputs(forcing[c("rain", "pet")]), "Give dt")
})

# Guards: the notes on prepared series are written into the registration entry and reported,
# and unprepared data register exactly as before
test_that("register_data records preparation notes in the log", {
  folder <- tempfile("prep-")
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  as_person("Ann Custodian", "custodian", "ann")
  n <- 24 * 60
  time <- seq(as.POSIXct("2021-01-01", tz = "UTC"), by = 3600, length.out = n)
  rain <- rep(c(0, 0, 0, 0.5), n / 4)
  rain[10:12] <- NA
  pet <- rep(0.05, n)
  pet[5] <- -0.01
  forcing <- data.frame(time = time, rain = fill_gaps(rain, "zero", label = "rain"),
                        pet = zero_negatives(pet, "pet"))
  flow <- convert_units(rep(300, n), "ls", 1, "flow")
  start_calibration_project(folder, "Prep Brook", "1", "Testing", 20, "Owner", "Steward")
  reg <- register_data(folder, forcing, flow, calibration = c(200, 1000), wettest_years = 0)
  prep <- do.call(rbind, lapply(read_entry(folder, reg$id)$preparation, as.data.frame))
  expect_equal(prep$series, c("rain", "pet", "flow"))
  expect_equal(prep$step, c("gaps", "negatives", "units"))
  plain <- tempfile("plain-")
  on.exit(unlink(plain, recursive = TRUE), add = TRUE)
  start_calibration_project(plain, "Plain Brook", "2", "Testing", 20, "Owner", "Steward")
  reg2 <- register_data(plain, data.frame(rain = rep(0.1, 100), pet = 0.05), rep(0.2, 100),
                        calibration = c(10, 90), wettest_years = 0)
  expect_null(read_entry(plain, reg2$id)$preparation)
})
