# The FSR rainfall-runoff method and design rainfall, held to the worked examples of FEH Volume 4
# (Houghton-Carr, 1999). Guards: the first version, whose equations were not the published ones and
# whose run lost all but the last step of the flood.

almond <- function(...) {
  fsr_params(area = 386.19, spr = 51.8, saar = 892, urbext = 0.034, tp0 = 6.47, cwi = 121.8,
             baseflow = 7.26, ...)
}

test_that("time to peak from descriptors gives examples 2.3a and 2.4a", {
  tp <- function(dpsbar, dplbar, urbext) {
    fsr_params(area = 50, spr = 40, saar = 1500, dpsbar = dpsbar, propwet = 0.54,
               dplbar = dplbar, urbext = urbext)$tp0
  }
  expect_equal(round(tp(101.40, 8.50, 0.026), 2), 3.80)  # Rhymney at Gilfach Bargoed
  expect_equal(round(tp(112.14, 5.88, 0.004), 2), 3.41)  # West Lyn at Lynmouth
  expect_equal(round(tp(216.60, 6.31, 0), 2), 2.88)      # Horner Water at West Luccombe
})

test_that("baseflow and design wetness give examples 2.3c, 2.4c and 3.1d", {
  p <- function(area, saar, ...) fsr_params(area = area, spr = 40, saar = saar, tp0 = 4, ...)
  expect_equal(p(58.31, 1507, cwi = 124.5)$baseflow, 2.63, tolerance = 0.003)
  # The handbook prints 1.11, worked from an unrounded CWI:
  # (33 x -0.4 + 3 x 1543 + 5.5) x 24.08e-5 = 1.113.
  expect_equal(p(24.08, 1543, cwi = 124.6)$baseflow, 1.113, tolerance = 0.001)
  expect_equal(p(58.31, 1507)$cwi, 124.5, tolerance = 0.1 / 124.5)
  expect_equal(p(24.08, 1543)$cwi, 124.6, tolerance = 0.1 / 124.6)
  expect_equal(p(386.19, 892)$cwi, 121.8, tolerance = 0.5 / 121.8)
  # A dry catchment: 33 x (75.3 - 125) + 1500 + 5.5 is below 0. CWI at 500 mm lies between 45 and
  # 85.4, so the sum is negative and the baseflow is 0.
  expect_equal(p(100, 500)$baseflow, 0)
  expect_error(p(100, 350), "Give cwi yourself")
  expect_error(fsr_params(100, 40, 900), "or the time to peak as tp0")
})

test_that("storm duration and return period give examples 3.1a and 3.1b", {
  expect_equal(fsr_storm_duration(almond(), dt_min = 60), 13)
  # The handbook's rounding: 12.3 hours is 13 hours at 1-hour steps and 14 hours at 2-hour steps.
  p <- function(dt) fsr_params(100, 40, saar = 0, tp0 = 12.3 - dt / 2, cwi = 125)
  expect_equal(fsr_storm_duration(p(1), dt_min = 60), 13)
  expect_equal(fsr_storm_duration(p(2), dt_min = 120), 14)
  expect_equal(fsr_storm_return_period(c(2.33, 10, 30, 50, 100, 1000)),
               c(2, 17, 50, 81, 140, 1000))
  expect_equal(fsr_storm_return_period(50, urbext = 0.2), 50)
  expect_error(fsr_storm_return_period(2000), "2.33 to 1000")
})

test_that("areal reduction gives example 3.1b, and joins up between its areas", {
  expect_equal(round(feh_arf(386.19, 13), 3), 0.896)
  # Table 5.1 of FD1913/TR by hand, 6 hours. 10 km2: a = 0.40 - 0.0208 ln(4.6 - 2.3026) = 0.38270,
  # b = 0.0394 x 10^0.354 = 0.089020, 1 - 0.089020 x 6^-0.38270 = 0.95516. 1000 km2:
  # a = 0.40 - 0.0208 ln(6.9078 - 4.6) = 0.38260, b = 0.1050 x 1000^0.180 = 0.36406, 0.81658.
  expect_equal(feh_arf(10, 6), 0.95516, tolerance = 1e-4)
  expect_equal(feh_arf(1000, 6), 0.81658, tolerance = 1e-4)
  for (a in c(20, 100, 500, 1000)) {
    expect_equal(feh_arf(a * 0.999, 6), feh_arf(a, 6), tolerance = 0.005)
  }
  expect_equal(feh_arf(0, 6), 1)
  expect_warning(feh_arf(2000, 6), "up to 1000 km2")
})

test_that("the DDF model follows its three straight lines", {
  # With y for 100 years = -ln(-ln 0.99) = 4.60015: the 1-hour depth is exp(e y + f), and each line
  # multiplies it by the ratio of durations to the power c y + d.
  ddf <- c(f = 2.5, e = 0.25, c = -0.02, d1 = 0.40, d2 = 0.30, d3 = 0.20)
  y <- 4.600149
  r1 <- exp(0.25 * y + 2.5)
  r12 <- r1 * 12^(0.40 - 0.02 * y)
  r48 <- r12 * 4^(0.30 - 0.02 * y)
  r96 <- r48 * 2^(0.20 - 0.02 * y)
  expect_equal(feh_ddf(c(1, 12, 48, 96), 100, ddf)$rainfall_mm, c(r1, r12, r48, r96),
               tolerance = 1e-6)
  expect_warning(feh_ddf(0.25, 100, ddf), "30 minutes")
  expect_error(feh_ddf(1, 100, ddf[-1]), "c, d1, d2, d3, e and f")
  expect_error(feh_ddf(1, 1, ddf), "above 1 year")
  m <- feh_m5_ratios(ddf)
  expect_equal(m[["r_value"]], m[["m5_60min"]] / m[["m5_2day"]])
  expect_equal(m[["m5_2day"]], feh_ddf(48, 5, ddf)$rainfall_mm)
})

test_that("the winter profile gives example 3.1c", {
  s <- feh_design_storm(100, duration_hr = 13, dt_min = 60)
  expect_equal(s$rainfall_mm, rev(s$rainfall_mm))
  expect_equal(sum(s$rainfall_mm), 100)
  inside <- vapply(0:6, function(k) sum(s$rainfall_mm[(7 - k):(7 + k)]), numeric(1))
  # The handbook reads these off a graph, so to a percentage point.
  expect_lt(max(abs(inside - c(20, 49.5, 69, 82, 90.5, 96.2, 100))), 1)
  summer <- feh_design_storm(100, 13, dt_min = 60, season = "summer")
  expect_gt(max(summer$rainfall_mm), max(s$rainfall_mm))
  expect_error(feh_design_storm(50, 4), "nearest to 4 hours is 4.25 hours|nearest to 4 hours is 3.75")
})

test_that("percentage runoff gives example 3.1e", {
  expect_equal(round(fsr_percentage_runoff(51.8, 121.8, 63.4, 0.034), 1), 55.4)
  # Below 40 mm only the wetness counts: 40 + 0.25 x (105 - 125) = 35.
  expect_equal(fsr_percentage_runoff(40, 105, 30), 35)
  expect_equal(fsr_percentage_runoff(2, 60, 10), 0)
})

test_that("the unit hydrograph gives example 2.1a", {
  u <- fsr_unit_hydrograph(tp0 = 6.47, area = 386.19, dt_hr = 1)
  # Up = 2.2 / 6.97 x 386.19 = 121.90 at 6.97 h, so 1 h gives 121.90 / 6.97 = 17.49.
  expect_equal(u$flow_m3s[1:3], c(0, 17.49, 34.98), tolerance = 1e-3)
  # TB = 2.52 x 6.97 = 17.564 h, so 17 h gives 0.564 x 121.90 / (17.564 - 6.97) = 6.49.
  expect_equal(u$flow_m3s[u$time_hr == 17], 6.49, tolerance = 1e-3)
  expect_equal(u$flow_m3s[u$time_hr == 18], 0)
})

test_that("the run gives the 50-year flood of example 3.1", {
  # The handbook's own net rain, mm, put through the unit hydrograph: 337.48 m3/s at 12 hours.
  net <- c(0.7, 1.0, 1.5, 2.3, 3.4, 5.2, 7.0, 5.2, 3.4, 2.3, 1.5, 1.0, 0.7)
  storm <- data.frame(time_min = 60 * (0:12), rainfall_mm = net)
  out <- fsr_run(storm, almond(), pr_override = 100)
  expect_equal(max(out$flow_m3s), 337.48, tolerance = 2e-4)
  expect_equal(out$flow_m3s[2:4], c(8.48, 11.46, 17.06), tolerance = 1e-3)

  # The whole chain from a 70.8 mm point rainfall, unrounded.
  p <- almond()
  hours <- fsr_storm_duration(p, dt_min = 60)
  out <- fsr_run(feh_design_storm(70.8 * feh_arf(386.19, hours), hours, dt_min = 60), p)
  expect_equal(max(out$flow_m3s), 337.48, tolerance = 0.01)
  expect_equal(round(attr(out, "PR"), 1), 55.4)
  # Nothing is lost: 1 mm over 1 km2 is 1000 m3. The triangle holds 2.2 x 2.52 / 2 = 2.772 m3/s
  # hours for 10 mm, 0.2% short of the exact 2.778.
  volume_mm <- sum(out$response_m3s) * 3600 / (386.19 * 1000)
  expect_equal(volume_mm, sum(out$net_rain_mm), tolerance = 0.005)
  expect_equal(out$flow_m3s[nrow(out)], 7.26)
})

test_that("a run refuses what it cannot use", {
  storm <- data.frame(time_min = c(0, 60, 180), rainfall_mm = 1)
  expect_error(fsr_run(storm, almond()), "even time steps")
  expect_error(fsr_run(storm, list()), "fsr_params")
  expect_warning(fsr_params(10, 40, 900, tp0 = 1, urbext = 0.6), "sewer design")
})
