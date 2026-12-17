# The two views the checks report adds: the Budyko plot with each water year named, and each
# flood's runoff ratio through the record.

check_series <- function(drift = 1) {
  rain <- synthetic_rain("2015-10-01", years = 10, dt = 1, seed = 4)
  forcing <- data.frame(time = rain$time, rain = rain$rain, pet = rain$pet)
  config <- modifyList(pdm_presets("standard"), list(area_km2 = 20))
  flow <- run_pdm(pdm_from_config(config), forcing)$output$q_m3s
  flow <- flow * seq(1, drift, length.out = length(flow))
  list(rain = rain, flow = flow, forcing = forcing)
}

test_that("the Budyko view names the years above the energy limit and writes a plot", {
  years <- data.frame(period = c("2016", "2017", "2018"), flags = c("", "", "incomplete"),
                      aridity = c(0.5, 0.6, 0.7), runoff_ratio = c(0.7, 0.3, 0.5))
  path <- tempfile(fileext = ".png")
  over <- reach.hydro:::.calib_budyko_years(path, years)
  expect_true(file.exists(path))
  # 2016 loses 0.30 of its rain against an aridity of 0.5: inside. 2017 loses 0.70 against 0.6.
  expect_identical(over, "2017")
  expect_length(reach.hydro:::.calib_budyko_years(tempfile(fileext = ".png"),
                                                   years[1, ]), 0)
})

test_that("the flood ratio view finds a drift and leaves a steady record alone", {
  steady <- check_series()
  drifting <- check_series(1.5)
  one <- function(d) {
    ev <- find_events(d$rain$rain, d$flow, d$rain$time, dt = 1, area_km2 = 20)
    path <- tempfile(fileext = ".png")
    list(trend = reach.hydro:::.calib_ratio_by_date(path, ev), path = path)
  }
  a <- one(steady)
  b <- one(drifting)
  expect_true(file.exists(a$path))
  expect_length(a$trend, 4)
  expect_gt(a$trend[["p"]], 0.3)
  expect_lt(b$trend[["p"]], 0.15)
  expect_gt(b$trend[["per_decade_pct"]], 30)
})

test_that("too few years give no trend, not an error", {
  rain <- synthetic_rain("2019-10-01", years = 2, dt = 1, seed = 4)
  config <- modifyList(pdm_presets("standard"), list(area_km2 = 20))
  flow <- run_pdm(pdm_from_config(config),
                  data.frame(time = rain$time, rain = rain$rain, pet = rain$pet))$output$q_m3s
  ev <- find_events(rain$rain, flow, rain$time, dt = 1, area_km2 = 20)
  expect_true(is.na(reach.hydro:::.calib_ratio_by_date(tempfile(fileext = ".png"), ev)))
})
