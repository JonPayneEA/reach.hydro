# Water years start at 09:00 GMT on 1 October. Guards: annual figures split at midnight, times cut
# down to dates, and the hours before a record's first water year taken for a year.

hours <- function(from, n) seq(as.POSIXct(from, tz = "UTC"), by = 3600, length.out = n)

test_that("a peak before 09:00 on 1 October is the old year's maximum", {
  time <- hours("2021-10-01 09:00", 2 * 8760)
  flow <- rep(1, length(time))
  flow[time == as.POSIXct("2022-10-01 08:00", tz = "UTC")] <- 50
  flow[time == as.POSIXct("2022-10-01 09:00", tz = "UTC")] <- 20
  out <- annual_maxima(flow, time)
  expect_equal(out$water_year, c(2021L, 2022L))
  expect_equal(out$annual_max, c(50, 20))
  expect_equal(.annual_maxima(flow, 1, time, complete = 0.9), c(50, 20))
  # In calendar years both fall in 2022.
  expect_equal(annual_maxima(flow, time, water_year_start = 1)$annual_max, c(1, 50, 1))
})

test_that("a record from midnight on 1 October gains no extra year", {
  time <- hours("2021-10-01 00:00", 8760)
  flow <- c(99, rep(1, 8759))
  expect_equal(annual_maxima(flow, time)$water_year, 2021L)
  expect_equal(q_n_day(flow, n = 1, type = "max", dates = time)$water_year, 2021L)
  expect_equal(idf_empirical(flow, durations = 1, dates = time)$water_year, 2021L)
  expect_equal(wettest_years(time, flow, n = 1, min_left = 0)$water_year, "2021/22")
})

test_that("daily values go by their date, however they are given", {
  day <- seq(as.Date("2021-10-01"), by = "day", length.out = 730)
  flow <- replace(rep(1, 730), 366, 30)     # 1 October 2022
  for (dates in list(day, as.POSIXct(format(day), tz = "UTC"))) {
    expect_equal(annual_maxima(flow, dates)$annual_max, c(1, 30))
  }
})
