# Flow and rainfall statistics held to hand calculations. Guards: faults found in the review of
# version 0.89.0, each of which these fail on.

day <- function(n) seq(as.Date("2021-10-01"), by = "day", length.out = n)
quarter <- function(n) as.POSIXct("2021-10-01 09:00", tz = "UTC") + 900 * (seq_len(n) - 1)

test_that("Q95 is the low flow and Q5 the high one, as in flow_markers()", {
  s <- flow_stats(1:101)
  expect_equal(c(s$Q95, s$Q90, s$Q50, s$Q10, s$Q5), c(6, 11, 51, 91, 96))
  m <- monthly_flow_stats(1:31, day(31))
  expect_equal(c(m$Q90, m$Q10), c(4, 28))
})

test_that("Boughton's filter shares out a steady flow as published", {
  # qb[i] = k / (1 + C) qb[i-1] + C / (1 + C) Q[i], from qb[1] = Q[1] = 10. With k = 0.9, C = 0.1:
  # 0.81818 x 10 + 0.090909 x 10 = 9.0909, then 0.81818 x 9.0909 + 0.90909 = 8.3471.
  b <- baseflow_separate(c(10, 10, 10), "boughton_eckhardt", k = 0.9, C = 0.1, passes = 1L)
  expect_equal(b$baseflow, c(10, 9.0909, 8.3471), tolerance = 1e-4)
})

test_that("q_n_day() averages over the n steps", {
  # The 3-step means of 5, 1, 6, 2, 4 are 4, 3 and 4.
  q <- c(5, 1, 6, 2, 4)
  expect_equal(q_n_day(q, 3), 3)
  expect_equal(q_n_day(q, 3, "max"), 4)
  # A run with a gap is left out: only 6, 2, 4 is whole.
  expect_equal(q_n_day(replace(q, 1:2, NA), 3), 4)
  expect_identical(q_n_day(c(1, NA, 1), 3), NA_real_)
})

test_that("a spell lasts to the end of its last step, whatever the step", {
  q <- c(5, 1, 1, 1, 1, 5)
  # Four 15-minute steps are an hour, 1 m3/s short of 2 m3/s: 3600 m3.
  d <- flow_deficit(q, 2, quarter(6))
  expect_equal(d$duration, 1)
  expect_equal(d$deficit_volume, 3600)
  expect_equal(d$start_date, quarter(6)[2])
  d <- flow_deficit(q, 2, day(6))
  expect_equal(d$duration, 4)
  expect_equal(d$deficit_volume, 4 * 86400)
  expect_equal(flow_deficit(q, 2)$deficit_volume, 4)
  r <- rainfall_events(c(0, 2, 2, 2, 2, 0, 0), quarter(7), min_dry = 2L)
  expect_equal(r$duration, 1)
  expect_equal(r$end_date, quarter(7)[5])
  # Daily values that carry times: 4 days is 96 hours.
  expect_equal(rainfall_events(c(0, 2, 2, 2, 2, 0, 0), as.POSIXct(day(7)), min_dry = 2L)$duration, 96)
})

test_that("one flood gives one peak over the threshold", {
  flood <- function(top) c(seq(5, top, length.out = 40), seq(top, 5, length.out = 121)[-1])
  # Two floods in 15-minute data, 5 days of low flow apart, with a wobble on each recession.
  q <- c(rep(5, 50), flood(60), rep(5, 480), flood(80), rep(5, 50))
  q[c(120, 760)] <- q[c(120, 760)] + 3
  p <- peaks_over_threshold(q, quarter(length(q)), 20)
  expect_equal(p$peak_flow, c(60, 80))
  # Four days apart, but the flow between falls only to 45 of 60: one flood, unless told otherwise.
  q <- c(5, 80, 45, 45, 45, 60, 5)
  expect_equal(peaks_over_threshold(q, day(7), 20)$peak_flow, 80)
  expect_equal(peaks_over_threshold(q, day(7), 20, trough = 1)$peak_flow, c(80, 60))
  # Two days apart is one flood by time.
  expect_equal(peaks_over_threshold(c(5, 60, 5, 80, 5), day(5), 20)$peak_index, 4L)
  # A flat top counts once, and a gap does not stop the search.
  expect_equal(peaks_over_threshold(c(5, 60, 60, 5, NA, 5, 5), day(7), 20)$peak_index, 2L)
})

test_that("a part year is marked, and left out of as_amax()", {
  q <- replace(rep(1, 730), c(100, 700), c(50, 30))
  q[366:600] <- NA
  am <- annual_maxima(q, day(730))
  expect_equal(am$annual_max, c(50, 30))
  # The second year has 130 of its 365 days.
  expect_equal(am$complete, c(1, 130 / 365))
  flow <- .make_mock_hydrodata("Flow_Daily", start = "2021-10-01", values = q, quality = "Good")
  expect_warning(out <- as_amax(flow, min_years = 1L), "left out 1 water year.*2022")
  expect_equal(as.numeric(out), 50)
  expect_equal(attr(out, "water_years"), 2021L)
})

test_that("api() takes a single value", {
  expect_equal(api(5), 5)
})

test_that("a start from a masked flow is flagged", {
  observed <- c(NA, 90, 3, 3)
  expect_warning(first <- .default_start_flow(observed, "flow", c(TRUE, FALSE, TRUE, TRUE)),
                 "90 m3/s, but the mask")
  expect_equal(first, 90)
  expect_silent(.default_start_flow(observed, "flow", c(FALSE, TRUE, TRUE, TRUE)))
  expect_silent(.default_start_flow(observed, "soil", c(TRUE, FALSE, TRUE, TRUE)))
})
