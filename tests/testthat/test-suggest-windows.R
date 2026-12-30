# ============================================================ #
# Tool:         test-suggest-windows
# Description:  suggest_windows(): the plan from a record, the roles of the years, the blocks, the
#               balance notes, the split by time for a short record, and writing into site.yml
# Flode Module: reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-12-21
# Tier:         1
# Inputs:       Made-up series; the practice site of helper-practice-site.R
# Outputs:      testthat expectations
# Dependencies: testthat
# ============================================================ #

# n whole water years of daily data from 1 October 2010, with a flow that follows the rain.
daily_record <- function(n, step_h = 24, gap = NULL, seed = 1) {
  set.seed(seed)
  from <- as.POSIXct("2010-10-01", tz = "UTC")
  time <- seq(from, as.POSIXct(sprintf("%d-10-01", 2010 + n), tz = "UTC") - step_h * 3600,
              by = step_h * 3600)
  rain <- stats::rexp(length(time), 1 / 2) * (stats::runif(length(time)) < 0.4)
  flow <- 1 + stats::filter(rain, rep(0.1, 10), sides = 1)
  flow[is.na(flow)] <- 1
  if (!is.null(gap)) flow[gap] <- NA
  list(time = time, flow = as.numeric(flow), rain = rain, dt = step_h)
}
plan_of <- function(r, floods = NULL, purpose = "floods", warmup = 1) {
  .windows_plan(r$time, r$flow, r$rain, r$dt, 60, floods, purpose, warmup)
}

test_that("nine whole years give a warm-up, then two to calibrate, one to check, and so on", {
  p <- plan_of(daily_record(10))
  expect_true(p$whole_years)
  # Ten whole years: one of warm-up, nine scored. Every third of the nine is held back.
  expect_identical(p$years$role, c("warm-up", rep(c("calibration", "calibration", "validation"), 3)))
  expect_length(p$calibration, 3L)
  expect_length(p$validation, 3L)
  expect_identical(p$calibration[[1]][1], "2011-10-01")
  expect_identical(p$validation[[3]][1], "2019-10-01")
  # Each block runs to the last step of its last year.
  expect_identical(p$calibration[[1]][2], "2013-09-30 00:00")
  expect_identical(p$blocks$years, c(2, 2, 2, 1, 1, 1))
})

test_that("the last year is always held back, and a short run has one calibration block", {
  p <- plan_of(daily_record(5))     # 4 scored: c c v v
  expect_identical(p$years$role, c("warm-up", "calibration", "calibration", "validation", "validation"))
  expect_length(p$calibration, 1L)
  expect_length(p$validation, 1L)
  p7 <- plan_of(daily_record(8))    # 7 scored: c c v c c v v
  expect_identical(p7$years$role[-1], c("calibration", "calibration", "validation", "calibration",
                                         "calibration", "validation", "validation"))
  expect_length(p7$validation, 2L)  # the last two years form one block
})

test_that("water_resources holds back the driest and wettest years, never the first two", {
  r <- daily_record(8)
  p <- plan_of(r, purpose = "water_resources")
  scored <- p$years[p$years$role %in% c("calibration", "validation"), ]
  expect_identical(scored$role[1:2], c("calibration", "calibration"))
  later <- scored[-(1:2), ]
  expect_true(later$water_year[which.min(later$rain_mm)] %in% scored$water_year[scored$role == "validation"])
  expect_true(later$water_year[which.max(later$rain_mm)] %in% scored$water_year[scored$role == "validation"])
})

test_that("years with too much flow missing are left out and named", {
  r <- daily_record(8)
  yr4 <- which(as.POSIXlt(r$time)$year + 1900L - (as.POSIXlt(r$time)$mon < 9L) == 2013L)
  r$flow[yr4] <- NA
  p <- plan_of(r)
  expect_identical(p$years$role[p$years$water_year == "2013/14"], "")
  expect_match(paste(p$notes, collapse = " "), "Left out.*2013/14")
  # The blocks do not join across the gap.
  expect_true(all(vapply(c(p$calibration, p$validation), function(b) {
    !(b[1] <= "2013-10-01" & b[2] >= "2014-09-30")
  }, TRUE)))
})

test_that("a lead-in before the first whole year counts as warm-up", {
  r2 <- daily_record(9, seed = 2)
  r2$time <- r2$time - 183 * 86400
  p <- plan_of(r2, warmup = 0.5)
  # No warm-up year is taken: the 183 days before the first whole year are enough.
  expect_identical(p$years$role[p$years$water_year == "2010/11"], "calibration")
})

test_that("a record too short for whole years is split by time, with a warning", {
  r <- daily_record(2)
  p <- plan_of(r)
  expect_false(p$whole_years)
  expect_match(paste(p$warnings, collapse = " "), "split by time")
  expect_length(p$calibration, 1L)
  expect_length(p$validation, 1L)
  # Calibration ends the step before validation begins.
  expect_lt(as.POSIXct(p$calibration[[1]][2], tz = "UTC"), as.POSIXct(p$validation[[1]][1], tz = "UTC"))
  share <- p$blocks$years[1] / sum(p$blocks$years)
  expect_gt(share, 0.6)
  expect_lt(share, 0.8)
})

test_that("floods and rain that unbalance the split are reported, not changed", {
  r <- daily_record(10)
  # Floods only in the last (validation) year, the biggest of them there.
  pk <- as.POSIXct("2020-02-01", tz = "UTC") + (0:2) * 86400 * 20
  floods <- data.frame(peak_time = pk, peak_flow = c(50, 40, 30))
  p <- plan_of(r, floods)
  text <- paste(p$warnings, collapse = " ")
  expect_match(text, "three largest floods all fall in validation")
  expect_match(text, "Validation holds 3 floods")
  expect_match(text, "Calibration holds 0 floods")
  # The windows are the same with and without the floods.
  expect_identical(p$calibration, plan_of(r)$calibration)
})

test_that("a validation much wetter than calibration is said", {
  r <- daily_record(10)
  yr <- as.POSIXlt(r$time)$year + 1900L - (as.POSIXlt(r$time)$mon < 9L)
  r$rain[yr >= 2018] <- r$rain[yr >= 2018] * 3
  p <- plan_of(r)
  expect_match(paste(p$warnings, collapse = " "), "Validation is .*% wetter than calibration")
})

test_that("suggest_windows() reads a site, prints, and writes only when asked", {
  folder <- file.path(withr::local_tempdir(), "Practice")
  file <- new_practice_site(folder)
  before <- readLines(file)
  x <- suggest_windows(file)
  expect_s3_class(x, "pdm_window_suggestion")
  # The practice site runs six water years from 2010-10-01, the last ending on 28 September (a
  # few days short, so still whole): one of warm-up, five scored.
  expect_true(x$whole_years)
  expect_identical(x$years$role[1:6], c("warm-up", "calibration", "calibration", "validation",
                                         "calibration", "validation"))
  expect_identical(x$validation[[2]][2], "2016-09-28 23:00")
  expect_identical(readLines(file), before)
  printed <- paste(utils::capture.output(print(x)), collapse = "\n")
  expect_match(printed, "Nothing is written")
  expect_error(suggest_windows(file, warmup_years = -1), "warmup_years")
  y <- suggest_windows(file, write = TRUE)
  expect_true(y$written)
  s <- read_site_settings(file)
  expect_length(s$calibration_blocks, 2L)
  expect_length(s$validation_blocks, 2L)
  expect_identical(s$calibration_blocks[[1]], y$calibration[[1]])
  expect_identical(s$validation_blocks[[2]], y$validation[[2]])
  expect_match(paste(utils::capture.output(print(y)), collapse = "\n"), "Written to site.yml")
})

test_that("plan_windows() gives the plan from series, and refuses what it cannot count in", {
  r <- daily_record(10)
  floods <- data.frame(peak_time = r$time[c(500, 900)], peak_flow = c(8, 9))
  p <- plan_windows(r$time, r$flow, r$rain, 60, floods)
  expect_s3_class(p, "pdm_window_suggestion")
  # Ten whole years: one of warm-up, then every third of the nine scored is held back.
  expect_identical(p$years$role, c("warm-up", rep(c("calibration", "calibration", "validation"), 3)))
  # Days 500 and 900 from 1 October 2010 are in 2011/12 and 2012/13, both calibration.
  expect_identical(p$blocks$floods, c(2L, 0L, 0L, 0L, 0L, 0L))
  expect_false(p$written)
  local <- r$time
  attr(local, "tzone") <- "America/New_York"
  expect_identical(plan_windows(local, r$flow, r$rain, 60)$calibration, p$calibration)
  expect_error(plan_windows(r$time[-5], r$flow[-5], r$rain[-5], 60), "evenly spaced")
  expect_error(plan_windows(r$time, r$flow[-1], r$rain, 60), "every time")
  expect_error(plan_windows(r$time, r$flow, r$rain, NA), "area_km2")
  expect_error(plan_windows(r$time, r$flow, r$rain, 60, data.frame(peak = 1)), "peak_time")
})
