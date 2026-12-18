# ============================================================ #
# Tool:         test-window-blocks
# Description:  Calibration and validation windows given as blocks (a list of pairs), so a record
#               can be split as two years to calibrate on, one to validate on, and so on
# Flode Module: reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-12-18
# Tier:         1
# Inputs:       The window helpers, read_site_settings(), pdm_series(); the practice site of
#               helper-practice-site.R
# Outputs:      testthat expectations
# Dependencies: testthat
# ============================================================ #

hourly <- function(n = 1000) {
  data.frame(time = seq(as.POSIXct("2010-01-01", tz = "UTC"), by = 3600, length.out = n))
}

test_that("a window is one pair or a list of pairs, however YAML reads it", {
  expect_false(.is_block_list(c("2010-01-01", "2010-02-01")))
  expect_false(.is_block_list(list("2010-01-01", "2010-02-01")))   # a pair read from YAML
  expect_true(.is_block_list(list(c(1, 10), c(20, 30))))
  expect_true(.is_block_list(list(list("a", "b"), list("c", "d"))))
})

test_that("one pair gives the card it always gave, blocks add the span and the blocks", {
  f <- hourly()
  one <- .resolve_window(c(11, 100), f, "calibration")
  expect_identical(names(one), c("first_row", "last_row", "start", "end"))
  expect_identical(.resolve_window(list(c(11, 100)), f, "calibration"), one)
  w <- .resolve_window(list(c(501, 600), c(1, 100), c(301, 400)), f, "calibration")
  expect_identical(c(w$first_row, w$last_row), c(1L, 600L))
  expect_length(w$blocks, 3L)
  # Sorted in time, and counted by their own rows, not by the span.
  expect_identical(vapply(w$blocks, `[[`, 1L, "first_row"), c(1L, 301L, 501L))
  expect_length(.window_rows(w), 300L)
  expect_identical(.window_text(w, FALSE), "1-100; 301-400; 501-600")
  expect_error(.resolve_window(list(c(1, 100), c(50, 150)), f, "calibration"),
               "blocks must not overlap each other")
  # Times work as for one pair.
  t <- .resolve_window(list(c("2010-01-01 00:00", "2010-01-02 00:00"),
                            c("2010-01-05 00:00", "2010-01-06 00:00")), f, "validation")
  expect_length(t$blocks, 2L)
  expect_length(.window_rows(t), 50L)
})

test_that("windows may interleave but never share a step", {
  f <- hourly()
  cal <- .resolve_window(list(c(1, 100), c(301, 400)), f, "calibration")
  val <- .resolve_window(list(c(101, 300), c(401, 500)), f, "validation")
  expect_true(.check_no_overlap(list(calibration = cal, validation = val)))
  clash <- .resolve_window(list(c(101, 300), c(350, 500)), f, "validation")
  expect_error(.check_no_overlap(list(calibration = cal, validation = clash)),
               "validation must not overlap calibration")
})

test_that("a block window scores its own rows, and a run stops at its span", {
  f <- hourly()
  cal <- .resolve_window(list(c(1, 100), c(301, 400)), f, "calibration")
  val <- .resolve_window(list(c(101, 300)), f, "validation")
  card <- list(calibration = cal, validation = val)
  observed <- seq_len(1000) + 0
  seen <- .scoring_observed(observed, card, "calibration")
  expect_identical(which(is.finite(seen)), c(1:100, 301:400))
  expect_identical(.scored_rows(card, "validation"), 101:300)
})

test_that("a time axis is cut by a pair or a list of pairs", {
  time <- hourly(100)$time
  one <- .in_window(time, c("2010-01-01 00:00", "2010-01-01 09:00"))
  expect_identical(sum(one), 10L)
  two <- .in_window(time, list(c("2010-01-01 00:00", "2010-01-01 09:00"),
                               c("2010-01-02 00:00", "2010-01-02 04:00")))
  expect_identical(sum(two), 15L)
  expect_false(two[12])
})

window_file <- function(cal, val) {
  folder <- file.path(tempfile("blocks-"), "Practice")
  file <- new_practice_site(folder)
  text <- readLines(file)
  text <- sub("^calibration:.*", paste("calibration:", cal), text)
  text <- sub("^validation:.*", paste("validation:", val), text)
  writeLines(text, file)
  file
}

test_that("site.yml takes blocks, and keeps the one-pair form as it was", {
  one <- read_site_settings(window_file('["2011-10-01", "2014-09-30 23:00"]',
                                        '["2014-10-01", "2016-09-28 23:00"]'))
  expect_null(one$calibration_blocks)
  expect_identical(one$calibration, c("2011-10-01", "2014-09-30 23:00"))
  s <- read_site_settings(window_file(
    '[["2014-10-01", "2015-09-30 23:00"], ["2011-10-01", "2013-09-30 23:00"]]',
    '[["2013-10-01", "2014-09-30 23:00"], ["2015-10-01", "2016-09-28 23:00"]]'))
  # The span is first start to last end, the blocks in time order.
  expect_identical(s$calibration, c("2011-10-01", "2015-09-30 23:00"))
  expect_identical(s$validation, c("2013-10-01", "2016-09-28 23:00"))
  expect_length(s$calibration_blocks, 2L)
  expect_identical(s$calibration_blocks[[1]][1], "2011-10-01")
  expect_identical(.site_window_arg(s, "validation"), s$validation_blocks)
  expect_identical(.site_window_arg(one, "validation"), one$validation)
  # Settings already read are checked from their blocks, not from the span.
  again <- read_site_settings(s)
  expect_identical(again$calibration_blocks, s$calibration_blocks)
  # And the printed settings and the used-settings file name the blocks.
  expect_match(paste(utils::capture.output(print(s)), collapse = "\n"),
               "2011-10-01 to 2013-09-30 23:00; 2014-10-01 to 2015-09-30 23:00", fixed = TRUE)
  used <- .calib_settings_used(s)
  expect_length(used$calibration, 2L)
})

test_that("blocks that overlap, or start with validation, are refused by name", {
  say <- function(cal, val) tryCatch(read_site_settings(window_file(cal, val)),
                                     error = conditionMessage)
  expect_match(say('[["2011-10-01", "2013-09-30"], ["2013-06-01", "2014-09-30"]]',
                   '["2015-10-01", "2016-09-28"]'), "calibration blocks must not overlap")
  expect_match(say('[["2011-10-01", "2012-09-30"], ["2013-10-01", "2014-09-30"]]',
                   '[["2012-06-01", "2012-12-31"], ["2015-10-01", "2016-09-28"]]'),
               "calibration block and a validation block overlap")
  expect_match(say('[["2012-10-01", "2013-09-30"], ["2014-10-01", "2015-09-30"]]',
                   '[["2011-10-01", "2012-09-30"], ["2013-10-01", "2013-12-31"]]'),
               "first block must be a calibration block")
  expect_match(say('["2011-10-01", "2014-09-30"]', '["2014-01-01", "2016-09-28"]'),
               "validation must start after calibration ends")
})

test_that("a series plots a window of blocks as its blocks", {
  n <- 400
  rain <- rep(0, n)
  flow <- 1 + sin(seq_len(n) / 20)
  s <- pdm_series(flow, flow, rain = rain, dt = 1,
                  windows = list(calibration = list(c(1, 100), c(201, 300)),
                                 validation = c(101, 200)))
  expect_identical(.series_period(s, "calibration"), c(1:100, 201:300))
  expect_identical(.series_period(s, "validation"), 101:200)
  bands <- .series_bands(s, seq_len(n), seq_len(n))
  expect_identical(sum(bands$label == "Calibration"), 2L)
  expect_identical(sum(bands$label == "Validation"), 1L)
})

# ---- The starting state at each validation block ------------------------------------------

state_river <- function() {
  river <- synthetic_catchment(years = 4, dt = 1, seed = 5, area_km2 = 60,
                               error = list(sd = 0.02, memory_h = 24))
  model <- pdm_from_config(river$truth)
  forcing <- river$forcing
  list(river = river, model = model, forcing = forcing,
       simulated = run_pdm(model, forcing[c("rain", "pet")],
                           initial_state(model, 0.5))$output$q_m3s)
}

test_that("each run of validation steps is a block", {
  in_val <- rep(c(FALSE, TRUE, FALSE, TRUE), c(10, 5, 3, 7))
  expect_identical(.state_blocks(in_val), data.frame(first = c(11L, 19L), steps = c(5L, 7L)))
  expect_identical(nrow(.state_blocks(rep(FALSE, 4))), 0L)
})

test_that("a cold start costs most at the start of a block and settles", {
  x <- state_river()
  n <- length(x$simulated)
  in_val <- seq_len(n) > 2 * 8760 & seq_len(n) <= 3 * 8760
  r <- .calib_state_recovery(x$model, x$forcing, x$river$observed, x$simulated, in_val, dt = 1)
  expect_identical(nrow(r$table), 1L)
  # The carried run is the run the cold one is compared with, so the model is the same: the
  # cold start's extra error is largest in the first bin and shrinks.
  g <- r$runs[[1]]$gap
  expect_gt(g[1], g[length(g)])
  expect_identical(r$table$days_scored, 120)
  # With a state that is carried from a run on the same rain, the carried error stays small.
  expect_lt(r$table$carried_error_first_bin, r$table$cold_error_first_bin)
  # A block too short for two bins is left out.
  short <- seq_len(n) > 100 & seq_len(n) <= 120
  expect_null(.calib_state_recovery(x$model, x$forcing, x$river$observed, x$simulated, short,
                                    dt = 1))
})

test_that("the notes and the figure come from the table", {
  x <- state_river()
  n <- length(x$simulated)
  in_val <- (seq_len(n) > 8760 & seq_len(n) <= 2 * 8760) |
    (seq_len(n) > 3 * 8760 & seq_len(n) <= 4 * 8760)
  r <- .calib_state_recovery(x$model, x$forcing, x$river$observed, x$simulated, in_val, dt = 1)
  expect_identical(nrow(r$table), 2L)
  notes <- paste(.calib_state_recovery_notes(r, warm_days = 365), collapse = "\n")
  expect_match(notes, "The starting state", fixed = TRUE)
  expect_match(notes, "warm-up", fixed = TRUE)
  file <- tempfile(fileext = ".png")
  .calib_png(file, function() .calib_state_recovery_plot(r), width = 800, height = 800)
  expect_true(file.exists(file))
  # A block that never settles is said to point to a slow store.
  r$table$settled <- FALSE
  r$table$settles_after_days <- NA_real_
  expect_match(paste(.calib_state_recovery_notes(r, NA_real_), collapse = " "), "slow store")
})
