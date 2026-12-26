# ============================================================ #
# Tool:         test-events
# Description:  Tests for event scores, and for find_events() from reach.forcing on a modelled river
# Flode Module: reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-11-06
# Modified:     2026-11-06 - Add event tests
# Tier:         1
# Inputs:       Constructed rain and flow with known responses; a small synthetic batch
# Outputs:      testthat expectations
# Dependencies: testthat
# ============================================================ #

# Rain passed through a kernel: kernel[j] is the share of rain arriving j - 1 steps later.
respond <- function(rain, kernel) {
  pad <- length(kernel) - 1L
  as.numeric(stats::filter(c(rep(0, pad), rain), kernel, sides = 1))[-seq_len(pad)]
}
triangle <- function(k) {
  w <- c(seq(0, 1, length.out = k + 1), seq(1, 0, length.out = k + 1)[-1])
  w / sum(w)
}
random_rain <- function(n, seed) {
  set.seed(seed)
  ifelse(stats::runif(n) < 0.03, stats::rexp(n, 0.3), 0)
}

# Guards: event scores are zero for a perfect model and measure a lagged one exactly
test_that("event_scores measures peaks, timing and volume", {
  n <- 600
  rain <- numeric(n)
  rain[100:105] <- c(2, 5, 8, 6, 3, 1)
  rain[350:352] <- c(4, 10, 4)
  flow <- 0.5 * exp(-seq_len(n) / 3000) + respond(rain, triangle(6))
  ev <- find_events(rain, flow, dt = 1, max_response_h = 30)
  perfect <- event_scores(ev, flow, flow)
  expect_equal(perfect$peak_error, c(0, 0))
  expect_equal(perfect$timing_error_h, c(0, 0))
  expect_equal(perfect$nse, c(1, 1))
  late <- event_scores(ev, c(rep(flow[1], 2), flow[1:(n - 2)]), flow)
  expect_equal(late$timing_error_h, c(2, 2))
  high <- event_scores(ev, 1.1 * flow, flow)
  expect_equal(high$peak_error, c(0.1, 0.1))
  expect_equal(high$volume_error, c(0.1, 0.1))
  expect_equal(event_scores(ev, flow, flow, dt = 0.25)$timing_error_h, c(0, 0))
  expect_error(event_scores(data.frame(a = 1), flow, flow), "find_events")
  expect_error(event_scores(ev, flow[-1], flow), "length")
})

# Guards: a batch's events are found and scored in every basin, each labelled with its window
test_that("batch_events scores the candidates of a batch event by event", {
  root <- tempfile("events-")
  output <- tempfile("events-batch-")
  on.exit(unlink(c(root, output), recursive = TRUE), add = TRUE)
  synthetic_basins(root, n = 2, years = 2, dt = 1, seed = 4)
  as_person("Ann Custodian", "custodian", "ann") # nolint: object_usage_linter.
  status <- calibrate_batch(root, output, starts = 1, control = list(maxit = 3))
  expect_equal(status$state, c("done", "done"))
  out <- batch_events(output)
  expect_setequal(out$basins$basin, c("S001", "S002"))
  expect_true(all(out$basins$response_observed_h >= 1))
  expect_true(all(out$basins$events > 10))
  expect_true(all(out$events$period %in% c("calibration", "validation", "wettest", "outside")))
  expect_true(all(c("calibration", "validation") %in% out$events$period))
  expect_true(all(is.finite(out$events$peak_error)))
  expect_error(batch_events(tempfile()), "")
})

# Guards: the C core and the R reference find the same events, totals and scores, including on
# a record with gaps, where rounding in the running sums decides which steps are quiet
test_that("the C core matches the R reference event for event", {
  river <- synthetic_catchment(years = 1, dt = 1, seed = 9)
  flow <- river$observed
  flow[c(500:700, 6000:6100)] <- NA
  rain <- river$forcing$rain
  rain[3000:3010] <- NA
  run <- function() {
    ev <- find_events(rain, flow, dt = 1, area_km2 = river$truth$area_km2)
    list(events = ev, scores = event_scores(ev, river$true_flow, flow))
  }
  core <- run()
  old <- options(reach.hydro.engine = "r", reach.forcing.engine = "r")
  on.exit(options(old), add = TRUE)
  reference <- run()
  positions <- c("rain_start", "rain_end", "flow_start", "flow_end", "peak_row")
  expect_identical(as.matrix(core$events[positions]), as.matrix(reference$events[positions]))
  numbers <- c("rain_mm", "peak_flow", "flow_mm", "quickflow_mm", "runoff_ratio")
  expect_equal(core$events[numbers], reference$events[numbers], tolerance = 1e-12)
  expect_equal(attr(core$events, "baseflow"), attr(reference$events, "baseflow"),
               tolerance = 1e-12)
  scores <- c("observed_peak", "simulated_peak", "peak_error", "timing_error_h",
              "volume_error", "nse")
  expect_equal(core$scores[scores], reference$scores[scores], tolerance = 1e-12)
})

# Guards: find_events merges the events of one flood by default, and not when told not to
test_that("find_events merges the events of one flood by default", {
  river <- synthetic_catchment(years = 2, dt = 1, seed = 1)
  args <- list(river$forcing$rain, river$observed, river$forcing$time, dt = 1,
               area_km2 = river$truth$area_km2, recession = NULL)
  published <- do.call(find_events, c(args, independent = FALSE))
  floods <- do.call(find_events, args)
  expect_false(attr(published, "independent"))
  expect_true(attr(floods, "independent"))
  expect_lte(nrow(floods), nrow(published))
  # No two floods overlap, and every published event lies inside a flood
  expect_true(all(utils::head(floods$flow_end, -1) < utils::tail(floods$flow_start, -1)))
  inside <- vapply(seq_len(nrow(published)), function(e) {
    any(floods$flow_start <= published$flow_start[e] & floods$flow_end >= published$flow_end[e])
  }, logical(1))
  expect_true(all(inside))
  expect_error(do.call(find_events, c(args, trough = 2)), "trough")
})

test_that("foot = FALSE gives the published starts, and the foot never moves a start later", {
  river <- synthetic_catchment(years = 2, dt = 1, seed = 1)
  args <- list(river$forcing$rain, river$observed, river$forcing$time, dt = 1)
  published <- do.call(find_events, c(args, foot = FALSE))
  moved <- do.call(find_events, args)
  expect_equal(nrow(published), nrow(moved))
  expect_true(all(moved$flow_start <= published$flow_start))
  expect_equal(moved$flow_end, published$flow_end)
  expect_error(do.call(find_events, c(args, foot = "yes")), "foot")
})

test_that("recession = NULL gives the published windows and a rise ends the walk", {
  river <- synthetic_catchment(years = 2, dt = 1, seed = 1)
  args <- list(river$forcing$rain, river$observed, river$forcing$time, dt = 1)
  published <- do.call(find_events, c(args, recession = list(NULL), foot = FALSE))
  extended <- do.call(find_events, c(args, foot = FALSE))
  expect_null(attr(published, "recession"))
  expect_equal(attr(extended, "recession"), 0.1)
  expect_identical(published$flow_start, extended$flow_start)
  expect_true(all(extended$flow_end >= published$flow_end))
  expect_true(any(extended$flow_end > published$flow_end))
  grew <- utils::head(extended$flow_end > published$flow_end, -1)
  expect_true(all(utils::head(extended$flow_end, -1)[grew] < utils::tail(extended$rain_start, -1)[grew]))
  expect_error(find_events(river$forcing$rain, river$observed, dt = 1, recession = 2), "recession")
})

test_that("find_events reports the wet hours and longest gap, with a merged flood's gap larger", {
  river <- synthetic_catchment(years = 2, dt = 1, seed = 1)
  args <- list(river$forcing$rain, river$observed, river$forcing$time, dt = 1)
  floods <- do.call(find_events, args)
  bursts <- do.call(find_events, c(args, independent = FALSE))
  for (e in list(floods, bursts)) {
    expect_true(all(c("rain_wet_h", "rain_gap_h") %in% names(e)))
    expect_true(all(e$rain_wet_h <= e$rain_end - e$rain_start + 1))
    expect_true(all(e$rain_gap_h <= e$rain_end - e$rain_start + 1))
  }
  expect_gt(max(floods$rain_gap_h), max(bursts$rain_gap_h))
})

test_that("max_rain_gap_h shortens merged rain windows and reports the rain it cut", {
  river <- synthetic_catchment(years = 3, dt = 1, seed = 1)
  args <- list(river$forcing$rain, river$observed, river$forcing$time, dt = 1,
               area_km2 = river$truth$area_km2)
  plain <- do.call(find_events, args)
  cut <- do.call(find_events, c(args, max_rain_gap_h = 6))
  expect_identical(nrow(plain), nrow(cut))
  expect_true(all(plain$rain_trimmed_mm == 0))
  expect_true(all(cut$rain_start >= plain$rain_start & cut$rain_end <= plain$rain_end))
  expect_true(any(cut$rain_end - cut$rain_start < plain$rain_end - plain$rain_start))
  expect_true(all(cut$rain_trimmed_mm >= -1e-9))
  expect_equal(cut$rain_mm + cut$rain_trimmed_mm, plain$rain_mm, tolerance = 1e-8)
  expect_true(all(cut$rain_gap_h <= plain$rain_gap_h))
  expect_equal(attr(cut, "max_rain_gap_h"), 6)
  expect_identical(plain$flow_start, cut$flow_start)
  expect_error(find_events(river$forcing$rain, river$observed, dt = 1, max_rain_gap_h = -1),
               "max_rain_gap_h")
})

test_that("a higher rain_min leaves fewer, shorter wet runs in the rain windows", {
  river <- synthetic_catchment(years = 3, dt = 1, seed = 1)
  args <- list(river$forcing$rain, river$observed, river$forcing$time, dt = 1)
  low <- do.call(find_events, c(args, rain_min = 0.1))
  high <- do.call(find_events, c(args, rain_min = 1))
  expect_lte(median(high$rain_wet_h / (high$rain_end - high$rain_start + 1)),
             median(low$rain_wet_h / (low$rain_end - low$rain_start + 1)))
})

# ---- The flood-windows panel draws ----------------------------------------------------------

test_that("a flood-windows panel draws from find_events output, with and without trimming", {
  # Regression: a loop variable in the panel overwrote the baseflow vector, so drawing failed.
  river <- synthetic_catchment(years = 2, dt = 1, seed = 1)
  rain <- river$forcing$rain
  for (gap in list(NULL, 6)) {
    ev <- screen_events(find_events(rain, river$observed, river$forcing$time, dt = 1,
                                    max_rain_gap_h = gap),
                        river$observed, exclude = c("small_rise", "gaps"))
    floods <- ev[ev$use & is.finite(ev$peak_flow), ]
    window_h <- data.frame(rain = floods$rain_end - floods$rain_start + 1,
                           flow = floods$flow_end - floods$flow_start + 1,
                           wet = floods$rain_wet_h, gap = floods$rain_gap_h)
    top <- order(floods$peak_flow, decreasing = TRUE)[1:2]
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off(), add = TRUE)
    graphics::par(mfrow = c(1, 2))
    for (k in seq_along(top)) {
      expect_no_error(
        .plot_flood_window(k, top[k], floods, river$forcing$time, river$observed,
                           attr(ev, "baseflow"), rain, window_h, attr(ev, "response")$response_h,
                           1, attr(ev, "rain_min")))
    }
  }
})
