# ============================================================ #
# Tool:         test-responses
# Description:  Tests for flood-response separation inside DMCA-ESR episodes
# Flode Module: reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-12-06
# Tier:         1
# Inputs:       Constructed hydrographs with known responses; a synthetic catchment
# Outputs:      testthat expectations
# Dependencies: testthat
# ============================================================ #

# An hourly episode with Tr of 6 h. `responses` and `bursts` are as .synth_hydrograph() takes
# them. The DMCA episode runs from `flow_start` to `flow_end`, and its rain window spans the bursts.
case <- function(responses, bursts, n = 500L, base = 0.8, flow_start = NULL, flow_end = n - 20L,
                 qmed = 2, noise = 0, edit = NULL, time = TRUE, config = response_config(), ...) {
  s <- .synth_hydrograph(n, base, responses, bursts, noise = noise)
  if (!is.null(edit)) s <- edit(s)
  first <- min(vapply(responses, function(r) r$t - r$rise, numeric(1)))
  flow_start <- flow_start %||% max(1L, as.integer(first) - 2L)
  rain_at <- unlist(lapply(bursts, function(b) c(b$t, b$t + b$len - 1L)))
  events <- data.frame(event = 1L, rain_start = if (length(rain_at)) min(rain_at) else flow_start,
                       rain_end = if (length(rain_at)) max(rain_at) else flow_start + 1L,
                       flow_start = flow_start, flow_end = flow_end)
  tm <- seq(as.POSIXct("2024-01-01 00:00:00", tz = "UTC"), by = "hour", length.out = n)
  out <- split_responses(events, s$rain, s$flow, if (time) tm, dt = 1, tr_h = 6, qmed = qmed,
                         config = config, ...)
  list(r = out, events = events, rain = s$rain, flow = s$flow, time = tm)
}

peak_a <- list(t = 100L, peak = 4.2, rise = 8L, decay = 30L)
burst_a <- list(t = 90L, len = 6L, depth = 24)

# 1 and 8: a clean peak with a short recession recovers before 5 Tr
test_that("a clean peak with a short recession ends at 90% recovery", {
  k <- case(list(list(t = 100L, peak = 4, rise = 6L, decay = 5L)),
            list(list(t = 92L, len = 5L, depth = 20)))
  r <- k$r
  expect_equal(nrow(r), 1L)
  expect_equal(r$response_class, "separate_response")
  expect_false(r$recession_truncated)
  expect_equal(r$end_reason, "recovery_90")
  expect_false(is.na(r$recovery_time))
  expect_lt(as.numeric(difftime(r$evaluation_end, r$principal_peak_time, units = "hours")), 30)
  expect_false(r$excluded)
  expect_equal(r$baseline_status, "pre_event_median")
})

# 2 and 9: a long recession is cut at 5 Tr for scoring, and kept in the extended window
test_that("a long recession is truncated for primary evaluation only", {
  k <- case(list(peak_a), list(burst_a))
  r <- k$r
  expect_true(r$recession_truncated)
  expect_equal(r$end_reason, "max_recession_5tr")
  expect_equal(r$evaluation_end_row - r$principal_peak_time_row, 30)
  expect_equal(r$maximum_end_row, r$evaluation_end_row)
  expect_gt(r$extended_end_row, r$evaluation_end_row)
  expect_equal(r$extended_end_row, k$events$flow_end)
  expect_match(r$quality_flags, "recession_truncated")
  # the extended recession is still in the series
  ser <- attr(r, "series")
  expect_true(all(is.finite(ser$flow[r$evaluation_end_row:r$extended_end_row])))
})

# 3: two prominent peaks, each after its own burst
test_that("two peaks with separate rainfall bursts give two separate responses", {
  k <- case(list(peak_a, list(t = 150L, peak = 2.7, rise = 8L, decay = 70L)),
            list(burst_a, list(t = 140L, len = 5L, depth = 14)))
  r <- k$r
  expect_equal(r$response_class, c("separate_response", "separate_response"))
  expect_equal(length(unique(r$storm_group_id)), 2L)
  expect_lte(r$evaluation_end_row[1L], r$response_start_row[2L])
  expect_equal(r$principal_peak_time_row, c(100L, 150L))
  expect_equal(r$baseline_status[2L], "elevated")
})

# 4: two prominent peaks under continuous rain stay one storm group
test_that("two peaks under continuous rain form a compound storm group", {
  k <- case(list(peak_a, list(t = 150L, peak = 2.7, rise = 8L, decay = 70L)),
            list(list(t = 90L, len = 60L, depth = 50)))
  r <- k$r
  expect_equal(nrow(r), 2L)
  expect_equal(r$response_class[2L], "compound_response")
  expect_equal(length(unique(r$storm_group_id)), 1L)
  expect_match(r$quality_flags[2L], "compound_response")
})

# 5: a minor internal subpeak is kept visible but is not a response
test_that("a minor subpeak stays inside the response and in the subpeak table", {
  k <- case(list(peak_a, list(t = 118L, peak = 0.35, rise = 3L, decay = 10L)), list(burst_a))
  r <- k$r
  sp <- attr(r, "subpeaks")
  expect_equal(nrow(r), 1L)
  expect_equal(r$number_internal_subpeaks, 1L)
  expect_equal(nrow(sp), 1L)
  expect_equal(sp$response_id, r$response_id)
  expect_equal(sp$classification, "internal_subpeak")
  expect_lt(sp$prominence, 0.2)
  expect_match(sp$reason, "prominence")
})

# 6: two peaks closer than 0.5 Tr are one complex with the higher principal
test_that("peaks closer than half a Tr form one complex", {
  k <- case(list(list(t = 100L, peak = 4, rise = 6L, decay = 12L),
                 list(t = 102L, peak = 3.9, rise = 2L, decay = 12L)),
            list(burst_a))
  r <- k$r
  expect_equal(nrow(r), 1L)
  expect_equal(r$number_internal_subpeaks, ifelse(nrow(attr(r, "subpeaks")) > 0, 1L, 0L))
  expect_true(abs(r$peak_flow - max(k$flow)) < 1e-9)
})

# 7: a material secondary peak with no rain is unexplained, kept and excluded with a reason
test_that("a secondary peak with no rainfall is unexplained and flagged", {
  k <- case(list(peak_a, list(t = 150L, peak = 2.7, rise = 8L, decay = 70L)), list(burst_a))
  r <- k$r
  expect_equal(r$response_class, c("separate_response", "unexplained_response"))
  expect_true(r$excluded[2L])
  expect_match(r$exclusion_reason[2L], "unexplained response")
  expect_match(r$quality_flags[2L], "unexplained_response")
  expect_match(r$quality_flags[2L], "manual_review_required")
  keep <- case(list(peak_a, list(t = 150L, peak = 2.7, rise = 8L, decay = 70L)), list(burst_a),
               config = response_config(exclude_unexplained = FALSE))$r
  expect_false(keep$excluded[2L])
  expect_match(keep$quality_flags[2L], "unexplained_response")
})

# 10: missing flow away from the peak is flagged and counted, not excluded
test_that("missing flow away from the peak is flagged without exclusion", {
  k <- case(list(peak_a), list(burst_a), edit = function(s) {
    s$flow[c(112:114)] <- NA
    s
  })
  r <- k$r
  expect_gt(r$missing_flow_fraction, 0)
  expect_lt(r$missing_flow_fraction, 0.1)
  expect_match(r$quality_flags, "missing_flow")
  expect_false(r$excluded)
})

# 11: missing flow at the principal peak excludes the response, and says why
test_that("missing flow at the principal peak excludes the response", {
  k <- case(list(peak_a), list(burst_a), edit = function(s) {
    s$flow[99:101] <- NA
    s
  })
  r <- k$r
  expect_match(r$quality_flags, "peak_in_gap")
  expect_true(r$excluded)
  expect_match(r$exclusion_reason, "peak missing")
  expect_equal(nrow(r), 1L)
})

# 12: a missing QMED is never invented
test_that("a missing QMED leaves the magnitude filter off and says so", {
  k <- case(list(peak_a), list(burst_a), qmed = NULL)
  r <- k$r
  prov <- attr(r, "provenance")
  expect_false(prov$magnitude_filter_applied)
  expect_match(prov$qmed_source, "missing")
  expect_match(r$quality_flags, "qmed_missing")
  expect_equal(nrow(r), 1L)
  expect_output(print(r), "QMED missing")
})

# 13: an elevated pre-event baseline is not called baseflow
test_that("an elevated pre-event baseline is flagged and not labelled baseflow", {
  k <- case(list(list(t = 60L, peak = 5, rise = 6L, decay = 40L),
                 list(t = 120L, peak = 4, rise = 8L, decay = 30L)),
            list(list(t = 50L, len = 5L, depth = 25), list(t = 108L, len = 6L, depth = 22)),
            flow_start = 52L)
  r <- k$r
  last <- r[nrow(r), ]
  expect_equal(last$baseline_status, "elevated")
  expect_match(last$quality_flags, "elevated_baseline")
  expect_equal(last$baseline_flow, last$preceding_minimum_flow)
})

# 14: irregular timestamps are refused
test_that("irregular timestamps are an error", {
  s <- .synth_hydrograph(300L, 0.8, list(peak_a), list(burst_a))
  tm <- seq(as.POSIXct("2024-01-01", tz = "UTC"), by = "hour", length.out = 300L)
  tm[150:300] <- tm[150:300] + 1800
  ev <- data.frame(event = 1L, rain_start = 90L, rain_end = 95L, flow_start = 92L, flow_end = 280L)
  expect_error(split_responses(ev, s$rain, s$flow, tm, dt = 1, tr_h = 6, qmed = 2), "irregular")
  expect_error(split_responses(ev, s$rain[-1L], s$flow, dt = 1, tr_h = 6, qmed = 2), "same length")
  expect_error(split_responses(ev, s$rain, s$flow, dt = 1, tr_h = -1, qmed = 2), "Tr must be")
  expect_error(split_responses(ev, s$rain, s$flow, dt = 1, tr_h = 6, qmed = -1), "qmed")
  ev2 <- ev
  ev2$flow_end <- 1000L
  expect_error(split_responses(ev2, s$rain, s$flow, dt = 1, tr_h = 6, qmed = 2), "inside the record")
  expect_error(response_config(peak_prominence = 2), "peak_prominence")
  expect_error(response_config(nonsense = 1), "Unknown response setting")
})

# 15: no peak above the threshold
test_that("an episode with no peak above the threshold is kept with a reason", {
  k <- case(list(list(t = 100L, peak = 0.2, rise = 6L, decay = 10L)), list(burst_a), base = 0.3)
  r <- k$r
  expect_equal(r$response_class, "no_material_peak")
  expect_true(r$excluded)
  expect_match(r$exclusion_reason, "below the magnitude threshold")
  expect_equal(attr(r, "episodes")$status, "no_material_peak")
})

# 16: a peak close to the DMCA boundary
test_that("a peak close to the DMCA start is found with the buffer, boundaries untouched", {
  k <- case(list(list(t = 100L, peak = 4, rise = 8L, decay = 12L)), list(burst_a), flow_start = 98L)
  r <- k$r
  expect_equal(nrow(r), 1L)
  expect_equal(r$dmca_flow_start_row, 98L)
  expect_equal(r$principal_peak_time_row, 100L)
  expect_lt(r$response_start_row, 98L)
  eps <- attr(r, "episodes")
  expect_lt(eps$buffer_start_row, 98L)
})

# 17: no two windows share a principal peak, however the peaks fall
test_that("no two responses share a principal peak or overlap", {
  tops <- list(list(t = 100L, peak = 5, rise = 6L, decay = 20L),
               list(t = 104L, peak = 4.9, rise = 2L, decay = 20L),
               list(t = 140L, peak = 3, rise = 6L, decay = 20L),
               list(t = 145L, peak = 2.9, rise = 2L, decay = 20L))
  k <- case(tops, list(list(t = 92L, len = 6L, depth = 25), list(t = 133L, len = 5L, depth = 15)))
  r <- k$r
  expect_false(anyDuplicated(r$principal_peak_time_row) > 0)
  expect_true(all(r$evaluation_end_row[-nrow(r)] <= r$response_start_row[-1L]))
  for (seed in 1:25) {
    set.seed(seed)
    t0 <- sort(sample(80:300, 4L))
    rs <- lapply(t0, function(t) list(t = t, peak = runif(1, 1.5, 6), rise = sample(2:8, 1L),
                                      decay = sample(5:60, 1L)))
    bs <- lapply(t0[runif(4L) < 0.7], function(t) list(t = t - 8L, len = 4L, depth = 12))
    fz <- case(rs, bs, noise = 0.02, base = 0.2)$r
    expect_false(anyDuplicated(fz$principal_peak_time_row[!is.na(fz$principal_peak_time_row)]) > 0)
  }
})

# 18: a compact event like 31 December 2023
test_that("a compact event is one response ending before the DMCA window does", {
  k <- case(list(list(t = 100L, peak = 3, rise = 6L, decay = 4L)),
            list(list(t = 92L, len = 6L, depth = 18)), flow_start = 94L, flow_end = 115L)
  r <- k$r
  expect_equal(nrow(r), 1L)
  expect_equal(r$response_class, "separate_response")
  expect_false(r$recession_truncated)
  expect_lte(r$evaluation_end_row, 115L)
  expect_false(r$excluded)
})

# Guards that cut across the cases
test_that("the DMCA episode, the raw peaks and the inputs are left as they were", {
  k <- case(list(peak_a, list(t = 150L, peak = 2.7, rise = 8L, decay = 70L)),
            list(burst_a, list(t = 140L, len = 5L, depth = 14)), noise = 0.02, base = 0.2)
  r <- k$r
  ev_before <- k$events
  flow_before <- k$flow
  again <- split_responses(ev_before, k$rain, k$flow, k$time, dt = 1, tr_h = 6, qmed = 2)
  expect_identical(k$events, ev_before)
  expect_identical(k$flow, flow_before)
  expect_equal(r$dmca_flow_start_row, rep(ev_before$flow_start, nrow(r)))
  expect_equal(r$dmca_flow_end_row, rep(ev_before$flow_end, nrow(r)))
  expect_equal(r$dmca_rain_start_row, rep(ev_before$rain_start, nrow(r)))
  # reported peaks are raw flows at the reported times, and the largest in their neighbourhood
  expect_equal(r$peak_flow, flow_before[r$principal_peak_time_row])
  for (i in seq_len(nrow(r))) {
    nb <- max(1L, r$principal_peak_time_row[i] - 5L):(r$principal_peak_time_row[i] + 5L)
    expect_equal(r$peak_flow[i], max(flow_before[nb]))
  }
  # deterministic
  strip <- function(x) {
    a <- attr(x, "provenance")
    a$created <- NULL
    a
  }
  bare <- function(x) {
    x <- as.data.frame(x)
    attr(x, "provenance") <- NULL
    x
  }
  expect_equal(bare(r), bare(again))
  expect_equal(strip(r), strip(again))
})

test_that("configuration and provenance are retained in every result", {
  cfg <- response_config(peak_prominence = 0.3)
  k <- case(list(peak_a), list(burst_a), config = cfg)
  r <- k$r
  expect_equal(attr(r, "config")$peak_prominence, 0.3)
  expect_match(r$config, "peak_prominence=0.3")
  expect_equal(r$algorithm_version, attr(r, "provenance")$algorithm_version)
  prov <- attr(r, "provenance")
  expect_true(all(c("tr_hours", "dt_hours", "qmed", "magnitude_threshold", "interpolation",
                    "manual_changes", "dmca") %in% names(prov)))
  expect_match(prov$interpolation, "never interpolated")
  expect_true(all(c("review_status", "reviewed_class", "reviewed_response_start",
                    "reviewed_evaluation_end", "reviewer", "review_date",
                    "review_reason_code", "review_reason") %in% names(r)))
  expect_true(all(r$review_status == "unreviewed"))
  expect_s3_class(r, "pdm_responses")
  expect_s3_class(r[1, ], "pdm_responses")
  expect_equal(attr(r[1, ], "config")$peak_prominence, 0.3)
  # a column subset is an ordinary data frame and prints as one
  sub <- r[, c("response_id", "peak_flow")]
  expect_false(inherits(sub, "pdm_responses"))
  expect_output(print(sub), "response_id")
})

test_that("smoothing does not move the reported peak", {
  k <- case(list(peak_a), list(burst_a), noise = 0.03, base = 0.2)
  r <- k$r
  expect_equal(nrow(r), 1L)
  expect_equal(r$peak_flow, max(k$flow[(r$principal_peak_time_row - 4L):(r$principal_peak_time_row + 4L)]))
  expect_equal(r$peak_flow, k$flow[r$principal_peak_time_row])
})

test_that("rain is never filled: missing rain is counted and can exclude", {
  k <- case(list(peak_a), list(burst_a), edit = function(s) {
    s$rain[70:99] <- NA
    s
  })
  r <- k$r
  expect_gt(r$missing_rainfall_fraction, 0.1)
  expect_true(r$excluded)
  expect_match(r$exclusion_reason, "rainfall coverage")
  expect_true(is.na(attr(r, "series")$rain[80]))
})

test_that("a response table works without step times", {
  k <- case(list(peak_a), list(burst_a), time = FALSE)
  expect_true(is.numeric(k$r$principal_peak_time))
  expect_equal(k$r$principal_peak_time, 100)
})

test_that("flow flags and interpolation marks are counted, not acted on", {
  s <- .synth_hydrograph(500L, 0.8, list(peak_a), list(burst_a))
  ev <- data.frame(event = 1L, rain_start = 90L, rain_end = 95L, flow_start = 92L, flow_end = 480L)
  flag <- seq_len(500L) %in% 110:115
  r <- split_responses(ev, s$rain, s$flow, dt = 1, tr_h = 6, qmed = 2, flow_flag = flag,
                       flow_interpolated = flag)
  expect_gt(r$flow_flagged_fraction, 0)
  expect_equal(r$flow_flagged_fraction, r$flow_interpolated_fraction)
  expect_false(r$excluded)
  expect_equal(attr(r, "provenance")$inputs$flow_interpolated, TRUE)
})

test_that("the example episode gives two responses, one subpeak and a truncated recession", {
  d <- example_response_series()
  r <- split_responses(d$events, d$rain, d$flow, d$time, dt = d$dt, tr_h = d$tr_h, qmed = d$qmed)
  expect_equal(nrow(r), 2L)
  expect_equal(nrow(attr(r, "subpeaks")), 1L)
  expect_true(any(r$recession_truncated))
  expect_equal(r$storm_group_id, c("E1-G1", "E1-G2"))
})

# Integration with the package's own DMCA-ESR on a synthetic catchment
test_that("responses from find_events() keep its episodes and obey the invariants", {
  river <- synthetic_catchment(years = 1, dt = 1, seed = 4)
  ev <- find_events(river$forcing$rain, river$observed, river$forcing$time, dt = 1,
                    area_km2 = river$truth$area_km2)
  ev_copy <- ev
  qmed <- unname(stats::quantile(river$observed, 0.999))
  r <- split_responses(ev, river$forcing$rain, river$observed, river$forcing$time, qmed = qmed / 2,
                       area_km2 = river$truth$area_km2)
  expect_identical(ev, ev_copy)
  expect_true(all(r$episode_id %in% ev$event))
  expect_equal(attr(r, "provenance")$tr_hours, attr(ev, "response")$response_h)
  ok <- r[!is.na(r$principal_peak_time_row), ]
  expect_false(anyDuplicated(ok$principal_peak_time_row) > 0)
  expect_true(all(ok$evaluation_end_row >= ok$principal_peak_time_row, na.rm = TRUE))
  expect_true(all(ok$response_start_row <= ok$principal_peak_time_row, na.rm = TRUE))
  expect_true(all(nzchar(r$exclusion_reason[r$excluded])))
})

# ---- scoring ------------------------------------------------------------------------------------

worked <- function(shift = 2L, scale = 0.9, drop_second = FALSE) {
  d <- example_response_series()
  r <- split_responses(d$events, d$rain, d$flow, d$time, dt = d$dt, tr_h = d$tr_h, qmed = d$qmed)
  sim <- c(rep(d$flow[1L], shift), utils::head(d$flow, -shift)) * scale
  if (drop_second) sim[130:300] <- sim[130L] * 0.5
  list(d = d, r = r, sim = sim)
}

test_that("scores report peak, timing and volume errors per response", {
  w <- worked()
  s <- score_responses(w$r, w$sim, threshold = 2)
  expect_s3_class(s, "pdm_response_scores")
  expect_equal(s$responses$peak_error_pct, c(-10, -10), tolerance = 1e-6)
  expect_equal(s$responses$peak_timing_error_h, c(2, 2))
  expect_equal(s$responses$peak_timing_error_tr, c(1 / 3, 1 / 3))
  expect_true(all(s$responses$volume_bias_pct < 0))
  expect_true(all(is.finite(s$responses$nse)))
  expect_equal(s$episodes$fraction_reproduced, 1)
  expect_equal(s$episodes$missed_peaks, 0L)
  expect_equal(s$episodes$false_peaks, 0L)
  expect_true(all(s$matches$outcome == "matched"))
  expect_output(print(s), "reproduced")
})

test_that("a missed later peak is not hidden by a good main peak", {
  w <- worked(drop_second = TRUE)
  s <- score_responses(w$r, w$sim)
  expect_equal(s$responses$matched, c(TRUE, FALSE))
  expect_equal(s$episodes$fraction_reproduced, 0.5)
  expect_equal(s$episodes$missed_peaks, 1L)
  expect_false(s$episodes$all_observed_matched)
  expect_true("observed_peak_missed" %in% s$matches$outcome)
})

test_that("a simulated peak pairs with at most one observed peak, and extras are false", {
  d <- example_response_series()
  r <- split_responses(d$events, d$rain, d$flow, d$time, dt = d$dt, tr_h = d$tr_h, qmed = d$qmed)
  sim <- d$flow
  sim[300:303] <- sim[300:303] + c(2, 4, 4, 2)
  s <- score_responses(r, sim)
  expect_equal(s$episodes$false_peaks, 1L)
  expect_true("unmatched_simulated_peak" %in% s$matches$outcome)
  expect_false(anyDuplicated(stats::na.omit(s$matches$simulated_peak_row)) > 0)
  # pairing is one to one on a hand-built case
  p <- .match_peaks(c(100L, 104L), c(102L), tol = 6)
  expect_equal(nrow(p), 1L)
  expect_equal(p$obs, 1L)
})

test_that("excluded responses are not scored and say why", {
  k <- case(list(peak_a, list(t = 150L, peak = 2.7, rise = 8L, decay = 70L)), list(burst_a))
  s <- score_responses(k$r, k$flow * 0.95)
  expect_equal(s$responses$scored, c(TRUE, FALSE))
  expect_match(s$responses$not_scored_reason[2L], "unexplained")
  expect_true(is.na(s$responses$nse[2L]))
})

test_that("scoring refuses a missing or misaligned simulation", {
  w <- worked()
  expect_error(score_responses(w$r), "No simulated flow")
  expect_error(score_responses(w$r, w$sim[-1L]), "as long as")
  expect_error(score_responses(data.frame()), "split_responses")
  r2 <- split_responses(w$d$events, w$d$rain, w$d$flow, w$d$time, dt = 1, tr_h = 6, qmed = 2,
                        simulated = w$sim)
  expect_equal(score_responses(r2)$responses$peak_error_pct, c(-10, -10), tolerance = 1e-6)
})

# ---- plotting -----------------------------------------------------------------------------------

test_that("the episode plot returns its data and draws without error", {
  w <- worked()
  pd <- plot_episode(w$r, 1, draw = FALSE)
  expect_true(all(c("flow", "rain", "windows", "peaks", "subpeaks", "minima", "markers",
                    "labels") %in% names(pd)))
  expect_setequal(unique(pd$windows$kind), c("dmca_flow", "dmca_rain", "evaluation", "extended",
                                              "truncated_recession", "rain_attribution"))
  expect_equal(nrow(pd$subpeaks), 1L)
  expect_equal(nrow(pd$peaks), 2L)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  expect_no_error(plot_episode(w$r, 1, simulated = w$sim))
  expect_no_error(plot(w$r))
  expect_error(plot_episode(w$r, 99), "episode must be one of")
  expect_error(plot_episode(data.frame()), "split_responses")
  k <- case(list(peak_a), list(burst_a), time = FALSE)
  expect_no_error(plot_episode(k$r))
})

# Every value one kind of mark draws, across the layers that hold a legend label
labelled <- function(g, label) {
  rows <- lapply(g$layers, function(l) {
    d <- l$data
    if (is.data.frame(d) && "label" %in% names(d)) {
      d[d$label == label, intersect(names(d), c("x", "y"))]
    }
  })
  do.call(rbind, rows[vapply(rows, function(d) !is.null(d) && nrow(d) > 0L, NA)])
}

test_that("autoplot() draws the same episode as plot()", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  w <- worked()
  pd <- plot_episode(w$r, 1, simulated = w$sim, draw = FALSE)
  g <- ggplot2::autoplot(w$r, simulated = w$sim)
  expect_s3_class(g, "ggplot")
  expect_equal(g$labels$title, "DMCA episode 1: 2 flood response(s)")
  expect_equal(labelled(g, "Observed")$y, pd$flow$observed)
  expect_equal(labelled(g, "Simulated")$y, pd$flow$simulated)
  expect_equal(labelled(g, "Principal peak")$y, pd$peaks$flow)
  expect_equal(labelled(g, "Internal subpeak")$y, pd$subpeaks$flow)
  expect_silent(ggplot2::ggplotGrob(g))
  # No simulated flow, no times, an excluded response, and gaps in the rain and the flow.
  expect_null(labelled(ggplot2::autoplot(w$r), "Simulated"))
  k <- case(list(peak_a, list(t = 150L, peak = 2.7, rise = 8L, decay = 70L)), list(burst_a),
            time = FALSE)
  g <- ggplot2::autoplot(k$r, main = "Mine")
  expect_silent(ggplot2::ggplotGrob(g))
  expect_match(g$labels$subtitle, "dotted if left out")
  expect_equal(g$labels$title, "Mine")
  r <- w$r
  series <- attr(r, "series")
  series$flow[40:42] <- NA
  series$rain[45] <- NA
  attr(r, "series") <- series
  expect_silent(ggplot2::ggplotGrob(ggplot2::autoplot(r)))
  expect_error(ggplot2::autoplot(w$r, episode = 99), "episode must be one of")
})

test_that("a series plot shades DMCA episodes and response windows and marks the peaks", {
  d <- example_response_series()
  r <- split_responses(d$events, d$rain, d$flow, d$time, dt = d$dt, tr_h = d$tr_h, qmed = d$qmed)
  s <- pdm_series(d$flow * 0.9, d$flow, d$rain, d$time, dt = 1, responses = r)
  spec <- .series_spec(s, "hydrograph", NULL)
  expect_setequal(unique(spec$bands$label), c("DMCA episode", "Flood response"))
  expect_equal(sum(spec$bands$label == "Flood response"), 2L)
  expect_equal(sum(spec$series$label == "Principal peak"), 2L)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  expect_no_error(plot(s))
  expect_error(pdm_series(d$flow, responses = data.frame()), "split_responses")
  expect_error(pdm_series(d$flow[-1L], responses = r), "as long as simulated")
  # without responses the plot is as it was
  expect_null(.series_spec(pdm_series(d$flow, d$flow), "hydrograph", NULL)$bands)
})
