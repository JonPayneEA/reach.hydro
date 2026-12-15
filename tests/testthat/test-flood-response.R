# Tests for the flood_response objective: the fixed observed-event catalogue, classes and weights,
# the component losses and their scaling, and the failure modes the objective exists to expose.
# The series here are built by hand, so every expected value can be worked out on paper.

# A hydrograph on a constant baseline: each peak rises linearly over `rise` steps and recedes
# exponentially with time constant `fall`. `peaks` is a list of c(at, height).
fr_flow <- function(n = 400, base = 20, peaks = list(c(100, 80)), rise = 6, fall = 14) {
  q <- rep(base, n)
  t <- seq_len(n)
  for (p in peaks) {
    up <- t > p[1] - rise & t <= p[1]
    q[up] <- q[up] + p[2] * (1 - (p[1] - t[up]) / rise)
    down <- t > p[1]
    q[down] <- q[down] + p[2] * exp(-(t[down] - p[1]) / fall)
  }
  q
}

# Events as find_events() would give them, one flow window per row, with a response time.
fr_events <- function(spans, response_h = 6) {
  ev <- data.frame(event = seq_along(spans), flow_start = vapply(spans, `[`, 1, 1),
                   flow_end = vapply(spans, `[`, 1, 2), use = TRUE, flags = "")
  attr(ev, "response") <- list(response_h = response_h)
  ev
}

# The influence warning is tested on its own; elsewhere two-event fixtures would raise it.
fr_prep <- function(...) suppressWarnings(.flood_prepare(...))

fr_qmed <- function(qmed) list(classification = list(method = "qmed", qmed = qmed))

fr_cat <- function(observed, spans, settings = list(), ...) {
  settings$classification <- utils::modifyList(list(method = "qmed", qmed = 50),
                                               settings$classification %||% list())
  fr_prep(fr_events(spans), NULL, observed, warmup = 10, dt = 1, screen = NULL,
          settings = settings, ...)
}

fr_two <- function() {
  # Two independent floods, 80 m3/s and 40 m3/s above a 20 m3/s baseline.
  q <- fr_flow(peaks = list(c(100, 80), c(250, 40)))
  list(q = q, spans = list(c(94, 180), c(244, 330)))
}

test_that("a perfect hydrograph has zero loss in every component", {
  d <- fr_two()
  obj <- .flood_response_objective(fr_cat(d$q, d$spans))
  expect_equal(unname(obj$terms(d$q)), rep(0, 6))
  expect_equal(obj$score(d$q), 0)
})

test_that("losses are nonnegative, finite and deterministic", {
  d <- fr_two()
  obj <- .flood_response_objective(fr_cat(d$q, d$spans, list(profile = "full")))
  for (f in c(0.2, 0.7, 1.4, 3)) {
    s <- obj$score(d$q * f)
    expect_true(is.finite(s) && s >= 0)
    expect_identical(s, obj$score(d$q * f))
  }
})

test_that("a model with the right peak but no response is exposed", {
  # Observed: baseline 20, peak 100, rise 80. Simulated: baseline 95, peak 100, rise 5.
  d <- fr_two()
  sim <- 95 + (d$q - 20) * 5 / 80
  cat <- fr_cat(d$q, d$spans, list(profile = "full"))
  dg <- .flood_diagnose(cat, sim)
  first <- dg[which.max(dg$observed_peak), ]
  expect_equal(first$simulated_peak, 100)
  expect_equal(first$response_ratio, 5 / 80)
  expect_equal(first$peak_error, 0)
  expect_equal(first$loss_response, ((5 - 80) / 80)^2)
  expect_equal(first$loss_peak, 0)
  # The conventional view sees nothing wrong with the larger flood's peak, the new one does.
  expect_gt(.flood_response_objective(cat)$score(sim), 0.3)
})

test_that("the right rise on the wrong level costs the peak, not the response", {
  d <- fr_two()
  sim <- d$q + 30
  cat <- fr_cat(d$q, d$spans)
  dg <- .flood_diagnose(cat, sim)
  big <- dg[which.max(dg$observed_peak), ]
  expect_equal(big$response_ratio, 1)
  expect_equal(big$loss_response, 0)
  expect_gt(big$loss_peak, 0)
})

test_that("a constant simulation has no response and cannot escape the penalty", {
  d <- fr_two()
  cat <- fr_cat(d$q, d$spans)
  obj <- .flood_response_objective(cat)
  flat <- rep(20, length(d$q))
  dg <- .flood_diagnose(cat, flat)
  expect_false(any(dg$matched[dg$quality_status == "ok"]))
  expect_equal(dg$loss_response[dg$quality_status == "ok"], rep(1, 2))
  expect_equal(dg$loss_timing[dg$quality_status == "ok"], rep(9, 2))
  expect_gt(obj$score(flat), 0.5)
  # No favourable timing for an absent response: it costs at least a peak 3 response times late.
  late <- c(rep(20, 18), d$q)[seq_along(d$q)]
  expect_gte(obj$terms(flat)[["timing"]], obj$terms(late)[["timing"]])
})

test_that("a delayed peak is costed by response times, and capped", {
  d <- fr_two()
  cat <- fr_cat(d$q, d$spans)
  shift <- function(k) c(rep(d$q[1], k), head(d$q, -k))
  dg <- .flood_diagnose(cat, shift(3))
  big <- dg[which.max(dg$observed_peak), ]
  expect_equal(big$timing_error_h, 3)
  expect_equal(big$loss_timing, (3 / 6)^2)
  dg <- .flood_diagnose(cat, shift(40))
  expect_lte(max(dg$loss_timing, na.rm = TRUE), 9)
})

test_that("a multi-peaked event gives one row a peak and splits by the trough", {
  q <- fr_flow(peaks = list(c(100, 80), c(125, 50)), fall = 8)
  cat <- fr_cat(q, list(c(94, 190)))
  t <- cat$table
  expect_equal(nrow(t), 2)
  expect_equal(unique(t$parent_event_id), 1)
  expect_equal(sort(t$observed_peak_index), c(100, 125))
  expect_lt(t$peak_window_end_index[t$observed_peak_index == 100],
            t$peak_window_start_index[t$observed_peak_index == 125] + 1)
  # A simulation with only the first peak: the second observed peak is recorded as missed.
  sim <- fr_flow(peaks = list(c(100, 80)), fall = 8)
  dg <- .flood_diagnose(cat, sim)
  expect_equal(dg$matched[dg$observed_peak_index == 100], TRUE)
  expect_equal(dg$matched[dg$observed_peak_index == 125], FALSE)
  # One simulated peak cannot satisfy two observed ones: the windows are disjoint.
  w1 <- cat$windows[[as.character(t$event_id[t$observed_peak_index == 100])]]$peak
  w2 <- cat$windows[[as.character(t$event_id[t$observed_peak_index == 125])]]$peak
  expect_length(intersect(w1, w2), 0)
})

test_that("a small second peak inside the separation is not a separate peak", {
  q <- fr_flow(peaks = list(c(100, 80), c(104, 6)), fall = 8)
  cat <- fr_cat(q, list(c(94, 190)))
  expect_equal(nrow(cat$table), 1)
})

test_that("a flat-topped peak is placed at its first step", {
  q <- fr_flow(peaks = list(c(100, 80)))
  q[100:104] <- q[100]
  cat <- fr_cat(q, list(c(94, 180)))
  expect_equal(cat$table$observed_peak_index, 100)
  sim <- q
  expect_equal(.flood_diagnose(cat, sim)$simulated_peak_index, 100)
})

test_that("spurious simulated floods are found by the false component", {
  d <- fr_two()
  cat0 <- fr_cat(d$q, d$spans)
  with_false <- c(response = 0.4, timing = 0.25, shape = 0.2, volume = 0.15, false = 0.2)
  cat1 <- fr_cat(d$q, d$spans, list(component_weights = with_false))
  sim <- d$q + fr_flow(peaks = list(c(340, 60)), base = 0) # a flood where none was observed
  expect_equal(.flood_response_objective(cat0)$score(sim), 0)
  expect_gt(.flood_response_objective(cat1)$score(sim), 0)
  expect_equal(.flood_response_objective(cat1)$score(d$q), 0)
})

test_that("a long recession affects volume but not the shape window", {
  d <- fr_two()
  cat <- fr_cat(d$q, d$spans)
  tail <- seq(150, 180)
  sim <- d$q
  sim[tail] <- sim[tail] + 3
  terms <- .flood_response_objective(cat)$terms(sim)
  expect_equal(terms[["shape"]], 0)
  expect_gt(terms[["volume"]], 0)
})

test_that("a missing observation drops the step, and a missing prediction invalidates the score", {
  d <- fr_two()
  q <- d$q
  q[120:122] <- NA
  cat <- fr_cat(q, d$spans)
  expect_false(any(c(120, 121, 122) %in% cat$windows[[1]]$shape))
  obj <- .flood_response_objective(cat)
  expect_equal(obj$score(d$q), 0)
  bad <- d$q
  bad[100] <- NA
  expect_equal(obj$score(bad), 1e+30)
  expect_null(obj$terms(bad))
  # A non-finite step the catalogue never reads does not invalidate the candidate.
  ok <- d$q
  ok[390] <- NA
  expect_equal(obj$score(ok), 0)
})

test_that("a negative simulated rise is reported, not hidden", {
  d <- fr_two()
  cat <- fr_cat(d$q, d$spans)
  # The simulation sits at 40 before the flood and only dips and bumps to 35 near the peak.
  sim <- rep(40, length(d$q))
  sim[96:104] <- c(32, 30, 31, 33, 35, 33, 31, 32, 34)
  dg <- .flood_diagnose(cat, sim)
  first <- dg[which.max(dg$observed_peak), ]
  expect_true(first$matched)
  expect_true(first$negative_rise)
  expect_lt(first$simulated_rise, 0)
  expect_lt(first$response_ratio, 0)
  expect_equal(first$loss_response, ((first$simulated_rise - 80) / 80)^2)
})

test_that("an event with a very small rise is listed and excluded, never silently dropped", {
  q <- fr_flow(peaks = list(c(100, 80), c(250, 0.3)))
  cat <- fr_cat(q, list(c(94, 180), c(244, 330)))
  t <- cat$table
  expect_equal(nrow(t), 2)
  small <- t[t$observed_peak_index == 250, ]
  expect_equal(small$quality_status, "excluded")
  expect_match(small$exclusion_reason, "below the floor")
  expect_equal(small$event_weight, 0)
  expect_equal(sum(t$event_weight), 1)
})

test_that("events that cannot be scored are listed with the reason", {
  q <- fr_flow(peaks = list(c(100, 80), c(5, 10)))
  ev <- fr_events(list(c(94, 180), c(2, 30), c(380, 450)))
  cat <- fr_prep(ev, NULL, q, warmup = 10, dt = 1, screen = NULL, settings = fr_qmed(50))
  expect_equal(nrow(cat$table), 3)
  expect_match(cat$table$exclusion_reason[2], "warm-up")
  expect_match(cat$table$exclusion_reason[3], "end of the record")
  expect_equal(cat$table$event_weight[2:3], c(0, 0))
})

test_that("invalid events and an empty catalogue are errors", {
  q <- fr_flow()
  expect_error(fr_prep(data.frame(a = 1), NULL, q, 10, 1, screen = NULL), "find_events")
  early <- fr_events(list(c(2, 30)))
  expect_error(fr_prep(early, NULL, q, 10, 1, screen = NULL, settings = fr_qmed(50)),
               "nothing to score")
  one <- fr_events(list(c(94, 180)))
  expect_error(fr_prep(one, NULL, q, 10, 1, screen = NULL, settings = fr_qmed(-1)), "positive")
})

test_that("settings are checked", {
  expect_error(.flood_settings(list(nonsense = 1)), "Unknown")
  expect_error(.flood_settings(list(class_weights = c(small = -1))), "nonnegative")
  expect_error(.flood_settings(list(component_weights = c(response = 0))), "not all zero")
  expect_error(.flood_settings(list(tolerance = c(peak = 0))), "positive")
  expect_error(.flood_settings(list(classification = list(breaks = c(1, 1, 2)))), "increasing")
  expect_error(.flood_settings(list(profile = "other")), "profile")
  d <- fr_two()
  expect_error(fr_cat(d$q, d$spans, list(peak_band = "soft")), "needs a band")
})

test_that("the class weights aggregate as the weighted mean of class means", {
  # Peaks 100, 60, 30 and 20.01 against QMED 50: ratios 2, 1.2, 0.6 and 0.4, one in each class.
  q <- fr_flow(n = 900, peaks = list(c(100, 80), c(250, 40), c(400, 10), c(550, 0.01)))
  spans <- list(c(94, 180), c(244, 330), c(394, 480), c(544, 630))
  settings <- c(fr_qmed(50), list(min_class_events = 1L, min_rise_share = 1e-6))
  cat <- fr_prep(fr_events(spans), NULL, q, 10, 1, screen = NULL, settings = settings)
  t <- cat$table[order(cat$table$observed_peak, decreasing = TRUE), ]
  expect_equal(t$event_class, c("large", "significant", "moderate", "small"))
  expect_equal(sum(t$event_weight), 1)
  expect_equal(unname(cat$weights$effective), c(0.1, 0.2, 0.3, 0.4))
  # With one event per class each takes its class weight.
  w <- t$event_weight[order(t$observed_peak)]
  expect_equal(w, c(0.1, 0.2, 0.3, 0.4))
})

test_that("an empty class is reported, renormalised by default and an error on request", {
  d <- fr_two() # peaks 100 and 60 against QMED 50: large and significant only
  cat <- fr_cat(d$q, d$spans, list(min_class_events = 1L))
  expect_setequal(cat$weights$absent, c("small", "moderate"))
  expect_equal(cat$weights$unsupported, 0.3)
  expect_equal(sum(cat$table$event_weight), 1)
  expect_equal(sort(cat$table$event_weight), c(0.3, 0.4) / 0.7)
  expect_error(fr_cat(d$q, d$spans, list(min_class_events = 1L, missing_class_policy = "error")),
               "missing_class_policy")
  pooled <- fr_cat(d$q, d$spans, list(min_class_events = 1L,
                                      missing_class_policy = "pool_adjacent_classes"))
  expect_equal(pooled$weights$unsupported, 0)
})

test_that("a sparse class joins the next lower class and the pooling is recorded", {
  d <- fr_two()
  cat <- fr_cat(d$q, d$spans, list(min_class_events = 3L))
  expect_equal(sum(cat$table$event_weight), 1)
  expect_equal(cat$weights$ess, 1 / sum(cat$table$event_weight^2))
})

test_that("one dominant event raises a warning and is kept", {
  d <- fr_two()
  settings <- c(fr_qmed(50), list(min_class_events = 1L, influence_warn = 0.3))
  prepare <- function() {
    .flood_prepare(fr_events(d$spans), NULL, d$q, 10, 1, screen = NULL, settings = settings)
  }
  expect_warning(prepare(), "carries")
  cat <- suppressWarnings(prepare())
  expect_equal(nrow(cat$table), 2)
})

test_that("repeated quantile boundaries leave empty classes, not an error", {
  q <- round(fr_flow(n = 700, peaks = list(c(100, 40), c(250, 40), c(400, 40))), 3)
  spans <- list(c(94, 180), c(244, 330), c(394, 480))
  settings <- list(classification = list(method = "event_quantile"), min_class_events = 1L)
  cat <- fr_prep(fr_events(spans), NULL, q, 10, 1, screen = NULL, settings = settings)
  expect_equal(cat$boundaries$method, "event_quantile")
  expect_equal(length(unique(cat$boundaries$breaks)), 1)
  expect_gt(length(cat$weights$absent), 0)
})

test_that("without warning thresholds the classes are labelled as flood magnitude", {
  d <- fr_two()
  obj <- .flood_response_objective(fr_cat(d$q, d$spans))
  expect_match(obj$name, "flood magnitude, not warning")
  by_threshold <- list(classification = list(method = "threshold", thresholds = c(25, 40, 70)))
  thr <- .flood_response_objective(fr_cat(d$q, d$spans, by_threshold))
  expect_match(thr$name, "warning thresholds")
})

test_that("QMED falls back to event quantiles when the record is too short", {
  d <- fr_two()
  cat <- fr_prep(fr_events(d$spans), NULL, d$q, 10, 1, screen = NULL)
  expect_equal(cat$boundaries$method, "event_quantile")
  expect_match(cat$boundaries$note, "two complete water years")
})

test_that("QMED is estimated from the calibration record only, and recorded", {
  set.seed(2)
  n <- 24 * 365 * 4
  time <- seq(as.POSIXct("2018-10-01", tz = "UTC"), by = 3600, length.out = n)
  q <- 5 + 2 * sin(seq_len(n) / 900)^2 + stats::rexp(n, 5)
  for (k in seq(500, n - 500, by = 24 * 365 * 2 / 3)) {
    q <- q + fr_flow(n, base = 0, peaks = list(c(k, 30)))
  }
  ev <- fr_events(list(c(494, 700)))
  from_record <- list(classification = list(method = "qmed"))
  cat <- fr_prep(ev, NULL, q, 10, 1, time = time, screen = NULL, settings = from_record)
  expect_equal(cat$boundaries$method, "qmed")
  expect_equal(cat$boundaries$years, 4)
  expect_match(cat$boundaries$source, "water-year maxima")
  expect_match(cat$boundaries$note, "uncertain")
})

test_that("unit conversion leaves the relative losses unchanged", {
  d <- fr_two()
  sim <- d$q * 0.8 + 3
  by_peaks <- list(classification = list(method = "event_quantile"))
  a <- .flood_response_objective(fr_cat(d$q, d$spans, by_peaks))$terms(sim)
  b <- .flood_response_objective(fr_cat(d$q * 1000, d$spans, by_peaks))$terms(sim * 1000)
  expect_equal(a, b, tolerance = 1e-9)
})

test_that("the score does not depend on the order of the events", {
  q <- fr_flow(n = 700, peaks = list(c(100, 80), c(250, 40), c(400, 30)))
  spans <- list(c(94, 180), c(244, 330), c(394, 480))
  sim <- q * 0.85
  a <- .flood_response_objective(fr_cat(q, spans))$score(sim)
  b <- .flood_response_objective(fr_cat(q, rev(spans)))$score(sim)
  expect_equal(a, b, tolerance = 1e-12)
})

test_that("the weights and the scales are recorded and combine as stated", {
  d <- fr_two()
  cat <- fr_cat(d$q, d$spans)
  obj <- .flood_response_objective(cat)
  sim <- d$q * 0.8
  raw <- .flood_raw(cat, sim)
  expect_equal(obj$terms(sim), raw / obj$scales)
  expect_equal(obj$score(sim), sum(obj$weights * obj$terms(sim)))
  expect_equal(obj$scales[["timing"]], 1)
  expect_equal(obj$scales[["response"]], 0.25)
  expect_error(.flood_response_objective(fr_cat(d$q, d$spans, list(scale = "reference"))),
               "reference")
  ref <- .flood_response_objective(fr_cat(d$q, d$spans, list(scale = "reference")),
                                   reference = d$q * 0.5)
  expect_true(all(ref$scales > 0))
})

test_that("a fixed catalogue gives every candidate the same question", {
  d <- fr_two()
  cat <- fr_cat(d$q, d$spans)
  before <- cat$table
  obj <- .flood_response_objective(cat)
  for (f in c(0.3, 1, 2)) obj$score(d$q * f)
  expect_identical(cat$table, before)
})

test_that("masked peaks drop an event with a reason, other masked steps are left out", {
  d <- fr_two()
  mask <- rep(TRUE, length(d$q))
  mask[99:101] <- FALSE
  cat <- fr_cat(d$q, d$spans, mask = mask)
  expect_match(cat$table$exclusion_reason[cat$table$parent_event_id == 1], "peak masked")
  mask <- rep(TRUE, length(d$q))
  mask[120:125] <- FALSE
  cat <- fr_cat(d$q, d$spans, mask = mask)
  expect_false(any(120:125 %in% cat$windows[[1]]$volume))
})

test_that("a rating band is reported, and blended into the peak loss when asked", {
  d <- fr_two()
  band <- data.frame(lower = rep(-0.1, length(d$q)), upper = rep(0.1, length(d$q)))
  off <- fr_cat(d$q, d$spans, list(profile = "full"), band = band)
  soft <- fr_cat(d$q, d$spans, list(profile = "full", peak_band = "soft"), band = band)
  sim <- d$q * 1.05 # inside the band
  dg <- .flood_diagnose(off, sim)
  big <- dg[which.max(dg$observed_peak), ]
  expect_equal(big$peak_error_band, 0)
  expect_gt(abs(big$peak_error), 0)
  l_off <- .flood_diagnose(off, sim)$loss_peak
  l_soft <- .flood_diagnose(soft, sim)$loss_peak
  expect_equal(l_soft[!is.na(l_soft)], 0.25 * l_off[!is.na(l_off)])
})

test_that("the time step does not change the normalised losses", {
  # The same hydrograph sampled hourly and every 15 minutes.
  hourly <- fr_flow(n = 300, peaks = list(c(100, 80)))
  fine_t <- seq(1, 300, by = 0.25)
  fine <- stats::approx(seq_len(300), hourly, fine_t)$y
  sim_h <- hourly * 0.8
  sim_f <- fine * 0.8
  h <- fr_prep(fr_events(list(c(94, 200))), NULL, hourly, 10, 1, screen = NULL,
               settings = fr_qmed(50))
  fev <- fr_events(list(c(4 * 93 + 1, 4 * 199 + 1)))
  f <- fr_prep(fev, NULL, fine, 40, 0.25, screen = NULL, settings = fr_qmed(50))
  th <- .flood_response_objective(h)$terms(sim_h)
  tf <- .flood_response_objective(f)$terms(sim_f)
  expect_equal(th[["response"]], tf[["response"]], tolerance = 1e-6)
  expect_equal(th[["volume"]], tf[["volume"]], tolerance = 0.02)
})

test_that("the absolute form scores errors by their size, not their square", {
  d <- fr_two()
  sq <- fr_cat(d$q, d$spans, list(profile = "full"))
  ab <- fr_cat(d$q, d$spans, list(profile = "full", loss_form = "absolute"))
  sim <- d$q * 0.8
  big <- which.max(sq$table$observed_peak)
  dsq <- .flood_diagnose(sq, sim)[big, ]
  dab <- .flood_diagnose(ab, sim)[big, ]
  expect_equal(dsq$loss_peak, dsq$peak_error^2)
  expect_equal(dab$loss_peak, abs(dab$peak_error))
  expect_equal(dab$loss_response, abs(dab$rise_error))
  expect_equal(.flood_response_objective(ab)$scales[["response"]], 0.5)
  expect_equal(.flood_response_objective(sq)$scales[["response"]], 0.25)
  # A perfect hydrograph is still zero, and the name says which form scored.
  expect_equal(.flood_response_objective(ab)$score(d$q), 0)
  expect_match(.flood_response_objective(ab)$name, "absolute")
  expect_error(.flood_settings(list(loss_form = "cubic")), "loss_form")
})

test_that("the brief's relative_squared name is accepted for the relative response", {
  expect_equal(.flood_settings(list(response = "relative_squared"))$response, "relative")
})

test_that("squared and absolute forms differ in how one bad event weighs", {
  # One event is missed completely, the other is close. Squared, the miss dominates more.
  d <- fr_two()
  sim <- d$q
  sim[240:340] <- 20 + (sim[240:340] - 20) * 0.1
  sq <- .flood_response_objective(fr_cat(d$q, d$spans))$terms(sim)[["response"]]
  absolute <- fr_cat(d$q, d$spans, list(loss_form = "absolute"))
  ab <- .flood_response_objective(absolute)$terms(sim)[["response"]]
  expect_gt(sq, 0)
  expect_gt(ab, 0)
  expect_false(isTRUE(all.equal(sq, ab)))
})
