# Regression tests from the scientific and numerical review of the flood_response objective: the
# edge-peak match, the log-ratio response below zero, the diagnostics that tell a late response
# from an absent one and a later peak's own rise from its event's, the options for the false
# component, the timing loss and the weighting of split events, and the facts the objective
# promises about what stays fixed during a search. Every case is built by hand, so each value can
# be worked out on paper. The R reference and the compiled kernel are compared throughout.

# The hand-built hydrographs and catalogues are those of test-flood-response.R.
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

both_ways <- function(code) {
  code <- substitute(code)
  env <- parent.frame()
  out <- list()
  for (native in c(FALSE, TRUE)) {
    old <- options(reach.hydro.flood_native = native)
    out[[as.character(native)]] <- eval(code, env)
    options(old)
  }
  out
}

# ---- the edge peak: a perfect simulation has zero loss -----------------------------------------

test_that("a perfect simulation scores zero when the observed peak is on the window's edge", {
  base <- fr_flow(peaks = list(c(100, 80), c(250, 40)))
  flat <- base
  flat[98:103] <- max(base[98:103])
  cases <- list(
    "event starts at its peak" = list(base, list(c(100, 180), c(244, 330))),
    "flat top starts the window" = list(flat, list(c(98, 180), c(244, 330))),
    "flat top inside the window" = list(flat, list(c(94, 180), c(244, 330))),
    "event cut at its peak" = list(base, list(c(94, 100), c(244, 330)))
  )
  for (nm in names(cases)) {
    cat <- fr_cat(cases[[nm]][[1]], cases[[nm]][[2]], list(profile = "full"))
    res <- both_ways(.flood_response_objective(cat)$terms(cases[[nm]][[1]]))
    for (r in res) expect_equal(unname(r), rep(0, 6), info = nm)
  }
})

test_that("a perfect simulation scores zero on random hydrographs, with edge peaks, plateaus and gaps", {
  set.seed(5)
  checked <- 0L
  for (k in 1:60) {
    np <- sample(1:3, 1)
    pk <- lapply(seq_len(np), function(i) {
      c(60 + (i - 1) * sample(25:50, 1) + sample(0:5, 1), stats::runif(1, 30, 120))
    })
    q <- fr_flow(n = 420, base = stats::runif(1, 5, 30), peaks = pk, rise = sample(2:8, 1),
                 fall = stats::runif(1, 6, 20))
    if (stats::runif(1) < 0.4) {
      j <- which.max(q)
      q[j:(j + sample(1:4, 1))] <- q[j]
    }
    gap <- NULL
    if (stats::runif(1) < 0.3) {
      gap <- sample(40:300, 3)
      q[gap] <- NA
    }
    start <- min(max(pk[[1]][1] - sample(0:8, 1), 12), pk[[1]][1])
    spans <- list(c(start, pk[[np]][1] + sample(40:90, 1)))
    cat <- tryCatch(fr_cat(q, spans, list(profile = "full")), error = function(e) NULL)
    if (is.null(cat)) next
    sim <- if (anyNA(q)) stats::approx(seq_along(q), q, seq_along(q), rule = 2)$y else q
    res <- both_ways(.flood_response_objective(cat)$terms(sim))
    for (r in res) {
      if (is.null(r)) next
      expect_lt(max(abs(r)), 1e-9)
      checked <- checked + 1L
    }
  }
  expect_gt(checked, 80L)
})

test_that(".flood_sim_peak counts an edge maximum only where it is allowed", {
  expect_identical(.flood_sim_peak(c(5, 3, 1)), NA_integer_)
  expect_identical(.flood_sim_peak(c(5, 3, 1), edge = c(TRUE, FALSE)), 1L)
  expect_identical(.flood_sim_peak(c(1, 3, 5), edge = c(TRUE, FALSE)), NA_integer_)
  expect_identical(.flood_sim_peak(c(1, 3, 5), edge = c(FALSE, TRUE)), 3L)
  # A flat top at the edge counts at its first step; a window of one run has no maximum.
  expect_identical(.flood_sim_peak(c(1, 4, 4, 2), edge = c(FALSE, FALSE)), 2L)
  expect_identical(.flood_sim_peak(c(4, 4, 2), edge = c(TRUE, FALSE)), 1L)
  expect_identical(.flood_sim_peak(c(2, 2, 2), edge = c(TRUE, TRUE)), NA_integer_)
  # The highest allowed maximum wins, not the highest value.
  expect_identical(.flood_sim_peak(c(1, 3, 1, 9), edge = c(FALSE, FALSE)), 2L)
  expect_identical(.flood_sim_peak(c(1, 3, 1, 9), edge = c(FALSE, TRUE)), 4L)
  # The edge flags come from the observed peak's own run.
  expect_identical(.flood_edge_flags(c(9, 9, 5, 2), 1L), c(TRUE, FALSE))
  expect_identical(.flood_edge_flags(c(2, 5, 9, 9), 3L), c(FALSE, TRUE))
  expect_identical(.flood_edge_flags(c(2, 9, 5), 2L), c(FALSE, FALSE))
  expect_identical(.flood_edge_flags(c(NA, 9, 5), 2L), c(FALSE, FALSE))
})

# ---- the log-ratio response below zero ---------------------------------------------------------

test_that("the log-ratio response keeps its values above zero and tells a negative rise apart", {
  eps <- 0.5
  obs <- 80
  legacy <- function(r) log((max(r, 0) + eps) / (obs + eps))
  for (r in c(0, 0.3, 5, 40, 80, 200)) {
    expect_equal(.flood_log_rise(r, obs, eps), legacy(r), tolerance = 1e-12)
  }
  # Below zero the curve goes on falling: a deeper dip is a worse response.
  v <- vapply(c(0, -1, -5, -20, -80), .flood_log_rise, numeric(1), rise_obs = obs, eps = eps)
  expect_true(all(diff(v) < 0))
  # It is smooth at zero: the slopes either side agree.
  h <- 1e-6
  right <- (.flood_log_rise(h, obs, eps) - .flood_log_rise(0, obs, eps)) / h
  left <- (.flood_log_rise(0, obs, eps) - .flood_log_rise(-h, obs, eps)) / h
  expect_equal(left, right, tolerance = 1e-4)
  expect_equal(right, 1 / eps, tolerance = 1e-4)
})

test_that("a simulated peak below its baseline scores worse than no rise, in R and compiled", {
  d <- fr_two()
  settings <- list(profile = "full", response = "log_ratio")
  cat <- fr_cat(d$q, d$spans, settings)
  dip <- function(depth) {
    # A bump 'depth' below the flat level before it: an interior maximum under the baseline.
    s <- rep(20, 400)
    s[94:186] <- 20 - depth + 5 * exp(-((94:186 - 120) / 10)^2)
    s
  }
  loss <- function(depth) {
    res <- both_ways(.flood_response_objective(cat)$terms(dip(depth))[["response"]])
    expect_equal(res[[1]], res[[2]], tolerance = 1e-10)
    res[[1]]
  }
  # A mixed window keeps the baseline at 20 but the peak below it by 'depth' - 5 or more.
  expect_gt(loss(15), loss(5))
  expect_gt(loss(40), loss(15))
})

# ---- a late response is not an absent one, and a later peak has its own rise -------------------

test_that("the diagnostics keep the window maximum, the matched peak and why there is none", {
  d <- fr_two()
  cat <- fr_cat(d$q, d$spans, list(profile = "full"))
  shift <- function(q, k) c(rep(q[1], k), q[seq_len(length(q) - k)])
  first <- function(sim) {
    dg <- .flood_diagnose(cat, sim)
    dg[dg$quality_status == "ok", ][1, ]
  }
  matched <- first(d$q)
  expect_identical(matched$match_status, "matched")
  expect_equal(matched$simulated_matched_peak, matched$simulated_peak)
  expect_equal(matched$simulated_window_max, 100)
  late <- first(shift(d$q, 90))
  absent <- first(rep(20, 400))
  falling <- first(c(rep(20, 93), seq(100, 20, length.out = 307)))
  expect_identical(late$match_status, "late")
  expect_identical(absent$match_status, "flat")
  expect_identical(falling$match_status, "early")
  expect_false(late$matched)
  expect_true(is.na(late$simulated_matched_peak))
  # The window maximum separates the late response from the absent one...
  expect_gt(late$simulated_window_max, 40)
  expect_equal(absent$simulated_window_max, 20)
  # ...and the loss does not: a response with no peak in its window scores as no response. That
  # is a design choice (a response never peaks 'for' this peak outside its window), kept.
  expect_equal(late$loss_peak, absent$loss_peak)
  expect_equal(late$loss_timing, absent$loss_timing)
})

test_that("a later peak of a multi-peaked event has its own incremental response", {
  q <- fr_flow(peaks = list(c(100, 80), c(135, 30)), rise = 6, fall = 14)
  cat <- fr_cat(q, list(c(94, 230)), list(profile = "full", peaks = list(prominence = 0.05)))
  expect_identical(cat$table$parent_event_id, c(1L, 1L))
  dg <- .flood_diagnose(cat, q)
  dg <- dg[order(dg$observed_peak_index), ]
  trough <- min(q[100:135])
  # The first peak's local baseline is the event's; the second's is the trough before it.
  expect_equal(dg$local_baseline_observed[1], dg$observed_baseline[1])
  expect_equal(dg$local_baseline_observed[2], q[dg$peak_window_start_index[2] - 1L])
  expect_equal(dg$local_baseline_observed[2], trough, tolerance = 0.2)
  expect_lt(dg$local_rise_observed[2], dg$observed_peak_rise[2])
  # A perfect simulation has a local response ratio of one on both.
  expect_equal(dg$local_response_ratio, c(1, 1))
  expect_equal(dg$local_rise_simulated, dg$local_rise_observed)
  # A simulation that holds the second peak's total rise but not its increment is caught by the
  # local diagnostic and not by the event's: it lifts the trough, keeping the peak.
  sim <- q
  sim[101:134] <- pmax(q[101:134], max(q[135:136]) * 0.97)
  d2 <- .flood_diagnose(cat, sim)
  d2 <- d2[order(d2$observed_peak_index), ]
  expect_gt(d2$response_ratio[2], 0.9)
  expect_lt(d2$local_response_ratio[2], 0.6)
})

# ---- the false component -----------------------------------------------------------------------

false_record <- function(n) {
  q <- c(fr_flow(peaks = list(c(100, 80), c(250, 40))), rep(20, n - 400))
  cat <- fr_cat(q, list(c(94, 180), c(244, 330)),
                list(profile = "full", false_basis = "mean"))
  s <- q
  s[360:365] <- 90
  list(q = q, s = s, cat = cat)
}

test_that("the default false loss is the mean, and it shrinks with the record", {
  a <- false_record(400)
  b <- false_record(40000)
  marker <- a$cat$false$marker
  excess <- pmax(a$s[a$cat$false$rows] - marker, 0) / marker
  expect_equal(.flood_false_loss(a$cat, a$s), mean(excess^2))
  expect_lt(.flood_false_loss(b$cat, b$s), 0.01 * .flood_false_loss(a$cat, a$s))
})

test_that("the reference and episode bases do not depend on the length of the record", {
  for (basis in c("reference", "episode")) {
    losses <- vapply(c(400, 4000, 40000), function(n) {
      x <- false_record(n)
      x$cat$settings$false_basis <- basis
      .flood_false_loss(x$cat, x$s)
    }, numeric(1))
    expect_equal(losses[2], losses[1], tolerance = 1e-12, info = basis)
    expect_equal(losses[3], losses[1], tolerance = 1e-12, info = basis)
    expect_gt(losses[1], 0.05)
  }
  x <- false_record(400)
  marker <- x$cat$false$marker
  e <- (90 - marker) / marker
  x$cat$settings$false_basis <- "reference"
  expect_equal(.flood_false_loss(x$cat, x$s), 6 * e^2 / 168)
  x$cat$settings$false_basis <- "episode"
  expect_equal(.flood_false_loss(x$cat, x$s), e^2 / 2)
  # Two separate false floods are two episodes; one longer flood is one.
  s2 <- x$s
  s2[380:383] <- 60
  e2 <- (60 - marker) / marker
  expect_equal(.flood_false_loss(x$cat, s2), (e^2 + e2^2) / 2)
  s3 <- x$s
  s3[366:372] <- 90
  expect_equal(.flood_false_loss(x$cat, s3), e^2 / 2)
  expect_identical(.flood_false_loss(x$cat, x$q), 0)
})

test_that("the false basis is a checked setting with the legacy value as its default", {
  expect_identical(.flood_settings()$false_basis, "mean")
  expect_error(.flood_settings(list(false_basis = "total")), "false_basis")
  expect_error(.flood_settings(list(false_reference_hours = 0)), "false_reference_hours")
})

# ---- the timing loss ---------------------------------------------------------------------------

test_that("the capped and Huber timing penalties are the same inside the cap", {
  for (e in c(0, 0.5, -1.5, 3)) {
    expect_equal(.flood_timing_pen(e, 3, "squared", "capped", 12),
                 .flood_timing_pen(e, 3, "squared", "huber", 12))
  }
  expect_equal(.flood_timing_pen(5, 3, "squared", "capped", 12), 9)
  expect_equal(.flood_timing_pen(5, 3, "squared", "huber", 12), 9 + 2 * 3 * 2)
  expect_equal(.flood_timing_pen(-40, 3, "squared", "huber", 12), 9 + 2 * 3 * 9)
  expect_equal(.flood_timing_pen(-40, 3, "absolute", "huber", 12), 12)
  expect_equal(.flood_timing_pen(7, 3, "absolute", "capped", 12), 3)
  # The Huber penalty is increasing, continuous at the cap (value and slope), and bounded.
  grid <- seq(0, 20, by = 0.25)
  v <- vapply(grid, .flood_timing_pen, numeric(1), cap = 3, form = "squared", kind = "huber",
              outer = 12)
  expect_true(all(diff(v) >= 0))
  expect_equal(max(v), 63)
  h <- 1e-6
  slope <- function(at) (.flood_timing_pen(at + h, 3, "squared", "huber", 12) -
                           .flood_timing_pen(at, 3, "squared", "huber", 12)) / h
  expect_equal(slope(3 - 1e-3), slope(3 + 1e-3), tolerance = 1e-2)
})

test_that("a Huber timing loss still has a gradient where the capped one is flat", {
  d <- fr_two()
  t <- seq_along(d$q)
  shifted <- function(k) stats::approx(t, d$q, t - k, rule = 2)$y
  score <- function(timing_loss) {
    obj <- .flood_response_objective(fr_cat(d$q, d$spans, list(
      component_weights = c(timing = 1), peaks = list(timing_loss = timing_loss))))
    function(k) obj$score(shifted(k))
  }
  capped <- score("capped")
  huber <- score("huber")
  # Response time 6 h: the cap is 18 steps. Beyond it the capped loss does not move.
  expect_equal(capped(24), capped(36))
  expect_gt(huber(36), huber(24))
  expect_gt(huber(24), huber(18))
  # The default is the capped loss, unchanged.
  expect_equal(score("capped")(10), .flood_response_objective(
    fr_cat(d$q, d$spans, list(component_weights = c(timing = 1))))$score(shifted(10)))
})

test_that("a response with no peak is as late as the window allows under the Huber timing", {
  d <- fr_two()
  obj <- function(kind) {
    .flood_response_objective(fr_cat(d$q, d$spans, list(
      component_weights = c(timing = 1), peaks = list(timing_loss = kind))))
  }
  flat <- rep(20, 400)
  cat <- obj("huber")$catalogue
  w <- cat$windows[[1]]$peak
  worst <- max(abs(range(w) - cat$table$observed_peak_index[1])) / 6
  big <- .flood_timing_pen(worst, 3, "squared", "huber", 12)
  one <- cat$table$event_weight[1]
  res <- both_ways(obj("huber")$terms(flat)[["timing"]])
  expect_equal(res[[1]], res[[2]], tolerance = 1e-12)
  expect_gte(res[[1]], one * big - 1e-9)
  # No matched peak can be later than that: it never scores worse than a missing one.
  late <- c(rep(20, 99), d$q[1:301])
  expect_lte(obj("huber")$terms(late)[["timing"]], res[[1]] + 1e-9)
})

test_that("the compiled kernel follows the R reference for every timing and form", {
  d <- fr_two()
  set.seed(2)
  for (kind in c("capped", "huber")) for (form in c("squared", "absolute")) {
    cat <- fr_cat(d$q, d$spans, list(profile = "full", loss_form = form,
                                     peaks = list(timing_loss = kind, timing_cap_outer = 9)))
    for (k in c(0, 4, 20, 45, 90)) {
      s <- c(rep(d$q[1], k), d$q[seq_len(400 - k)]) * stats::runif(1, 0.7, 1.3)
      res <- both_ways(.flood_response_objective(cat)$terms(s))
      expect_equal(res[[1]], res[[2]], tolerance = 1e-10, info = paste(kind, form, k))
    }
  }
})

# ---- weighting of split events -----------------------------------------------------------------

test_that("a parent event counts once under the episode unit, and per peak by default", {
  q <- fr_flow(peaks = list(c(80, 60), c(105, 35), c(130, 30), c(155, 25), c(300, 50)),
               rise = 6, fall = 10)
  spans <- list(c(74, 240), c(294, 380))
  peak_cat <- fr_cat(q, spans, list(peaks = list(prominence = 0.02), min_class_events = 1))
  ok <- peak_cat$table$quality_status == "ok"
  n_per_parent <- table(peak_cat$table$parent_event_id[ok])
  expect_gt(max(n_per_parent), 1L)
  w_peak <- tapply(peak_cat$table$event_weight[ok], peak_cat$table$parent_event_id[ok], sum)
  epi_cat <- fr_cat(q, spans, list(peaks = list(prominence = 0.02), min_class_events = 1,
                                   event_unit = "episode"))
  w_epi <- tapply(epi_cat$table$event_weight[ok], epi_cat$table$parent_event_id[ok], sum)
  expect_equal(sum(epi_cat$table$event_weight), 1)
  expect_equal(sum(peak_cat$table$event_weight), 1)
  # By peak, the split event takes a share in proportion to its peaks; by episode, one each
  # within its class (here the two parents share a class or split by class weight).
  expect_gt(w_peak[["1"]], w_peak[["2"]])
  within <- epi_cat$table$event_weight[ok & epi_cat$table$parent_event_id == 1]
  expect_equal(length(unique(round(within, 12))), 1L)
  expect_equal(unname(w_epi[["1"]]), sum(within))
  expect_identical(.flood_settings()$event_unit, "peak")
})

# ---- what stays fixed during a search ----------------------------------------------------------

test_that("the catalogue, scales, classes and weights do not move while a search scores simulations", {
  d <- fr_two()
  band <- data.frame(lower = rep(-0.1, 400), upper = rep(0.1, 400))
  mask <- rep(TRUE, 400)
  mask[120:125] <- FALSE
  for (scale in c("tolerance", "reference")) {
    cat <- fr_prep(fr_events(d$spans), NULL, d$q, warmup = 10, dt = 1, screen = NULL,
                   settings = list(classification = list(method = "qmed", qmed = 50),
                                   profile = "full", peak_band = "soft", scale = scale),
                   band = band, mask = mask)
    obj <- .flood_response_objective(cat, reference = if (scale == "reference") d$q * 1.1)
    frozen <- list(cat = obj$catalogue, scales = obj$scales, weights = obj$weights,
                   boundaries = obj$catalogue$boundaries, table = obj$catalogue$table,
                   mask = obj$catalogue$mask, windows = obj$catalogue$windows)
    set.seed(3)
    before <- obj$score(d$q * 1.2)
    for (i in 1:25) obj$score(d$q * stats::runif(1, 0.3, 2) + stats::rnorm(400))
    expect_identical(obj$score(d$q * 1.2), before)
    expect_identical(obj$catalogue, frozen$cat)
    expect_identical(obj$scales, frozen$scales)
    expect_identical(obj$weights, frozen$weights)
    expect_identical(obj$catalogue$boundaries, frozen$boundaries)
    expect_identical(obj$catalogue$table, frozen$table)
    expect_identical(obj$catalogue$mask, frozen$mask)
    expect_identical(obj$catalogue$windows, frozen$windows)
  }
})

test_that("the objective holds no state and never reaches into the global environment", {
  read <- function(f) {
    path <- testthat::test_path("..", "..", "R", f)
    if (file.exists(path)) sub("#.*$", "", readLines(path)) else character(0)
  }
  objective <- read("flood_response_objective.R")
  prepare <- read("flood_response_prepare.R")
  skip_if(!length(objective) || !length(prepare), "package sources are not available")
  # The scoring file never assigns outside its own frames; the preparation file does so once,
  # in the local helper that pools sparse classes, which keeps no state between calls.
  expect_false(any(grepl("<<-", objective, fixed = TRUE)))
  expect_identical(sum(grepl("<<-", prepare, fixed = TRUE)), 1L)
  expect_false(any(grepl("assign\\(|\\.GlobalEnv|options\\(", c(objective, prepare))))
})

test_that("the rating band moves only the peak loss, and only when it is asked for", {
  d <- fr_two()
  band <- data.frame(lower = rep(-0.2, 400), upper = rep(0.2, 400))
  plain <- fr_cat(d$q, d$spans, list(profile = "full"))
  soft <- fr_prep(fr_events(d$spans), NULL, d$q, warmup = 10, dt = 1, screen = NULL,
                  settings = list(classification = list(method = "qmed", qmed = 50),
                                  profile = "full", peak_band = "soft"), band = band)
  s <- d$q * 1.15
  a <- .flood_response_objective(plain)$terms(s)
  b <- .flood_response_objective(soft)$terms(s)
  expect_equal(a[c("response", "timing", "shape", "volume")],
               b[c("response", "timing", "shape", "volume")])
  expect_lt(b[["peak"]], a[["peak"]])
})

# ---- independent mathematical cases ------------------------------------------------------------

test_that("the component losses match an independent calculation, in R and compiled", {
  d <- fr_two()
  cat <- fr_cat(d$q, d$spans, list(profile = "full", response = "relative"))
  f <- 1.3
  # A simulation with the right shape and timing whose excess over its baseline is f times
  # the observed excess, on the observed baseline.
  q <- d$q
  base <- 20
  sim <- base + f * (q - base)
  t <- cat$table
  ok <- which(t$quality_status == "ok")
  expected <- t(vapply(ok, function(r) {
    w <- cat$windows[[as.character(t$event_id[r])]]
    obs_base <- t$observed_baseline[r]
    rise <- t$observed_peak_rise[r]
    pk <- t$observed_peak[r]
    sim_peak <- base + f * (pk - base)
    sim_base <- base + f * (obs_base - base)
    shape <- mean((((sim[w$shape] - sim_base) - (q[w$shape] - obs_base)) / rise)^2)
    total_obs <- sum(q[w$volume])
    vol <- (sum(sim[w$volume]) - total_obs) / max(total_obs, 1e-12)
    c(response = ((f - 1) * rise / rise)^2, peak = ((sim_peak - pk) / pk)^2, timing = 0,
      shape = shape, volume = vol^2)
  }, numeric(5)))
  raw <- both_ways({
    obj <- .flood_response_objective(cat)
    .flood_raw(obj$catalogue, sim)
  })
  weights <- t$event_weight[ok]
  want <- colSums(weights * expected)
  for (r in raw) expect_equal(unname(r[c("response", "peak", "timing", "shape", "volume")]),
                              unname(want), tolerance = 1e-9)
})

test_that("each pathological case gives the same answer from R and from the compiled kernel", {
  d <- fr_two()
  cat <- fr_cat(d$q, d$spans, list(profile = "full", response = "log_ratio",
                                   peaks = list(timing_loss = "huber")))
  t <- seq_along(d$q)
  cases <- list(
    perfect = d$q,
    flat = rep(20, 400),
    scaled_up = 20 + 3 * (d$q - 20),
    scaled_down = 20 + 0.05 * (d$q - 20),
    below_baseline = d$q - 60,
    inverted = 20 - (d$q - 20) * 0.3,
    late = stats::approx(t, d$q, t - 40, rule = 2)$y,
    early = stats::approx(t, d$q, t + 15, rule = 2)$y,
    monotone_up = seq(20, 120, length.out = 400),
    monotone_down = seq(120, 20, length.out = 400),
    plateau = pmin(d$q, 60),
    false_flood = replace(d$q, 360:365, 90)
  )
  for (nm in names(cases)) {
    res <- both_ways(.flood_response_objective(cat)$terms(cases[[nm]]))
    expect_equal(res[[1]], res[[2]], tolerance = 1e-9, info = nm)
    expect_true(all(is.finite(res[[1]])), info = nm)
    expect_true(all(res[[1]] >= 0), info = nm)
  }
})
