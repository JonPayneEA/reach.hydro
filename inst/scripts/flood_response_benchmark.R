# Flood-response calibration against the existing routes, on one catchment, with the validation
# held apart. The package's own tests use synthetic hydrographs only; this is how to find out
# whether the objective helps on a real record. Nothing in it is tuned to a catchment.
#
# Usage (from R):
#   source(system.file("scripts", "flood_response_benchmark.R", package = "reach.hydro"))
#   out <- flood_response_benchmark(
#     data = "catchment.csv",          # columns time, rain, pet, flow (hourly, UTC)
#     area_km2 = 123, calibration = c("2010-10-01", "2014-09-30 23:00"),
#     validation = c("2014-10-01", "2017-09-30 23:00"), budget = 300)
#   print(out$table)                    # one row per route and window
#   utils::write.csv(out$table, "benchmark.csv", row.names = FALSE)
#
# Four routes are fitted on the calibration window only: `continuous` (volume, fast response and
# polish on NSE), `events` (the existing events stage), `flood` (the flood-response stage) and
# `flood+refine` (adds the constrained refinement). Every route is scored in both windows by
# flood_diagnostics() on the class boundaries the flood route froze from the calibration window,
# so the numbers are on one footing, with NSE and the volume bias beside them. A fit that wins on
# the calibration window and loses on the validation one is over-fitted: look at the gap first.
#
# What to read: median absolute timing error (hours), median response ratio (1 is right),
# composite flood loss, NSE, volume bias. Do not read the composite across the two windows as a
# skill score: its scales are fixed, but a window with fewer floods is a noisier test.

flood_response_benchmark <- function(data, area_km2, calibration, validation, budget = 300L,
                                     warmup_hours = 24 * 30, td_max = 6, seed = 1L,
                                     flood_settings = list(), dt_hours = 1) {
  suppressMessages(library(reach.hydro))
  d <- if (is.character(data)) utils::read.csv(data, stringsAsFactors = FALSE) else data
  d$time <- as.POSIXct(d$time, tz = "UTC")
  win <- function(w) d$time >= as.POSIXct(w[1], tz = "UTC") & d$time <= as.POSIXct(w[2], tz = "UTC")
  cal <- d[win(calibration), ]
  val <- d[win(validation), ]
  stopifnot(nrow(cal) > 24 * 365, nrow(val) > 24 * 90)
  warmup <- as.integer(warmup_hours / dt_hours)
  start <- pdm_presets("standard")
  start$area_km2 <- area_km2
  start$dt <- dt_hours
  forcing <- function(x) x[c("time", "rain", "pet")]
  routes <- list(
    continuous = pdm_stages(start, method = "dds", budget = budget),
    events = pdm_stages(start, events = TRUE, td_max = td_max, event_budget = budget,
                        method = "dds", budget = budget),
    flood = pdm_stages(start, flood = TRUE, flood_settings = flood_settings, td_max = td_max,
                       event_budget = budget, method = "dds", budget = budget),
    "flood+refine" = pdm_stages(start, flood = TRUE, flood_settings = flood_settings,
                                refine = TRUE, td_max = td_max, event_budget = budget,
                                method = "dds", budget = budget)
  )
  fits <- lapply(routes, function(st) {
    calibrate_staged(start, forcing(cal), cal$flow, stages = st, warmup = warmup, seed = seed,
                     method = "dds", control = list(maxit = budget))
  })
  # Class boundaries from the flood route's calibration catalogue, frozen for every score.
  last <- fits[["flood"]]$stages[[length(fits[["flood"]]$stages)]]
  freeze <- last$flood_response
  score <- function(fit, x, window) {
    dg <- flood_diagnostics(fit$config, forcing(x), x$flow, warmup = warmup, freeze = freeze)
    ev <- dg$events[dg$events$quality_status == "ok", ]
    sim <- .bench_sim(fit$config, forcing(x), x$flow)
    keep <- seq_along(sim) > warmup & is.finite(x$flow)
    data.frame(
      window = window, events = nrow(ev), composite = dg$score,
      median_abs_timing_h = stats::median(abs(ev$timing_error_h), na.rm = TRUE),
      median_response_ratio = stats::median(ev$response_ratio, na.rm = TRUE),
      nse = 1 - sum((sim[keep] - x$flow[keep])^2) / sum((x$flow[keep] - mean(x$flow[keep]))^2),
      volume_bias = sum(sim[keep]) / sum(x$flow[keep]) - 1,
      flags = paste(dg$flags$flag, collapse = ";")
    )
  }
  rows <- do.call(rbind, lapply(names(fits), function(r) {
    rbind(cbind(route = r, score(fits[[r]], cal, "calibration")),
          cbind(route = r, score(fits[[r]], val, "validation")))
  }))
  list(table = rows, fits = fits, boundaries = freeze$boundaries)
}

.bench_sim <- function(config, forcing, observed) {
  m <- reach.hydro::pdm_from_config(config)
  first <- observed[is.finite(observed)][1L]
  st <- suppressWarnings(reach.hydro::initial_state_from_flow(m, first, 0.7))
  reach.hydro::run_pdm(m, forcing, st)$output$q_m3s
}
