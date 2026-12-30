# ============================================================ #
# Tool:         events
# Description:  Model scores event by event, for the events reach.forcing finds
# Flode Module: reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-11-06
# Modified:     2026-11-06 - Record the check against the authors' reference code
#               2026-11-10 - independent: merge fragments of one flood (UK peak independence)
#               2026-12-26 - find_events() and response_time_dmca() moved to reach.forcing
# Tier:         1
# Inputs:       Rain (mm per step) and flow (any units; m3/s with an area for volumes)
# Outputs:      Response time; a table of events; per-event model scores
# Dependencies: stats
# ============================================================ #

#' Model scores event by event
#'
#' Scores simulated flow against observed flow within each event's flow window, as found by
#' [reach.forcing::find_events()]: how well a model reproduces the peaks, their timing and the volumes of
#' individual events, which a score over the whole record hides.
#'
#' @param events Events from [reach.forcing::find_events()].
#' @param simulated,observed Simulated and observed flow, aligned with the record the events
#'   were found in.
#' @param dt Time step, hours. By default, the step the events were found at.
#'
#' @return `events` with the observed and simulated peaks and these scores added:
#'   `peak_error` (simulated over observed peak, less one), `timing_error_h` (hours from the
#'   observed to the simulated peak within the window; positive when the model is late),
#'   `volume_error` (relative error in flow volume over the window) and `nse` (over the
#'   window). Steps with no observation are left out.
#' @examples
#' river <- synthetic_catchment(years = 2, dt = 1, seed = 1)
#' events <- reach.forcing::find_events(river$forcing$rain, river$observed, dt = 1)
#' scores <- event_scores(events, river$true_flow, river$observed)
#' summary(scores$peak_error)
#' @seealso [reach.forcing::find_events()], [batch_events()]
#' @export
event_scores <- function(events, simulated, observed, dt = attr(events, "dt") %||% 1) {
  .check(is.data.frame(events) && all(c("flow_start", "flow_end") %in% names(events)),
         "events must come from find_events()")
  .check(length(simulated) == length(observed), "simulated and observed must match in length")
  .check(!nrow(events) || max(events$flow_end) <= length(observed),
         "events run past the end of the flow series")
  # The C core (pdm_event_scores), or the R reference.
  scores <- if (.engine_wanted()) {
    windows <- cbind(events$flow_start, events$flow_end, events$flow_start, events$flow_end)
    matrix(event_scores_engine(as.double(simulated), as.double(observed), dt,
                               as.double(windows)), ncol = 6)
  } else {
    .event_scores_r(events, simulated, observed, dt)
  }
  colnames(scores) <- c("observed_peak", "simulated_peak", "peak_error", "timing_error_h",
                        "volume_error", "nse")
  out <- cbind(events, as.data.frame(scores))
  attributes(out)[c("response", "rain_min", "dt")] <- attributes(events)[c("response",
                                                                           "rain_min", "dt")]
  reach.forcing::as_events(out)
}

# The R reference for pdm_event_scores(): one row of six scores per event.
.event_scores_r <- function(events, simulated, observed, dt) {
  scores <- vapply(seq_len(nrow(events)), function(e) {
    i <- seq.int(events$flow_start[e], events$flow_end[e])
    i <- i[is.finite(observed[i]) & is.finite(simulated[i])]
    if (length(i) < 2L) return(rep(NA_real_, 6))
    o <- observed[i]
    s <- simulated[i]
    c(max(o), max(s), max(s) / max(o) - 1, (i[which.max(s)] - i[which.max(o)]) * dt,
      sum(s) / sum(o) - 1, 1 - sum((s - o)^2) / sum((o - mean(o))^2))
  }, numeric(6))
  matrix(scores, ncol = 6, byrow = TRUE)
}

#' Events and event scores across a batch
#'
#' Finds the events in every basin of a [calibrate_batch()] output, from its registered rain
#' and observed flow, and scores the candidate model on each, so model performance during
#' events can be compared across a large sample. Each basin's response time is estimated from
#' the observed and from the simulated flow, which shows whether the model responds too fast
#' or too slow.
#'
#' @param output A batch output folder.
#' @param rain_min,max_response_h Passed to [reach.forcing::find_events()].
#'
#' @return A list of two data frames. `events`: one row per event in every basin with a
#'   candidate, with `basin`, `period` (the window holding the observed peak: `calibration`,
#'   `validation`, `test`, `wettest` for a held-back wettest year, or `outside`) and the
#'   columns of [event_scores()]. Events in the test window and the held-back years are left
#'   out until [test_candidate()] has scored them. `basins`: one row per basin, with `response_observed_h`,
#'   `response_simulated_h`, the number of events, and the median absolute peak error and
#'   timing error.
#' @seealso [reach.forcing::find_events()], [event_scores()], [batch_results()]
#' @export
batch_events <- function(output, rain_min = NULL, max_response_h = 150) {
  results <- batch_results(output)
  results <- results[!is.na(results$candidate), ]
  .check(nrow(results) > 0, "No basin in this batch has a candidate yet")
  per_basin <- lapply(results$project, function(id) {
    .basin_events(.basin_project(output, id), id, rain_min, max_response_h)
  })
  list(events = do.call(rbind, lapply(per_basin, `[[`, "events")),
       basins = do.call(rbind, lapply(per_basin, `[[`, "basin")))
}

# The events of one project, scored on its candidate, with its observed and simulated
# response times.
.basin_events <- function(path, id, rain_min, max_response_h, configuration = NULL,
                          screen = NULL) {
  entries <- .read_entries(path)
  registration <- .registration(entries)
  card <- registration$scorecard
  data <- .load_registration(path, registration)
  configuration <- configuration %||% read_entry(path, read_projects(path)$candidate)$configuration
  run <- .run_registered(path, .project_info(entries), registration, configuration, data = data)
  model <- pdm_from_config(configuration)
  rain <- data$forcing$rain
  events <- find_events(rain, data$observed, run$time, model@dt, rain_min, max_response_h,
                        model@area_km2, independent = TRUE)
  if (!is.null(screen)) {
    events <- do.call(screen_events, c(list(events, data$observed), .project_screen(screen, card)))
  }
  # Events in the test window or a held-back year stay out until the test has been run.
  unseen <- events$peak_row %in% .unseen_rows(entries, registration)
  kept <- attributes(events)[c("response", "rain_min", "dt", "baseflow")]
  events <- events[!unseen, ]
  attributes(events)[names(kept)] <- kept
  scored <- event_scores(events, run$simulated, data$observed)
  held <- .held_rows(card)
  test <- if (!is.null(card$test)) .window_rows(card$test)
  validation <- if (!is.null(card$validation)) .scored_rows(card, "validation")
  period <- rep("outside", nrow(scored))
  period[scored$peak_row %in% .scored_rows(card, "calibration")] <- "calibration"
  period[scored$peak_row %in% validation] <- "validation"
  period[scored$peak_row %in% test] <- "test"
  period[scored$peak_row %in% held] <- "wettest"
  simulated_response <- suppressWarnings(response_time_dmca(rain, run$simulated, model@dt,
                                                            max_response_h))
  list(
    events = data.frame(basin = rep(id, nrow(scored)), period = period, as.data.frame(scored)),
    hidden = sum(unseen),
    basin = data.frame(
      basin = id, response_observed_h = attr(events, "response")$response_h,
      response_simulated_h = simulated_response$response_h, events = nrow(scored),
      median_abs_peak_error = stats::median(abs(scored$peak_error), na.rm = TRUE),
      median_abs_timing_error_h = stats::median(abs(scored$timing_error_h), na.rm = TRUE)
    )
  )
}

# Missing values as zeros, as the cumulative series of the published method treat them.
.zero_missing <- function(x) {
  x[!is.finite(x)] <- 0
  x
}
