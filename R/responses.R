# ============================================================ #
# Tool:         responses
# Description:  Flood-response separation inside DMCA-ESR episodes: one or more operationally
#               meaningful responses per episode, each with its own rainfall-attribution,
#               start, peak and evaluation-end boundaries, a class, a baseline, quality flags
#               and an exclusion status. The DMCA episode is kept as context and never changed
# Flode Module: reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-12-06
# Tier:         1
# Inputs:       A find_events() table; rain (mm per step) and flow (m3/s) on a regular step
# Outputs:      A pdm_responses table (response catalogue) with the subpeaks, episodes,
#               configuration, provenance and series attached
# Dependencies: stats
# ============================================================ #

.response_version <- "0.1.0-provisional"

#' Settings for flood-response separation
#'
#' The settings of [split_responses()]. **Every default is a provisional value selected for
#' structured testing. None is an established scientific constant, and none has been validated
#' across catchment types.** The values used are stored in every result.
#'
#' Lengths of time are in multiples of the DMCA response time `Tr` unless the name says hours.
#'
#' | Setting | Default | Meaning |
#' |---|---|---|
#' | `peak_threshold_method` | `"qmed_fraction"` | `"qmed_fraction"`: peaks must reach `peak_threshold_value` times QMED. `"absolute"`: peaks must reach `peak_threshold_value` m3/s |
#' | `peak_threshold_value` | 0.5 | The fraction of QMED, or the flow in m3/s |
#' | `peak_prominence` | 0.20 | Least relative prominence of a material peak |
#' | `rain_lookback_tr` | 2 | Rain is attributed to a peak from this long before it |
#' | `rain_min_depth_mm` | 1 | Least attributed rain depth that counts as new forcing |
#' | `rain_new_share` | 0.5 | Least share of the attributed rain that falls after the preceding minimum |
#' | `minimum_peak_separation_tr` | 0.5 | Peaks closer than this form one complex unless rain and a renewed rise separate them |
#' | `recovery_fraction` | 0.90 | The recession has recovered when this share of the fall from peak to baseline is made |
#' | `maximum_recession_tr` | 5 | The primary window ends no later than this after the peak |
#' | `baseline_window_tr` | 1 | The baseline is the median flow over this long before the start |
#' | `recovery_persistence_tr` | 0.25 | Recovery and a rise must hold this long |
#' | `minimum_persistence_steps` | 3 | ... and at least this many steps |
#' | `missing_data_limit` | 0.10 | Largest share of missing flow or rain tolerated |
#' | `smoothing_window_tr` | 0.10 | Smoothing window for finding peaks, in `Tr` |
#' | `maximum_smoothing_hours` | 2 | ... capped at this many hours, but never under three steps |
#' | `elevated_baseline_ratio` | 1.25 | The pre-event median over the preceding minimum above which the baseline is elevated |
#' | `exclude_unexplained` | `TRUE` | Leave unexplained responses out of automatic scoring |
#'
#' The last three settings go beyond the specification's list: they make rules it states
#' (new forcing, an elevated baseline, no scoring of what the model does not represent)
#' testable, so they are stored with the rest.
#'
#' @param ... Settings to change, by name.
#' @return A `pdm_response_config`, a named list.
#' @examples
#' response_config()
#' response_config(peak_prominence = 0.3, rain_lookback_tr = 1.5)$peak_prominence
#' @seealso [split_responses()]
#' @export
response_config <- function(...) {
  cfg <- list(
    peak_threshold_method = "qmed_fraction", peak_threshold_value = 0.5,
    peak_prominence = 0.20, rain_lookback_tr = 2, rain_min_depth_mm = 1,
    rain_new_share = 0.5, minimum_peak_separation_tr = 0.5, recovery_fraction = 0.90,
    maximum_recession_tr = 5, baseline_window_tr = 1, recovery_persistence_tr = 0.25,
    minimum_persistence_steps = 3, missing_data_limit = 0.10, smoothing_window_tr = 0.10,
    maximum_smoothing_hours = 2, elevated_baseline_ratio = 1.25, exclude_unexplained = TRUE
  )
  new <- list(...)
  if (length(new) == 1L && inherits(new[[1L]], "pdm_response_config") && is.null(names(new))) {
    new <- unclass(new[[1L]])
  }
  .check(length(new) == 0L || (!is.null(names(new)) && all(nzchar(names(new)))),
         "Settings must be named")
  unknown <- setdiff(names(new), names(cfg))
  .check(length(unknown) == 0L, paste0("Unknown response setting: ", paste(unknown, collapse = ", "),
                                       ". Settings are ", paste(names(cfg), collapse = ", ")))
  cfg[names(new)] <- new
  .check(cfg$peak_threshold_method %in% c("qmed_fraction", "absolute"),
         "peak_threshold_method must be \"qmed_fraction\" or \"absolute\"")
  positive <- c("peak_threshold_value", "peak_prominence", "rain_lookback_tr",
                "maximum_recession_tr", "baseline_window_tr", "recovery_persistence_tr",
                "smoothing_window_tr", "maximum_smoothing_hours", "elevated_baseline_ratio")
  for (nm in positive) .check(.scalar(cfg[[nm]], 0, strict = TRUE), paste(nm, "must be a positive number"))
  nonneg <- c("rain_min_depth_mm", "minimum_peak_separation_tr")
  for (nm in nonneg) .check(.scalar(cfg[[nm]], 0), paste(nm, "must be a number, zero or more"))
  for (nm in c("peak_prominence", "recovery_fraction", "rain_new_share")) {
    .check(.scalar(cfg[[nm]], 0, 1) && cfg[[nm]] > 0, paste(nm, "must lie in (0, 1]"))
  }
  .check(.scalar(cfg$missing_data_limit, 0, 1), "missing_data_limit must lie in [0, 1]")
  .check(.scalar(cfg$minimum_persistence_steps, 1) &&
           cfg$minimum_persistence_steps == round(cfg$minimum_persistence_steps),
         "minimum_persistence_steps must be a whole number of steps, at least 1")
  .check(isTRUE(cfg$exclude_unexplained) || isFALSE(cfg$exclude_unexplained),
         "exclude_unexplained must be TRUE or FALSE")
  structure(cfg, class = c("pdm_response_config", "list"))
}

#' @export
print.pdm_response_config <- function(x, ...) {
  cat("Flood-response settings (provisional defaults, not validated)\n")
  for (nm in names(x)) cat(sprintf("  %-28s %s\n", nm, format(x[[nm]])))
  invisible(x)
}

.config_string <- function(cfg) {
  paste(names(cfg), vapply(cfg, format, ""), sep = "=", collapse = ";")
}

#' Flood responses inside DMCA-ESR episodes
#'
#' **What it is for.** DMCA-ESR ([reach.forcing::find_events()]) identifies broad rainfall-runoff episodes: the
#' hydrological context of a flood. It answers *when did the catchment respond to this rain?*
#' This function answers a different, operational question: *which flood responses inside that
#' episode should a model be calibrated and verified against?* A **flood response** is that unit.
#' An episode can hold one simple response, several separately scored responses, one compound
#' storm group, internal subpeaks that do not justify a response of their own, and flow peaks
#' that no rain explains.
#'
#' **What stays as it was.** The DMCA boundaries and `Tr` are carried unchanged into every
#' output. The detection buffer of one `Tr` either side of an episode is for detection only. The
#' episode's recession stays available as the *extended diagnostic window*. The primary scoring
#' window, the *flood-evaluation window*, may end well before the episode does, and later
#' material peaks can be scored on their own.
#'
#' **The algorithm** (four principal rules, all settings in [response_config()]):
#' 1. Peaks count when they reach QMED/2 (or the absolute threshold set).
#' 2. A peak is material when its relative prominence over the trough before it is at least
#'    0.20: `(peak - trough) / (peak - baseline)` for the lower peak of the pair, or
#'    `(peak - trough) / peak` where the baseline is unusable.
#' 3. New rain is sought in the `2 * Tr` before the peak.
#' 4. The primary window ends at persistent 90% recession recovery, or `5 * Tr` after the peak,
#'    whichever comes first.
#'
#' Peaks are found on a lightly smoothed copy of the flow (`min(0.1 * Tr, 2 h)`, three steps at
#' least) and the reported peak is then recovered from the raw flow, so smoothing never alters
#' a reported flow or time. Peaks under `0.5 * Tr` apart form one complex whose highest peak is
#' principal, unless new rain with a dry gap before it and a renewed rise promote a lower peak.
#' Complexes are classed:
#'
#' - `separate_response`: material prominence, new rain after a dry gap, adequate separation, a
#'   renewed rise;
#' - `compound_response`: a material secondary peak with a clear trough, but forcing that
#'   overlaps or cannot be separated; it shares the `storm_group_id` of the response before;
#' - `unexplained_response`: a material peak with no credible rain (regulation, transfer,
#'   snowmelt, floodplain return, tributary timing or a data fault); kept and flagged;
#' - `internal_subpeak`: failed prominence or separation; listed in the subpeak table, never a
#'   response.
#'
#' A response starts at the earlier of its rain start and the last flow minimum before a
#' sustained rise, never earlier than `2 * Tr` before the peak nor before the response before
#' it ends. Where two responses meet, the window splits at the trough between them, so no two
#' windows share a principal peak.
#'
#' **Limits.** The defaults are provisional values selected for structured testing, not
#' validated across catchment types. The method is expected to be less reliable in highly
#' permeable, regulated, snow-affected or data-poor catchments, and where `Tr` is poorly
#' resolved (under three steps: flagged `low_confidence_tr`). Rain is never interpolated: gaps
#' in the rain stay `NA` and are counted. Flow is never interpolated here; if the flow you pass
#' was interpolated upstream, say so with `flow_interpolated` and the count is kept. A flag is
#' not an exclusion; the reasons for exclusion are listed in each row.
#'
#' **Manual review.** The review columns (`review_status`, `reviewed_*`, `reviewer`,
#' `review_date`, `review_reason_code`, `review_reason`) are empty. Algorithm boundaries are never
#' overwritten, so a later review step can split, merge, move, reclassify, reject rainfall
#' attribution or exclude, and the two sets of boundaries stay side by side.
#'
#' @param events A table from [reach.forcing::find_events()] (or one with its columns `event`, `rain_start`,
#'   `rain_end`, `flow_start`, `flow_end`, as row numbers into `rain` and `flow`).
#' @param rain Catchment-average rain, mm per step. Missing values stay missing.
#' @param flow Observed flow, m3/s. Missing values stay missing.
#' @param time Optional step times (POSIXct). They must be ordered, unique and regular.
#' @param dt Time step, hours. Taken from `time`, then from the events' `dt` attribute.
#' @param tr_h The DMCA response time `Tr`, hours. Taken from the events' `response` attribute.
#' @param qmed Median annual maximum flow, m3/s (see [flow_markers()]). Never invented: without
#'   it the magnitude filter is not applied and every response is flagged `qmed_missing`.
#' @param rain_flag,flow_flag Optional logical vectors, `TRUE` where the value is suspect.
#'   Counted in the evaluation window and reported; they do not change any value.
#' @param flow_interpolated Optional logical vector, `TRUE` where the flow was interpolated.
#' @param simulated Optional simulated flow, m3/s, carried for [score_responses()] and
#'   [plot_episode()].
#' @param area_km2 Optional catchment area, km2; enables the runoff-coefficient flag.
#' @param catchment Optional named list of catchment metadata. `regulated = TRUE` flags
#'   every response `regulated_or_affected`.
#' @param config A [response_config()].
#' @param verbose Print a line per episode.
#'
#' @return A `pdm_responses` data frame, one row per response, in time order, with:
#' `episode_id`, `response_id`, `storm_group_id`, `response_class`; the DMCA boundaries
#' (`dmca_rain_start`, `dmca_rain_end`, `dmca_flow_start`, `dmca_flow_end`) and `tr` (hours);
#' the **rainfall-forcing window** (`rain_start`, `rain_end`, `rain_depth`, `rain_max_intensity`,
#' `rain_centre`, `rain_peak_lag`, `rain_after_minimum_share`); the **flood-evaluation window**
#' (`response_start`, `principal_peak_time`, `evaluation_end`, `peak_flow`); the **extended
#' diagnostic window** (`response_start` to `extended_end`); `preceding_minimum_time`,
#' `preceding_minimum_flow`, `baseline_flow`, `baseline_status`, `peak_prominence`,
#' `prominence_method`, `number_internal_subpeaks`, `recession_truncated`, `end_reason`,
#' `recovery_time`, `maximum_end`, `missing_flow_fraction`, `missing_rainfall_fraction`,
#' `quality_flags`, `excluded`, `exclusion_reason`, `evidence`, `config`, `algorithm_version`,
#' the empty review columns, and `*_row` columns with the step numbers behind each time. Times
#' are step times when `time` is given, and step numbers otherwise. Attributes: `subpeaks`
#' (every peak not made a response, with the reason), `episodes` (the DMCA episodes with their
#' buffers and status), `config`, `provenance` and `series` (the inputs, for plotting and
#' scoring).
#' @examples
#' d <- example_response_series()
#' r <- split_responses(d$events, d$rain, d$flow, d$time, dt = d$dt, tr_h = d$tr_h, qmed = d$qmed)
#' r[, c("response_id", "response_class", "response_start", "principal_peak_time",
#'       "evaluation_end", "recession_truncated")]
#' attr(r, "subpeaks")[, c("subpeak_time", "subpeak_flow", "reason")]
#' @seealso [response_config()], [score_responses()], [plot_episode()], [reach.forcing::find_events()]
#' @export
split_responses <- function(events, rain, flow, time = NULL, dt = NULL, tr_h = NULL, qmed = NULL,
                            rain_flag = NULL, flow_flag = NULL, flow_interpolated = NULL,
                            simulated = NULL, area_km2 = NULL, catchment = NULL,
                            config = response_config(), verbose = FALSE) {
  if (!inherits(config, "pdm_response_config")) config <- do.call(response_config, as.list(config))
  inp <- .response_inputs(events, rain, flow, time, dt, tr_h, qmed, rain_flag, flow_flag,
                          flow_interpolated, simulated, area_km2, catchment)
  ctx <- c(inp, list(cfg = config, n = length(flow)))
  ctx$tr_steps <- inp$tr_h / inp$dt
  ctx$persist <- max(ceiling(config$recovery_persistence_tr * ctx$tr_steps),
                     config$minimum_persistence_steps)
  ctx$threshold <- if (is.null(inp$qmed) && config$peak_threshold_method == "qmed_fraction") {
    NA_real_
  } else if (config$peak_threshold_method == "qmed_fraction") {
    config$peak_threshold_value * inp$qmed
  } else config$peak_threshold_value
  ctx$smooth_w <- .smoothing_steps(ctx$tr_h, ctx$dt, config)

  ev <- inp$events
  .check(nrow(ev) > 0L, "events has no DMCA episodes")
  resp <- list()
  subs <- list()
  eps <- list()
  for (k in seq_len(nrow(ev))) {
    prev_limit <- if (k > 1L) ev$flow_end[k - 1L] + 1L else 1L
    next_limit <- if (k < nrow(ev)) ev$flow_start[k + 1L] - 1L else ctx$n
    out <- .split_episode(ev[k, ], ctx, prev_limit, next_limit)
    resp[[k]] <- out$responses
    subs[[k]] <- out$subpeaks
    eps[[k]] <- out$episode
    if (isTRUE(verbose)) {
      message(sprintf("Episode %s: %d response(s), %d subpeak(s) kept as context",
                      ev$event[k], nrow(out$responses), nrow(out$subpeaks)))
    }
  }
  resp <- do.call(rbind, resp)
  subs <- do.call(rbind, subs)
  eps <- do.call(rbind, eps)
  .assert_no_shared_peaks(resp)
  .finalise_responses(resp, subs, eps, ctx)
}

# ---- inputs ----------------------------------------------------------------------------------

.response_inputs <- function(events, rain, flow, time, dt, tr_h, qmed, rain_flag, flow_flag,
                             flow_interpolated, simulated, area_km2, catchment) {
  .check(is.data.frame(events) && all(c("event", "rain_start", "rain_end", "flow_start",
                                         "flow_end") %in% names(events)),
         "events must be a table from find_events(), with event, rain_start, rain_end, flow_start and flow_end")
  .check(is.numeric(rain) && is.numeric(flow), "rain and flow must be numeric vectors")
  n <- length(flow)
  .check(length(rain) == n, "rain and flow must have the same length; align them to a common step first")
  .check(n >= 10L, "The record is too short to separate responses")
  .check(all(is.na(flow) | is.finite(flow)), "flow must be finite or missing")
  .check(all(is.na(rain) | (is.finite(rain) & rain >= 0)), "rain must be finite and not negative, or missing")
  if (!is.null(time)) {
    .check(inherits(time, "POSIXct") && length(time) == n, "time must be POSIXct and match flow in length")
    .check(!anyNA(time), "time must not contain missing values")
    .check(!is.unsorted(time, strictly = TRUE), "time must be ordered with no duplicates")
    step <- as.numeric(diff(time), units = "hours")
    .check(max(abs(step - stats::median(step))) < 1e-6 * max(1, stats::median(step)),
           "time is irregular; rain and flow must be aligned to one regular step first")
    if (is.null(dt)) dt <- stats::median(step)
    .check(abs(stats::median(step) - dt) < 1e-6 * max(1, dt), "dt does not match the spacing of time")
  }
  dt <- dt %||% attr(events, "dt")
  .check(.scalar(dt, 0, strict = TRUE), "dt must be a positive number of hours; give dt or time")
  tr_h <- tr_h %||% attr(events, "response")$response_h
  .check(.scalar(tr_h, 0, strict = TRUE),
         "Tr must be a positive number of hours; give tr_h or use the table from find_events()")
  .check(is.null(qmed) || .scalar(qmed, 0, strict = TRUE), "qmed must be a positive flow, or NULL")
  .check(is.null(area_km2) || .scalar(area_km2, 0, strict = TRUE), "area_km2 must be positive, or NULL")
  logical_vec <- function(x, name) {
    if (is.null(x)) return(NULL)
    .check(is.logical(x) && length(x) == n && !anyNA(x), paste(name, "must be a logical vector as long as flow, with no NA"))
    x
  }
  rain_flag <- logical_vec(rain_flag, "rain_flag")
  flow_flag <- logical_vec(flow_flag, "flow_flag")
  flow_interpolated <- logical_vec(flow_interpolated, "flow_interpolated")
  if (!is.null(simulated)) {
    .check(is.numeric(simulated) && length(simulated) == n, "simulated must be numeric and as long as flow")
  }
  .check(is.null(catchment) || is.list(catchment), "catchment must be a named list, or NULL")
  ev <- as.data.frame(events)[, c("event", "rain_start", "rain_end", "flow_start", "flow_end")]
  ev <- ev[order(ev$flow_start), , drop = FALSE]
  for (col in c("rain_start", "rain_end", "flow_start", "flow_end")) {
    .check(all(is.finite(ev[[col]])) && all(ev[[col]] == round(ev[[col]])) &&
             all(ev[[col]] >= 1 & ev[[col]] <= n),
           paste("The DMCA boundary", col, "must be a row number inside the record"))
  }
  .check(all(ev$flow_start <= ev$flow_end) && all(ev$rain_start <= ev$rain_end),
         "A DMCA window starts after it ends")
  .check(!anyDuplicated(ev$event), "Episode numbers must be unique")
  .check(nrow(ev) == 0L || all(ev$flow_start[-1L] > ev$flow_end[-nrow(ev)]),
         "DMCA flow windows overlap; merge them as find_events() does")
  list(events = ev, rain = as.double(rain), flow = as.double(flow), time = time, dt = dt,
       tr_h = tr_h, qmed = qmed, rain_flag = rain_flag, flow_flag = flow_flag,
       flow_interpolated = flow_interpolated, simulated = simulated, area_km2 = area_km2,
       catchment = catchment, dmca = list(
         response = attr(events, "response")[c("response_h", "response_steps", "window")],
         rain_min = attr(events, "rain_min"), independent = attr(events, "independent"),
         dt = attr(events, "dt")))
}

.smoothing_steps <- function(tr_h, dt, cfg) {
  hours <- min(cfg$smoothing_window_tr * tr_h, cfg$maximum_smoothing_hours)
  w <- max(3L, as.integer(round(hours / dt)))
  if (w %% 2L == 0L) w <- w + 1L
  w
}

# ---- one episode -----------------------------------------------------------------------------

.split_episode <- function(ev, ctx, prev_limit, next_limit) {
  n <- ctx$n
  q <- ctx$flow
  tr <- ctx$tr_steps
  buf <- ceiling(tr)
  b0 <- max(1L, ev$flow_start - buf, prev_limit)
  b1 <- min(n, ev$flow_end + buf, next_limit)
  b0 <- .clip_at_gap(q, ev$flow_start, b0, tr, up = FALSE)
  b1 <- .clip_at_gap(q, ev$flow_end, b1, tr, up = TRUE)
  episode <- data.frame(episode_id = ev$event, dmca_rain_start = ev$rain_start,
                        dmca_rain_end = ev$rain_end, dmca_flow_start = ev$flow_start,
                        dmca_flow_end = ev$flow_end, buffer_start = b0, buffer_end = b1,
                        stringsAsFactors = FALSE)
  empty <- list(responses = NULL, subpeaks = NULL, episode = episode)
  seg <- b0:b1
  if (!any(is.finite(q[seg]))) {
    empty$episode$status <- "no_flow_data"
    empty$responses <- .stub_response(ev, ctx, "no_material_peak", "no observed flow in the episode")
    empty$subpeaks <- .empty_subpeaks()
    empty$episode$n_responses <- 1L
    empty$episode$n_subpeaks <- 0L
    return(empty)
  }
  cand <- .candidate_peaks(q, b0, b1, ctx)
  largest <- cand$idx[which.max(cand$flow)]
  below <- !cand$is_largest & is.finite(ctx$threshold) & cand$flow < ctx$threshold
  subs <- list()
  if (any(below)) {
    subs[[1L]] <- .subpeak_rows(ev$event, cand[below, , drop = FALSE], ctx,
                                reason = "below the magnitude threshold", cls = "internal_subpeak",
                                prominence = NA_real_, trough = NA_integer_)
  }
  cand <- cand[!below, , drop = FALSE]
  principal <- cand[cand$is_largest, ]
  if (is.finite(ctx$threshold) && principal$flow < ctx$threshold) {
    episode$status <- "no_material_peak"
    r <- .stub_response(ev, ctx, "no_material_peak",
                        "the largest peak is below the magnitude threshold", peak = principal)
    r$tr <- ctx$tr_h
    episode$n_responses <- 1L
    episode$n_subpeaks <- length(subs)
    return(list(responses = r, subpeaks = if (length(subs)) do.call(rbind, subs) else .empty_subpeaks(),
                episode = episode))
  }
  built <- .build_complexes(cand, q, b0, ctx)
  responses <- .responses_from_complexes(built, ev, q, b0, b1, ctx)
  subs <- c(subs, responses$subs)
  rr <- responses$table
  subs_df <- if (length(subs)) do.call(rbind, subs) else .empty_subpeaks()
  subs_df <- .assign_subpeak_parents(subs_df, rr)
  episode$status <- "responses_found"
  episode$n_responses <- nrow(rr)
  episode$n_subpeaks <- nrow(subs_df)
  list(responses = rr, subpeaks = subs_df, episode = episode)
}

# Moves a buffer edge back towards the episode edge where a run of missing flow, as long as Tr,
# would carry it across a substantial gap.
.clip_at_gap <- function(q, from, edge, tr, up) {
  idx <- if (up) seq.int(from, edge) else seq.int(from, edge)
  if (length(idx) < 2L) return(as.integer(edge))
  need <- max(1L, ceiling(tr))
  run <- 0L
  for (i in seq_along(idx)[-1L]) {
    run <- if (is.na(q[idx[i]])) run + 1L else 0L
    if (run >= need) return(as.integer(idx[i - run]))
  }
  as.integer(edge)
}

.stub_response <- function(ev, ctx, class, reason, peak = NULL) {
  r <- .blank_response()
  r$episode_id <- ev$event
  r$response_id <- sprintf("%s.1", ev$event)
  r$storm_group_id <- sprintf("E%s-G1", ev$event)
  r$response_class <- class
  r$dmca_rain_start <- ev$rain_start
  r$dmca_rain_end <- ev$rain_end
  r$dmca_flow_start <- ev$flow_start
  r$dmca_flow_end <- ev$flow_end
  r$tr <- ctx$tr_h
  if (!is.null(peak)) {
    r$principal_peak_time <- peak$idx
    r$peak_flow <- peak$flow
  }
  r$excluded <- TRUE
  r$exclusion_reason <- reason
  r$quality_flags <- paste(c(if (is.null(ctx$qmed) && ctx$cfg$peak_threshold_method == "qmed_fraction") "qmed_missing",
                              if (ctx$tr_steps < 3) "low_confidence_tr",
                              if (class != "no_material_peak") "manual_review_required"),
                            collapse = ";")
  r
}

.empty_subpeaks <- function() {
  data.frame(episode_id = integer(), response_id = character(), subpeak_time = integer(),
             subpeak_flow = numeric(), prominence = numeric(), prominence_method = character(),
             trough_time = integer(), trough_flow = numeric(), rain_depth = numeric(),
             rain_after_minimum_share = numeric(), classification = character(),
             reason = character(), stringsAsFactors = FALSE)
}

# ---- peaks -----------------------------------------------------------------------------------

.smooth_flow <- function(x, w) {
  n <- length(x)
  h <- (w - 1L) %/% 2L
  out <- rep(NA_real_, n)
  for (i in which(!is.na(x))) out[i] <- mean(x[max(1L, i - h):min(n, i + h)], na.rm = TRUE)
  out
}

# Interior local maxima of a series, a plateau counting once at its middle; missing values break it.
.local_max <- function(s) {
  n <- length(s)
  out <- integer()
  ok <- is.finite(s)
  i <- 2L
  while (i < n) {
    if (ok[i] && ok[i - 1L] && s[i] > s[i - 1L]) {
      j <- i
      while (j < n && ok[j + 1L] && s[j + 1L] == s[i]) j <- j + 1L
      if (j < n && ok[j + 1L] && s[j + 1L] < s[i]) out <- c(out, (i + j) %/% 2L)
      i <- j + 1L
    } else {
      i <- i + 1L
    }
  }
  out
}

# Candidate peaks in b0:b1: maxima of the smoothed flow, each moved to the raw maximum of its
# neighbourhood, plus the largest raw flow whatever the smoothing says.
.candidate_peaks <- function(q, b0, b1, ctx) {
  w <- ctx$smooth_w
  h <- (w - 1L) %/% 2L
  seg <- b0:b1
  s <- .smooth_flow(q[seg], w)
  found <- seg[.local_max(s)]
  raw_of <- function(i) {
    nb <- max(b0, i - h):min(b1, i + h)
    nb[which.max(replace(q[nb], is.na(q[nb]), -Inf))]
  }
  idx <- vapply(found, raw_of, integer(1))
  top <- seg[which.max(replace(q[seg], is.na(q[seg]), -Inf))]
  idx <- sort(unique(c(idx, top)))
  gap <- vapply(idx, function(i) anyNA(q[max(1L, i - h):min(ctx$n, i + h)]), logical(1))
  data.frame(idx = idx, flow = q[idx], is_largest = idx == top, in_gap = gap,
             stringsAsFactors = FALSE)
}

.trough <- function(q, a, b) {
  if (b <= a) return(c(NA_integer_, NA_real_))
  seg <- (a + 1L):(b - 1L)
  if (length(seg) == 0L || !any(is.finite(q[seg]))) return(c(NA_integer_, NA_real_))
  i <- seg[which.min(replace(q[seg], is.na(q[seg]), Inf))]
  c(i, q[i])
}

# Prominence of the lower of two peaks over the trough between them.
.prominence <- function(q, b0, pa, pb, trough_q) {
  lower <- min(q[pa], q[pb])
  base <- suppressWarnings(min(q[b0:max(pa, pb)], na.rm = TRUE))
  if (!is.finite(trough_q)) return(list(value = NA_real_, method = "not_calculable"))
  denom <- lower - base
  if (is.finite(denom) && denom > 1e-9 * max(1, lower)) {
    list(value = (lower - trough_q) / denom, method = "baseline_relative")
  } else {
    list(value = (lower - trough_q) / lower, method = "fallback_relative_to_peak")
  }
}

# ---- rainfall attribution --------------------------------------------------------------------

.rain_evidence <- function(ctx, p, t_pre, prev_peak = NA_integer_) {
  cfg <- ctx$cfg
  r <- ctx$rain
  look <- ceiling(cfg$rain_lookback_tr * ctx$tr_steps)
  a <- max(1L, p - look)
  win <- a:p
  rr <- r[win]
  depth <- sum(rr, na.rm = TRUE)
  wet <- which(!is.na(rr) & rr > 0)
  centre <- if (depth > 0) sum(win * replace(rr, is.na(rr), 0)) / depth else NA_real_
  since <- if (is.finite(t_pre)) sum(r[max(a, t_pre):p], na.rm = TRUE) else NA_real_
  share <- if (depth > 0 && is.finite(since)) since / depth else NA_real_
  lag_h <- if (is.finite(centre)) (p - centre) * ctx$dt else NA_real_
  complete <- (p - look) >= 1L
  gap <- .dry_gap(ctx, if (is.finite(prev_peak)) max(1L, prev_peak - ceiling(ctx$tr_steps)) else a, p)
  rise_ok <- is.finite(t_pre) && (p - t_pre) >= ctx$persist && (ctx$flow[p] - ctx$flow[t_pre]) > 0
  list(window_start = a, depth = depth,
       start = if (length(wet)) win[wet[1L]] else NA_integer_,
       end = if (length(wet)) win[wet[length(wet)]] else NA_integer_,
       max_intensity = if (any(!is.na(rr))) max(rr, na.rm = TRUE) / ctx$dt else NA_real_,
       centre = centre, lag_h = lag_h, since_min = since, share = share,
       missing_fraction = mean(is.na(rr)), complete_window = complete, dry_gap = gap,
       rise_ok = rise_ok,
       depth_ok = depth >= cfg$rain_min_depth_mm,
       timing_ok = is.finite(lag_h) && lag_h >= 0 && lag_h <= cfg$rain_lookback_tr * ctx$tr_h)
}

# TRUE where rain falls, then stops for at least `persist` steps, then rains again by the
# minimum depth, all inside from:to.
.dry_gap <- function(ctx, from, to) {
  r <- ctx$rain[from:to]
  dry <- !is.na(r) & r <= 0
  if (!any(dry)) return(FALSE)
  run <- rle(dry)
  ends <- cumsum(run$lengths)
  starts <- ends - run$lengths + 1L
  for (k in which(run$values & run$lengths >= ctx$persist)) {
    before <- if (starts[k] > 1L) sum(r[1:(starts[k] - 1L)], na.rm = TRUE) else 0
    after <- if (ends[k] < length(r)) sum(r[(ends[k] + 1L):length(r)], na.rm = TRUE) else 0
    if (before > 0 && after >= ctx$cfg$rain_min_depth_mm) return(TRUE)
  }
  FALSE
}

# ---- complexes -------------------------------------------------------------------------------

# Groups the candidates into complexes: a candidate joins the complex before it unless its
# prominence over the trough before it is material and it is not too close, or it is close but
# has distinct new forcing and a renewed rise.
.build_complexes <- function(cand, q, b0, ctx) {
  cfg <- ctx$cfg
  sep <- cfg$minimum_peak_separation_tr * ctx$tr_steps
  groups <- list(list(members = 1L, split = NULL))
  decisions <- vector("list", nrow(cand))
  for (k in seq_len(nrow(cand))[-1L]) {
    cur <- groups[[length(groups)]]
    last <- cur$members[length(cur$members)]
    tr_ <- .trough(q, cand$idx[last], cand$idx[k])
    prom <- .prominence(q, b0, cand$idx[last], cand$idx[k], tr_[2L])
    pass <- is.finite(prom$value) && prom$value >= cfg$peak_prominence
    close <- (cand$idx[k] - cand$idx[last]) < sep
    ev <- .rain_evidence(ctx, cand$idx[k], tr_[1L], cand$idx[last])
    distinct <- ev$depth_ok && ev$timing_ok && ev$rise_ok && isTRUE(ev$share >= cfg$rain_new_share) &&
      ev$dry_gap
    reason <- NULL
    split <- pass && (!close || distinct)
    if (!split) {
      reason <- if (!pass && is.finite(prom$value)) {
        sprintf("prominence %.2f is under %.2f", prom$value, cfg$peak_prominence)
      } else if (!pass) {
        "prominence could not be calculated"
      } else {
        sprintf("closer than %.2f Tr to the peak before it, without new forcing and a renewed rise",
                cfg$minimum_peak_separation_tr)
      }
    }
    decisions[[k]] <- list(prom = prom, trough = tr_, ev = ev, reason = reason, split = split)
    if (split) {
      groups[[length(groups) + 1L]] <- list(members = k, split = list(trough = tr_, prom = prom, ev = ev))
    } else {
      groups[[length(groups)]]$members <- c(cur$members, k)
    }
  }
  structure(list(cand = cand, groups = groups, decisions = decisions, q = q, ctx = ctx),
            class = "pdm_complexes")
}

.subpeak_rows <- function(episode, cand, ctx, reason, cls, prominence, trough, method = NA_character_,
                          rain = NULL) {
  m <- nrow(cand)
  data.frame(episode_id = rep(episode, m), response_id = NA_character_, subpeak_time = cand$idx,
             subpeak_flow = cand$flow, prominence = rep(prominence, length.out = m),
             prominence_method = rep(method, length.out = m),
             trough_time = rep(trough, length.out = m), trough_flow = NA_real_,
             rain_depth = NA_real_, rain_after_minimum_share = NA_real_,
             classification = cls, reason = rep(reason, length.out = m), stringsAsFactors = FALSE)
}

# ---- responses -------------------------------------------------------------------------------

.responses_from_complexes <- function(built, ev, q, b0, b1, ctx) {
  cfg <- ctx$cfg
  cand <- built$cand
  groups <- built$groups
  m <- length(groups)
  princ <- vapply(groups, function(g) {
    mem <- g$members
    mem[which.max(cand$flow[mem])]
  }, integer(1))
  p <- cand$idx[princ]
  # the preceding minimum of each response
  t_pre <- integer(m)
  for (j in seq_len(m)) {
    if (j == 1L) {
      lo <- max(b0, p[j] - ceiling(cfg$rain_lookback_tr * ctx$tr_steps))
      win <- lo:(p[j] - 1L)
      t_pre[j] <- if (length(win) >= 1L && any(is.finite(q[win]))) {
        win[max(which(q[win] == min(q[win], na.rm = TRUE)))]
      } else NA_integer_
    } else {
      t_pre[j] <- groups[[j]]$split$trough[1L]
    }
  }
  rows <- vector("list", m)
  group_id <- character(m)
  counter <- 0L
  for (j in seq_len(m)) {
    g <- groups[[j]]
    ev_r <- .rain_evidence(ctx, p[j], t_pre[j], if (j > 1L) p[j - 1L] else NA_integer_)
    cls <- .classify_response(j, p, ev_r, g, ctx)
    if (j == 1L || cls != "compound_response") counter <- counter + 1L
    group_id[j] <- sprintf("E%s-G%d", ev$event, counter)
    rows[[j]] <- list(ev = ev_r, class = cls, prom = if (j > 1L) g$split$prom else NULL)
  }
  starts <- integer(m)
  for (j in seq_len(m)) {
    lower <- if (j == 1L) max(b0, p[j] - ceiling(cfg$rain_lookback_tr * ctx$tr_steps)) else t_pre[j]
    rs <- rows[[j]]$ev$start
    st <- if (is.finite(rs) && is.finite(t_pre[j])) min(rs, t_pre[j]) else t_pre[j]
    starts[j] <- if (is.finite(st)) max(lower, st) else NA_integer_
  }
  out <- vector("list", m)
  for (j in seq_len(m)) {
    nxt <- if (j < m) t_pre[j + 1L] else NA_integer_
    out[[j]] <- .response_row(j, m, ev, ctx, built, groups[[j]], princ[j], p[j], t_pre[j], starts[j],
                              nxt, b1, rows[[j]], group_id[j], starts, q)
  }
  tab <- do.call(rbind, out)
  # subpeaks: every candidate that is not a principal peak, with the reason
  sub <- list()
  for (j in seq_len(m)) {
    mem <- setdiff(groups[[j]]$members, princ[j])
    for (k in mem) {
      d <- built$decisions[[k]]
      sub[[length(sub) + 1L]] <- .one_subpeak(ev$event, cand[k, ], d, ctx, tab$response_id[j])
    }
  }
  list(table = tab, subs = sub)
}

.one_subpeak <- function(episode, cand, d, ctx, response_id) {
  if (is.null(d)) {
    # The first candidate of the episode: nothing before it to compare with.
    d <- list(prom = list(value = NA_real_, method = "not_calculable"), trough = c(NA_integer_, NA_real_),
              ev = .rain_evidence(ctx, cand$idx, NA_integer_),
              reason = "the first peak of its complex, lower than the principal peak")
  }
  row <- .subpeak_rows(episode, cand, ctx,
                       reason = d$reason %||% "lower than the principal peak of its complex",
                       cls = "internal_subpeak", prominence = d$prom$value,
                       trough = d$trough[1L], method = d$prom$method)
  row$response_id <- response_id
  row$trough_flow <- d$trough[2L]
  row$rain_depth <- d$ev$depth
  row$rain_after_minimum_share <- d$ev$share
  row
}

.classify_response <- function(j, p, ev, g, ctx) {
  cfg <- ctx$cfg
  if (!ev$depth_ok) return("unexplained_response")
  if (j == 1L) return("separate_response")
  sep_ok <- (p[j] - p[j - 1L]) >= cfg$minimum_peak_separation_tr * ctx$tr_steps
  new_ok <- isTRUE(ev$share >= cfg$rain_new_share) && ev$timing_ok && ev$rise_ok
  if (new_ok && ev$dry_gap && sep_ok) "separate_response" else "compound_response"
}

.blank_response <- function() {
  data.frame(
    episode_id = NA_integer_, response_id = NA_character_, storm_group_id = NA_character_,
    response_class = NA_character_, dmca_rain_start = NA_integer_, dmca_rain_end = NA_integer_,
    dmca_flow_start = NA_integer_, dmca_flow_end = NA_integer_, tr = NA_real_,
    rain_start = NA_integer_, rain_end = NA_integer_, response_start = NA_integer_,
    principal_peak_time = NA_integer_, evaluation_end = NA_integer_, extended_end = NA_integer_,
    peak_flow = NA_real_, preceding_minimum_time = NA_integer_, preceding_minimum_flow = NA_real_,
    baseline_flow = NA_real_, baseline_status = NA_character_, peak_prominence = NA_real_,
    prominence_method = NA_character_, rain_depth = NA_real_, rain_max_intensity = NA_real_,
    rain_centre = NA_real_, rain_peak_lag = NA_real_, rain_after_minimum_share = NA_real_,
    number_internal_subpeaks = 0L, recession_truncated = FALSE, end_reason = NA_character_,
    recovery_time = NA_integer_, maximum_end = NA_integer_, missing_flow_fraction = NA_real_,
    missing_rainfall_fraction = NA_real_, flow_flagged_fraction = NA_real_,
    flow_interpolated_fraction = NA_real_, quality_flags = "", excluded = FALSE,
    exclusion_reason = "", evidence = "", stringsAsFactors = FALSE)
}

.response_row <- function(j, m, ev, ctx, built, g, princ, p, t_pre, start, nxt, b1, info, group_id,
                          starts, q) {
  cfg <- ctx$cfg
  n <- ctx$n
  tr <- ctx$tr_steps
  r <- .blank_response()
  r$episode_id <- ev$event
  r$response_id <- sprintf("%s.%d", ev$event, j)
  r$storm_group_id <- group_id
  r$response_class <- info$class
  r$dmca_rain_start <- ev$rain_start
  r$dmca_rain_end <- ev$rain_end
  r$dmca_flow_start <- ev$flow_start
  r$dmca_flow_end <- ev$flow_end
  r$tr <- ctx$tr_h
  e <- info$ev
  r$rain_start <- e$start
  r$rain_end <- e$end
  r$rain_depth <- e$depth
  r$rain_max_intensity <- e$max_intensity
  r$rain_centre <- e$centre
  r$rain_peak_lag <- e$lag_h
  r$rain_after_minimum_share <- e$share
  r$missing_rainfall_fraction <- e$missing_fraction
  r$principal_peak_time <- p
  r$peak_flow <- q[p]
  r$preceding_minimum_time <- t_pre
  r$preceding_minimum_flow <- if (is.finite(t_pre)) q[t_pre] else NA_real_
  r$response_start <- start
  r$number_internal_subpeaks <- length(g$members) - 1L
  if (!is.null(info$prom)) {
    r$peak_prominence <- info$prom$value
    r$prominence_method <- info$prom$method
  } else {
    r$prominence_method <- "first_or_only_response"
  }
  reasons <- character()
  unreliable <- is.na(start) || is.na(t_pre) || (p - t_pre) < ctx$persist
  if (unreliable) reasons <- c(reasons, "no reliable response start")

  # baseline
  b <- .baseline(j, q, start, t_pre, p, ctx, starts)
  r$baseline_flow <- b$value
  r$baseline_status <- b$status
  if (!is.finite(b$value) || b$value >= q[p]) {
    unreliable <- TRUE
    reasons <- c(reasons, "no reliable baseline below the peak")
  }

  # evaluation end
  nxt_cap <- if (is.finite(nxt)) nxt else NA_integer_
  max_end <- min(n, p + ceiling(cfg$maximum_recession_tr * tr))
  r$maximum_end <- max_end
  end <- .evaluation_end(q, p, b$value, max_end, nxt_cap, b1, ctx)
  r$evaluation_end <- end$end
  r$recovery_time <- end$recovery
  r$end_reason <- end$reason
  r$recession_truncated <- end$reason == "max_recession_5tr"
  r$extended_end <- if (j < m) nxt else max(ev$flow_end, end$end, na.rm = TRUE)

  # missing fractions in the evaluation window
  if (is.finite(start) && is.finite(end$end) && end$end >= start) {
    win <- start:end$end
    r$missing_flow_fraction <- mean(is.na(q[win]))
    if (!is.null(ctx$flow_flag)) r$flow_flagged_fraction <- mean(ctx$flow_flag[win])
    if (!is.null(ctx$flow_interpolated)) r$flow_interpolated_fraction <- mean(ctx$flow_interpolated[win])
  }
  peak_gap <- built$cand$in_gap[princ]
  ## flags
  fl <- character()
  if (is.null(ctx$qmed) && cfg$peak_threshold_method == "qmed_fraction") fl <- c(fl, "qmed_missing")
  if (isTRUE(r$missing_flow_fraction > 0)) fl <- c(fl, "missing_flow")
  if (isTRUE(r$missing_rainfall_fraction > 0)) fl <- c(fl, "missing_rainfall")
  if (peak_gap) fl <- c(fl, "peak_in_gap")
  if (tr < 3) fl <- c(fl, "low_confidence_tr")
  if (m > 1L) fl <- c(fl, "multiple_material_peaks")
  if (info$class == "compound_response") fl <- c(fl, "compound_response")
  if (info$class == "unexplained_response") fl <- c(fl, "unexplained_response")
  if (identical(b$status, "elevated")) fl <- c(fl, "elevated_baseline")
  if (isTRUE(r$recession_truncated)) fl <- c(fl, "recession_truncated")
  regulated <- isTRUE(ctx$catchment$regulated)
  if (regulated) fl <- c(fl, "regulated_or_affected")
  if (isTRUE(e$depth_ok) && is.finite(e$lag_h) &&
      (e$lag_h < 0.1 * ctx$tr_h || e$lag_h > 1.5 * ctx$tr_h)) fl <- c(fl, "rainfall_runoff_mismatch")
  rc <- NA_real_
  if (!is.null(ctx$area_km2) && is.finite(end$end) && is.finite(b$value) && isTRUE(e$depth > 0)) {
    win <- start:end$end
    quick <- sum(pmax(q[win] - b$value, 0), na.rm = TRUE) * ctx$dt * 3.6 / ctx$area_km2
    rc <- quick / e$depth
    if (rc > 1.2 || rc < 0.01) fl <- c(fl, "runoff_coefficient_outlier")
  }
  # exclusions
  if (peak_gap) reasons <- c(reasons, "principal observed peak missing or beside a gap")
  if (isTRUE(r$missing_flow_fraction > cfg$missing_data_limit)) {
    reasons <- c(reasons, sprintf("more than %.0f%% of flow missing in the evaluation window",
                                  100 * cfg$missing_data_limit))
  }
  if (!e$complete_window || isTRUE(e$missing_fraction > cfg$missing_data_limit)) {
    reasons <- c(reasons, "rainfall coverage inadequate for attribution")
  }
  if (info$class == "unexplained_response" && (cfg$exclude_unexplained || regulated)) {
    reasons <- c(reasons, "unexplained response: no credible rainfall, a mechanism the model does not represent")
  }
  if (length(reasons) > 0L || any(c("peak_in_gap") %in% fl) ||
      any(fl %in% c("unexplained_response", "low_confidence_tr", "regulated_or_affected",
                    "rainfall_runoff_mismatch", "runoff_coefficient_outlier"))) {
    fl <- c(fl, "manual_review_required")
  }
  r$quality_flags <- paste(unique(fl), collapse = ";")
  r$excluded <- length(reasons) > 0L
  r$exclusion_reason <- paste(unique(reasons), collapse = "; ")
  r$evidence <- .evidence_string(info, e, g, j, ctx, rc)
  r
}

.evidence_string <- function(info, e, g, j, ctx, rc) {
  pr <- if (!is.null(info$prom) && is.finite(info$prom$value)) {
    sprintf("prominence %.2f (%s, threshold %.2f)", info$prom$value, info$prom$method,
            ctx$cfg$peak_prominence)
  } else "first or only response"
  paste0(pr, sprintf("; attributed rain %.1f mm", e$depth),
         if (is.finite(e$share)) sprintf(" (%.0f%% after the preceding minimum)", 100 * e$share) else "",
         "; dry gap before the rain: ", if (isTRUE(e$dry_gap)) "yes" else "no",
         "; renewed rise: ", if (isTRUE(e$rise_ok)) "yes" else "no",
         if (is.finite(rc)) sprintf("; runoff coefficient %.2f", rc) else "")
}

# ---- baseline and evaluation end -------------------------------------------------------------

.baseline <- function(j, q, start, t_pre, p, ctx, starts) {
  cfg <- ctx$cfg
  if (!is.finite(t_pre)) return(list(value = NA_real_, status = "not_found"))
  if (j > 1L) return(list(value = q[t_pre], status = "elevated"))
  win <- max(1L, start - ceiling(cfg$baseline_window_tr * ctx$tr_steps)):max(1L, start - 1L)
  vals <- q[win]
  if (sum(is.finite(vals)) < max(2L, ctx$persist) || start <= 1L) {
    return(list(value = q[t_pre], status = "preceding_minimum"))
  }
  med <- stats::median(vals, na.rm = TRUE)
  if (is.finite(q[t_pre]) && med > cfg$elevated_baseline_ratio * q[t_pre]) {
    return(list(value = q[t_pre], status = "elevated"))
  }
  list(value = min(med, q[t_pre], na.rm = TRUE), status = "pre_event_median")
}

# First time recovery reaches the fraction and holds for `persist` steps, or the cap.
.evaluation_end <- function(q, p, base, max_end, nxt, b1, ctx) {
  cfg <- ctx$cfg
  cap <- min(max_end, b1)
  reason_cap <- if (cap == max_end) "max_recession_5tr" else "episode_end"
  if (is.finite(nxt) && nxt < cap) {
    cap <- nxt
    reason_cap <- "next_response"
  }
  if (!is.finite(base) || base >= q[p]) {
    return(list(end = cap, recovery = NA_integer_, reason = reason_cap))
  }
  rec <- (q[p] - q) / (q[p] - base)
  ok <- !is.na(rec) & rec >= cfg$recovery_fraction
  last <- min(ctx$n, cap + ctx$persist)
  if (cap > p) {
    for (i in (p + 1L):cap) {
      stop_i <- i + ctx$persist - 1L
      if (stop_i > last) break
      if (all(ok[i:stop_i])) return(list(end = i, recovery = i, reason = "recovery_90"))
    }
  }
  list(end = cap, recovery = NA_integer_, reason = reason_cap)
}

# ---- assembling the output -------------------------------------------------------------------

.assert_no_shared_peaks <- function(resp) {
  ok <- resp[!is.na(resp$principal_peak_time), ]
  .check(!anyDuplicated(ok$principal_peak_time),
         "Internal error: two responses share a principal peak")
  inside <- by(ok, ok$episode_id, function(d) {
    d <- d[order(d$principal_peak_time), ]
    if (nrow(d) < 2L || anyNA(d$response_start) || anyNA(d$evaluation_end)) return(TRUE)
    all(d$evaluation_end[-nrow(d)] <= d$response_start[-1L])
  })
  .check(all(unlist(inside)), "Internal error: response evaluation windows overlap")
  invisible(TRUE)
}

.assign_subpeak_parents <- function(subs, rr) {
  if (nrow(subs) == 0L) return(subs)
  for (i in which(is.na(subs$response_id))) {
    hit <- which(rr$episode_id == subs$episode_id[i] & !is.na(rr$response_start) &
                   subs$subpeak_time[i] >= rr$response_start & subs$subpeak_time[i] <= rr$extended_end)
    if (length(hit)) subs$response_id[i] <- rr$response_id[hit[1L]]
  }
  subs
}

.finalise_responses <- function(resp, subs, eps, ctx) {
  cfg <- ctx$cfg
  time_cols <- c("dmca_rain_start", "dmca_rain_end", "dmca_flow_start", "dmca_flow_end",
                 "rain_start", "rain_end", "response_start", "principal_peak_time", "evaluation_end",
                 "extended_end", "preceding_minimum_time", "recovery_time", "maximum_end")
  for (col in time_cols) resp[[paste0(col, "_row")]] <- as.integer(resp[[col]])
  resp$rain_centre_time <- if (is.null(ctx$time)) resp$rain_centre else {
    as.POSIXct(ctx$time[1L] + (resp$rain_centre - 1) * ctx$dt * 3600,
               tz = attr(ctx$time, "tzone") %||% "UTC")
  }
  for (col in time_cols) {
    v <- resp[[col]]
    resp[[col]] <- if (is.null(ctx$time)) as.numeric(v) else ctx$time[match(v, seq_along(ctx$time))]
  }
  resp$rain_centre <- NULL
  names(resp)[names(resp) == "rain_centre_time"] <- "rain_centre"
  resp$review_status <- "unreviewed"
  resp$reviewed_class <- NA_character_
  resp$reviewed_response_start <- resp$response_start[NA_integer_][1L]
  resp$reviewed_evaluation_end <- resp$evaluation_end[NA_integer_][1L]
  resp$reviewer <- NA_character_
  resp$review_date <- as.Date(NA)
  resp$review_reason_code <- NA_character_
  resp$review_reason <- NA_character_
  resp$config <- .config_string(cfg)
  resp$algorithm_version <- .response_version
  rownames(resp) <- NULL
  if (nrow(subs) > 0L) {
    subs$subpeak_time_row <- subs$subpeak_time
    subs$trough_time_row <- subs$trough_time
    subs$subpeak_time <- if (is.null(ctx$time)) as.numeric(subs$subpeak_time) else ctx$time[subs$subpeak_time]
    subs$trough_time <- if (is.null(ctx$time)) as.numeric(subs$trough_time) else ctx$time[subs$trough_time]
  } else {
    subs$subpeak_time_row <- integer()
    subs$trough_time_row <- integer()
  }
  rownames(subs) <- NULL
  for (col in c("dmca_rain_start", "dmca_rain_end", "dmca_flow_start", "dmca_flow_end",
                "buffer_start", "buffer_end")) {
    eps[[paste0(col, "_row")]] <- eps[[col]]
    eps[[col]] <- if (is.null(ctx$time)) as.numeric(eps[[col]]) else ctx$time[eps[[col]]]
  }
  eps$tr <- ctx$tr_h
  rownames(eps) <- NULL
  prov <- list(
    algorithm_version = .response_version, package_version = as.character(utils::packageVersion("reach.hydro")),
    created = format(Sys.time(), tz = "UTC", usetz = TRUE), n_steps = ctx$n, dt_hours = ctx$dt,
    tr_hours = ctx$tr_h, tr_steps = ctx$tr_steps, smoothing_steps = ctx$smooth_w,
    persistence_steps = ctx$persist, qmed = ctx$qmed, magnitude_threshold = ctx$threshold,
    magnitude_filter_applied = is.finite(ctx$threshold),
    qmed_source = if (is.null(ctx$qmed)) "missing: not applied" else "supplied",
    first_step = if (is.null(ctx$time)) NA else format(ctx$time[1L], usetz = TRUE),
    last_step = if (is.null(ctx$time)) NA else format(ctx$time[ctx$n], usetz = TRUE),
    dmca = ctx$dmca,
    inputs = list(rain_flag = !is.null(ctx$rain_flag), flow_flag = !is.null(ctx$flow_flag),
                  flow_interpolated = !is.null(ctx$flow_interpolated),
                  simulated = !is.null(ctx$simulated), area_km2 = ctx$area_km2),
    interpolation = "none applied here: rain is never interpolated and flow is used as supplied",
    manual_changes = "none")
  series <- list(time = ctx$time, dt = ctx$dt, rain = ctx$rain, flow = ctx$flow,
                 simulated = ctx$simulated, rain_flag = ctx$rain_flag, flow_flag = ctx$flow_flag,
                 flow_interpolated = ctx$flow_interpolated)
  attr(resp, "subpeaks") <- subs
  attr(resp, "episodes") <- eps
  attr(resp, "config") <- cfg
  attr(resp, "provenance") <- prov
  attr(resp, "series") <- series
  class(resp) <- c("pdm_responses", "data.frame")
  resp
}

#' @export
print.pdm_responses <- function(x, ...) {
  prov <- attr(x, "provenance")
  eps <- attr(x, "episodes")
  cat(sprintf("Flood responses: %d in %d DMCA episode(s), Tr %.1f h, step %.2f h\n",
              nrow(x), nrow(eps), prov$tr_hours, prov$dt_hours))
  cat("Provisional defaults, not validated. Algorithm ", prov$algorithm_version, "\n", sep = "")
  if (!prov$magnitude_filter_applied) cat("Magnitude filter not applied: QMED missing\n")
  tab <- table(factor(x$response_class), useNA = "no")
  if (length(tab)) cat(paste(sprintf("%s: %d", names(tab), tab), collapse = "; "), "\n", sep = "")
  cat(sprintf("Excluded from automatic scoring: %d; subpeaks kept as context: %d\n",
              sum(x$excluded), nrow(attr(x, "subpeaks"))))
  show <- c("response_id", "response_class", "response_start", "principal_peak_time",
            "evaluation_end", "peak_flow", "excluded")
  print(as.data.frame(x)[, intersect(show, names(x)), drop = FALSE], ...)
  invisible(x)
}

#' @export
`[.pdm_responses` <- function(x, i, j, ...) {
  keep <- attributes(x)[c("subpeaks", "episodes", "config", "provenance", "series")]
  out <- NextMethod()
  if (is.data.frame(out)) {
    for (nm in names(keep)) attr(out, nm) <- keep[[nm]]
    # A column subset that drops what the methods rely on is a plain data frame again.
    essential <- c("episode_id", "response_id", "response_class", "principal_peak_time_row",
                   "response_start_row", "evaluation_end_row", "excluded")
    if (all(essential %in% names(out))) {
      class(out) <- c("pdm_responses", "data.frame")
    } else {
      for (nm in names(keep)) attr(out, nm) <- NULL
      class(out) <- "data.frame"
    }
  }
  out
}

# ---- a synthetic episode for examples and tests ----------------------------------------------

# A hydrograph: a base flow plus responses, each rising linearly to `peak` over `rise` steps and
# then receding exponentially with time constant `decay` steps; and rain bursts as uniform depths.
.synth_hydrograph <- function(n, base, responses, bursts = list(), noise = 0, seed = 1L) {
  q <- rep(base, n)
  t <- seq_len(n)
  for (r in responses) {
    shape <- ifelse(t < r$t - r$rise, 0,
                    ifelse(t <= r$t, (t - (r$t - r$rise)) / r$rise,
                           exp(-(t - r$t) / r$decay)))
    q <- q + r$peak * shape
  }
  rain <- rep(0, n)
  for (b in bursts) rain[b$t:(b$t + b$len - 1L)] <- rain[b$t:(b$t + b$len - 1L)] + b$depth / b$len
  if (noise > 0) {
    set.seed(seed)
    q <- pmax(0.001, q * (1 + stats::rnorm(n, 0, noise)))
  }
  list(flow = q, rain = rain)
}

#' A synthetic episode for trying out flood-response separation
#'
#' Twenty-five days of hourly data holding one DMCA-style episode with two separate flood responses
#' (about 6 and 3.5 m3/s, each after its own burst of rain), one internal subpeak between them,
#' and a long recession. The DMCA episode is written by hand (it is not the output of
#' [reach.forcing::find_events()]) so that the example is exact and quick.
#'
#' @return A list: `events` (a DMCA-style table), `rain` (mm per step), `flow` (m3/s), `time`,
#'   `dt` (hours), `tr_h` (hours) and `qmed` (m3/s).
#' @examples
#' d <- example_response_series()
#' str(d[c("dt", "tr_h", "qmed")])
#' @export
example_response_series <- function() {
  s <- .synth_hydrograph(
    n = 600L, base = 0.8,
    responses = list(list(t = 100L, peak = 5.2, rise = 8L, decay = 30L),
                     list(t = 114L, peak = 0.7, rise = 3L, decay = 10L),
                     list(t = 150L, peak = 2.7, rise = 8L, decay = 70L)),
    bursts = list(list(t = 90L, len = 6L, depth = 24), list(t = 140L, len = 5L, depth = 14)))
  time <- seq(as.POSIXct("2024-09-27 00:00:00", tz = "UTC"), by = "hour", length.out = 600L)
  events <- data.frame(event = 1L, rain_start = 90L, rain_end = 144L, flow_start = 92L,
                       flow_end = 420L)
  list(events = events, rain = s$rain, flow = s$flow, time = time, dt = 1, tr_h = 6, qmed = 2)
}
