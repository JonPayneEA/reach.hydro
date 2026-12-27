# ============================================================ #
# Tool:         responses_score
# Description:  Scores a simulated flow response by response: observed and simulated peaks are
#               matched one to one, each response is scored on its own evaluation window, and each
#               episode is summarised so that a good main peak cannot hide a missed later one
# Flode Module: reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-12-06
# Tier:         1
# Inputs:       A pdm_responses table from split_responses(); a simulated flow
# Outputs:      A pdm_response_scores list
# Dependencies: stats
# ============================================================ #

#' Score simulated flow response by response
#'
#' Scores a simulation against the flood responses of [split_responses()], not against the whole
#' DMCA episode. A long recession then cannot dominate the score, and a later material peak
#' cannot be hidden by a well-reproduced main peak.
#'
#' **Matching.** Within each episode the simulated flow's material peaks are found with the same
#' rules as the observed (smoothing, magnitude threshold, prominence, complexes). Each observed
#' principal peak of a scorable response is paired with at most one simulated peak, and each
#' simulated peak with at most one observed, taking the closest pairs in time first, within
#' `timing_tolerance_tr * Tr`. An observed peak left without a partner is *missed*. A simulated
#' peak left without one is *false*.
#'
#' **Response-level metrics**, on the flood-evaluation window (`response_start` to
#' `evaluation_end`), for responses not excluded from automatic scoring:
#' peak error (absolute, m3/s, and percent), peak timing error (hours and in `Tr`), threshold
#' crossing error (hours, where `threshold` is given), rising-limb NSE (start to peak),
#' window NSE and KGE (the 2009 form, as [pdm_scorecard()] gives), window volume bias (percent, positive when the simulation is high) and
#' the recession-recovery error: the simulated minus the observed recovery at the evaluation end,
#' both measured on the observed peak and baseline.
#'
#' **Episode-level metrics**: the counts of observed and simulated material responses, the
#' fraction of observed responses reproduced, the missed and false peaks, the worst absolute peak
#' error among the matched, whether every observed response was matched, total observed and
#' simulated runoff over the extended window (m3, and mm with an area), the volume bias over
#' that window, and the volume bias of the extended recession beyond the last primary window.
#'
#' The defaults of [response_config()] are provisional; so is the timing tolerance here.
#'
#' @param responses A `pdm_responses` table from [split_responses()].
#' @param simulated Simulated flow, m3/s, on the series of the responses. Defaults to the
#'   `simulated` given to [split_responses()].
#' @param threshold Optional flow, m3/s, for the threshold-crossing error.
#' @param timing_tolerance_tr Greatest peak timing difference that still pairs two peaks, in `Tr`.
#' @return A `pdm_response_scores` list: `responses` (one row per response, with `scored` and
#'   the reason when not), `episodes`, `matches` (every observed and simulated peak, paired or
#'   not), and `provenance`.
#' @examples
#' d <- example_response_series()
#' r <- split_responses(d$events, d$rain, d$flow, d$time, dt = d$dt, tr_h = d$tr_h, qmed = d$qmed)
#' sim <- c(rep(NA, 2), head(d$flow, -2)) * 0.9   # late by two hours and 10% low
#' sim[is.na(sim)] <- d$flow[1]
#' s <- score_responses(r, sim)
#' s$responses[, c("response_id", "peak_error_pct", "peak_timing_error_h", "nse", "volume_bias_pct")]
#' s$episodes[, c("episode_id", "observed_responses", "fraction_reproduced", "missed_peaks")]
#' @seealso [split_responses()], [plot_episode()]
#' @export
score_responses <- function(responses, simulated = NULL, threshold = NULL, timing_tolerance_tr = 1) {
  .check(inherits(responses, "pdm_responses"), "responses must come from split_responses()")
  ser <- attr(responses, "series")
  sim <- simulated %||% ser$simulated
  .check(!is.null(sim), "No simulated flow: give simulated here or to split_responses()")
  .check(is.numeric(sim) && length(sim) == length(ser$flow),
         "simulated must be numeric and as long as the observed flow")
  .check(is.null(threshold) || .scalar(threshold, 0, strict = TRUE), "threshold must be a positive flow, or NULL")
  .check(.scalar(timing_tolerance_tr, 0, strict = TRUE), "timing_tolerance_tr must be positive")
  ctx <- .score_context(responses)
  tol <- timing_tolerance_tr * ctx$tr_steps
  obs <- ser$flow
  eps <- attr(responses, "episodes")
  rows <- list()
  match_rows <- list()
  ep_rows <- list()
  for (e in eps$episode_id) {
    rr <- responses[responses$episode_id == e, , drop = FALSE]
    ep <- eps[eps$episode_id == e, , drop = FALSE]
    scorable <- !rr$excluded & !is.na(rr$principal_peak_time_row)
    sim_peaks <- .simulated_peaks(sim, ep, rr, ctx)
    pairs <- .match_peaks(rr$principal_peak_time_row[scorable], sim_peaks$idx, tol)
    obs_idx <- rr$principal_peak_time_row[scorable]
    out <- .score_rows(rr, scorable, pairs, sim_peaks, obs, sim, ctx, threshold)
    rows[[length(rows) + 1L]] <- out
    match_rows[[length(match_rows) + 1L]] <- .match_table(e, rr[scorable, , drop = FALSE], obs_idx, sim_peaks,
                                                          pairs, obs, sim, ctx)
    ep_rows[[length(ep_rows) + 1L]] <- .score_episode(e, ep, rr, scorable, pairs, sim_peaks, obs, sim, ctx)
  }
  prov <- list(timing_tolerance_tr = timing_tolerance_tr, threshold = threshold,
               created = format(Sys.time(), tz = "UTC", usetz = TRUE),
               split_provenance = attr(responses, "provenance"), config = attr(responses, "config"),
               note = "Scores use the primary evaluation window, never the DMCA window.")
  structure(list(responses = do.call(rbind, rows), episodes = do.call(rbind, ep_rows),
                 matches = do.call(rbind, match_rows), provenance = prov),
            class = "pdm_response_scores")
}

#' @export
print.pdm_response_scores <- function(x, ...) {
  cat(sprintf("Response scores: %d response(s) scored of %d, in %d episode(s)\n",
              sum(x$responses$scored), nrow(x$responses), nrow(x$episodes)))
  e <- x$episodes
  cat(sprintf("Observed responses reproduced: %d of %d; false simulated peaks: %d\n",
              sum(e$matched_peaks), sum(e$observed_responses), sum(e$false_peaks)))
  invisible(x)
}

.score_context <- function(x) {
  s <- attr(x, "series")
  prov <- attr(x, "provenance")
  ctx <- list(rain = s$rain, flow = s$flow, time = s$time, dt = s$dt, tr_h = prov$tr_hours,
              qmed = prov$qmed, cfg = attr(x, "config"), n = length(s$flow), catchment = NULL,
              tr_steps = prov$tr_steps, persist = prov$persistence_steps,
              threshold = prov$magnitude_threshold, smooth_w = prov$smoothing_steps,
              area_km2 = prov$inputs$area_km2)
  ctx
}

# The simulated material peaks of an episode: the principal peaks of the simulated flow's
# complexes between the episode's detection buffer, above the same magnitude threshold.
.simulated_peaks <- function(sim, ep, rr, ctx) {
  a <- ep$buffer_start_row
  b <- ep$buffer_end_row
  empty <- data.frame(idx = integer(), flow = numeric())
  if (!any(is.finite(sim[a:b]))) return(empty)
  cand <- .candidate_peaks(sim, a, b, ctx)
  if (is.finite(ctx$threshold)) cand <- cand[cand$flow >= ctx$threshold, , drop = FALSE]
  if (nrow(cand) == 0L) return(empty)
  built <- .build_complexes(cand, sim, a, ctx)
  top <- vapply(built$groups, function(g) g$members[which.max(cand$flow[g$members])], integer(1))
  data.frame(idx = cand$idx[top], flow = cand$flow[top])
}

# One-to-one pairs of observed and simulated peaks, closest in time first, within `tol` steps.
# Ties go to the earlier observed, then the earlier simulated peak.
.match_peaks <- function(obs_idx, sim_idx, tol) {
  if (length(obs_idx) == 0L || length(sim_idx) == 0L) {
    return(data.frame(obs = integer(), sim = integer()))
  }
  g <- expand.grid(o = seq_along(obs_idx), s = seq_along(sim_idx))
  g$d <- abs(sim_idx[g$s] - obs_idx[g$o])
  g <- g[g$d <= tol, , drop = FALSE]
  g <- g[order(g$d, g$o, g$s), , drop = FALSE]
  used_o <- integer()
  used_s <- integer()
  keep <- logical(nrow(g))
  for (i in seq_len(nrow(g))) {
    if (!(g$o[i] %in% used_o) && !(g$s[i] %in% used_s)) {
      keep[i] <- TRUE
      used_o <- c(used_o, g$o[i])
      used_s <- c(used_s, g$s[i])
    }
  }
  data.frame(obs = g$o[keep], sim = g$s[keep])
}

.safe <- function(expr) tryCatch(suppressWarnings(expr), error = function(e) NA_real_)

.first_above <- function(x, from, to, level) {
  i <- which(x[from:to] >= level)
  if (length(i)) from + i[1L] - 1L else NA_integer_
}

.score_rows <- function(rr, scorable, pairs, sim_peaks, obs, sim, ctx, threshold) {
  m <- nrow(rr)
  out <- data.frame(episode_id = rr$episode_id, response_id = rr$response_id,
                    response_class = rr$response_class, scored = scorable,
                    not_scored_reason = ifelse(scorable, "", ifelse(nzchar(rr$exclusion_reason),
                                                                    rr$exclusion_reason, "no principal peak")),
                    matched = NA, observed_peak = rr$peak_flow, simulated_peak = NA_real_,
                    peak_error = NA_real_, peak_error_pct = NA_real_, abs_peak_error = NA_real_,
                    peak_timing_error_h = NA_real_, peak_timing_error_tr = NA_real_,
                    threshold_crossing_error_h = NA_real_, rising_limb_nse = NA_real_, nse = NA_real_,
                    kge = NA_real_, volume_bias_pct = NA_real_, recovery_error = NA_real_,
                    stringsAsFactors = FALSE)
  ids <- which(scorable)
  for (k in seq_along(ids)) {
    i <- ids[k]
    a <- rr$response_start_row[i]
    b <- rr$evaluation_end_row[i]
    p <- rr$principal_peak_time_row[i]
    out$matched[i] <- k %in% pairs$obs
    if (out$matched[i]) {
      sp <- sim_peaks$idx[pairs$sim[pairs$obs == k]]
      out$simulated_peak[i] <- sim[sp]
      out$peak_error[i] <- sim[sp] - obs[p]
      out$abs_peak_error[i] <- abs(out$peak_error[i])
      out$peak_error_pct[i] <- 100 * out$peak_error[i] / obs[p]
      out$peak_timing_error_h[i] <- (sp - p) * ctx$dt
      out$peak_timing_error_tr[i] <- out$peak_timing_error_h[i] / ctx$tr_h
    }
    out$nse[i] <- .safe(nse(obs[a:b], sim[a:b]))
    out$kge[i] <- .safe(kge(obs[a:b], sim[a:b]))
    out$volume_bias_pct[i] <- .safe(pbias(obs[a:b], sim[a:b]))
    if (p - a >= 2L) out$rising_limb_nse[i] <- .safe(nse(obs[a:p], sim[a:p]))
    if (!is.null(threshold)) {
      to <- .first_above(obs, a, b, threshold)
      ts <- .first_above(sim, a, b, threshold)
      if (!is.na(to) && !is.na(ts)) out$threshold_crossing_error_h[i] <- (ts - to) * ctx$dt
    }
    base <- rr$baseline_flow[i]
    if (is.finite(base) && is.finite(sim[b]) && is.finite(obs[b]) && obs[p] > base) {
      out$recovery_error[i] <- (obs[b] - sim[b]) / (obs[p] - base)
    }
  }
  out
}

.match_table <- function(e, rr, obs_idx, sim_peaks, pairs, obs, sim, ctx) {
  rows <- list()
  for (k in seq_along(obs_idx)) {
    s <- pairs$sim[pairs$obs == k]
    rows[[length(rows) + 1L]] <- data.frame(
      episode_id = e, response_id = rr$response_id[k], observed_peak_row = obs_idx[k],
      observed_peak = obs[obs_idx[k]], simulated_peak_row = if (length(s)) sim_peaks$idx[s] else NA_integer_,
      simulated_peak = if (length(s)) sim_peaks$flow[s] else NA_real_,
      outcome = if (length(s)) "matched" else "observed_peak_missed", stringsAsFactors = FALSE)
  }
  extra <- setdiff(seq_along(sim_peaks$idx), pairs$sim)
  for (s in extra) {
    rows[[length(rows) + 1L]] <- data.frame(
      episode_id = e, response_id = NA_character_, observed_peak_row = NA_integer_,
      observed_peak = NA_real_, simulated_peak_row = sim_peaks$idx[s], simulated_peak = sim_peaks$flow[s],
      outcome = "unmatched_simulated_peak", stringsAsFactors = FALSE)
  }
  if (length(rows) == 0L) {
    return(data.frame(episode_id = integer(), response_id = character(), observed_peak_row = integer(),
                      observed_peak = numeric(), simulated_peak_row = integer(),
                      simulated_peak = numeric(), outcome = character()))
  }
  do.call(rbind, rows)
}

.score_episode <- function(e, ep, rr, scorable, pairs, sim_peaks, obs, sim, ctx) {
  n_obs <- sum(scorable)
  n_match <- nrow(pairs)
  has <- any(!is.na(rr$response_start_row))
  a <- if (has) min(rr$response_start_row, na.rm = TRUE) else ep$dmca_flow_start_row
  b <- if (has) max(c(rr$extended_end_row, ep$dmca_flow_end_row), na.rm = TRUE) else ep$dmca_flow_end_row
  vol <- function(x, i, j) sum(x[i:j], na.rm = TRUE) * ctx$dt * 3600
  both <- is.finite(obs[a:b]) & is.finite(sim[a:b])
  o <- vol(ifelse(both, obs[a:b], NA), 1L, length(both))
  s <- vol(ifelse(both, sim[a:b], NA), 1L, length(both))
  tail_a <- if (any(scorable)) max(rr$evaluation_end_row[scorable], na.rm = TRUE) + 1L else NA_integer_
  tail_bias <- NA_real_
  if (is.finite(tail_a) && tail_a < b) tail_bias <- .safe(pbias(obs[tail_a:b], sim[tail_a:b]))
  pct <- if (n_match) {
    sc <- .score_rows(rr, scorable, pairs, sim_peaks, obs, sim, ctx, NULL)
    max(abs(sc$peak_error_pct), na.rm = TRUE)
  } else NA_real_
  data.frame(episode_id = e, observed_responses = n_obs, simulated_responses = nrow(sim_peaks),
             matched_peaks = n_match, fraction_reproduced = if (n_obs) n_match / n_obs else NA_real_,
             missed_peaks = n_obs - n_match, false_peaks = nrow(sim_peaks) - n_match,
             all_observed_matched = n_obs > 0L && n_match == n_obs, worst_peak_error_pct = pct,
             observed_runoff_m3 = o, simulated_runoff_m3 = s,
             observed_runoff_mm = if (is.null(ctx$area_km2)) NA_real_ else o / (ctx$area_km2 * 1000),
             simulated_runoff_mm = if (is.null(ctx$area_km2)) NA_real_ else s / (ctx$area_km2 * 1000),
             volume_bias_pct = if (o > 0) 100 * (s - o) / o else NA_real_,
             extended_recession_bias_pct = tail_bias, stringsAsFactors = FALSE)
}
