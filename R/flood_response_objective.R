# ============================================================ #
# Tool:         flood_response_objective
# Description:  The flood_response objective: signature losses on the fixed observed-event
#               catalogue (response, peak, timing, shape, volume, false responses), scaled,
#               weighted by event class and combined
# Flode Module: reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-12-15
# Modified:     2026-12-15 - First version (reference implementation in R)
# Tier:         1
# Inputs:       A catalogue from .flood_prepare(); a simulated flow (m3/s)
# Outputs:      A scoring function of the simulated flow, its terms, and a diagnostic table
# Dependencies: stats
# ============================================================ #

# The reference implementation. It is written for clarity, not speed: the compiled kernel, if
# profiling shows it is needed, must agree with these functions.

# The largest local maximum of a simulated window, as a position in the window, or NA when the
# flow has none. Equal neighbours form one run; a flat top counts at its first step. A maximum at
# the first or last step of the window counts only where `edge` allows it, and the catalogue
# allows it where the observed peak itself lies in that end run: an observed peak on the edge of
# its window (an event that starts at its peak, or is cut at it) is matched by a simulation that
# reproduces it, so a perfect simulation has no error. Elsewhere a response that never peaks in
# the window (flat, monotone, or highest at an edge only) is not a response to that peak.
.flood_sim_peak <- function(s, edge = c(FALSE, FALSE)) {
  r <- rle(s)
  v <- r$values
  m <- length(v)
  if (m < 2L) return(NA_integer_)
  first <- cumsum(c(1L, utils::head(r$lengths, -1L)))
  top <- which(v > c(-Inf, v[-m]) & v > c(v[-1L], -Inf))
  top <- top[(top > 1L | edge[1L]) & (top < m | edge[2L])]
  if (!length(top)) return(NA_integer_)
  first[top[which.max(v[top])]]
}

# Whether the observed peak of a window lies in its first or last run of equal values: the edges
# at which a simulated maximum may stand. `obs` is the observed flow over the peak window and
# `at` the position of the observed peak in it. A missing observation breaks a run.
.flood_edge_flags <- function(obs, at) {
  if (is.na(at)) return(c(FALSE, FALSE))
  v <- obs[at]
  c(isTRUE(all(obs[seq_len(at)] == v)), isTRUE(all(obs[seq.int(at, length(obs))] == v)))
}

# Why a simulated window has the peak it has. "matched": a local maximum answers the observed
# peak. Otherwise the response has no peak in the window: "late" when the flow is still rising at
# its end (the response may arrive after the window), "early" when it is highest at the start and
# falling (the response has passed), "flat" when it does not move.
.flood_match_status <- function(s, pos) {
  if (!is.na(pos)) return("matched")
  if (length(unique(s)) < 2L) return("flat")
  if (which.max(s) >= length(s)) "late" else "early"
}

# The log-ratio response error for a rise: the log of the rise over the observed rise, each lifted
# by `eps`. A negative simulated rise continues the curve as its mirror image (the odd extension
# of log1p, which is smooth at zero), so a response further below its baseline scores worse and
# is no longer the same as no response.
.flood_log_rise <- function(rise_sim, rise_obs, eps) {
  lead <- log(eps / (rise_obs + eps))
  lead + if (rise_sim >= 0) log1p(rise_sim / eps) else -log1p(-rise_sim / eps)
}

# The timing penalty of the error `e` in response times. "capped" (the default): the penalty of
# the error clamped to the cap, flat beyond it. "huber": the same inside the cap, then linear in
# the squared form (continuing at the cap's slope) up to `outer`, flat beyond, so a late peak
# still feels a gradient out to `outer` response times.
.flood_timing_pen <- function(e, cap, form, kind, outer) {
  a <- abs(e)
  if (kind == "capped" || form == "absolute") {
    return(.flood_pen(min(a, if (kind == "capped") cap else outer), form))
  }
  a <- min(a, outer)
  if (a <= cap) a^2 else cap^2 + 2 * cap * (a - cap)
}

# The penalty of a relative error: its square (the default) or its absolute value. Huynh et al.
# (2023) score a signature by the mean absolute relative error; the square weights a large miss
# more, so one bad event can dominate. The choice is `loss_form` and is tested, not assumed.
.flood_pen <- function(x, form) if (form == "squared") x^2 else abs(x)

# The component losses of one scored row, and (for the diagnostic table) the quantities behind
# them. `sim` is finite on every row the catalogue reads.
.flood_row <- function(cat, r, sim, cols = as.list(cat$table), detail = FALSE) {
  t <- lapply(cols, `[[`, r)
  s <- cat$settings
  w <- cat$windows[[as.character(t$event_id)]]
  dt_s <- cat$dt * 3600
  tr <- max(t$response_time_hours, cat$dt)
  form <- s$loss_form
  cap <- s$peaks$timing_cap
  flow_floor <- cat$floors[["flow"]]
  rise_floor <- cat$floors[["rise"]]
  base_sim <- stats::median(sim[w$baseline])
  win_sim <- sim[w$peak]
  at_obs <- match(t$observed_peak_index, w$peak)
  pos <- .flood_sim_peak(win_sim, .flood_edge_flags(cat$observed[w$peak], at_obs))
  matched <- !is.na(pos)
  peak_sim <- if (matched) win_sim[pos] else base_sim
  at_sim <- if (matched) w$peak[pos] else NA_integer_
  rise_obs <- t$observed_peak_rise
  rise_sim <- peak_sim - base_sim
  # Peak magnitude
  e_peak <- (peak_sim - t$observed_peak) / max(t$observed_peak, flow_floor)
  weight <- if (e_peak < 0) s$asymmetry[["under"]] else s$asymmetry[["over"]]
  e_band <- NA_real_
  loss_peak <- weight * .flood_pen(e_peak, form)
  if (!is.na(t$rating_lower)) {
    d <- if (peak_sim < t$rating_lower) t$rating_lower - peak_sim else
      if (peak_sim > t$rating_upper) peak_sim - t$rating_upper else 0
    e_band <- d / max(t$observed_peak, flow_floor)
    if (s$peak_band == "soft") {
      loss_peak <- weight * (s$band_blend * .flood_pen(e_peak, form) +
                               (1 - s$band_blend) * .flood_pen(e_band, form))
    }
  }
  # Response (peak rise)
  e_rise <- (rise_sim - rise_obs) / max(rise_obs, rise_floor)
  eps <- 0.1 * rise_floor
  loss_response <- if (s$response == "relative") {
    .flood_pen(e_rise, form)
  } else {
    .flood_pen(.flood_log_rise(rise_sim, rise_obs, eps), form)
  }
  # Timing: capped, and a missing response is as bad as the worst timing the window allows
  # (the cap, or under "huber" the farthest step of the window), never better than a late peak
  kind <- s$peaks$timing_loss
  outer <- s$peaks$timing_cap_outer %||% 4 * cap
  err_h <- if (matched) (at_sim - t$observed_peak_index) * cat$dt else NA_real_
  worst <- if (kind == "capped") cap else {
    max(abs(range(w$peak) - t$observed_peak_index)) * cat$dt / tr
  }
  e_time <- if (matched) err_h / tr else worst
  loss_timing <- .flood_timing_pen(e_time, cap, form, kind, outer)
  # Shape: the excess over each series' own baseline, over the observed rise
  i <- w$shape
  denom <- max(rise_obs, rise_floor)
  loss_shape <- mean(.flood_pen(((sim[i] - base_sim) -
                                   (cat$observed[i] - t$observed_baseline)) / denom, form))
  # Volume (interval means: each step stands for dt)
  j <- w$volume
  obs_v <- if (s$volume_basis == "total") t$observed_total_volume else t$observed_excess_volume
  sim_v <- if (s$volume_basis == "total") sum(sim[j]) * dt_s else
    sum(pmax(sim[j] - base_sim, 0)) * dt_s
  e_vol <- (sim_v - obs_v) / max(obs_v, flow_floor * dt_s * length(j))
  loss_volume <- .flood_pen(e_vol, form)
  loss <- c(response = loss_response, peak = loss_peak, timing = loss_timing, shape = loss_shape,
            volume = loss_volume)
  if (!detail) {
    return(list(loss = loss))
  }
  # Diagnostics: the window's own maximum beside the matched peak, so a delayed response is told
  # from an absent one; and the incremental response of a later peak of a multi-peaked event
  # against the trough that precedes it, beside the response against the event's baseline.
  wmax <- which.max(win_sim)
  later <- !is.na(t$event_start_index) && t$peak_window_start_index > t$event_start_index
  loc_obs <- if (later) cat$observed[t$peak_window_start_index - 1L] else t$observed_baseline
  loc_sim <- if (!later) base_sim else if (matched) {
    min(sim[seq.int(t$peak_window_start_index - 1L, at_sim)])
  } else {
    NA_real_
  }
  detail <- data.frame(
    event_id = t$event_id, matched = matched, simulated_peak = peak_sim,
    simulated_peak_index = at_sim, simulated_baseline = base_sim, simulated_rise = rise_sim,
    response_ratio = rise_sim / rise_obs, peak_error = e_peak, peak_error_band = e_band,
    rise_error = e_rise, timing_error_h = err_h, negative_rise = rise_sim < 0,
    simulated_total_volume = sum(sim[j]) * dt_s,
    simulated_excess_volume = sum(pmax(sim[j] - base_sim, 0)) * dt_s, volume_error = e_vol,
    match_status = .flood_match_status(win_sim, pos), simulated_window_max = win_sim[wmax],
    simulated_window_max_index = w$peak[wmax],
    simulated_matched_peak = if (matched) peak_sim else NA_real_,
    local_baseline_observed = loc_obs, local_rise_observed = t$observed_peak - loc_obs,
    local_baseline_simulated = loc_sim,
    local_rise_simulated = if (matched) peak_sim - loc_sim else NA_real_,
    local_response_ratio = if (matched) (peak_sim - loc_sim) / max(t$observed_peak - loc_obs,
                                                                   rise_floor) else NA_real_
  )
  list(loss = loss, detail = detail)
}

# The catalogue's scored events as the compiled kernel takes them: the windows, the observed
# quantities and the settings. NULL, so the R reference scores, when the option
# reach.hydro.flood_native is FALSE.
.flood_native_args <- function(cat) {
  if (!isTRUE(getOption("reach.hydro.flood_native", TRUE))) {
    return(NULL)
  }
  scored <- which(cat$table$quality_status == "ok")
  t <- cat$table[scored, ]
  s <- cat$settings
  win <- cat$windows[as.character(t$event_id)]
  as_int <- function(kind) lapply(win, function(w) as.integer(w[[kind]]))
  list(
    events = cbind(t$observed_peak, t$observed_peak_index - 1, t$observed_baseline,
                   t$observed_peak_rise, t$observed_total_volume, t$observed_excess_volume,
                   t$response_time_hours, t$rating_lower, t$rating_upper),
    par = c(cat$dt, as.numeric(s$loss_form == "absolute"), s$peaks$timing_cap, cat$floors[["flow"]],
            cat$floors[["rise"]], s$asymmetry[["under"]], s$asymmetry[["over"]],
            as.numeric(s$peak_band == "soft"), s$band_blend,
            as.numeric(s$response == "log_ratio"), as.numeric(s$volume_basis != "total"),
            as.numeric(s$peaks$timing_loss == "huber"),
            s$peaks$timing_cap_outer %||% 4 * s$peaks$timing_cap),
    base = as_int("baseline"), peak = as_int("peak"), shape = as_int("shape"),
    volume = as_int("volume")
  )
}

# The component losses of every scored event from the compiled kernel: the same quantities as
# .flood_row(), in the same order, as a matrix of events by components.
.flood_native_losses <- function(cat, sim) {
  a <- cat$native
  out <- flood_losses(as.double(sim), as.double(cat$observed), a$events, a$par, a$base, a$peak,
                      a$shape, a$volume)
  colnames(out) <- c("response", "peak", "timing", "shape", "volume")
  out
}

# The smooth penalty for flow above the flood marker outside every observed event, by the
# setting `false_basis`:
#   "mean" (the default): the mean over those steps of the penalty of the excess over the marker,
#     relative to the marker. A false flood of fixed size scores less in a longer record.
#   "reference": the same penalties summed and divided by a fixed reference duration
#     (`false_reference_hours`), so the score of a false flood does not depend on the record.
#   "episode": each separate run of flow above the marker is one false event, scored by the
#     penalty of its peak excess, and the sum is divided by the number of scored events, so a
#     false flood weighs against the events as a missed one does, whatever its duration or the
#     length of the record.
.flood_false_loss <- function(cat, sim) {
  f <- cat$false
  if (!length(f$rows)) return(0)
  s <- cat$settings
  excess <- pmax(sim[f$rows] - f$marker, 0) / f$marker
  switch(s$false_basis,
    mean = mean(.flood_pen(excess, s$loss_form)),
    reference = sum(.flood_pen(excess, s$loss_form)) / ceiling(s$false_reference_hours / cat$dt),
    episode = {
      up <- excess > 0
      run <- cumsum(c(TRUE, diff(f$rows) != 1 | up[-1L] != up[-length(up)]))
      peak <- tapply(excess, run, max)
      peak <- peak[peak > 0]
      sum(.flood_pen(peak, s$loss_form)) / sum(cat$table$quality_status == "ok")
    }
  )
}

# The scales that make the component losses comparable: the squared error at a stated tolerance
# ("tolerance"), or the loss of a reference simulation, floored at a twentieth of that
# ("reference"), fixed before the search.
.flood_scales <- function(cat, reference = NULL) {
  s <- cat$settings
  tol <- s$tolerance[.flood_components]
  scale <- .flood_pen(tol, s$loss_form)
  if (s$response == "log_ratio") {
    scale[["response"]] <- .flood_pen(log(1 + tol[["response"]]), s$loss_form)
  }
  if (!is.null(s$scale_values)) {
    given <- s$scale_values
    .check(is.numeric(given) && all(names(given) %in% .flood_components) &&
             all(is.finite(given) & given > 0), "scale_values must be positive and named")
    scale[names(given)] <- given
  } else if (s$scale == "reference") {
    .check(!is.null(reference), "scale = reference needs a reference simulation")
    raw <- .flood_raw(cat, reference)
    .check(!is.null(raw), "The reference simulation is not finite on the scored steps")
    scale <- pmax(raw, 0.05 * scale)
  }
  scale
}

# The raw component values for a simulation: for each, the sum over scored events of the event
# weight times the loss (equal to the class-weighted mean of class means), or NULL when the
# simulation is not finite on a step the catalogue reads.
.flood_raw <- function(cat, sim, detail = FALSE) {
  rows <- if (detail) sort(unique(c(cat$sim_rows, cat$false$rows))) else cat$sim_rows
  if (length(sim) != cat$n || !all(is.finite(sim[rows]))) return(NULL)
  scored <- which(cat$table$quality_status == "ok")
  if (!detail && !is.null(cat$native)) {
    losses <- .flood_native_losses(cat, sim)
  } else {
    cols <- as.list(cat$table)
    rows <- lapply(scored, function(r) .flood_row(cat, r, sim, cols, detail))
    losses <- do.call(rbind, lapply(rows, `[[`, "loss"))
  }
  w <- cat$table$event_weight[scored]
  # The false component reads steps no event reads; it is evaluated only when it has weight, so a
  # non-finite step outside the events does not invalidate a candidate that ignores it.
  use_false <- cat$settings$component_weights[["false"]] > 0 || detail
  raw <- c(colSums(w * losses), false = if (use_false) .flood_false_loss(cat, sim) else 0)
  raw <- raw[.flood_components]
  if (detail) {
    d <- do.call(rbind, lapply(rows, `[[`, "detail"))
    attr(raw, "events") <- cbind(d, stats::setNames(as.data.frame(losses),
                                                    paste0("loss_", colnames(losses))))
  }
  raw
}

#' The flood-response objective
#'
#' @param catalogue From `.flood_prepare()`.
#' @param reference A reference simulation, only for `scale = "reference"`.
#' @return A list: `score` (a function of the simulated flow, 1e30 when it is not finite on a step
#'   the catalogue reads), `terms` (the scaled components, or NULL), `name`, the catalogue, the
#'   scales and the component weights.
#' @noRd
.flood_response_objective <- function(catalogue, reference = NULL) {
  .check(inherits(catalogue, "flood_catalogue"), "catalogue must come from .flood_prepare()")
  catalogue$native <- .flood_native_args(catalogue)
  s <- catalogue$settings
  w <- s$component_weights
  .check(w[["false"]] == 0 || length(catalogue$false$rows) > 0,
         "The false component has no steps outside the events to score")
  scale <- .flood_scales(catalogue, reference)
  terms <- function(sim) {
    raw <- .flood_raw(catalogue, sim)
    if (is.null(raw)) return(NULL)
    raw / scale
  }
  score <- function(sim) {
    t <- terms(sim)
    if (is.null(t)) return(1e+30)
    sum(w * t)
  }
  used <- names(w)[w > 0]
  b <- catalogue$boundaries
  kind <- if (b$warning_classes) " (warning thresholds)" else " (flood magnitude, not warning)"
  name <- sprintf("flood_response: %s over %d events (%s, %s); classes by %s%s",
                  paste(sprintf("%g x %s", w[used], used), collapse = " + "),
                  sum(catalogue$table$quality_status == "ok"), s$response, s$loss_form,
                  b$method, kind)
  list(score = score, terms = terms, name = name, catalogue = catalogue, scales = scale,
       weights = w, events = sum(catalogue$table$quality_status == "ok"))
}

# The diagnostic table for a simulation: one row per catalogue row, with the observed quantities,
# the simulated ones, every error, each loss and the rising-limb crossing times at 25, 50 and 75
# per cent of the rise (against the observed rise, and against each hydrograph's own).
.flood_diagnose <- function(cat, sim, levels = c(0.25, 0.5, 0.75)) {
  raw <- .flood_raw(cat, sim, detail = TRUE)
  .check(!is.null(raw), "The simulation is not finite on the steps the catalogue reads")
  ev <- attr(raw, "events")
  t <- cat$table
  out <- merge(t, ev, by = "event_id", all.x = TRUE, sort = FALSE)
  out <- out[order(out$event_id), ]
  for (lv in levels) {
    tag <- sprintf("%02d", round(100 * lv))
    cr <- t(vapply(seq_len(nrow(out)), function(k) {
      if (!identical(out$quality_status[k], "ok")) return(rep(NA_real_, 4))
      i <- seq.int(out$peak_window_start_index[k], out$observed_peak_index[k])
      first <- function(x, level) {
        h <- which(x >= level)
        if (length(h)) i[min(h)] else NA_integer_
      }
      o_common <- first(cat$observed[i], out$observed_baseline[k] + lv * out$observed_peak_rise[k])
      sw <- seq.int(out$peak_window_start_index[k], out$peak_window_end_index[k])
      fs <- function(level) {
        h <- which(sim[sw] >= level)
        if (length(h)) sw[min(h)] else NA_integer_
      }
      s_common <- fs(out$observed_baseline[k] + lv * out$observed_peak_rise[k])
      s_own <- if (out$simulated_rise[k] > 0) fs(out$simulated_baseline[k] +
                                                   lv * out$simulated_rise[k]) else NA_integer_
      o_own <- o_common
      c(common = (s_common - o_common) * cat$dt, own = (s_own - o_own) * cat$dt,
        missing_common = is.na(s_common), missing_own = is.na(s_own))
    }, numeric(4)))
    out[[paste0("cross_err_h_", tag)]] <- cr[, 1]
    out[[paste0("cross_err_own_h_", tag)]] <- cr[, 2]
    out[[paste0("cross_missing_", tag)]] <- cr[, 3] == 1
  }
  attr(out, "components") <- raw
  out
}

# What a flood_response calibration records of its catalogue: the table of events (with the
# reason for each exclusion), how the classes were set, the requested and effective class and
# component weights, the scales and the settings. It is what the log and the report read.
.flood_record <- function(obj) {
  cat <- obj$catalogue
  list(table = cat$table, boundaries = cat$boundaries, class_weights = cat$weights,
       component_weights = obj$weights, scales = obj$scales, floors = cat$floors,
       settings = cat$settings, response_h = cat$response_h)
}

# Stage C: a feasibility ranking. A candidate that keeps the continuous fit inside its limits is
# ranked by its objective; one that does not is ranked below every feasible candidate, by how far
# it is outside (1e6 + the violation). This is a ranking rule, not a hard constraint: the search
# can still pass through infeasible points, and a start that is already infeasible is pulled back.
# The limits: the rise in (1 - NSE) over the reference simulation, and the absolute volume bias.
.constraint_setup <- function(constraint, observed, keep, reference) {
  if (is.null(constraint)) {
    return(NULL)
  }
  .check(is.list(constraint) && all(names(constraint) %in% c("nse_rise", "bias", "reference")),
         "constraint must be a list of nse_rise, bias and reference")
  limits <- c(nse_rise = constraint$nse_rise %||% 0.05, bias = constraint$bias %||% 0.05)
  .check(is.numeric(limits) && all(is.finite(limits) & limits > 0),
         "the constraint limits must be positive numbers")
  ref <- constraint$reference %||% reference()
  .check(is.numeric(ref) && length(ref) == length(observed),
         "the constraint needs a reference simulation as long as the record")
  obs <- observed[keep]
  list(limits = limits, obs = obs, keep = keep, ref_loss = .nse_loss(ref[keep], obs),
       ref_bias = sum(ref[keep]) / sum(obs) - 1)
}

# 1 - NSE on the kept rows.
.nse_loss <- function(sim, obs) {
  sum((sim - obs)^2) / sum((obs - mean(obs))^2)
}

# The two excesses over the limits, each as a share of its limit, and the measures themselves.
.constraint_measures <- function(con, all_sim) {
  sim <- all_sim[con$keep]
  rise <- .nse_loss(sim, con$obs) - con$ref_loss
  bias <- sum(sim) / sum(con$obs) - 1
  excess <- c(max(0, rise - con$limits[["nse_rise"]]) / con$limits[["nse_rise"]],
              max(0, abs(bias) - con$limits[["bias"]]) / con$limits[["bias"]])
  list(rise = rise, bias = bias, violation = sum(excess), feasible = all(excess == 0))
}

# The score a trial gets: its own when feasible, 1e6 + the violation when not.
.constrain <- function(val, all_sim, con) {
  if (is.null(con) || !is.finite(val)) {
    return(val)
  }
  m <- .constraint_measures(con, all_sim)
  if (m$feasible) val else 1e6 + m$violation
}

# The constraint's record for the result: limits, the reference's own loss and bias, and where
# the fitted model stands.
.constraint_record <- function(con, model, forcing, flow, begin) {
  if (is.null(con)) {
    return(NULL)
  }
  sim <- .quietly(.run_flow(model, forcing, suppressWarnings(begin(model)), flow))
  m <- .constraint_measures(con, sim)
  list(constraint = c(as.list(con$limits), list(
    reference_loss = con$ref_loss, reference_bias = con$ref_bias, loss_rise = m$rise,
    volume_bias = m$bias, violation = m$violation, feasible = m$feasible
  )))
}

#' Diagnose a model against the flood-response catalogue
#'
#' Scores one model on the events the flood-response objective of [calibrate_pdm()] would score,
#' and says where it is weak. Use it to see why a flood-response calibration did badly, or to
#' compare a model on a validation record with the catalogue's classes frozen from calibration
#' (give the validation record's `forcing` and `observed`, and `flood_settings` carrying the
#' calibration's `classification` boundaries).
#'
#' @param config A configuration list.
#' @param forcing,observed,warmup As in [calibrate_pdm()].
#' @param flood_settings,events,event_screen,mask,band As in [calibrate_pdm()].
#' @param freeze A `flood_response` record from a calibration (`fit$flood_response`), to score
#'   on that calibration's class boundaries and settings, as a validation must: the boundaries
#'   come from the calibration observations only. Overrides `flood_settings`.
#' @param flow The flow column scored.
#' @param start,start_flow,baseflow_fraction,soil_fraction How the run starts, as in
#'   [calibrate_pdm()].
#' @return A `pdm_flood_diagnostics`: `events` (one row per event: the observed and simulated
#'   peak, baseline, rise, response ratio, peak, timing and volume errors, each loss, and the
#'   rising-limb crossing errors at 25, 50 and 75 per cent), `components` (the scaled loss of each
#'   component), `score` (the composite), `flags` (a table of what looks wrong, with the reason
#'   and a count), `catalogue` (the record the calibration logs), and `observed` and `simulated`,
#'   the two flow series. Each row of `events` also carries `contribution`, its share of the
#'   composite; the shares add up to `score`. The flags are prompts to look, not verdicts.
#'   `plot()` draws three views of it.
#' @seealso [calibrate_pdm()]
#' @export
flood_diagnostics <- function(config, forcing, observed, warmup = 0, flood_settings = list(),
                              events = NULL, event_screen = list(), mask = NULL, band = NULL,
                              freeze = NULL, flow = c("q_m3s", "q_end_m3s"),
                              start = c("flow", "soil"),
                              start_flow = NULL, baseflow_fraction = 0.7, soil_fraction = 0.5) {
  flow <- match.arg(flow)
  start <- match.arg(start)
  flood_settings <- .flood_frozen(freeze, flood_settings)
  model <- pdm_from_config(config)
  state <- .start_state(model, start, start_flow %||% .default_start_flow(observed, start, mask),
                        baseflow_fraction, soil_fraction)
  sim <- .quietly(.run_flow(model, forcing, state, flow))
  cat <- .flood_prepare(events, forcing$rain, observed, warmup, model@dt, model@area_km2,
                        if ("time" %in% names(forcing)) forcing$time, mask, event_screen,
                        flood_settings, band)
  reference <- if (identical(cat$settings$scale, "reference")) sim
  obj <- .flood_response_objective(cat, reference)
  table <- .flood_diagnose(cat, sim)
  record <- .flood_record(obj)
  table$contribution <- .flood_contribution(table, record$component_weights, record$scales)
  keep <- seq_along(observed) > warmup & is.finite(observed)
  structure(list(
    events = table, components = obj$terms(sim), score = obj$score(sim),
    flags = .flood_flags(cat, table, sim, observed, keep), catalogue = record,
    name = obj$name, observed = observed, simulated = sim
  ), class = "pdm_flood_diagnostics")
}

# What a report needs of each event's result: the simulated peak and its timing, the response
# ratio, each loss and the event's share of the composite.
.flood_event_results <- function(cat, sim, record) {
  table <- .flood_diagnose(cat, sim)
  table$contribution <- .flood_contribution(table, record$component_weights, record$scales)
  keep <- c("event_id", "matched", "simulated_peak", "simulated_peak_index", "simulated_baseline",
            "response_ratio", "timing_error_h", "negative_rise", "contribution",
            grep("^loss_", names(table), value = TRUE))
  table[table$quality_status == "ok", intersect(keep, names(table)), drop = FALSE]
}

# The settings of a calibration's record with its class boundaries held, so a validation or a
# comparison scores on the calibration's classes. Thresholds stay thresholds; every other route
# becomes fixed flows.
.flood_frozen <- function(record, settings) {
  if (is.null(record)) {
    return(settings)
  }
  b <- record$boundaries
  out <- record$settings
  cl <- out$classification
  cl$method <- if (identical(b$method, "threshold")) "threshold" else "fixed"
  if (cl$method == "threshold") cl$thresholds <- b$breaks else cl$fixed <- b$breaks
  out$classification <- cl
  out
}

# What looks wrong, each with its count and a plain reason. Thresholds are prompts, not rules.
.flood_flags <- function(cat, table, sim, observed, keep) {
  bias <- sum(sim[keep]) / sum(observed[keep]) - 1
  .flood_flags_table(table, cat$settings$peaks$timing_cap, cat$response_h,
                     length(cat$weights$absent), isTRUE(cat$weights$influence_warn), bias)
}

# The flags from an event table alone, so a report can raise them from a logged calibration. A
# missing `bias` leaves the water-balance flag out.
.flood_flags_table <- function(table, cap, response_h, n_absent, influence_warn, bias = NA_real_) {
  ok <- table$quality_status == "ok"
  n <- sum(ok)
  count <- function(x) sum(ok & x, na.rm = TRUE)
  capped <- abs(table$timing_error_h / response_h) >= cap - 1e-9
  under <- table$response_ratio < 0.5
  over <- table$response_ratio > 2
  flag <- function(name, hit, count, reason) {
    if (isTRUE(hit)) data.frame(flag = name, count = as.integer(count), reason = reason)
  }
  out <- rbind(
    flag("no_events", n == 0L, 1L, "No event could be scored: the objective has nothing to fit."),
    flag("few_events", n > 0L && n < 5L, n,
         "Fewer than five events are scored: the weights rest on very little."),
    flag("empty_classes", n_absent > 0L, n_absent,
         "Some classes have no events; their weight was renormalised or pooled."),
    flag("influential_event", influence_warn, 1L,
         "One event carries more than the warning share of the objective."),
    flag("no_simulated_peak", count(!table$matched) > 0L, count(!table$matched),
         "Events with no simulated peak in their window: the model does not respond."),
    flag("timing_at_cap", count(capped) > 0L, count(capped),
         "Events whose timing error reached the cap: the loss no longer says how far."),
    flag("response_under", count(under) > 0L, count(under),
         "Events where the simulated rise is under half the observed rise."),
    flag("response_over", count(over) > 0L, count(over),
         "Events where the simulated rise is over twice the observed rise."),
    flag("negative_rise", count(table$negative_rise) > 0L, count(table$negative_rise),
         "Events where the simulated peak is below its own baseline."),
    flag("volume_bias", is.finite(bias) && abs(bias) > 0.1, 1L,
         sprintf("The water balance is off by %.0f%% over the record.", 100 * bias))
  )
  if (is.null(out)) data.frame(flag = character(0), count = integer(0), reason = character(0))
  else out
}

#' @export
print.pdm_flood_diagnostics <- function(x, ...) {
  cat("Flood-response diagnostics\n", x$name, "\n", sep = "")
  cat(sprintf("Composite %.4g over %d events scored of %d in the catalogue\n", x$score,
              sum(x$events$quality_status == "ok"), nrow(x$events)))
  cat("Components (scaled): ", paste(sprintf("%s %.3g", names(x$components), x$components),
                                     collapse = ", "), "\n", sep = "")
  if (nrow(x$flags)) {
    cat("Flags:\n")
    cat(paste0("  ", x$flags$flag, " (", x$flags$count, "): ", x$flags$reason), sep = "\n")
  } else {
    cat("No flags raised.\n")
  }
  invisible(x)
}
