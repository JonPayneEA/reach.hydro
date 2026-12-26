# ============================================================ #
# Tool:         flood_response_prepare
# Description:  The fixed observed-event catalogue of the flood_response objective: one row per
#               observed flood peak, with its windows, baseline, class and weight
# Flode Module: reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-12-15
# Modified:     2026-12-15 - First version (reference implementation in R)
# Tier:         1
# Inputs:       Events from find_events(); observed flow (m3/s); settings
# Outputs:      A flood catalogue: a table, its index windows, the weights and the scales
# Dependencies: stats
# ============================================================ #

# The catalogue is made once, from observations alone. Nothing in it depends on a candidate
# simulation: the events, their windows, baselines, peaks, classes, weights and scales are fixed
# before the search starts, so every parameter set answers the same question. Every constant
# below that is not taken from a published method is a Decision (see the methods book): it is
# configurable, recorded in the catalogue and logged.

# The names of the loss components of the flood_response objective, in the order they are kept.
.flood_components <- c("response", "peak", "timing", "shape", "volume", "false")

# Component weights of the two named profiles. `reduced` leaves out the absolute peak, which
# differs from the response (peak rise) only by the baseline; `full` keeps both.
.flood_profiles <- list(
  reduced = c(response = 0.40, peak = 0, timing = 0.25, shape = 0.20, volume = 0.15, false = 0),
  full = c(response = 0.30, peak = 0.20, timing = 0.20, shape = 0.15, volume = 0.15, false = 0)
)

# The defaults. Class weights, tolerances, profile weights and the window rules are experimental
# Decisions, not published values.
.flood_defaults <- function() {
  list(
    classification = list(
      method = "auto", thresholds = NULL, qmed = NULL, fixed = NULL, breaks = c(0.5, 1, 2),
      probabilities = c(0.5, 0.8, 0.95)
    ),
    class_weights = c(small = 0.10, moderate = 0.20, significant = 0.30, large = 0.40),
    missing_class_policy = "renormalise_and_report",
    min_class_events = 3L, influence_warn = 0.25,
    baseline = list(window = 0.5, min_steps = 2L, max_hours = 24),
    peaks = list(prominence = 0.25, separation = 1, extend = 1, shape_recession = 2,
                 timing_cap = 3, timing_loss = "capped", timing_cap_outer = NULL),
    min_rise_share = 0.02,
    response = "relative", loss_form = "squared",
    profile = "reduced", component_weights = NULL,
    tolerance = c(response = 0.5, peak = 0.5, timing = 1, shape = 0.5, volume = 0.5, false = 0.5),
    scale = "tolerance", scale_values = NULL,
    asymmetry = c(under = 1, over = 1),
    peak_band = "off", band_blend = 0.25,
    volume_basis = "total",
    false_basis = "mean", false_reference_hours = 168, event_unit = "peak"
  )
}

# Merges the user's settings over the defaults: a named list or vector is merged name by name.
.flood_merge_settings <- function(x) {
  .check(is.list(x), "flood_response settings must be a list")
  d <- .flood_defaults()
  bad <- setdiff(names(x), names(d))
  .check(!length(bad), paste("Unknown flood_response setting:", toString(bad)))
  out <- d
  for (nm in names(x)) {
    merged <- (is.list(d[[nm]]) || (is.numeric(d[[nm]]) && !is.null(names(d[[nm]])))) &&
      !is.null(x[[nm]])
    if (!merged) {
      out[nm] <- list(x[[nm]])
      next
    }
    worse <- setdiff(names(x[[nm]]), names(d[[nm]]))
    .check(!length(worse), sprintf("Unknown names in %s: %s", nm, toString(worse)))
    out[[nm]][names(x[[nm]])] <- x[[nm]]
  }
  out
}

# Checks the classification settings: the route, the multiples of QMED, the quantile
# probabilities, any thresholds and any supplied QMED.
.flood_check_classification <- function(cl) {
  increasing <- function(x, n) {
    is.numeric(x) && length(x) == n && all(is.finite(x)) && !is.unsorted(x, strictly = TRUE)
  }
  .check(cl$method %in% c("auto", "threshold", "qmed", "event_quantile", "fixed"),
         "classification method must be auto, threshold, qmed, event_quantile or fixed")
  .check(is.null(cl$fixed) || (increasing(cl$fixed, 3) && all(cl$fixed > 0)),
         "classification fixed boundaries must be three increasing positive flows, m3/s")
  .check(increasing(cl$breaks, 3) && all(cl$breaks > 0),
         "classification breaks must be three increasing positive multiples of QMED")
  .check(increasing(cl$probabilities, 3) && all(cl$probabilities > 0 & cl$probabilities < 1),
         "classification probabilities must be three increasing values in (0, 1)")
  .check(is.null(cl$thresholds) || (increasing(cl$thresholds, 3) && all(cl$thresholds > 0)),
         "classification thresholds must be three increasing positive flows, m3/s")
  .check(is.null(cl$qmed) || .scalar(cl$qmed, 0, strict = TRUE),
         "a supplied QMED must be a positive flow, m3/s")
}

# Checks the scalar settings: class weights and policy, window rules, loss and scale choices.
.flood_check_scalars <- function(out) {
  cw <- out$class_weights
  .check(is.numeric(cw) && length(cw) == 4 && !is.null(names(cw)) &&
           all(is.finite(cw) & cw >= 0) && sum(cw) > 0,
         "class_weights must be four nonnegative numbers named for the classes, not all zero")
  .check(out$missing_class_policy %in% c("error", "renormalise_and_report",
                                         "pool_adjacent_classes"),
         "missing_class_policy must be error, renormalise_and_report or pool_adjacent_classes")
  .check(.scalar(out$min_class_events, 1) && .scalar(out$influence_warn, 0, 1, strict = TRUE),
         "min_class_events must be 1 or more and influence_warn a share in (0, 1]")
  .flood_check_rules(out)
}

# Checks the baseline and peak rules.
.flood_check_rules <- function(out) {
  b <- out$baseline
  .check(.scalar(b$window, 0, strict = TRUE) && .scalar(b$min_steps, 1) &&
           .scalar(b$max_hours, 0, strict = TRUE),
         "baseline window, min_steps and max_hours must be positive numbers")
  p <- out$peaks
  .check(.scalar(p$prominence, 0, 1) && .scalar(p$separation, 0) && .scalar(p$extend, 0) &&
           .scalar(p$shape_recession, 0, strict = TRUE) && .scalar(p$timing_cap, 0, strict = TRUE),
         "peaks settings must be nonnegative numbers, prominence a share")
  .check(p$timing_loss %in% c("capped", "huber"), "peaks$timing_loss must be capped or huber")
  .check(is.null(p$timing_cap_outer) || (.scalar(p$timing_cap_outer, 0, strict = TRUE) &&
                                           p$timing_cap_outer >= p$timing_cap),
         "peaks$timing_cap_outer must be a number of at least timing_cap")
  .check(.scalar(out$min_rise_share, 0, 1, strict = TRUE),
         "min_rise_share must be a share in (0, 1]")
  .flood_check_choices(out)
}

# Checks the choices: the response loss, the scale rule, the tolerances and the options.
.flood_check_choices <- function(out) {
  .check(out$response %in% c("relative", "relative_squared", "log_ratio"),
         "response must be relative or log_ratio")
  .check(out$scale %in% c("tolerance", "reference"), "scale must be tolerance or reference")
  .check(is.numeric(out$tolerance) && all(is.finite(out$tolerance) & out$tolerance > 0),
         "tolerance values must be positive")
  .check(is.numeric(out$asymmetry) && all(out$asymmetry >= 0) && sum(out$asymmetry) > 0,
         "asymmetry weights must be nonnegative, not both zero")
  .check(out$peak_band %in% c("off", "soft"), "peak_band must be off or soft")
  .check(.scalar(out$band_blend, 0, 1), "band_blend must be a share between 0 and 1")
  .check(out$volume_basis %in% c("total", "excess"), "volume_basis must be total or excess")
  .check(out$loss_form %in% c("squared", "absolute"), "loss_form must be squared or absolute")
  .check(out$false_basis %in% c("mean", "reference", "episode"),
         "false_basis must be mean, reference or episode")
  .check(.scalar(out$false_reference_hours, 0, strict = TRUE),
         "false_reference_hours must be a positive number of hours")
  .check(out$event_unit %in% c("peak", "episode"), "event_unit must be peak or episode")
}

# The component weights: a named profile, or the user's own (components left out get zero).
.flood_component_weights <- function(w, profile) {
  if (is.null(w)) {
    .check(profile %in% names(.flood_profiles), "profile must be reduced or full")
    return(.flood_profiles[[profile]])
  }
  .check(is.numeric(w) && !is.null(names(w)) && all(names(w) %in% .flood_components) &&
           all(is.finite(w) & w >= 0) && sum(w) > 0,
         "component_weights must be nonnegative, named for the components, not all zero")
  full <- stats::setNames(rep(0, length(.flood_components)), .flood_components)
  full[names(w)] <- w
  full
}

# The full, checked settings: the user's over the defaults.
.flood_settings <- function(x = list()) {
  out <- .flood_merge_settings(x)
  .flood_check_classification(out$classification)
  .flood_check_scalars(out)
  out$class_weights <- out$class_weights[c("small", "moderate", "significant", "large")]
  if (out$response == "relative_squared") out$response <- "relative"
  out$component_weights <- .flood_component_weights(out$component_weights, out$profile)
  out
}

# The baseline of an event: the median flow over the steps just before its flow window, the same
# steps in the observed and the simulated series. The window is `window` response times long
# (at least `min_steps`, at most `max_hours`) and lies after the warm-up. Where it overlaps an
# earlier event, or has fewer than `min_steps` usable observations, the baseline is the flow at
# the start of the event's window, and the row says so.
.flood_baseline <- function(ok, start, prev_end, warmup, dt, response_h, b) {
  nb <- ceiling(b$window * response_h / dt)
  nb <- min(max(nb, b$min_steps), max(floor(b$max_hours / dt), b$min_steps))
  lo <- max(start - nb, warmup + 1L, 1L)
  hi <- start - 1L
  idx <- if (hi >= lo) seq.int(lo, hi) else integer(0)
  usable <- idx[ok[idx]]
  reason <- ""
  if (length(idx) && prev_end >= lo) {
    reason <- "baseline window overlaps the previous event"
  } else if (length(usable) < b$min_steps) {
    reason <- "fewer than min_steps usable observations before the event"
  }
  if (!nzchar(reason)) {
    return(list(idx = usable, start = lo, end = hi, fallback = FALSE, reason = ""))
  }
  pick <- if (ok[start]) start else integer(0)
  list(idx = pick, start = start, end = start, fallback = TRUE, reason = reason)
}

# The prominence of the local maximum at run `j` of the run values `v`: its height over the
# higher of the lowest points between it and the nearest higher value on each side (or the ends).
.flood_prominence <- function(v, j) {
  m <- length(v)
  left <- v[j]
  right <- v[j]
  if (j > 1L) {
    h <- which(v[seq_len(j - 1L)] > v[j])
    left <- min(v[seq.int(if (length(h)) max(h) else 1L, j)])
  }
  if (j < m) {
    h <- which(v[(j + 1L):m] > v[j])
    right <- min(v[seq.int(j, if (length(h)) j + min(h) else m)])
  }
  v[j] - max(left, right)
}

# The separate observed peaks of one event, by a fixed rule. `y` is the observed flow at the
# usable steps `pos` (increasing step numbers) of the event. A local maximum is kept when its
# prominence is at least `prominence` of the event rise above `base`, and it lies at least `gap`
# steps from every higher kept peak. The highest point is always kept. Returns the positions (in
# `pos`) of the kept peaks in time order.
.flood_find_peaks <- function(y, pos, base, prominence, gap) {
  runs <- rle(y)
  first <- cumsum(c(1L, utils::head(runs$lengths, -1L)))
  v <- runs$values
  m <- length(v)
  top <- which.max(v)
  if (m < 3L) {
    return(first[top])
  }
  cand <- which(v > c(-Inf, v[-m]) & v > c(v[-1L], -Inf))
  prom <- vapply(cand, function(j) .flood_prominence(v, j), numeric(1))
  big <- cand[prom >= prominence * (max(v) - base)]
  keep <- top
  for (j in big[order(-v[big], big)]) {
    far <- all(abs(pos[first[j]] - pos[first[keep]]) >= gap)
    if (j != top && max(v) > base && far) {
      keep <- c(keep, j)
    }
  }
  first[sort(keep)]
}

# The route of the classification: thresholds if given, then a supplied QMED, then QMED from the
# record (two complete water years needed), then the event peaks' own quantiles. Returns the
# method, the record's QMED estimate if one was made, and a note.
.flood_route <- function(cl, qmed, observed, dt, time) {
  if (cl$method != "auto") {
    return(list(method = cl$method, est = NULL, note = NULL))
  }
  if (!is.null(cl$thresholds)) {
    return(list(method = "threshold", est = NULL, note = NULL))
  }
  if (!is.null(qmed)) {
    return(list(method = "qmed", est = NULL, note = NULL))
  }
  est <- tryCatch(suppressWarnings(flow_markers(observed, dt, time, "QMED", complete = 0.9)),
                  error = function(e) NULL)
  if (is.null(est)) {
    return(list(method = "event_quantile", est = NULL,
                note = "fewer than two complete water years: QMED not estimable"))
  }
  list(method = "qmed", est = est, note = NULL)
}

# Class boundaries (m3/s) and how they were set, from the settings, a supplied QMED, the record or
# the events' own peaks. Never an invented warning threshold: only `threshold` gives warning
# classes, and every other route is a flood-magnitude (non-operational) classification.
.flood_boundaries <- function(cl, peaks, observed, dt, time, qmed = NULL) {
  qmed <- qmed %||% cl$qmed
  route <- .flood_route(cl, qmed, observed, dt, time)
  if (route$method == "threshold") {
    .check(!is.null(cl$thresholds), "classification method threshold needs thresholds")
    return(list(method = "threshold", breaks = unname(cl$thresholds), qmed = NA_real_,
                years = NA_integer_, warning_classes = TRUE, source = "supplied thresholds",
                note = NULL))
  }
  if (route$method == "fixed") {
    .check(!is.null(cl$fixed), "classification method fixed needs fixed boundaries")
    return(list(method = "fixed", breaks = unname(cl$fixed), qmed = NA_real_,
                years = NA_integer_, warning_classes = FALSE,
                source = "boundaries fixed from the calibration", note = NULL))
  }
  if (route$method == "qmed") {
    return(.flood_qmed_boundaries(cl, qmed, route$est, observed, dt, time))
  }
  .check(length(peaks) >= 2L, "event_quantile classification needs at least two events")
  list(method = "event_quantile",
       breaks = unname(stats::quantile(peaks, cl$probabilities, type = 7)), qmed = NA_real_,
       years = NA_integer_, warning_classes = FALSE,
       source = sprintf("quantiles %s of %d calibration event peaks",
                        toString(format(cl$probabilities)), length(peaks)),
       note = route$note)
}

# Boundaries as multiples of QMED: a supplied one, or the median of the calibration record's
# complete water-year maxima (flow_markers()), with the year count recorded.
.flood_qmed_boundaries <- function(cl, qmed, est, observed, dt, time) {
  years <- NA_integer_
  note <- NULL
  source <- "supplied"
  if (is.null(qmed)) {
    est <- est %||% flow_markers(observed, dt, time, "QMED", complete = 0.9)
    years <- attr(est, "years")
    qmed <- est$value[[1L]]
    source <- sprintf("median of %d complete water-year maxima of the calibration record", years)
    if (years < 10) {
      note <- sprintf("QMED from %d complete years is uncertain (fewer than 10)", years)
    }
  }
  .check(is.finite(qmed) && qmed > 0, "QMED must be a positive flow")
  list(method = "qmed", breaks = cl$breaks * qmed, qmed = qmed, years = years,
       warning_classes = FALSE, source = source, note = note)
}

# The class (1 to 4) of each flow by the boundaries: below the first is 1, at or above the third
# is 4. Repeated boundaries leave the classes between them empty.
.flood_class_of <- function(peak, breaks) findInterval(peak, breaks) + 1L

# Groups the classes for weighting. `n` is the event count of each class. Under the pooling
# policy an empty class joins its lower neighbour (the lowest joins the first non-empty class);
# whatever the policy, a group with fewer than `min_events` events joins the nearest lower
# non-empty group (the nearest higher for the lowest). Returns the group id of each class.
.flood_pool_groups <- function(n, policy, min_events) {
  group <- seq_along(n)
  merge_into <- function(g, to) group[group == g] <<- to
  if (policy == "pool_adjacent_classes") {
    for (g in rev(which(n == 0L))) {
      merge_into(group[g], group[if (g > 1L) g - 1L else min(which(n > 0L))])
    }
  }
  repeat {
    s <- tapply(n, group, sum)
    sparse <- as.integer(names(s)[s > 0 & s < min_events])
    if (!length(sparse)) {
      break
    }
    g <- max(sparse)
    others <- setdiff(as.integer(names(s)[s > 0]), g)
    if (!length(others)) {
      break
    }
    below <- others[others < g]
    merge_into(g, if (length(below)) max(below) else min(others))
  }
  group
}

# Weights each scored event so that the class means, weighted, make the event term:
# J = sum over groups of W_g * mean(L_e in g) = sum_e w_e L_e. Sparse groups are pooled and empty
# ones handled by the policy (see .flood_pool_groups()). Returns the event weights, the effective
# class weights and what was missing.
.flood_event_weights <- function(class, class_weights, policy, min_events, influence_warn) {
  n <- tabulate(class, nbins = length(class_weights))
  empty <- toString(names(class_weights)[n == 0L])
  .check(policy != "error" || all(n > 0L),
         paste("No event in class", empty, "and missing_class_policy is error"))
  group <- .flood_pool_groups(n, policy, min_events)
  size <- tapply(n, group, sum)
  alive <- as.integer(names(size)[size > 0])
  requested <- class_weights / sum(class_weights)
  member_sum <- vapply(group, function(g) sum(requested[group == g]), numeric(1))
  gw <- vapply(alive, function(g) sum(requested[group == g]), numeric(1))
  group_weight <- stats::setNames(gw / sum(gw), alive)
  at <- as.character(group[class])
  w_event <- as.numeric(group_weight[at] / size[at])
  in_alive <- group %in% alive
  effective <- ifelse(in_alive, group_weight[as.character(group)] * requested / member_sum, 0)
  list(weight = w_event, group = group, counts = n, requested = requested,
       effective = unname(as.numeric(effective)), absent = names(class_weights)[!in_alive],
       unsupported = 1 - sum(gw), ess = 1 / sum(w_event^2), max_weight = max(w_event),
       influence_warn = max(w_event) > influence_warn)
}

# Whether one event can be scored, with the reason when it cannot, and when it can its usable
# steps (finite and unmasked, within its flow window).
.flood_event_status <- function(ev, e, use, flags, ctx) {
  out <- function(reason) list(status = "excluded", reason = reason, usable = NULL)
  if (!use[e]) {
    return(out(paste0("screened out", if (nzchar(flags[e])) paste0(": ", flags[e]) else "")))
  }
  if (ev$flow_start[e] <= ctx$warmup) {
    return(out("starts within the warm-up"))
  }
  if (ev$flow_end[e] > ctx$n) {
    return(out("runs past the end of the record"))
  }
  i <- seq.int(ev$flow_start[e], ev$flow_end[e])
  i <- i[is.finite(ctx$observed[i])]
  if (length(i) >= 2L && !ctx$ok[i[which.max(ctx$observed[i])]]) {
    return(out("peak masked"))
  }
  i <- i[ctx$ok[i]]
  if (length(i) < 2L) {
    return(out("fewer than two usable observations"))
  }
  list(status = "ok", reason = "", usable = i)
}

# The end of the window in which a simulated peak is matched to the last observed peak of an
# event: on past the event's flow window by up to `extend` response times, to the lowest flow
# before the observed flow rises again by more than 5 per cent (the rule of find_events() for a
# new rise), so a late simulated peak is still matched but a new observed response is not.
.flood_match_end <- function(observed, ok, flow_end, limit) {
  if (limit <= flow_end) {
    return(flow_end)
  }
  tail <- seq.int(flow_end + 1L, limit)
  tail <- tail[ok[tail]]
  if (!length(tail)) {
    return(flow_end)
  }
  y <- observed[tail]
  up <- which(y > cummin(y) * 1.05)
  upto <- if (length(up)) seq_len(min(up) - 1L) else seq_along(y)
  max(flow_end, tail[upto][which.min(y[upto])])
}

# One row (and its windows) for the observed peak of the segment [start, end] of an event. The
# kept peaks only split the event; the observed peak of a segment is its highest flow.
.flood_peak_row <- function(head, usable, bl, base_obs, start, end, mend, ctx, steps, floors) {
  obs <- ctx$observed
  vol <- usable[usable >= start & usable <= end]
  pj <- vol[which.max(obs[vol])]
  shp <- vol[vol <= pj + steps$recession]
  rise <- obs[pj] - base_obs
  excluded <- rise < floors[["rise"]]
  why <- if (excluded) {
    sprintf("rise %.3g m3/s is below the floor %.3g m3/s", rise, floors[["rise"]])
  } else {
    bl$reason
  }
  band <- c(NA_real_, NA_real_)
  if (!is.null(ctx$band)) {
    band <- obs[pj] * (1 + c(ctx$band$lower[pj], ctx$band$upper[pj]))
  }
  dt_s <- ctx$dt * 3600
  stop_at <- max(mend, start)
  row <- cbind(head, data.frame(
    baseline_start_index = bl$start, baseline_end_index = bl$end,
    peak_window_start_index = start, peak_window_end_index = stop_at,
    shape_window_start_index = min(shp), shape_window_end_index = max(shp),
    volume_window_start_index = min(vol), volume_window_end_index = max(vol),
    observed_peak = obs[pj], observed_peak_index = pj, observed_baseline = base_obs,
    observed_peak_rise = rise, observed_total_volume = sum(obs[vol]) * dt_s,
    observed_excess_volume = sum(pmax(obs[vol] - base_obs, 0)) * dt_s,
    response_time_hours = ctx$response_h,
    quality_status = if (excluded) "excluded" else "ok",
    exclusion_reason = if (excluded) why else "", note = if (excluded) "" else why,
    rating_lower = band[1L], rating_upper = band[2L]
  ))
  list(row = row, win = list(baseline = bl$idx, peak = seq.int(start, stop_at), shape = shp,
                             volume = vol))
}

# The rows of the catalogue for one scored event: a row for each separate observed peak, with the
# windows of each (matching, shape and volume) and the observed quantities. Returns one excluded
# row where no baseline can be found.
.flood_event_rows <- function(e, ev, usable, ctx, steps, floors) {
  s <- ctx$settings
  head <- data.frame(parent_event_id = e, event_start_index = ev$flow_start[e],
                     event_end_index = ev$flow_end[e])
  bl <- .flood_baseline(ctx$ok, ev$flow_start[e], steps$prev_end[e], ctx$warmup, ctx$dt,
                        ctx$response_h, s$baseline)
  if (!length(bl$idx)) {
    return(list(table = cbind(head, .flood_empty_row("excluded",
                                                     "no usable baseline observation")),
                windows = list(NULL)))
  }
  obs <- ctx$observed
  base_obs <- stats::median(obs[bl$idx])
  kept <- usable[.flood_find_peaks(obs[usable], usable, base_obs, s$peaks$prominence, steps$gap)]
  cut <- vapply(seq_len(max(length(kept) - 1L, 0L)), function(j) {
    between <- usable[usable > kept[j] & usable < kept[j + 1L]]
    if (length(between)) between[which.min(obs[between])] else kept[j]
  }, numeric(1))
  starts <- c(ev$flow_start[e], cut + 1L)
  ends <- c(cut, ev$flow_end[e])
  limit <- min(ev$flow_end[e] + steps$extend, steps$next_start[e] - 1L, ctx$n)
  parts <- lapply(seq_along(kept), function(j) {
    mend <- if (j == length(kept)) {
      .flood_match_end(obs, ctx$ok, ev$flow_end[e], limit)
    } else {
      ends[j]
    }
    .flood_peak_row(head, usable, bl, base_obs, starts[j], ends[j], mend, ctx, steps, floors)
  })
  list(table = do.call(rbind, lapply(parts, `[[`, "row")), windows = lapply(parts, `[[`, "win"))
}

# The step counts the windows are built from, and each event's neighbours.
.flood_steps <- function(ev, ctx) {
  s <- ctx$settings
  list(
    gap = ceiling(s$peaks$separation * ctx$response_h / ctx$dt),
    extend = ceiling(s$peaks$extend * ctx$response_h / ctx$dt),
    recession = ceiling(s$peaks$shape_recession * ctx$response_h / ctx$dt),
    prev_end = vapply(seq_len(nrow(ev)), function(e) {
      before <- ev$flow_start < ev$flow_start[e]
      if (any(before)) max(ev$flow_end[before]) else 0L
    }, numeric(1)),
    next_start = vapply(seq_len(nrow(ev)), function(e) {
      after <- ev$flow_start > ev$flow_start[e]
      if (any(after)) min(ev$flow_start[after]) else ctx$n + 1L
    }, numeric(1))
  )
}

# The steps outside every event (and the response time after it) that score false responses: flow
# above the first class boundary, where no observed event stands.
.flood_false_rows <- function(ev, ctx, steps, marker) {
  zone <- logical(ctx$n)
  for (e in seq_len(nrow(ev))) {
    zone[seq.int(max(ev$flow_start[e], 1L), min(ev$flow_end[e] + steps$extend, ctx$n))] <- TRUE
  }
  list(rows = which(!zone & ctx$ok & seq_len(ctx$n) > ctx$warmup), marker = marker)
}

# The class, ratio to QMED and weight of each row, on the calibration observations only.
.flood_classify <- function(cat, ctx, time, qmed) {
  s <- ctx$settings
  scored <- cat$quality_status == "ok"
  bounds <- .flood_boundaries(s$classification, cat$observed_peak[scored], ctx$observed, ctx$dt,
                              time, qmed)
  known <- is.finite(bounds$qmed)
  cat$magnitude_ratio <- if (known) cat$observed_peak / bounds$qmed else NA_real_
  cat$incremental_magnitude <- if (known) cat$observed_peak_rise / bounds$qmed else NA_real_
  cat$class_index <- ifelse(scored, .flood_class_of(cat$observed_peak, bounds$breaks), NA_integer_)
  cat$event_class <- ifelse(scored, names(s$class_weights)[cat$class_index], NA_character_)
  # event_unit "peak": every observed peak is an event of its class. "episode": each parent
  # event counts once, in the class of its highest peak, and shares its weight equally among its
  # scored peaks, so a flood the segmentation split into many peaks does not outweigh a single one.
  parent <- cat$parent_event_id[scored]
  if (s$event_unit == "episode") {
    top <- tapply(cat$observed_peak[scored], parent, which.max)
    first <- vapply(names(top), function(p) which(parent == as.integer(p))[top[[p]]], numeric(1))
    cls <- cat$class_index[scored][first]
    pw <- .flood_event_weights(unname(cls), s$class_weights, s$missing_class_policy,
                               s$min_class_events, s$influence_warn)
    share <- stats::setNames(pw$weight, names(top))
    wts <- pw
    wts$weight <- as.numeric(share[as.character(parent)] / table(parent)[as.character(parent)])
    wts$ess <- 1 / sum(wts$weight^2)
    wts$max_weight <- max(wts$weight)
    wts$influence_warn <- wts$max_weight > s$influence_warn
  } else {
    wts <- .flood_event_weights(cat$class_index[scored], s$class_weights,
                                s$missing_class_policy, s$min_class_events, s$influence_warn)
  }
  cat$event_weight <- 0
  cat$event_weight[scored] <- wts$weight
  if (wts$influence_warn) {
    text <- paste("One event carries %.0f%% of the flood_response objective (more than %.0f%%);",
                  "the effective number of events is %.1f. The event is kept.")
    warning(sprintf(text, 100 * wts$max_weight, 100 * s$influence_warn, wts$ess), call. = FALSE)
  }
  list(table = cat, boundaries = bounds, weights = wts)
}

#' Prepare the fixed observed-event catalogue of the flood-response objective
#'
#' One row per observed flood peak, built once from observations alone, with the windows, the
#' baseline, the class and the weight each peak carries in the objective. Every event of the
#' record is listed, with the reason when it is not scored, so no event leaves the accounting
#' silently.
#'
#' @param events Events from [reach.forcing::find_events()], screened unless they carry a `use` column; `NULL`
#'   finds them from `rain` and `observed`.
#' @param rain Rain, mm per step, used only to find events.
#' @param observed Observed flow, m3/s, of the calibration period.
#' @param warmup Steps left out at the start.
#' @param dt Time step, hours.
#' @param area_km2 Catchment area, for [reach.forcing::find_events()].
#' @param time Optional times, for water years.
#' @param mask Optional logical, one value per step: `FALSE` steps are not scored.
#' @param screen Settings for [reach.forcing::screen_events()], or `NULL`.
#' @param settings Flood-response settings; see the methods book.
#' @param band Optional peak band from [peak_band()].
#' @param qmed Optional QMED, m3/s, established independently of the simulations.
#' @return A list of class `flood_catalogue`.
#' @noRd
.flood_prepare <- function(events, rain, observed, warmup, dt, area_km2 = NULL, time = NULL,
                           mask = NULL, screen = list(), settings = list(), band = NULL,
                           qmed = NULL) {
  s <- .flood_settings(settings)
  n <- length(observed)
  .check(is.numeric(observed) && n > 2L, "observed must be a numeric flow series")
  .check(.scalar(dt, 0, strict = TRUE), "dt must be a positive number of hours")
  .check(is.null(mask) || (is.logical(mask) && length(mask) == n),
         "mask must be logical, one value per step")
  .check(is.null(band) || (is.data.frame(band) && nrow(band) == n),
         "band must come from peak_band(), one row per step")
  .check(s$peak_band != "soft" || !is.null(band),
         "peak_band = soft needs a band from peak_band(); none is given")
  ev <- .screened_events(events, rain, observed, dt, screen, area_km2)
  response_h <- max(c(attr(ev, "response")$response_h %||% NA_real_, dt), na.rm = TRUE)
  ctx <- list(observed = observed, ok = is.finite(observed) & (if (is.null(mask)) TRUE else mask),
              n = n, dt = dt, warmup = warmup, response_h = response_h, settings = s,
              mask = mask, band = band)
  steps <- .flood_steps(ev, ctx)
  use <- if ("use" %in% names(ev)) ev$use else rep(TRUE, nrow(ev))
  flags <- if ("flags" %in% names(ev)) ev$flags else rep("", nrow(ev))
  state <- lapply(seq_len(nrow(ev)), function(e) .flood_event_status(ev, e, use, flags, ctx))
  admissible <- which(vapply(state, function(z) z$status == "ok", logical(1)))
  .check(length(admissible) > 0L, paste(
    "No event lies wholly in the scored period with at least two observed flows; the",
    "flood_response objective has nothing to score"
  ))
  # The rise floor: a share of the median event peak, so it follows the units of the flow.
  rise_floor <- s$min_rise_share * stats::median(vapply(admissible, function(e) {
    max(observed[state[[e]]$usable])
  }, numeric(1)))
  .check(is.finite(rise_floor) && rise_floor > 0, "The chosen events have no flow to score")
  floors <- c(flow = rise_floor, rise = rise_floor)
  parts <- lapply(seq_len(nrow(ev)), function(e) {
    if (state[[e]]$status != "ok") {
      head <- data.frame(parent_event_id = e, event_start_index = ev$flow_start[e],
                         event_end_index = ev$flow_end[e])
      return(list(table = cbind(head, .flood_empty_row("excluded", state[[e]]$reason)),
                  windows = list(NULL)))
    }
    .flood_event_rows(e, ev, state[[e]]$usable, ctx, steps, floors)
  })
  cat <- do.call(rbind, lapply(parts, `[[`, "table"))
  cat <- cbind(event_id = seq_len(nrow(cat)), cat)
  windows <- unlist(lapply(parts, `[[`, "windows"), recursive = FALSE)
  names(windows) <- as.character(cat$event_id)
  .check(any(cat$quality_status == "ok"), paste(
    "No event has a rise above the floor; the flood_response objective has nothing to score"
  ))
  classed <- .flood_classify(cat, ctx, time, qmed)
  cat <- classed$table
  scored <- cat$quality_status == "ok"
  false <- .flood_false_rows(ev, ctx, steps, classed$boundaries$breaks[1L])
  sim_rows <- sort(unique(c(
    unlist(windows[as.character(cat$event_id[scored])]),
    if (s$component_weights[["false"]] > 0) false$rows
  )))
  structure(list(
    table = cat, windows = windows, settings = s, boundaries = classed$boundaries,
    weights = classed$weights, floors = floors, dt = dt, response_h = response_h, n = n,
    warmup = warmup, sim_rows = sim_rows, observed = observed, ok = ctx$ok, mask = mask,
    false = false
  ), class = "flood_catalogue")
}

# An excluded row: every window and observed quantity missing, weight zero.
.flood_empty_row <- function(status, reason) {
  data.frame(
    baseline_start_index = NA_integer_, baseline_end_index = NA_integer_,
    peak_window_start_index = NA_integer_, peak_window_end_index = NA_integer_,
    shape_window_start_index = NA_integer_, shape_window_end_index = NA_integer_,
    volume_window_start_index = NA_integer_, volume_window_end_index = NA_integer_,
    observed_peak = NA_real_, observed_peak_index = NA_integer_, observed_baseline = NA_real_,
    observed_peak_rise = NA_real_, observed_total_volume = NA_real_,
    observed_excess_volume = NA_real_, response_time_hours = NA_real_,
    quality_status = status, exclusion_reason = reason, note = "", rating_lower = NA_real_,
    rating_upper = NA_real_, stringsAsFactors = FALSE
  )
}
