# ============================================================ #
# Tool:         postproc_runs
# Description:  The lead times 7_postprocessing scores, out to the horizon IMFS runs (3 or 5
#               days), and the forecast runs it draws: each of the largest validation floods
#               forecast from an origin on its rising limb, at its peak and on its recession,
#               out to the horizon, with the scored lead times marked
# Flode Module: reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-12-09
# Tier:         1
# Inputs:       Plain vectors and data frames
# Outputs:      Vectors, a data frame and a base graphics plot for postprocess_site()
# Dependencies: graphics
# ============================================================ #

# The lead times a horizon of days is scored at: hourly to 6 hours, then thinning out.
.pp_lead_grid <- c(1:6, 9, 12, 18, 24, 36, 48, 72, 96, 120, 144, 168)

# Every lead time scored, in hours, sorted: the lead_times_h given, the grid out to
# horizon_days when that is set, and the extra_lead_times_h.
.pp_leads <- function(pp) {
  grid <- if (!is.null(pp$horizon_days)) .pp_lead_grid[.pp_lead_grid <= pp$horizon_days * 24]
  sort(unique(round(c(pp$lead_times_h, grid, unlist(pp$extra_lead_times_h)), 9)))
}

# The correction at each step 1 to `horizon` ahead of an origin, from the errors (and, for an
# ARMA set, the innovations) at and before it, newest first. The same arithmetic as
# .pp_lead_weights() and .pp_arma_lead_weights(), run once forward instead of once a lead time.
.pp_forecast_path <- function(a, b = numeric(), errors, innovations = numeric(), horizon) {
  p <- length(a)
  q <- length(b)
  .check(p >= 1 && all(is.finite(a)) && all(is.finite(b)), "coefficients must be finite numbers")
  .check(.scalar(horizon, 1) && horizon == round(horizon), "horizon must be a whole number of steps")
  e <- errors[seq_len(p)]
  r <- if (q) innovations[seq_len(q)] else numeric()
  out <- numeric(horizon)
  for (step in seq_len(horizon)) {
    value <- sum(a * e) + if (q) sum(b * r) else 0
    out[step] <- value
    e <- c(value, e[-p])[seq_len(p)]
    if (q) r <- c(0, r[-q])[seq_len(q)]
  }
  out
}

# The step at the centre of a flood's rainfall: the rain-weighted mean of the steps in its rain
# window. The middle of the window when no rain fell in it; NA when there is no window.
.pp_rain_centre <- function(rain, from, to) {
  if (is.na(from) || is.na(to) || to < from) return(NA_integer_)
  rows <- from:to
  r <- rain[rows]
  r[!is.finite(r) | r < 0] <- 0
  if (sum(r) <= 0) return(as.integer(round(mean(c(from, to)))))
  as.integer(round(sum(rows * r) / sum(r)))
}

# How long before the peak each forecast run is issued, in hours, furthest first: the first is
# the rain centre, `lag_h` before the peak, and the rest step towards the peak, the last at the
# peak itself. The step is step_h, or by default whole hours, at most 7 runs in all. Hours
# after the peak (after_h) follow as negative leads. No more than 12 runs a flood.
.pp_run_leads <- function(lag_h, step_h = NULL, after_h = NULL) {
  step <- if (is.null(step_h)) max(1, ceiling(lag_h / 6)) else step_h
  leads <- sort(unique(c(seq(0, lag_h, by = step), lag_h)), decreasing = TRUE)
  after <- sort(unique(unlist(after_h)))
  if (length(after)) leads <- c(leads, -after)
  .check(length(leads) <= 12, sprintf(paste("The forecast runs would be %d a flood, at most 12:",
                                            "give a longer forecast_run_steps_h, or fewer",
                                            "forecast_run_after_peak_h."), length(leads)))
  leads
}

# The forecast runs: each of the n_floods largest validation floods, forecast from the centre
# of its rainfall and from origins stepping towards its peak (.pp_run_leads), with the rain as
# it fell. Hours are counted from the observed peak, so every run of a flood shares one time
# axis. One row a step from `back_h` before the furthest origin to horizon_h after each origin:
# observed and simulated flow throughout, the updated forecast after the origin only, and the
# rain. `val_floods` carries rain_start and rain_end, the rows of the flood's rain window; a
# flood without them is forecast from a time to peak before its peak instead. step_h and
# after_peak_h are .pp_run_leads()'s. window_start_h and window_end_h are the event's flow
# window, in hours from the peak. `a` and `b` are
# the set's AR and MA coefficients; `errors` and `innovations` the series they are seeded
# from. Origins with no errors to seed from are left out.
.pp_runs_table <- function(val_floods, a, b = numeric(), errors, innovations = numeric(), time,
                           observed, simulated, rain, dt, time_to_peak_h, horizon_h, back_h = 6,
                           n_floods = 3, step_h = NULL, after_peak_h = NULL) {
  empty <- data.frame(flood = integer(), peak_lead_h = numeric(), rain_centre = logical(),
                      origin = as.POSIXct(character(), tz = "UTC"),
                      time = as.POSIXct(character(), tz = "UTC"), from_peak_h = numeric(),
                      lead_h = numeric(), observed = numeric(), simulated = numeric(),
                      updated = numeric(), rain = numeric(), window_start_h = numeric(),
                      window_end_h = numeric())
  if (!nrow(val_floods)) return(empty)
  big <- val_floods[order(-val_floods$peak_flow), , drop = FALSE]
  big <- big[seq_len(min(n_floods, nrow(big))), , drop = FALSE]
  p <- length(a)
  q <- length(b)
  horizon <- as.integer(round(horizon_h / dt))
  rows <- list()
  for (i in seq_len(nrow(big))) {
    peak <- big$peak[i]
    centre <- .pp_rain_centre(rain, big$rain_start[i], big$rain_end[i])
    lag <- if (is.na(centre) || centre >= peak) max(time_to_peak_h, dt) else (peak - centre) * dt
    leads <- .pp_run_leads(lag, step_h, after_peak_h)
    back <- as.integer(round((lag + back_h) / dt))
    for (lead in leads) {
      is_centre <- lead == leads[1]
      origin <- if (is_centre && !is.na(centre) && centre < peak) centre else {
        peak - as.integer(round(lead / dt))
      }
      if (origin <= max(p, q) || origin >= length(time)) next
      seed <- errors[origin - seq_len(p) + 1L]
      seed_r <- if (q) innovations[origin - seq_len(q) + 1L] else numeric()
      if (!all(is.finite(c(seed, seed_r)))) next
      # Rows run to the end of the event window, or the horizon if that is later: the observed
      # and simulated flow show the whole event, the forecast stops at the horizon.
      shown <- max(1L, peak - back):min(length(time), max(origin + horizon, big$end[i]))
      ahead <- shown[shown > origin]
      path <- rep(NA_real_, length(ahead))
      issued <- ahead <= origin + horizon
      path[issued] <- .pp_forecast_path(a, b, seed, seed_r, sum(issued))
      rows[[length(rows) + 1L]] <- data.frame(
        flood = i, peak_lead_h = (peak - origin) * dt, rain_centre = is_centre,
        origin = time[origin], time = time[shown], from_peak_h = (shown - peak) * dt,
        lead_h = (shown - origin) * dt, observed = observed[shown], simulated = simulated[shown],
        updated = c(rep(NA_real_, sum(shown <= origin)), simulated[ahead] + path),
        rain = rain[shown], window_start_h = (big$start[i] - peak) * dt,
        window_end_h = (big$end[i] - peak) * dt)
    }
  }
  if (!length(rows)) return(empty)
  do.call(rbind, rows)
}

# A panel's title: how long before the observed peak the forecast was issued.
.pp_lead_title <- function(lead, centre = FALSE) {
  if (centre) {
    sprintf("Rain centre, +%g h", round(lead, 1))
  } else if (lead == 0) {
    "At the peak"
  } else if (lead < 0) {
    sprintf("%g h after the peak", -lead)
  } else {
    sprintf("+%g h", lead)
  }
}

# The forecast runs: a row of panels a flood, left to right from the centre of its rainfall to
# the peak. Every panel has the same time axis, in hours from the observed peak, so the timing
# can be read across. The title gives how long before the peak the forecast was issued and what
# it made of the peak; the rain is drawn down from the top. A point marks each lead time scored.
.pp_draw_runs <- function(table, floods, leads_h, colour_none, colour_set, label, key_lead_h) {
  if (!nrow(table)) return(invisible())
  ids <- sort(unique(table$flood))
  columns <- max(vapply(ids, function(i) length(unique(table$peak_lead_h[table$flood == i])), 1L))
  reach.viz::flood_par(mfrow = c(length(ids), columns), mar = c(3.6, 3.2, 4.8, 0.6),
                       oma = c(2, 1.6, 6.4, 0))
  for (i in ids) {
    one <- table[table$flood == i, ]
    origins <- unique(one[order(-one$peak_lead_h), c("peak_lead_h", "rain_centre")])
    # The event's flow window: from its start, or six hours before the first origin, to its end.
    left <- min(-(max(origins$peak_lead_h) + 6), one$window_start_h[1])
    right <- one$window_end_h[1]
    for (k in seq_len(columns)) {
      if (k > nrow(origins)) {
        graphics::plot.new()
        next
      }
      lead <- origins$peak_lead_h[k]
      z <- one[one$peak_lead_h == lead & one$from_peak_h <= right, ]
      first <- k == 1
      ahead <- z[z$lead_h > 0, ]
      peak_at <- if (lead >= 0 && nrow(ahead) && any(is.finite(ahead$updated))) which.max(ahead$updated)
      note <- if (lead < 0) {
        # After the peak there is no peak to forecast: the recession is what is judged.
        both <- is.finite(ahead$updated) & is.finite(ahead$observed)
        if (any(both)) {
          sprintf("recession error %.2f, simulated %.2f m3/s",
                  mean(abs(ahead$updated - ahead$observed)[both]),
                  mean(abs(ahead$simulated - ahead$observed)[both]))
        } else "no forecast"
      } else if (length(peak_at)) {
        shift <- ahead$from_peak_h[peak_at]
        sprintf("forecast peak %.1f, %s", ahead$updated[peak_at],
                if (abs(shift) < 1e-9) "on time" else sprintf("%g h %s", abs(shift),
                                                              if (shift > 0) "late" else "early"))
      } else "no forecast"
      # One scale for the whole row, so the panels can be compared.
      flows <- c(one$observed[one$from_peak_h <= right], one$simulated[one$from_peak_h <= right],
                 one$updated[one$from_peak_h <= right])
      top <- max(flows, na.rm = TRUE)
      bottom <- min(flows, na.rm = TRUE)
      room <- 0.25 * (top - bottom)
      reach.viz::flood_plot(z$from_peak_h, z$observed, type = "n", xlim = c(left, right),
                     ylim = c(bottom, top + room), xlab = "",
                     ylab = if (first) "Flow (m3/s)" else "",
                     main = .pp_lead_title(lead, origins$rain_centre[k]), sub = note)
      # The rain, down from the top, to a quarter of the panel's height at its heaviest.
      rain <- z$rain
      rain[!is.finite(rain)] <- 0
      rain_max <- max(c(0, one$rain[one$from_peak_h <= right]), na.rm = TRUE)
      if (rain_max > 0 && any(rain > 0)) {
        step <- stats::median(diff(z$from_peak_h))
        wet <- which(rain > 0)
        graphics::rect(z$from_peak_h[wet] - step / 2, top + room - room * rain[wet] / rain_max,
                       z$from_peak_h[wet] + step / 2, rep(top + room, length(wet)),
                       col = .colour("rain"), border = .colour("rain"), lwd = 0.5)
      }
      graphics::abline(v = 0, col = .colour("pale"))
      graphics::abline(v = -lead, col = .colour("reference"), lty = 2)
      graphics::lines(z$from_peak_h, z$simulated, col = colour_none, lwd = 2)
      graphics::lines(z$from_peak_h, z$observed, col = .colour("observed"), lwd = 2)
      graphics::lines(z$from_peak_h, z$updated, col = colour_set, lwd = 3)
      scored <- z[z$lead_h %in% leads_h, ]
      graphics::points(scored$from_peak_h, scored$updated, pch = 19, cex = 0.7, col = colour_set)
      key <- scored[abs(scored$lead_h - key_lead_h) < 1e-9, ]
      if (nrow(key)) {
        graphics::points(key$from_peak_h, key$updated, pch = 1, cex = 1.6,
                         col = .colour("threshold"))
      }
      if (first) {
        graphics::mtext(sprintf("Flood of %s, peak %.1f m3/s", format(floods$time[i], "%d %b %Y"),
                                floods$peak_flow[i]), side = 3, line = 3.2, adj = 0, cex = 0.9,
                        font = 2, col = .colour("soft"))
      }
    }
  }
  graphics::mtext(paste("Hours from the observed peak. The dashed line is when the forecast was",
                        "issued, +N h before the peak; the first is the centre of the rainfall."),
                  side = 1, outer = TRUE, line = 0.4, cex = 0.8, col = .colour("soft"))
  # The key, once, along the top of the figure, clear of the panels.
  graphics::par(mfrow = c(1, 1), oma = c(0, 0, 0, 0), mar = c(0, 0, 3.4, 0), new = TRUE)
  graphics::plot.new()
  reach.viz::flood_key(c("Observed", "Simulated, no updating", paste(label, "updated"),
                         "Lead time scored", "Rain"),
                       lwd = c(2, 2, 3, NA, NA), lty = c(1, 1, 1, NA, NA),
                       pch = c(NA, NA, NA, 19, 15), pt.cex = c(1, 1, 1, 1, 1.8),
                       col = c(.colour("observed"), colour_none, colour_set, colour_set,
                               .colour("rain")),
                       main = "Forecasts of each flood, from its rain to its peak")
}
