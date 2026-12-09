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

# How long before a flood's peak the forecast runs are issued, in hours, furthest first: the
# panels of forecast_runs.png, left to right. 0 is the peak itself.
.pp_run_peak_leads <- c(6, 5, 4, 3, 2, 1, 0)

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

# The forecast runs: each of the n_floods largest validation floods, forecast from origins
# peak_leads_h hours before its peak (0 is the peak itself), with the rain as it fell. Hours
# are counted from the observed peak, so every run of a flood shares one time axis. One row a
# step from `back_h` before the furthest origin to horizon_h after each origin: observed and
# simulated flow throughout, the updated forecast after the origin only. `a` and `b` are the
# set's AR and MA coefficients; `errors` and `innovations` the series they are seeded from.
# Origins with no errors to seed from are left out.
.pp_runs_table <- function(val_floods, a, b = numeric(), errors, innovations = numeric(), time,
                           observed, simulated, dt, peak_leads_h, horizon_h, back_h = 6,
                           n_floods = 3) {
  empty <- data.frame(flood = integer(), peak_lead_h = numeric(),
                      origin = as.POSIXct(character(), tz = "UTC"),
                      time = as.POSIXct(character(), tz = "UTC"), from_peak_h = numeric(),
                      lead_h = numeric(), observed = numeric(), simulated = numeric(),
                      updated = numeric())
  if (!nrow(val_floods)) return(empty)
  big <- val_floods[order(-val_floods$peak_flow), , drop = FALSE]
  big <- big[seq_len(min(n_floods, nrow(big))), , drop = FALSE]
  p <- length(a)
  q <- length(b)
  horizon <- as.integer(round(horizon_h / dt))
  back <- as.integer(round((max(peak_leads_h) + back_h) / dt))
  rows <- list()
  for (i in seq_len(nrow(big))) {
    for (lead in sort(peak_leads_h, decreasing = TRUE)) {
      origin <- big$peak[i] - as.integer(round(lead / dt))
      if (origin <= max(p, q) || origin >= length(time)) next
      seed <- errors[origin - seq_len(p) + 1L]
      seed_r <- if (q) innovations[origin - seq_len(q) + 1L] else numeric()
      if (!all(is.finite(c(seed, seed_r)))) next
      shown <- max(1L, big$peak[i] - back):min(length(time), origin + horizon)
      ahead <- shown[shown > origin]
      path <- .pp_forecast_path(a, b, seed, seed_r, length(ahead))
      rows[[length(rows) + 1L]] <- data.frame(
        flood = i, peak_lead_h = lead, origin = time[origin], time = time[shown],
        from_peak_h = (shown - big$peak[i]) * dt, lead_h = (shown - origin) * dt,
        observed = observed[shown], simulated = simulated[shown],
        updated = c(rep(NA_real_, sum(shown <= origin)), simulated[ahead] + path))
    }
  }
  if (!length(rows)) return(empty)
  do.call(rbind, rows)
}

# A panel's title: how long before the observed peak the forecast was issued.
.pp_lead_title <- function(lead) if (lead == 0) "At the peak" else sprintf("+%g h", lead)

# The forecast runs: a row of panels a flood, left to right from the origin furthest from the
# peak to the nearest. Every panel has the same time axis, in hours from the observed peak, so
# the timing can be read across. The title gives how long before the peak the forecast was
# issued and what it made of the peak. A point marks each lead time scored.
.pp_draw_runs <- function(table, floods, leads_h, colour_none, colour_set, label, key_lead_h,
                          after_h = 24) {
  if (!nrow(table)) return(invisible())
  ids <- sort(unique(table$flood))
  leads <- sort(unique(table$peak_lead_h), decreasing = TRUE)
  left <- -(max(leads) + 6)
  graphics::par(mfrow = c(length(ids), length(leads)), mar = c(3.6, 3.2, 4.6, 0.6),
                oma = c(2.6, 2.4, 0.4, 0), mgp = c(2.1, 0.6, 0))
  for (i in ids) {
    for (lead in leads) {
      z <- table[table$flood == i & table$peak_lead_h == lead & table$from_peak_h <= after_h, ]
      first <- lead == leads[1]
      if (!nrow(z)) {
        graphics::plot.new()
        graphics::title(main = sprintf("%s\nno errors to forecast from", .pp_lead_title(lead)), cex.main = 0.85)
        next
      }
      ahead <- z[z$lead_h > 0, ]
      peak_at <- if (nrow(ahead) && any(is.finite(ahead$updated))) which.max(ahead$updated)
      note <- if (length(peak_at)) {
        shift <- ahead$from_peak_h[peak_at]
        sprintf("forecast peak %.1f, %s", ahead$updated[peak_at],
                if (abs(shift) < 1e-9) "on time" else sprintf("%g h %s", abs(shift),
                                                              if (shift > 0) "late" else "early"))
      } else "no forecast"
      graphics::plot(z$from_peak_h, z$observed, type = "n", las = 1, xlim = c(left, after_h),
                     ylim = range(c(z$observed, z$simulated, z$updated), na.rm = TRUE),
                     xlab = "", ylab = if (first) "Flow (m3/s)" else "",
                     main = sprintf("%s\n%s", .pp_lead_title(lead), note), cex.main = 0.85)
      graphics::abline(v = 0, col = "#BBBBBB")
      graphics::abline(v = -lead, col = "#999999", lty = 2)
      graphics::lines(z$from_peak_h, z$simulated, col = colour_none, lwd = 2)
      graphics::lines(z$from_peak_h, z$observed, col = "#000000", lwd = 2)
      graphics::lines(z$from_peak_h, z$updated, col = colour_set, lwd = 3)
      scored <- z[z$lead_h %in% leads_h, ]
      graphics::points(scored$from_peak_h, scored$updated, pch = 19, cex = 0.7, col = colour_set)
      key <- scored[abs(scored$lead_h - key_lead_h) < 1e-9, ]
      if (nrow(key)) graphics::points(key$from_peak_h, key$updated, pch = 1, cex = 1.6, col = "#CC79A7")
      if (first) {
        graphics::mtext(sprintf("Flood of %s, peak %.1f m3/s", format(floods$time[i], "%d %b %Y"),
                                floods$peak_flow[i]), side = 3, line = 3.1, adj = 0, cex = 0.9,
                        font = 2)
      }
      if (i == ids[1] && first) {
        graphics::legend("topright", bty = "n", cex = 0.7, lwd = c(2, 2, 3, NA),
                         pch = c(NA, NA, NA, 19),
                         col = c("#000000", colour_none, colour_set, colour_set),
                         legend = c("Observed", "Simulated, no updating",
                                    paste(label, "updated"), "Lead time scored"))
      }
    }
  }
  graphics::mtext("Hours from the observed peak. The dashed line is when the forecast was issued, +N h before the peak.",
                  side = 1, outer = TRUE, line = 1.2, cex = 0.8)
}
