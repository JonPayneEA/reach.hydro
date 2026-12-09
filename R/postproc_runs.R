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

# The forecast runs: each of the n_floods largest validation floods, forecast from an origin
# two times to peak before its peak (rising), at it, and two after it (falling), with the
# rain as it fell. One row a step from `back_h` before the origin to horizon_h after it:
# observed and simulated flow throughout, the updated forecast after the origin only.
# `a` and `b` are the set's AR and MA coefficients; `errors` and `innovations` the series they
# are seeded from. Origins with no errors to seed from are left out.
.pp_runs_table <- function(val_floods, a, b = numeric(), errors, innovations = numeric(), time,
                           observed, simulated, dt, time_to_peak_h, horizon_h, back_h = 12,
                           n_floods = 3) {
  empty <- data.frame(flood = integer(), run = character(), origin = as.POSIXct(character(), tz = "UTC"),
                      time = as.POSIXct(character(), tz = "UTC"), lead_h = numeric(),
                      observed = numeric(), simulated = numeric(), updated = numeric())
  if (!nrow(val_floods)) return(empty)
  big <- val_floods[order(-val_floods$peak_flow), , drop = FALSE]
  big <- big[seq_len(min(n_floods, nrow(big))), , drop = FALSE]
  p <- length(a)
  q <- length(b)
  gap <- 2 * max(time_to_peak_h, dt)
  runs <- c(rising = -gap, `at the peak` = 0, falling = gap)
  horizon <- as.integer(round(horizon_h / dt))
  back <- as.integer(round(back_h / dt))
  rows <- list()
  for (i in seq_len(nrow(big))) {
    for (run in names(runs)) {
      origin <- big$peak[i] + as.integer(round(runs[[run]] / dt))
      if (origin <= max(p, q) || origin >= length(time)) next
      seed <- errors[origin - seq_len(p) + 1L]
      seed_r <- if (q) innovations[origin - seq_len(q) + 1L] else numeric()
      if (!all(is.finite(c(seed, seed_r)))) next
      shown <- max(1L, origin - back):min(length(time), origin + horizon)
      ahead <- shown[shown > origin]
      path <- .pp_forecast_path(a, b, seed, seed_r, length(ahead))
      rows[[length(rows) + 1L]] <- data.frame(
        flood = i, run = run, origin = time[origin], time = time[shown],
        lead_h = (shown - origin) * dt, observed = observed[shown], simulated = simulated[shown],
        updated = c(rep(NA_real_, sum(shown <= origin)), simulated[ahead] + path))
    }
  }
  if (!length(rows)) return(empty)
  do.call(rbind, rows)
}

# The forecast runs: a row of panels a flood, one panel a run. The observed flow, the
# simulation and the updated forecast out to the horizon, with a point at each lead time scored.
.pp_draw_runs <- function(table, floods, leads_h, colour_none, colour_set, label, key_lead_h) {
  if (!nrow(table)) return(invisible())
  ids <- sort(unique(table$flood))
  runs <- c("rising", "at the peak", "falling")
  graphics::par(mfrow = c(length(ids), length(runs)), mar = c(4.2, 4.5, 3.2, 1))
  for (i in ids) {
    for (run in runs) {
      z <- table[table$flood == i & table$run == run, ]
      if (!nrow(z)) {
        graphics::plot.new()
        graphics::title(main = sprintf("%s: no errors to forecast from", run), cex.main = 0.9)
        next
      }
      scored <- z[z$lead_h %in% leads_h, ]
      graphics::plot(z$lead_h, z$observed, type = "n", las = 1,
                     ylim = range(c(z$observed, z$simulated, z$updated), na.rm = TRUE),
                     xlab = "Hours from the forecast origin", ylab = "Flow (m3/s)",
                     main = sprintf("Flood of %s, peak %.1f m3/s\nForecast from %s (%s)",
                                    format(floods$time[i], "%d %b %Y"), floods$peak_flow[i],
                                    format(z$origin[1], "%d %b %H:%M"), run), cex.main = 0.9)
      graphics::abline(v = 0, col = "#999999")
      graphics::lines(z$lead_h, z$simulated, col = colour_none, lwd = 2)
      graphics::lines(z$lead_h, z$observed, col = "#000000", lwd = 2)
      graphics::lines(z$lead_h, z$updated, col = colour_set, lwd = 3)
      graphics::points(scored$lead_h, scored$updated, pch = 19, cex = 0.8, col = colour_set)
      key <- scored[abs(scored$lead_h - key_lead_h) < 1e-9, ]
      if (nrow(key)) graphics::points(key$lead_h, key$updated, pch = 1, cex = 1.8, col = "#CC79A7")
      if (i == ids[1] && run == runs[1]) {
        graphics::legend("topleft", bty = "n", cex = 0.8, lwd = c(2, 2, 3, NA),
                         pch = c(NA, NA, NA, 19),
                         col = c("#000000", colour_none, colour_set, colour_set),
                         legend = c("Observed", "Simulated, no updating",
                                    paste(label, "updated"), "A lead time scored"))
      }
    }
  }
}
