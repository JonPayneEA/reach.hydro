# ============================================================ #
# Tool:         calib_state_recovery
# Description:  How long the model's starting state matters at the start of each validation
#               block: the model with its state carried through the record against the same model
#               restarted cold at the block's first step, and the error of each over the days
#               that follow
# Flode Module: standalone; target reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-12-18
# Tier:         1
# Inputs:       The calibrated model, forcing, observed flow, the model's flow over the whole
#               record, and the steps of the validation window
# Outputs:      A table a block, the error curves, a PNG, and the lines for the report
# Dependencies: graphics, grDevices, stats
# ============================================================ #

# The first step and length of each run of validation steps: one run is one block (a window of
# one pair is one block, as is each pair of a window of blocks).
.state_blocks <- function(in_val) {
  r <- rle(as.logical(in_val))
  end <- cumsum(r$lengths)
  start <- end - r$lengths + 1L
  keep <- r$values
  data.frame(first = start[keep], steps = r$lengths[keep])
}

# The model's error at the start of each validation block with its state carried through the
# record (`simulated`), against the model restarted cold at the block's first step from the
# half-full soil store the whole run starts from. The error is in 3-day bins, as a share of the
# block's mean flow. The gap, cold minus carried, is what the starting state is worth; a block
# settles at the last bin where the running mean of that gap over three bins is still at least `tol`. Returns NULL when no block has
# two bins of observed flow.
.calib_state_recovery <- function(model, forcing, flow, simulated, in_val, dt, days = 120,
                                  bin_days = 3, tol = 0.1, soil = 0.5) {
  blocks <- .state_blocks(in_val)
  per_bin <- max(1L, round(bin_days * 24 / dt))
  window <- max(1L, round(days * 24 / dt))
  runs <- lapply(seq_len(nrow(blocks)), function(i) {
    n <- min(window, blocks$steps[i])
    n <- n - n %% per_bin
    if (n < 2L * per_bin) return(NULL)
    rows <- seq.int(blocks$first[i], length.out = n)
    obs <- flow[rows]
    if (sum(is.finite(obs)) < 2L * per_bin) return(NULL)
    cold <- run_pdm(model, forcing[rows, c("rain", "pet")],
                    initial_state(model, soil))$output$q_m3s
    scale <- mean(obs, na.rm = TRUE)
    bin <- rep(seq_len(n / per_bin), each = per_bin)
    mean_bin <- function(x) as.numeric(tapply(x, bin, mean, na.rm = TRUE))
    carried <- mean_bin(abs(simulated[rows] - obs) / scale)
    colder <- mean_bin(abs(cold - obs) / scale)
    list(first = blocks$first[i], rows = rows, carried = carried, cold = colder,
         gap = colder - carried, observed = obs, sim_carried = simulated[rows], sim_cold = cold)
  })
  runs <- Filter(Negate(is.null), runs)
  if (!length(runs)) return(NULL)
  time <- forcing$time
  table <- do.call(rbind, lapply(seq_along(runs), function(i) {
    r <- runs[[i]]
    # Judged on the running mean of three bins, so one flood's timing does not set the day.
    run <- as.numeric(stats::filter(r$gap, rep(1 / 3, 3L), sides = 1L))
    run[is.na(run)] <- r$gap[is.na(run)]
    last_high <- if (any(run >= tol, na.rm = TRUE)) max(which(run >= tol)) else 0L
    settled <- last_high < length(r$gap)
    data.frame(block = i, start = format(time[r$first], "%Y-%m-%d"),
               days_scored = length(r$gap) * bin_days,
               carried_error_first_bin = r$carried[1], cold_error_first_bin = r$cold[1],
               settles_after_days = if (settled) last_high * bin_days else NA_real_,
               settled = settled)
  }))
  list(table = table, runs = runs, bin_days = bin_days, tol = tol, dt = dt, time = time)
}

# The figure: a hydrograph of the first block with both runs; the cold start's extra error by
# days since each block began; and, from two blocks up, the carried state's error at each block's
# start, in time order, which shows a model that drifts.
.calib_state_recovery_plot <- function(x) {
  runs <- x$runs
  blue <- .colour("simulated")
  orange <- .colour("alternative")
  # Blocks run in time order, so light to dark in one blue, however many there are.
  shades <- .size_colours(length(runs))
  many <- length(runs) >= 2L
  graphics::layout(matrix(seq_len(if (many) 3L else 2L), ncol = 1L), heights = c(1, 1, if (many) 0.7))
  reach.viz::flood_par(mar = c(3.8, 6, 3.4, 1))
  r <- runs[[1L]]
  k <- seq_len(min(length(r$rows), round(60 * 24 / x$dt)))
  days <- (k - 1L) * x$dt / 24
  reach.viz::flood_plot(days, r$observed[k], type = "n",
                 ylim = c(0, max(r$observed[k], r$sim_carried[k], r$sim_cold[k], na.rm = TRUE)),
                 xlab = "Days since the validation block began", ylab = "Flow (m3/s)")
  graphics::lines(days, r$observed[k], col = .colour("observed"), lwd = 1.2)
  graphics::lines(days, r$sim_cold[k], col = orange, lwd = 1.6)
  graphics::lines(days, r$sim_carried[k], col = blue, lwd = 1.6)
  reach.viz::flood_key(c("Observed", "State carried from the calibration",
                         "Restarted cold at the block start"),
                       col = c(.colour("observed"), blue, orange), lty = 1,
                       main = "Carried state against a cold start, first validation block")
  bins <- max(vapply(runs, function(z) length(z$gap), 1L))
  mid <- (seq_len(bins) - 1) * x$bin_days + x$bin_days / 2
  gaps <- vapply(runs, function(z) c(z$gap, rep(NA_real_, bins - length(z$gap))), numeric(bins))
  gaps <- matrix(gaps, nrow = bins)
  centre <- apply(gaps, 1L, stats::median, na.rm = TRUE)
  reach.viz::flood_plot(mid, centre, type = "n",
                 ylim = range(gaps, 0, x$tol, na.rm = TRUE),
                 xlab = "Days since the validation block began",
                 ylab = "Extra error from the cold start\n(share of mean flow)")
  graphics::abline(h = 0, col = .colour("reference"))
  graphics::abline(h = x$tol, col = .colour("threshold"), lty = 2)
  for (i in seq_along(runs)) {
    graphics::lines(mid, gaps[, i], col = shades[i], lwd = 1.4)
  }
  if (many) graphics::lines(mid, centre, lwd = 3, col = .colour("observed"))
  slow <- max(x$table$settles_after_days, na.rm = TRUE)
  if (is.finite(slow) && any(x$table$settled)) {
    graphics::abline(v = slow, lty = 2, col = .colour("reference"))
    graphics::mtext(sprintf("slowest settled block: day %g", slow), side = 3, adj = 1, cex = 0.7,
                    line = 0.1)
  }
  reach.viz::flood_key(c(paste("Block", seq_along(runs)), if (many) "Median"),
                       col = c(shades, if (many) .colour("observed")), lty = 1,
                       lwd = c(rep(1.4, length(runs)), if (many) 3),
                       main = "How long the starting state matters")
  if (many) {
    tab <- x$table
    reach.viz::flood_par(mar = c(3.8, 6, 2.4, 1))
    reach.viz::flood_plot(seq_len(nrow(tab)), tab$carried_error_first_bin, type = "b", pch = 19,
                   col = blue, ylim = c(0, max(tab$carried_error_first_bin, na.rm = TRUE) * 1.2),
                   xaxt = "n", xlab = "Validation block, in time order",
                   ylab = "Error in the first\n3 days (share of mean flow)",
                   main = "The carried state's error as each block begins")
    graphics::axis(1, at = seq_len(nrow(tab)), labels = tab$start, cex.axis = 0.8,
                   col = .colour("reference"))
  }
}

# The report's lines: what the plots show, in words, and how the settling compares with the
# warm-up the calibration was given.
.calib_state_recovery_notes <- function(x, warm_days) {
  tab <- x$table
  settled <- tab$settled & is.finite(tab$settles_after_days)
  fmt <- function(d) if (d == 1) "1 day" else sprintf("%g days", d)
  verdict <- if (!any(settled)) {
    sprintf(paste("No block settled within the days scored: a cold start still costs at least %g%%",
                  "of the mean flow at the end of the window, which points to a slow store",
                  "(groundwater) that needs longer than the window to fill."), 100 * x$tol)
  } else if (all(settled)) {
    sprintf("Every block settled; the slowest after %s.", fmt(max(tab$settles_after_days[settled])))
  } else {
    sprintf(paste("%d of %d blocks settled, the slowest after %s. The rest had not settled by",
                  "the end of the days scored, which points to a slow store."), sum(settled),
            nrow(tab), fmt(max(tab$settles_after_days[settled])))
  }
  c("### The starting state", "",
    sprintf(paste("Each validation block begins from the state the run carried in. The plot restarts",
                  "the model cold at each block's first step (a half-full soil store, empty",
                  "routing stores) and compares the two over the next %g days, in %g-day bins,",
                  "as a share of the block's mean flow. A block settles once a cold start costs",
                  "less than %g%% of the mean flow, on a running mean of three bins, and stays below it."),
            max(tab$days_scored), x$bin_days, 100 * x$tol),
    "",
    sprintf("- %s", verdict),
    if (is.finite(warm_days) && warm_days > 0) {
      sprintf(paste("- The calibration was given %.0f days of warm-up before its first block.",
                    "%s"), warm_days,
              if (any(settled) && max(tab$settles_after_days[settled]) < warm_days) {
                "That is longer than any settled block needed."
              } else {
                "Compare it with the settling times above."
              })
    },
    sprintf("- The carried state's own error in the first bin of each block: %s (share of mean flow).",
            paste(sprintf("%.2f", tab$carried_error_first_bin), collapse = ", ")),
    "", "See state_recovery.csv and state_recovery.png.", "")
}
