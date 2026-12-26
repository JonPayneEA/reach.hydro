# ============================================================ #
# Tool:         prepare
# Description:  A last check of rain, evaporation and flow before register_data(). The functions
#               that read, align, convert and fill the series are in reach.utils
# Flode Module: reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-11-08
# Modified:     2026-11-08 - First version, from the Beggearn Huish calibration script
# Tier:         1
# Inputs:       Rain, potential evaporation and flow on one time step
# Outputs:      An input check
# Dependencies: reach.utils; stats
# ============================================================ #

# ---- Checking ----------------------------------------------------------------------------

#' Check inputs before registering them
#'
#' A last look at the data before [register_data()]: the period, the step, how much is missing,
#' negative values, annual totals and the runoff ratio, each compared with a plausible range.
#' Totals far outside the ranges usually mean the wrong units; a runoff ratio above one means
#' the rain is too low, the flow too high or the area wrong. The defaults suit the British
#' Isles; give your own ranges elsewhere. The preparation notes of each series are included.
#'
#' @param forcing Data frame with `rain` and `pet` (mm per step) and, optionally, `time`.
#' @param observed Observed flow, m3/s, aligned with `forcing`; optional.
#' @param area_km2 Catchment area, for the runoff ratio.
#' @param dt Time step in hours; by default from `forcing$time`.
#' @param ranges Plausible `rain` and `pet` annual totals (mm) and `runoff_ratio`.
#' @return A `pdm_input_check` list: `table` (one row per series), `runoff_ratio`, `flags`
#'   (warnings in words, empty when all is plausible) and `notes`. Printing it shows all four.
#' @examples
#' n <- 24 * 365
#' forcing <- data.frame(rain = rep(c(0, 0, 0, 0.9), n / 4), pet = 0.06)
#' check_inputs(forcing, observed = rep(0.4, n), area_km2 = 20, dt = 1)
#' @seealso [reach.utils::preparation_notes()], [register_data()]
#' @export
check_inputs <- function(forcing, observed = NULL, area_km2 = NULL, dt = NULL,
                         ranges = list(rain = c(400, 4000), pet = c(250, 1200),
                                       runoff_ratio = c(0.1, 0.9))) {
  .check(is.data.frame(forcing) && all(c("rain", "pet") %in% names(forcing)),
         "forcing needs rain and pet columns")
  dt <- dt %||% if ("time" %in% names(forcing) && nrow(forcing) > 1L) {
    as.numeric(stats::median(diff(forcing$time)), units = "hours")
  }
  .check(.scalar(dt, 0, strict = TRUE), "Give dt, or a time column in forcing")
  .check(is.null(observed) || length(observed) == nrow(forcing),
         "observed must be as long as forcing")
  years <- nrow(forcing) * dt / 8766
  table <- .input_table(forcing, observed, dt)
  ratio <- if (!is.null(observed) && !is.null(area_km2)) {
    # 1 m3/s for an hour over 1 km2 is 3.6 mm of runoff.
    runoff_mm <- mean(observed, na.rm = TRUE) * 3.6 * 8766 / area_km2
    runoff_mm / table$annual[table$series == "rain"]
  } else {
    NA_real_
  }
  out <- list(table = table, runoff_ratio = ratio, years = years, dt = dt,
              flags = .input_flags(table, ratio, ranges),
              notes = preparation_notes(cbind(forcing[c("rain", "pet")],
                                              if (!is.null(observed)) data.frame(flow = observed))))
  structure(out, class = "pdm_input_check")
}

# One row per series: steps, missing, negatives, mean and, for rain and pet, the annual total.
.input_table <- function(forcing, observed, dt) {
  series <- list(rain = forcing$rain, pet = forcing$pet)
  if (!is.null(observed)) series$flow <- observed
  do.call(rbind, lapply(names(series), function(name) {
    v <- series[[name]]
    data.frame(series = name, steps = length(v), missing = sum(!is.finite(v)),
               negative = sum(v < 0, na.rm = TRUE), mean = mean(v, na.rm = TRUE),
               annual = if (name == "flow") NA_real_ else mean(v, na.rm = TRUE) * 8766 / dt)
  }))
}

# TRUE when a value is known and outside its range.
.outside <- function(v, range) is.finite(v) && (v < range[1] || v > range[2])

.input_flags <- function(table, ratio, ranges) {
  flags <- character(0)
  for (name in intersect(c("rain", "pet"), table$series)) {
    total <- table$annual[table$series == name]
    if (.outside(total, ranges[[name]])) {
      flags <- c(flags, sprintf("%s totals %.0f mm a year, outside %g to %g: check the units",
                                name, total, ranges[[name]][1], ranges[[name]][2]))
    }
  }
  if (any(table$missing[table$series %in% c("rain", "pet")] > 0)) {
    flags <- c(flags, "rain or pet has gaps: the model cannot run through them (fill_gaps())")
  }
  if (any(table$negative[table$series == "rain"] > 0)) {
    flags <- c(flags, "rain has negative values (zero_negatives())")
  }
  r <- ranges$runoff_ratio
  if (.outside(ratio, r)) {
    flags <- c(flags, sprintf(paste0("runoff is %.0f%% of rain, outside %g%% to %g%%: check ",
                                     "the area, the units or the rain"),
                              100 * ratio, 100 * r[1], 100 * r[2]))
  }
  flags
}

#' @export
print.pdm_input_check <- function(x, ...) {
  cat(sprintf("Input check: %.1f years at %g h steps\n", x$years, x$dt))
  t <- x$table
  for (i in seq_len(nrow(t))) {
    cat(sprintf("  %-5s %s missing, %d negative, mean %.4g%s\n", t$series[i],
                format(t$missing[i], big.mark = ","), t$negative[i], t$mean[i],
                if (is.finite(t$annual[i])) sprintf(", %.0f mm a year", t$annual[i]) else ""))
  }
  if (is.finite(x$runoff_ratio)) {
    cat(sprintf("  Runoff is %.0f%% of rain\n", 100 * x$runoff_ratio))
  }
  if (nrow(x$notes)) {
    cat("Preparation:\n")
    for (i in seq_len(nrow(x$notes))) {
      cat(sprintf("  %-5s %-9s %s\n", x$notes$series[i], x$notes$step[i], x$notes$detail[i]))
    }
  }
  if (length(x$flags)) {
    cat("CHECK:\n", paste0("  ", x$flags, "\n"), sep = "")
  } else {
    cat("Nothing implausible found\n")
  }
  invisible(x)
}
