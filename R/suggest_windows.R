# ============================================================ #
# Tool:         suggest_windows
# Description:  Suggests the calibration and validation windows for a study from the record
#               itself: whole water years, a warm-up, the last year held back for checking, the
#               others alternated as blocks, and a note of anything that unbalances the split
# Flode Module: reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-12-21
# Tier:         1
# Inputs:       Settings from read_site_settings() (the flow, PET and rain), and 3_checks'
#               floods when they have been found
# Outputs:      A pdm_window_suggestion; with write = TRUE, site.yml's calibration and validation
# Dependencies: data.table (the floods), reach.utils (set_yaml_setting(), to write site.yml)
# ============================================================ #

#' Suggest the calibration and validation windows for a study
#'
#' Reads the record the settings point at and proposes the windows to calibrate on and to check
#' on, in whole water years (from 09:00 GMT on 1 October; by date for daily data). The rules:
#'
#' - A water year must be whole (to within 2% of its steps) and have at most 20% of its flow
#'   missing to be used. Other years
#'   are left out and named.
#' - The first year or years (`warmup_years`, less any data that already lies before the first
#'   whole year) are warm-up: the model runs through them, but nothing is scored in them.
#' - Of the years left, the first two are always calibration. With `purpose = "floods"` (the
#'   default) every third year from the third is held back for checking, and so is the last, so
#'   the model is always tested on the newest data, as a forecast would be. With
#'   `purpose = "water_resources"` the driest and the wettest of the scored years are held back
#'   instead, with the third-year pattern filling up to about a third of the years.
#' - Neighbouring years of one role form one block, so nine scored years come out as two years to
#'   calibrate on, one to check, two to calibrate on, one to check, two more, one more.
#' - A record with fewer whole years than the warm-up and three scored years cannot be split into
#'   whole years: it is split by time instead (a short warm-up, then about 70% to calibrate on and
#'   the rest to check), and the suggestion says so.
#'
#' The suggestion then looks at what the split leaves out of balance, and says so rather than
#' changing it: how many floods each window holds (when [check_record()] has found them),
#' whether the largest floods all fall in one window, and whether one window is much wetter than
#' the other. It does not know about a rating change, a gauge move or a catchment change: put
#' a boundary on one by hand.
#'
#' @param settings The path to `site.yml`, a catchment's folder, or settings read with
#'   [read_site_settings()]. The rain must be in place: run [reach.forcing::compare_rain()] first, or give a
#'   rain file.
#' @param purpose `"floods"` or `"water_resources"`, as above.
#' @param warmup_years Years of warm-up before the first scored year; 1 by default.
#' @param write `TRUE` to write the suggestion into `site.yml`. It is
#'   `FALSE` by default: nothing is changed until you say so.
#' @return A `pdm_window_suggestion`, invisibly when printed: `calibration` and `validation`
#'   (each a list of `c(start, end)` pairs, as `flode::set_catchment()` takes), `blocks` (one row a
#'   block: role, start, end, years, floods, rain in mm a year), `years` (one row a water year: its
#'   role, missing flow, rain, runoff ratio, floods and highest flow), `warnings`, `notes`,
#'   `whole_years` (`FALSE` for the split by time) and `written`.
#' @seealso [plan_windows()], the same from series in memory; [read_site_settings()], [check_record()]
#' @export
#' @examples
#' \dontrun{
#' library(flode)   # new_catchment() sets up the practice catchment
#' folder <- new_catchment(file.path(tempdir(), "windows_example"), practice = TRUE)
#' reach.forcing::compare_rain(folder)
#' suggest_windows(folder)      # the practice record is two years, so it is split by time
#' }
suggest_windows <- function(settings, purpose = c("floods", "water_resources"),
                            warmup_years = 1, write = FALSE) {
  purpose <- match.arg(purpose)
  .check(is.numeric(warmup_years) && length(warmup_years) == 1 && warmup_years >= 0,
         "warmup_years must be 0 or more")
  .check(isTRUE(write) || isFALSE(write), "write must be TRUE or FALSE")
  s <- .calib_settings(settings)
  d <- .calib_data(s)
  floods <- tryCatch(
    .pp_floods(file.path(s$output, "3_checks", "tables", "events.csv"), d$grid$time, d$flow),
    error = function(e) NULL)
  plan <- .windows_plan(d$grid$time, d$flow, d$rains[[1]], s$step_hours, s$area_km2, floods,
                        purpose, warmup_years)
  plan$written <- FALSE
  if (write) {
    file <- file.path(s$home, "site.yml")
    .check(file.exists(file), paste("There is no site.yml in", s$home, "to write the windows in"))
    reach.utils::set_yaml_setting(file, "calibration", .windows_arg(plan$calibration))
    reach.utils::set_yaml_setting(file, "validation", .windows_arg(plan$validation))
    plan$written <- TRUE
  }
  structure(plan, class = "pdm_window_suggestion")
}

#' Plan the calibration and validation windows from series in memory
#'
#' The same plan as [suggest_windows()], by the same rules, for series that have no `site.yml` yet,
#' such as those `flode::inception_report()` holds.
#'
#' @param time The start of each step, `POSIXct` in UTC, evenly spaced with none left out.
#' @param flow Flow at each step, m3/s; `NA` where missing.
#' @param rain Catchment rain at each step, mm.
#' @param area_km2 The catchment's area.
#' @param floods A data frame of the floods found, with `peak_time` and `peak_flow` (m3/s), or
#'   `NULL` to plan without them.
#' @inheritParams suggest_windows
#' @return A `pdm_window_suggestion`, as [suggest_windows()] returns, with nothing written.
#' @seealso [suggest_windows()]
#' @export
#' @examples
#' # Six water years by the day: one to warm up, then two to calibrate, one to check, and so on.
#' time <- seq(as.POSIXct("2010-10-01", tz = "UTC"), as.POSIXct("2016-09-30", tz = "UTC"), by = "day")
#' wet <- seq_along(time) %% 5 == 0
#' plan <- plan_windows(time, flow = 1 + 2 * wet, rain = 10 * wet, area_km2 = 60)
#' plan$years[c("water_year", "role")]
plan_windows <- function(time, flow, rain, area_km2, floods = NULL,
                         purpose = c("floods", "water_resources"), warmup_years = 1) {
  purpose <- match.arg(purpose)
  .check(inherits(time, "POSIXct") && length(time) > 1L && !anyNA(time), "time must be POSIXct")
  every <- diff(as.numeric(time))
  .check(every[1L] > 0 && all(abs(every - every[1L]) < 1e-3),
         "time must be evenly spaced, with no step left out")
  .check(is.numeric(flow) && is.numeric(rain) && length(flow) == length(time) &&
           length(rain) == length(time), "flow and rain must have a number for every time")
  .check(is.numeric(area_km2) && length(area_km2) == 1L && is.finite(area_km2) && area_km2 > 0,
         "area_km2 must be a number above 0")
  .check(is.numeric(warmup_years) && length(warmup_years) == 1L && warmup_years >= 0,
         "warmup_years must be 0 or more")
  .check(is.null(floods) || (is.data.frame(floods) &&
                               all(c("peak_time", "peak_flow") %in% names(floods))),
         "floods must have the columns peak_time and peak_flow")
  # A record's own clock may be on another time zone; the windows are in UTC.
  attr(time, "tzone") <- "UTC"
  plan <- .windows_plan(time, flow, rain, every[1L] / 3600, area_km2, floods, purpose,
                        warmup_years)
  structure(c(plan, list(written = FALSE)), class = "pdm_window_suggestion")
}

# One pair as a pair, several as the list set_yaml_setting() takes.
.windows_arg <- function(pairs) if (length(pairs) == 1L) pairs[[1L]] else pairs

# The plan from the series alone, so it can be tested without files: time, flow (m3/s), rain (mm
# a step), the step in hours, the area, and the floods (.pp_floods(): peak_time and peak_flow) or NULL.
.windows_plan <- function(time, flow, rain, dt, area_km2, floods, purpose, warmup_years,
                          max_missing_pct = 20, min_scored_years = 3L) {
  step <- dt * 3600
  label <- function(t) format(t, "%Y-%m-%d %H:%M", tz = "UTC")
  stamp <- function(t) sub(" 00:00$", "", label(t))
  starts <- function(y) reach.utils::water_year_seq(y, y, daily = dt >= 24)
  year <- reach.utils::record_water_year(time)
  first_year <- min(year, na.rm = TRUE)
  last_year <- max(year, na.rm = TRUE)
  years <- do.call(rbind, lapply(seq(first_year, last_year), function(y) {
    rows <- which(year == y)
    # Whole: the record covers the year, to within 2% of its steps (a few days short at an end).
    expected <- as.numeric(difftime(starts(y + 1L), starts(y), units = "secs")) / step
    whole <- length(rows) >= 0.98 * expected
    missing <- if (length(rows)) 100 * mean(!is.finite(flow[rows])) else 100
    seen <- rows[is.finite(flow[rows])]
    rain_mm <- if (length(rows)) sum(rain[rows], na.rm = TRUE) else NA_real_
    runoff_mm <- if (length(seen)) sum(flow[seen]) * step / (area_km2 * 1e6) * 1000 else NA_real_
    rain_seen <- if (length(seen)) sum(rain[seen], na.rm = TRUE) else NA_real_
    in_year <- if (is.null(floods)) NULL else which(floods$peak_time >= starts(y) &
                                                      floods$peak_time < starts(y + 1L))
    data.frame(water_year = .year_name(y), first = y, whole = whole,
               missing_pct = round(missing, 1), usable = whole && missing <= max_missing_pct,
               rain_mm = round(rain_mm), runoff_ratio = round(runoff_mm / rain_seen, 2),
               floods = if (is.null(floods)) NA_integer_ else length(in_year),
               peak_m3s = if (length(in_year)) max(floods$peak_flow[in_year]) else NA_real_,
               role = "", stringsAsFactors = FALSE)
  }))
  usable <- which(years$usable)
  # Warm-up: what already lies before the first usable year counts towards it.
  lead_days <- if (length(usable)) {
    max(0, as.numeric(difftime(starts(years$first[usable[1L]]), min(time), units = "days")))
  } else 0
  warm_years <- if (length(usable)) {
    min(length(usable), ceiling(max(0, warmup_years * 365 - lead_days) / 365))
  } else 0L
  scored <- if (length(usable)) setdiff(usable, usable[seq_len(warm_years)]) else integer(0)
  notes <- character(0)
  warnings <- character(0)
  left_out <- years$water_year[!years$usable]
  if (length(left_out)) {
    notes <- c(notes, sprintf("Left out, not whole years with enough flow: %s.",
                              paste(left_out, collapse = ", ")))
  }

  if (length(scored) < min_scored_years) {
    return(.windows_by_time(time, flow, rain, step, area_km2, floods, years, warnings, notes,
                            purpose, stamp, label))
  }

  # The role of each scored year.
  n <- length(scored)
  val <- .windows_validation(n, purpose, years$rain_mm[scored])
  years$role[usable[seq_len(warm_years)]] <- "warm-up"
  years$role[scored] <- ifelse(val, "validation", "calibration")
  notes <- c(notes, sprintf(
    "%s: %d whole water years in all, %d as warm-up, %d to calibrate on, %d to check.",
    if (purpose == "floods") "Held back for floods: the last year, and every third from the third"
    else "Held back for water resources: the driest and wettest years, then every third",
    length(usable), warm_years, sum(!val), sum(val)))
  if (warm_years == 0L) {
    notes <- c(notes, sprintf("The record has %.0f days before the first whole year, enough to warm up.",
                              lead_days))
  }
  pairs <- function(role) {
    idx <- scored[years$role[scored] == role]
    if (!length(idx)) return(list())
    run <- cumsum(c(1L, diff(years$first[idx]) != 1L))
    lapply(split(idx, run), function(i) {
      c(stamp(max(starts(years$first[i[1L]]), min(time))),
        label(min(starts(years$first[i[length(i)]] + 1L) - step, max(time))))
    })
  }
  cal <- unname(pairs("calibration"))
  vali <- unname(pairs("validation"))
  blocks <- .windows_blocks(cal, vali, time, rain, floods, step, area_km2)
  warnings <- c(warnings, .windows_balance(blocks, floods, time))
  list(calibration = cal, validation = vali, blocks = blocks, years = years[, setdiff(
    names(years), c("first", "whole", "usable"))], warnings = warnings, notes = notes,
    whole_years = TRUE, purpose = purpose)
}

# The scored years held back for checking, by position: never the first two, always the last
# (floods), or the driest and wettest (water resources).
.windows_validation <- function(n, purpose, rain_mm) {
  third <- if (n >= 3L) seq(3L, n, by = 3L) else integer(0)
  pick <- if (purpose == "floods") {
    c(third, n)
  } else {
    later <- seq(3L, n)
    extremes <- c(later[which.min(rain_mm[later])], later[which.max(rain_mm[later])])
    want <- max(1L, round(n / 3))
    pool <- unique(c(extremes, setdiff(third, extremes)))
    pool[seq_len(min(length(pool), max(want, length(unique(extremes)))))]
  }
  seq_len(n) %in% pick
}

# One row a block: its role, dates, years, floods and rain a year.
.windows_blocks <- function(cal, vali, time, rain, floods, step, area_km2) {
  rows <- function(role, pairs) {
    if (!length(pairs)) return(NULL)
    do.call(rbind, lapply(seq_along(pairs), function(i) {
      a <- as.POSIXct(pairs[[i]][1L], tz = "UTC")
      b <- as.POSIXct(pairs[[i]][2L], tz = "UTC")
      years <- as.numeric(difftime(b + step, a, units = "days")) / 365.25
      inside <- time >= a & time <= b
      n_flood <- if (is.null(floods)) NA_integer_ else sum(floods$peak_time >= a &
                                                            floods$peak_time <= b)
      data.frame(role = role, block = i, start = pairs[[i]][1L], end = pairs[[i]][2L],
                 years = round(years, 1), floods = n_flood,
                 rain_mm_a_year = round(sum(rain[inside], na.rm = TRUE) / years),
                 stringsAsFactors = FALSE)
    }))
  }
  out <- rbind(rows("calibration", cal), rows("validation", vali))
  rownames(out) <- NULL
  out
}

# What the split leaves out of balance, in words: floods in each window, the largest floods all in
# one, a window much wetter than the other.
.windows_balance <- function(blocks, floods, time) {
  out <- character(0)
  by_role <- function(col, role) sum(blocks[[col]][blocks$role == role])
  per_year <- function(role) {
    y <- sum(blocks$years[blocks$role == role])
    if (y > 0) sum(blocks$rain_mm_a_year[blocks$role == role] * blocks$years[blocks$role == role]) / y
    else NA_real_
  }
  wet_cal <- per_year("calibration")
  wet_val <- per_year("validation")
  if (is.finite(wet_cal) && is.finite(wet_val) && abs(wet_val / wet_cal - 1) > 0.25) {
    out <- c(out, sprintf(paste("Validation is %.0f%% %s than calibration (%.0f against %.0f mm",
                                "of rain a year), so the check is not like the fit."),
                          100 * abs(wet_val / wet_cal - 1),
                          if (wet_val > wet_cal) "wetter" else "drier", wet_val, wet_cal))
  }
  if (!is.null(floods)) {
    n_cal <- by_role("floods", "calibration")
    n_val <- by_role("floods", "validation")
    if (n_val < 5) {
      out <- c(out, sprintf(paste("Validation holds %d floods: too few to judge the peaks, the",
                                  "timing or the error correction."), n_val))
    }
    if (n_cal < 15) {
      out <- c(out, sprintf("Calibration holds %d floods: the flood-response objective wants more.",
                            n_cal))
    }
    top <- order(-floods$peak_flow)[seq_len(min(3L, nrow(floods)))]
    in_window <- function(role) {
      b <- blocks[blocks$role == role, , drop = FALSE]
      vapply(floods$peak_time[top], function(t) {
        any(t >= as.POSIXct(b$start, tz = "UTC") & t <= as.POSIXct(b$end, tz = "UTC") + 3599)
      }, TRUE)
    }
    if (length(top) && !any(in_window("calibration"))) {
      out <- c(out, paste("The three largest floods all fall in validation: the model is tested on",
                          "flows it was never fitted to. Move a year if you want it to learn them."))
    }
    if (length(top) && !any(in_window("validation"))) {
      out <- c(out, paste("The three largest floods all fall in calibration: nothing in validation",
                          "tests the model at the peaks."))
    }
  }
  out
}

# The fallback for a record without enough whole water years: by time.
.windows_by_time <- function(time, flow, rain, step, area_km2, floods, years, warnings, notes,
                             purpose, stamp, label) {
  seen <- which(is.finite(flow))
  .check(length(seen) > 2L, "There is no flow to split into windows.")
  from <- time[seen[1L]]
  to <- time[seen[length(seen)]]
  span <- as.numeric(difftime(to, from, units = "days"))
  warm <- min(90, 0.15 * span)
  a <- as.POSIXct(format(from + warm * 86400, "%Y-%m-%d", tz = "UTC"), tz = "UTC")
  cut <- as.POSIXct(format(from + (warm + 0.7 * (span - warm)) * 86400, "%Y-%m-%d", tz = "UTC"),
                    tz = "UTC")
  cal <- list(c(stamp(a), label(cut - step)))
  vali <- list(c(stamp(cut), label(to)))
  blocks <- .windows_blocks(cal, vali, time, rain, floods, step, area_km2)
  years$role <- ""
  warnings <- c(warnings, sprintf(paste(
    "The record has fewer whole water years than a warm-up and three scored years, so the",
    "windows are split by time, not by whole years: %.0f days of warm-up, then calibration and",
    "validation in about 70:30. Seasons are not balanced. Use whole water years, and more of",
    "them, for anything but a trial."), warm))
  notes <- c(notes, "Split by time: the record is too short for whole water years.")
  list(calibration = cal, validation = vali, blocks = blocks,
       years = years[, setdiff(names(years), c("first", "whole", "usable"))],
       warnings = c(warnings, .windows_balance(blocks, floods, time)), notes = notes,
       whole_years = FALSE, purpose = purpose)
}

#' @export
print.pdm_window_suggestion <- function(x, ...) {
  cat("Suggested windows (", x$purpose, ")\n", sep = "")
  for (n in x$notes) cat("  ", n, "\n", sep = "")
  cat("\n")
  b <- x$blocks
  b$years <- format(b$years)
  print(b, row.names = FALSE)
  cat("\n")
  if (length(x$warnings)) {
    cat("Look at:\n")
    cat(paste0("  - ", x$warnings), sep = "\n")
    cat("\n")
  }
  if (isTRUE(x$written)) {
    cat("Written to site.yml.\n")
  } else {
    cat("Nothing is written. To use these: suggest_windows(folder, write = TRUE), or\n",
        "  flode::set_catchment(folder, calibration = ..., validation = ...).\n", sep = "")
  }
  invisible(x)
}
