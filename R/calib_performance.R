# ============================================================ #
# Tool:         calib_performance
# Description:  The highest floods and the threshold crossings of the calibration and validation
#               years graded against the performance standards, for diagnose_site()
# Flode Module: reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-12-30
# Tier:         1
# Inputs:       Observed and modelled flow, the windows, and what the mask leaves out
# Outputs:      Tables of the graded floods and crossings, and of the share that pass; lines for the report
# Dependencies: reach.validate
# ============================================================ #

# The standards with the settings' changes, or what is wrong with those.
.try_standards <- function(changes) {
  known <- names(formals(reach.validate::performance_standards))
  odd <- setdiff(names(changes), known)
  if (length(changes) && (is.null(names(changes)) || length(odd))) {
    return(list(problem = paste0("give any of ", toString(known), ", not ",
                                 if (length(odd)) toString(odd) else "values without a name", ".")))
  }
  tryCatch(list(standards = do.call(reach.validate::performance_standards, lapply(changes, unlist))),
           error = function(e) list(problem = sub("^performance_standards: ", "", conditionMessage(e))))
}

# The `n` highest peaks of each window, graded. `windows` is a list of TRUE or FALSE at each step;
# `masked` why a step's flow is known to be wrong, or NA. The volume is over the 36 hours either
# side of the peak, and the model's peak the highest within 12, as in flode's inception report.
.graded_floods <- function(time, observed, modelled, windows, masked, standards, n = 20L) {
  each <- lapply(names(windows), function(w) {
    obs <- replace(observed, !windows[[w]], NA)
    peaks <- reach.validate::compare_peaks(time, obs, modelled, n = n, window_h = 12, volume_h = 36)
    at <- match(as.numeric(peaks$time), as.numeric(time))
    out <- which(!is.na(masked[at]))
    left_out <- if (length(out)) {
      data.frame(from = peaks$time[out], to = peaks$time[out], reason = masked[at][out])
    }
    graded <- reach.validate::grade_peaks(peaks, "flow", standards, left_out)
    share <- reach.validate::performance_summary(graded, standards)
    list(floods = if (nrow(graded)) cbind(window = w, graded),
         summary = if (nrow(share)) cbind(window = w, share))
  })
  list(floods = do.call(rbind, lapply(each, `[[`, "floods")),
       summary = do.call(rbind, lapply(each, `[[`, "summary")), standards = standards,
       step_min = stats::median(as.numeric(diff(time), units = "mins")))
}

# Each time the river rose to a threshold in each window, against the model's, graded for time.
# `levels` is a named vector of flows.
.graded_crossings <- function(time, observed, modelled, levels, windows, masked, standards) {
  each <- lapply(names(windows), function(w) {
    obs <- replace(observed, !windows[[w]], NA)
    x <- reach.validate::compare_crossings(time, obs, modelled, levels, window_h = 12)
    # The steps either side of a crossing give its time, so either can put it in doubt.
    before <- findInterval(as.numeric(x$time), as.numeric(time))
    why <- ifelse(is.na(masked[before]), masked[pmin(before + 1L, length(time))], masked[before])
    out <- which(!is.na(why))
    left_out <- if (length(out)) {
      data.frame(from = x$time[out], to = x$time[out], reason = why[out])
    }
    graded <- reach.validate::grade_crossings(x, standards, left_out)
    share <- reach.validate::crossing_summary(graded, standards)
    list(crossings = if (nrow(graded)) cbind(window = w, graded),
         summary = if (nrow(share)) cbind(window = w, share))
  })
  list(crossings = do.call(rbind, lapply(each, `[[`, "crossings")),
       summary = do.call(rbind, lapply(each, `[[`, "summary")))
}

# The report's lines on the crossings.
.crossing_notes <- function(x, stand_in) {
  if (is.null(x$summary)) return("- The river and the model crossed no warning threshold.")
  t <- x$summary
  count <- function(n, what) ifelse(n > 0L, sprintf(", %d %s", n, what), "")
  c(sprintf("- %s, crossing %s: %s%s%s%s.", paste0(toupper(substr(t$window, 1, 1)),
                                                 substring(t$window, 2)), t$threshold,
            ifelse(t$events > 0L,
                   sprintf("%.0f%% of %d Moderate or better for time%s", t$moderate_or_better_pct,
                           t$events, ifelse(t$meets %in% FALSE, ", short of the target", "")),
                   "none graded"),
            count(t$missed, "missed"), count(t$already_above, "with the model already above"),
            count(t$false_alarms, "false alarms")),
    "- Crossing times are found between readings by a straight line. One the model missed is Very Low.",
    if (stand_in) "- The thresholds are stand-ins, so this says nothing yet of real warnings.",
    "- Each crossing is in tables/performance_crossings.csv, and the counts in",
    "  tables/performance_crossing_summary.csv.")
}

# The report's lines on the floods.
.performance_notes <- function(p, crossings = NULL) {
  if (is.null(p$summary)) return(character(0))
  what <- c(size = "peak flow", timing = "peak timing", volume = "volume")
  lines <- vapply(unique(p$summary$window), function(w) {
    x <- p$summary[p$summary$window == w, ]
    sprintf("- %s: %s of up to %d floods Moderate or better%s.",
            paste0(toupper(substr(w, 1, 1)), substring(w, 2)),
            paste(sprintf("%s %.0f%%", what[x$measure], x$moderate_or_better_pct), collapse = ", "),
            max(x$events),
            if (all(x$meets)) "" else paste0("; short of the target for ",
                                             paste(what[x$measure[!x$meets]], collapse = " and ")))
  }, "")
  left <- sum(!is.na(p$floods$excluded))
  changed <- p$standards$changed
  moderate <- p$standards$limits$timing_min[3]
  c("### Against the performance standards", "",
    sprintf("The target is %g%% of floods Moderate or better. It does not stop the run.",
            p$standards$share_pct), "",
    unname(lines),
    if (p$step_min > moderate) {
      sprintf(paste("- The record has a value every %g minutes, and a Moderate time is within %g. A",
                    "peak one step out can't be Moderate, so the timing reads worse than it may be."),
              p$step_min, moderate)
    },
    if (left) sprintf("- %d of the floods not graded: the mask leaves their flow out.", left),
    if (length(changed)) sprintf("- Limits this project has changed: %s.", toString(changed)),
    "- Each flood's grades are in tables/performance_floods.csv, and the counts in",
    "  tables/performance_summary.csv. Peak level is not graded, as the model gives flow.",
    crossings, "")
}
