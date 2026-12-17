# ============================================================ #
# Tool:         event_screen
# Description:  Screens events found by find_events() for ones a hydrologist would not trust:
#               a rise lost in the baseflow, more quick flow than rain, gaps, or a peak above
#               the highest gauging
# Flode Module: reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-11-07
# Modified:     2026-11-07 - First version
# Tier:         1
# Inputs:       Events from find_events(); observed flow (m3/s)
# Outputs:      The events with their rise above baseflow, flags and whether to use them
# Dependencies: none
# ============================================================ #

#' Screen events before scoring a model on them
#'
#' A hydrologist calibrating by eye discounts events they do not trust. The optimiser does not,
#' unless told. `screen_events()` flags them, so the event objective and the acceptance checks
#' can leave them out and a reviewer can see why.
#'
#' | Flag | Meaning | Leaves the event out by default |
#' |---|---|---|
#' | `small_rise` | The peak rises less than `min_rise` times the baseflow beneath it | Yes |
#' | `quickflow_above_rain` | More quick flow than rain (runoff ratio above `max_ratio`) | Yes |
#' | `gaps` | More than `max_gap` of the flow window is missing | Yes |
#' | `flagged_peak` | The peak step carries a quality code that is not good (`quality` given) | Yes |
#' | `flagged_rise` | More than `max_flagged_rise` of the steps from the start of the rise to the peak are flagged or missing (`quality` given) | Yes |
#' | `flagged_rain` | More than `max_flagged_rain` of the steps of the event's rain window carry a rain quality code that is not good (`rain_quality` given) | Yes |
#' | `above_gauging` | The peak is above the highest gauged flow | No |
#'
#' Every test works on flow above the baseflow line that [find_events()] draws between the
#' events' start and end points, not on total flow, so that a high, steady baseflow is neither
#' counted as event runoff nor mistaken for a rise. In a groundwater-fed catchment a small rise
#' on a large baseflow carries little information about peak size or timing: a few percent of
#' noise moves the peak by hours. `min_rise` is the share of the baseflow the rise must reach
#' for the event's peak and timing to count; raise it where baseflow dominates.
#'
#' An event whose peak, or whose rise, rests on flow the record's owner marked as estimated, suspect
#' or rejected is not an observation of that event: someone drew a line through a gap. The peak is
#' what a flood model is fitted to, so such an event is left out, not weighted down. Flagged steps
#' on the recession alone leave the event in. Give `quality`, the code at each step, to switch this
#' on; without it neither flag is raised. A step with no code is not flagged.
#'
#' Rain is held to the same rule. A flood's rain window is its input, so a step in it that the
#' owner of the record marked as estimated is not an observation of that storm: rain from a
#' donor gauge several kilometres away can miss the burst that drove the peak. Give `rain_quality`,
#' the rain's code at each step, and an event with any flagged step in its rain window (more than
#' `max_flagged_rain` of them) is left out. Rain flagged outside the events is not touched here.
#'
#' A peak above the highest gauged flow is flagged but kept: the rating may get its size wrong,
#' but rarely its timing, and these are usually the events that matter most. Add
#' `"above_gauging"` to `exclude` to leave them out.
#'
#' @param events Events from [find_events()], with its `baseflow` attribute; with an area, the
#'   runoff ratio is also tested.
#' @param observed Observed flow, m3/s, as passed to [find_events()].
#' @param min_rise Smallest rise of the peak above the baseflow beneath it, as a share of that
#'   baseflow.
#' @param max_ratio Largest plausible runoff ratio: quick flow over rain.
#' @param max_gap Largest share of the flow window that may be missing.
#' @param highest_gauged_m3s Optional highest gauged flow, m3/s.
#' @param quality `NULL`, or the quality code at each step of `observed`, as text.
#' @param good_codes The codes that mean the flow is good. Any other code is flagged.
#' @param rain_quality `NULL`, or the quality code of the rain at each step, as text, on the same
#'   steps as `observed`.
#' @param rain_good_codes The codes that mean the rain is good. Any other code is flagged.
#'   `NULL`, the default, uses `good_codes`.
#' @param max_flagged_rain Largest share of the steps of an event's rain window that may be
#'   flagged. 0 leaves out an event with any flagged rain step.
#' @param max_flagged_rise Largest share of the rise, from the start of the event's flow window
#'   to its peak, that may be flagged or missing.
#' @param exclude Flags that leave an event out (`use = FALSE`).
#'
#' @return `events` with `rise_ratio` (the peak's rise above the baseflow beneath it, over that
#'   baseflow; `Inf` where the baseflow is zero), `flags` (the flags raised, separated by
#'   `"; "`, or `""`) and `use`.
#' @examples
#' set.seed(4)
#' n <- 24 * 120
#' forcing <- data.frame(rain = ifelse(runif(n) < 0.05, rgamma(n, 0.7, scale = 5), 0),
#'                       pet = 0.05)
#' flow <- run_pdm(pdm_model(area_km2 = 20), forcing)$output$q_m3s
#' events <- find_events(forcing$rain, flow, dt = 1, area_km2 = 20)
#' screened <- screen_events(events, flow, min_rise = 0.5)
#' table(screened$flags)
#' @seealso [find_events()], [calibrate_pdm()], [calibration_checks()]
#' @export
screen_events <- function(events, observed, min_rise = 0.2, max_ratio = 1, max_gap = 0.1,
                          highest_gauged_m3s = NULL, quality = NULL,
                          good_codes = c("Good", "1"), max_flagged_rise = 0.25,
                          rain_quality = NULL, max_flagged_rain = 0, rain_good_codes = NULL,
                          exclude = c("small_rise", "quickflow_above_rain", "gaps",
                                      "flagged_peak", "flagged_rise", "flagged_rain")) {
  .check(is.data.frame(events) && all(c("flow_start", "flow_end", "peak_row") %in% names(events)),
         "events must come from find_events()")
  baseflow <- attr(events, "baseflow")
  .check(is.numeric(baseflow) && length(baseflow) == length(observed),
         "events must carry the baseflow line of find_events() for the same flow series")
  .check(.scalar(min_rise, 0), "min_rise must be a nonnegative number")
  .check(.scalar(max_ratio, 0, strict = TRUE), "max_ratio must be a positive number")
  .check(.scalar(max_gap, 0, 1), "max_gap must lie between 0 and 1")
  .check(is.null(highest_gauged_m3s) || .scalar(highest_gauged_m3s, 0, strict = TRUE),
         "highest_gauged_m3s must be a positive flow, or NULL")
  .check(is.null(quality) || (length(quality) == length(observed) && !is.list(quality)),
         "quality must give one code a step, as long as observed, or be NULL")
  .check(is.character(good_codes), "good_codes must be text, such as c(\"Good\", \"1\")")
  if (is.null(rain_good_codes)) rain_good_codes <- good_codes
  .check(is.character(rain_good_codes), "rain_good_codes must be text, such as c(\"Good\", \"1\")")
  .check(.scalar(max_flagged_rise, 0, 1), "max_flagged_rise must lie between 0 and 1")
  .check(is.null(rain_quality) || (length(rain_quality) == length(observed) &&
                                     !is.list(rain_quality)),
         "rain_quality must give one code a step, as long as observed, or be NULL")
  .check(.scalar(max_flagged_rain, 0, 1), "max_flagged_rain must lie between 0 and 1")
  known <- c("small_rise", "quickflow_above_rain", "gaps", "flagged_peak", "flagged_rise",
             "flagged_rain", "above_gauging")
  .check(is.character(exclude) && all(exclude %in% known),
         paste("exclude must name flags among", toString(known)))
  peak <- events$peak_row
  under <- baseflow[peak]
  rise <- events$peak_flow - under
  events$rise_ratio <- ifelse(under > 0, rise / under, Inf)
  missing_share <- vapply(seq_len(nrow(events)), function(e) {
    mean(!is.finite(observed[seq.int(events$flow_start[e], events$flow_end[e])]))
  }, numeric(1))
  # A flagged step has a code that is not good; a missing flow counts against the rise as well,
  # since a gap on the rise is as bad as an estimate there.
  code <- if (is.null(quality)) NULL else as.character(quality)
  flagged <- if (!is.null(code)) !is.na(code) & nzchar(code) & !code %in% good_codes
  peak_flagged <- if (is.null(code)) rep(FALSE, nrow(events)) else flagged[peak] %in% TRUE
  rise_bad <- if (is.null(code)) rep(0, nrow(events)) else {
    vapply(seq_len(nrow(events)), function(e) {
      i <- seq.int(events$flow_start[e], events$peak_row[e])
      mean(flagged[i] | !is.finite(observed[i]))
    }, numeric(1))
  }
  if (!is.null(code)) events$flagged_rise_share <- rise_bad
  rain_code <- if (is.null(rain_quality)) NULL else as.character(rain_quality)
  rain_bad <- if (is.null(rain_code) || !all(c("rain_start", "rain_end") %in% names(events))) {
    rep(0, nrow(events))
  } else {
    flagged_rain <- !is.na(rain_code) & nzchar(rain_code) & !rain_code %in% rain_good_codes
    vapply(seq_len(nrow(events)), function(e) {
      a <- events$rain_start[e]
      b <- events$rain_end[e]
      if (!is.finite(a) || !is.finite(b) || b < a) return(0)
      mean(flagged_rain[seq.int(a, b)])
    }, numeric(1))
  }
  if (!is.null(rain_code)) events$flagged_rain_share <- rain_bad
  raised <- list(
    small_rise = is.finite(events$rise_ratio) & events$rise_ratio < min_rise,
    quickflow_above_rain = if ("runoff_ratio" %in% names(events)) {
      is.finite(events$runoff_ratio) & events$runoff_ratio > max_ratio
    } else {
      rep(FALSE, nrow(events))
    },
    gaps = missing_share > max_gap,
    flagged_peak = peak_flagged,
    flagged_rise = rise_bad > max_flagged_rise,
    flagged_rain = rain_bad > max_flagged_rain,
    above_gauging = if (is.null(highest_gauged_m3s)) {
      rep(FALSE, nrow(events))
    } else {
      is.finite(events$peak_flow) & events$peak_flow > highest_gauged_m3s
    }
  )
  flags <- do.call(cbind, raised)
  events$flags <- if (nrow(events)) {
    apply(flags, 1L, function(row) paste(known[row], collapse = "; "))
  } else {
    character(0)
  }
  events$use <- if (nrow(events)) !apply(flags[, exclude, drop = FALSE], 1L, any) else logical(0)
  .as_events(events)
}
