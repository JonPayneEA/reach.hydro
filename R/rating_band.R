# ============================================================ #
# Tool:         rating_band
# Description:  The rain comparison's pure steps where the balance fails: the dry steps for the
#               record check, the stage spike outside every event, the rating band's label,
#               and the candidate rating's band as shares of the flow. Moved from
#               inst/scripts/compare_rain.R unchanged in what they compute
#               (dev/compare-rain-refactor-plan.md); the calls to reach.rate stay in the script
# Flode Module: standalone; target reach.forcing
# Author:       reach.hydro contributors
# Created:      2026-11-30
# Tier:         1
# Inputs:       Rain, mm per step; stage, m; the events; a rating band by stage
# Outputs:      Vectors, data frames and text for compare_rain.R
# Dependencies: stats
# ============================================================ #

# Steps that are dry: no more than `dry_rain_mm` over the last `dry_hours` of `rain`, the
# window ending at the step. The first steps, before a full window, are not dry.
.rain_dry_steps <- function(rain, step_hours, dry_hours, dry_rain_mm) {
  window <- max(1L, round(dry_hours / step_hours))
  rain_sum <- stats::filter(rain, rep(1, window), sides = 1)
  !is.na(rain_sum) & as.numeric(rain_sum) <= dry_rain_mm
}


# What the candidate rating's band covers, in words, from its source ("combined", "sampling",
# "sampling (bootstrap)" or NULL) and the shared gauging error given, if any.
.rain_band_label <- function(band_source, gauging_uncertainty = NULL) {
  shared_text <- if (is.null(gauging_uncertainty)) {
    "the shared gauging error the gaugings state"
  } else {
    sprintf("a shared gauging error of %g%%", 100 * gauging_uncertainty)
  }
  switch(if (is.null(band_source)) "none" else band_source,
         combined = paste("sampling and", shared_text),
         sampling = "sampling only: no shared gauging error given",
         "sampling (bootstrap)" = "sampling only, from the bootstrap",
         "none")
}

# The candidate rating's band at each stage `hs`, held `n_at` steps of the record: `curve`
# (stage, steps, and the lower, median and upper flows); `share`, the band as shares of the
# record's volume, lower 0 or below and upper 0 or above (only with a stage record,
# `with_stage`); and, given the rating in force's flows at `hs`, `band`, the stages within the
# gauged range with each one's weight in the record's flow, for rating_follow_up().
.rain_band_summary <- function(hs, n_at, lims, with_stage, in_force_cms = NULL, gauged = NULL) {
  curve <- data.frame(stage_m = hs, steps = n_at, lower_cms = lims$lower,
                      median_cms = lims$median, upper_cms = lims$upper)
  share <- NULL
  if (with_stage) {
    volume <- sum(n_at * lims$median, na.rm = TRUE)
    share <- c(min(sum(n_at * lims$lower, na.rm = TRUE) / volume - 1, 0),
               max(sum(n_at * lims$upper, na.rm = TRUE) / volume - 1, 0))
  }
  band <- NULL
  if (!is.null(in_force_cms)) {
    curve$in_force_cms <- in_force_cms
    within_gauged <- hs >= gauged[1] & hs <= gauged[2]
    band <- data.frame(stage_m = hs, weight = n_at * in_force_cms, in_force_cms = in_force_cms,
                       lower_cms = lims$lower, upper_cms = lims$upper)[within_gauged, ]
  }
  list(curve = curve, share = share, band = band)
}

# The hand-off's rating band, as shares of the flow, from the candidate rating's band curve
# (`median_cms`, `lower_cms`, `upper_cms`): at most 50 flows, for peak_band() interpolates
# between them on log flow. Returns `band` and `source`, both NULL without a usable curve.
.rain_handoff_band <- function(band_curve, band_label) {
  if (is.null(band_curve)) return(list(band = NULL, source = NULL))
  ok <- is.finite(band_curve$median_cms) & band_curve$median_cms > 0 &
    is.finite(band_curve$lower_cms) & is.finite(band_curve$upper_cms)
  if (!any(ok)) return(list(band = NULL, source = NULL))
  b <- band_curve[ok, ]
  band <- data.frame(q = b$median_cms,
                     lower = pmin(b$lower_cms / b$median_cms - 1, 0),
                     upper = pmax(b$upper_cms / b$median_cms - 1, 0))
  band <- band[!duplicated(band$q), ]
  band <- band[order(band$q), ]
  if (nrow(band) > 50) band <- band[unique(round(seq(1, nrow(band), length.out = 50))), ]
  list(band = band,
       source = sprintf(paste("the candidate rating's 95%% band from the gaugings (%s),",
                              "2_rating/candidate_rating/candidate_band.csv"), band_label))
}
