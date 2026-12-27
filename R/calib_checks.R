# ============================================================ #
# Tool:         calib_checks
# Description:  check_record(): the 3_checks module. The data lined up and checked, the water
#               balance year by year, the floods against their rain, the recessions and the
#               single gauges, before any model is run
# Flode Module: reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-12-05
# Tier:         1
# Inputs:       Settings from read_site_settings(); 1_rain and 2_rating when run
# Outputs:      3_checks: report.html, summary.md, handoff.yml, settings_used.yml, tables/,
#               plots/ and input_checks.txt; a pdm_record_checks list
# Dependencies: data.table, yaml
# ============================================================ #

# The events report of the checks module, with the same screen the checks use and the flood
# settings of the site. A failure here is noted and does not stop the checks.
.calib_events_report <- function(s, forcing, flow, flow_codes, rain_codes, dt, area, folder) {
  screen <- list(highest_gauged_m3s = s$highest_gauged_m3s, good_codes = s$flow_good_codes,
                 max_flagged_rise = s$event_max_flagged_rise_pct / 100,
                 rain_good_codes = s$rain_good_codes,
                 max_flagged_rain = s$event_max_flagged_rain_pct / 100)
  tryCatch(events_report(forcing$rain, flow, time = forcing$time, dt = dt, area_km2 = area,
                         output = folder, name = s$name, screen = screen, quality = flow_codes,
                         rain_quality = rain_codes, flood_settings = s$flood_response$settings),
           error = function(e) {
             .calib_say("   The events report could not be written: %s", conditionMessage(e))
             NULL
           })
}

#' Check a site's record before calibrating
#'
#' The first of the four calibration modules, `3_checks`, and the first step of
#' `calibrate_site.R`: the data read, lined up and checked; the water balance year by year
#' (runoff ratios, losses against evaporation, the Budyko plot and the double-mass curve), the
#' first check on the rain; each flood's quick flow against its rain; how the river drains in
#' dry weather; and, with single rain gauges, which one the river answers to. Nothing is
#' calibrated.
#'
#' The module is written in the folder `output:` names in `site.yml`, by default the folder
#' of `site.yml` itself, so in a catchment's folder it sits beside `1_rain` and `2_rating`.
#' Like every module it holds `report.html` and `summary.md`, `handoff.yml`,
#' `settings_used.yml`, `tables/` and `plots/`; each plot's HOW TO READ note sits under it in
#' the report. Its record names the hand-offs of `1_rain` and `2_rating` it read, so
#' [reach.utils::catchment_status()] marks it out of date when either is run again.
#'
#' [calibrate_site()] runs it itself when `3_checks` is missing or out of date. Run it again
#' after changing the data files.
#'
#' @param settings The path to `site.yml`, a catchment's folder holding one, or settings read
#'   with [read_site_settings()].
#' @return A `pdm_record_checks` list, invisibly: `settings`, `forcing` (time, rain and
#'   potential evaporation, on one step, the first rain file's), `flow` (m3/s on the same
#'   steps), `wb` ([reach.forcing::water_balance()]), `events` ([reach.forcing::screen_events()]), `recessions`
#'   ([recession_analysis()]), `gauge_response` ([reach.forcing::gauge_response()], or `NULL`),
#'   `rain_compared` (with several rain files, their totals, or `NULL`), `handoff` and
#'   `folder`.
#' @seealso [calibrate_site()], [diagnose_site()], [input_uncertainty()]; `flode::new_catchment()`
#'   sets up the folder
#' @export
#' @examples
#' \dontrun{
#' library(flode)   # new_catchment() sets up the practice catchment
#' folder <- new_catchment(file.path(tempdir(), "checks_example"), practice = TRUE,
#'                       effort = "quick", stop_after_checks = FALSE)
#' reach.forcing::compare_rain(folder)      # the rain the site modules use
#' checks <- check_record(folder)
#' checks$wb$record
#' }
check_record <- function(settings) {
  s <- .calib_settings(settings)
  say <- .calib_say
  dt <- s$step_hours
  area <- s$area_km2
  listed <- function(x) if (length(x)) paste(x, collapse = ", ") else "none"
  folder <- .calib_folder(s, "3_checks")
  out <- function(name) .calib_out(folder, name)
  report <- .calib_report(folder, sprintf("%s: the record checked", s$name), s)
  note <- report$note
  say("reach.hydro record checks: %s (%s km2), into %s", s$name, area, folder)

  # The rain comparison's hand-off, when the settings name it: where the rain came from, and
  # its warnings at the head of the report, where they cannot be missed.
  if (!is.null(s$calibration_inputs)) {
    ci <- s$calibration_inputs
    say("Rain from the rain comparison (%s, %s): %s calibrates", ci$made_by, ci$made_on,
        names(ci$rain)[1])
    note("## From the rain comparison", "",
         sprintf(paste("The rain is the comparison's in `%s` (%s, %s), judged over %s to %s:",
                       "`%s` calibrates%s."),
                 dirname(ci$file), ci$made_by, ci$made_on, ci$period[1], ci$period[2],
                 names(ci$rain)[1],
                 if (length(ci$rain) > 1) {
                   paste0("; also compared: ", paste0("`", names(ci$rain)[-1], "`",
                                                      collapse = ", "))
                 } else {
                   ""
                 }),
         if (s$rain_error_from_comparison) {
           sprintf("The rain error, %.2f, is the comparison's.", s$rain_error)
         },
         "")
    if (length(ci$warnings)) {
      say("  The rain comparison warns:")
      for (w in ci$warnings) say("  - %s", w)
      note("It warns:", "", paste0("- ", ci$warnings), "")
    }
  }

  # ---- 1. The data -------------------------------------------------------------------------

  say("1. Reading and checking the data")
  d <- .calib_data(s)
  grid <- d$grid
  flow <- d$flow
  forcing <- d$forcing
  rains <- d$rains
  years <- d$years
  missing_flow <- 100 * mean(!is.finite(flow))
  flow_codes <- attr(d$raw$flow, "quality")
  flow_codes <- if (!is.null(flow_codes)) flow_codes[match(grid$time, d$raw$flow$time)]
  .flow_code_check(flow_codes, s)
  rain_raw <- d$raw[[names(s$rain)[1]]]
  rain_codes <- attr(rain_raw, "quality")
  rain_codes <- if (!is.null(rain_codes)) rain_codes[match(grid$time, rain_raw$time)]
  .code_check(rain_codes, s$rain_good_codes, s$rain_missing_codes, s$rain_flagged_codes, "rain")
  writeLines(utils::capture.output(print(check_inputs(forcing, flow, area))),
             file.path(folder, "input_checks.txt"))
  .calib_png(out("series.png"), function() {
    graphics::layout(matrix(1:2), heights = c(1, 2))
    step <- dt * 3600
    reach.viz::flood_rain(grid$time - step, grid$time, forcing$rain, ylab = "Rain (mm/step)",
                          xlim = range(grid$time), main = "Rain and flow over the whole record")
    reach.viz::flood_par(mar = c(2.6, 4.4, 0.6, 1))
    reach.viz::flood_plot(grid$time, flow, type = "l", col = .colour("observed"),
                          ylab = "Flow (m3/s)", xlab = "", ylim = range(0, flow, na.rm = TRUE))
  })
  note("## 1. The data", "",
       sprintf("- %.1f years of %s data, from %s to %s.", years,
               if (dt < 1) sprintf("%g-minute", dt * 60) else sprintf("%g-hour", dt),
               format(min(grid$time), "%d %b %Y"), format(max(grid$time), "%d %b %Y")),
       sprintf("- Flow is missing for %.1f%% of the steps.%s", missing_flow,
               if (missing_flow > 10) " That is a lot: check the gauge record for long gaps."
               else " Missing flow is skipped when scoring, so a little does no harm."),
       if (isTRUE(s$snow)) "- Snow: the rain is PACK rain plus melt, from the temperature.",
       "- Look at the series below: rain on top, flow below. Flat lines or sudden steps in",
       "  the flow usually mean gauge problems, not hydrology. input_checks.txt lists the",
       "  checks on the inputs.", "")
  report$plot("series.png", "Rain and flow over the whole record")

  # ---- 2. The water balance ----------------------------------------------------------------

  say("2. The water balance, year by year")
  wb <- water_balance(forcing, flow, area)
  data.table::fwrite(wb$years, out("water_balance_by_year.csv"))
  pdm_save(wb, out("budyko.png"), type = "budyko")
  pdm_save(wb, out("years.png"), type = "years")
  pdm_save(wb, out("double_mass.png"), type = "double_mass")
  yr <- wb$years
  over_limit <- .calib_budyko_years(out("budyko_by_year.png"), yr)
  .calib_png(out("runoff_ratio_by_year.png"), function() {
    reach.viz::flood_par(mar = c(4.6, 4.4, 3.4, 1))
    flagged <- nzchar(yr$flags)
    reach.viz::flood_bars(yr$runoff_ratio, names.arg = yr$period, las = 2,
                      col = .colour(ifelse(flagged, "flag", "simulated")),
                      ylim = c(0, max(1.1, 1.1 * max(yr$runoff_ratio, na.rm = TRUE))),
                      ylab = "Runoff ratio (flow / rain)")
    graphics::abline(h = wb$record$runoff_ratio, lty = 1, col = .colour("observed"))
    graphics::abline(h = 1, lty = 2, lwd = 1.5, col = .colour("threshold"))
    reach.viz::flood_key(c("Year", if (any(flagged)) "Flagged year", "Whole record",
                           "Flow equals rain"),
                         col = .colour(c("simulated", if (any(flagged)) "flag", "observed",
                                       "threshold")),
                         pch = c(15, if (any(flagged)) 15, NA, NA), pt.cex = 1.8,
                         lty = c(NA, if (any(flagged)) NA, 1, 2),
                         main = "Runoff ratio by water year")
  })
  rec <- wb$record
  bfi <- wb$bfi %||% NA_real_
  verdict <- if (rec$runoff_ratio > 1) {
    paste("**More flow than rain.** The rain is too low (gauges under-catch in the uplands),",
          "or water arrives from outside the catchment (springs fed from a neighbouring",
          "aquifer). Calibrating on this rain will distort the model. If the catchment is not",
          "groundwater-fed, give a range for rainfall_factor, such as [1.0, 1.5].")
  } else if (rec$loss_over_pet > 1) {
    paste("**More water lost than evaporation can take.** The rain may be too high, or water",
          "leaves unseen: abstraction, groundwater flowing under the gauge, or sewers in",
          "towns. The model will make up the difference in its stores; treat the fit with",
          "care.")
  } else if (rec$runoff_ratio < 0.35 && is.finite(bfi) && bfi > 0.65) {
    paste("**A groundwater-fed catchment losing water.** A low runoff ratio with a high",
          "baseflow index usually means water leaves through the aquifer or is abstracted.",
          "The groundwater extension's abstraction term may be needed (see the reach.hydro article",
          "on groundwater).")
  } else {
    paste("**The balance looks plausible.** The flow is a believable share of the rain, and",
          "the losses are within what evaporation can take.")
  }
  n_flagged <- sum(nzchar(yr$flags))
  note("## 2. The water balance", "",
       "The water balance is the first check on the rain, the input with the largest errors.",
       "Over a year, rain = flow + evaporation + change in storage, and storage changes",
       "little from year to year, so the flow should be a steady share of the rain.", "",
       sprintf("- Runoff ratio (flow / rain) for the whole record: **%.2f**.",
               rec$runoff_ratio),
       sprintf("- Losses (rain - flow) against potential evaporation: **%.2f**. Below 1 is",
               rec$loss_over_pet),
       "  normal: actual evaporation is less than potential.",
       if (is.finite(bfi)) sprintf("- Baseflow index: %.2f (near 1: groundwater-fed).", bfi),
       sprintf("- %d of %d water years are flagged (amber in runoff_ratio_by_year.png).",
               n_flagged, nrow(yr)),
       "", verdict, "")
  if (length(wb$change$message)) {
    note(sprintf("**The runoff ratio shifts after %s**, from %.2f to %.2f. %s",
                 wb$change$after_year, wb$change$before, wb$change$after, wb$change$message),
         "Look for the bend in double_mass.png. If the shift is in the data (a new rain",
         "gauge, a new rating), calibrate on the years after it.", "")
  }
  report$plot("runoff_ratio_by_year.png", "The runoff ratio by water year")
  report$plot("budyko.png", "Each water year against the limits physics allows")
  report$plot("budyko_by_year.png", "The same, with each water year named")
  note(if (length(over_limit)) {
    sprintf(paste("- Above the energy limit (more rain lost than potential evaporation allows): %s.",
                  "Rain too high, flow too low, or water going into storage; check whether they",
                  "follow a dry spell, and whether they cluster in time."),
            paste(over_limit, collapse = ", "))
  } else "- No water year is above the energy limit.", "")
  report$plot("double_mass.png", "Cumulative flow against cumulative rain")
  report$plot("years.png", "The runoff ratio and the losses, year by year")

  # Several rain files: how much they disagree is the size of the rain's uncertainty.
  rain_compared <- NULL
  if (length(rains) > 1) {
    totals <- vapply(rains, function(r) sum(r, na.rm = TRUE) / years, numeric(1))
    ratio <- vapply(d$forcings, function(f) water_balance(f, flow, area)$record$runoff_ratio,
                    numeric(1))
    rain_compared <- data.frame(rain = names(rains), rain_mm_per_year = round(totals),
                                runoff_ratio = round(ratio, 3))
    data.table::fwrite(rain_compared, out("rain_series_compared.csv"))
    .calib_png(out("rain_series_compared.png"), function() {
      reach.viz::flood_par(mar = c(3, 4.4, 2.4, 1))
      reach.viz::flood_bars(totals, col = .colour("rain"), ylab = "Rain (mm a year)",
                            main = "The rain series compared")
    })
    spread <- 100 * (max(totals) - min(totals)) / min(totals)
    note(sprintf("**The rain series differ by %.0f%%** in their yearly totals", spread),
         sprintf("(%s). That spread is the size of the error in the rain: the model can only",
                 paste(sprintf("%s %.0f mm", names(totals), totals), collapse = ", ")),
         "be as good as the rain it is given. The first series is used to calibrate.", "")
    report$plot("rain_series_compared.png", "The rain series compared")
  }

  # ---- 3. Floods and their rain ------------------------------------------------------------

  say("3. Floods and their rain")
  events <- screen_events(find_events(forcing$rain, flow, forcing$time, dt = dt,
                                      area_km2 = area),
                          flow, highest_gauged_m3s = s$highest_gauged_m3s,
                          quality = flow_codes, good_codes = s$flow_good_codes,
                          max_flagged_rise = s$event_max_flagged_rise_pct / 100,
                          rain_quality = rain_codes, rain_good_codes = s$rain_good_codes,
                          max_flagged_rain = s$event_max_flagged_rain_pct / 100)
  data.table::fwrite(events, out("events.csv"))
  if (isTRUE(s$events_report)) {
    say("   The events report: the floods the calibration will fit")
    .calib_events_report(s, forcing, flow, flow_codes, rain_codes, dt, area, out("events"))
  }
  pdm_save(events, out("events_balance.png"), type = "balance")
  flagged <- unlist(strsplit(events$flags[nzchar(events$flags)], "; ", fixed = TRUE))
  reasons <- if (length(flagged)) {
    tab <- sort(table(flagged), decreasing = TRUE)
    paste(sprintf("%s (%d)", names(tab), as.integer(tab)), collapse = ", ")
  } else {
    "none"
  }
  note("## 3. Floods and their rain", "",
       sprintf("- %d floods found; %d set aside from the flood scores. Reasons: %s.",
               nrow(events), sum(!events$use), reasons),
       "- events_balance.png sets each flood's quick flow against its rain. A flood with more",
       "  quick flow than rain is a storm the rain gauges missed: it would teach the model the",
       "  wrong lesson, so it is set aside. Many of them point to a poor rain record.",
       sprintf("- A flood whose peak, or more than %g%% of whose rise, is flagged or missing is set",
               s$event_max_flagged_rise_pct),
       "  aside too: a flagged peak is a line drawn through a gap, not an observation.",
       sprintf("- So is a flood whose rain window has more than %g%% of its steps flagged: that rain may",
               s$event_max_flagged_rain_pct),
       "  have missed the burst that drove the peak.",
       if (isTRUE(s$events_report))
         c("- events/report.html is the events report: the catalogue of floods, a gallery of the largest,",
           "  and a sweep of the settings."),
       "",
       if (is.null(rain_codes)) c(
         "- **The rain screen was not applied.** The first rain series has no quality codes in this",
         "  run, so no flood was set aside for flagged rain. A catchment run's rain series, in",
         "  `1_rain/series/`, hold only time and value. Point `site.yml` at a rain file that carries",
         "  the codes to apply it.", ""))
  report$plot("events_balance.png", "Each flood's quick flow against its rain")
  trend <- .calib_ratio_by_date(out("events_ratio_by_date.png"), events)
  report$plot("events_ratio_by_date.png", "Each flood's runoff ratio through the record")
  note(if (length(trend) == 4) {
    sprintf(paste("- The yearly median runoff ratio of floods of 5 mm or more, over %d years, changes by",
                  "%+.0f%% a decade (Theil-Sen); Kendall tau %+.2f, p = %.2f. %s"),
            trend[["years"]], trend[["per_decade_pct"]], trend[["tau"]], trend[["p"]],
            if (trend[["p"]] < 0.1) {
              paste("That is a trend worth a look: if it is real, a drifting rain gauge or rating",
                    "may be behind it, and the calibration years matter.")
            } else {
              paste("No clear trend, but ten years of seasonal scatter hide a change of a few",
                    "tens of per cent: read the plot as well.")
            })
  } else {
    "- Too few years with three or more floods of 5 mm to look for a trend in the flood ratio."
  }, "")
  # Where the flow's quality codes fall, and what a flood set aside for flagged flow looked like.
  if (!is.null(flow_codes)) {
    fq <- flow_quality(grid$time, flow, flow_codes, good = s$flow_good_codes,
                       missing = s$flow_missing_codes)
    if (!is.null(fq$by_band)) {
      pdm_save(fq, out("flow_quality_by_band.png"), type = "band")
      report$plot("flow_quality_by_band.png",
                  "The share of flow flagged in each flow band: flags that rise towards the peaks matter most")
      pick <- which(!events$use & grepl("flagged_", events$flags))
      if (length(pick)) {
        biggest <- pick[which.max(events$peak_flow[pick])]
        pdm_save(fq, out("flagged_flood.png"), type = "record", events = events,
                 event = biggest)
        report$plot("flagged_flood.png",
                    "The largest flood set aside for flagged flow: its window shaded, its rise darker")
      }
    }
  }

  # Recessions: how the river drains in dry weather says which groundwater store suits it,
  # before any model is run.
  recessions <- recession_analysis(flow, forcing$rain, dt = dt, time = forcing$time)
  data.table::fwrite(recessions$stores, out("recession_stores.csv"))
  .calib_png(out("recessions.png"), function() plot(recessions))
  note(sprintf(paste("- Recessions: the flow falls with a slope of %.2f (95%% interval %.2f",
                     "to %.2f), nearest %s **%s** store; consistent with the record: %s."),
               recessions$slope, recessions$ci[1], recessions$ci[2],
               if (grepl("^[aeiou]", recessions$nearest)) "an" else "a", recessions$nearest,
               listed(recessions$stores$store[recessions$stores$within_ci])),
       "  recessions.png shows it; the calibration's choice of groundwater store can be",
       "  checked against it.", "")
  report$plot("recessions.png", "How the river drains in dry weather")

  # Single gauges, if given: which one the river answers to, and which miss storms.
  response <- NULL
  odd <- character(0)
  if (length(d$gauge_names)) {
    gauge_names <- d$gauge_names
    gauges <- as.data.frame(stats::setNames(lapply(gauge_names, function(n) {
      convert_units(grid[[paste0("gauge: ", n)]], "mm_per_step", dt, "rain")
    }), gauge_names), check.names = FALSE)
    response <- gauge_response(gauges, flow, forcing$time, dt = dt, rain = forcing$rain,
                               area_km2 = area)
    data.table::fwrite(response$summary, out("gauge_response.csv"))
    data.table::fwrite(response$events, out("gauge_response_events.csv"))
    .calib_png(out("gauge_response.png"), function() plot(response))
    odd <- response$summary$gauge[response$summary$lag_h < 0 |
                                    response$summary$dry_events > 1]
    lags <- stats::setNames(response$summary$lag_h, response$summary$gauge)
    apart <- length(lags) > 1 && diff(range(lags)) >= 1
    note(sprintf("- Rain gauges: %s. %s", paste(gauge_names, collapse = ", "),
                 if (length(odd)) {
                   sprintf("Check %s: a negative lag or several dry events.",
                           paste(odd, collapse = ", "))
                 } else {
                   "None has a negative lag or repeated dry events."
                 }),
         if (apart) {
           c(sprintf("  The river answers to them at lags of %s.",
                     paste(sprintf("%s %g h", names(lags), lags), collapse = ", ")),
             "  Gauges a whole hour or more apart often mean a clock or time-zone error in",
             "  one: check the gauge whose lag differs from the rest, or from its neighbours",
             "  on the map.")
         },
         "  See gauge_response.png and gauge_response.csv.", "")
    report$plot("gauge_response.png", "How closely the flow follows each gauge's rain")
  }

  note("## Next", "",
       if (s$stop_after_checks) {
         c("The checks are done. Read the sections above. If they look sound, set",
           "stop_after_checks: false in the settings file, or in R",
           "settings$stop_after_checks <- FALSE, and run calibrate_site() to calibrate.")
       } else {
         "If the checks look sound, calibrate_site() calibrates on this record."
       })

  # ---- The hand-off ------------------------------------------------------------------------

  warnings <- c(
    if (rec$runoff_ratio > 1) "More flow than rain over the whole record.",
    if (rec$loss_over_pet > 1) "More water lost than evaporation can take.",
    if (missing_flow > 10) sprintf("Flow is missing for %.1f%% of the steps.", missing_flow),
    if (length(wb$change$message)) {
      sprintf("The runoff ratio shifts after %s.", wb$change$after_year)
    },
    if (length(odd)) sprintf("Rain gauges to check: %s.", paste(odd, collapse = ", ")),
    if (!is.null(s$calibration_inputs)) s$calibration_inputs$warnings)
  # What stops run_catchment() before it calibrates, and what it only notes. A stop is a record
  # that cannot support a calibration; a note is worth reading and need not block.
  kept <- sum(events$use)
  set_aside_pct <- if (nrow(events)) 100 * sum(!events$use) / nrow(events) else 0
  stops <- c(
    if (rec$runoff_ratio > 1) sprintf("More flow than rain over the record (runoff ratio %.2f).", rec$runoff_ratio),
    if (rec$loss_over_pet > 1) sprintf("More water lost than evaporation can take (%.2f of PE).", rec$loss_over_pet),
    if (missing_flow > s$check_max_missing_pct) {
      sprintf("Flow is missing for %.1f%% of the steps (the limit is %g%%).", missing_flow, s$check_max_missing_pct)
    },
    if (kept < s$check_min_floods) {
      sprintf("Only %d flood%s kept after screening (the least is %d).", kept, if (kept == 1) "" else "s", s$check_min_floods)
    })
  by_rain <- sum(grepl("flagged_rain", events$flags) & !events$use)
  by_flags <- sum(grepl("flagged_(peak|rise)", events$flags) & !events$use)
  notes <- c(
    if (by_rain > 0) {
      sprintf(paste0("%d flood%s set aside because the rain in its window is flagged. The model is ",
                     "still given the flagged rain outside floods (%s%% of the flagged steps)."),
              by_rain, if (by_rain == 1) " was" else "s were",
              format(.flagged_outside_floods(rain_codes, s$rain_good_codes, events)))
    },
    if (by_flags > 0) {
      sprintf(paste0("%d flood%s set aside because the peak or the rise rests on flagged flow. ",
                     "Scoring still includes the flagged steps unless mask_quality names the codes."),
              by_flags, if (by_flags == 1) " was" else "s were")
    },
    if (set_aside_pct > s$check_max_set_aside_pct) {
      sprintf("%.0f%% of the floods were set aside (the limit for a note is %g%%): look at the rain.", set_aside_pct, s$check_max_set_aside_pct)
    },
    if (length(wb$change$message)) sprintf("The runoff ratio shifts after %s.", wb$change$after_year))
  headline <- sprintf("runoff ratio %.2f, losses over PE %.2f; %d floods, %d set aside",
                      rec$runoff_ratio, rec$loss_over_pet, nrow(events), sum(!events$use))
  handoff <- .calib_finish(
    s, "3_checks", "check_record", headline,
    list(period = format(range(grid$time), "%Y-%m-%d %H:%M", tz = "UTC"),
         step_hours = dt,
         years = round(years, 2),
         rain = names(rains)[1],
         missing_flow_pct = round(missing_flow, 2),
         water_balance = list(runoff_ratio = rec$runoff_ratio,
                              loss_over_pet = rec$loss_over_pet,
                              bfi = if (is.finite(bfi)) bfi,
                              flagged_years = n_flagged,
                              shift_after = if (length(wb$change$message)) {
                                wb$change$after_year
                              }),
         events = list(found = nrow(events), set_aside = sum(!events$use),
                       by_reason = .set_aside_reasons(events)),
         flow_quality_codes = list(
           good = as.list(s$flow_good_codes), missing = as.list(s$flow_missing_codes),
           flagged = as.list(s$flow_flagged_codes),
           max_flagged_rise_pct = s$event_max_flagged_rise_pct,
           flagged_share_pct = if (is.null(flow_codes)) NULL else
             round(100 * mean(!is.na(flow_codes) & nzchar(flow_codes) &
                                !flow_codes %in% s$flow_good_codes), 2)),
         rain_quality_codes = list(
           good = as.list(s$rain_good_codes), missing = as.list(s$rain_missing_codes),
           flagged = as.list(s$rain_flagged_codes),
           max_flagged_rain_pct = s$event_max_flagged_rain_pct,
           screen_applied = !is.null(rain_codes),
           flagged_share_pct = if (is.null(rain_codes)) NULL else
             round(100 * mean(!is.na(rain_codes) & nzchar(rain_codes) &
                                !rain_codes %in% s$rain_good_codes), 2),
           flagged_outside_floods_pct = if (is.null(rain_codes)) NULL else
             .flagged_outside_floods(rain_codes, s$rain_good_codes, events)),
         recessions = list(slope = recessions$slope, ci = recessions$ci,
                           nearest = recessions$nearest),
         gauges_to_check = as.list(odd),
         stops = as.list(stops),
         notes = as.list(notes),
         warnings = as.list(warnings)),
    report, sprintf("%s: the record checked", s$name), read = c("1_rain", "2_rating"))
  say("Written to %s. Read report.html (or summary.md).", normalizePath(folder))
  invisible(structure(list(settings = s, forcing = forcing, flow = flow, wb = wb,
                           events = events, recessions = recessions,
                           gauge_response = response, rain_compared = rain_compared,
                           handoff = handoff, folder = folder),
                      class = "pdm_record_checks"))
}

#' @export
print.pdm_record_checks <- function(x, ...) {
  h <- x$handoff
  cat("Record checks for ", x$settings$name, ", in ", x$folder, "\n", sep = "")
  cat("  ", h$module$headline, "\n", sep = "")
  if (length(h$warnings)) cat(paste0("  - ", unlist(h$warnings)), sep = "\n")
  invisible(x)
}


# Stops the checks, naming the code, when a series carries a quality code that the settings call
# neither good, missing nor flagged. Guessing would let a mislabelled code count a flagged peak
# as good; the settings (flow_good_codes, flow_missing_codes, flow_flagged_codes, and the rain_
# ones) say what each code means.
.code_check <- function(codes, good, missing, flagged, what) {
  if (is.null(codes)) return(invisible(NULL))
  seen <- unique(as.character(codes))
  seen <- seen[!is.na(seen) & nzchar(seen)]
  unknown <- setdiff(seen, c(good, missing, flagged))
  if (length(unknown)) {
    stop("The ", what, " has quality code", if (length(unknown) > 1) "s" else "", " ",
         toString(sQuote(unknown, FALSE)), " that the settings do not name. Add ",
         if (length(unknown) > 1) "each" else "it", " to ", what, "_good_codes, ", what,
         "_missing_codes or ", what, "_flagged_codes in the settings file.", call. = FALSE)
  }
  invisible(NULL)
}

.flow_code_check <- function(codes, s) {
  .code_check(codes, s$flow_good_codes, s$flow_missing_codes, s$flow_flagged_codes, "flow")
}

# The share of the flagged rain steps that fall outside every flood's rain window: rain that is
# flagged and not set aside for, and so still reaches the model unchanged.
.flagged_outside_floods <- function(codes, good, events) {
  bad <- !is.na(codes) & nzchar(codes) & !codes %in% good
  if (!any(bad)) return(0)
  inside <- rep(FALSE, length(codes))
  if (all(c("rain_start", "rain_end") %in% names(events))) {
    for (e in seq_len(nrow(events))) {
      a <- events$rain_start[e]
      b <- events$rain_end[e]
      if (is.finite(a) && is.finite(b) && b >= a) inside[seq.int(a, b)] <- TRUE
    }
  }
  round(100 * sum(bad & !inside) / sum(bad), 1)
}

# How many floods each screen reason set aside: a flood with two reasons counts under both.
.set_aside_reasons <- function(events) {
  out <- list()
  for (r in c("small_rise", "quickflow_above_rain", "gaps", "flagged_peak", "flagged_rise",
              "flagged_rain")) {
    out[[r]] <- sum(grepl(r, events$flags, fixed = TRUE) & !events$use)
  }
  out
}
