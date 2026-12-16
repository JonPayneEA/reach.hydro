# ============================================================ #
# Tool:         new_catchment_flood
# Description:  A blank catchment, from your flow, PET and boundary to a calibration on the
#               flood-response objective: finds the rain gauges near the catchment, compares
#               the rain they give, runs every check, then calibrates, diagnoses and tests the
#               input uncertainty
# Flode Module: reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-12-16
# Tier:         1
# Inputs:       flow.csv, pet.csv and a catchment boundary (and rain gauge files of your own,
#               if you have them), in the catchment's data folder
# Outputs:      The catchment's numbered folders: 1_rain, 3_checks (with events/),
#               4_calibration, 5_diagnostics and 6_uncertainty, each with report.html
# Dependencies: reach.hydro, reach.io (the EA Hydrology API, for the nearby gauges)
# ============================================================ #
#
# How to run it
#   Work through the script a section at a time, not in one go. Two places stop on purpose:
#   the gauge search (section 3) waits for you to choose gauges, and the checks (section 5)
#   wait for you to read them. Nothing here shows that the flood-response objective improves a
#   real catchment; section 7 says how to test that on your own record.

library(reach.hydro)

# ---- 1. Your catchment ---------------------------------------------------------------------

catchment_folder <- "My_River"      # made if it is not there

# Fill these in. Flow is in m3/s; PET and rain in mm per step. A step of 0.25 is 15 minutes.
area_km2    <- 52.3                 # catchment area above the gauge, km2
step_hours  <- 0.25                 # time step of every file
period      <- c("2015-10-01", "2024-10-01")   # from (inclusive) to (exclusive), UTC

# Calibrate on the earlier years and keep the later ones back. Use whole water years, and leave
# a year before the calibration window for the model to warm up.
calibration <- c("2016-10-01", "2021-09-30 23:45")
validation  <- c("2021-10-01", "2024-09-30 23:45")

site_name   <- "My River at My Gauge"
gauge_id    <- "12345"              # the station's number, kept as text

# ---- 2. Make the folder and put the data in it --------------------------------------------

new_catchment(catchment_folder)

# Copy your files into My_River/data/ now:
#   flow.csv       time,value        river flow, m3/s
#   pet.csv        time,value        potential evaporation, mm per step (not per day)
#   catchment.shp  the boundary, with its .dbf, .shx and .prj; or boundary.csv with columns x
#                  and y in metres on British National Grid. The gauge search is centred on
#                  its centroid.
# Times are UTC, at the start of each step. Open data/README.txt for the layout.
#
# If you have rain gauges of your own, put one CSV each in data/ as well (time,value, mm per
# step) and note each one's easting and northing: they go in section 3.

# A small helper: set one key in a settings file, keeping the comment beside it. The files are
# plain YAML, so this is the same as editing them by hand.
set_key <- function(file, key, value) {
  lines <- readLines(file, warn = FALSE)
  at <- grep(paste0("^\\s*", key, ":"), lines)[1]
  if (is.na(at)) stop("No line for ", key, " in ", file, call. = FALSE)
  indent <- sub("^(\\s*).*", "\\1", lines[at])
  lines[at] <- paste0(indent, key, ": ", value)
  writeLines(lines, file)
}
rain_file <- file.path(catchment_folder, "rain.yml")
site_file <- file.path(catchment_folder, "site.yml")
q <- function(x) paste0("\"", x, "\"")

set_key(rain_file, "area_km2", area_km2)
set_key(rain_file, "step_hours", step_hours)
set_key(rain_file, "period_from", q(period[1]))
set_key(rain_file, "period_to", q(period[2]))
# If your boundary is a CSV, not catchment.shp, name it here:
# set_key(rain_file, "catchment_boundary", "boundary.csv")

set_key(site_file, "name", site_name)
set_key(site_file, "gauge", q(gauge_id))
set_key(site_file, "area_km2", area_km2)
set_key(site_file, "step_hours", step_hours)
set_key(site_file, "calibration", sprintf("[%s, %s]", q(calibration[1]), q(calibration[2])))
set_key(site_file, "validation", sprintf("[%s, %s]", q(validation[1]), q(validation[2])))

# ---- 3. Find the rain gauges near the catchment -------------------------------------------

# First run, with gauge_ids empty: every 15-minute gauge within the search radius of the
# catchment is listed, nearest first, in 1_rain/tables/nearby_gauges.csv with a map, and the
# run stops. The radius is the boundary's farthest point from its centroid plus 10 km; set
# search_radius_km in rain.yml to change it. This step needs the EA Hydrology API through
# reach.io, so it needs a network that allows it.
nearby <- compare_rain(catchment_folder)
nearby                                   # prints what to do next

# Read the list (and the map beside it, in 1_rain/plots/). Gauges inside the boundary come
# first, then the nearest outside it. Choose several: the rain comparison scores them against
# the river, and a gauge that does not help shows in the report. Put the WISKI IDs in here.
gauge_ids <- c("254336TP", "SS92F014")   # replace with your choice from nearby_gauges.csv
set_key(rain_file, "gauge_ids", sprintf("[%s]", paste(q(gauge_ids), collapse = ", ")))

# Or use gauge files of your own instead of, or as well as, the API's (they are listed in
# rain.yml's gauges: block, one line each, with x and y in metres on British National Grid):
#   gauge_source: files
#   gauges:
#     - {name: farm, file: gauge_farm.csv, x: 404000, y: 205500}
# Edit rain.yml by hand for that. Leave gauge_ids empty then.

# ---- 4. Compare the rain --------------------------------------------------------------------

# Second run: each gauge's rain is downloaded to data/ (a file already there is used as it is,
# so delete it to download again), and the catchment rain is built several ways and scored
# against the flow. This is the longest step before the calibration, as it downloads one
# gauge at a time.
rain <- compare_rain(catchment_folder)
rain$ranking[, c("rain", "place", "response_r", "lag_h")]
rain$recommended
rain$clocks[, c("gauge", "verdict")]     # a gauge whose clock is wrong shows here

# Open 1_rain/report.html. It says which average to calibrate on and why, and which gauges to
# distrust. calibrate_site() takes the recommended series from 1_rain/handoff.yml by itself, as
# site.yml has no rain: line.

# ---- 5. Run every check --------------------------------------------------------------------

# The rating is optional. With stage, flow and gaugings in data/ (see rating.yml), run
#   review_rating(catchment_folder)
# first: it shows where the rating is least sure, which matters for the floods' peaks.

# check_record() lines the data up and checks them: the water balance year by year, the rain
# against the flow, each flood's quick flow against its rain, the dry-weather recession, and
# the events report in 3_checks/events/ (the floods the calibration will fit).
checks <- check_record(catchment_folder)
checks

# Read 3_checks/report.html in order, then 3_checks/events/report.html. The events report is
# the flood-response catalogue: each event, its baseline and windows, its class and weight.
# Look for floods set aside that you would keep, floods split that are one, and events with
# a flagged peak. Settings that change these are in site.yml (event_max_flagged_rise_pct and
# the others beside it).
if (interactive()) {
  utils::browseURL(file.path(catchment_folder, "3_checks", "report.html"))
  utils::browseURL(file.path(catchment_folder, "3_checks", "events", "report.html"))
}
catchment_status(catchment_folder)       # what has run, and what is out of date

# ---- 6. Calibrate on the flood-response objective ----------------------------------------

# Only now release the gate and turn the objective on. flood_response: true uses the defaults
# (a list also takes any setting of calibrate_pdm()'s flood_settings). It replaces the staged
# search's events stage; the stages before it, on the water balance and slow stores, still run.
set_key(site_file, "stop_after_checks", "false")
set_key(site_file, "flood_response", "true")
# effort: quick is about 20 minutes on 15-minute data, a first look. standard takes an hour or
# two; thorough several hours. Start with quick, then rerun on standard once it makes sense.
set_key(site_file, "effort", "quick")
# choices: auto takes the rain comparison's choices (a rain factor, a mask, the rain error)
# wherever site.yml leaves them null. manual keeps only your settings and the defaults.
set_key(site_file, "choices", "auto")

settings <- read_site_settings(site_file)
settings
calibration_result <- calibrate_site(settings)
calibration_result$result$validation_score    # NSE on the years the fit never saw

# Read 4_calibration/report.html and its flood section: the flags, the events heaviest first,
# what each component (response, peak, timing, shape, volume, false) contributed, and the
# events drawn on the model's hydrograph. The flags are prompts to look at, not verdicts.

diagnosis <- diagnose_site(settings)          # 5_diagnostics: hydrographs, flow duration,
                                              # residuals, parameters against their limits
uncertainty <- input_uncertainty(settings)    # 6_uncertainty: rain and PET errors through the model
catchment_status(catchment_folder)

# ---- 7. Does the objective help on this catchment? ----------------------------------------

# Compare it with the staged calibration on the same data, judged on the validation years. Copy
# the folder, set flood_response to false there, remove the calibration folders, and run both:
#   file.copy(catchment_folder, "My_River_staged", recursive = TRUE)
#   unlink(file.path("My_River_staged", c("4_calibration", "5_diagnostics", "6_uncertainty")),
#          recursive = TRUE)
#   set_key("My_River_staged/site.yml", "flood_response", "false")
#   staged <- calibrate_site(read_site_settings("My_River_staged/site.yml"))
#   c(staged = staged$result$validation_score,
#     flood_response = calibration_result$result$validation_score)
# NSE alone does not tell: it favours the whole record, and the objective fits the floods. Read
# the peaks and timing in each report's flood section too. One catchment is one case.
# inst/scripts/flood_response_benchmark.R does this over many catchments, and
# vignette("flood-response-objective", package = "reach.hydro") says what the objective scores.
