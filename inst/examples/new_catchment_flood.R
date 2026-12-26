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
#   Work through the script a section at a time. run_catchment() does the work and stops on
#   purpose where you must decide: after the gauge list, after the rain comparison and after
#   the checks. Each stop says what to read. Nothing here shows that the flood-response
#   objective improves a real catchment; section 5 says how to test that on your own record.

library(flode)   # attaches reach.hydro and the other packages

# ---- 1. Make the catchment -------------------------------------------------------------------

# Fill these in. Flow is in m3/s; PET and rain in mm per step. A step of 0.25 is 15 minutes.
# Calibrate on the earlier years and keep the later ones back: use whole water years, and leave
# a year before the calibration window for the model to warm up. Either window may be a list of
# blocks, such as calibration = list(c("2016-10-01", "2018-09-30 23:45"), c("2019-10-01",
# "2021-09-30 23:45")) with a validation block between them; start with a calibration block.
# Once the rain is in place (section 3) and the checks have run, suggest_windows("My_River")
# proposes the windows from the record, and suggest_windows("My_River", write = TRUE) uses them.
new_catchment(
  "My_River",                                       # made if it is not there
  name        = "My River at My Gauge",
  gauge       = "12345",                            # the station's number, kept as text
  area_km2    = 52.3,                               # catchment area above the gauge
  step_hours  = 0.25,                               # the step of every file
  period      = c("2015-10-01", "2024-10-01"),      # from (inclusive) to (exclusive), UTC
  calibration = c("2016-10-01", "2021-09-30 23:45"),
  validation  = c("2021-10-01", "2024-09-30 23:45"),
  flood_response = TRUE,                            # calibrate on the floods themselves
  effort      = "quick"                             # about 20 minutes on 15-minute data
)

# ---- 2. Put the data in it -------------------------------------------------------------------

# Copy your files into My_River/data/ now:
#   flow.csv       time,value        river flow, m3/s
#   pet.csv        time,value        potential evaporation, mm per step (not per day)
#   catchment.shp  the boundary, with its .dbf, .shx and .prj; or boundary.csv with columns x
#                  and y in metres on British National Grid. The gauge search is centred on
#                  its centroid. If yours is a CSV: set_catchment("My_River",
#                  catchment_boundary = "boundary.csv")
# Times are UTC, at the start of each step. data/README.txt has the layout.
#
# Rain gauges of your own go in data/ as well (one CSV each, mm per step); see rain.yml's
# gauges: block, and set gauge_source: files. Otherwise the gauges come from the EA Hydrology
# API, below.

# ---- 3. Find the gauges, compare the rain, check the record ---------------------------------

# The first call lists every 15-minute rain gauge near the catchment, nearest first, in
# 1_rain/tables/nearby_gauges.csv with a map in 1_rain/plots/, and stops. The search radius is
# the boundary's farthest point from its centroid plus 10 km (set search_radius_km to change
# it). It needs the EA Hydrology API through reach.io, so a network that allows it.
run_catchment("My_River")

# Choose several gauges from the list: the rain comparison scores them against the river, and a
# gauge that does not help shows in the report. Then run again.
set_catchment("My_River", gauge_ids = c("254336TP", "SS92F014"))   # your choice
run_catchment("My_River")     # downloads the gauges, builds and ranks the catchment rain, stops

# Open 1_rain/report.html: which average to calibrate on, and which gauges to distrust. The
# calibration takes the recommended series by itself. Run again for the checks. They line the
# data up and test them: the water balance by year, the rain against the flow, each flood's
# quick flow against its rain, the dry-weather recession, and the events report.
run_catchment("My_River")

# Read 3_checks/report.html in order, then 3_checks/events/report.html. The events report is
# the flood-response catalogue: each event, its baseline and windows, its class and weight.
# Look for floods set aside that you would keep, floods split that are one, and events with a
# flagged peak. The limits that decide these are in the full settings list (see section 6).
# With stage, flow and gaugings in data/ (see rating.yml), review_rating("My_River") first
# shows where the rating is least sure, which matters for the peaks.

# ---- 4. Calibrate, diagnose, test the inputs ----------------------------------------------

# A record that fails the checks (too much flow missing, fewer than 10 floods, more flow than
# rain) stops here whatever you say. Otherwise, release the gate: the calibration is the
# flood-response objective, set in section 1.
set_catchment("My_River", stop_after_checks = FALSE)
run_catchment("My_River")     # 4_calibration, 5_diagnostics and 6_uncertainty
catchment_status("My_River")

# Read 4_calibration/report.html and its flood section: the flags, the events heaviest first,
# what each component (response, peak, timing, shape, volume, false) contributed, and the
# events drawn on the model's hydrograph. The flags are prompts to look at, not verdicts.
# When it makes sense, rerun on a longer search: set_catchment("My_River", effort = "standard"),
# then run_catchment("My_River") again; only what the change reaches is rerun.

# ---- 5. Does the objective help on this catchment? -----------------------------------------

# Compare it with the staged calibration on the same data, judged on the validation years: copy
# the folder, switch the objective off there, clear the results, and run both.
#   file.copy("My_River", "My_River_staged", recursive = TRUE)
#   unlink(file.path("My_River_staged", c("4_calibration", "5_diagnostics", "6_uncertainty")),
#          recursive = TRUE)
#   set_catchment("My_River_staged", flood_response = FALSE)
#   run_catchment("My_River_staged")
# Then set the two validation scores side by side (each folder's 4_calibration/summary.md).
# NSE alone does not tell: it favours the whole record, and the objective fits the floods. Read
# the peaks and timing in each report's flood section too. One catchment is one case.
# inst/scripts/flood_response_benchmark.R does this over many catchments, and
# vignette("flood-response-objective", package = "reach.hydro") says what the objective scores.

# ---- 6. Every other setting ----------------------------------------------------------------

# site.yml holds the settings most people set. The rest (check limits, quality codes, snow,
# thresholds, peak tolerance, masks and more) take defaults and are listed, with comments, in
#   system.file("examples", "site.yml", package = "reach.hydro")
# and, for the rain, rain.yml beside it. Change one by name: set_catchment("My_River",
# check_min_floods = 5, peak_tolerance = 1).
