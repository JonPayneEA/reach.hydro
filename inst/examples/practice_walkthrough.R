# ============================================================ #
# Tool:         practice_walkthrough
# Description:  Every stage of a catchment study, one function at a time, on made-up practice data
#               that ships with the package: the rain comparison, the rating review, the data
#               checks, the calibration, the diagnostics, the input uncertainty and the error
#               correction, then the status of the whole folder
# Flode Module: reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-12-21
# Tier:         1
# Inputs:       None: new_catchment(practice = TRUE) writes the data and the settings
# Outputs:      A catchment folder with 1_rain, 2_rating, 3_checks, 4_calibration,
#               5_diagnostics, 6_uncertainty and 7_postprocessing, each with report.html and
#               summary.md
# Dependencies: flode, which brings reach.hydro, reach.io, reach.rate and reach.postproc (the
#               last two for the rating and the error correction)
# ============================================================ #
#
# How to run it
#   Source it, or work through it a section at a time. It takes about five minutes at the quick
#   effort it sets, the last section included. Nothing leaves your machine, and no data of yours is used: the practice
#   catchment is a made-up river with two years of hourly flow, four rain gauges, a rating and
#   gaugings.
#
#   For your own catchment, run_catchment() does what sections 2 to 8 do, in order, and stops
#   where you must read something first (section 10). This script calls each module by hand
#   so you can see what each takes, writes and hands on. The same functions are what
#   run_catchment() calls.
#
#   Open each report.html as you go. The summary.md beside it says the same in plain text, and
#   the script prints its headline.

library(flode)   # attaches reach.hydro and the other packages

# Where the catchment goes. Change it to keep the folder; tempdir() is cleared when R closes.
folder <- file.path(tempdir(), "Practice_River")

# A line or two of each module's summary, so the script reads like a log.
headline <- function(module) {
  h <- yaml::read_yaml(file.path(folder, module, "handoff.yml"))
  cat("\n", module, ":", h$module$headline, "\n")
  invisible(h)
}
# To read a report in your browser as you go, uncomment the line in `look()`.
look <- function(module) {
  report <- file.path(folder, module, "report.html")
  message("Report: ", report)
  # utils::browseURL(report)
}

# ---- 1. Make the catchment ------------------------------------------------------------------

# practice = TRUE writes made-up data and settings that are ready to run. For a real river you
# give new_catchment() the name, gauge, area, step, period and windows, and put your own flow
# and PET files in its data/ folder (see new_catchment_flood.R and the Start here article).
# effort = "quick" searches for a short while; stop_after_checks = FALSE lets the run go on
# into the calibration once the checks have run.
new_catchment(folder, practice = TRUE, effort = "quick", stop_after_checks = FALSE)

# The folder now holds the settings files. Each is short; the longer commented versions, with
# every setting, are in system.file("examples", package = "reach.hydro").
list.files(folder)

# The calibration and validation windows are one pair of dates each. On a long record either may
# be a list of blocks (two years to calibrate on, one to check, two more to calibrate on and one
# more to check), which tests the model on a spread of conditions:
#   set_catchment(folder,
#     calibration = list(c("2010-10-01", "2012-09-30 23:45"), c("2013-10-01", "2015-09-30 23:45")),
#     validation  = list(c("2012-10-01", "2013-09-30 23:45"), c("2015-10-01", "2016-09-30 23:45")))
# The practice record is two years, too short to split, so it keeps one pair.

# ---- 2. The rain: 1_rain ----------------------------------------------------------------------

# Compares the ways of turning rain gauges into catchment rain (a plain average, Thiessen
# polygons, and a gridded estimate), against the river's own response, and judges each gauge.
# It writes the rain the later modules use, and the rain error they carry.
compare_rain(folder)
headline("1_rain")
look("1_rain")
# With the rain written, site.yml can be read and checked: until then it has no rain file.
settings <- read_site_settings(file.path(folder, "site.yml"))
settings                      # what site.yml says: the data, the windows, the effort
# Read: which rain fits the river best, and which gauges to distrust. A gauge the river never
# answers to is not a reason to drop it, but it is a reason to look at it.

# ---- 3. The rating: 2_rating -------------------------------------------------------------------

# Reviews the stage-discharge rating against the gaugings: where the curve fits, where it
# drifts, and whether it needs follow-up. It hands on the flows to leave out of the calibration
# and the band the peaks are tolerated within.
review_rating(folder)
headline("2_rating")
look("2_rating")
# Read: the band the rating gives at the high flows. A wide band at the peaks means the
# calibration should not chase them.

# ---- 4. The checks: 3_checks -------------------------------------------------------------------

# Checks the record before anything is fitted: the water balance, gaps, the Budyko position of
# each year, whether the runoff ratio drifts, the floods and their rain, and the recessions.
# A record that fails (too much flow missing, too few floods, more flow than rain) stops here.
check_record(folder)
headline("3_checks")
look("3_checks")
# Read: the water balance first. If the river carries away more water than fell, no model will
# fit it, and the cause is in the data: rain, flow or area. Then the flood table, which is the
# list of floods the flood-response objective scores.

# ---- 4b. The windows: suggest_windows() -----------------------------------------------------------

# Which years to calibrate on and which to keep back is a decision worth making from the record,
# and the checks have just read it. suggest_windows() proposes whole water years: a warm-up, the
# first two years to calibrate on, and every third year and the last held back for checking, so
# nine scored years come out as two to fit, one to check, two to fit, one to check, two more, one
# more. It also says what the split leaves unbalanced (floods in each window, the largest floods
# all in one, one window much wetter than the other). It changes nothing unless you say so.
# The practice record is under two years, so it is split by time instead and says so; a real
# record of six or more whole years gets blocks. To use a suggestion: suggest_windows(folder,
# write = TRUE). purpose = "water_resources" holds back the driest and wettest years instead.
suggest_windows(folder)

# ---- 5. The calibration: 4_calibration ----------------------------------------------------------

# Chooses a structure on the record, then searches in stages: the water balance and slow stores
# first, then the fast response, then a polish that weighs high and low flows fairly. With
# calibration_mode: manual it registers the data and stops, for calibration_app().
calibrate_site(folder)
headline("4_calibration")
look("4_calibration")
# Read: the validation score beside the calibration score. A large gap is overfitting; two
# similar scores are what you want. Then the parameters at their limits, and the flood section.

# ---- 6. The diagnostics: 5_diagnostics ----------------------------------------------------------

# Looks hard at the calibrated model on the years it never saw: hydrographs, flow duration,
# residuals, hits and misses at the warning thresholds, the seasons, the recessions, and how long
# the model's starting state matters at the start of each validation block.
diagnose_site(folder)
headline("5_diagnostics")
look("5_diagnostics")
# Read: the validation hydrograph and the hits and misses first. state_recovery.png says how
# much warm-up the model needs; compare it with the warm-up the calibration was given.

# ---- 7. The input uncertainty: 6_uncertainty -----------------------------------------------------

# Re-runs the model with the rain changed by the error the rain comparison found, storm by storm,
# and says how much of the miss at the large floods the rain could explain.
input_uncertainty(folder)
headline("6_uncertainty")
look("6_uncertainty")
# Read: whether the observed peaks fall inside the band the rain error gives. If they do, a
# poor peak is as likely the rain's fault as the model's.

# ---- 8. The error correction: 7_postprocessing ---------------------------------------------------

# Tries AR and ARMA error-correction sets on the model's errors, as the forecasting system
# updates a forecast, scores each at fixed lead times over the validation floods, and recommends
# one for sign-off. It never adopts one. The practice model runs hourly, so the sets are for
# testing only: work them out again at 15 minutes before they go live.
postprocess_site(folder)
headline("7_postprocessing")
look("7_postprocessing")
# Read: the lead-time plot (error with and without updating) and the recommendation.

# ---- 9. Where everything stands ------------------------------------------------------------------

# What has run, what is out of date, and where to start reading (index.md in the folder says the
# same). A module is out of date when an earlier module it reads has been run again since: the
# status follows the modules, not the settings. After changing a setting, run the module it
# belongs to yourself, and the ones that read it show as out of date.
catchment_status(folder)
check_record(folder)           # run the checks again, as after fixing a data problem
catchment_status(folder)       # 4_calibration and 7_postprocessing read the old checks: out of date

# ---- 10. The same thing in one call ------------------------------------------------------------

# On a real catchment you rarely call the modules by hand. run_catchment() runs the first module
# that has not run or is out of date, then the next, and stops at the rain, the rating and the
# checks so you read each before the next is built on it. proceed = TRUE passes the rain and
# rating stops (a record that fails the checks is stopped whatever you say). Here it reruns the
# calibration and everything after it, which takes a couple of minutes.
run_catchment(folder, proceed = TRUE)
catchment_status(folder)       # every module ok again

# ---- Where next ------------------------------------------------------------------------------------

# Your own catchment:      inst/examples/new_catchment_flood.R, or the Start here article
# Every setting:           inst/examples/site.yml and the settings-files article
# What each plot means:    the HOW TO READ notes in inst/notes/calibration_plots.R, shown in the
#                          reports beside each plot
# Troubleshooting:         vignette("troubleshooting", package = "reach.hydro")
