# ============================================================ #
# Tool:         getting_started
# Description:  A first tour of reach.hydro for a new user: the PDM rainfall-runoff model run
#               on a made-up river whose true parameters are known, scored, calibrated and
#               compared with the truth, then the route to a study of your own catchment
# Flode Module: reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-12-21
# Tier:         1
# Inputs:       None: the river is made up by synthetic_catchment()
# Outputs:      Objects and plots in your R session; nothing is written to disk
# Dependencies: reach.hydro
# ============================================================ #
#
# How to run it
#   Work through it a section at a time, reading what each prints. It takes about half a minute.
#   Sections 1 to 4 teach the model; section 5 is the route to your own catchment.
#
# What the package is for
#   reach.hydro fits a PDM (probability-distributed moisture) rainfall-runoff model to a river's
#   flow, rain and potential evaporation, checks the fit, and prepares an error correction for
#   forecasting. The model turns rain and PET (mm per step) into flow (m3/s) at a gauge.

library(reach.hydro)

# ---- 1. A model --------------------------------------------------------------------------------

# A configuration says which pieces the model has: how the rain is split (a distribution of
# soil storage), how water drains (fast and slow stores), and the groundwater. The presets are
# starting points.
pdm_presets()                      # the names of the presets
config <- pdm_presets("standard")  # a model of the usual shape
config$area_km2 <- 60              # the catchment area, km2
model <- pdm_from_config(config)
model

# ---- 2. A river to practise on -------------------------------------------------------------------

# A made-up catchment: rain, PET, a "true" model, and the flow it makes with a little error added,
# as a gauge would measure it. Because the truth is known, you can see how well a calibration
# finds it. Real rivers do not offer that.
river <- synthetic_catchment(years = 4, dt = 1, seed = 3, area_km2 = 60)
names(river)
head(river$forcing)                # time, rain (mm per step), pet (mm per step)
summary(river$observed)            # the flow the "gauge" saw, m3/s

# ---- 3. Run it and score it ----------------------------------------------------------------------

# Run the model on the rain. Without calibration it knows nothing about this river.
state <- initial_state(model, 0.5)             # soil half full, to start
run <- run_pdm(model, river$forcing[c("rain", "pet")], state)
simulated <- run$output$q_m3s

# A scorecard of the usual measures: NSE (1 is perfect), log NSE (the low flows), KGE, bias.
pdm_scorecard(simulated, river$observed)

# The hydrograph, with the rain hanging from the top. A model that has not been fitted is
# usually well off.
series <- pdm_series(simulated, river$observed, rain = river$forcing$rain,
                     time = river$forcing$time, dt = 1)
plot(series, type = "hydrograph", period = c("2011-01-01", "2011-03-31"))

# ---- 4. Calibrate it ------------------------------------------------------------------------------

# Calibration searches the parameters for the best score. The bounds say how far each may move.
# The search (DDS) is given a budget of trials; 200 is a short one, enough to see it work.
bounds <- calibration_bounds(river$truth)
head(bounds)
fit <- calibrate_pdm(
  config, river$forcing[c("rain", "pet")], river$observed,
  lower = stats::setNames(bounds$lower, bounds$path),
  upper = stats::setNames(bounds$upper, bounds$path),
  objective = "nse", method = "dds", control = list(maxit = 200), seed = 1
)
names(fit)

# The calibrated model against the observations.
fitted_run <- run_pdm(fit$model, river$forcing[c("rain", "pet")],
                      initial_state(fit$model, 0.5))$output$q_m3s
pdm_scorecard(fitted_run, river$observed)
plot(pdm_series(fitted_run, river$observed, rain = river$forcing$rain,
                time = river$forcing$time, dt = 1),
     type = "hydrograph", period = c("2011-01-01", "2011-03-31"))

# Calibration finds a set that scores well, not always the true one: different parameters can
# give nearly the same flow. That is the reason to calibrate on one period and check on
# another, which the study modules in section 5 do for you. The scores above are on the same
# years the model was fitted to, so they flatter it.

# ---- 5. Your own catchment -------------------------------------------------------------------------

# The steps above are what a study does, with real data and many checks in between. A study has
# a folder, made by new_catchment(), and four functions do most of the work:
#
#   new_catchment()     makes the folder and its settings files, with the settings you give
#   set_catchment()     changes a setting by name, later
#   run_catchment()     runs each module in order, and stops where you must read first; it is in
#                       the flode package, so library(flode)
#   catchment_status()  says what has run and what is out of date
#
# The modules, in order, and what each answers:
#   1_rain            which rain fits the river, and which gauges to distrust
#   2_rating          whether the stage-discharge rating is sound, and where it is not
#   3_checks          whether the record can be modelled at all (water balance, floods)
#   4_calibration     the fitted model, with its calibration and validation scores
#   5_diagnostics     how it does on the years it never saw, and how much warm-up it needs
#   6_uncertainty     how much of the miss at the large floods the rain could explain
#   7_postprocessing  the error correction, recommended for sign-off, never adopted
#
# Try it on the practice catchment first. It is made up, runs in about five minutes and shows
# every stage:
#   file.edit(system.file("examples", "practice_walkthrough.R", package = "reach.hydro"))
#
# Then your own. Put flow.csv (m3/s), pet.csv (mm per step) and a catchment boundary in the
# folder's data/ directory:
#   new_catchment("My_River", name = "My River at My Gauge", gauge = "12345", area_km2 = 52.3,
#                 step_hours = 0.25, period = c("2015-10-01", "2024-10-01"),
#                 calibration = c("2016-10-01", "2021-09-30 23:45"),
#                 validation  = c("2021-10-01", "2024-09-30 23:45"))
#   run_catchment("My_River")     # run it again after each stop, once you have read the report
#
# The full script for a blank catchment, with the gauge search and every decision point:
#   file.edit(system.file("examples", "new_catchment_flood.R", package = "reach.hydro"))

# ---- Where to read ----------------------------------------------------------------------------------

# vignette("start-here", package = "reach.hydro")         the shortest route, with the four functions
# vignette("pdm-explained", package = "reach.hydro")      how the model works, without the algebra
# vignette("data-preparation", package = "reach.hydro")   getting your flow, PET and rain into shape
# vignette("settings-files", package = "reach.hydro")     every setting, in site.yml and rain.yml
# vignette("troubleshooting", package = "reach.hydro")    what the messages mean
# vignette("glossary", package = "reach.hydro")           the terms
