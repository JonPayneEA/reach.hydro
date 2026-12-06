# =============================================================================
# Tool:        reach.hydro package-level documentation
# Description: Package entry point, global variable declarations and start-up message
# Flode Module: reach.hydro (formerly flode.hydro)
# Author:      Forecasting and Warning Team
# Created:     2026-02-01
# Modified:    2026-02-23 - JP: initial skeleton
#              Rewritten at the package merge: the PDM leads, design hydrology follows.
#              The no-op .onLoad was removed; zzz.R registers the S7 methods.
# Tier:        1
# Inputs:      N/A (package-level)
# Outputs:     N/A (package-level)
# Dependencies: data.table, S7
# =============================================================================

#' reach.hydro: Hydrological modelling for flood forecasting
#'
#' Forecasting comes first. The package provides the Probability Distributed Model
#' (PDM, Moore 2007) with calibration, restartable states and forecast updating. As
#' secondary tools it provides flow and rainfall statistics, goodness-of-fit metrics
#' and the design hydrology methods of the Flood Estimation Handbook (FEH), ReFH2
#' and the Flood Studies Report (FSR).
#'
#' @section Forecasting with the PDM:
#' Build a model with [pdm_model()] or [pdm_presets()], run it with [sim_pdm()],
#' calibrate it with [calibrate_pdm_multi()] or [calibrate_project()], and update a
#' forecast from observed flow with [update_forecast()]. Score forecasts by lead time
#' with [hindcast_scores()]. Five capacity distributions, three recharge schemes,
#' reservoir routing and PACK snow processing are available.
#'
#' @section Goodness-of-fit:
#' [nse()], [kge()], [pbias()], [far()] and [gof_metrics()].
#'
#' @section Flow and rainfall statistics:
#' [flow_stats()], [baseflow_index()], [baseflow_separate()], [flow_duration_curve()],
#' [annual_maxima()], [peaks_over_threshold()], [rainfall_events()] and [areal_rainfall()].
#'
#' @section Design hydrology (secondary):
#' FEH Vol 3 flood frequency with [feh_single_site()], [feh_pooled()] and [feh_pot()];
#' FEH Vol 4 rainfall frequency with [feh_ddf()] and [feh_design_storm()]; ReFH2 with
#' [ReFH_params()] and [ReFH_run()]; the FSR unit hydrograph with [fsr_params()] and
#' [fsr_run()].
#'
#' @section References:
#' Moore, R.J. (2007). The PDM rainfall-runoff model.
#' *Hydrology and Earth System Sciences*, 11, 483-499.
#' <https://doi.org/10.5194/hess-11-483-2007>
#'
#' @docType package
#' @name reach.hydro-package
"_PACKAGE"

# Suppress R CMD CHECK notes for data.table's non-standard evaluation
utils::globalVariables(c(".SD", ".N", ".I", ".GRP", ".", ":="))

.onAttach <- function(libname, pkgname) {
  packageStartupMessage(
    "reach.hydro ", utils::packageVersion("reach.hydro"),
    " | PDM flood forecasting (Moore 2007) and design hydrology | ",
    "Forecasting and Warning Team"
  )
}
