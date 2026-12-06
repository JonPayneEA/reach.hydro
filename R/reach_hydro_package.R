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
#' with [hindcast_scores()]. Five capacity distributions, four recharge schemes,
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

# The startup logo: a river with two bends, the name in the first and the version in the second,
# then a fact sheet of what it holds. Drawn in plain ASCII so no console, code page or log garbles it.
# The version slot is nine characters wide, between the second bend's banks; a development
# version such as 0.77.0.9000 shows as 0.77.0. Raw strings keep the backslashes as they are.
.reach_logo <- function(version) {
  version <- sub("^([0-9]+[.][0-9]+[.][0-9]+).*$", "\\1", as.character(version))
  version <- substr(version, 1L, 9L)
  pad <- 9L - nchar(version)
  slot <- paste0(strrep(" ", pad %/% 2L), version, strrep(" ", pad - pad %/% 2L))
  river <- c(
    r"---(             /____________\)---",
    r"---(          /_/ reach.hydro ~\_\                     /_______\)---",
    r"---(        //   /------------\ ~ \_\                // 0.77.0  \\)---",
    r"---(     /_/  /-/              \-\~  \_\           // ~/-------\~ \_\)---",
    r"---(  __/  ~//                    \-\   \_\      //~ //         \\~  \_)---",
    r"---(    ~/-/                         \-\   \____/  //             \-\)---",
    r"---(  --/                               \-\  ~   //                  \-)---",
    r"---(                                       \----/)---"
  )
  river <- sub(" 0.77.0  ", slot, river, fixed = TRUE)
  c(river, "", .reach_panel(version))
}

# The fact sheet under the river. Everything that can change is counted from the package, so the
# sheet cannot drift from the code: the version, and how many distributions, recharge schemes,
# routing schemes and presets there are. The rest is written out. Status is a statement of fact
# about approval: it is for engineering use, and operational approval has not been established.
.reach_panel <- function(version) {
  rule <- strrep("-", 42L)
  count <- function(n, what) paste0(n, " ", what)
  # Each capability line is backed by code: automatic calibration by calibrate_pdm() and
  # calibrate_site(); mass balance by balance_error_mm, written for every step; model state
  # restart by the final_state attribute of sim_pdm() and the state argument of run_pdm();
  # forecast state updating by update_forecast() with a state or error updater.
  c(
    paste0("  ", rule),
    paste0("  Version         ", as.character(version)),
    "  Engine          C",
    "  Interface       R / S7",
    "  Model structures",
    paste0("    Soil          ", count(length(.dist_registry()), "distributions")),
    paste0("    Recharge      ", count(length(.recharge_registry()), "schemes")),
    paste0("    Routing       ", count(length(.route_registry()), "schemes")),
    paste0("    Presets       ", count(length(pdm_presets()), "configurations")),
    "  Capabilities",
    "    Automatic calibration",
    "    Mass balance checks",
    "    Model state restart",
    "    Forecast state updating",
    "  Status          Engineering use",
    "                  Operational approval not established",
    "  Try             pdm_presets()",
    paste0("  ", rule)
  )
}

# show_logo is an argument so a test can reach the logo path, which a script or CI never takes.
.onAttach <- function(libname, pkgname,
                      show_logo = interactive() && isTRUE(getOption("reach.hydro.logo", TRUE))) {
  version <- utils::packageVersion("reach.hydro")
  # The logo is for a person at a console. Scripts, CI and R CMD check get the one line.
  if (show_logo) {
    packageStartupMessage(paste(.reach_logo(version), collapse = "\n"))
  } else {
    packageStartupMessage(
      "reach.hydro ", version,
      " | PDM flood forecasting (Moore 2007) and design hydrology | ",
      "Forecasting and Warning Team"
    )
  }
}

#' Show the reach.hydro fact sheet
#'
#' Prints the sheet shown when the package is attached in an interactive session: the version,
#' the engine and interface, how many capacity distributions, recharge schemes, routing schemes
#' and presets the package holds, its capabilities and its status. Counts are read from the
#' package, so the sheet always matches the installed version. Useful in a bug report, or to
#' compare two installations.
#'
#' @param logo Print the river above the sheet, as at startup.
#' @return The lines printed, invisibly.
#' @examples
#' reach_info()
#' @export
reach_info <- function(logo = FALSE) {
  version <- utils::packageVersion("reach.hydro")
  lines <- if (isTRUE(logo)) .reach_logo(version) else .reach_panel(version)
  cat(lines, sep = "\n")
  invisible(lines)
}
