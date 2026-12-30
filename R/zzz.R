# ============================================================ #
# Tool:         zzz
# Description:  Namespace hooks: registers S7 methods when the package loads
# Flode Module: standalone; target reach.hydro
# Author:       Codex (AI-generated); human maintainer attribution not supplied
# Created:      2026-10-04
# Modified:     2026-10-05 - CX: Align with Flode Tier 3 target conventions
# Tier:         1
# Inputs:       Typed S7 components; depths in mm; time in hours
# Outputs:      Validated S7 objects or hydrological values with documented units
# Dependencies: S7; data.table; yaml; logger (structured logging; no fastverse equivalent)
# ============================================================ #

# S7 methods defined in this package for generics in other packages (such as print) must be
# registered when the namespace loads, or they are silently ignored.
.onLoad <- function(libname, pkgname) S7::methods_register()

# Package-level imports for roxygen: all of S7, data.table() for building tables, and the
# blocks the reports are built from.
#' @import S7
#' @importFrom ggplot2 autoplot
#' @importFrom data.table data.table
#' @importFrom reach.forcing compare_rain find_events flow_quality fu_curve gauge_response
#' @importFrom reach.forcing rain_setting_names read_calibration_inputs
#' @importFrom reach.forcing response_time_dmca screen_events
#' @importFrom reach.forcing water_balance
#' @importFrom reach.validate kge nse pbias
#' @importFrom reach.utils FlodeHydroData FlodePotEvapData align_series hydro_series
#' @importFrom reach.utils catchment_status convert_units fill_gaps in_summary module_catchment
#' @importFrom reach.utils module_file module_finish module_handoff module_record
#' @importFrom reach.utils preparation_notes read_flat_yaml read_hydro_series read_plot_notes
#' @importFrom reach.utils read_rating_handoff series_step_minutes
#' @importFrom reach.utils report_alert report_code report_figure report_heading report_image
#' @importFrom reach.utils report_list report_note report_table report_text settings_for_yaml
#' @importFrom reach.utils with_seed write_report zero_negatives
NULL
