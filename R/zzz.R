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
#' @importFrom data.table data.table
#' @importFrom reach.forcing find_events flow_quality response_time_dmca screen_events
#' @importFrom reach.forcing water_balance
#' @importFrom reach.forcing catchment_mask clock_check distance_to_boundary gauge_influence
#' @importFrom reach.forcing gauge_response h19_layouts h19_processed h19_radar lta_at
#' @importFrom reach.forcing merge_rainfall oudin_pet pet_check radar_by_season
#' @importFrom reach.forcing radar_season_factors rainfall_cross_validation rainfall_field
#' @importFrom reach.forcing rainfall_variogram read_boundary read_lta_grid test_season_factors
#' @importFrom reach.utils catchment_status module_catchment module_finish module_handoff
#' @importFrom reach.utils module_record settings_for_yaml read_flat_yaml
#' @importFrom reach.utils align_series convert_units fill_gaps preparation_notes
#' @importFrom reach.utils read_hydro_series zero_negatives
#' @importFrom reach.utils in_summary read_plot_notes report_alert report_code report_figure
#' @importFrom reach.utils report_heading report_image report_list report_note report_table
#' @importFrom reach.utils report_text with_seed write_report
NULL
