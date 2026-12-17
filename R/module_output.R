# ============================================================ #
# Tool:         module_output
# Description:  What every module leaves in its folder, written in one place: handoff.yml, the
#               report and summary, settings_used.yml, and a refresh of index.md
# Flode Module: reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-12-16
# Tier:         1
# Inputs:       A module's folder and what it found
# Outputs:      handoff.yml, report.html, summary.md and settings_used.yml in the folder
# Dependencies: yaml
# ============================================================ #

# The opening of a module's hand-off: its record (name, when, version, headline, the checksums
# of the hand-offs it read), then who made it and when. `fun` names the function that ran, as
# the file says; `catchment` is the catchment's folder, where the modules it read are. The
# module adds what it hands on after these (c(.module_handoff(...), list(...))).
.module_handoff <- function(module, headline, fun, catchment = NULL, read = character(0)) {
  list(module = .module_record(module, headline, catchment, read),
       made_by = sprintf("%s, reach.hydro %s", fun, utils::packageVersion("reach.hydro")),
       made_on = format(Sys.Date()))
}

# Settings as settings_used.yml writes them, so a run can be repeated after the file changes:
# a data frame of up to 50 rows (the gauges, the thresholds) as a list of its rows, a longer one
# (gaugings given in R) as a note of its size, a named vector as a map, anything else as it is.
.settings_for_yaml <- function(x) {
  lapply(x, function(v) {
    if (is.data.frame(v) && nrow(v) <= 50L) {
      lapply(seq_len(nrow(v)), function(i) as.list(v[i, , drop = FALSE]))
    } else if (is.data.frame(v)) {
      sprintf("(a data frame given in R, %d rows)", nrow(v))
    } else if (!is.null(names(v)) && is.atomic(v)) {
      as.list(v)
    } else {
      v
    }
  })
}

# The files a module leaves, each only when given: handoff.yml (`handoff`, a list), the report
# and summary (`blocks`, with `title`; write_report() draws and writes them), and
# settings_used.yml (`used`, a list of settings). Then index.md is written again in
# `status_folder`, the catchment's folder, when that is given. Returns the report file, or NULL.
.module_finish <- function(folder, handoff = NULL, blocks = NULL, title = NULL, used = NULL,
                           status_folder = NULL) {
  if (!is.null(handoff)) {
    yaml::write_yaml(handoff, file.path(folder, "handoff.yml"), precision = 15)
  }
  report_file <- if (!is.null(blocks)) {
    write_report(blocks, folder, title, summary = "summary.md")
  }
  if (!is.null(used)) {
    yaml::write_yaml(.settings_for_yaml(used), file.path(folder, "settings_used.yml"))
  }
  if (!is.null(status_folder)) catchment_status(status_folder)
  invisible(report_file)
}

# The catchment's folder when `folder` is the module's own folder in one (1_rain beside
# site.yml), else NULL: where index.md is written again.
.module_catchment <- function(folder, module) {
  if (identical(basename(folder), module)) dirname(folder)
}
