# The rain comparison's code as text: the script, and each stage of compare_rain() deparsed,
# for tests that check what the comparison writes or calls. The stages are read from the
# package, installed or loaded, so the check does not depend on the source being kept.
rain_code <- function() {
  ns <- asNamespace("reach.hydro")
  # The rating's part, which the comparison held until the rating module took it, is the rating
  # module's core.
  # Each stage is a runner over its steps (.rain_<stage>_<step>), so the steps are read too.
  stages <- c(grep("^\\.rain_stage_(data|checks|decide|report|settings_used)$|^\\.rain_(data|checks|decide|report)_[a-z_]+$",
                   ls(ns, all.names = TRUE), value = TRUE), ".rating_core")
  stages <- stages[vapply(stages, function(s) is.function(get(s, envir = ns)), TRUE)]
  c(readLines(system.file("scripts", "compare_rain.R", package = "reach.hydro")),
    unlist(lapply(stages, function(s) deparse(get(s, envir = ns), width.cutoff = 500L))))
}

# The HOW TO READ notes of the rain comparison's plots.
rain_notes_file <- function() {
  system.file("notes", "rain_comparison_plots.R", package = "reach.hydro")
}

# The calibration modules' code as text: the starter script, and check_record(),
# calibrate_site(), diagnose_site(), input_uncertainty(), postprocess_site() and their helpers
# deparsed, for tests
# that check what the modules write or call.
calib_code <- function() {
  ns <- asNamespace("reach.hydro")
  funs <- c("check_record", "calibrate_site", "diagnose_site", "input_uncertainty",
            "postprocess_site", grep("^\\.(calib|pp)_", ls(ns, all.names = TRUE), value = TRUE))
  c(readLines(system.file("scripts", "calibrate_site.R", package = "reach.hydro")),
    unlist(lapply(funs, function(f) deparse(get(f, envir = ns), width.cutoff = 500L))))
}

# The HOW TO READ notes of the calibration modules' plots.
calib_notes_file <- function() {
  system.file("notes", "calibration_plots.R", package = "reach.hydro")
}
