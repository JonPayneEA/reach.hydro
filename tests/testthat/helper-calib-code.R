# The rating review's core as text, for tests that check what it writes or calls.
rating_code <- function() deparse(.rating_core, width.cutoff = 500L)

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
