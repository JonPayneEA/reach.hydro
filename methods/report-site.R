# The practice site, run through all seven modules once, so the book can show the reports the
# modules really write. Built on first use and reused after that (methods/_reportsite is ignored
# by git). Delete the folder to rebuild it.
report_site <- function(root = "_reportsite") {
  site <- file.path(root, "site")
  if (!file.exists(file.path(site, "7_postprocessing", "handoff.yml"))) {
    unlink(site, recursive = TRUE)
    dir.create(root, showWarnings = FALSE, recursive = TRUE)
    invisible(suppressMessages(reach.hydro::new_catchment(site, practice = TRUE)))
    invisible(utils::capture.output(suppressWarnings(suppressMessages(
      reach.hydro::run_catchment(site, proceed = TRUE)))))
  }
  normalizePath(site)
}
