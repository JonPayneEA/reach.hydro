# ============================================================ #
# Tool:         run_catchment
# Description:  One call that walks a catchment's modules in order: it reads
#               catchment_status(), runs the first module that has not run or is out of date,
#               and stops where a person has to decide, saying what it found and what to do
# Flode Module: reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-12-08
# Tier:         1
# Inputs:       A catchment's folder (new_catchment()) with its settings files and data
# Outputs:      The modules' own folders, index.md, and a pdm_catchment_run
# Dependencies: yaml
# ============================================================ #

# The order the modules run in. The rain comparison reads the rating's hand-off, so the rating
# goes first; the folder numbers are the order they are read in, not the order they are run.
.run_order <- c("2_rating", "1_rain", "3_checks", "4_calibration", "5_diagnostics",
                "6_uncertainty", "7_postprocessing")

# The gates: the module each follows, and the name `proceed` uses for it.
.gate_names <- c(rain = "1_rain", rating = "2_rating", checks = "3_checks")

#' Run a catchment's modules in order
#'
#' Reads [catchment_status()], runs the first module that has not run or is out of date, and
#' repeats until every module is done or a person has to decide. It runs the same functions
#' as running each module by hand ([review_rating()], [compare_rain()], [check_record()],
#' [calibrate_site()], [diagnose_site()], [input_uncertainty()] and [postprocess_site()]),
#' so nothing it does is different, only joined up. A module is out of date when an earlier
#' one it read has been run again, so changing a setting and calling `run_catchment()` again
#' reruns what the change reaches and nothing else.
#'
#' It stops after three modules, so that what they found is read before anything is built on
#' it. Each stop prints what the module found and what to do next. Call `run_catchment()`
#' again to carry on: the module that stopped is now `ok`, so the next one runs.
#' * `rain`: after the rain comparison, the series it recommends and its warnings.
#' * `rating`: after the rating review, only when it says the rating needs work.
#' * `checks`: after the record checks, replacing `stop_after_checks` in `site.yml`.
#'
#' It also stops, whatever `proceed` says, when there is nothing to carry on with: a rain
#' comparison that ended early to ask for a gauge search or radar layouts, and a calibration
#' in `calibration_mode: manual` that has no candidate yet (calibrate by hand in
#' [calibration_app()], propose one, then run again).
#'
#' A module whose settings file is missing is skipped, with a note: `rain.yml` for
#' `1_rain` and `rating.yml` for `2_rating`. `7_postprocessing` runs only when
#' reach.postproc is installed and `postprocess` is `TRUE`.
#'
#' @param folder A catchment's folder, from [new_catchment()], holding `site.yml`.
#' @param proceed `FALSE` (the default) stops at every gate. `TRUE` runs through them all. Or
#'   the names of the gates to run through: any of `"rain"`, `"rating"` and `"checks"`.
#' @param postprocess Run `7_postprocessing` when reach.postproc is installed.
#' @return A `pdm_catchment_run`, invisibly: `status` (the [catchment_status()] table at the
#'   end), `ran` (the modules run in this call, in order), `skipped` (modules left out, with
#'   why) and `stopped` (`NULL`, or the module it stopped after and `why`).
#' @seealso [new_catchment()], [catchment_status()]
#' @export
#' @examples
#' \donttest{
#' folder <- file.path(tempdir(), "run_catchment_example")
#' new_catchment(folder, practice = TRUE)
#' run_catchment(folder)          # runs until the first gate and says what to read
#' }
run_catchment <- function(folder, proceed = FALSE, postprocess = TRUE) {
  .check(is.character(folder) && length(folder) == 1 && dir.exists(folder),
         "folder must be a catchment's folder that exists")
  .check(isTRUE(postprocess) || isFALSE(postprocess), "postprocess must be TRUE or FALSE")
  .check(isTRUE(proceed) || isFALSE(proceed) ||
           (is.character(proceed) && all(proceed %in% names(.gate_names))),
         "proceed must be TRUE, FALSE or gate names: rain, rating, checks")
  through <- if (isTRUE(proceed)) names(.gate_names) else if (isFALSE(proceed)) character(0) else proceed
  folder <- normalizePath(folder)
  .check(file.exists(file.path(folder, "site.yml")), paste("There is no site.yml in", folder))

  ran <- character(0)
  skipped <- character(0)
  stopped <- NULL
  repeat {
    status <- catchment_status(folder, write = FALSE)
    pending <- .run_pending(folder, status, postprocess, skipped)
    skipped <- pending$skipped
    if (is.null(pending$module) || pending$module %in% ran) break
    module <- pending$module
    message("== ", module, " ==")
    result <- .run_module(folder, module)
    ran <- c(ran, module)
    stopped <- .run_gate(folder, module, result, through)
    if (!is.null(stopped)) break
  }
  status <- catchment_status(folder)
  if (is.null(stopped) && length(skipped)) {
    for (m in names(skipped)) message("Skipped ", m, ": ", skipped[[m]])
  }
  if (is.null(stopped)) {
    message(if (length(ran)) "Every module is done." else "Nothing to run: every module is ok.")
  }
  structure(list(status = status, ran = ran, skipped = skipped, stopped = stopped),
            class = "pdm_catchment_run")
}

# The first module, in run order, that is not ok and can be run; and the modules left out so
# far, named, with why.
.run_pending <- function(folder, status, postprocess, skipped) {
  state <- stats::setNames(status$status, status$module)
  for (m in .run_order) {
    why <- .run_unavailable(folder, m, postprocess)
    if (!is.null(why)) {
      skipped[[m]] <- why
      next
    }
    done <- identical(unname(state[m]), "ok") &&
      (m != "4_calibration" || .calib_has_candidate(file.path(folder, m, "project")))
    if (!done) return(list(module = m, skipped = skipped))
  }
  list(module = NULL, skipped = skipped)
}

# Why a module cannot be run here, or NULL.
.run_unavailable <- function(folder, module, postprocess) {
  switch(module,
         "1_rain" = if (!file.exists(file.path(folder, "rain.yml"))) "there is no rain.yml",
         "2_rating" = if (!file.exists(file.path(folder, "rating.yml"))) "there is no rating.yml",
         "7_postprocessing" = if (!isTRUE(postprocess)) {
           "postprocess is FALSE"
         } else if (!requireNamespace("reach.postproc", quietly = TRUE)) {
           "reach.postproc is not installed"
         },
         NULL)
}

# Runs one module, with the settings in the folder.
.run_module <- function(folder, module) {
  site <- file.path(folder, "site.yml")
  switch(module,
         "2_rating" = review_rating(folder),
         "1_rain" = compare_rain(file.path(folder, "rain.yml")),
         "3_checks" = check_record(site),
         "4_calibration" = .run_calibration(site),
         "5_diagnostics" = diagnose_site(site),
         "6_uncertainty" = input_uncertainty(site),
         "7_postprocessing" = postprocess_site(site))
}

# The calibration, with stop_after_checks off: the gate after 3_checks has stood in for it by now.
.run_calibration <- function(site) {
  s <- read_site_settings(site)
  s$stop_after_checks <- FALSE
  calibrate_site(s)
}

# After a module has run: NULL to carry on, or a list(module, why) to stop, having said what
# to read and what to do. `through` names the gates the call runs through.
.run_gate <- function(folder, module, result, through) {
  stop_here <- function(...) {
    why <- paste0(...)
    message(why)
    list(module = module, why = why)
  }
  if (module == "1_rain" && !inherits(result, "pdm_rain_comparison")) {
    return(stop_here("The rain comparison ended early (", class(result)[1], "). Follow its ",
                     "message, then run run_catchment() again."))
  }
  if (module == "4_calibration" && is.null(result$model)) {
    return(stop_here("4_calibration has no candidate yet. Calibrate by hand in ",
                     "calibration_app(), propose the best run as the candidate, then run ",
                     "run_catchment() again."))
  }
  gate <- names(.gate_names)[.gate_names == module]
  if (!length(gate) || gate %in% through) return(NULL)
  if (module == "2_rating" && !isTRUE(result$follow_up$action_needed)) return(NULL)
  found <- switch(module,
    "1_rain" = .run_rain_finding(result),
    "2_rating" = sprintf("The rating needs work: %s. %s", result$follow_up$verdict,
                         result$follow_up$why),
    "3_checks" = "The record is checked and nothing is calibrated yet.")
  next_step <- switch(module,
    "1_rain" = "Read 1_rain/report.html. To change the choice, edit rain.yml.",
    "2_rating" = "Read 2_rating/report.html, settle the rating, then run again.",
    "3_checks" = "Read 3_checks/report.html. If the record looks sound, the next call calibrates.")
  stop_here(found, "\n", next_step, " Then run_catchment(\"", folder, "\") again, or add ",
            "proceed = \"", gate, "\" to run through this stop.")
}

# The rain comparison's finding: the series recommended and the warnings it hands on.
.run_rain_finding <- function(result) {
  series <- result$recommended$series
  warns <- result$handoff$warnings
  paste0("The rain comparison recommends ", if (length(series)) series[1] else "no series",
         if (length(warns)) paste0(", with ", length(warns), " warning", if (length(warns) > 1) "s",
                                   ":\n  - ", paste(warns, collapse = "\n  - ")) else
                                     ", with no warnings.")
}

#' @export
print.pdm_catchment_run <- function(x, ...) {
  cat("Ran: ", if (length(x$ran)) paste(x$ran, collapse = ", ") else "nothing", "\n", sep = "")
  if (!is.null(x$stopped)) cat("Stopped after ", x$stopped$module, ".\n", sep = "")
  print(x$status)
  invisible(x)
}
