# ============================================================ #
# Tool:         project_report
# Description:  Calibration log report: integrity, data, path, candidate, sign-off
# Flode Module: reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-11-01
# Modified:     2026-11-01 - Add the calibration report
#               2026-11-10 - Each window's figures show that window (they all showed the
#                            last); hydrographs of the held-back wettest years; the ten
#                            largest events
# Tier:         1
# Inputs:       A calibration project folder
# Outputs:      report/report.html (self-contained), report/report.md, report/figures
# Dependencies: graphics; grDevices; data.table
# ============================================================ #

#' Build the calibration report
#'
#' Writes a report generated entirely from the log: never edit it by hand, rebuild it. The
#' HTML file is self-contained, with its figures embedded, so it can be emailed or attached
#' to a review. A Markdown copy with separate figure files suits projects kept under version
#' control.
#'
#' Sections, in reading order: project and roles; integrity (any failure is flagged at the
#' top); data and scoring windows; model structure; how the structure was chosen, as a flow of
#' the recommendation's steps with every option's validation score and each choice's reason;
#' the structure comparison; the calibration path, as a tree of runs and a table of every run
#' with its changes, scores, verdict and reasoning; run totals, the model runs and elapsed time
#' of each structure step and stage; the candidate,
#' with hydrographs, flow-duration curves and a scatter for each window, a hydrograph for each
#' held-back wettest year once tested, and the ten largest events of the record in any window,
#' tabled and drawn with their rain; parameter
#' sensitivity; sign-off history; and an appendix with the final configuration and the
#' entry checksums.
#'
#' Sensitivity varies each nonzero numeric parameter of the candidate, one at a time, by
#' factors from `1 - sensitivity_range` to `1 + sensitivity_range`, and scores the headline
#' metric on the calibration window. A flat curve means the data do not determine that
#' parameter. It costs `sensitivity_steps` model runs per parameter.
#'
#' @param project Path of a calibration project folder.
#' @param output Folder to write to; created if needed.
#' @param rerun If `TRUE`, the integrity section reruns every logged run.
#' @param sensitivity `TRUE`, `FALSE`, or `NULL` for on when the latest candidate has been
#'   validated, which is when a Steward reviews the project.
#' @param sensitivity_range,sensitivity_steps Range of the multiplicative variation and the
#'   number of points per parameter.
#' @param svg If `TRUE`, also write each figure as an SVG file in `figures/`, for the Markdown
#'   report. Needs the cairo graphics device.
#' @param pdf If `TRUE`, also write `report.pdf`, through headless Chrome. It needs the
#'   pagedown package and Chrome; without them the report says so and carries on. Printing
#'   `report.html` from a browser gives the same result.
#' @return The path of `report.html`, invisibly.
#' @seealso [calibration_log], [verify_project()]
#' @export
build_report <- function(project, output = file.path(project, "report"), rerun = TRUE,
                         sensitivity = NULL, sensitivity_range = 0.5, sensitivity_steps = 9L,
                         svg = FALSE, pdf = FALSE) {
  # The report follows the order of the work: integrity, data, structure, comparison, the
  # calibration path, the candidate with its validation and test, optional sensitivity, the
  # sign-off and an appendix of every entry. Integrity is checked first, with reruns by default.
  path <- .project_path(project)
  .check(.scalar(sensitivity_range, 0, 0.95, strict = TRUE),
         "sensitivity_range must lie between 0 and 0.95")
  .check(.scalar(sensitivity_steps, 3) && sensitivity_steps == floor(sensitivity_steps),
         "sensitivity_steps must be a whole number of at least 3")
  entries <- .read_entries(path)
  info <- .project_info(entries)
  checks <- verify_project(path, rerun = rerun)
  candidate <- .latest(entries, "candidate")
  validation <- .latest(entries, "validation")
  validated <- !is.null(candidate) && !is.null(validation) &&
    identical(validation$candidate, candidate$id)
  if (is.null(sensitivity)) sensitivity <- validated
  dir.create(output, recursive = TRUE, showWarnings = FALSE)
  unlink(file.path(output, "figures"), recursive = TRUE)
  blocks <- c(
    .rpt_header(info, entries),
    .rpt_summary(entries, candidate, validation, validated, checks),
    .rpt_integrity(checks, rerun),
    .rpt_data(path, entries),
    .rpt_structure(entries),
    .rpt_decisions(path, entries, candidate),
    .rpt_comparison(path, entries),
    .rpt_path(entries, candidate),
    .rpt_run_totals(entries),
    .rpt_candidate(path, entries, candidate, validation, validated),
    if (isTRUE(sensitivity) && !is.null(candidate)) {
      .rpt_sensitivity(path, entries, candidate, sensitivity_range, sensitivity_steps)
    },
    .rpt_signoff(entries),
    .rpt_appendix(entries, candidate)
  )
  file <- write_report(blocks, output, paste("Calibration report:", info$id), svg = svg,
                       pdf = pdf)
  logger::log_info("Report written to {file}")
  invisible(file)
}

# ---- Sections ----------------------------------------------------------------------------


# The outcome in one place: status, integrity, the candidate's headline score in each window it
# has been scored on, whether it is signed off, and what the flood-response calibration, if there
# was one, flagged. Everything here is read from the log; the sections below give the evidence.
.rpt_summary <- function(entries, candidate, validation, validated, checks) {
  status <- gsub("_", " ", .project_status(entries))
  failed <- sum(!checks$ok)
  facts <- data.frame(item = "Status", value = status)
  add <- function(item, value) facts <<- rbind(facts, data.frame(item = item, value = value))
  add("Integrity", if (failed) sprintf("%d of %d checks failed", failed, nrow(checks))
      else sprintf("all %d checks passed", nrow(checks)))
  # A reopened project has a sign-off in its log, but it no longer stands.
  decision <- .latest(entries, c("sign_off", "reopen"))
  reopened <- identical(decision$type, "reopen")
  signed <- if (!reopened) decision
  add("Sign-off", if (is.null(decision)) "not signed off" else
    paste0(if (reopened) "none in force; reopened by ", decision$author$name, ", ",
           substr(decision$timestamp, 1, 10)))
  if (is.null(candidate)) {
    add("Candidate", "none proposed yet")
  } else {
    headline <- .latest(entries, "data_registered")$scorecard$headline
    test <- .candidate_test(entries, candidate)
    show <- function(x) if (is.na(x)) "not scored" else format(signif(x, 4L))
    add("Candidate", paste0("entry ", candidate$id, " (parameters of entry ", candidate$entry,
                            "), ", if (validated) "validated" else "not validated"))
    val <- if (validated) show(.num_or_na(validation$validation_scores[[headline]]))
    tst <- if (!is.null(test$test_scores)) show(.num_or_na(test$test_scores[[headline]]))
    add(paste("Headline:", headline),
        paste0("calibration ", show(.num_or_na(candidate$scores[[headline]])),
               if (!is.null(val)) paste0(", validation ", val),
               if (!is.null(tst)) paste0(", test ", tst)))
  }
  flood <- .candidate_flood(entries, candidate)
  flags <- if (!is.null(flood)) .rpt_flood_flags(flood)
  if (!is.null(flood)) {
    add("Flood response", if (is.null(flags)) "scored; no flags raised" else
          paste("scored; flags:", paste(flags$flag, collapse = ", ")))
  }
  verdict <- if (failed) {
    "Integrity checks failed: do not rely on this calibration."
  } else if (reopened) {
    "Integrity holds. The project was reopened after its sign-off and is not signed off again."
  } else if (is.null(signed)) {
    "Integrity holds. The calibration is not signed off."
  } else {
    "Integrity holds and the calibration is signed off."
  }
  list(report_heading("Summary"), report_alert(verdict, !failed), report_table(facts),
       report_note("Each line is read from the log; the sections below give the evidence."))
}

# The flood-response record of the automatic calibration the candidate's parameters came from.
.candidate_flood <- function(entries, candidate) {
  if (is.null(candidate)) {
    return(NULL)
  }
  parent <- .find_entry(entries, candidate$entry)
  if (!is.null(parent) && !is.null(parent$flood_response)) parent else NULL
}

# Title, project details, status, and who did what: the people and roles that appear in the log.
.rpt_header <- function(info, entries) {
  status <- .project_status(entries)
  custodians <- unique(unlist(lapply(entries, function(e) {
    if (e$author$role == "custodian") e$author$name
  })))
  table <- data.frame(
    item = c("Project", "Catchment", "Gauge", "Area", "Purpose", "Status", "Owner",
             "Steward", "Custodians", "Started", "Last entry"),
    value = c(info$id, info$catchment, info$gauge, paste(info$area_km2, "km2"), info$purpose,
              gsub("_", " ", status), info$owner, info$steward,
              paste(custodians, collapse = ", "), entries[[1L]]$timestamp,
              entries[[length(entries)]]$timestamp)
  )
  c(list(report_heading(paste("Calibration report:", info$id), 1L),
         report_text(paste("Generated from the calibration log on", .timestamp(),
                           "by reach.hydro", as.character(utils::packageVersion("reach.hydro")),
                           "- rebuild it rather than editing it."))),
    if (nzchar(info$description %||% "")) list(report_text(info$description)),
    list(report_table(table)))
}

# a unless it is NULL, then b. Used throughout the package for optional fields and defaults.
`%||%` <- function(a, b) if (is.null(a)) b else a

# Green or red: whether every integrity check passed, with the failing rows if not.
.rpt_integrity <- function(checks, rerun) {
  failed <- checks[!checks$ok]
  message <- if (nrow(failed)) {
    sprintf("%d of %d integrity checks FAILED. Do not rely on this calibration until resolved.",
            nrow(failed), nrow(checks))
  } else {
    sprintf("All %d integrity checks passed%s.", nrow(checks),
            if (rerun) ", including reruns of every logged run" else " (runs not repeated)")
  }
  c(list(report_heading("Integrity"), report_alert(message, !nrow(failed))),
    if (nrow(failed)) list(report_table(failed, "Failed checks")),
    list(report_text(paste(
      "Each entry holds the checksum of the one before it, every data file is checked",
      "against the checksum taken when it was registered, and every run records a checksum",
      "of its output. An edit, deletion or insertion, a changed file, or a run that no",
      "longer reproduces is reported here."
    ))))
}

# Each data registration: files and checksums, the data summary, the windows, and a plot of the
# whole record with the windows shaded.
.rpt_data <- function(path, entries) {
  regs <- Filter(function(e) e$type == "data_registered", entries)
  out <- list(report_heading("Data"))
  for (r in regs) {
    s <- r$summary
    card <- r$scorecard
    files <- data.frame(
      series = names(r$data),
      stored = vapply(r$data, function(d) d$stored, character(1)),
      copied = vapply(r$data, function(d) isTRUE(d$copied), logical(1)),
      md5 = vapply(r$data, function(d) d$md5, character(1)), row.names = NULL
    )
    windows <- data.frame(
      window = c("warm-up", "calibration", "validation", "test"),
      rows = c(if (card$warmup_rows) paste0("1-", card$warmup_rows) else "none",
               .window_text(card$calibration, FALSE), .window_text(card$validation, FALSE),
               .window_text(card$test, FALSE)),
      period = c("", .window_text(card$calibration, TRUE), .window_text(card$validation, TRUE),
                 .window_text(card$test, TRUE))
    )
    quality <- data.frame(
      item = c("Rows", "Period", "Time step", "Observed missing", "Longest gap",
               "Mean observed flow", "Highest observed flow"),
      value = c(s$rows, paste(s$start %||% "", "to", s$end %||% ""),
                if (is.null(s$step_hours)) "not given" else paste(s$step_hours, "h"),
                s$observed_missing, paste(s$observed_longest_gap, "steps"),
                sprintf("%.3g m3/s", s$observed_mean_m3s), sprintf("%.3g m3/s", s$observed_max_m3s))
    )
    out <- c(out, list(
      report_heading(paste("Registration", r$id, "by", r$author$name, "on",
                           substr(r$timestamp, 1, 10)), 3L),
      report_table(files, "Files"), report_table(quality, "Quality"),
      report_table(windows, paste0("Scoring windows. Headline metric: ", card$headline,
                                   ". The soil store starts at ", card$soil_fraction,
                                   " of capacity."))
    ))
    if (length(r$preparation)) {
      prep <- do.call(rbind, lapply(r$preparation, as.data.frame))
      out <- c(out, list(report_table(prep, paste(
        "Preparation: what was done to the series before registration, as noted by the",
        "preparation functions."
      ))))
    }
    out <- c(out, .rpt_held(r))
    if (length(card$thresholds)) {
      out <- c(out, list(report_table(.threshold_definitions(card), paste0(
        "Thresholds. Events matched within ", card$events$tolerance_h, " h; exceedances less ",
        "than ", card$events$gap_h, " h apart are one event."
      ))))
    }
    if (nzchar(r$reasoning %||% "")) out <- c(out, list(report_text(r$reasoning)))
  }
  latest <- .latest(entries, "data_registered")
  if (!is.null(latest)) {
    data <- tryCatch(.load_registration(path, latest), error = function(e) NULL)
    if (!is.null(data)) {
      caption <- paste("Observed flow, with the calibration (blue) and validation (orange)",
                       "windows; the test window in green; held-back wettest years in grey")
      draw <- function() .plot_record(data, latest$scorecard)
      out <- c(out, list(report_figure("observed", draw, caption, height = 3.2)))
    }
  }
  out
}

# The latest structure comparison, if one was run: its ranking table and a chart.
.rpt_comparison <- function(path, entries) {
  has <- any(vapply(entries, function(e) !is.null(e$comparison), logical(1)))
  if (!has) return(NULL)
  table <- structure_comparison(path)
  headline <- attr(table, "headline")
  list(
    report_heading("Structure comparison"),
    report_text(paste0(
      "Comparison ", attr(table, "comparison"), ": each structure was calibrated alike and is ",
      "ranked by its ", headline, " on the validation window, which no calibration saw. ",
      "The change from calibration to validation shows whether extra parameters earned ",
      "their place."
    )),
    report_table(as.data.frame(table), "Structures, best first"),
    report_figure("structures", function() .plot_structures(table, headline),
                  paste("Calibration (open) and validation (filled)", headline,
                        "for each structure"),
                  height = 0.45 * nrow(table) + 1.2)
  )
}

# Calibration against validation headline score for each compared structure.
.plot_structures <- function(table, headline) {
  n <- nrow(table)
  reach.viz::flood_par(mar = c(3.8, 11, 2.2, 1))
  values <- c(table$calibration, table$validation)
  reach.viz::flood_plot(NA, xlim = range(values, na.rm = TRUE), ylim = c(0.5, n + 0.5),
                        yaxt = "n", xlab = headline, ylab = "", grid = "x")
  graphics::axis(2, at = n:1, labels = table$structure, las = 1, lwd = 0, cex.axis = 0.85)
  graphics::segments(table$calibration, n:1, table$validation, n:1, col = .colour("pale"), lwd = 2)
  graphics::points(table$calibration, n:1, pch = 1, col = .colour("simulated"), cex = 1.3)
  graphics::points(table$validation, n:1, pch = 16, col = .colour("simulated"), cex = 1.3)
  reach.viz::flood_key(c("Calibration", "Validation"), pch = c(1, 16), pt.cex = 1.3,
                       col = .colour("simulated"))
}

# "rows 121 to 700 (2021-01-06 to 2021-01-30)" for a window.
.window_text <- function(w, times) {
  if (is.null(w)) return("not set")
  one <- function(x) {
    if (times) paste(x$start %||% "", "to", x$end %||% "") else paste0(x$first_row, "-", x$last_row)
  }
  if (length(w$blocks)) paste(vapply(w$blocks, one, ""), collapse = "; ") else one(w)
}

# The components of a configuration, one row each; for a multi-zone configuration, one set of
# rows per zone, with its share of the area.
.structure_table <- function(cfg) {
  one <- function(c) {
    data.frame(
      component = c("Soil store", "Recharge", "Surface routing", "Groundwater routing"),
      choice = c(c$distribution$type %||% "pareto", c$recharge$type %||% "standard",
                 c$surface$type %||% "cascade",
                 paste(c$groundwater$type %||% "cubic", c$groundwater$solver %||% ""))
    )
  }
  if (!.is_multizone_config(cfg)) return(one(cfg))
  shares <- vapply(cfg$zones[-1], function(z) z$share, numeric(1))
  shares <- c(1 - sum(shares), shares)
  do.call(rbind, lapply(seq_along(cfg$zones), function(i) {
    t <- one(cfg$zones[[i]])
    t$component <- paste0(names(cfg$zones)[i], " zone (", format(signif(shares[i], 3)),
                          " of area): ", t$component)
    t
  }))
}

# Every structure selection, with its configuration and reasoning.
.rpt_structure <- function(entries) {
  structures <- Filter(function(e) e$type == "structure_selected", entries)
  out <- list(report_heading("Model structure"))
  for (s in structures) {
    table <- .structure_table(s$configuration)
    out <- c(out, list(
      report_heading(paste("Entry", s$id, "by", s$author$name, "on",
                           substr(s$timestamp, 1, 10)), 3L),
      report_table(table), report_text(s$reasoning)
    ))
  }
  out
}

# The calibration path: every structure, trial and automatic calibration with its parent, its
# changes or bounds, its headline score and its verdict, as a chart and a table, then the start
# results of each automatic calibration and the notes.
.rpt_path <- function(entries, candidate) {
  nodes <- Filter(function(e) e$type %in% .model_entry_types, entries)
  if (!length(nodes)) {
    return(list(report_heading("Calibration path"), report_text("No runs logged yet.")))
  }
  headline <- .latest(entries, "data_registered")$scorecard$headline
  run_row <- function(e) {
    changes <- if (e$type == "auto_calibration") .bounds_text(e) else .changes_text(e$changes)
    data.table::data.table(
      entry = e$id, type = gsub("_", " ", e$type), parent = .text_or_na(e$parent),
      by = e$author$name, date = substr(e$timestamp, 1, 10), changes = .text_or_na(changes),
      headline = .num_or_na(e$scores[[headline]]),
      volume_error = .num_or_na(e$scores$volume_error),
      verdict = .text_or_na(e$verdict), reasoning = .text_or_na(e$reasoning)
    )
  }
  runs <- data.table::rbindlist(lapply(nodes, run_row))
  data.table::setnames(runs, "headline", headline)
  notes <- Filter(function(e) e$type == "note", entries)
  out <- list(
    report_heading("Calibration path"),
    report_figure("path", function() .plot_path(nodes, headline, candidate),
                  paste("Every run by its", headline, "on the calibration window. Lines join each",
                        "run to its parent; colour shows the verdict; the ring marks the",
                        "candidate.")),
    report_table(runs, "Every run, in order")
  )
  for (a in Filter(function(e) e$type == "auto_calibration", nodes)) {
    starts <- as.data.frame(lapply(a$start_results, unlist))
    stage <- if (is.null(a$stage)) "" else paste0(" (stage ", a$stage, ")")
    out <- c(out, list(report_table(starts, paste0("Automatic calibration ", a$id, stage, ": ",
                                                   a$objective_name %||% a$objective, " with ",
                                                   a$starts, " start(s)"))))
    if (!is.null(a$pareto)) out <- c(out, .rpt_pareto(a))
    if (!is.null(a$flood_response)) out <- c(out, .rpt_flood(a))
  }
  if (length(notes)) {
    out <- c(out, list(report_heading("Notes", 3L), report_list(vapply(notes, function(n) {
      paste0(n$id, " (", n$author$name, ", ", substr(n$timestamp, 1, 10), "): ", n$text,
             if (!is.null(n$refers_to)) paste0(" [about entry ", n$refers_to, "]") else "")
    }, character(1)))))
  }
  out
}

# The logged event table joined to how the calibrated model did on each event, if it was logged.
.flood_merged <- function(a) {
  r <- a$flood_response
  tab <- as.data.frame(lapply(r$table, unlist), stringsAsFactors = FALSE)
  if (is.null(r$events)) {
    return(tab)
  }
  res <- as.data.frame(lapply(r$events, unlist), stringsAsFactors = FALSE)
  out <- merge(tab, res, by = "event_id", all.x = TRUE, sort = FALSE)
  out[order(out$event_id), , drop = FALSE]
}

# What looks wrong with a logged flood-response calibration, from its event table; NULL if
# nothing, or if the results of the events were not logged.
.rpt_flood_flags <- function(a) {
  r <- a$flood_response
  if (is.null(r$events)) {
    return(NULL)
  }
  cw <- r$class_weights
  flags <- .flood_flags_table(.flood_merged(a), r$settings$peaks$timing_cap, r$response_h,
                              length(unlist(cw$absent)), isTRUE(cw$influence_warn))
  if (nrow(flags)) flags else NULL
}

# A logged flood-response calibration: how the events were classified and weighted, what the
# loss is made of, the events scored and left out, and the continuous fit's limits for stage C.
.rpt_flood <- function(a) {
  r <- a$flood_response
  b <- r$boundaries
  tab <- as.data.frame(lapply(r$table, unlist), stringsAsFactors = FALSE)
  classes <- c("small", "moderate", "significant", "large")
  cw <- r$class_weights
  by_class <- data.frame(
    class = classes, events = unlist(cw$counts), requested = unlist(cw$requested),
    effective = unlist(cw$effective)
  )
  parts <- data.frame(
    component = names(r$component_weights), weight = unlist(r$component_weights),
    scale = unlist(r$scales)[names(r$component_weights)]
  )
  scored <- tab[tab$quality_status != "excluded", , drop = FALSE]
  shown <- scored[, intersect(c("event_id", "event_class", "event_weight", "observed_peak",
                                "observed_peak_rise", "quality_status", "note"), names(scored)),
                  drop = FALSE]
  left <- tab[tab$quality_status == "excluded", c("event_id", "exclusion_reason"), drop = FALSE]
  out <- list(
    report_heading(paste0("Flood response of ", a$id), 3L),
    report_text(paste0(
      "Events are classed by ", gsub("_", " ", b$method), " (", b$source, "). ",
      if (isTRUE(b$warning_classes)) {
        "The classes are warning thresholds."
      } else {
        "The classes describe flood magnitude; they are not warning performance."
      },
      if (!is.null(b$note) && nzchar(b$note)) paste0(" ", b$note, ".") else "",
      " Loss form ", r$settings$loss_form, "; component profile ", r$settings$profile, "."
    )),
    report_table(by_class, "Events and weight by class, requested and effective"),
    report_figure(paste0("flood-classes-", a$id), function() .draw_flood_classes(tab, cw),
                  paste0("Scored events of ", a$id, " by class, and each class's share of the ",
                         "events and of the weight."), height = 3.6),
    report_note(paste("Small floods are many and large floods are few. The weights raise the large",
                      "ones, so a class holds more of the objective than of the events.")),
    report_table(parts, "Components of the loss: weight and fixed scale"),
    report_note(paste("Each component is divided by its fixed scale before it is weighted, so the",
                      "components are on one footing and a loss cannot shrink by moving its",
                      "scale."))
  )
  out <- c(out, .rpt_flood_results(a))
  if (nrow(shown) && is.null(r$events)) {
    out <- c(out, list(report_table(shown, "Events scored, with their weights")))
  }
  if (nrow(left)) out <- c(out, list(report_table(left, "Events left out, and why")))
  if (isTRUE(cw$influence_warn)) {
    out <- c(out, list(report_alert(sprintf(paste("One event carries %.0f%% of the objective,",
                                                  "above the %.0f%% warning level."),
                                            100 * cw$max_weight, 100 * r$settings$influence_warn),
                                    FALSE)))
  }
  c(out, .rpt_constraint(a$constraint))
}

# Stage C's limits and where the fit stands against them.
# How the calibrated model did on the events: the flags, the heaviest events first, and where the
# objective comes from. Skipped, with a line saying so, for a log made before results were kept.
.rpt_flood_results <- function(a) {
  r <- a$flood_response
  if (is.null(r$events)) {
    return(list(report_note(paste("This log predates the per-event results, so how the model did",
                                  "on each event is not shown; rerun the calibration to get it."))))
  }
  merged <- .flood_merged(a)
  scored <- merged[merged$quality_status != "excluded", , drop = FALSE]
  scored <- scored[order(-scored$contribution), , drop = FALSE]
  shown <- scored[, intersect(c("event_id", "event_class", "event_weight", "observed_peak",
                                "simulated_peak", "response_ratio", "timing_error_h",
                                "contribution", "note"), names(scored)), drop = FALSE]
  flags <- .rpt_flood_flags(a)
  out <- list(
    if (is.null(flags)) report_alert("No flood-response flags raised.", TRUE)
    else report_table(flags, "Flood-response flags: prompts to look, not verdicts"),
    report_table(shown, "Events scored, heaviest contribution first", max_rows = 20L,
                 csv = paste0("flood-events-", a$id), digits = 3L),
    report_note(paste("Contribution is the event's share of the composite loss; the shares add up",
                      "to the calibration's score. A response ratio of 1 is a perfect rise, and",
                      "timing is simulated peak minus observed peak, in hours."))
  )
  if (any(scored$contribution > 0, na.rm = TRUE)) {
    x <- list(events = merged, catalogue = r)
    out <- c(out, list(
      report_figure(paste0("flood-contributions-", a$id),
                    function() .draw_flood_contributions(x, 30L),
                    paste0("The events that add most to the flood-response loss of ", a$id,
                           ", stacked by component."), height = 4.2),
      report_note(paste("A tall bar is an event the objective leans on. If a few bars dominate,",
                        "the fit is being decided by those events."))
    ))
  }
  out
}

.rpt_constraint <- function(k) {
  if (is.null(k)) {
    return(NULL)
  }
  list(report_text(sprintf(paste(
    "Constrained refinement. Limits against the fit before the flood stages: a rise in 1 - NSE",
    "of at most %.3g and an absolute volume bias of at most %.1f%%. The fit has a rise of %.3g",
    "(reference loss %.3g) and a volume bias of %.2f%% (reference %.2f%%): %s."),
    k$nse_rise, 100 * k$bias, k$loss_rise, k$reference_loss, 100 * k$volume_bias,
    100 * k$reference_bias,
    if (isTRUE(k$feasible)) "inside both limits" else
      sprintf("outside a limit, violation %.3g", k$violation))))
}

# A logged Pareto front: its pairs plot and its table, the chosen set marked.
.rpt_pareto <- function(a) {
  x <- .pareto_from_entry(a)
  front <- as.data.frame(x$pareto)
  front <- cbind(chosen = ifelse(seq_len(nrow(front)) %in% a$pareto$chosen_row, "yes", ""),
                 front)
  choice <- .pareto_choice_text(a$pareto$choice)
  out <- list(report_figure(paste0("pareto_", a$id),
                            function() .draw_base(.spec_pareto_pairs(x, x$objectives)),
                            paste0("Pareto front of automatic calibration ", a$id,
                                   ". The logged run is ", choice, ", drawn as the compromise.")))
  if (!is.null(x$validation)) {
    out <- c(out, list(report_figure(
      paste0("pareto_check_", a$id),
      function() .draw_base(.spec_pareto_validation(x, x$objectives)),
      paste0("The front of ", a$id, " on its check period, rows ", x$validation_rows[1], " to ",
             x$validation_rows[2], ", which the search never saw.")
    )))
  }
  c(out, list(report_table(front, paste0("The ", nrow(front), " sets on the front of ", a$id))))
}

# "the compromise", "the best set on abs_bias" or "the best under weights nse_loss 1, ...".
.pareto_choice_text <- function(choice) {
  choice <- if (is.list(choice) && length(choice) == 1L && is.null(names(choice))) {
    choice[[1L]]
  } else {
    choice
  }
  if (identical(choice, "compromise")) return("the compromise")
  if (identical(choice, "knee")) return("the knee")
  if (is.character(choice)) return(paste("the best set on", choice))
  paste("the best under weights", toString(paste(names(choice), unlist(choice))))
}

# A front rebuilt from a log entry, enough to draw: the front stands in for the archive.
.pareto_from_entry <- function(a) {
  front <- data.table::as.data.table(lapply(a$pareto$front, unlist))
  row <- a$pareto$chosen_row
  row <- if (is.null(row) || is.na(row)) 1L else row
  objectives <- unlist(a$pareto$objectives)
  check <- paste0("check_loss_", objectives)
  x <- list(archive = front, pareto = front, objectives = objectives,
            parameters = unlist(a$pareto$parameters), compromise = list(scores = front[row]))
  if (all(check %in% names(front))) {
    x$validation <- cbind(data.table::data.table(row = seq_len(nrow(front))),
                          front[, check, with = FALSE])
    x$validation_rows <- unlist(a$pareto$check_rows)
  }
  structure(x, class = c("pdm_pareto", "list"))
}

# "fc in [0.6, 1.6]; surface.k1 in [0.5, 72]" for an automatic calibration entry.
.bounds_text <- function(e) {
  paste(vapply(names(e$bounds$lower), function(n) {
    sprintf("%s in [%s, %s]", n, format(e$bounds$lower[[n]]), format(e$bounds$upper[[n]]))
  }, character(1)), collapse = "; ")
}

# The candidate: its scores on every window side by side, hydrographs and flow-duration curves
# for each window scored, and the threshold section if thresholds are registered.
.rpt_candidate <- function(path, entries, candidate, validation, validated) {
  out <- list(report_heading("Candidate"))
  if (is.null(candidate)) return(c(out, list(report_text("No candidate proposed yet."))))
  out <- c(out, list(report_text(paste0(
    "Entry ", candidate$id, " proposes the parameters of entry ", candidate$entry, " (",
    candidate$author$name, ", ", substr(candidate$timestamp, 1, 10), "): ", candidate$reasoning
  ))))
  series <- data.table::fread(file.path(path, candidate$series$file))
  registration <- .find_entry(entries, candidate$registration)
  unseen <- .unseen_rows(entries, registration)
  data.table::set(series, j = "simulated_m3s", value = .blank_rows(series$simulated_m3s, unseen))
  card <- registration$scorecard
  core <- !grepl(":", names(candidate$scores), fixed = TRUE)
  scores <- data.frame(score = names(candidate$scores)[core],
                       calibration = vapply(candidate$scores[core], .num_or_na, numeric(1)))
  if (validated) {
    scores$validation <- vapply(validation$validation_scores[core], .num_or_na, numeric(1))
    out <- c(out, list(report_text(paste0("Validated in entry ", validation$id, " (",
                                          validation$author$name, "): ", validation$reasoning))))
  } else {
    out <- c(out, list(report_alert("The candidate has not been validated.", FALSE)))
  }
  test <- .candidate_test(entries, candidate)
  if (!is.null(test)) {
    scores <- .test_columns(scores, test)
    out <- c(out, list(report_text(paste0(
      "Tested once, after every choice was made, in entry ", test$id, " (", test$author$name,
      "): ", test$reasoning
    ))))
  } else if (.has_test(card)) {
    out <- c(out, list(report_text(paste(
      "A test window or held-back years are registered but have not been scored. They are",
      "scored once, by test_candidate(), after the structure and parameters are final. Until",
      "then the report leaves out the model's flow there."
    ))))
  }
  scores <- .score_changes(scores)
  out <- c(out, list(report_table(scores, "Scorecard"),
                     report_note(paste("A change is the later window minus the calibration window.",
                                       "Read it against the direction of the score: where higher",
                                       "is better, a negative change is a loss of skill on data",
                                       "the calibration did not fit."))))
  if (!is.null(test$wettest)) out <- c(out, .rpt_wettest(test$wettest, card))
  if (length(card$thresholds)) {
    out <- c(out, .rpt_thresholds(card, candidate$scores,
                                  if (validated) validation$validation_scores,
                                  if (!is.null(test)) test$test_scores))
  }
  c(out, .rpt_candidate_figures(path, entries, series, card, validated, test, registration,
                                candidate))
}

# The candidate's figures: each window, each held-back wettest year once tested, and the largest
# events. Each window's figures are built in a function of their own: figures are drawn after
# the report is assembled, and closures made in a loop would all see the loop's last window.
.rpt_candidate_figures <- function(path, entries, series, card, validated, test, registration,
                                   candidate) {
  windows <- c("calibration", if (validated) "validation")
  out <- unlist(lapply(windows, function(w) .rpt_window(series, card, w)), recursive = FALSE)
  if (!is.null(test$wettest) && !is.null(test$series)) {
    out <- c(out, .rpt_wettest_figures(path, test, card))
  }
  c(out, .rpt_flood_events(path, entries, candidate, series, card),
    .rpt_top_events(path, registration, candidate, series))
}

# The flood events on the candidate's hydrograph, when the candidate came from a flood-response
# calibration. The catalogue's indices count from the first row the calibration read: row 1 of the
# stored series, or the first row of the calibration window. The figure is drawn with whichever
# offset puts the logged peaks where the stored series says they are, and not at all if neither
# does.
.rpt_flood_events <- function(path, entries, candidate, series, card) {
  a <- .candidate_flood(entries, candidate)
  if (is.null(a) || is.null(a$flood_response$events)) {
    return(NULL)
  }
  events <- .flood_merged(a)
  ok <- events[events$quality_status == "ok", , drop = FALSE]
  n <- nrow(series)
  heading <- list(report_heading("Flood events on the calibration window", 3L))
  for (first in unique(c(1L, card$calibration$first_row))) {
    obs <- series$observed_m3s[first:n]
    fits <- nrow(ok) > 0L && max(ok$volume_window_end_index, na.rm = TRUE) <= length(obs) &&
      isTRUE(all.equal(obs[ok$observed_peak_index], ok$observed_peak, tolerance = 1e-6))
    if (fits) {
      x <- list(events = events, observed = obs, simulated = series$simulated_m3s[first:n])
      return(c(heading, list(
        report_figure("flood-events", function() .draw_flood_events(x, NULL),
                      paste("Observed and simulated flow around four of the events the",
                            "flood-response objective scored: the largest flood, the one adding",
                            "most to the loss, one the model missed if any, and the median flood."),
                      height = 7),
        report_note(paste("Dots mark the observed and simulated peaks. The darker band is the",
                          "shape window, the lighter band the window in which the simulated peak",
                          "is looked for."))
      )))
    }
  }
  c(heading, list(report_note(paste(
    "The events are not drawn: the logged catalogue does not line up with the stored series,",
    "which happens when the calibration read a different slice of the record."))))
}

# A window's hydrograph, flow-duration curves and scatter.
.rpt_window <- function(series, card, w) {
  rows <- .window_rows(card[[w]])
  obs <- series$observed_m3s[rows]
  sim <- series$simulated_m3s[rows]
  time <- if ("time" %in% names(series)) .parse_time(series$time[rows]) else rows
  list(
    report_heading(paste(tools::toTitleCase(w), "window"), 3L),
    report_figure(paste0("hydrograph-", w), function() .plot_hydrograph(time, obs, sim),
                  paste("Observed and simulated flow over the", w, "window, linear and log scale"),
                  height = 6),
    report_figure(paste0("fdc-", w), function() .plot_fdc_scatter(obs, sim),
                  paste("Flow-duration curves and simulated against observed flow,", w, "window"),
                  height = 3.8),
    report_note(paste("Points on the diagonal of the scatter, and curves that lie on each other,",
                      "mean the model matches the record. A curve that sits low at the left shows",
                      "peaks that are too small."))
  )
}

# One hydrograph per held-back wettest year, from the run the test saved: the floods the model
# was never fitted to, beside the peaks table above.
.rpt_wettest_figures <- function(path, test, card) {
  series <- data.table::fread(file.path(path, test$series$file))
  figure <- function(y) {
    rows <- seq.int(y$first_row, y$last_row)
    obs <- series$observed_m3s[rows]
    sim <- series$simulated_m3s[rows]
    time <- if ("time" %in% names(series)) .parse_time(series$time[rows]) else rows
    report_figure(paste0("hydrograph-wettest-", gsub("/", "-", y$water_year, fixed = TRUE)),
                  function() .plot_hydrograph(time, obs, sim),
                  paste("Observed and simulated flow in held-back water year", y$water_year,
                        "(scored once, by the test), linear and log scale"), height = 6)
  }
  c(list(report_heading("Held-back wettest years", 3L)), lapply(.held_years(card), figure))
}

# The ten largest usable events of the record, whichever window they fall in, each with its rain,
# the observed flow and the candidate's: the floods that matter most, side by side.
.rpt_top_events <- function(path, registration, candidate, series, n = 10L) {
  checks <- tryCatch(calibration_checks(path, candidate$id, top = n),
                     error = function(e) NULL)
  if (is.null(checks)) return(list())
  ev <- as.data.frame(checks$events)
  use <- if ("use" %in% names(ev)) ev$use else rep(TRUE, nrow(ev))
  ev <- ev[use & is.finite(ev$peak_error), ]
  if (!nrow(ev)) return(list())
  ev <- ev[order(-ev$observed_peak), ][seq_len(min(n, nrow(ev))), ]
  rain <- .load_registration(path, registration)$forcing$rain
  dt <- candidate$configuration$dt %||% 1
  spec <- .top_events_spec(ev, series, rain, dt)
  table <- data.frame(window = ev$period, peak_m3s = signif(ev$observed_peak, 3),
                      simulated_m3s = signif(ev$simulated_peak, 3),
                      peak_error = sprintf("%+.0f%%", 100 * ev$peak_error),
                      timing_h = sprintf("%+.1f", ev$timing_error_h),
                      event_nse = round(ev$nse, 2))
  if ("time" %in% names(series)) {
    table <- cbind(peak = format(.parse_time(series$time[ev$peak_row]), "%d %b %Y %H:%M"),
                   table)
  }
  list(
    report_heading("Largest events", 3L),
    report_table(table, paste(
      "The", nrow(ev), "largest events of the record by observed peak, in any window. A",
      "negative peak error is a peak too low; a negative timing error, a peak too early.",
      if (isTRUE(checks$hidden > 0)) {
        paste("Floods in the test window and the held-back years are left out until the test",
              "has scored them.")
      }
    )),
    report_figure("top-events", function() .draw_base(spec),
                  paste("The", nrow(ev), "largest events: observed flow (dots), the candidate",
                        "(line) and rain (bars)"), height = 2.3 * ceiling(nrow(ev) / 2) + 0.8)
  )
}

# The panels of the largest events, in the style of the event plots.
.top_events_spec <- function(ev, series, rain, dt) {
  has_time <- "time" %in% names(series)
  lead <- round(12 / dt)
  parts <- lapply(seq_len(nrow(ev)), function(e) {
    rows <- seq.int(max(1L, min(ev$rain_start[e], ev$flow_start[e]) - lead), ev$flow_end[e])
    x <- if (has_time) .parse_time(series$time[rows]) else rows
    obs <- series$observed_m3s[rows]
    sim <- series$simulated_m3s[rows]
    layers <- rbind(
      .layer(x, obs, "Observed", .colour("observed"), geom = "point", lwd = 1.1,
             panel = e),
      .layer(x, sim, "Candidate", .colour("simulated"), panel = e)
    )
    step <- if (has_time) dt * 3600 else 1
    when <- if (has_time) format(x[rows == ev$peak_row[e]][1], "%d %b %Y") else
      paste("row", ev$peak_row[e])
    list(series = layers,
         title = sprintf("%s (%s)  peak %+.0f%%, %+.1f h", when, ev$period[e],
                         100 * ev$peak_error[e], ev$timing_error_h[e]),
         rain = .rain_layer(x - step, x, rain[rows], max(c(obs, sim), na.rm = TRUE),
                            panel = e))
  })
  list(
    series = do.call(rbind, lapply(parts, `[[`, "series")),
    rain = do.call(rbind, lapply(parts, `[[`, "rain")), rain_axis = FALSE,
    panels = data.frame(panel = seq_along(parts), title = vapply(parts, `[[`, "", "title")),
    ncol = 2L, xlab = "", ylab = "Flow (m3/s)", log = "", title = "Largest events"
  )
}

# Adds the test window's and the held-back years' scores to the scorecard table, where scored.
# The drop from the calibration window to each later one, beside the scores themselves.
.score_changes <- function(scores) {
  for (w in intersect(c("validation", "test"), names(scores))) {
    scores[[paste0(w, "_change")]] <- scores[[w]] - scores$calibration
  }
  scores
}

.test_columns <- function(scores, test) {
  if (!is.null(test$test_scores)) {
    scores$test <- vapply(test$test_scores[scores$score], .num_or_na, numeric(1))
  }
  if (!is.null(test$wettest)) {
    scores$wettest_years <- vapply(test$wettest$scores[scores$score], .num_or_na, numeric(1))
  }
  scores
}

# A registration's held-back years and, when the highest gauged flow is given, how much of each
# window lies above it.
.rpt_held <- function(r) {
  card <- r$scorecard
  out <- list()
  years <- .held_years(card)
  if (length(years)) {
    table <- data.frame(
      water_year = vapply(years, function(y) y$water_year, ""),
      period = vapply(years, function(y) paste(y$start, "to", y$end), ""),
      peak_m3s = vapply(years, function(y) y$peak_m3s, 0)
    )
    out <- c(out, list(report_table(table, paste(
      "Held-back wettest years. No calibration, trial or validation scores them; the test",
      "scores them once, as a check on floods larger than those the model was fitted to."
    ))))
  }
  check <- r$rating_check
  if (!is.null(check)) {
    windows <- check$windows
    table <- data.frame(
      window = names(windows),
      steps_above = vapply(windows, function(w) w$steps_above, 0),
      share_above = sprintf("%.2f%%", 100 * vapply(windows, function(w) w$share_above, 0)),
      highest_m3s = vapply(windows, function(w) w$highest_m3s, 0), row.names = NULL
    )
    out <- c(out, list(report_table(table, sprintf(paste(
      "Observed flow above the highest gauged flow, %.4g m3/s. Above it the rating is",
      "extrapolated, so those flows are uncertain in size, though not in order."
    ), check$highest_gauged_m3s))))
  }
  out
}

# The test's held-back years: observed peak, the candidate's peak, and the range across the
# equally good parameter sets.
.rpt_wettest <- function(w, card) {
  years <- w$years
  table <- data.frame(
    water_year = vapply(years, function(y) y$water_year, ""),
    observed_peak = vapply(years, function(y) y$observed_peak_m3s, 0),
    candidate_peak = vapply(years, function(y) y$simulated_peak_m3s, 0),
    equally_good_low = vapply(years, function(y) y$spread_low_m3s, 0),
    equally_good_high = vapply(years, function(y) y$spread_high_m3s, 0)
  )
  if (!is.null(card$highest_gauged_m3s)) {
    table$observed_above_gauged <- vapply(years, function(y) isTRUE(y$above_gauged), TRUE)
  }
  spread <- if (w$sets > 0) {
    sprintf(paste("The range covers the candidate and %d parameter sets that scored within",
                  "%.3g of the best calibration %s."), w$sets, w$tolerance, card$headline)
  } else {
    paste("No equally good sets were recorded with the candidate's calibration (a manual",
          "trial or a structure comparison keeps none), so the range is the candidate alone.")
  }
  list(report_table(table, paste(
    "Peaks in the held-back wettest years, m3/s.", spread,
    "A wide range means the calibration cannot pin down floods of this size."
  )))
}

# The registered thresholds and event settings, as a table.
.threshold_definitions <- function(card) {
  data.frame(
    threshold = vapply(card$thresholds, function(t) t$name, character(1)),
    given = vapply(card$thresholds, function(t) {
      if (identical(t$source, "flow marker")) return("from the record")
      paste(format(t$value), if (t$unit == "level") "m" else "m3/s")
    }, character(1)),
    flow_m3s = vapply(card$thresholds, function(t) t$flow_m3s, numeric(1))
  )
}

# One row per threshold and window, from flattened "metric:name" scores.
.threshold_table <- function(card, scores, window) {
  metrics <- c("observed_events", "hits", "misses", "false_alarms", "pod", "far", "csi",
               "bias", "crossing_error_h", "peak_error", "duration_error_h", "csi_step", "ets_step")
  rows <- lapply(card$thresholds, function(t) {
    values <- lapply(metrics, function(m) .num_or_na(scores[[paste0(m, ":", t$name)]]))
    data.frame(threshold = t$name, window = window, stats::setNames(values, metrics),
               check.names = FALSE)
  })
  do.call(rbind, rows)
}

# Threshold scores for the candidate on each window, with the performance diagram.
.rpt_thresholds <- function(card, calibration, validation, test = NULL) {
  table <- rbind(.threshold_table(card, calibration, "calibration"),
                 if (!is.null(validation)) .threshold_table(card, validation, "validation"),
                 if (!is.null(test)) .threshold_table(card, test, "test"))
  table <- table[order(match(table$threshold, table$threshold)), ]
  list(
    report_heading("Threshold crossings", 3L),
    report_text(paste(
      "Event scores count each episode above a threshold once, and match a simulated",
      "crossing to an observed one within the tolerance. Crossing and peak timing errors are",
      "simulated minus observed, so positive means late. Step scores (csi_step, ets_step)",
      "count every time step and penalise small timing errors twice."
    )),
    report_table(table, "Threshold scores"),
    report_figure("performance", function() .plot_performance(table),
                  paste("Performance diagram: probability of detection against success ratio",
                        "(1 - false alarm ratio). Curves are critical success index; dashed lines",
                        "are frequency bias. Best is top right."),
                  width = 5.5, height = 5.5)
  )
}

# One-at-a-time sensitivity: each tunable parameter scaled from 1 - range to 1 + range times its
# value, the others held, and the headline scored on the calibration window. Costs one model run
# per parameter per step, so it is on by default only once a candidate is validated.
.rpt_sensitivity <- function(path, entries, candidate, range, steps) {
  registration <- .find_entry(entries, candidate$registration)
  data <- .load_registration(path, registration)
  info <- .project_info(entries)
  headline <- registration$scorecard$headline
  params <- .numeric_paths(candidate$configuration)
  factors <- seq(1 - range, 1 + range, length.out = steps)
  curves <- lapply(params, function(p) {
    base <- .path_get(candidate$configuration, p)
    vapply(factors, function(f) {
      cfg <- .path_set(candidate$configuration, p, base * f)
      tryCatch(.run_registered(path, info, registration, cfg, data = data)$scores[[headline]],
               error = function(e) NA_real_)
    }, numeric(1))
  })
  names(curves) <- params
  lower <- identical(.headline_direction(headline), "lower")
  list(
    report_heading("Parameter sensitivity"),
    report_text(paste(
      "Each parameter of the candidate is varied alone, from", 1 - range, "to", 1 + range,
      "times its value, and the", headline, "is scored on the calibration window. A sharp",
      if (lower) "trough" else "peak", "at 1 means the data determine the parameter well; a",
      "flat line means they do not, and its value rests on judgement or prior knowledge. All",
      "panels share one scale; triangles mark worse values, off the scale, and gaps are",
      "invalid parameter values."
    )),
    report_figure("sensitivity", function() .plot_sensitivity(curves, factors, headline),
                  paste("Sensitivity of the", headline, "to each parameter"),
                  height = 2.2 * ceiling(length(curves) / 4))
  )
}

# Nonzero numeric parameters, excluding area, time step and solver tolerances.
.tunable <- function(key, v) {
  is.numeric(v) && length(v) == 1L && v != 0 && !key %in% c("area_km2", "dt") &&
    !grepl("(rtol|atol)$", key)
}

# Every tunable numeric parameter of a configuration, as dotted paths.
.numeric_paths <- function(config, prefix = NULL) {
  out <- character(0)
  for (n in names(config)) {
    key <- paste(c(prefix, n), collapse = ".")
    v <- config[[n]]
    if (is.list(v)) {
      out <- c(out, .numeric_paths(v, key))
    } else if (.tunable(key, v)) {
      out <- c(out, key)
    }
  }
  out
}

# Every sign-off and reopen, with the checklist, statement or reason.
.rpt_signoff <- function(entries) {
  decisions <- Filter(function(e) e$type %in% c("sign_off", "reopen"), entries)
  out <- list(report_heading("Sign-off"))
  if (!length(decisions)) return(c(out, list(report_text("Not yet signed off."))))
  decision_row <- function(e) {
    data.table::data.table(
      entry = e$id, action = gsub("_", " ", e$type), by = e$author$name,
      capacity = gsub("_", " ", e$author$role), login = .text_or_na(e$author$login),
      date = e$timestamp, candidate = .text_or_na(e$candidate),
      statement = .text_or_na(if (e$type == "sign_off") e$statement else e$reason)
    )
  }
  table <- data.table::rbindlist(lapply(decisions, decision_row))
  c(out, list(report_table(table)))
}

# What the report was built with, and the checksum chain's two ends, so a later reader can tell
# whether the log is the one this report was made from.
.rpt_provenance <- function(entries) {
  sha <- tryCatch(utils::packageDescription("reach.hydro")$RemoteSha, error = function(e) NULL)
  table <- data.frame(
    item = c("reach.hydro", "Package commit", "R", "Platform", "Entries", "First checksum",
             "Last checksum"),
    value = c(as.character(utils::packageVersion("reach.hydro")), sha %||% "not recorded",
              R.version.string, R.version$platform, as.character(length(entries)),
              entries[[1L]]$.md5, entries[[length(entries)]]$.md5)
  )
  list(report_heading("Provenance", 3L), report_table(table),
       report_note("The first and last checksums identify the log this report was built from."))
}

# The signed-off (or candidate) configuration as YAML, and a table of every entry.
.rpt_appendix <- function(entries, candidate) {
  final <- if (.project_status(entries) == "signed_off") .latest(entries, "sign_off")
  config <- if (!is.null(final)) final$configuration else candidate$configuration
  entry_row <- function(e) {
    data.table::data.table(
      entry = e$id, type = e$type, by = e$author$name, role = e$author$role,
      login = .text_or_na(e$author$login), time = e$timestamp,
      reach.hydro = e$software$reach.hydro, R = e$software$r, engine = e$software$engine, md5 = e$.md5
    )
  }
  table <- data.table::rbindlist(lapply(entries, entry_row))
  c(list(report_heading("Appendix")),
    .rpt_provenance(entries),
    if (!is.null(config)) list(
      report_heading(paste(if (!is.null(final)) "Signed-off" else "Candidate",
                           "configuration"), 3L),
      report_code(yaml::as.yaml(.yaml_ready(config)), "yaml")
    ),
    list(report_heading("Entries", 3L), report_table(table)))
}

# ---- Plots -------------------------------------------------------------------------------

# Keeps peaks visible when a long record is drawn: block maxima of about 4000 points.
# Plotting every 15-minute value of a decade would be slow and would hide nothing a block
# maximum does not show; a block mean would flatten the floods a reviewer is looking for.
.thin <- function(x, y) {
  n <- length(y)
  if (n <= 8000L) return(list(x = x, y = y))
  k <- ceiling(n / 4000)
  block <- (seq_len(n) - 1L) %/% k
  keep <- vapply(split(seq_len(n), block), function(i) {
    i[which.max(replace(y[i], !is.finite(y[i]), -Inf))]
  }, integer(1))
  list(x = x[keep], y = y[keep])
}

# The whole observed record, thinned for plotting, with calibration, validation and test windows
# shaded in different colours.
.plot_record <- function(data, card) {
  reach.viz::flood_par(mar = c(2.8, 4.4, 2.2, 1))
  t <- if ("time" %in% names(data$forcing)) data$forcing$time else seq_along(data$observed)
  th <- .thin(t, data$observed)
  reach.viz::flood_plot(th$x, th$y, type = "n", xlab = "", ylab = "Observed flow (m3/s)")
  shade <- function(w, col) {
    if (is.null(w)) return()
    for (b in if (length(w$blocks)) w$blocks else list(w)) {
      graphics::rect(t[b$first_row], graphics::par("usr")[3], t[b$last_row],
                     graphics::par("usr")[4], col = col, border = NA)
    }
  }
  shade(card$calibration, .tint("simulated", 0.15))
  shade(card$validation, .tint("validation", 0.2))
  shade(card$test, .tint("test", 0.2))
  held <- .held_years(card)
  for (y in held) shade(y, .tint("reference", 0.35))
  graphics::lines(th$x, th$y, col = .colour("observed"), lwd = 0.8)
  if (!is.null(card$highest_gauged_m3s)) {
    graphics::abline(h = card$highest_gauged_m3s, lty = 2, col = .colour("threshold"))
  }
  shown <- c(TRUE, !is.null(card$calibration), !is.null(card$validation), !is.null(card$test),
             length(held) > 0L, !is.null(card$highest_gauged_m3s))
  reach.viz::flood_key(
    c("Observed", "Calibration", "Validation", "Test", "Held back", "Highest gauging")[shown],
    col = c(.colour("observed"), .tint("simulated", 0.3), .tint("validation", 0.4),
            .tint("test", 0.4), .tint("reference", 0.5), .colour("threshold"))[shown],
    lty = c(1, NA, NA, NA, NA, 2)[shown], pch = c(NA, 15, 15, 15, 15, NA)[shown], pt.cex = 1.8
  )
}

.verdict_colour <- function(e) {
  if (e$type == "auto_calibration") return(.colour("simulated"))
  if (e$type == "structure_selected") return(.colour("text"))
  switch(e$verdict %||% "inconclusive", better = .colour("better"), worse = .colour("worse"),
         .colour("reference"))
}

# Each run plotted by its order in the log against its headline score, joined to its parent;
# colour shows the verdict and a ring marks the candidate.
.plot_path <- function(nodes, headline, candidate) {
  ids <- vapply(nodes, function(e) e$id, character(1))
  y <- vapply(nodes, function(e) .num_or_na(e$scores[[headline]]), numeric(1))
  x <- seq_along(nodes)
  reach.viz::flood_par(mar = c(3.8, 4.4, 2.2, 1))
  if (!any(is.finite(y))) {
    graphics::plot.new()
    graphics::text(0.5, 0.5, paste("No run has a defined", headline))
    return(invisible())
  }
  span <- range(y, na.rm = TRUE)
  pad <- max(diff(span), 1e-6)
  reach.viz::flood_plot(x, y, type = "n", xlab = "Run, in the order logged", ylab = headline,
                        xaxt = "n", ylim = span + c(-0.3, 0.1) * pad)
  graphics::axis(1, at = x, labels = ids, cex.axis = 0.75, las = 2, col = .colour("reference"))
  for (i in x) {
    parent <- nodes[[i]]$parent
    if (!is.null(parent) && parent %in% ids) {
      j <- match(parent, ids)
      graphics::segments(x[j], y[j], x[i], y[i], col = .colour("pale"))
    }
  }
  shapes <- c(structure_selected = 15, trial = 16, auto_calibration = 17)
  graphics::points(x, y, pch = shapes[vapply(nodes, function(e) e$type, character(1))],
                   col = vapply(nodes, .verdict_colour, character(1)), cex = 1.4)
  if (!is.null(candidate)) {
    k <- match(candidate$entry, ids)
    graphics::points(x[k], y[k], pch = 1, cex = 2.6, lwd = 2, col = .colour("threshold"))
  }
  reach.viz::flood_key(c("Structure", "Better", "Worse", "Inconclusive", "Automatic",
                         "Candidate"),
                       pch = c(15, 16, 16, 16, 17, 1), pt.cex = 1.3,
                       col = .colour(c("text", "better", "worse", "reference", "simulated",
                                     "threshold")))
}

# Observed (points) and simulated (line) flow over one window.
.plot_hydrograph <- function(time, obs, sim) {
  reach.viz::flood_par(mfrow = c(2, 1), mar = c(2.5, 4.4, 2.2, 1))
  o <- .thin(time, obs)
  s <- .thin(time, sim)
  top <- max(c(o$y, s$y), na.rm = TRUE)
  reach.viz::flood_plot(o$x, o$y, type = "l", col = .colour("observed"), ylim = c(0, top),
                        xlab = "", ylab = "Flow (m3/s)")
  graphics::lines(s$x, s$y, col = .colour("simulated"))
  reach.viz::flood_key(c("Observed", "Simulated"), col = .colour(c("observed", "simulated")),
                       lty = 1)
  low <- max(min(c(obs, sim)[c(obs, sim) > 0], na.rm = TRUE), 1e-4)
  reach.viz::flood_plot(time, pmax(obs, low), type = "l", log = "y", col = .colour("observed"),
                        xlab = "", ylab = "Flow (m3/s, log)")
  graphics::lines(time, pmax(sim, low), col = .colour("simulated"))
}

# Left: flow-duration curves, observed and simulated, with the 2, 20 and 70 per cent exceedance
# marks used by the signatures. Right: simulated against observed on log axes.
.plot_fdc_scatter <- function(obs, sim) {
  keep <- is.finite(obs) & is.finite(sim)
  obs <- obs[keep]
  sim <- sim[keep]
  reach.viz::flood_par(mfrow = c(1, 2), mar = c(3.8, 4.8, 2.2, 1))
  p <- seq_along(obs) / (length(obs) + 1) * 100
  low <- max(min(c(obs, sim)[c(obs, sim) > 0]), 1e-4)
  reach.viz::flood_plot(p, pmax(sort(obs, decreasing = TRUE), low), type = "l", log = "y",
                 col = .colour("observed"), lwd = 2, xlab = "Exceedance (%)",
                 ylab = "Flow (m3/s, log)")
  graphics::lines(p, pmax(sort(sim, decreasing = TRUE), low), col = .colour("simulated"), lwd = 1.5)
  graphics::abline(v = c(2, 20, 70), lty = 3, col = .colour("reference"))
  reach.viz::flood_key(c("Observed", "Simulated"), col = .colour(c("observed", "simulated")),
                       lty = 1)
  pick <- unique(round(seq(1, length(obs), length.out = min(length(obs), 20000L))))
  reach.viz::flood_plot(pmax(obs[pick], low), pmax(sim[pick], low), log = "xy", pch = 16, cex = 0.3,
                 col = .tint("simulated", 0.4), xlab = "Observed (m3/s)",
                 ylab = "Simulated (m3/s)", grid = "xy")
  graphics::abline(0, 1, col = .colour("reference"))
}

# Roebber (2009) performance diagram: success ratio (1 - FAR) across, POD up, with curved lines
# of equal CSI and dashed lines of equal bias. One colour per threshold, one symbol per window.
.plot_performance <- function(table) {
  reach.viz::flood_par(mar = c(3.8, 4.4, 2.2, 1))
  reach.viz::flood_plot(NA, grid = "none", xlim = c(0, 1), ylim = c(0, 1), xaxs = "i", yaxs = "i",
                 xlab = "Success ratio (1 - FAR)", ylab = "Probability of detection")
  grid <- seq(0.01, 1, length.out = 200)
  for (csi in seq(0.1, 0.9, 0.1)) {
    pod <- 1 / (1 / csi + 1 - 1 / grid)
    pod[pod <= 0 | pod > 1] <- NA
    graphics::lines(grid, pod, col = .colour("pale"))
    # Named where it crosses the line of no bias, clear of the bias labels round the edge.
    at <- 2 * csi / (1 + csi)
    graphics::text(at, at, csi, cex = 0.6, pos = 1, offset = 0.3, col = .colour("soft"))
  }
  for (b in c(0.5, 0.8, 1, 1.25, 2)) {
    graphics::lines(c(0, 1), c(0, b), lty = 2, col = .colour("pale"))
    at <- if (b <= 1) c(1, b) else c(1 / b, 1)
    graphics::text(at[1], at[2], paste("bias", b), cex = 0.6, col = .colour("soft"),
                   adj = c(1.1, if (b <= 1) -0.3 else 1.3))
  }
  thresholds <- unique(table$threshold)
  cols <- rep(unname(reach.viz::flood_palette()), length.out = length(thresholds))
  for (i in seq_along(thresholds)) {
    rows <- table[table$threshold == thresholds[i], ]
    # A perfect score sits on the edge, so the marks may run over it.
    graphics::points(1 - rows$far, rows$pod, col = cols[i], cex = 1.6, lwd = 2, xpd = NA,
                     pch = c(calibration = 16, validation = 2, test = 5)[rows$window])
  }
  windows <- unique(table$window)
  reach.viz::flood_key(c(thresholds, windows),
                       col = c(cols, rep(.colour("text"), length(windows))),
                       pch = c(rep(15, length(thresholds)),
                               c(calibration = 16, validation = 2, test = 5)[windows]),
                       pt.cex = 1.4)
}

# One small panel per parameter. One shared vertical scale, so a parameter that barely moves the
# score looks flat. The worst fifth of the values are drawn as triangles at the edge of the scale:
# the lowest where a high score is good, the highest where a low one is.
.plot_sensitivity <- function(curves, factors, headline) {
  n <- length(curves)
  values <- unlist(curves)
  values <- values[is.finite(values)]
  lower <- identical(.headline_direction(headline), "lower")
  span <- .sensitivity_span(values, lower)
  reach.viz::flood_par(mfrow = c(ceiling(n / 4), min(n, 4)), mar = c(3.8, 4.2, 2, 0.4))
  for (p in names(curves)) {
    y <- curves[[p]]
    clipped <- is.finite(y) & (y < span[1] | y > span[2])
    reach.viz::flood_plot(factors, pmin(pmax(y, span[1]), span[2]), type = "o",
                          pch = ifelse(clipped, if (lower) 2 else 6, 16),
                          cex = 0.6, col = .colour("simulated"), ylim = span, main = p,
                          xlab = "Factor", ylab = headline)
    graphics::abline(v = 1, lty = 3, col = .colour("reference"))
  }
}

# The shared scale: from the best value to the one that four in five are better than.
.sensitivity_span <- function(values, lower) {
  if (!length(values)) return(c(0, 1))
  span <- if (lower) {
    c(min(values), stats::quantile(values, 0.8, names = FALSE))
  } else {
    c(stats::quantile(values, 0.2, names = FALSE), max(values))
  }
  if (span[2] <= span[1]) span[2] <- span[1] + 1
  span
}
