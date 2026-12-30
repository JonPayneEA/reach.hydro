# ============================================================ #
# Tool:         test-calibration-review
# Description:  Faults found in a review of the calibration log, app and report
# Flode Module: reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-12-30
# Modified:     2026-12-30 - Add
# Tier:         1
# Inputs:       Temporary calibration projects
# Outputs:      testthat expectations
# Dependencies: testthat; shiny (suggested)
# ============================================================ #

# nolint start: object_usage_linter.
# A project with a test window, rows 701 to 900, taken as far as a validated candidate.
tested_project <- function(env = parent.frame(), headline = "nse") {
  folder <- tempfile("project-")
  defer_to(function() unlink(folder, recursive = TRUE), env)
  d <- log_data()
  as_person("Ann Custodian", "custodian", "ann", env)
  start_calibration_project(folder, "T", "1", "Testing", 20, "O", "S")
  register_data(folder, d$forcing, d$observed, c(121, 500), c(501, 700), test = c(701, 900),
                wettest_years = 0, headline = headline)
  select_structure(folder, d$truth, "Truth")
  propose_candidate(folder, 3, "Truth")
  validate_candidate(folder, "Fine")
  list(folder = folder, data = d)
}

# Guards: a flow file of the right length but the wrong times calibrated to the wrong floods
test_that("the flow's times must match the rain's, and run forwards", {
  p <- new_project()
  d <- p$data
  register <- function(forcing, observed) {
    register_data(p$folder, forcing, observed, calibration = c(121, 700), wettest_years = 0)
  }
  late <- data.frame(time = d$forcing$time + 86400, q_m3s = d$observed)
  expect_error(register(d$forcing, late), "row 1 is 2021-01-02T00:00:00Z in the flow")
  file <- tempfile(fileext = ".csv")
  on.exit(unlink(file), add = TRUE)
  data.table::fwrite(late, file)
  expect_error(register(d$forcing, file), "960 of 960 rows differ")
  expect_error(register(d$forcing[rev(seq_len(nrow(d$forcing))), ], d$observed), "run forwards")
  expect_length(.read_entries(p$folder), 3L)
  late$time <- "yesterday"
  expect_error(register(d$forcing, late), "flow's time column cannot be read")
  late$time <- .format_time(d$forcing$time)
  data.table::fwrite(late, file)
  expect_equal(register(d$forcing, file)$type, "data_registered")
  data.table::fwrite(d$forcing[, c("rain", "pet")], file)
  expect_no_warning(expect_equal(names(.as_forcing(file)), c("rain", "pet")))
})

# Guards: the model's errors on the test floods were on show before the test was run
test_that("nothing shows the model on the test window until it is tested", {
  p <- tested_project()
  rows <- 701:900
  checks <- calibration_checks(p$folder)
  expect_false(any(checks$events$peak_row %in% rows))
  expect_gt(checks$hidden, 0)
  expect_output(print(checks), "stay hidden until the test")
  all_events <- function() event_workbench(p$folder, n = 50, window = "all", screen = NULL)
  expect_false(any(all_events()$events$peak_row %in% rows))
  s <- project_series(p$folder)
  expect_equal(which(is.na(s$simulated)), rows)
  report <- function() {
    build_report(p$folder, rerun = FALSE, sensitivity = FALSE)
    paste(readLines(file.path(p$folder, "report", "report.md")), collapse = "\n")
  }
  md <- report()
  expect_match(md, "are left out until the test")
  # The table of windows has a "test" row too, but its next column is a range of rows.
  expect_no_match(md, "\\| test \\| [0-9.]+ \\|")

  test_candidate(p$folder, "Holds")
  after <- calibration_checks(p$folder)
  expect_equal(after$hidden, 0)
  expect_equal(sum(after$events$period == "test"), checks$hidden)
  expect_true(all(after$events$peak_row[after$events$period == "test"] %in% rows))
  expect_true("test" %in% after$summary$period)
  expect_true(any(all_events()$events$peak_row %in% rows))
  expect_false(anyNA(project_series(p$folder)$simulated))
  expect_match(report(), "\\| test \\| [0-9.]+ \\|")
})

# Guards: proposing a tested run again gave it a second test
test_that("a run proposed again keeps its first test, which still allows sign-off", {
  p <- tested_project()
  first <- test_candidate(p$folder, "Holds")
  propose_candidate(p$folder, 3, "Again")
  validate_candidate(p$folder, "Again")
  expect_error(test_candidate(p$folder, "Again"), "already been tested")
  as_person("Sam Steward", "steward", "sam")
  expect_equal(sign_off_project(p$folder, "Accepted", all_reviewed)$test, first$id)
  reopen_project(p$folder, "Try a different run")
  as_person("Ann Custodian", "custodian", "ann")
  trial <- log_trial(p$folder, 3, c(fc = 0.95), "worse", "Drier")
  propose_candidate(p$folder, trial$id, "A new run")
  validate_candidate(p$folder, "New")
  expect_equal(test_candidate(p$folder, "New")$type, "test")
})

# Guards: a reopened project read as signed off
test_that("the report says a reopened project is not signed off", {
  p <- new_project()
  propose_candidate(p$folder, 3, "x")
  validate_candidate(p$folder, "x")
  as_person("Sam Steward", "steward", "sam")
  summary <- function() {
    entries <- .read_entries(p$folder)
    .rpt_summary(entries, .latest(entries, "candidate"), .latest(entries, "validation"), TRUE,
                 verify_project(p$folder))
  }
  heading <- function() {
    entries <- .read_entries(p$folder)
    blocks <- .rpt_appendix(entries, .latest(entries, "candidate"))
    paste(unlist(lapply(blocks, `[[`, "text")), collapse = " ")
  }
  sign_off_project(p$folder, "Accepted", all_reviewed)
  expect_match(summary()[[2]]$text, "is signed off")
  expect_match(heading(), "Signed-off configuration")
  reopen_project(p$folder, "New data")
  expect_match(summary()[[2]]$text, "reopened after its sign-off")
  expect_match(summary()[[3]]$table$value[3], "none in force; reopened by Sam Steward")
  expect_match(heading(), "Candidate configuration")
})

# Guards: the best values were cut off the scale when a low score is good
test_that("the sensitivity chart keeps the best values on its scale", {
  # Of 1 to 11, four in five are at or below 9 and four in five at or above 3.
  expect_equal(.sensitivity_span(1:11, lower = TRUE), c(1, 9))
  expect_equal(.sensitivity_span(1:11, lower = FALSE), c(3, 11))
  expect_equal(.sensitivity_span(c(2, 2), lower = TRUE), c(2, 3))
  expect_equal(.sensitivity_span(numeric(0), lower = TRUE), c(0, 1))
})

# Guards: the record chart left the test window blank and called the held years "Test"
test_that("the record chart names the test window and the held-back years", {
  p <- tested_project()
  card <- .registration(.read_entries(p$folder))$scorecard
  key <- NULL
  local_mocked_bindings(flood_key = function(legend, ...) key <<- legend, .package = "reach.viz")
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  .plot_record(p$data, card)
  expect_equal(key, c("Observed", "Calibration", "Validation", "Test"))
  card$test <- NULL
  card$wettest <- list(years = list(list(first_row = 200L, last_row = 300L)))
  .plot_record(p$data, card)
  expect_equal(key, c("Observed", "Calibration", "Validation", "Held back"))
})

# Guards: a calibrated value came back from its box rounded, and was logged as a change
test_that("the app logs only the boxes that were edited, and only after a preview", {
  skip_if_not_installed("shiny")
  # 1/3 to 15 figures is not 1/3; a zero is changed by anything else.
  expect_equal(.box_changed(c(0.333333333333333, 0.34, 0, 0.1, NA), c(1 / 3, 1 / 3, 0, 0, 1)),
               c(FALSE, TRUE, FALSE, TRUE, FALSE))
  p <- new_project()
  log_trial(p$folder, 3, c(recharge.kg = 1000 / 3), "better", "x")
  shiny::testServer(.app_server(p$folder), {
    session$setInputs(user = "Ann Custodian", role = "custodian", parent = "0004",
                      p_recharge__kg = 333.333333333333, p_fc = 0.95, verdict = "better",
                      trial_reasoning = "Closer")
    session$setInputs(save_trial = 1)
    expect_length(state$entries(), 4L)
    session$setInputs(preview = 1)
    expect_equal(names(rv$preview$changes), "fc")
    session$setInputs(p_fc = 1.4)
    session$setInputs(save_trial = 2)
    expect_length(state$entries(), 4L)
    session$setInputs(preview = 2)
    session$setInputs(save_trial = 3)
    expect_length(state$entries(), 5L)
  })
  expect_equal(read_entry(p$folder, 5)$changes, list(fc = list(from = 0.85, to = 1.4)))
})

# Guards: work on one project could be saved to, or downloaded as, another
test_that("opening another project clears what was worked out for the last", {
  skip_if_not_installed("shiny")
  a <- new_project()
  b <- new_project()
  log_note(b$folder, "Second project")
  shiny::testServer(.app_server(a$folder), {
    session$setInputs(user = "Ann Custodian", role = "custodian", parent = "0003", p_fc = 0.9)
    session$setInputs(preview = 1)
    session$setInputs(report_rerun = FALSE, report_sensitivity = FALSE)
    session$setInputs(build = 1)
    session$setInputs(wb_parent = "0003", wb_n = 3, wb_window = "calibration")
    session$setInputs(wb_load = 1)
    held <- c("preview", "report", "wb")
    expect_false(any(vapply(held, function(n) is.null(rv[[n]]), TRUE)))
    session$setInputs(project_path = b$folder)
    session$setInputs(open = 1)
    expect_equal(rv$project, b$folder)
    expect_true(all(vapply(held, function(n) is.null(rv[[n]]), TRUE)))
    expect_match(paste(readLines(output$download), collapse = ""), "Second project")
    # A report built before the latest entry is built again for the download.
    session$setInputs(build = 2)
    log_note(b$folder, "Added after the report")
    session$setInputs(note = "And one more", save_note = 1)
    expect_match(paste(readLines(output$download), collapse = ""), "Added after the report")
  })
})
# nolint end
