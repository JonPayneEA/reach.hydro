# ============================================================ #
# Tool:         test_run_catchment
# Description:  run_catchment(): the module it runs next, the gates it stops at, the stops it
#               makes whatever proceed says, and the modules it leaves out
# Flode Module: reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-12-08
# Tier:         1
# Inputs:       Temporary catchment folders, with the module functions stood in for
# Outputs:      testthat expectations
# Dependencies: testthat, yaml
# ============================================================ #

# A catchment folder holding the settings files, and a stand-in for each module that writes a
# hand-off the way the real one does, so catchment_status() sees it run.
fake_catchment <- function(rating = TRUE, rain = TRUE) {
  folder <- tempfile("run-catchment-")
  dir.create(folder)
  writeLines("site:\n  name: Fake", file.path(folder, "site.yml"))
  if (rating) writeLines("stage: x", file.path(folder, "rating.yml"))
  if (rain) writeLines("catchment: {}", file.path(folder, "rain.yml"))
  folder
}

stamp <- function(folder, module, read = character(0), headline = "done", extra = list()) {
  dir.create(file.path(folder, module), showWarnings = FALSE)
  yaml::write_yaml(c(list(module = .module_record(module, headline, folder, read)), extra),
                   file.path(folder, module, "handoff.yml"))
}

# Replaces every module's function with one that stamps its hand-off and records the call.
mock_modules <- function(folder, calls, action_needed = FALSE, candidate = TRUE,
                         env = parent.frame()) {
  rec <- function(module, value, read = character(0)) {
    function(...) {
      calls$ran <- c(calls$ran, module)
      stamp(folder, module, read)
      value
    }
  }
  testthat::local_mocked_bindings(
    review_rating = rec("2_rating", structure(list(
      follow_up = list(action_needed = action_needed, verdict = "fit a candidate rating",
                       why = "the top is untested"), folder = file.path(folder, "2_rating")),
      class = "pdm_rating_review")),
    compare_rain = rec("1_rain", structure(list(
      recommended = data.frame(series = "thiessen"), handoff = list(warnings = "one warning"),
      folder = file.path(folder, "1_rain")), class = "pdm_rain_comparison"), "2_rating"),
    check_record = function(...) {
      calls$ran <- c(calls$ran, "3_checks")
      stamp(folder, "3_checks", extra = list(stops = as.list(calls$stops),
                                             notes = as.list(calls$notes)))
      list(handoff = list(stops = as.list(calls$stops), notes = as.list(calls$notes)))
    },
    .run_calibration = rec("4_calibration", list(model = if (candidate) "m")),
    diagnose_site = rec("5_diagnostics", list(), "4_calibration"),
    input_uncertainty = rec("6_uncertainty", list(), "4_calibration"),
    postprocess_site = rec("7_postprocessing", list()),
    .calib_has_candidate = function(...) candidate,
    .package = "reach.hydro", .env = env)
}

test_that("it runs the rating, then stops at the rain gate and says what to read", {
  folder <- fake_catchment()
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  calls <- new.env()
  mock_modules(folder, calls)
  expect_message(out <- run_catchment(folder, postprocess = FALSE), "thiessen")
  expect_identical(calls$ran, c("2_rating", "1_rain"))
  expect_identical(out$stopped$module, "1_rain")
  expect_match(out$stopped$why, "one warning")
  expect_match(out$stopped$why, "proceed = \"rain\"")
})

test_that("a second call carries on from the gate, one gate at a time", {
  folder <- fake_catchment()
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  calls <- new.env()
  mock_modules(folder, calls)
  suppressMessages(run_catchment(folder, postprocess = FALSE))
  calls$ran <- NULL
  out <- suppressMessages(run_catchment(folder, postprocess = FALSE))
  expect_identical(calls$ran, "3_checks")
  expect_identical(out$stopped$module, "3_checks")
  calls$ran <- NULL
  out <- suppressMessages(run_catchment(folder, postprocess = FALSE))
  expect_identical(calls$ran, c("4_calibration", "5_diagnostics", "6_uncertainty"))
  expect_null(out$stopped)
})

test_that("proceed = TRUE runs straight through, and a rerun does nothing", {
  folder <- fake_catchment()
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  calls <- new.env()
  mock_modules(folder, calls)
  out <- suppressMessages(run_catchment(folder, proceed = TRUE, postprocess = FALSE))
  expect_identical(calls$ran, c("2_rating", "1_rain", "3_checks", "4_calibration",
                                "5_diagnostics", "6_uncertainty"))
  expect_null(out$stopped)
  calls$ran <- NULL
  suppressMessages(run_catchment(folder, proceed = TRUE, postprocess = FALSE))
  expect_null(calls$ran)
})

test_that("the rating gate fires only when the rating needs work", {
  folder <- fake_catchment()
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  calls <- new.env()
  mock_modules(folder, calls, action_needed = TRUE)
  out <- suppressMessages(run_catchment(folder, postprocess = FALSE))
  expect_identical(out$stopped$module, "2_rating")
  expect_match(out$stopped$why, "fit a candidate rating")
  expect_identical(calls$ran, "2_rating")
})

test_that("a changed upstream module reruns what read it, and only that", {
  folder <- fake_catchment()
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  calls <- new.env()
  mock_modules(folder, calls)
  suppressMessages(run_catchment(folder, proceed = TRUE, postprocess = FALSE))
  stamp(folder, "4_calibration", headline = "run again")  # a new hand-off
  calls$ran <- NULL
  suppressMessages(run_catchment(folder, proceed = TRUE, postprocess = FALSE))
  expect_identical(calls$ran, c("5_diagnostics", "6_uncertainty"))
})

test_that("with no candidate it stops whatever proceed says", {
  folder <- fake_catchment()
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  calls <- new.env()
  mock_modules(folder, calls, candidate = FALSE)
  out <- suppressMessages(run_catchment(folder, proceed = TRUE, postprocess = FALSE))
  expect_identical(out$stopped$module, "4_calibration")
  expect_match(out$stopped$why, "calibration_app")
  expect_false(any(c("5_diagnostics", "6_uncertainty") %in% calls$ran))
})

test_that("a module with no settings file is skipped, with why", {
  folder <- fake_catchment(rating = FALSE, rain = FALSE)
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  calls <- new.env()
  mock_modules(folder, calls)
  out <- suppressMessages(run_catchment(folder, proceed = TRUE, postprocess = FALSE))
  expect_false(any(c("1_rain", "2_rating") %in% calls$ran))
  expect_match(out$skipped[["1_rain"]], "no rain.yml")
  expect_match(out$skipped[["2_rating"]], "no rating.yml")
  expect_true("3_checks" %in% out$ran)
})

test_that("a rain comparison that ended early stops the run", {
  folder <- fake_catchment(rating = FALSE)
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  calls <- new.env()
  mock_modules(folder, calls)
  testthat::local_mocked_bindings(
    compare_rain = function(...) {
      stamp(folder, "1_rain")
      structure(list(), class = "pdm_gauge_search")
    }, .package = "reach.hydro")
  out <- suppressMessages(run_catchment(folder, proceed = TRUE, postprocess = FALSE))
  expect_identical(out$stopped$module, "1_rain")
  expect_match(out$stopped$why, "ended early")
})

test_that("it checks its inputs", {
  folder <- fake_catchment()
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  expect_error(run_catchment(file.path(folder, "nope")), "folder")
  expect_error(run_catchment(folder, proceed = "weather"), "proceed")
  empty <- tempfile("empty-"); dir.create(empty)
  on.exit(unlink(empty, recursive = TRUE), add = TRUE)
  expect_error(run_catchment(empty), "site.yml")
})

test_that("a record that fails the checks stops before calibration, and proceed = TRUE does not pass it", {
  folder <- fake_catchment()
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  calls <- new.env()
  calls$stops <- "Flow is missing for 40.0% of the steps (the limit is 25%)."
  mock_modules(folder, calls)
  expect_message(out <- run_catchment(folder, proceed = TRUE, postprocess = FALSE), "fails the checks")
  expect_identical(out$stopped$module, "3_checks")
  expect_match(out$stopped$why, "40.0% of the steps")
  expect_false("4_calibration" %in% calls$ran)
  # Called again, with 3_checks now ok, it still stops: the record has not changed.
  out <- suppressMessages(run_catchment(folder, proceed = TRUE, postprocess = FALSE))
  expect_identical(out$stopped$module, "3_checks")
  expect_false("4_calibration" %in% calls$ran)
})

test_that("naming the checks gate calibrates a record that failed", {
  folder <- fake_catchment()
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  calls <- new.env()
  calls$stops <- "Only 3 floods kept after screening (the least is 10)."
  mock_modules(folder, calls)
  # Naming only the checks still stops at the rain gate, which comes first.
  out <- suppressMessages(run_catchment(folder, proceed = "checks", postprocess = FALSE))
  expect_identical(out$stopped$module, "1_rain")
  expect_false("4_calibration" %in% calls$ran)
  out <- suppressMessages(run_catchment(folder, proceed = c("rain", "checks"), postprocess = FALSE))
  expect_null(out$stopped)
  expect_true(all(c("4_calibration", "6_uncertainty") %in% calls$ran))
})

test_that("with stop_after_checks false a sound record goes straight on, and notes are said", {
  folder <- fake_catchment()
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  writeLines(c("site:", "  name: Fake", "stop_after_checks: false"), file.path(folder, "site.yml"))
  calls <- new.env()
  calls$notes <- "40% of the floods were set aside (the limit for a note is 25%): look at the rain."
  mock_modules(folder, calls)
  expect_message(out <- run_catchment(folder, proceed = "rain", postprocess = FALSE),
                 "set aside")
  expect_null(out$stopped)
  expect_true(all(c("3_checks", "4_calibration", "6_uncertainty") %in% calls$ran))
})

test_that("check_record() hands on what stops a calibration and what is only noted", {
  file <- new_site(file.path(tempdir(), "checks_limits"), practice = TRUE)
  on.exit(unlink(dirname(file), recursive = TRUE), add = TRUE)
  settings <- read_site_settings(file)
  settings$check_min_floods <- 100000
  settings$check_max_set_aside_pct <- 0
  out <- suppressMessages(check_record(settings))
  expect_match(unlist(out$handoff$stops), "Only [0-9]+ floods? kept")
  expect_length(out$handoff$notes, 1L)
  expect_match(unlist(out$handoff$notes), "set aside")
  # The default limits are met by the practice record.
  out <- suppressMessages(check_record(read_site_settings(file)))
  expect_length(out$handoff$stops, 0L)
})

test_that("the check limits have defaults and are checked", {
  file <- new_site(file.path(tempdir(), "checks_limits_settings"), practice = TRUE)
  on.exit(unlink(dirname(file), recursive = TRUE), add = TRUE)
  s <- read_site_settings(file)
  expect_identical(c(s$check_max_missing_pct, s$check_min_floods, s$check_max_set_aside_pct),
                   c(25, 10, 25))
  text <- readLines(file)
  text[startsWith(text, "check_min_floods:")] <- "check_min_floods: 2.5"
  writeLines(text, file)
  expect_error(read_site_settings(file), "check_min_floods")
})

test_that("the flow quality codes have reach.io defaults and are checked", {
  file <- new_site(file.path(tempdir(), "flow_codes_settings"), practice = TRUE)
  on.exit(unlink(dirname(file), recursive = TRUE), add = TRUE)
  s <- read_site_settings(file)
  expect_identical(s$flow_good_codes, c("Good", "1"))
  expect_identical(s$flow_missing_codes, "Missing")
  expect_identical(s$flow_flagged_codes, c("Estimated", "Suspect", "Rejected", "2", "3", "4"))
  expect_identical(s$event_max_flagged_rise_pct, 25)
  text <- readLines(file)
  text[startsWith(text, "flow_flagged_codes:")] <- "flow_flagged_codes: [Estimated, Good]"
  writeLines(text, file)
  expect_error(read_site_settings(file), "must not share a code")
})

test_that("a quality code the settings do not name stops the checks and is named", {
  s <- list(flow_good_codes = c("Good", "1"), flow_missing_codes = "Missing",
            flow_flagged_codes = c("Estimated", "Suspect"))
  expect_null(.flow_code_check(NULL, s))
  expect_silent(.flow_code_check(c("Good", NA, "", "Estimated", "Missing"), s))
  expect_error(.flow_code_check(c("Good", "Provisional", "Provisional", "Odd"), s),
               "codes .Provisional., .Odd. that the settings do not name")
  expect_error(.flow_code_check(c("Good", "Provisional"), s), "code .Provisional. that")
})

test_that("set-aside reasons are counted by screen reason", {
  events <- data.frame(flags = c("flagged_peak; gaps", "gaps", "", "flagged_peak"),
                       use = c(FALSE, FALSE, TRUE, FALSE))
  r <- .set_aside_reasons(events)
  expect_identical(r$flagged_peak, 2L)
  expect_identical(r$gaps, 2L)
  expect_identical(r$small_rise, 0L)
})

test_that("the rain codes have defaults, are checked, and flagged rain sets floods aside", {
  file <- new_site(file.path(tempdir(), "checks_rain_flags"), practice = TRUE)
  on.exit(unlink(dirname(file), recursive = TRUE), add = TRUE)
  s <- read_site_settings(file)
  expect_identical(s$rain_good_codes, c("Good", "1"))
  expect_identical(s$rain_missing_codes, "Missing")
  expect_identical(s$event_max_flagged_rain_pct, 0)
  text <- readLines(file)
  text[startsWith(text, "rain_missing_codes:")] <- "rain_missing_codes: [Good]"
  writeLines(text, file)
  expect_error(read_site_settings(file), "rain_good_codes, rain_missing_codes")
  writeLines(sub("rain_missing_codes: \\[Good\\]", "rain_missing_codes: [Missing]", readLines(file)), file)
  rain_file <- list.files(file.path(dirname(file), "data"), pattern = "rain", full.names = TRUE)[1]
  d <- data.table::fread(rain_file)
  d$quality <- "Good"
  wet <- which(d[[2]] > 2)
  d$quality[wet[seq(1, length(wet), by = 25)]] <- "Estimated"
  data.table::fwrite(d, rain_file)
  out <- suppressMessages(check_record(read_site_settings(file)))
  expect_gt(out$handoff$events$by_reason$flagged_rain, 0L)
  expect_gt(out$handoff$rain_quality_codes$flagged_share_pct, 0)
  expect_match(paste(unlist(out$handoff$notes), collapse = " "), "rain in its window is flagged")
  expect_true(out$handoff$rain_quality_codes$screen_applied)
  # The rain's own good set decides the rain flags, not the flow's.
  txt <- readLines(file)
  txt <- sub("^rain_good_codes:.*$", "rain_good_codes: [Good, '1', Estimated]", txt)
  writeLines(sub("^rain_flagged_codes:.*$", "rain_flagged_codes: [Suspect, Rejected, '2', '3', '4']",
                 txt), file)
  s2 <- read_site_settings(file)
  expect_true("Estimated" %in% s2$rain_good_codes)
  expect_false("Estimated" %in% s2$flow_good_codes)
  out2 <- suppressMessages(check_record(s2))
  expect_identical(out2$handoff$events$by_reason$flagged_rain, 0L)
  d$quality[10] <- "Provisional"
  data.table::fwrite(d, rain_file)
  expect_error(suppressMessages(check_record(s2)), "rain has quality code")
})

test_that("a record with no rain codes says the rain screen was not applied", {
  file <- new_site(file.path(tempdir(), "checks_no_rain_codes"), practice = TRUE)
  on.exit(unlink(dirname(file), recursive = TRUE), add = TRUE)
  out <- suppressMessages(check_record(read_site_settings(file)))
  expect_false(out$handoff$rain_quality_codes$screen_applied)
  expect_match(paste(readLines(file.path(dirname(file), "3_checks", "summary.md")),
                     collapse = " "), "rain screen was not applied")
})

test_that("flagged rain outside every flood is counted separately", {
  events <- data.frame(rain_start = c(3L, 20L), rain_end = c(6L, 24L))
  codes <- rep("Good", 30)
  codes[c(4, 10, 11, 22)] <- "Estimated"
  expect_identical(.flagged_outside_floods(codes, c("Good", "1"), events), 50)
  expect_identical(.flagged_outside_floods(rep("Good", 5), c("Good", "1"), events), 0)
})

test_that("the record checks report flagged floods and draw them when the flow has codes", {
  file <- new_site(file.path(tempdir(), "checks_flags"), practice = TRUE)
  on.exit(unlink(dirname(file), recursive = TRUE), add = TRUE)
  flow_file <- file.path(dirname(file), "data", "flow.csv")
  d <- data.table::fread(flow_file)
  d$quality <- "Good"
  d$quality[order(d$value, decreasing = TRUE)[1:60]] <- "Estimated"
  data.table::fwrite(d, flow_file)
  out <- suppressMessages(check_record(read_site_settings(file)))
  reasons <- out$handoff$events$by_reason
  expect_gt(reasons$flagged_peak + reasons$flagged_rise, 0L)
  expect_gt(out$handoff$flow_quality_codes$flagged_share_pct, 0)
  plots <- file.path(dirname(file), "3_checks", "plots")
  expect_true(all(file.exists(file.path(plots, c("flow_quality_by_band.png", "flagged_flood.png")))))
  expect_match(paste(unlist(out$handoff$notes), collapse = " "), "rests on flagged flow")
  # A code the settings do not name stops the checks.
  d$quality[5000] <- "Provisional"
  data.table::fwrite(d, flow_file)
  expect_error(suppressMessages(check_record(read_site_settings(file))), "Provisional")
})
