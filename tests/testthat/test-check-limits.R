# ============================================================ #
# Tool:         test_check_limits
# Description:  check_record(): what stops a calibration and what is only noted, the limits, and
#               the quality codes of the flow and the rain
# Flode Module: reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-12-26
# Tier:         1
# Inputs:       The practice catchment
# Outputs:      testthat expectations
# Dependencies: testthat, data.table
# ============================================================ #

test_that("check_record() hands on what stops a calibration and what is only noted", {
  file <- new_practice_site(file.path(tempdir(), "checks_limits"))
  on.exit(unlink(dirname(file), recursive = TRUE), add = TRUE)
  # The gauge catches a tenth of the rain in the week to the largest flood, so that flood has more
  # quick flow than rain and is set aside.
  data_file <- function(name) {
    list.files(file.path(dirname(file), "data"), pattern = name, full.names = TRUE)[1]
  }
  flow <- data.table::fread(data_file("flow"))
  rain <- data.table::fread(data_file("rain"))
  lead <- as.numeric(difftime(flow[[1]][which.max(flow[[2]])], rain[[1]], units = "days"))
  storm <- which(lead >= 0 & lead <= 7)
  data.table::set(rain, storm, 2L, rain[[2]][storm] / 10)
  data.table::fwrite(rain, data_file("rain"))
  settings <- read_site_settings(file)
  settings$check_min_floods <- 100000
  settings$check_max_set_aside_pct <- 0
  out <- suppressMessages(check_record(settings))
  expect_match(unlist(out$handoff$stops), "Only [0-9]+ floods? kept")
  expect_length(out$handoff$notes, 1L)
  expect_match(unlist(out$handoff$notes), "set aside")
  expect_gt(out$handoff$events$by_reason$quickflow_above_rain, 0L)
  # The default limits are met all the same.
  out <- suppressMessages(check_record(read_site_settings(file)))
  expect_length(out$handoff$stops, 0L)
})

test_that("the check limits have defaults and are checked", {
  file <- new_practice_site(file.path(tempdir(), "checks_limits_settings"))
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
  file <- new_practice_site(file.path(tempdir(), "flow_codes_settings"))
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
  file <- new_practice_site(file.path(tempdir(), "checks_rain_flags"))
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
  file <- new_practice_site(file.path(tempdir(), "checks_no_rain_codes"))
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
  file <- new_practice_site(file.path(tempdir(), "checks_flags"))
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
