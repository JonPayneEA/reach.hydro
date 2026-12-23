# ============================================================ #
# Tool:         test-calibration-outdated
# Description:  calibrate_site() run again after its inputs changed: the old project is set
#               aside with its log, the new data are registered, and nothing reports the old
#               calibration as up to date; unchanged inputs keep the project
# Flode Module: reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-12-23
# Tier:         1
# Inputs:       The practice site of helper-practice-site.R, in a temporary folder
# Outputs:      None
# Dependencies: testthat, withr, yaml
# ============================================================ #

# A practice site with a candidate made by hand, so no search is needed: made once, then
# copied for each test.
template_site <- new.env()

make_site <- function() {
  folder <- file.path(tempfile("outdated-"), "Practice")
  new_practice_site(folder)
  settings <- site_settings(folder)
  utils::capture.output(calibrate_site(settings))
  project <- file.path(folder, "4_calibration", "project")
  log_trial(project, parent = "0003", changes = c(surface.k1 = 10), verdict = "better",
            reasoning = "By hand.")
  propose_candidate(project, "0004", "The better trial by hand.")
  utils::capture.output(calibrate_site(settings))
  folder
}

site_settings <- function(folder) {
  settings <- read_site_settings(file.path(folder, "site.yml"))
  settings$calibration_mode <- "manual"
  settings$stop_after_checks <- FALSE
  settings$events_report <- FALSE
  settings
}

calibrated_site <- function(env = parent.frame()) {
  withr::local_options(reach.hydro.user = "A Tester", reach.hydro.role = "custodian",
                       .local_envir = env)
  if (is.null(template_site$folder)) template_site$folder <- make_site()
  parent <- tempfile("outdated-")
  dir.create(parent)
  withr::defer(unlink(parent, recursive = TRUE), envir = env)
  file.copy(template_site$folder, parent, recursive = TRUE, copy.date = TRUE)
  folder <- file.path(parent, "Practice")
  list(folder = folder, settings = site_settings(folder),
       project = file.path(folder, "4_calibration", "project"))
}

# The flow file with every value scaled, as when a rating is revised.
scale_flow <- function(folder, by) {
  file <- file.path(folder, "data", "flow.csv")
  flow <- data.table::fread(file, colClasses = c(time = "character"))
  flow$value <- flow$value * by
  data.table::fwrite(flow, file)
}

set_aside <- function(folder) {
  list.files(file.path(folder, "4_calibration"), pattern = "^project_outdated_")
}

registered_flow <- function(project) {
  path <- .project_path(project)
  .load_registration(path, .registration(.read_entries(path)))$observed
}

# Guards: a stale candidate handed on as if it were calibrated on the new data
test_that("changed flow sets the old calibration aside and registers the new data", {
  site <- calibrated_site()
  before <- registered_flow(site$project)
  old_candidate <- read_projects(site$project)$candidate
  expect_false(is.na(old_candidate))

  scale_flow(site$folder, 1.2)
  # The checks are run again on the new flow, which marks the calibration out of date.
  utils::capture.output(check_record(site$settings))
  out <- utils::capture.output(x <- calibrate_site(site$settings))

  # The project now holds the new flow, 1.2 times the old, and no candidate from the old data.
  expect_equal(registered_flow(site$project), before * 1.2, tolerance = 1e-6)
  expect_true(is.na(read_projects(site$project)$candidate))
  expect_null(x$model)
  h <- yaml::read_yaml(file.path(site$folder, "4_calibration", "handoff.yml"))
  expect_null(h$candidate)

  # The old project is kept whole, and the run and the hand-off name it and say why.
  aside <- set_aside(site$folder)
  expect_length(aside, 1)
  old <- file.path(site$folder, "4_calibration", aside)
  expect_identical(read_projects(old)$candidate, old_candidate)
  expect_equal(registered_flow(old), before)
  expect_identical(h$set_aside$project, aside)
  expect_true("flow" %in% unlist(h$set_aside$changed))
  expect_true(any(grepl(aside, out, fixed = TRUE)))
})

# Guards: the same in auto mode, where calibrate_project() returns early on a candidate
test_that("a search after the flow changed starts afresh, and a failed one is not up to date", {
  site <- calibrated_site()
  settings <- site$settings
  settings$calibration_mode <- "auto"
  scale_flow(site$folder, 1.2)
  existed <- NA
  local_mocked_bindings(calibrate_project = function(project, ...) {
    existed <<- dir.exists(project)
    stop("the search was interrupted")
  })
  utils::capture.output(
    expect_error(calibrate_site(settings), "the search was interrupted"))
  expect_false(existed)
  expect_length(set_aside(site$folder), 1)
  # The old hand-off went with the old project, so the module does not read as done.
  status <- catchment_status(site$folder, write = FALSE)
  expect_identical(status$status[status$module == "4_calibration"], "not run")
})

test_that("unchanged inputs keep the project, though the checks have been run again", {
  site <- calibrated_site()
  utils::capture.output(check_record(site$settings))
  settings <- site$settings
  settings$effort <- "quick"   # how hard to search, not what the search is scored on
  utils::capture.output(x <- calibrate_site(settings))
  expect_length(set_aside(site$folder), 0)
  expect_identical(x$config$surface$k1, 10)
  status <- catchment_status(site$folder, write = FALSE)
  expect_identical(status$status[status$module == "4_calibration"], "ok")
})

test_that("a changed window or area sets the calibration aside", {
  site <- calibrated_site()
  settings <- site$settings
  settings$validation <- c("2014-10-01", "2015-09-30 23:00")
  utils::capture.output(calibrate_site(settings))
  h <- yaml::read_yaml(file.path(site$folder, "4_calibration", "handoff.yml"))
  expect_identical(unlist(h$set_aside$changed), "validation window")

  site <- calibrated_site()
  settings <- site$settings
  settings$area_km2 <- 66
  utils::capture.output(calibrate_site(settings))
  h <- yaml::read_yaml(file.path(site$folder, "4_calibration", "handoff.yml"))
  expect_identical(unlist(h$set_aside$changed), "catchment area")
})
