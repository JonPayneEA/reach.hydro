# ============================================================ #
# Tool:         test-starter-script
# Description:  The single-site starter script parses; read_site_settings() reads the example
#               settings, resolves paths from the file's folder, fills defaults, reports every
#               problem at once, and checks settings changed in R
# Flode Module: reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-11-24
# Modified:     2026-11-30 - the recommendation tested in test-rain-ranking.R
#               2026-11-24 - read_site_settings()
# Tier:         1
# Inputs:       inst/scripts/calibrate_site.R, inst/examples/site.yml; settings files written
#               to a temporary folder
# Outputs:      None
# Dependencies: testthat, yaml
# ============================================================ #

# A settings folder with empty data files, so the file checks pass.
site_folder <- function(lines, files = c("flow.csv", "pet.csv", "rain.csv")) {
  home <- tempfile("site")
  dir.create(file.path(home, "data"), recursive = TRUE)
  for (f in files) file.create(file.path(home, "data", f))
  writeLines(lines, file.path(home, "site.yml"))
  file.path(home, "site.yml")
}
minimal <- c(
  "site: {name: Test Brook, area_km2: 12.5}",
  "data: {folder: data, flow: flow.csv, pet: pet.csv, rain: rain.csv}",
  "calibration: ['2010-10-01', '2015-09-30 23:45']",
  "validation: ['2015-10-01', '2018-09-30 23:45']")

test_that("the starter script parses", {
  script <- system.file("scripts", "calibrate_site.R", package = "reach.hydro")
  expect_true(nzchar(script))
  expect_no_error(parse(script))
})

test_that("the example settings hold every required setting, with sound defaults", {
  settings <- yaml::read_yaml(system.file("examples", "site.yml", package = "reach.hydro"))
  expect_true(is.numeric(settings$site$area_km2))
  expect_true(all(c("flow", "pet", "rain") %in% names(settings$data)))
  expect_lt(as.POSIXct(settings$calibration[2], tz = "UTC"),
            as.POSIXct(settings$validation[1], tz = "UTC"))
  # A newcomer's first run checks the data and stops before calibrating.
  expect_true(settings$stop_after_checks)
})

test_that("read_site_settings() resolves paths and fills the defaults", {
  file <- site_folder(minimal)
  home <- dirname(normalizePath(file))
  s <- read_site_settings(file)
  expect_s3_class(s, "pdm_site_settings")
  expect_identical(s$area_km2, 12.5)
  # Data files sit in data/ under the settings file's folder; output beside the file.
  expect_identical(s$flow, file.path(home, "data", "flow.csv"))
  expect_identical(s$rain, list(rain = file.path(home, "data", "rain.csv")))
  # The modules go beside the settings file, as in a catchment's folder (0.74.0).
  expect_identical(s$output, home)
  # Defaults: 15-minute data, standard effort, stop after the checks, rain factor fixed.
  expect_identical(s$step_hours, 0.25)
  expect_identical(s$effort, "standard")
  expect_true(s$stop_after_checks)
  expect_null(s$rainfall_factor)
  expect_false(s$snow)
  # A storm's rain typically 15% out; no single gauges, no regional comparison.
  expect_identical(s$rain_error, 0.15)
  expect_null(s$rain_gauges)
  expect_null(s$regional_results)
  expect_identical(s$bayes_generations, 2000L)
  # Regression: no site: gauge once read as "", which the calibration refuses after the
  # checks have run ("gauge must be a non-empty explanation"); it is recorded as not given.
  expect_identical(s$gauge, "not given")
  expect_true(nzchar(s$gauge))
  expect_output(print(s), "Test Brook")
})

test_that("several named rain files keep their names and order; a range frees the factor", {
  file <- site_folder(
    c(minimal[-2],
      "data: {folder: data, flow: flow.csv, pet: pet.csv, rain: {thiessen: a.csv, gauge: b.csv}}",
      "rainfall_factor: [0.9, 1.3]",
      "thresholds: [{name: Alert, value: 12}]"),
    files = c("flow.csv", "pet.csv", "a.csv", "b.csv"))
  s <- read_site_settings(file)
  expect_identical(names(s$rain), c("thiessen", "gauge"))
  expect_identical(basename(unlist(s$rain)), c("a.csv", "b.csv"))
  expect_identical(s$rainfall_factor, c(0.9, 1.3))
  expect_identical(s$thresholds, data.frame(name = "Alert", value = 12, unit = "flow"))
})

test_that("every problem in the file is reported at once", {
  file <- site_folder(c(
    "site: {name: Bad, area_km2: lots}",
    "data: {folder: data, flow: missing.csv, pet: pet.csv, rain: rain.csv}",
    "calibration: ['2010-10-01', '2015-09-30']",
    "validation: ['2014-10-01', '2018-09-30']",
    "effort: maximal"))
  err <- tryCatch(read_site_settings(file), error = conditionMessage)
  # Four problems: the area, the missing flow file, overlapping windows, the effort.
  expect_match(err, "area_km2")
  expect_match(err, "missing.csv")
  expect_match(err, "validation must start after calibration ends")
  expect_match(err, "effort must be quick, standard or thorough")
})

test_that("a key the reader does not know is refused, at the top or inside site and data", {
  # effrot, site: area, data: flows: three misspellings; each would once have been ignored,
  # leaving its setting at the default without a word.
  file <- site_folder(c(
    "site: {name: Test Brook, area_km2: 12.5, area: 12}",
    "data: {folder: data, flow: flow.csv, flows: flow.csv, pet: pet.csv, rain: rain.csv}",
    minimal[3:4], "effrot: quick"))
  err <- tryCatch(read_site_settings(file), error = conditionMessage)
  # All three are named, in the order the file gives them.
  expect_match(err, "does not know: site: area, data: flows, effrot\\.", fixed = FALSE)
  # Every key in the example settings is known, the commented ones (rain_gauges) too.
  template <- readLines(system.file("examples", "site.yml", package = "reach.hydro"))
  uncommented <- sub("^  # (rain_gauges:)", "  \\1", template)
  uncommented <- uncommented[!grepl("^  #   ", uncommented)]
  expect_no_match(tryCatch({
    read_site_settings(site_folder(uncommented))
    ""
  }, error = conditionMessage), "does not know")
})

test_that("a warning threshold the river never crosses in validation adds no crossing", {
  # Hourly flow over 48 steps, all in validation: 1 m3/s, rising to 5 at steps 10 to 12 and
  # again at steps 40 to 41, more than 24 hours later. Alert at 3 is crossed twice, at steps
  # 10 and 40; Severe at 9 never. Regression: Severe once gave a row of NA, which stopped the
  # lead-time step ("'from' must be a finite number").
  flow <- rep(1, 48)
  flow[c(10:12, 40:41)] <- 5
  crossings <- .calib_crossings(flow, list(Alert = 3, Severe = 9), rep(TRUE, 48), dt = 1)
  expect_identical(crossings$threshold, c("Alert", "Alert"))
  expect_identical(crossings$row, c(10L, 40L))
  # A rise within a day of the last counts as the same crossing: 5 at steps 10 and 20 only.
  flow <- rep(1, 48)
  flow[c(10, 20)] <- 5
  expect_identical(.calib_crossings(flow, list(Alert = 3), rep(TRUE, 48), dt = 1)$row, 10L)
  # None crossed: no rows at all.
  expect_null(.calib_crossings(rep(1, 48), list(Severe = 9), rep(TRUE, 48), dt = 1))
})

test_that("settings changed in R are checked again", {
  s <- read_site_settings(site_folder(minimal))
  s$effort <- "quick"
  expect_identical(read_site_settings(s)$effort, "quick")
  s$area_km2 <- -1
  expect_error(read_site_settings(s), "area_km2")
})

test_that("every HOW TO READ note names a plot a module draws and shows", {
  # The reports match notes to plots by file name, so a note whose name drifts from the file a
  # module writes would silently drop out of its report. Each plot is drawn (out("name")) and
  # shown (plot("name", ...)): two mentions.
  notes <- read_plot_notes(calib_notes_file())
  # 36 for 3_checks to 6_uncertainty, and 7 for 7_postprocessing.
  expect_length(notes, 43)
  code <- calib_code()
  for (name in names(notes)) {
    expect_true(nzchar(notes[[name]]$text), info = name)
    expect_gte(sum(lengths(regmatches(code, gregexpr(sprintf('"%s"', name), code,
                                                   fixed = TRUE)))), 2)
  }
})

test_that("rain gauges, the rain error and the regional results are read and checked", {
  file <- site_folder(
    c(minimal[-2],
      "data: {folder: data, flow: flow.csv, pet: pet.csv, rain: rain.csv,",
      "       rain_gauges: {Gauge A: a.csv, Gauge B: b.csv}}",
      "rain_error: 0.2",
      "regional_results: results.csv"),
    files = c("flow.csv", "pet.csv", "rain.csv", "a.csv", "b.csv"))
  home <- dirname(normalizePath(file))
  file.create(file.path(home, "results.csv"))
  s <- read_site_settings(file)
  expect_identical(names(s$rain_gauges), c("Gauge A", "Gauge B"))
  expect_identical(s$rain_gauges[["Gauge B"]], file.path(home, "data", "b.csv"))
  expect_identical(s$rain_error, 0.2)
  # The results file sits beside the settings file, not in the data folder.
  expect_identical(s$regional_results, file.path(home, "results.csv"))
  s$rain_error <- 1.5
  expect_error(read_site_settings(s), "rain_error")
  s$rain_error <- 0.2
  s$regional_results <- file.path(home, "missing.csv")
  expect_error(read_site_settings(s), "regional_results")
})

test_that("the untouched example settings explain themselves when read too soon", {
  folder <- file.path(tempfile("new"), "Mine")
  dir.create(folder, recursive = TRUE)
  file <- file.path(folder, "site.yml")
  file.copy(system.file("examples", "site.yml", package = "reach.hydro"), file)
  # The example names data files that are not there yet: the error says so, and says what to do.
  err <- tryCatch(read_site_settings(file), error = conditionMessage)
  expect_match(err, "Cannot find a flow file")
  expect_match(err, "still the example settings")
  expect_match(err, "new_catchment(", fixed = TRUE)
})

test_that("the practice site is ready to run", {
  folder <- file.path(tempfile("practice"), "Practice")
  file <- new_practice_site(folder)
  s <- read_site_settings(file)
  expect_identical(s$area_km2, 60)
  expect_identical(s$step_hours, 1)
  expect_identical(names(s$rain_gauges), c("Gauge A", "Gauge B"))
  expect_identical(s$highest_gauged_m3s, 25L)
  # Six 365-day years of hourly steps: 6 x 365 x 24 = 52560 rows, plus the header.
  expect_length(readLines(s$flow), 52561)
  # The truth: the standard preset with 12-hour surface stores, as synthetic_catchment()
  # documents.
  truth <- utils::read.csv(file.path(folder, "data", "truth.csv"))
  expect_identical(truth$value[truth$parameter == "surface.k1"], 12)
})

test_that("the H19 check parses and names the plots it draws", {
  script <- system.file("scripts", "check_h19.R", package = "reach.hydro")
  expect_true(nzchar(script))
  code <- readLines(script)
  expect_no_error(parse(text = code))
  notes <- sub("^\\s*# HOW TO READ ", "", grep("^\\s*# HOW TO READ ", code, value = TRUE))
  expect_length(notes, 3)
  written <- code[!grepl("^\\s*#", code)]
  for (name in notes) {
    expect_true(any(grepl(sprintf('"%s"', name), written, fixed = TRUE)), info = name)
  }
})

test_that("the walkthrough and the getting-started script parse and call functions that exist", {
  files <- c(system.file("examples", "practice_walkthrough.R", package = "reach.hydro"),
             system.file("scripts", "getting_started.R", package = "reach.hydro"))
  expect_true(all(nzchar(files)))
  exports <- c(getNamespaceExports("reach.hydro"), getNamespaceExports("reach.forcing"))
  for (f in files) {
    code <- parse(f, keep.source = FALSE)
    called <- unique(all.names(code, functions = TRUE, unique = TRUE))
    # Every function the script names is one reach.hydro or reach.forcing exports. run_catchment() is
    # flode's, and catchment_status() reach.utils'.
    mine <- intersect(called, c("new_catchment", "set_catchment", "compare_rain", "review_rating",
                                "check_record", "calibrate_site", "diagnose_site",
                                "input_uncertainty", "postprocess_site", "read_site_settings",
                                "pdm_presets", "pdm_from_config", "synthetic_catchment",
                                "run_pdm", "initial_state", "pdm_scorecard", "pdm_series",
                                "calibration_bounds", "calibrate_pdm", "suggest_windows"))
    expect_true(all(mine %in% exports), info = basename(f))
  }
  # The walkthrough runs the modules in the order the pipeline does.
  text <- paste(readLines(files[1]), collapse = "\n")
  at <- vapply(c("compare_rain(folder)", "review_rating(folder)", "check_record(folder)",
                 "calibrate_site(folder)", "diagnose_site(folder)", "input_uncertainty(folder)",
                 "postprocess_site(folder)"), function(x) regexpr(x, text, fixed = TRUE)[[1]], 1L)
  expect_false(is.unsorted(at))
  expect_true(all(at > 0))
})

test_that("the rating review checks the record, and fits a candidate where it is called for", {
  code <- rating_code()
  d <- .rating_defaults()
  # The flow record is checked with reach.rate only when stage is given.
  expect_null(d$stage_file)
  expect_true(any(grepl("reach.rate::check_flow_record(record,", code, fixed = TRUE)))
  # The WISKI ID alone is enough for the stage, and the gaugings and ratings may be data frames.
  expect_true(any(grepl('stage_file <- paste0("stage_", flow_station_wiski, ".csv")', code,
                        fixed = TRUE)))
  expect_true(any(grepl("read_or_take(gaugings_file,", code, fixed = TRUE)))
  expect_true(any(grepl("read_or_take(ratings_file,", code, fixed = TRUE)))
  expect_false(any(grepl("here(gaugings_file)", code, fixed = TRUE)))
  expect_true(any(grepl("rating_follow_up.csv", code, fixed = TRUE)))
  # The candidate rating: fitted in the script when the gaugings call for it, at the in-force
  # breakpoints, written up for review, and the balance worked out on its flow.
  expect_identical(d$candidate_rating, "auto")
  expect_true(any(grepl('breakpoint_origin = "existing_rating"', code, fixed = TRUE)))
  expect_true(any(grepl("reach.rate::rating_report(candidate,", code, fixed = TRUE)))
  # Its bootstrap band: the flow bound in the diagnosis, and the refit test in the follow-up.
  expect_identical(d$candidate_boot, 500)
  expect_true(any(grepl("band = band)", code, fixed = TRUE)))
  # The band from reach.rate's rating_uncertainty(): combined where the shared gauging error is
  # given, sampling where not, never assumed; the bootstrap where reach.rate is older.
  expect_null(d$gauging_uncertainty)
  expect_true(any(grepl("rating_uncertainty = if (has_e2) reach.rate::rating_uncertainty", code,
                        fixed = TRUE)))
  expect_true(any(grepl('exists("rating_uncertainty", envir = asNamespace("reach.rate")', code,
                        fixed = TRUE)))
})
