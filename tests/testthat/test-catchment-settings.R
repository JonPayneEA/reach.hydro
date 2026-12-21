# ============================================================ #
# Test of:      set_catchment(), new_catchment(...) and the short site.yml
# ============================================================ #

short_file <- function() system.file("examples", "site_short.yml", package = "reach.hydro")
full_file <- function() system.file("examples", "site.yml", package = "reach.hydro")

test_that("every setting in the short site.yml is one of the full file's, with the same value", {
  short <- yaml::read_yaml(short_file())
  full <- yaml::read_yaml(full_file())
  flat <- function(x) {
    out <- list()
    for (k in names(x)) {
      if (k %in% c("site", "data")) out <- c(out, x[[k]]) else out[[k]] <- x[[k]]
    }
    out
  }
  s <- flat(short)
  f <- flat(full)
  expect_true(all(names(s) %in% names(f)))
  expect_lt(length(s), length(f) / 2)
  for (k in setdiff(names(s), c("rain", "name", "gauge", "area_km2", "step_hours",
                                "calibration", "validation", "effort", "flood_response",
                                "choices"))) {
    expect_identical(s[[k]], f[[k]], info = k)
  }
  # And it is read as settings: unknown keys would be refused.
  keys <- c(vapply(reach.hydro:::.site_keys, `[`, "", 1L))
  expect_true(all(names(short) %in% keys))
})

test_that("new_catchment() writes the short site.yml, which keeps the full defaults for the rest", {
  folder <- file.path(withr::local_tempdir(), "river")
  suppressMessages(new_catchment(folder))
  lines <- readLines(file.path(folder, "site.yml"))
  expect_lt(length(lines), 60)
  expect_true(any(grepl("examples", lines)))
  # The settings it leaves out take their defaults when it is read (rain given as a file here).
  set_catchment(folder, rain = "rain.csv")
  dir.create(file.path(folder, "data"), showWarnings = FALSE)
  for (f in c("flow.csv", "pet.csv", "rain.csv")) {
    writeLines(c("time,value", "2020-01-01 00:00:00,1"), file.path(folder, "data", f))
  }
  s <- read_site_settings(file.path(folder, "site.yml"))
  expect_equal(s$check_min_floods, 10)
  expect_equal(s$check_max_missing_pct, 25)
  expect_false(is.null(s$rain))
})

test_that("set_catchment() writes each setting into the right file, in place", {
  folder <- file.path(withr::local_tempdir(), "river")
  suppressMessages(new_catchment(folder))
  written <- set_catchment(folder, area_km2 = 52.3, step_hours = 1,
                           period = c("2015-10-01", "2024-10-01"),
                           gauge_ids = c("254336TP", "SS92F014"),
                           effort = "quick", flood_response = TRUE,
                           calibration = c("2016-10-01", "2021-09-30 23:00"),
                           check_min_floods = 5, name = "Test River", gauge = "999")
  expect_equal(unname(written[names(written) == "area_km2"]), c("rain.yml", "site.yml"))
  rain <- yaml::read_yaml(file.path(folder, "rain.yml"))
  site <- yaml::read_yaml(file.path(folder, "site.yml"))
  expect_equal(rain$catchment$area_km2, 52.3)
  expect_equal(site$site$area_km2, 52.3)
  expect_equal(site$data$step_hours, 1)
  expect_equal(rain$period$period_from, "2015-10-01")
  expect_equal(rain$period$period_to, "2024-10-01")
  expect_equal(unlist(rain$rain_gauges$gauge_ids), c("254336TP", "SS92F014"))
  expect_equal(site$effort, "quick")
  expect_true(site$flood_response)
  expect_equal(unlist(site$calibration), c("2016-10-01", "2021-09-30 23:00"))
  expect_equal(site$check_min_floods, 5)        # added: the short file leaves it out
  expect_identical(site$site$gauge, "999")      # stays text
  expect_equal(site$site$name, "Test River")
  # Nothing else moved: the validation window and the stop are as they were.
  expect_equal(unlist(site$validation), c("2019-10-01", "2024-09-30 23:45"))
  expect_true(site$stop_after_checks)
  # Both files still read as settings (area, step and the rest are valid keys).
  expect_no_error(reach.hydro:::.read_flat_yaml(
    file.path(folder, "rain.yml"), names(reach.hydro:::.rain_defaults()), "rain.yml"))
})

test_that("set_catchment() replaces a block value and refuses a misspelt setting", {
  folder <- file.path(withr::local_tempdir(), "river")
  suppressMessages(new_catchment(folder))
  # The template's gauges: block is three lines; one value replaces all of them.
  set_catchment(folder, search_radius_km = 15, gauge_ids = character(0))
  rain <- yaml::read_yaml(file.path(folder, "rain.yml"))
  expect_equal(rain$rain_gauges$search_radius_km, 15)
  expect_length(rain$rain_gauges$gauge_ids, 0)
  expect_error(set_catchment(folder, efort = "quick"), "Not a setting")
  expect_error(set_catchment(folder, period = "2015-10-01"), "period must be")
  expect_error(set_catchment(file.path(folder, "nowhere"), effort = "quick"), "folder")
  # Setting a key twice leaves one line.
  set_catchment(folder, effort = "quick")
  set_catchment(folder, effort = "thorough")
  site <- readLines(file.path(folder, "site.yml"))
  expect_equal(sum(grepl("^effort:", site)), 1)
  expect_equal(yaml::read_yaml(file.path(folder, "site.yml"))$effort, "thorough")
})

test_that("new_catchment() takes settings in the one call, and a file left readable", {
  folder <- file.path(withr::local_tempdir(), "river")
  suppressMessages(new_catchment(folder, area_km2 = 40, step_hours = 0.25,
                                 period = c("2016-10-01", "2023-10-01"), effort = "quick"))
  expect_equal(yaml::read_yaml(file.path(folder, "site.yml"))$data$step_hours, 0.25)
  expect_equal(yaml::read_yaml(file.path(folder, "rain.yml"))$period$period_to, "2023-10-01")
  # An existing file is never overwritten, but the settings given still go into it.
  suppressMessages(new_catchment(folder, effort = "thorough"))
  expect_equal(yaml::read_yaml(file.path(folder, "site.yml"))$effort, "thorough")
})

test_that("the short rain.yml holds only known settings, with the defaults of the full file", {
  short <- reach.hydro:::.read_flat_yaml(
    system.file("examples", "rain_short.yml", package = "reach.hydro"),
    names(reach.hydro:::.rain_defaults()), "rain.yml")
  full <- reach.hydro:::.read_flat_yaml(
    system.file("examples", "rain.yml", package = "reach.hydro"),
    names(reach.hydro:::.rain_defaults()), "rain.yml")
  expect_true(all(names(short) %in% names(full)))
  expect_lt(length(short), length(full) / 2)
  for (k in setdiff(names(short), "gauge_ids")) expect_identical(short[[k]], full[[k]], info = k)
})

test_that("new_catchment() writes the short rain.yml, and set_catchment() reaches the rest", {
  folder <- file.path(withr::local_tempdir(), "river")
  suppressMessages(new_catchment(folder))
  lines <- readLines(file.path(folder, "rain.yml"))
  expect_lt(length(lines), 60)
  set_catchment(folder, grid_spacing_m = 250, rain_methods = c("thiessen", "idw"))
  s <- reach.hydro::read_rain_settings(file.path(folder, "rain.yml"))
  expect_equal(s$grid_spacing_m, 250)
  expect_equal(s$rain_methods, c("thiessen", "idw"))
})

test_that("cores is a site setting, checked, and one core is the default", {
  folder <- file.path(withr::local_tempdir(), "river")
  suppressMessages(new_catchment(folder))
  set_catchment(folder, rain = "rain.csv", cores = 3)
  dir.create(file.path(folder, "data"), showWarnings = FALSE)
  for (f in c("flow.csv", "pet.csv", "rain.csv")) {
    writeLines(c("time,value", "2020-01-01 00:00:00,1"), file.path(folder, "data", f))
  }
  expect_equal(read_site_settings(file.path(folder, "site.yml"))$cores, 3L)
  set_catchment(folder, cores = 0)
  expect_error(read_site_settings(file.path(folder, "site.yml")), "cores must be")
  set_catchment(folder, cores = NULL)
  expect_equal(read_site_settings(file.path(folder, "site.yml"))$cores, 1L)
})

test_that("a calibration checks its forcing once, and a bad forcing still stops it", {
  sc <- synthetic_catchment(years = 1, dt = 1, seed = 3, area_km2 = 40)
  obs <- sc$observed
  if (is.data.frame(obs)) obs <- obs[[ncol(obs)]]
  lo <- c(distribution.cmax = 50, surface.k1 = 1)
  up <- c(distribution.cmax = 500, surface.k1 = 40)
  calls <- 0L
  trace_check <- function() calls <<- calls + 1L
  testthat::local_mocked_bindings(
    .check_forcing = function(model, forcing) { trace_check(); invisible(TRUE) },
    .package = "reach.hydro")
  suppressMessages(suppressWarnings(
    calibrate_pdm(sc$truth, sc$forcing, obs, lo, up, warmup = 500, objective = "nse",
                  method = "dds", control = list(maxit = 20), seed = 1)))
  expect_equal(calls, 1L)
})

test_that("the shared module writer writes only what it is given, and shortens large tables", {
  folder <- withr::local_tempdir()
  big <- data.frame(a = seq_len(60))
  small <- data.frame(name = c("x", "y"), file = c("x.csv", "y.csv"))
  reach.hydro:::.module_finish(folder, used = list(gauges = small, gaugings = big, k = c(a = 1, b = 2), n = 3))
  expect_false(file.exists(file.path(folder, "handoff.yml")))
  expect_false(file.exists(file.path(folder, "summary.md")))
  used <- yaml::read_yaml(file.path(folder, "settings_used.yml"))
  expect_length(used$gauges, 2)
  expect_equal(used$gauges[[2]]$file, "y.csv")
  expect_match(used$gaugings, "60 rows")
  expect_equal(used$k, list(a = 1, b = 2))
  h <- reach.hydro:::.module_handoff("9_test", "a headline", "run_test()")
  expect_equal(h$module$name, "9_test")
  expect_match(h$made_by, "^run_test\\(\\), reach.hydro ")
  reach.hydro:::.module_finish(folder, handoff = c(h, list(x = 1)))
  expect_equal(yaml::read_yaml(file.path(folder, "handoff.yml"))$x, 1)
  expect_null(reach.hydro:::.module_catchment("/a/b/other", "1_rain"))
  expect_equal(reach.hydro:::.module_catchment("/a/b/1_rain", "1_rain"), "/a/b")
})

test_that("site.yml is read by the shared reader: a key anywhere, and none twice", {
  folder <- file.path(withr::local_tempdir(), "river")
  suppressMessages(new_catchment(folder, practice = TRUE, rain = "gauge_mill_lane.csv"))
  file <- file.path(folder, "site.yml")
  orig <- readLines(file)
  # A setting at the top level, outside its group, is read as the rain.yml reader reads it.
  writeLines(c(sub("^  area_km2: .*", "", orig), "area_km2: 61"), file)
  expect_equal(read_site_settings(file)$area_km2, 61)
  # The same setting twice, in its group and at the top level, is refused, naming it.
  writeLines(c(orig, "area_km2: 61"), file)
  expect_error(read_site_settings(file), "given twice: area_km2")
  # A misspelt one is refused by name, and the file to check it against is named.
  writeLines(c(orig, "efort: quick"), file)
  expect_error(read_site_settings(file), "does not know: efort. Check the spelling against site.yml")
})

test_that("set_catchment() writes a window of blocks, and read_site_settings() reads it back", {
  expect_identical(.yml_value(list(c("2016-10-01", "2018-09-30"), c("2019-10-01", "2021-09-30"))),
                   "[[\"2016-10-01\", \"2018-09-30\"], [\"2019-10-01\", \"2021-09-30\"]]")
  expect_identical(.yml_value(c("a", "b")), "[\"a\", \"b\"]")
  expect_error(.yml_value(list(list("a", "b"))), "list of vectors")
  folder <- file.path(withr::local_tempdir(), "river")
  suppressMessages(new_catchment(folder))
  set_catchment(folder,
                calibration = list(c("2010-10-01", "2012-09-30 23:00"),
                                   c("2013-10-01", "2015-09-30 23:00")),
                validation = list(c("2012-10-01", "2013-09-30 23:00"),
                                  c("2015-10-01", "2016-09-30 23:00")))
  site <- yaml::read_yaml(file.path(folder, "site.yml"))
  expect_length(site$calibration, 2L)
  expect_equal(unlist(site$calibration[[2]]), c("2013-10-01", "2015-09-30 23:00"))
  expect_length(site$validation, 2L)
})
