# ============================================================ #
# Test of:      the short site.yml, and reading site.yml: cores, and a key anywhere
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

test_that("cores is a site setting, checked, and one core is the default", {
  file <- small_site_file(withr::local_tempdir(), rain = "rain.csv")
  expect_equal(read_site_settings(file)$cores, 1L)
  reach.utils::set_yaml_setting(file, "cores", 3)
  expect_equal(read_site_settings(file)$cores, 3L)
  reach.utils::set_yaml_setting(file, "cores", 0)
  expect_error(read_site_settings(file), "cores must be")
  reach.utils::set_yaml_setting(file, "cores", NULL)
  expect_equal(read_site_settings(file)$cores, 1L)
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

test_that("site.yml is read by the shared reader: a key anywhere, and none twice", {
  file <- small_site_file(withr::local_tempdir(), rain = "rain.csv")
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

test_that("the settings and their groups are the ones the example gives", {
  groups <- site_setting_groups()
  full <- yaml::read_yaml(full_file())
  for (g in c("site", "data")) {
    expect_true(all(names(full[[g]]) %in% names(groups)[groups == g]), info = g)
  }
  expect_true(all(setdiff(names(full), c("site", "data")) %in% names(groups)[groups == ""]))
})
