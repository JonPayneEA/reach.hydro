# The practice site the module tests run on: six years of hourly synthetic data, two single
# rain gauges and a site.yml filled in for them, with the true parameters in data/truth.csv.
# It was new_site(practice = TRUE) in the package; the tests keep it, as the calibration tests
# are tuned to this data. Returns the path of site.yml.
new_practice_site <- function(folder) {
  data_dir <- file.path(folder, "data")
  dir.create(data_dir, recursive = TRUE, showWarnings = FALSE)
  settings_file <- file.path(folder, "site.yml")
  kept <- character(0)
  write_new <- function(path, lines) {
    if (file.exists(path)) {
      kept <<- c(kept, path)
    } else {
      writeLines(lines, path)
    }
  }
  template <- readLines(system.file("examples", "site.yml", package = "reach.hydro"), warn = FALSE)
  river <- synthetic_catchment(
    years = 6, dt = 1, seed = 1, area_km2 = 60, highest_gauged_m3s = 25,
    storms = data.frame(time = c("2013-01-10", "2015-12-05"), depth_mm = c(90, 110),
                        duration_h = c(36, 30)))
  stamp <- format(river$forcing$time, "%Y-%m-%d %H:%M:%S", tz = "UTC")
  series <- function(name, value) {
    write_new(file.path(data_dir, name),
              c("time,value", paste(stamp, format(round(value, 4), trim = TRUE), sep = ",")))
  }
  series("flow.csv", river$observed)
  series("pet.csv", river$forcing$pet)
  series("rain.csv", river$forcing$rain)
  # Two gauges, each catching the catchment rain with its own error; gauge B's clock is an
  # hour slow, so its rain arrives an hour late.
  set.seed(2)
  rain <- river$forcing$rain
  series("gauge_a.csv", rain * stats::rlnorm(length(rain), 0, 0.2))
  series("gauge_b.csv", c(0, utils::head(rain, -1)) * stats::rlnorm(length(rain), 0, 0.2))
  paths <- calibration_bounds(river$truth)$path
  write_new(file.path(data_dir, "truth.csv"),
            c("parameter,value",
              paste(paths, vapply(paths, function(p) {
                format(signif(as.numeric(.path_get(river$truth, p)), 4))
              }, ""), sep = ",")))
  # Each line of the example that starts with a key gets the practice value.
  fill <- c(
    "  name:" = "  name: Practice Brook          # made-up data from synthetic_catchment()",
    "  gauge:" = "  gauge: \"PRACTICE\"",
    "  area_km2:" = "  area_km2: 60                  # catchment area in square kilometres",
    "  step_hours:" = "  step_hours: 1                 # hourly data",
    "  # rain_gauges:" = "  rain_gauges:",
    "  #   Gauge A:" = "    Gauge A: gauge_a.csv",
    "  #   Gauge B:" = "    Gauge B: gauge_b.csv",
    "calibration:" = "calibration: [\"2011-10-01\", \"2014-09-30 23:00\"]",
    "validation:" = "validation: [\"2014-10-01\", \"2016-09-28 23:00\"]",
    "highest_gauged_m3s:" = "highest_gauged_m3s: 25          # the highest flow ever gauged")
  for (key in names(fill)) {
    at <- which(startsWith(template, key))
    .check(length(at) == 1, paste("The example settings have changed; cannot fill:", key))
    template[at] <- fill[[key]]
  }
  template <- c("# Practice settings, made by the tests' practice site: ready to run.",
                "# data/truth.csv holds the true parameters, to compare with the calibration.",
                template)
  write_new(settings_file, template)
  invisible(settings_file)
}

# A small catchment folder: a site.yml of the few settings every site needs, hourly, and data
# files of one row, enough for the settings to be read. With no `rain` the file gives none, so it
# looks for 1_rain beside it. Returns the path of site.yml.
small_site_file <- function(folder, rain = NULL) {
  dir.create(file.path(folder, "data"), recursive = TRUE, showWarnings = FALSE)
  for (f in c("flow.csv", "pet.csv", "rain.csv")) {
    writeLines(c("time,value", "2010-10-01 00:00:00,1"), file.path(folder, "data", f))
  }
  file <- file.path(folder, "site.yml")
  writeLines(c("site:", "  name: Small Brook", "  area_km2: 60",
               "data:", "  folder: data", "  step_hours: 1", "  flow: flow.csv", "  pet: pet.csv",
               if (!is.null(rain)) paste0("  rain: ", rain),
               "calibration: ['2010-10-01', '2011-12-31 23:00']",
               "validation: ['2012-01-01', '2012-09-28 23:00']"), file)
  file
}
