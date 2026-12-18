# ============================================================ #
# Tool:         rain_site
# Description:  The rain part of a catchment's folder: the settings, rain.yml, and a data
#               folder; or, for practice, a made-up catchment ready to run, with a gauge whose
#               clock is wrong for the comparison to find
# Flode Module: standalone; target reach.forcing
# Author:       reach.hydro contributors
# Created:      2026-11-30
# Tier:         1
# Inputs:       A folder path
# Outputs:      rain.yml and the data folder; with practice = TRUE, the data
# Dependencies: stats, utils
# ============================================================ #

# rain.yml and the data folder, for new_catchment(): the settings file's
# path, and the files kept because they were there already.
.write_rain_site <- function(folder, practice) {
  data_dir <- file.path(folder, "data")
  dir.create(data_dir, recursive = TRUE, showWarnings = FALSE)
  settings_file <- file.path(folder, "rain.yml")
  kept <- character(0)
  write_new <- function(path, lines) {
    if (file.exists(path)) kept <<- c(kept, path) else writeLines(lines, path)
  }
  # The short form: the full list of settings, with their comments, is examples/rain.yml.
  template <- readLines(system.file("examples", "rain_short.yml", package = "reach.hydro"),
                        warn = FALSE)
  if (practice) {
    site <- .rain_practice_data()
    stamp <- format(site$time, "%Y-%m-%d %H:%M:%S", tz = "UTC")
    series <- function(name, value) {
      write_new(file.path(data_dir, name),
                c("time,value", paste(stamp, format(round(value, 4), trim = TRUE), sep = ",")))
    }
    series("flow.csv", site$flow)
    series("pet.csv", site$pet)
    for (k in seq_len(nrow(site$gauges))) series(site$gauges$file[k], site$rain[[k]])
    write_new(file.path(data_dir, "boundary.csv"),
              c("x,y", paste(site$boundary$x, site$boundary$y, sep = ",")))
    gauge_lines <- sprintf("    - {name: %s, file: %s, x: %d, y: %d}", site$gauges$name,
                           site$gauges$file, site$gauges$x, site$gauges$y)
    fill <- list(
      "  area_km2:" = "  area_km2: 60              # made up: a 60 km2 square",
      "  step_hours:" = "  step_hours: 1             # hourly data",
      "  catchment_boundary:" = "  catchment_boundary: boundary.csv",
      "  period_from:" = sprintf("  period_from: \"%s\"", format(min(site$time), "%Y-%m-%d")),
      "  period_to:" = sprintf("  period_to: \"%s\"", format(max(site$time), "%Y-%m-%d")),
      "  gauge_source:" = "  gauge_source: files",
      "  gauges:" = c("  gauges:", gauge_lines))
    for (key in names(fill)) {
      at <- which(startsWith(template, key))
      .check(length(at) == 1, paste("The example settings have changed; cannot fill:", key))
      # The example's own entries under gauges give way.
      drop <- if (key == "  gauges:") {
        seq(at + 1, length.out = sum(cumprod(startsWith(template[-seq_len(at)], "    - "))))
      }
      template <- c(template[seq_len(at - 1)], fill[[key]],
                    template[setdiff(seq(at + 1, length(template)), drop)])
    }
    template <- c("# Practice settings, made by new_catchment(practice = TRUE): ready to run.",
                  "# The data are made up. On purpose, Hill Farm's clock is three hours late and",
                  "# Church Green's funnel is blocked from October to December 2011.",
                  template, "", "# The averages built (the default is all that the inputs allow).",
                  "rain_methods: [thiessen, equal, idw, multiquadric]")
  } else {
    write_new(file.path(data_dir, "README.txt"), c(
      "Put the catchment's data here, then fill in section 1 of ../rain.yml.",
      "",
      "Each series is a CSV file of two columns, a date-time and a value, with a header row,",
      "such as",
      "  time,value",
      "  2015-10-01 00:00:00,0.2",
      "Times in UTC, at the start of each step. reach.hydro finds the columns and the date format.",
      "",
      "  flow.csv       river flow, m3/s",
      "  pet.csv        potential evaporation, mm per step",
      "  catchment.shp  the boundary (with its .dbf, .shx and .prj), or a CSV of x and y",
      "",
      "The rain gauges are downloaded from the EA Hydrology API by default (rain.yml says how),",
      "or given as files of your own, one a gauge, mm per step."))
  }
  write_new(settings_file, template)
  list(file = settings_file, kept = kept)
}

# The practice catchment's data: two years of hourly rain, PET and flow from
# synthetic_catchment() over a 60 km2 square (8 km by 7.5 km, on British National Grid), and
# four gauges, each catching the rain with its own error; Hill Farm's three hours late, and
# Church Green's funnel blocked from October to December 2011.
.rain_practice_data <- function(seed = 1) {
  river <- synthetic_catchment(years = 2, dt = 1, seed = seed, area_km2 = 60)
  rain <- river$forcing$rain
  boundary <- data.frame(x = c(400000, 408000, 408000, 400000),
                         y = c(200000, 200000, 207500, 207500))
  gauges <- data.frame(name = c("mill_lane", "church_green", "hill_farm", "west_moor"),
                       file = c("gauge_mill_lane.csv", "gauge_church_green.csv",
                                "gauge_hill_farm.csv", "gauge_west_moor.csv"),
                       x = c(402000L, 406000L, 404000L, 398000L),
                       y = c(202000L, 202500L, 205500L, 204000L))
  old <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv())
  on.exit(if (!is.null(old)) assign(".Random.seed", old, envir = globalenv()), add = TRUE)
  set.seed(seed + 1)
  caught <- lapply(seq_len(nrow(gauges)), function(k) {
    rain * stats::rlnorm(length(rain), 0, 0.15)
  })
  # Hill Farm's logger keeps a clock three hours late: each step's rain is stamped three hours
  # after it fell.
  caught[[3]] <- c(rep(0, 3), utils::head(caught[[3]], -3))
  # Church Green's funnel blocks for the autumn of 2011: it records nothing, though rain falls.
  time <- river$forcing$time
  blocked <- time >= as.POSIXct("2011-10-01", tz = "UTC") &
    time < as.POSIXct("2012-01-01", tz = "UTC")
  caught[[2]][blocked] <- 0
  list(time = river$forcing$time, flow = river$observed, pet = river$forcing$pet,
       rain = caught, gauges = gauges, boundary = boundary)
}
