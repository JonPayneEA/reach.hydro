# ============================================================ #
# Tool:         catchment
# Description:  One folder a catchment, one folder a module: new_catchment() sets the folder
#               up; and the helper that places the rain module's files
# Flode Module: standalone; target reach.forcing
# Author:       reach.hydro contributors
# Created:      2026-12-05
# Tier:         1
# Inputs:       A catchment folder
# Outputs:      rain.yml, rating.yml, site.yml, postproc.yml and the data folder
# Dependencies: none
# ============================================================ #

# The rain comparison's downloads and radar extracts, kept between runs so a second run is quick.
.rain_cache_files <- c("gauge_downloads.csv", "radar_extract.csv", "radar_extract_files.txt",
                       "radar_cells.rds", "radar_merge.csv", "radar_merge_key.txt",
                       "radar_ked.csv", "radar_ked_key.txt")

# Where a file of the rain comparison's goes in its output folder: the cache to cache/, every
# other CSV to tables/, every PNG to plots/, the rest at the top. The subfolder is made when
# missing. A cache file left at the top by reach.hydro 0.71 or earlier is moved into cache/, so an
# old folder keeps its downloads and extracts.
.rain_out <- function(folder, name) {
  sub <- ifelse(name %in% .rain_cache_files, "cache",
                ifelse(grepl("\\.csv$", name), "tables",
                       ifelse(grepl("\\.png$", name), "plots", "")))
  path <- ifelse(nzchar(sub), file.path(folder, sub, name), file.path(folder, name))
  for (d in unique(dirname(path[nzchar(sub)]))) {
    dir.create(d, recursive = TRUE, showWarnings = FALSE)
  }
  old <- file.path(folder, name)
  move <- sub == "cache" & file.exists(old) & !file.exists(path)
  if (any(move)) file.rename(old[move], path[move])
  path
}

#' Set up a catchment's folder
#'
#' Makes the folder every module of a catchment works in: `data/` for the inputs, `rain.yml` for
#' the rain comparison ([compare_rain()], the `1_rain` module), `rating.yml` for the rating's
#' review ([review_rating()], `2_rating`), `site.yml` for the calibration ([check_record()],
#' [calibrate_site()], [diagnose_site()] and [input_uncertainty()], `3_checks` to
#' `6_uncertainty`), and `postproc.yml` for the error correction ([postprocess_site()],
#' `7_postprocessing`), each from its template. Each module writes its own numbered folder
#' beside them when it runs, and [reach.utils::catchment_status()] writes `index.md`, which says
#' what has been run and what is out of date. Existing files are never overwritten.
#'
#' A module's folder always has the same shape: `report.html` and `summary.md` (its findings),
#' `handoff.yml` (all a later module reads of it), `settings_used.yml`, `tables/` and `plots/`.
#' `1_rain` adds `series/`, the catchment rain, and `cache/`, the downloads kept between runs.
#'
#' With `practice = TRUE` the folder is ready to run at once, on the practice catchment: two
#' years of hourly made-up data and four gauges, Hill Farm's clock three hours late and Church Green's funnel blocked from October to December 2011. Its rating data
#' are at 15 minutes (`stage.csv`, `flow_15min.csv`, `gaugings.csv` and `ratings.csv`), with
#' the gaugings above 0.8 m up to 12% above the rating in force. `site.yml` is filled in for
#' it, with no rain of its own: it takes the rain `1_rain` recommends.
#'
#' ```r
#' library(flode)
#' new_catchment("My_River", practice = TRUE)
#' review_rating("My_River")         # the rating, into My_River/2_rating
#' compare_rain("My_River")          # the rain comparison, into My_River/1_rain
#' check_record("My_River")          # the record checked, into My_River/3_checks
#' catchment_status("My_River")      # what has been run
#' ```
#'
#' @param folder The catchment's folder; made if it does not exist.
#' @param practice `TRUE` for made-up data and settings, ready to run.
#' @param ... Settings to write into the new files by name, as [set_catchment()] takes them:
#'   `area_km2`, `step_hours`, `period`, `calibration`, `validation`, `effort`,
#'   `flood_response` and any other setting. Saves editing the files for the usual ones.
#' @return The folder, invisibly.
#' @seealso [compare_rain()], [reach.utils::catchment_status()]; `flode::run_catchment()` runs the
#'   modules in order
#' @export
#' @examples
#' folder <- new_catchment(file.path(tempdir(), "My_River"))
#' list.files(folder, recursive = TRUE)
new_catchment <- function(folder, practice = FALSE, ...) {
  .check(is.character(folder) && length(folder) == 1 && nzchar(folder),
         "folder must be the path of one folder")
  .check(isTRUE(practice) || isFALSE(practice), "practice must be TRUE or FALSE")
  made <- .write_rain_site(folder, practice)
  kept <- made$kept
  site_file <- file.path(folder, "site.yml")
  if (file.exists(site_file)) {
    kept <- c(kept, site_file)
  } else {
    writeLines(.catchment_site_yml(practice), site_file)
  }
  rating_file <- file.path(folder, "rating.yml")
  if (file.exists(rating_file)) {
    kept <- c(kept, rating_file)
  } else {
    writeLines(.catchment_rating_yml(practice), rating_file)
  }
  postproc_file <- file.path(folder, "postproc.yml")
  if (file.exists(postproc_file)) {
    kept <- c(kept, postproc_file)
  } else {
    file.copy(system.file("examples", "postproc.yml", package = "reach.hydro"), postproc_file)
  }
  if (practice) kept <- c(kept, .write_rating_practice(file.path(folder, "data")))
  if (length(kept)) {
    message("Kept as they were (new_catchment() never overwrites): ",
            paste(basename(kept), collapse = ", "))
  }
  set_catchment(folder, ...)
  message("Set up ", normalizePath(folder), ". Next:\n",
          if (!practice) {
            paste0("  1. Put the data in ", file.path(folder, "data"),
                   " (README.txt there says what).\n",
                   "  2. Fill in section 1 of rain.yml, and of site.yml to calibrate.\n")
          },
          "  review_rating(\"", folder, "\")\n",
          "  compare_rain(\"", folder, "\")\n",
          "  reach.utils::catchment_status(\"", folder, "\")")
  invisible(folder)
}

# site.yml for a catchment folder: the short template (the settings most people set), with the
# rain taken from 1_rain rather than a file; for practice, filled in for the practice catchment
# of the rain part. The full list, each with its comment, is inst/examples/site.yml.
.catchment_site_yml <- function(practice) {
  template <- readLines(system.file("examples", "site_short.yml", package = "reach.hydro"),
                        warn = FALSE)
  fill <- c("  rain: rain.csv" = paste(
    "  # rain: not given, so the rain comes from 1_rain/handoff.yml beside this file,",
    "once compare_rain() has run"))
  if (practice) {
    fill <- c(fill,
      "  name:" = "  name: Practice Brook          # made-up data from new_catchment()",
      "  gauge:" = "  gauge: \"PRACTICE\"",
      "  area_km2:" = "  area_km2: 60                  # catchment area in square kilometres",
      "  step_hours:" = "  step_hours: 1                 # hourly data",
      "calibration:" = "calibration: [\"2010-10-01\", \"2011-12-31 23:00\"]",
      "validation:" = "validation: [\"2012-01-01\", \"2012-09-28 23:00\"]",
      "effort:" = "effort: quick                    # two years of practice data: a first look",
      "choices:" = "choices: auto")
  }
  for (key in names(fill)) {
    at <- which(startsWith(template, key))
    .check(length(at) == 1, paste("The example settings have changed; cannot fill:", key))
    template[at] <- fill[[key]]
  }
  c(if (practice) {
    c("# Practice settings, made by new_catchment(practice = TRUE): ready to run once",
      "# compare_rain() has written 1_rain. The two years are short, so the calibration and",
      "# validation windows are too; for a real site use whole water years.")
  }, template)
}
