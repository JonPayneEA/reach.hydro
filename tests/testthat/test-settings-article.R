# ============================================================ #
# Tool:         test-settings-article
# Description:  The article "Settings files" names every key the readers take, so a key
#               added to rain.yml, site.yml, postproc.yml or basin.yml cannot go undocumented
#               there
# Flode Module: standalone; target reach.forcing
# Author:       reach.hydro contributors
# Created:      2026-11-30
# Modified:     2026-11-30 - First version
# Tier:         1
# Inputs:       vignettes/settings-files.Rmd (inst/doc once built); the readers' key lists
# Outputs:      None
# Dependencies: testthat
# ============================================================ #

settings_article <- function() {
  candidates <- c(test_path("..", "..", "vignettes", "settings-files.Rmd"),
                  system.file("doc", "settings-files.Rmd", package = "reach.hydro"))
  found <- candidates[nzchar(candidates) & file.exists(candidates)]
  if (!length(found)) skip("the article's source is not here")
  paste(readLines(found[1], warn = FALSE), collapse = "\n")
}

# Keys not named in backticks in the article.
unnamed <- function(keys, text) keys[!vapply(keys, function(k) grepl(paste0("`", k, "`"), text,
                                                                     fixed = TRUE), logical(1))]

test_that("the article names every key rain.yml takes", {
  text <- settings_article()
  expect_identical(unnamed(reach.forcing::rain_setting_names(), text), character(0))
})

test_that("the article names every key postproc.yml takes", {
  text <- settings_article()
  expect_identical(unnamed(names(reach.hydro:::.postproc_defaults()), text), character(0))
})

test_that("the article names every key site.yml takes, by its name in the file", {
  text <- settings_article()
  keys <- unique(vapply(reach.hydro:::.site_keys, function(w) w[length(w)], ""))
  # 49 settings, each named once in .site_keys (cores the 48th; the three check_ limits the 35th to 37th, the
  # flow quality codes and the flagged-rise limit the 38th to 41st, the rain's the 42nd to 45th,
  # flood_response the 46th, listed after effort, and events_report the 47th;
  # performance_standards the 49th, listed after thresholds).
  expect_length(keys, 49L)
  expect_identical(unnamed(keys, text), character(0))
})

test_that("the article names every key the batch reads from basin.yml", {
  text <- settings_article()
  # The keys the batch's functions read from a basin's settings (meta$key and m$key), less the
  # two it adds itself (folder, scoring), and the scoring keys it passes on.
  ns <- asNamespace("reach.hydro")
  code <- unlist(lapply(grep("^\\.(batch|basin)_", ls(ns, all.names = TRUE), value = TRUE),
                        function(f) deparse(get(f, envir = ns))))
  read <- unique(sub(".*\\$", "", unlist(regmatches(code, gregexpr("\\b(m|meta)\\$[a-z_0-9]+",
                                                                   code)))))
  keys <- union(setdiff(read, c("folder", "scoring")), reach.hydro:::.basin_scoring_keys)
  # The two required keys are among them, so the search found the batch's reads.
  expect_true(all(c("area_km2", "calibration") %in% keys))
  expect_identical(unnamed(keys, text), character(0))
})
