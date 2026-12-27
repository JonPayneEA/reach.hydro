# ============================================================ #
# Tool:         test-rating-handoff
# Description:  The rating in a catchment's folder: rating.yml and the practice rating data that
#               new_catchment() writes, and what site.yml takes from 2_rating. The review itself
#               is reach.rate's
# Flode Module: standalone; target reach.forcing
# Author:       reach.hydro contributors
# Created:      2026-12-05
# Tier:         1
# Inputs:       Temporary folders, made in each test; the practice catchment
# Outputs:      testthat expectations
# Dependencies: testthat, yaml
# ============================================================ #

test_that("the practice rating data follow the rating in force, and the gaugings sit above it", {
  r <- .rating_practice_data()
  # The upper limb's C makes the limbs meet at 0.8 m: C = 8 x 0.7^(1.6 - 1.8) = 8 x 1.07394
  # = 8.5915, to four places.
  expect_identical(r$ratings$C, c(8, 8.5915))
  expect_equal(8 * 0.7^1.6, 8.5915 * 0.7^1.8, tolerance = 1e-4)
  # The flow is the rating in force at the stage: at 0.5 m, 8 x 0.4^1.6 = 1.8467.
  at <- which(r$stage == 0.5)[1]
  expect_equal(r$flow[at], round(8 * 0.4^1.6, 4))
  # 15-minute steps; 40 gaugings, 15 above 0.8 m, the highest below the record's highest stage.
  expect_identical(unique(diff(as.numeric(r$time))), 900)
  expect_identical(nrow(r$gaugings), 40L)
  expect_identical(sum(r$gaugings$Stage > 0.8), 15L)
  expect_lt(max(r$gaugings$Stage), max(r$stage))
  # Below 0.8 m the true rating is the one in force: each gauging is within 4 standard errors
  # (4 x 4%) of it.
  low <- r$gaugings[r$gaugings$Stage <= 0.8, ]
  expect_true(all(abs(log(low$Flow / (8 * (low$Stage - 0.1)^1.6))) < 0.16))
})

# A rating module's hand-off by hand: 15-minute candidate flow 1 to 8 over two hours, one
# flow off the curve, the highest gauging 9 m3/s.
fake_rating_module <- function(catchment, flow = 1:8) {
  module <- file.path(catchment, "2_rating")
  dir.create(file.path(module, "series"), recursive = TRUE, showWarnings = FALSE)
  time <- as.POSIXct("2011-01-01", tz = "UTC") + 900 * (seq_along(flow) - 1)
  data.table::fwrite(data.frame(time = format(time, "%Y-%m-%d %H:%M:%S"), value = flow),
                     file.path(module, "series", "candidate_flow.csv"))
  yaml::write_yaml(list(
    module = module_record("2_rating", "fit a candidate rating", "reach.hydro"),
    step_hours = 0.25,
    record = list(off_curve_share = 0.02, unknown_periods = 0L,
                  revisions = list("2011-06-01 00:00")),
    gauged = list(count = 40L, lowest_stage_m = 0.2, highest_stage_m = 1, highest_m3s = 9),
    candidate = list(fitted = TRUE, flow_file = "series/candidate_flow.csv"),
    rating_band = list(source = "by hand", q = c(1, 10), lower = c(-0.1, -0.2),
                       upper = c(0.1, 0.2)),
    mask = list(list(from = "2011-02-01 00:00", to = "2011-02-02 00:00",
                     reason = "flow off the applied rating")),
    follow_up = list(verdict = "fit a candidate rating", action_needed = TRUE, why = "")),
    file.path(module, "handoff.yml"))
  module
}

test_that("a catchment's site.yml takes the highest gauging, band and mask from 2_rating", {
  folder <- tempfile("catchment-")
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  suppressMessages(new_catchment(folder, practice = TRUE))
  fake_rating_module(folder)
  lines <- readLines(file.path(folder, "site.yml"))
  lines[grep("^  # rain: not given", lines)] <- "  rain: gauge_mill_lane.csv"
  writeLines(lines, file.path(folder, "site.yml"))
  s <- read_site_settings(file.path(folder, "site.yml"))
  expect_identical(s$highest_gauged_m3s, 9)
  expect_true(s$highest_gauged_from_rating)
  expect_identical(s$rating_band$q, c(1, 10))
  expect_identical(s$rating_band_source, "by hand")
  expect_identical(nrow(s$rating_mask), 1L)
  # A highest gauging given in site.yml stands.
  set_catchment(folder, highest_gauged_m3s = 25)   # the short site.yml leaves it out
  s <- read_site_settings(file.path(folder, "site.yml"))
  expect_equal(s$highest_gauged_m3s, 25)
  expect_false(s$highest_gauged_from_rating)
})

test_that("new_catchment() writes rating.yml and the practice rating data", {
  folder <- tempfile("catchment-")
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  expect_message(new_catchment(folder, practice = TRUE), "review_rating")
  expect_true(all(file.exists(file.path(folder, "data", c("stage.csv", "flow_15min.csv",
                                                          "gaugings.csv", "ratings.csv")))))
  s <- yaml::read_yaml(file.path(folder, "rating.yml"))
  expect_identical(s$stage$stage_file, "stage.csv")
  expect_identical(s$files$flow_file, "flow_15min.csv")
  # A second call keeps what is there.
  expect_message(new_catchment(folder, practice = TRUE), "Kept as they were.*rating.yml")
})
