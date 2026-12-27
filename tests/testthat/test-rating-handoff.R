# ============================================================ #
# Tool:         test-rating-handoff
# Description:  What site.yml takes from 2_rating in a catchment's folder. The review itself is
#               reach.rate's
# Flode Module: standalone; target reach.forcing
# Author:       reach.hydro contributors
# Created:      2026-12-05
# Tier:         1
# Inputs:       Temporary folders, made in each test
# Outputs:      testthat expectations
# Dependencies: testthat, yaml
# ============================================================ #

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
  file <- small_site_file(folder, rain = "rain.csv")
  fake_rating_module(folder)
  s <- read_site_settings(file)
  expect_identical(s$highest_gauged_m3s, 9)
  expect_true(s$highest_gauged_from_rating)
  expect_identical(s$rating_band$q, c(1, 10))
  expect_identical(s$rating_band_source, "by hand")
  expect_identical(nrow(s$rating_mask), 1L)
  # A highest gauging given in site.yml stands.
  reach.utils::set_yaml_setting(file, "highest_gauged_m3s", 25)
  s <- read_site_settings(file)
  expect_equal(s$highest_gauged_m3s, 25)
  expect_false(s$highest_gauged_from_rating)
})
