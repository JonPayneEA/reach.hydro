# ============================================================ #
# Tool:         test_rating_band
# Description:  The candidate rating's band: the dry steps, its label and shares, and the hand-off's
# Flode Module: standalone; target reach.forcing
# Author:       reach.hydro contributors
# Created:      2026-12-26
# Tier:         1
# Inputs:       Values worked out by hand
# Outputs:      testthat expectations
# Dependencies: testthat
# ============================================================ #

# Guards: the dry steps, the band's label and its shares, by hand
test_that("where the balance fails: the pure steps", {
  # A two-step window: sums NA, 0, 1, 1, 0, 0, so dry at steps 2, 5 and 6.
  expect_identical(.rain_dry_steps(c(0, 0, 1, 0, 0, 0), step_hours = 1, dry_hours = 2,
                                   dry_rain_mm = 0.5),
                   c(FALSE, TRUE, FALSE, FALSE, TRUE, TRUE))
  expect_identical(.rain_band_label("combined", 0.03),
                   "sampling and a shared gauging error of 3%")
  expect_identical(.rain_band_label(NULL), "none")
  # Stages 1 and 2 held 1 and 3 steps; median flows 1 and 2, so the record's volume is 7.
  # Lower: 0.9 + 3 x 1.8 = 6.3, a share of -0.1; upper: 1.2 + 3 x 2.2 = 7.8, 7.8 / 7 - 1.
  lims <- data.frame(lower = c(0.9, 1.8), median = c(1, 2), upper = c(1.2, 2.2))
  b <- .rain_band_summary(c(1, 2), c(1, 3), lims, with_stage = TRUE, in_force_cms = c(1, 2),
                          gauged = c(1, 1.5))
  expect_equal(b$share, c(-0.1, 7.8 / 7 - 1))
  # Only stage 1 lies within the gauged range: its weight is 1 step x 1 m3/s.
  expect_equal(b$band$stage_m, 1)
  expect_equal(b$band$weight, 1)
  expect_null(.rain_band_summary(c(1, 2), c(1, 3), lims, with_stage = FALSE)$share)
})

# Guards: the hand-off's rating band, by hand
test_that("the hand-off's band", {
  # Band shares: 9 and 11 about 10 give -0.1 and 0.1; a lower above the median is held at 0;
  # a median of 0 and a repeated flow are dropped; the flows come out in order.
  curve <- data.frame(median_cms = c(20, 10, 0, 10), lower_cms = c(21, 9, 0, 8),
                      upper_cms = c(24, 11, 1, 12))
  b <- .rain_handoff_band(curve, "sampling")
  expect_equal(b$band$q, c(10, 20))
  expect_equal(b$band$lower, c(-0.1, 0))
  expect_equal(b$band$upper, c(0.1, 0.2))
  expect_match(b$source, "95% band from the gaugings \\(sampling\\)")
  # A hundred flows thinned to fifty.
  many <- data.frame(median_cms = 1:100, lower_cms = 0.9 * (1:100), upper_cms = 1.1 * (1:100))
  expect_identical(nrow(.rain_handoff_band(many, "x")$band), 50L)
  expect_null(.rain_handoff_band(NULL, "x")$band)
})
