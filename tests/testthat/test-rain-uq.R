# The prototype runoff-ratio uncertainty (R/rain_uq.R). Skipped without reach.uq.

rain_uq_data <- function(n = 400) {
  set.seed(3)
  rain <- pmax(0, stats::rnorm(n, 0.1, 0.4))
  list(rain = rain, flow = 5 + 3 * as.numeric(stats::filter(rain, rep(1 / 8, 8), sides = 1, circular = TRUE)))
}

test_that(".rain_uq_fns() is NULL without reach.uq and a named list with it", {
  skip_if_not_installed("reach.uq")
  f <- .rain_uq_fns()
  expect_true(all(c("uq_rainfall", "uq_ratio", "uq_standard") %in% names(f)))
  expect_true(all(vapply(f, is.function, TRUE)))
})

test_that("shared errors reach the ratio as their relative sizes add in quadrature", {
  skip_if_not_installed("reach.uq")
  d <- rain_uq_data()
  r <- .rain_runoff_uq(d$rain, d$flow, area_km2 = 100, rain_rel = 0.05, rating_rel = 0.10,
                       uq = .rain_uq_fns())
  expect_equal(r$u_rating, 0.10 * r$ratio, tolerance = 1e-6)
  expect_equal(r$u_rain, 0.05 * r$ratio, tolerance = 1e-6)
  expect_equal(r$u, sqrt(r$u_rain^2 + r$u_rating^2), tolerance = 1e-6)
})

test_that("a shared error does not average away with more steps", {
  skip_if_not_installed("reach.uq")
  d <- rain_uq_data(800)
  rel <- function(k) {
    r <- .rain_runoff_uq(d$rain[1:k], d$flow[1:k], 100, rating_rel = 0.10, rain_rel = 0,
                         uq = .rain_uq_fns())
    r$u / r$ratio
  }
  expect_equal(rel(100), rel(800), tolerance = 1e-6)
})

test_that("known-exact inputs give no uncertainty, and unpaired steps are dropped", {
  skip_if_not_installed("reach.uq")
  d <- rain_uq_data()
  d$rain[5] <- NA
  d$flow[9] <- NA
  r <- .rain_runoff_uq(d$rain, d$flow, 100, rain_rel = 0, rating_rel = 0, uq = .rain_uq_fns())
  expect_identical(r$n, length(d$rain) - 2L)
  expect_equal(r$u, 0)
})

test_that("it refuses without reach.uq, mismatched lengths and a bad area", {
  d <- rain_uq_data(10)
  expect_error(.rain_runoff_uq(d$rain, d$flow, 100, uq = NULL), "reach.uq is needed")
  skip_if_not_installed("reach.uq")
  expect_error(.rain_runoff_uq(d$rain[-1], d$flow, 100, uq = .rain_uq_fns()), "same length")
  expect_error(.rain_runoff_uq(d$rain, d$flow, 0, uq = .rain_uq_fns()), "area_km2")
  expect_error(.rain_runoff_uq(rep(NA_real_, 10), d$flow, 100, uq = .rain_uq_fns()), "No step")
})
