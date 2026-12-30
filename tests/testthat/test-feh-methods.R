# =============================================================================
# reach.hydro — FEH methods test suite
# Description: Unit tests for the FEH L-moments engine, Vol 3 statistical
#              methods. The rainfall-runoff method is in test-fsr-method.R.
# Author:      Forecasting and Warning Team
# Created:     2026-02-23
# =============================================================================

library(testthat)
library(reach.hydro)

# ---- shared fixtures --------------------------------------------------------

set.seed(99)
# Simulate a 40-year AMAX series from a known GLO(xi=80, alpha=25, k=-0.15)
.amax <- rgev_sim(40, xi = 80, alpha = 25, k = -0.15)  # uses GEV sim; close enough
.amax <- pmax(.amax, 10)  # ensure positive

# =============================================================================
# L-MOMENTS ENGINE
# =============================================================================

test_that("sample_lmom returns correct structure", {
  lm <- sample_lmom(c(1, 2, 3, 4, 5, 6, 7, 8))
  expect_named(lm, c("l1", "l2", "l3", "l4", "t2", "t3", "t4", "n"))
  expect_equal(lm$l1, mean(c(1:8)))
  expect_gt(lm$l2, 0)
})

test_that("sample_lmom l2 > 0 for any non-constant series", {
  lm <- sample_lmom(c(10, 20, 15, 30, 25, 18))
  expect_gt(lm$l2, 0)
})

test_that("sample_lmom errors with < 4 values", {
  expect_error(sample_lmom(c(1, 2, 3)), "at least 4")
})

test_that("qglo is inverse of GLO CDF at known points", {
  params <- list(xi = 100, alpha = 30, k = -0.1)
  p <- c(0.5, 0.9, 0.99)
  q <- qglo(p, params)
  expect_equal(qglo(0.5, params), params$xi, tolerance = 1e-6)  # median = xi when k=0; ~xi for small k
  expect_true(all(diff(q) > 0))  # monotone
})

test_that("qgev is monotone in p", {
  params <- list(xi = 50, alpha = 20, k = -0.1)
  p <- seq(0.01, 0.99, by = 0.05)
  q <- qgev(p, params)
  expect_true(all(diff(q) > 0))
})

test_that("lmrd_theoretical returns data.table with expected distributions", {
  dt <- lmrd_theoretical()
  expect_true(data.table::is.data.table(dt))
  expect_true(all(c("GLO", "GEV") %in% dt$dist))
})

# =============================================================================
# FEH VOL 3 — SINGLE-SITE
# =============================================================================

test_that("feh_single_site returns FehStatFit for GLO and GEV", {
  for (d in c("glo", "gev")) {
    fit <- feh_single_site(.amax, dist = d, n_boot = 0L)
    expect_s3_class(fit, "FehStatFit")
    expect_equal(fit$dist, d)
    expect_equal(fit$n_years, length(.amax))
  }
})

test_that("feh_single_site growth curve has correct dimensions", {
  rp  <- c(2, 10, 100, 200)
  fit <- feh_single_site(.amax, return_periods = rp, n_boot = 0L)
  expect_equal(nrow(fit$growth_curve), length(rp))
  expect_true(all(c("return_period_yr", "growth_factor", "flow") %in%
                    names(fit$growth_curve)))
})

test_that("feh_single_site growth factors are monotone in return period", {
  fit <- feh_single_site(.amax, n_boot = 0L)
  expect_true(all(diff(fit$growth_curve$growth_factor) > 0))
})

test_that("feh_single_site growth factor = 1 at return period ~2 yr", {
  fit <- feh_single_site(.amax, return_periods = c(2, 10, 100), n_boot = 0L)
  # T=2 growth factor should be close to 1 (median return period)
  expect_lt(abs(fit$growth_curve$growth_factor[1] - 1), 0.15)
})

test_that("the bounds of the 2-year flood hold the uncertainty of QMED", {
  # The median of n values has a standard deviation of 1 / (2 sqrt(n) f(m)). At a Gumbel's median
  # f(m) = 0.5 log(2) / alpha, so 90% bounds are 2 * 1.645 * alpha / (sqrt(n) log(2)) apart.
  amax <- qgev(ppoints(100), list(xi = 80, alpha = 20, k = 0))
  set.seed(1)
  fit <- feh_single_site(amax, dist = "gumbel", return_periods = 2, n_boot = 2000L)
  width <- fit$growth_curve$ci_hi - fit$growth_curve$ci_lo
  expect_equal(width, 2 * 1.645 * 20 / (10 * log(2)), tolerance = 0.1)
})

test_that("90% bounds hold the true 10-year flood nearly that often", {
  # 100 records of 20 years from a known GLO. Resampling the record held it in about 68.
  par <- list(xi = 100, alpha = 25, k = -0.15)
  truth <- qglo(0.9, par)
  set.seed(1)
  held <- vapply(1:100, function(i) {
    g <- feh_single_site(qglo(runif(20), par), return_periods = 10, n_boot = 200L)$growth_curve
    g$ci_lo <= truth && truth <= g$ci_hi
  }, TRUE)
  expect_gte(sum(held), 78)
})

test_that("feh_single_site bootstrap adds CI columns", {
  fit <- feh_single_site(.amax[1:20], n_boot = 50L, ci_level = 0.90)
  expect_true(all(c("ci_lo", "ci_hi") %in% names(fit$growth_curve)))
  # `flow` is rounded to 3 decimal places, the bounds are not: allow for that rounding.
  expect_true(all(fit$growth_curve$ci_lo <= fit$growth_curve$flow + 1e-3))
  expect_true(all(fit$growth_curve$ci_hi >= fit$growth_curve$flow - 1e-3))
  expect_true(all(fit$growth_curve$ci_lo <= fit$growth_curve$ci_hi))
})

test_that("feh_single_site warns for short record", {
  expect_warning(feh_single_site(.amax[1:8], n_boot = 0L), "< 10 years")
})

test_that("print.FehStatFit runs without error", {
  fit <- feh_single_site(.amax, n_boot = 0L)
  expect_output(print(fit), "FehStatFit")
})

# =============================================================================
# FEH VOL 3 — POOLED
# =============================================================================

# feh_pooled() is deprecated and warns on every call. These tests are about its behaviour, so they
# mute that one warning and keep any other.
quiet_pooled <- function(...) {
  withCallingHandlers(feh_pooled(...), deprecatedWarning = function(w) invokeRestart("muffleWarning"))
}

test_that("feh_pooled is deprecated and says plainly that it is not the FEH pooled method", {
  expect_warning(feh_pooled(donor_list = list(D1 = .amax), subject_qmed = 95, n_boot = 0L),
                 "not the FEH pooled method")
  w <- tryCatch(feh_pooled(donor_list = list(D1 = .amax), subject_qmed = 95, n_boot = 0L),
                deprecatedWarning = function(w) conditionMessage(w))
  expect_match(w, "pooling_group()", fixed = TRUE)
  expect_match(w, "weights each station's L-moment ratios", fixed = TRUE)
})

test_that("feh_pooled returns FehPooledFit with correct structure", {
  set.seed(7)
  donors <- list(
    D1 = rgev_sim(30, xi = 70,  alpha = 20, k = -0.1),
    D2 = rgev_sim(25, xi = 90,  alpha = 28, k = -0.12),
    D3 = rgev_sim(20, xi = 110, alpha = 35, k = -0.08)
  )
  fit <- quiet_pooled(subject_amax = .amax, donor_list = donors,
                      n_boot = 0L)
  expect_s3_class(fit, "FehPooledFit")
  expect_equal(fit$n_donors, 3L)
  expect_gt(fit$pooled_years, 0)
  expect_true(data.table::is.data.table(fit$growth_curve))
})

test_that("feh_pooled errors without subject_amax and subject_qmed", {
  expect_error(quiet_pooled(donor_list = list(D1 = .amax)), "subject_amax or subject_qmed")
})

test_that("feh_pooled accepts direct subject_qmed", {
  donors <- list(D1 = .amax)
  fit <- quiet_pooled(donor_list = donors, subject_qmed = 95, n_boot = 0L)
  expect_equal(fit$subject_qmed, 95)
})

# =============================================================================
# FEH VOL 3 — POT
# =============================================================================

test_that("feh_pot returns FehPotFit", {
  set.seed(5)
  peaks <- sort(rexp(60, rate = 1/50)) + 30
  fit   <- feh_pot(peaks, threshold = 30, n_years = 20, n_boot = 0L)
  expect_s3_class(fit, "FehPotFit")
  expect_gt(fit$lambda, 0)
})

test_that("feh_pot return period flows are monotone", {
  set.seed(5)
  peaks <- sort(rexp(60, rate = 1/50)) + 30
  fit   <- feh_pot(peaks, threshold = 30, n_years = 20,
                   return_periods = c(2, 10, 50, 100), n_boot = 0L)
  expect_true(all(diff(fit$growth_curve$flow) > 0))
})

test_that("feh_pot errors with too few exceedances", {
  expect_error(feh_pot(c(1, 2, 3), threshold = 0, n_years = 5), "fewer than 5")
})

# =============================================================================
# BACKWARD-COMPATIBLE WRAPPERS
# =============================================================================

test_that("fit_gev and fit_glo return FehStatFit", {
  expect_s3_class(fit_gev(.amax), "FehStatFit")
  expect_s3_class(fit_glo(.amax), "FehStatFit")
})

test_that("return_period_flow returns correct number of rows", {
  fit <- fit_glo(.amax)
  rp  <- c(10, 50, 100)
  out <- return_period_flow(fit, return_periods = rp)
  expect_equal(nrow(out), length(rp))
  expect_true(all(diff(out$flow) > 0))
})
