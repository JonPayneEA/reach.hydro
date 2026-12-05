# =============================================================================
# Tool:        Legacy reach.hydro PDM HydroData tests (retired at the pdmS7 import)
# Description: The two reach.io tests that call the original pdm(), moved here
#              unchanged from test-reach-io-compat.R. tools/import-pdms7.sh
#              deletes this file. HydroData dispatch for the pdmS7 entry points
#              is the follow-up to the import.
# =============================================================================

library(testthat)
library(reach.hydro)

# =============================================================================
# pdm() — HydroData input errors without reach.io
# =============================================================================

test_that("pdm() errors when only one of rain/pet is HydroData", {
  skip_if(requireNamespace("reach.io", quietly = TRUE),
          "reach.io installed; error path differs")
  mock_rain <- .make_mock_hydrodata("Rainfall_Daily")
  plain_pet <- rep(2, 100)
  # .is_hydrodata will return FALSE (reach.io absent) so this passes through
  # to the length check — just ensure no crash
  expect_error(pdm(mock_rain, plain_pet, params = pdm_params()))
})

test_that("pdm() accepts HydroData objects end-to-end", {
  skip_if_not_installed()
  set.seed(1)
  rain <- .make_mock_hydrodata("Rainfall_Daily", n = 200L)
  pet  <- .make_mock_hydrodata("Flow_Daily",     n = 200L)
  rain$readings[, value := pmax(0, rnorm(200, 3, 2))]
  pet$readings[,  value := pmax(0, rnorm(200, 2, 0.3))]
  p   <- pdm_params(dist = "pareto", cmax = 300)
  res <- pdm(rain, pet, params = p)
  expect_s3_class(res, "ReachHydroResult")
  expect_equal(nrow(res), 200L)
})

