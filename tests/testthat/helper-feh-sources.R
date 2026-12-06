# Helpers for verifying the FEH methods against their sources.

# A result must reproduce a figure printed in a source document. The failure message names the
# source, so a mismatch reads as "does not reproduce Table 4.2" and not as a bare number.
expect_reproduces_source <- function(actual, expected, source, tolerance = 1e-6) {
  testthat::expect_equal(
    actual, expected, tolerance = tolerance,
    label = paste0("the result (", source, ")"),
    expected.label = paste0("the figure printed in ", source)
  )
}

# A second, optional check against UKFE, run as a black box and only when it is installed. It is
# never declared as a dependency, and no UKFE code is copied, because UKFE is GPL-3. Where we
# differ from UKFE on purpose, the test says so and says why.
skip_if_no_ukfe <- function() {
  testthat::skip_if_not(requireNamespace("UKFE", quietly = TRUE), "UKFE is not installed")
}
ukfe <- function(name) getExportedValue("UKFE", name)

fixture_feh_dir <- function() testthat::test_path("fixtures", "feh")
