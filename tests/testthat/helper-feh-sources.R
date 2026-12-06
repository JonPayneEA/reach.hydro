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

# A small made-up folder in the layout of the NRFA Peak Flow Dataset: a manifest with checksums,
# and a .cd3 and .am file for each station. The numbers are invented for the tests.
make_nrfa_fixture <- function(stations = NULL, release = "Peak Flow Dataset 0.0.0 (made up)") {
  dir <- tempfile("nrfa")
  dir.create(file.path(dir, "suitable-for-pooling"), recursive = TRUE)
  dir.create(file.path(dir, "suitable-for-qmed"))
  if (is.null(stations)) {
    stations <- list(
      list(id = 1001, name = "Alpha", where = "Upstream", dir = "suitable-for-pooling",
           qmed = "YES", pooling = "YES", area = 40.5, saar = 900, rmed = 11.2, urbloc = "0.200",
           am = c("1971-03-25 00:45:00Z, 67.6, 3.5", "1972-11-25 21:00:00Z, 88.4, 3.7",
                  "1976-10-01 01:00:00Z, 90.1, 3.8", "1976-10-16 11:45:00Z, 203.7, 4.7")),
      list(id = 1002, name = "Beta", where = "Downstream", dir = "suitable-for-qmed",
           qmed = "YES", pooling = "NO", area = 85, saar = 1100, rmed = 12.4, urbloc = "-9999",
           am = c("1980-01-02 10:00:00Z, 30, 1.0", "1981-02-03 11:00:00Z, 41, 1.2")))
  }
  for (s in stations) {
    stem <- file.path(dir, s$dir, sprintf("%06d-%s", s$id, tolower(s$name)))
    writeLines(c("[FILE FORMAT]", "TYPE,CD3", "VERSION,3.0", "[END]", "[STATION NUMBER]",
                 sprintf("  %d", s$id), "[END]", "[CDS DETAILS]", paste0("NAME,", s$name),
                 paste0("LOCATION,", s$where), "NOMINAL AREA,  1.00", "[END]", "[DESCRIPTORS]",
                 "IHDTM NGR,GB     ,300000,400000", "CENTROID NGR,GB,301000,402000",
                 sprintf("DTM AREA,  %s", s$area), "ALTBAR, 100", "BFIHOST,0.4", "FARL,0.95",
                 "FPEXT,0.05", sprintf("RMED-1H,  %s", s$rmed), sprintf("SAAR,%s", s$saar),
                 "URBEXT2000,0.01", paste0("URBLOC2000,", s$urbloc), "[END]", "[SUITABILITY]",
                 paste0("QMED,", s$qmed), paste0("POOLING,", s$pooling), "[END]", "[COMMENTS]",
                 "STATION,Made up.", "[END]"), paste0(stem, ".cd3"))
    writeLines(c("[STATION NUMBER]", as.character(s$id), "[END]", "[AM Details]",
                 "Year Type,Water Year,Oct", "[END]", "[AM Rejected]", "1975,1975", "[END]",
                 "[AM Values]", s$am, "[END]"), paste0(stem, ".am"))
  }
  nrfa_write_manifest(dir, release)
  dir
}

nrfa_write_manifest <- function(dir, release = "Peak Flow Dataset 0.0.0 (made up)") {
  files <- list.files(dir, pattern = "\\.(cd3|am)$", recursive = TRUE)
  sums <- unname(tools::md5sum(file.path(dir, files)))
  writeLines(c('<?xml version="1.0" encoding="utf-8"?>',
               sprintf('<manifest xmlns="x" name="%s" released="2026-01-02T03:04:05+00:00" version="0.0.0">',
                       release),
               sprintf('<station number="1"><file checksum="%s">%s</file></station>', sums, files),
               "</manifest>"), file.path(dir, "manifest.xml"))
}
