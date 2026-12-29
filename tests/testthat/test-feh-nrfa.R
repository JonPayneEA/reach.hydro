# The NRFA Peak Flow Dataset reader, tested on made-up files in the archive's layout. A test
# against a real download runs only when REACH_NRFA_DIR names an unzipped copy.

test_that("a station set is read with descriptors, positions and the release", {
  dir <- make_nrfa_fixture()
  s <- read_nrfa_peak_flows(dir, "qmed")
  expect_s3_class(s, "reach.hydro::GaugedStations")
  expect_identical(s@stations$id, c("1001", "1002"))
  expect_identical(s@stations$name, c("Alpha at Upstream", "Beta at Downstream"))
  expect_match(s@release, "Peak Flow Dataset 0.0.0 (made up), released 2026-01-02", fixed = TRUE)
  expect_equal(s@stations$AREA, c(40.5, 85))
  expect_equal(s@stations$centroid_easting, c(301000, 301000))
  expect_equal(s@stations$outlet_northing, c(400000, 400000))
  expect_identical(s@stations$pooling_suitable, c(TRUE, FALSE))
})

test_that("RMED-1H is read as RMED1H, and -9999 as missing", {
  s <- read_nrfa_peak_flows(make_nrfa_fixture(), "qmed")
  expect_equal(s@stations$RMED1H, c(11.2, 12.4))
  expect_equal(s@stations$URBLOC2000, c(0.2, NA))
})

test_that("suitability selects the stations", {
  dir <- make_nrfa_fixture()
  expect_identical(read_nrfa_peak_flows(dir, "pooling")@stations$id, "1001")
  expect_identical(read_nrfa_peak_flows(dir, "qmed")@stations$id, c("1001", "1002"))
  expect_identical(read_nrfa_peak_flows(dir, "all")@stations$id, c("1001", "1002"))
})

test_that("peaks are labelled by water year, with the day starting at 09:00", {
  s <- read_nrfa_peak_flows(make_nrfa_fixture(), "pooling")
  a <- s@amax[["1001"]]
  # 1971-03 is water year 1970 (1970/71), 1972-11 is 1972, and a peak at 01:00 on 1976-10-01 is
  # still in the water year that ended the day before, so it is 1975 and not 1976. The file lists
  # 1975 as rejected, so its 90.1 goes, and 1976 stays.
  expect_identical(names(a), c("1970", "1972", "1976"))
  expect_equal(unname(a), c(67.6, 88.4, 203.7))
  expect_identical(unname(record_length(s)), 3L)
})

test_that("rejected years are recorded, not used", {
  s <- read_nrfa_peak_flows(make_nrfa_fixture(), "pooling")
  expect_identical(s@stations$rejected_years, "1975")
  expect_false("1975" %in% names(s@amax[["1001"]]))
})

test_that("a corrupt or unlisted file is refused, and verify = FALSE accepts it", {
  dir <- make_nrfa_fixture()
  am <- list.files(dir, pattern = "1001.*\\.am$", recursive = TRUE, full.names = TRUE)
  cat("1990-01-01 00:00:00Z, 1, 1\n", file = am, append = TRUE)
  # The appended line follows [END], so the values are unchanged and only the checksum differs.
  expect_error(read_nrfa_peak_flows(dir, "qmed"), "Checksum does not match.*001")
  expect_no_error(read_nrfa_peak_flows(dir, "qmed", verify = FALSE))
  dir2 <- make_nrfa_fixture()
  writeLines(readLines(file.path(dir2, "manifest.xml"))[-3], file.path(dir2, "manifest.xml"))
  expect_error(read_nrfa_peak_flows(dir2, "qmed"), "not listed in the manifest")
})

test_that("a missing manifest or folder is named", {
  expect_error(read_nrfa_peak_flows(tempfile()), "No folder, zip file")
  d <- tempfile()
  dir.create(d)
  expect_error(read_nrfa_peak_flows(d), "manifest.xml")
})

test_that("two peaks in one water year, and other year types, are refused", {
  dir <- make_nrfa_fixture(list(list(id = 2001, name = "Gamma", where = "X",
                                     dir = "suitable-for-pooling", qmed = "YES", pooling = "YES",
                                     area = 10, saar = 800, rmed = 10, urbloc = "0.1",
                                     am = c("1990-11-01 12:00:00Z, 5, 1", "1991-02-01 12:00:00Z, 6, 1"))))
  expect_error(read_nrfa_peak_flows(dir, "pooling"), "two peaks in water year 1990")
  dir <- make_nrfa_fixture()
  am <- list.files(dir, pattern = "\\.am$", recursive = TRUE, full.names = TRUE)[1]
  writeLines(sub("Water Year,Oct", "Calendar Year", readLines(am)), am)
  nrfa_write_manifest(dir)
  expect_error(read_nrfa_peak_flows(dir, "qmed"), "not by water year")
})

test_that("a descriptor outside its range stops the read, or is blanked with a warning", {
  stations <- list(list(id = 3001, name = "Delta", where = "Y", dir = "suitable-for-pooling",
                        qmed = "YES", pooling = "YES", area = 10, saar = 800, rmed = 10,
                        urbloc = "-9.999", am = c("1990-01-01 12:00:00Z, 5, 1")))
  dir <- make_nrfa_fixture(stations)
  expect_error(read_nrfa_peak_flows(dir, "pooling"), "3001.*URBLOC2000")
  expect_warning(s <- read_nrfa_peak_flows(dir, "pooling", invalid = "na"), "3001 URBLOC2000")
  expect_true(is.na(s@stations$URBLOC2000))
})

test_that("a station from the reader feeds station_descriptors", {
  s <- read_nrfa_peak_flows(make_nrfa_fixture(), "pooling")
  d <- station_descriptors(s, "1001")
  expect_equal(d@values[["AREA"]], 40.5)
  expect_equal(d@values[["FPEXT"]], 0.05)
  expect_match(d@site$source, "Peak Flow Dataset")
})

test_that("a real download reads, and agrees with the archive's own amax.csv", {
  dir <- Sys.getenv("REACH_NRFA_DIR")
  skip_if(!nzchar(dir) || !file.exists(file.path(dir, "amax.csv")),
          "REACH_NRFA_DIR does not name an unzipped Peak Flow Dataset")
  s <- suppressWarnings(read_nrfa_peak_flows(dir, "all", invalid = "na"))
  expect_gt(nrow(s@stations), 900L)
  a <- utils::read.csv(file.path(dir, "amax.csv"), check.names = FALSE, colClasses = "character")
  f <- a[a$item == "flow", ]
  years <- names(f)[8:ncol(f)]
  for (i in seq_len(nrow(f))) {
    id <- as.character(as.integer(f$id[i]))
    if (!id %in% names(s@amax)) next
    v <- suppressWarnings(as.numeric(unlist(f[i, 8:ncol(f)])))
    ref <- stats::setNames(v[!is.na(v)], years[!is.na(v)])
    mine <- s@amax[[id]]
    expect_setequal(names(mine), names(ref))
    expect_equal(unname(mine), unname(ref[names(mine)]))
  }
})

# ---- zip and https sources: nothing is kept ----------------------------------------------------

zip_fixture <- function() {
  dir <- make_nrfa_fixture()
  zipfile <- tempfile(fileext = ".zip")
  old <- setwd(dir); on.exit(setwd(old))
  utils::zip(zipfile, files = list.files(".", recursive = TRUE), flags = "-q")
  zipfile
}

test_that("a zip file reads as the folder does, and leaves nothing behind", {
  zipfile <- zip_fixture()
  before <- list.files(tempdir(), pattern = "^reach_nrfa_")
  s <- read_nrfa_peak_flows(zipfile, "qmed")
  expect_identical(s@stations$id, c("1001", "1002"))
  expect_identical(list.files(tempdir(), pattern = "^reach_nrfa_"), before)
})

test_that("an https address is downloaded, verified against the manifest and deleted", {
  zipfile <- zip_fixture()
  got <- NULL
  testthat::local_mocked_bindings(.nrfa_io_download = function(url, dest_dir) {
    got <<- url
    dir.create(dest_dir, recursive = TRUE)
    utils::unzip(zipfile, exdir = dest_dir)
    dest_dir
  })
  s <- read_nrfa_peak_flows("https://example.invalid/peakflow.zip", "qmed")
  expect_identical(got, "https://example.invalid/peakflow.zip")
  expect_identical(s@stations$id, c("1001", "1002"))
})

test_that("a failed download, a non-https address and a missing path are named", {
  testthat::local_mocked_bindings(.nrfa_io_download = function(url, dest_dir) stop("offline"))
  expect_error(read_nrfa_peak_flows("https://example.invalid/x.zip"), "Could not download")
  expect_error(read_nrfa_peak_flows("http://example.invalid/x.zip"), "Only https")
  expect_error(read_nrfa_peak_flows(file.path(tempdir(), "nope.zip")), "No folder, zip file")
})

test_that("a corrupt file in a zip fails the checksum, and a zip with no manifest is refused", {
  dir <- make_nrfa_fixture()
  am <- list.files(dir, pattern = "\\.am$", recursive = TRUE, full.names = TRUE)[1]
  writeLines(c(readLines(am), "1999-01-01 12:00:00Z, 1, 1"), am)
  zipfile <- tempfile(fileext = ".zip")
  old <- setwd(dir); on.exit(setwd(old))
  utils::zip(zipfile, files = list.files(".", recursive = TRUE), flags = "-q")
  expect_error(read_nrfa_peak_flows(zipfile, "qmed"), "Checksum")
  empty <- tempfile(fileext = ".zip")
  writeLines("x", file.path(dir, "readme.txt"))
  utils::zip(empty, files = "readme.txt", flags = "-q")
  expect_error(read_nrfa_peak_flows(empty, "qmed"), "No manifest.xml inside")
})
