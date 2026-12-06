# The foundations of the catchment-descriptor methods: descriptors, stations, estimates,
# provenance, and the registry that refuses an unverified coefficient.

# ---- Catchment descriptors ---------------------------------------------------------------

test_that("descriptors are built from values, a list, a data frame or dots", {
  a <- catchment_descriptors(AREA = 36.7, SAAR = 1250)
  b <- catchment_descriptors(c(AREA = 36.7, SAAR = 1250))
  c <- catchment_descriptors(list(AREA = 36.7, SAAR = 1250))
  d <- catchment_descriptors(data.frame(AREA = 36.7, SAAR = 1250))
  expect_identical(a@values, b@values)
  expect_identical(a@values, c@values)
  expect_identical(a@values, d@values)
})

test_that("descriptor names are matched without case or hyphens", {
  x <- catchment_descriptors(`rmed-1h` = 12, rmed1d = 38, area = 10)
  expect_setequal(names(x@values), c("RMED1H", "RMED1D", "AREA"))
})

test_that("every problem is reported together, by name", {
  e <- expect_error(
    catchment_descriptors(AREA = -3, BFIHOST = 1.4, SAAR = NA_real_, AREA_X = 1),
    "not valid")
  msg <- conditionMessage(e)
  expect_match(msg, "AREA is -3", fixed = TRUE)
  expect_match(msg, "BFIHOST is 1.4", fixed = TRUE)
  expect_match(msg, "SAAR is missing", fixed = TRUE)
  expect_match(msg, "AREAX", fixed = TRUE)
})

test_that("a misspelt descriptor is refused unless unknown names are allowed", {
  expect_error(catchment_descriptors(AREA = 10, SARR = 900), "SARR")
  x <- catchment_descriptors(AREA = 10, MYDESC = 0.1, allow_unknown = TRUE)
  expect_true("MYDESC" %in% names(x@values))
})

test_that("a strict bound excludes zero and a loose bound allows it", {
  expect_error(catchment_descriptors(AREA = 0), "AREA")
  expect_no_error(catchment_descriptors(AREA = 5, BFIHOST = 0, URBEXT2000 = 0))
})

test_that("duplicated descriptors and bad site keys are reported", {
  expect_error(catchment_descriptors(AREA = 1, area = 2), "more than once")
  expect_error(catchment_descriptors(AREA = 1, site = list(colour = "red")), "colour")
  expect_error(catchment_descriptors(), "No descriptors")
  expect_error(catchment_descriptors(AREA = "big"), "AREA")
})

test_that("descriptors print with units and the site", {
  x <- catchment_descriptors(AREA = 36.7, SAAR = 1250,
                             site = list(id = "12345", name = "Example"))
  out <- capture.output(print(x))
  expect_match(out[1], "Example (12345)", fixed = TRUE)
  expect_true(any(grepl("km2", out)))
})

test_that("the catalogue is complete and consistent", {
  cat <- descriptor_catalogue()
  expect_false(anyDuplicated(cat$name) > 0)
  expect_true(all(cat$lower <= cat$upper))
  expect_true(all(c("AREA", "SAAR", "BFIHOST", "FARL", "URBEXT2000") %in% cat$name))
})

# ---- Gauged stations ---------------------------------------------------------------------

stations_fixture <- function() {
  list(
    stations = data.frame(id = c("A", "B", "C"), name = c("Alpha", "Beta", "Gamma"),
                          AREA = c(40, 85, 12), SAAR = c(900, 1100, NA),
                          BFIHOST = c(0.4, 0.5, 0.6)),
    amax = list(A = c(12, 18, 9, 22, 15), B = c(30, 41, 28, 55, 36, 33), C = c(3, 4, 2.5)))
}

test_that("stations are built and described", {
  s <- stations_fixture()
  gs <- gauged_stations(s$stations, s$amax, release = "test release")
  expect_identical(unname(record_length(gs)), c(5L, 6L, 3L))
  expect_identical(names(record_length(gs)), c("A", "B", "C"))
  out <- capture.output(print(gs))
  expect_match(out[1], "3 stations, 14 station-years", fixed = TRUE)
  expect_match(out[2], "test release", fixed = TRUE)
})

test_that("annual maxima may be a long data frame", {
  s <- stations_fixture()
  long <- data.frame(id = rep(c("A", "B", "C"), c(5, 6, 3)), year = c(1:5, 1:6, 1:3),
                     flow = unlist(s$amax))
  gs <- gauged_stations(s$stations, long)
  expect_identical(unname(gs@amax$A), s$amax$A)
  expect_identical(names(gs@amax$A), as.character(1:5))
})

test_that("a station table with problems reports them all", {
  s <- stations_fixture()
  s$stations$id[2] <- "A"
  s$stations$BFIHOST[3] <- 2
  s$amax$C <- c(1, NA, 3)
  s$amax$Z <- c(1, 2)
  e <- expect_error(gauged_stations(s$stations, s$amax), "not valid")
  msg <- conditionMessage(e)
  expect_match(msg, "more than once")
  expect_match(msg, "BFIHOST is 2")
  expect_match(msg, "not in the table")
})

test_that("stations without annual maxima are named", {
  s <- stations_fixture()
  s$amax$B <- NULL
  expect_error(gauged_stations(s$stations, s$amax), "No annual maxima for: B")
})

test_that("a station's descriptors come back as a descriptor object", {
  s <- stations_fixture()
  gs <- gauged_stations(s$stations, s$amax, release = "test release")
  cds <- station_descriptors(gs, "A")
  expect_s3_class(cds, "reach.hydro::CatchmentDescriptors")
  expect_equal(cds@values[["AREA"]], 40)
  expect_identical(cds@site$name, "Alpha")
  expect_identical(cds@site$source, "test release")
  # A missing descriptor is left out, not made up.
  expect_false("SAAR" %in% names(station_descriptors(gs, "C")@values))
  expect_error(station_descriptors(gs, "nope"), "identifier")
})

# ---- Provenance --------------------------------------------------------------------------

test_that("provenance records steps, warnings and a checksum of the inputs", {
  p <- feh_provenance("m", "g", inputs = list(AREA = 36.7), seed = 42L)
  q <- feh_provenance("m", "g", inputs = list(AREA = 36.7))
  r <- feh_provenance("m", "g", inputs = list(AREA = 36.8))
  expect_identical(p$inputs_md5, q$inputs_md5)
  expect_false(identical(p$inputs_md5, r$inputs_md5))
  p <- feh_warning(feh_step(p, "scale", "urban", value = 1.1), "few donors")
  expect_length(p$steps, 1L)
  expect_identical(p$warnings, "few donors")
  out <- capture.output(print(p))
  expect_true(any(grepl("Seed: 42", out, fixed = TRUE)))
  expect_true(any(grepl("Warning: few donors", out, fixed = TRUE)))
})

test_that("provenance writes to YAML and reads back exactly", {
  p <- feh_step(feh_provenance("m", "g", inputs = list(a = 1), sources = "s1", seed = 7L),
                "s", "because", value = 1 / 3)
  p <- feh_warning(p, "careful")
  path <- tempfile(fileext = ".yml")
  expect_identical(write_provenance(p, path), path)
  back <- read_provenance(path)
  expect_s3_class(back, "feh_provenance")
  expect_identical(back$steps[[1]]$value, 1 / 3)
  expect_identical(back$inputs_md5, p$inputs_md5)
  expect_identical(back$warnings, "careful")
  expect_identical(back$sources, "s1")
})

test_that("a provenance file with code in it is refused", {
  path <- tempfile(fileext = ".yml")
  writeLines(c("method: !expr system('id')", "generation: g", "inputs_md5: x"), path)
  expect_error(read_provenance(path), "!expr")
  writeLines("a: 1", path)
  expect_error(read_provenance(path), "not a provenance record")
})

# ---- Estimates ---------------------------------------------------------------------------

test_that("an estimate carries its interval and provenance", {
  p <- feh_provenance("QMED", "test")
  e <- flood_estimate("QMED", c(10, 20), "m3/s", p, lower = c(7, 14), upper = c(14, 28),
                      level = 0.95)
  expect_equal(e@value, c(10, 20))
  out <- capture.output(print(e))
  expect_match(out[2], "95% interval 7 to 14", fixed = TRUE)
  expect_true(any(grepl("Provenance: QMED", out, fixed = TRUE)))
})

test_that("an estimate refuses an inconsistent interval or missing provenance", {
  p <- feh_provenance("m", "g")
  expect_error(flood_estimate("q", 10, "m3/s", p, lower = 12, upper = 14, level = 0.9),
               "inside its interval")
  expect_error(flood_estimate("q", 10, "m3/s", p, lower = 8, upper = 6, level = 0.9),
               "lower at or below upper")
  expect_error(flood_estimate("q", 10, "m3/s", p, lower = 8, upper = 12), "level")
  expect_error(flood_estimate("q", 10, "m3/s", p, lower = 8), "both ends")
  expect_error(flood_estimate("q", 10, "m3/s", list()), "provenance")
  expect_no_error(flood_estimate("q", 10, "m3/s", p))
})

# ---- The registry of verified coefficients -----------------------------------------------

test_that("the package ships no coefficient that is not usable", {
  s <- feh_sources()
  expect_true(all(s$usable))
})

test_that("a complete, verified file loads with its source", {
  x <- .feh_coef("fixture_good", dir = fixture_feh_dir())
  expect_equal(x$values$a, 1.5)
  expect_identical(x$source$verified_by, "test")
  expect_match(x$source$citation, "Fixture")
})

test_that("an unverified or incomplete file is refused, never used on a guess", {
  expect_error(.feh_coef("fixture_unverified", dir = fixture_feh_dir()),
               "Not implemented.*not been verified")
  e <- expect_error(.feh_coef("fixture_incomplete", dir = fixture_feh_dir()),
                    "Not implemented")
  expect_match(conditionMessage(e), "location")
  expect_match(conditionMessage(e), "worked_example")
})

test_that("a coefficient that does not exist says the method needs its source", {
  expect_error(.feh_coef("qmed_nothing", dir = fixture_feh_dir()), "needs its source document")
  expect_error(.feh_coef("anything"), "Not implemented")
})

test_that("feh_sources lists every file and whether it is usable", {
  s <- feh_sources(fixture_feh_dir())
  expect_setequal(s$id, c("fixture_good", "fixture_unverified", "fixture_incomplete"))
  expect_identical(s$usable[s$id == "fixture_good"], TRUE)
  expect_false(s$usable[s$id == "fixture_unverified"])
  expect_match(s$problems[s$id == "fixture_incomplete"], "missing")
  expect_identical(nrow(feh_sources(tempfile())), 0L)
})

test_that("a coefficient file with code in it is refused", {
  d <- tempfile()
  dir.create(d)
  writeLines(c("id: evil", "values: !expr system('id')"), file.path(d, "evil.yml"))
  expect_error(.feh_coef("evil", dir = d), "not been verified")
})

test_that("the source helper names the source when a figure does not reproduce", {
  expect_reproduces_source(1.00000001, 1, "Table 1")
  expect_error(expect_reproduces_source(1.1, 1, "Table 1"), "Table 1")
})

test_that("the 2025 descriptor vintages are known, and kept apart from the originals", {
  cat <- descriptor_catalogue()
  newer <- c("SAAR9120", "FARL2015", "URBEXT2015", "BFIHOST19", "BFIHOST19SCALED", "SAAR6190")
  expect_true(all(newer %in% cat$name))
  expect_no_error(catchment_descriptors(AREA = 10, SAAR9120 = 900, FARL2015 = 0.98,
                                        URBEXT2015 = 0.05, BFIHOST19SCALED = 0.5))
  expect_error(catchment_descriptors(AREA = 10, URBEXT2015 = 1.2), "URBEXT2015")
})

test_that("QMED from descriptors says when only a different vintage was given", {
  newer <- data.frame(AREA = 150, SAAR9120 = 600, FARL2015 = 0.99, BFIHOST19 = 0.5)
  msg <- tryCatch(qmed_cds(newer), error = conditionMessage)
  expect_match(msg, "SAAR9120 is the 1991 to 2020 average", fixed = TRUE)
  expect_match(msg, "FARL2015 is a different quantity", fixed = TRUE)
  expect_match(msg, "BFIHOST19 and BFIHOST19SCALED are different", fixed = TRUE)
  expect_match(msg, "No conversion is made", fixed = TRUE)
  same <- data.frame(AREA = 150, SAAR6190 = 600, FARL = 0.99, BFIHOST = 0.5)
  expect_match(tryCatch(qmed_cds(same), error = conditionMessage), "rename it to SAAR", fixed = TRUE)
})
