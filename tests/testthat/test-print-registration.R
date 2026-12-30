test_that("no object named print shadows base print in the namespace", {
  expect_false(exists("print", envir = asNamespace("reach.hydro"), inherits = FALSE))
})

test_that("every print method named in NAMESPACE is registered", {
  ns_file <- system.file("NAMESPACE", package = "reach.hydro")
  skip_if(!nzchar(ns_file), "NAMESPACE not installed")
  lines <- grep("^S3method\\(print,", readLines(ns_file), value = TRUE)
  cls <- sub("^S3method\\(print,(.*)\\)$", "\\1", lines)
  found <- vapply(cls, function(k) !is.null(utils::getS3method("print", k, optional = TRUE)),
                  logical(1))
  expect_true(all(found), info = paste(cls[!found], collapse = ", "))
})

test_that("an S7 feh object prints through its method", {
  d <- CatchmentDescriptors(values = c(area = 10), site = list(name = "Test"))
  out <- utils::capture.output(print(d))
  expect_match(out[1], "Catchment descriptors for Test")
})

test_that("autoplot is imported, which S7 before 1.0 needs to install the package", {
  # S7 0.2 looks the generic up from inside this package; without the import, installing stops.
  expect_true(exists("autoplot", envir = parent.env(asNamespace("reach.hydro")), inherits = FALSE))
})
