# The startup logo is drawn in plain ASCII and sized to fit an 80-column console. These tests keep
# it that way: a stray non-ASCII character or a long line would garble it on some consoles.

test_that("the logo is plain ASCII and fits an 80-column console", {
  logo <- .reach_logo("0.77.0")
  expect_true(all(!is.na(iconv(logo, "UTF-8", "ASCII"))))
  expect_lte(max(nchar(logo)), 70L)
  expect_true(any(grepl("reach.hydro", logo, fixed = TRUE)))
  expect_true(any(grepl("Forecasting and Warning Team", logo, fixed = TRUE)))
  expect_true(any(grepl("Moore 2007", logo, fixed = TRUE)))
})

test_that("the version sits in the river and never changes its shape", {
  shape <- nchar(.reach_logo("0.77.0"))
  for (v in c("0.77.0", "0.78.12", "10.77.10", "0.77.0.9000", "1.0.0-rc1")) {
    logo <- .reach_logo(v)
    expect_identical(nchar(logo), shape)
    expect_true(any(grepl(sub("^([0-9]+[.][0-9]+[.][0-9]+).*$", "\\1", v), logo, fixed = TRUE)))
  }
  # A development version shows its release number only.
  expect_false(any(grepl("9000", .reach_logo("0.77.0.9000"), fixed = TRUE)))
})

test_that("a version object works as well as a string", {
  expect_identical(.reach_logo(package_version("0.77.0")), .reach_logo("0.77.0"))
})

test_that("a script gets the one-line message, not the logo", {
  expect_false(interactive())
  expect_message(.onAttach(NULL, "reach.hydro"), "PDM flood forecasting")
  msg <- tryCatch(.onAttach(NULL, "reach.hydro"), message = function(m) conditionMessage(m))
  expect_false(grepl("\n.*\n", trimws(msg)))
})
