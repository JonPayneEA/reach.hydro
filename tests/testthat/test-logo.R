# The startup logo is drawn in plain ASCII and sized to fit an 80-column console. These tests keep
# it that way: a stray non-ASCII character or a long line would garble it on some consoles.

test_that("the logo is plain ASCII and fits an 80-column console", {
  logo <- .reach_logo("0.77.0")
  expect_true(all(!is.na(iconv(logo, "UTF-8", "ASCII"))))
  expect_lte(max(nchar(logo)), 70L)
  expect_true(any(grepl("reach.hydro", logo, fixed = TRUE)))
  expect_true(any(grepl("Engineering use", logo, fixed = TRUE)))
  expect_true(any(grepl("Operational approval not established", logo, fixed = TRUE)))
})

test_that("the version sits in the river and never changes its shape", {
  # The river is the first eight lines; the fact sheet below it shows the version in full.
  shape <- nchar(.reach_logo("0.77.0")[1:8])
  for (v in c("0.77.0", "0.78.12", "10.77.10", "0.77.0.9000", "1.0.0-rc1")) {
    logo <- .reach_logo(v)
    expect_identical(nchar(logo[1:8]), shape)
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

test_that("the fact sheet counts what the package holds, so it cannot drift", {
  panel <- .reach_panel("1.2.3")
  has <- function(x) any(grepl(x, panel, fixed = TRUE))
  expect_true(has("Version         1.2.3"))
  expect_true(has(paste0("Soil          ", length(.dist_registry()), " distributions")))
  expect_true(has(paste0("Recharge      ", length(.recharge_registry()), " schemes")))
  expect_true(has(paste0("Routing       ", length(.route_registry()), " schemes")))
  expect_true(has(paste0("Presets       ", length(pdm_presets()), " configurations")))
  expect_true(has("Try             pdm_presets()"))
  # Every preset and every component named by a count is real, so none of the counts is zero.
  expect_true(all(c(length(.dist_registry()), length(.recharge_registry()),
                    length(.route_registry()), length(pdm_presets())) > 0L))
})

test_that("the fact sheet shows a development version in full", {
  expect_true(any(grepl("0.77.0.9000", .reach_panel("0.77.0.9000"), fixed = TRUE)))
})
