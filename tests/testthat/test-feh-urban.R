# The urban adjustment, checked against Examples 9.1 and 9.2 of the FEH Volume 3 (Reed and
# Robson, 1999). The equations were read from the printed page: equations 18.1, 18.2 and 18.4.

test_that("the coefficient file is verified and usable", {
  expect_true(feh_sources()$usable[feh_sources()$id == "urban_adjustment_1999"])
})

test_that("Example 9.1 reproduces: the Tawd at Skelmersdale", {
  # URBEXT is 1.1 x 0.159 = 0.175 and SPRHOST is 23.2
  expect_reproduces_source(round(1 + 0.615 * 0.175 * (70 / 23.2 - 1), 2), 1.22, "Example 9.1, PRUAF")
  uaf <- urban_adjustment_factor(0.175, 23.2)
  expect_reproduces_source(round(uaf, 2), 1.39, "Example 9.1, UAF")
  rural <- flood_estimate("QMED", 4.45, "m3/s", feh_provenance("example", "FEH 1999"))
  expect_reproduces_source(round(qmed_urban(rural, 0.175, 23.2)@value, 2), 6.19, "Example 9.1, QMED")
  x <- urban_adjust_growth(2.92, 50, uaf)
  expect_reproduces_source(round(x, 2), 2.46, "Example 9.1, urban growth factor")
  expect_reproduces_source(round(6.19 * round(x, 2), 1), 15.2, "Example 9.1, 50-year flood")
})

test_that("Example 9.2 reproduces for 1977, and its printed 2000 step is an arithmetic slip", {
  expect_reproduces_source(round(urban_adjustment_factor(0.186, 37.2), 2), 1.27, "Example 9.2, 1977")
  # The book prints PRUAF = 1.15 at URBEXT 0.212 and SPRHOST 37.2, then UAF 1.35 and QMED 4.73.
  # Equation 18.2 gives 1 + 0.615 x 0.212 x (70 / 37.2 - 1) = 1.115, which gives UAF 1.31. The
  # printed 1.15 carries into the 1.35 (1.15 x 1.212^0.83 = 1.349). The same equation reproduces
  # Example 9.1 and the 1977 step, so the code follows the equation, not the slip.
  pruaf <- 1 + 0.615 * 0.212 * (70 / 37.2 - 1)
  expect_equal(round(pruaf, 3), 1.115)
  expect_equal(round(urban_adjustment_factor(0.212, 37.2), 2), 1.31)
  expect_equal(round(1.15 * 1.212^0.83, 2), 1.35)
})

test_that("the growth adjustment has the properties the text states", {
  uaf <- urban_adjustment_factor(0.3, 30)
  expect_equal(urban_adjust_growth(1, 2, uaf), 1)
  expect_equal(urban_adjust_growth(3.3, 1000, uaf), 3.3 / uaf)
  g <- urban_adjust_growth(rep(2, 4), c(2, 10, 100, 1000), uaf)
  expect_true(all(diff(g) <= 0))
})

test_that("a rural site is left alone", {
  expect_equal(urban_adjustment_factor(0, 40), 1)
})

test_that("the factor is vectorised over sites", {
  f <- urban_adjustment_factor(c(0.1, 0.2), c(30, 40))
  expect_equal(f, c(urban_adjustment_factor(0.1, 30), urban_adjustment_factor(0.2, 40)))
})

test_that("a more permeable catchment is raised more, as the text says", {
  expect_gt(urban_adjustment_factor(0.2, 15), urban_adjustment_factor(0.2, 60))
})

test_that("the estimate says what it does not cover", {
  rural <- qmed_cds(catchment_descriptors(AREA = 20, SAAR = 700, FARL = 1, BFIHOST = 0.5))
  u <- qmed_urban(rural, 0.175, 23.2)
  expect_setequal(u@provenance$sources, c("qmed_cds_2008", "urban_adjustment_1999"))
  w <- paste(u@provenance$warnings, collapse = " ")
  expect_match(w, "2008 equation")
  expect_match(w, "No interval")
  expect_match(w, "must be the urban extent")
  expect_length(u@lower, 0L)
  low <- qmed_urban(rural, 0.03, 23.2)
  expect_match(paste(low@provenance$warnings, collapse = " "), "least urban catchment")
  expect_match(paste(qmed_urban(rural, 0.01, 23.2)@provenance$warnings, collapse = " "),
               "calls a catchment urbanised")
})

test_that("other generations and bad inputs fail clearly", {
  expect_error(urban_adjustment_factor(0.2, 30, generation = "2006"), "Not implemented")
  expect_error(urban_adjustment_factor(1.2, 30), "urbext")
  expect_error(urban_adjustment_factor(0.2, 0), "sprhost")
  expect_error(urban_adjustment_factor(c(0.1, 0.2, 0.3), c(30, 40)), "same length")
  uaf <- urban_adjustment_factor(0.2, 30)
  expect_error(urban_adjust_growth(2, 1.5, uaf), "2 to 1000")
  expect_error(urban_adjust_growth(2, 1500, uaf), "2 to 1000")
  expect_error(urban_adjust_growth(2, 10, c(1.1, 1.2)), "uaf")
  expect_error(qmed_urban(10, 0.2, 30), "qmed_rural")
})
