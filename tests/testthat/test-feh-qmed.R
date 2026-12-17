# QMED from catchment descriptors and the donor adjustment, checked against the worked example in
# Science Report SC050050 (Kjeldsen, Jones and Bayliss, 2008): Tables 4.6, 5.2 and 5.3.

subject_cds <- function() {
  catchment_descriptors(AREA = 150.95, SAAR = 578, FARL = 0.994, BFIHOST = 0.496)
}

# Table 5.2 (descriptors) and Table 5.3 (observed QMED, model QMED, distance, weight, results).
donors <- data.frame(
  id = c("37016", "37017", "37010", "37008", "37020", "38004", "33057"),
  AREA = c(63.77, 140.38, 247.09, 189.65, 132.9, 136.65, 122.39),
  SAAR = c(588, 579, 572, 584, 588, 625, 643),
  FARL = c(0.997, 0.994, 0.992, 0.985, 0.982, 0.999, 0.991),
  BFIHOST = c(0.404, 0.493, 0.477, 0.492, 0.468, 0.469, 0.524),
  obs = c(8.9, 13.8, 11.3, 14.8, 13.5, 12.1, 7.6),
  model = c(7.1, 10.2, 16.5, 13.1, 10.5, 13.8, 11.2),
  dist = c(15.9, 1.6, 8.5, 18.7, 14.0, 44.8, 88.9),
  a = c(0.33, 0.69, 0.40, 0.32, 0.35, 0.19, 0.08),
  feh = c(13.4, 14.5, 7.3, 12.0, 13.6, 9.4, 7.2),
  new = c(11.5, 13.2, 9.2, 11.1, 11.6, 10.4, 10.3),
  stringsAsFactors = FALSE
)

test_that("the shipped 2008 coefficients are verified and usable", {
  s <- feh_sources()
  expect_true(all(c("qmed_cds_2008", "qmed_donor_2008") %in% s$id))
  expect_true(all(s$usable))
})

test_that("QMED from descriptors reproduces the subject site in Table 4.6", {
  e <- qmed_cds(subject_cds(), level = 0.68)
  expect_reproduces_source(round(e@value, 1), 10.7, "Table 4.6")
  # The report divides and multiplies its rounded QMED of 10.7, so an interval end can differ from
  # the unrounded calculation by 0.1.
  expect_reproduces_source(e@lower, 7.5, "Table 4.6, 68% lower", tolerance = 0.1 / 7.5)
  expect_reproduces_source(e@upper, 15.3, "Table 4.6, 68% upper", tolerance = 0.1 / 15.3)
  e95 <- qmed_cds(subject_cds(), level = 0.95)
  expect_reproduces_source(e95@lower, 5.2, "Table 4.6, 95% lower", tolerance = 0.1 / 5.2)
  expect_reproduces_source(e95@upper, 21.8, "Table 4.6, 95% upper", tolerance = 0.1 / 21.8)
})

test_that("QMED from descriptors reproduces every donor's model QMED in Table 5.3", {
  got <- qmed_cds(donors[, c("AREA", "SAAR", "FARL", "BFIHOST")])@value
  expect_reproduces_source(round(got, 1), donors$model, "Table 5.3, Model QMEDcds")
})

test_that("equation 8.1 as printed agrees with the table-4.5 form to its rounding", {
  printed <- 8.3062 * 150.95^0.8510 * 0.1536^(1000 / 578) * 0.994^3.4451 * 0.0460^(0.496^2)
  expect_equal(qmed_cds(subject_cds())@value, printed, tolerance = 1e-3)
})

test_that("the donor adjustment reproduces Table 5.3 for all seven donors", {
  subject <- qmed_cds(subject_cds())
  for (i in seq_len(nrow(donors))) {
    d <- donors[i, ]
    donor <- qmed_cds(catchment_descriptors(AREA = d$AREA, SAAR = d$SAAR, FARL = d$FARL,
                                            BFIHOST = d$BFIHOST))
    new <- qmed_donor_adjust(subject, d$obs, donor, d$dist)
    old <- qmed_donor_adjust(subject, d$obs, donor, d$dist, scheme = "feh")
    expect_reproduces_source(round(new@value, 1), d$new, paste("Table 5.3, new scheme,", d$id))
    # The report works from unrounded values, and its model QMED is printed to one decimal place,
    # so the original scheme's ratio can move a printed figure by 0.1. The new scheme's power
    # damps that and matches exactly.
    expect_reproduces_source(old@value, d$feh, paste("Table 5.3, FEH scheme,", d$id),
                             tolerance = 0.1 / d$feh)
  }
})

test_that("the weight falls with distance as the report says", {
  subject <- qmed_cds(subject_cds())
  donor <- qmed_cds(catchment_descriptors(AREA = 140, SAAR = 579, FARL = 0.994, BFIHOST = 0.49))
  w <- function(d) qmed_donor_adjust(subject, 13, donor, d)@provenance$steps[[2]]$value
  expect_equal(w(0), 1)
  expect_lt(w(77), 0.1)
  expect_gt(w(75), w(77))
  expect_lt(w(100), w(50))
})

test_that("a far donor leaves the estimate near the descriptor value", {
  subject <- qmed_cds(subject_cds())
  donor <- qmed_cds(catchment_descriptors(AREA = 140, SAAR = 579, FARL = 0.994, BFIHOST = 0.49))
  far <- qmed_donor_adjust(subject, 30, donor, 500)
  expect_equal(far@value, subject@value, tolerance = 1e-3)
})

test_that("provenance names the source, the steps and what is not covered", {
  e <- qmed_cds(subject_cds())
  expect_identical(e@provenance$sources, "qmed_cds_2008")
  expect_match(e@provenance$generation, "SC050050")
  expect_true(any(grepl("URBEXT2000 was not given", e@provenance$warnings)))
  donor <- qmed_cds(subject_cds())
  adj <- qmed_donor_adjust(e, 10, donor, 5)
  expect_setequal(adj@provenance$sources, c("qmed_cds_2008", "qmed_donor_2008"))
  expect_true(any(grepl("short donor record", adj@provenance$warnings)))
  expect_length(adj@lower, 0L)
})

test_that("an urban catchment is flagged, and points to the adjustment", {
  u <- catchment_descriptors(AREA = 50, SAAR = 700, FARL = 1, BFIHOST = 0.4, URBEXT2000 = 0.1)
  e <- qmed_cds(u)
  expect_true(any(grepl("Adjust it with qmed_urban", e@provenance$warnings)))
  r <- catchment_descriptors(AREA = 50, SAAR = 700, FARL = 1, BFIHOST = 0.4, URBEXT2000 = 0.01)
  expect_false(any(grepl("urban", qmed_cds(r)@provenance$warnings)))
})

test_that("unverified generations and levels raise not-implemented errors", {
  expect_error(qmed_cds(subject_cds(), generation = "1999"), "Not implemented")
  expect_error(qmed_cds(subject_cds(), level = 0.9), "Not implemented")
})

test_that("missing or impossible descriptors are named", {
  expect_error(qmed_cds(catchment_descriptors(AREA = 10, SAAR = 800)), "FARL, BFIHOST")
  expect_error(qmed_cds(data.frame(AREA = 10, SAAR = 800, FARL = 0, BFIHOST = 0.4)), "FARL")
  expect_error(qmed_cds(data.frame(AREA = -1, SAAR = 800, FARL = 1, BFIHOST = 0.4)), "AREA")
  expect_error(qmed_cds(list(AREA = 1)), "catchment_descriptors")
})

test_that("a donor adjustment refuses bad input", {
  subject <- qmed_cds(subject_cds())
  expect_error(qmed_donor_adjust(10, 5, subject, 3), "subject")
  expect_error(qmed_donor_adjust(subject, -5, subject, 3), "donor_observed")
  expect_error(qmed_donor_adjust(subject, 5, subject, -1), "distance_km")
  both <- qmed_cds(donors[1:2, c("AREA", "SAAR", "FARL", "BFIHOST")])
  expect_error(qmed_donor_adjust(both, 5, subject, 3), "one QMED estimate")
})

test_that("the estimate is repeatable and its provenance round-trips", {
  a <- qmed_cds(subject_cds())
  b <- qmed_cds(subject_cds())
  expect_identical(a@value, b@value)
  expect_identical(a@provenance$inputs_md5, b@provenance$inputs_md5)
  path <- tempfile(fileext = ".yml")
  write_provenance(a@provenance, path)
  expect_identical(read_provenance(path)$inputs_md5, a@provenance$inputs_md5)
})

# ---- Short donor record: equations 4.6, 4.8 and 5.3 and Table 4.2 -------------------------------
# The report prints no worked example for a short record. The tests below reproduce Table 5.3 in
# the long-record limit and check the weight against arithmetic done by hand from the equations.

donor_cds_37017 <- function() {
  catchment_descriptors(AREA = 140.38, SAAR = 579, FARL = 0.994, BFIHOST = 0.493)
}

test_that("with a very long record the short-record weight is Table 5.3's distance weight", {
  subject <- qmed_cds(subject_cds())
  for (i in seq_len(nrow(donors))) {
    d <- donors[i, ]
    desc <- catchment_descriptors(AREA = d$AREA, SAAR = d$SAAR, FARL = d$FARL, BFIHOST = d$BFIHOST)
    donor <- qmed_cds(desc)
    long <- qmed_donor_adjust(subject, d$obs, donor, d$dist, donor_years = 1e9,
                              donor_descriptors = desc)
    plain <- qmed_donor_adjust(subject, d$obs, donor, d$dist)
    expect_equal(long@value, plain@value, tolerance = 1e-6)
    expect_reproduces_source(round(long@value, 1), d$new, paste("Table 5.3 donor", d$id))
  }
})

test_that("the sampling variance follows equations 4.6 and 4.8 with Table 4.2's coefficients", {
  # By hand: ln beta = -1.1221 - 0.0816 ln(140.38) - 0.4580 ln(0.579) + 0.1065 ln(0.493)
  ln_beta <- -1.1221 - 0.0816 * log(140.38) - 0.4580 * log(0.579) + 0.1065 * log(0.493)
  expect_equal(ln_beta, -1.3506, tolerance = 1e-4)
  h <- .qmed_donor_sampling_variance(donor_cds_37017(), 10)
  expect_equal(h, 4 * exp(ln_beta)^2 / 10, tolerance = 1e-10)
  expect_equal(h, 0.02685, tolerance = 1e-3)
  expect_equal(.qmed_donor_sampling_variance(donor_cds_37017(), 20), h / 2)
})

test_that("a short record lowers the weight by sigma2 / (sigma2 + h) and moves QMED less", {
  subject <- qmed_cds(subject_cds())
  desc <- donor_cds_37017()
  donor <- qmed_cds(desc)
  full <- qmed_donor_adjust(subject, 13.8, donor, 1.6)
  short <- qmed_donor_adjust(subject, 13.8, donor, 1.6, donor_years = 5, donor_descriptors = desc)
  r <- 0.4598 * exp(-0.0200 * 1.6) + 0.5402 * exp(-0.4785 * 1.6)
  h <- .qmed_donor_sampling_variance(desc, 5)
  a <- r * 0.1286 / (0.1286 + h)
  step <- function(e, name) Filter(function(s) s$step == name, e@provenance$steps)[[1]]$value
  expect_equal(unname(step(short, "short record")["weight"]), a, tolerance = 1e-10)
  expect_lt(a, r)
  expect_equal(short@value, subject@value * (13.8 / donor@value)^a, tolerance = 1e-10)
  expect_lt(abs(log(short@value / subject@value)), abs(log(full@value / subject@value)))
  expect_false(any(grepl("short donor record", short@provenance$warnings)))
  expect_true(all(c("qmed_donor_short_2008", "qmed_cds_2008") %in% short@provenance$sources))
})

test_that("the weight rises towards the distance weight as the record lengthens", {
  subject <- qmed_cds(subject_cds())
  desc <- donor_cds_37017()
  donor <- qmed_cds(desc)
  w <- vapply(c(2, 5, 14, 40, 200), function(n) {
    e <- qmed_donor_adjust(subject, 13.8, donor, 1.6, donor_years = n, donor_descriptors = desc)
    unname(Filter(function(s) s$step == "short record", e@provenance$steps)[[1]]$value["weight"])
  }, numeric(1))
  expect_true(all(diff(w) > 0))
})

test_that("short-record arguments are checked", {
  subject <- qmed_cds(subject_cds())
  desc <- donor_cds_37017()
  donor <- qmed_cds(desc)
  expect_error(qmed_donor_adjust(subject, 13.8, donor, 1.6, donor_years = 8), "donor_descriptors")
  expect_error(qmed_donor_adjust(subject, 13.8, donor, 1.6, donor_years = 0,
                                 donor_descriptors = desc), "donor_years")
  expect_error(qmed_donor_adjust(subject, 13.8, donor, 1.6, donor_years = 8.5,
                                 donor_descriptors = desc), "whole number")
  expect_error(qmed_donor_adjust(subject, 13.8, donor, 1.6, donor_years = 8,
                                 donor_descriptors = desc, scheme = "feh"), "2008 scheme")
  expect_error(qmed_donor_adjust(subject, 13.8, donor, 1.6, donor_years = 8,
                                 donor_descriptors = catchment_descriptors(AREA = 100, SAAR = 600)),
               "BFIHOST")
  expect_error(qmed_donor_adjust(subject, 13.8, donor, 1.6, donor_years = 8,
                                 donor_descriptors = data.frame(AREA = 1)), "catchment_descriptors")
})

# ---- The 2025 method: Section 13.1 of the FEH 2025 statistical method update (UKCEH, 2025) ------
# Dover Beck at Lowdham (28060). The report prints its constants to four decimal places and its
# results to three, so comparisons allow for that.

dover_beck <- function() {
  catchment_descriptors(AREA = 62.6725, SAAR9120 = 703, FARL2015 = 0.9972, FPEXT = 0.063,
                        BFIHOST19SCALED = 0.689, URBEXT2015 = 0.0557)
}

test_that("the 2025 coefficient files are verified and usable", {
  s <- feh_sources()
  expect_true(all(c("qmed_cds_2025", "urban_adjustment_2025") %in% s$id))
  expect_true(all(s$usable))
})

test_that("the 2025 QMED equation gives the worked example's rural QMED and 95 per cent interval", {
  e <- qmed_cds(dover_beck(), generation = "2025")
  # The exact Table 3 coefficients give 3.825. The report's summary prints them to four decimals,
  # and those give its 3.823 (see the next test).
  expect_equal(e@value, 3.823, tolerance = 1e-3)
  expect_equal(e@lower, 1.894, tolerance = 1e-3)
  expect_equal(e@upper, 7.718, tolerance = 1e-3)
  expect_equal(e@level, 0.95)
  expect_equal(exp(sqrt(0.1283)), 1.4307, tolerance = 1e-4)
})

test_that("the printed four-decimal summary equation gives the worked example's 3.823 exactly", {
  by_hand <- 6.8247 * 62.6725^0.8499 * 0.1780^(1000 / 703) * 0.9972^3.0450 * 0.0321^(0.689^2)
  expect_reproduces_source(round(by_hand, 3), 3.823, "Section 13.1, QMED rural")
})

test_that("the printed summary equation is Table 3's with the constants exponentiated", {
  expect_equal(exp(1.920553), 6.8247, tolerance = 1e-4)
  expect_equal(exp(-1.725942), 0.1780, tolerance = 1e-3)
  expect_equal(exp(-3.438080), 0.0321, tolerance = 2e-2)
})

test_that("the 2025 equation asks only for the 2025 descriptors, and names a mismatch", {
  old <- data.frame(AREA = 62.7, SAAR = 703, FARL = 0.997, BFIHOST = 0.689)
  msg <- tryCatch(qmed_cds(old, generation = "2025"), error = conditionMessage)
  expect_match(msg, "SAAR9120", fixed = TRUE)
  expect_match(msg, "SAAR is the 1961 to 1990 average, not SAAR9120", fixed = TRUE)
  expect_match(msg, "No conversion is made", fixed = TRUE)
  expect_error(qmed_cds(dover_beck(), level = 0.68, generation = "2025"), "level 0.95 only")
  expect_error(qmed_cds(dover_beck(), generation = "2030"), "Not implemented")
})

test_that("the 2025 estimate says it needs donor transfer, and warns above the rural limit", {
  e <- qmed_cds(dover_beck(), generation = "2025")
  expect_true(any(grepl("donor transfer", e@provenance$warnings)))
  expect_true(any(grepl("URBEXT2015 is above", e@provenance$warnings)))
  expect_identical(e@provenance$generation, "FEH 2025 (UKCEH, 2025)")
})

test_that("the 2025 urban adjustment takes the donor-adjusted QMED to the worked example's", {
  donor_adjusted <- flood_estimate("QMED", 3.797, "m3/s", feh_provenance("donor", "FEH 2025 (UKCEH, 2025)"))
  u <- qmed_urban(donor_adjusted, urbext = 0.0557, generation = "2025", bfihost = 0.689)
  # The report prints 4.406. Its four-decimal constants give 4.408 here.
  expect_equal(u@value, 4.406, tolerance = 1e-3)
  uaf <- urban_adjustment_factor(0.0557, generation = "2025", bfihost = 0.689)
  expect_equal(uaf, 4.406 / 3.797, tolerance = 1e-3)
})

test_that("the 2025 urban factor is 1 for no urbanisation, rises with it, and is capped at 10", {
  expect_equal(urban_adjustment_factor(0, generation = "2025", bfihost = 0.5), 1)
  u <- urban_adjustment_factor(c(0.05, 0.2, 0.5), generation = "2025", bfihost = 0.5)
  expect_true(all(diff(u) > 0))
  big <- urban_adjustment_factor(1, generation = "2025", bfihost = 0.95)
  expect_equal(big, 10)
  rural <- flood_estimate("QMED", 5, "m3/s", feh_provenance("r", "FEH 2025 (UKCEH, 2025)"))
  capped <- qmed_urban(rural, 1, generation = "2025", bfihost = 0.95)
  expect_equal(capped@value, 50)
  expect_true(any(grepl("above the cap", capped@provenance$warnings)))
})

test_that("the 2025 urban adjustment refuses bad input and a missing BFIHOST19SCALED", {
  rural <- flood_estimate("QMED", 5, "m3/s", feh_provenance("r", "FEH 2025 (UKCEH, 2025)"))
  expect_error(qmed_urban(rural, 0.1, generation = "2025"), "bfihost")
  expect_error(qmed_urban(rural, 1.5, generation = "2025", bfihost = 0.5), "urbext")
  expect_error(urban_adjustment_factor(0.1, generation = "2025", bfihost = 1.2), "bfihost")
  expect_error(urban_adjustment_factor(0.1, generation = "1999"), "sprhost")
  expect_error(urban_adjustment_factor(0.1, 30, generation = "2030"), "Not implemented")
})

# ---- 2025 donor transfer from several donors ----

dover_donors <- function() {
  data.frame(
    id = c("28055", "28024", "28058", "30005", "31023", "28070", "28008", "28011"),
    easting = c(428773, 476502, 422845, 490684, 495230, 426300, 412867, 418164),
    northing = c(349408, 316706, 349881, 325071, 325298, 382090, 354823, 376340),
    observed = c(14.400, 34.366, 10.600, 6.901, 1.778, 4.302, 86.869, 113.921),
    cd = c(13.843, 47.473, 11.281, 5.008, 1.261, 4.633, 73.897, 123.835),
    urbext = c(0.0243, 0.0290, 0.0245, 0.0213, 0.0026, 0.0000, 0.0082, 0.0162),
    bfihost = c(0.457, 0.388, 0.446, 0.737, 0.332, 0.405, 0.540, 0.535))
}

test_that("multi-donor weights reproduce Table 11 of the 2025 report", {
  subject <- qmed_cds(dover_beck(), generation = "2025")
  est <- suppressWarnings(qmed_donor_transfer(subject, dover_donors(), 460975, 351551))
  w <- est@provenance$steps[[which(vapply(est@provenance$steps, function(s) s$step,
                                          character(1)) == "weights")]]$value
  expect_equal(round(w, 4), c(0.1068, 0.0896, 0.0556, 0.0677, 0.0506, 0.0558, 0.0246, 0.0314))
  d <- est@provenance$steps[[which(vapply(est@provenance$steps, function(s) s$step,
                                          character(1)) == "distance")]]$value
  expect_equal(round(d, 1), c(32.3, 38.1, 38.2, 39.8, 43.2, 46.2, 48.2, 49.5))
})

test_that("de-urbanised donors reproduce the report's 3.797 m3/s", {
  # Table 11 prints each donor's gauged QMED. The method divides it by the donor's own 2025 urban
  # adjustment factor before use. The donors' URBEXT2015 and BFIHOST19SCALED are not in the report.
  subject <- qmed_cds(dover_beck(), generation = "2025")
  est <- qmed_donor_transfer(subject, dover_donors(), 460975, 351551)
  expect_equal(est@value, 3.797, tolerance = 1e-3)
  # Applied to the printed rural 3.823 the adjustment is within rounding of the printed value.
  expect_equal(est@value * 3.823 / subject@value, 3.797, tolerance = 2e-3)
  expect_false(any(grepl("does not reproduce", unlist(est@provenance$warnings))))
})

test_that("skipping the donors' de-urbanisation gives 3.854, and urban donors need the columns", {
  subject <- qmed_cds(dover_beck(), generation = "2025")
  d <- dover_donors()
  est <- qmed_donor_transfer(subject, d, 460975, 351551, deurbanise = FALSE)
  expect_equal(est@value, 3.854, tolerance = 1e-3)
  expect_error(qmed_donor_transfer(subject, d[, setdiff(names(d), c("urbext", "bfihost"))],
                                   460975, 351551), "urbext")
})

test_that("one donor gives the single-donor weight, and equal donors do not double count", {
  subject <- qmed_cds(dover_beck(), generation = "2025")
  one <- dover_donors()[1, ]
  est <- suppressWarnings(qmed_donor_transfer(subject, one, 460975, 351551, deurbanise = FALSE))
  r <- 0.4814 * exp(-0.0333 * 32.3) + 0.5186 * exp(-0.4610 * 32.3)
  expect_equal(est@value, subject@value * (14.4 / 13.843)^r, tolerance = 1e-3)
})

test_that("donor transfer checks its inputs", {
  subject <- qmed_cds(dover_beck(), generation = "2025")
  expect_error(qmed_donor_transfer(subject, dover_donors()[, 1:3], 1, 1), "column")
  expect_error(qmed_donor_transfer(subject, transform(dover_donors(), cd = -1), 1, 1), "positive")
  expect_error(qmed_donor_transfer(1, dover_donors(), 1, 1), "subject")
  expect_error(qmed_donor_transfer(subject, dover_donors(), NA, 1), "metres")
})

# ---- 2025 gauged QMED (sections 13.2 and 13.3) ----

test_that("the gauged QMED is the exponentiated median of ln AMAX", {
  # Avon Water: the 30th and 31st largest of 60 are 162.681 and 162.547, ln QMED 5.09138
  x <- c(162.681, 162.547, rep(c(100, 250), each = 29))
  expect_equal(qmed_gauged(x)@value, 162.614, tolerance = 1e-5)
  # odd n: the middle value
  expect_equal(qmed_gauged(c(5, 9, 7, 3, 11))@value, 7)
})

test_that("the gauged interval reproduces the printed intervals of section 13", {
  # Cynon at Abercynon: se 0.0397 printed, QMED 76.310, interval 70.593 to 82.490
  f <- exp(1.96 * 0.0397)
  expect_equal(c(76.310 / f, 76.310 * f), c(70.593, 82.490), tolerance = 2e-4)
  # Avon Water from the printed L-CV 0.174 and L-skew 0.134 (de-urbanised in Table 13, so the
  # raw values are probably a little lower): 0.1 per cent wider than the printed interval
  k <- -0.134
  beta <- 0.174 * k * sin(pi * k) / (k * pi * (k + 0.174) - 0.174 * sin(pi * k))
  f <- exp(1.96 * 2 * beta / sqrt(60))
  expect_equal(c(162.614 / f, 162.614 * f), c(148.930, 177.555), tolerance = 2e-3)
})

test_that("qmed_gauged returns the interval, records the standard error and checks inputs", {
  set.seed(3)
  x <- 30 * exp(rnorm(40, 0, 0.35))
  est <- qmed_gauged(x)
  expect_equal(est@level, 0.95)
  expect_lt(est@lower, est@value)
  expect_gt(est@upper, est@value)
  expect_equal(est@value / est@lower, est@upper / est@value)
  expect_true(any(grepl("donor transfer", unlist(est@provenance$warnings))))
  expect_error(qmed_gauged(c(1, 2, 3)), "at least 4")
  expect_error(qmed_gauged(c(1, 2, 3, -1)), "positive")
  expect_error(qmed_gauged(x, level = 0.68), "95")
})

# ---- Donors found from station data -------------------------------------------------------

donor_stations <- function() {
  set.seed(11)
  n <- 12
  tab <- data.frame(id = sprintf("D%02d", seq_len(n)),
                    AREA = 80 + 10 * seq_len(n), SAAR9120 = 700 + 5 * seq_len(n),
                    FARL2015 = 0.99, BFIHOST19SCALED = 0.45, URBEXT2015 = 0.01,
                    CENTROIDEASTING = 400000 + 10000 * seq_len(n), CENTROIDNORTHING = 300000,
                    qmed_suitable = TRUE, pooling_suitable = FALSE, stringsAsFactors = FALSE)
  amax <- lapply(tab$id, function(i) stats::setNames(rgamma(40, 5, 0.5), 1980:2019))
  names(amax) <- tab$id
  list(tab = tab, amax = amax)
}
subject_q <- function() qmed_cds(catchment_descriptors(AREA = 100, SAAR9120 = 720, FARL2015 = 0.99,
                                                       BFIHOST19SCALED = 0.45), generation = "2025")

test_that("donors are found as the nearest suitable rural stations, from the station data", {
  s <- donor_stations()
  s$tab$qmed_suitable[1] <- FALSE          # nearest, but unsuitable
  s$tab$URBEXT2015[2] <- 0.2               # next nearest, but urban
  gs <- gauged_stations(s$tab, s$amax)
  est <- qmed_donor_transfer(subject_q(), gs, 395000, 300000, n = 5)
  found <- est@provenance$steps[[which(vapply(est@provenance$steps, function(x) x$step,
                                              character(1)) == "donors")]]$value
  expect_identical(found, sprintf("D%02d", 3:7))
  expect_warning(qmed_donor_transfer(subject_q(), gs, 395000, 300000, n = 20L), "Only 10 suitable donors")
})

test_that("a donor's gauged QMED is the exponentiated median of its ln AMAX, and exclude drops it", {
  s <- donor_stations()
  gs <- gauged_stations(s$tab, s$amax)
  d <- .qmed_find_donors(gs, 410000, 300000, 3L, "D01")
  expect_identical(d$id, c("D02", "D03", "D04"))
  expect_equal(d$observed[1], exp(stats::median(log(s$amax[["D02"]]))))
  expect_equal(d$cd[1], qmed_cds(station_descriptors(gs, "D02"), generation = "2025")@value)
})

test_that("the donor search says what is missing from the station table", {
  s <- donor_stations()
  s$tab$URBEXT2015 <- NULL
  gs <- gauged_stations(s$tab, s$amax)
  expect_error(qmed_donor_transfer(subject_q(), gs, 400000, 300000), "URBEXT2015")
  s2 <- donor_stations()
  s2$tab$qmed_suitable <- NULL
  s2$tab$pooling_suitable <- NULL
  gs2 <- gauged_stations(s2$tab, s2$amax)
  expect_error(qmed_donor_transfer(subject_q(), gs2, 400000, 300000), "suitable")
})
