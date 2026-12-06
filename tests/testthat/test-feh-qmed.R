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
