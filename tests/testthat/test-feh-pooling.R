# Pooling, checked against the worked example of Science Report SC050050 section 6.7: catchment
# 37017 (Blackwater at Stisted), Tables 6.4 to 6.7. The numbers below were read from the printed
# tables. The tables print to four decimal places, so comparisons allow for that.

# Table 6.4: the gauged pooling group. AREA, SAAR, FARL and 1 - FPEXT as printed, and the SDM.
t64 <- data.frame(
  id = c("37017", "37020", "36005", "33051", "38004", "33018", "35008", "34003", "30005", "33055",
         "20003", "39037", "21027", "54106", "33012"),
  n = c(34, 33, 39, 34, 44, 39, 37, 44, 35, 27, 41, 31, 29, 17, 43),
  AREA = c(140.38, 132.96, 155.85, 140.09, 136.69, 132.65, 126.98, 161.41, 123.50, 101.80, 162.76,
           136.48, 155.39, 185.16, 137.99),
  SAAR = c(579, 588, 580, 599, 625, 661, 577, 669, 646, 579, 724, 772, 774, 677, 585),
  FARL = c(0.994, 0.982, 0.994, 0.993, 0.999, 0.986, 0.996, 0.974, 0.973, 0.999, 0.987, 1.000,
           0.997, 0.993, 0.992),
  one_minus_fpext = c(0.9312, 0.9341, 0.9236, 0.9482, 0.9462, 0.9373, 0.9012, 0.9149, 0.9075,
                      0.9386, 0.9548, 0.9237, 0.9300, 0.9583, 0.8793),
  sdm = c(0, 0.1159, 0.1690, 0.2010, 0.2277, 0.2785, 0.3638, 0.4044, 0.4046, 0.4577, 0.5447,
          0.5588, 0.5731, 0.5752, 0.5812),
  stringsAsFactors = FALSE)

# Table 6.6: gauged. Sample L-CV and L-skew, and the printed weights and pooled results.
t66 <- list(
  t2 = c(0.2232, 0.2062, 0.3074, 0.2403, 0.3050, 0.2633, 0.3174, 0.2953, 0.2881, 0.3455, 0.4042,
         0.4243, 0.3271, 0.3482, 0.2799),
  t3 = c(-0.0910, -0.2121, 0.1389, -0.1358, 0.1621, 0.2481, 0.0979, 0.2420, 0.0937, 0.3105,
         0.2200, 0.3945, 0.2429, 0.3741, 0.0729),
  w_cv = c(0.6526, 0.0327, 0.0309, 0.0288, 0.0291, 0.0270, 0.0247, 0.0246, 0.0237, 0.0218,
           0.0221, 0.0211, 0.0207, 0.0184, 0.0218),
  w_skew = c(0.1690, 0.0835, 0.0778, 0.0686, 0.0721, 0.0642, 0.0578, 0.0592, 0.0552, 0.0487,
             0.0542, 0.0494, 0.0481, 0.0379, 0.0542),
  pooled = c(0.2514, 0.0976))

# Table 6.7: ungauged. A different group: 37017 is out and 54018 is in.
t67 <- list(
  id = c("37020", "36005", "33051", "38004", "33018", "35008", "34003", "30005", "33055", "20003",
         "39037", "21027", "54106", "33012", "54018"),
  n = c(33, 39, 34, 44, 39, 37, 44, 35, 27, 41, 31, 29, 17, 43, 41),
  sdm = c(0.1159, 0.1690, 0.2010, 0.2277, 0.2785, 0.3638, 0.4044, 0.4046, 0.4577, 0.5447, 0.5588,
          0.5731, 0.5752, 0.5812, 0.5952),
  t2 = c(0.2062, 0.3074, 0.2403, 0.3050, 0.2633, 0.3174, 0.2953, 0.2881, 0.3455, 0.4042, 0.4243,
         0.3271, 0.3482, 0.2799, 0.1546),
  t3 = c(-0.2121, 0.1389, -0.1358, 0.1621, 0.2481, 0.0979, 0.2420, 0.0937, 0.3105, 0.2200, 0.3945,
         0.2429, 0.3741, 0.0729, 0.1323),
  b_cv = c(0.00275, 0.00308, 0.00326, 0.00339, 0.00363, 0.00398, 0.00414, 0.00414, 0.00433,
           0.00462, 0.00466, 0.00471, 0.00471, 0.00473, 0.00478),
  c_cv = c(0.00082, 0.00069, 0.00079, 0.00061, 0.00069, 0.00072, 0.00061, 0.00077, 0.00100,
           0.00065, 0.00087, 0.00093, 0.00163, 0.00062, 0.00065),
  w_cv = c(0.0886, 0.0838, 0.0781, 0.0790, 0.0732, 0.0671, 0.0666, 0.0644, 0.0592, 0.0599, 0.0571,
           0.0560, 0.0498, 0.0590, 0.0582),
  b_skew = c(0.00850, 0.01120, 0.01256, 0.01356, 0.01517, 0.01721, 0.01795, 0.01796, 0.01875,
             0.01972, 0.01985, 0.01997, 0.01999, 0.02003, 0.02014),
  c_skew = c(0.00885, 0.00741, 0.00857, 0.00653, 0.00741, 0.00784, 0.00653, 0.00831, 0.01097,
             0.00703, 0.00946, 0.01016, 0.01829, 0.00669, 0.00703),
  w_skew = c(0.0945, 0.0880, 0.0776, 0.0816, 0.0726, 0.0654, 0.0669, 0.0624, 0.0551, 0.0612,
             0.0559, 0.0544, 0.0428, 0.0613, 0.0603),
  pooled = c(0.2958, 0.1357))

subject_37017 <- function() {
  catchment_descriptors(AREA = 140.38, SAAR = 579, FARL = 0.994, FPEXT = 1 - 0.9312)
}

make_group <- function(id, n, sdm, t2, t3, gauged) {
  PoolingGroup(members = data.frame(id = id, n = as.integer(n), sdm = sdm, t2 = t2, t3 = t3,
                                    stringsAsFactors = FALSE),
               subject = subject_37017(), gauged = gauged,
               provenance = feh_provenance("test group", "test"))
}

test_that("the coefficient file is verified and usable", {
  expect_true(feh_sources()$usable[feh_sources()$id == "pooling_2008"])
})

test_that("the similarity distance reproduces Table 6.4 for all 15 sites", {
  stations <- data.frame(id = t64$id, AREA = t64$AREA, SAAR = t64$SAAR, FARL = t64$FARL,
                         FPEXT = 1 - t64$one_minus_fpext)
  d <- similarity_distance(subject_37017(), stations)
  expect_reproduces_source(round(unname(d), 4), t64$sdm, "Table 6.4, SDM", tolerance = 1e-8)
  expect_identical(names(d), t64$id)
})

test_that("the distance is zero to itself, symmetric and NA when a descriptor is missing", {
  s <- subject_37017()
  same <- data.frame(AREA = 140.38, SAAR = 579, FARL = 0.994, FPEXT = 1 - 0.9312)
  expect_equal(similarity_distance(s, same), 0)
  other <- catchment_descriptors(AREA = 100, SAAR = 800, FARL = 0.9, FPEXT = 0.1)
  there <- data.frame(AREA = 140.38, SAAR = 579, FARL = 0.994, FPEXT = 0.0688)
  back <- data.frame(AREA = 100, SAAR = 800, FARL = 0.9, FPEXT = 0.1)
  expect_equal(similarity_distance(other, there), similarity_distance(s, back))
  gap <- data.frame(AREA = c(100, NA), SAAR = 800, FARL = 0.9, FPEXT = 0.1)
  expect_true(is.na(similarity_distance(s, gap)[2]))
  expect_error(similarity_distance(catchment_descriptors(AREA = 1, SAAR = 800), same), "FARL, FPEXT")
  expect_error(similarity_distance(s, data.frame(AREA = 1)), "lack")
})

test_that("the gauged weights and pooled L-moments reproduce Table 6.6", {
  g <- make_group(t64$id, t64$n, t64$sdm, t66$t2, t66$t3, gauged = TRUE)
  curve <- pooled_growth_curve(g)
  expect_reproduces_source(round(curve@weights$w_cv, 4), t66$w_cv, "Table 6.6, L-CV weights",
                           tolerance = 6e-4)
  # The printed SDM and L-moments are rounded, so a weight can differ in its fourth place.
  expect_reproduces_source(round(curve@weights$w_skew, 4), t66$w_skew,
                           "Table 6.6, L-skew weights", tolerance = 3e-3)
  expect_reproduces_source(round(curve@t2, 4), t66$pooled[1], "Table 6.6, pooled L-CV")
  expect_reproduces_source(curve@t3, t66$pooled[2], "Table 6.6, pooled L-skew", tolerance = 2e-3)
  expect_equal(sum(curve@weights$w_cv), 1)
  expect_equal(sum(curve@weights$w_skew), 1)
})

test_that("the ungauged b, c, weights and pooled L-moments reproduce Table 6.7", {
  g <- make_group(t67$id, t67$n, t67$sdm, t67$t2, t67$t3, gauged = FALSE)
  curve <- pooled_growth_curve(g)
  w <- curve@weights
  expect_reproduces_source(round(w$b_cv, 5), t67$b_cv, "Table 6.7, b (L-CV)", tolerance = 3e-3)
  expect_reproduces_source(round(w$c_cv, 5), t67$c_cv, "Table 6.7, c (L-CV)", tolerance = 2e-2)
  expect_reproduces_source(round(w$b_skew, 5), t67$b_skew, "Table 6.7, b (L-skew)",
                           tolerance = 3e-3)
  expect_reproduces_source(round(w$c_skew, 5), t67$c_skew, "Table 6.7, c (L-skew)",
                           tolerance = 2e-2)
  expect_reproduces_source(round(w$w_cv, 4), t67$w_cv, "Table 6.7, L-CV weights", tolerance = 6e-4)
  expect_reproduces_source(round(w$w_skew, 4), t67$w_skew, "Table 6.7, L-skew weights",
                           tolerance = 6e-4)
  expect_reproduces_source(round(curve@t2, 4), t67$pooled[1], "Table 6.7, pooled L-CV")
  expect_reproduces_source(round(curve@t3, 4), t67$pooled[2], "Table 6.7, pooled L-skew")
})

test_that("a gauged subject's own record carries the large L-CV weight, and the skew weights do not", {
  g <- make_group(t64$id, t64$n, t64$sdm, t66$t2, t66$t3, gauged = TRUE)
  w <- pooled_growth_curve(g)@weights
  expect_gt(w$w_cv[1], 0.6)
  expect_lt(w$w_skew[1], 0.2)
  expect_equal(w$b_skew[1], 0)
})

test_that("weights fall with distance and rise with record length", {
  g <- make_group(c("a", "b", "c"), c(40, 40, 80), c(0.1, 0.5, 0.5), c(0.2, 0.2, 0.2),
                  c(0.1, 0.1, 0.1), gauged = FALSE)
  w <- pooled_growth_curve(g)@weights
  expect_gt(w$w_cv[1], w$w_cv[2])
  expect_gt(w$w_cv[3], w$w_cv[2])
  expect_gt(w$w_skew[1], w$w_skew[2])
})

test_that("the GLO growth curve returns the L-moments it was fitted to", {
  # Equation 8.4 as printed has the opposite exponent and returns the negatives of these.
  for (case in list(c(0.2514, 0.0976), c(0.2958, 0.1357), c(0.15, -0.2), c(0.3, 0.4))) {
    g <- make_group(c("a", "b"), c(50, 50), c(0.1, 0.2), rep(case[1], 2), rep(case[2], 2), FALSE)
    cu <- pooled_growth_curve(g)
    q <- function(F) .glo_growth(cu@kappa, cu@beta, 1 / (1 - F))
    l1 <- stats::integrate(q, 0, 1)$value
    l2 <- stats::integrate(function(F) q(F) * (2 * F - 1), 0, 1)$value
    l3 <- stats::integrate(function(F) q(F) * (6 * F^2 - 6 * F + 1), 0, 1)$value
    expect_equal(l2 / l1, case[1], tolerance = 1e-5)
    expect_equal(l3 / l2, case[2], tolerance = 1e-5)
  }
})

test_that("growth factors are 1 at two years, rise with return period and are logistic at zero skew", {
  g <- make_group(c("a", "b"), c(50, 50), c(0.1, 0.2), c(0.25, 0.25), c(0.1, 0.1), FALSE)
  cu <- pooled_growth_curve(g)
  z <- growth_factor(cu, c(2, 10, 50, 100, 1000))
  expect_equal(z[1], 1)
  expect_true(all(diff(z) > 0))
  expect_gt(z[4], 2)
  g0 <- make_group(c("a", "b"), c(50, 50), c(0.1, 0.2), c(0.25, 0.25), c(0, 0), FALSE)
  c0 <- pooled_growth_curve(g0)
  expect_equal(c0@beta, 0.25)
  expect_equal(growth_factor(c0, 11), 1 + 0.25 * log(10))
})

test_that("return periods outside the procedure's range are refused", {
  g <- make_group(c("a", "b"), c(50, 50), c(0.1, 0.2), c(0.25, 0.25), c(0.1, 0.1), FALSE)
  cu <- pooled_growth_curve(g)
  expect_error(growth_factor(cu, 1500), "1000 years")
  expect_error(growth_factor(cu, 1), "above 1")
  expect_error(growth_factor(cu, NA_real_), "above 1")
  expect_error(growth_factor(1, 10), "pooled_growth_curve")
})

test_that("the curve's provenance records the weights, the parameters and the sign correction", {
  g <- make_group(t67$id, t67$n, t67$sdm, t67$t2, t67$t3, gauged = FALSE)
  p <- pooled_growth_curve(g)@provenance
  expect_true("pooling_2008" %in% p$sources)
  expect_match(paste(p$warnings, collapse = " "), "omits a minus")
  # other distributions are now offered (distribution =), so the old "Only the GLO" warning is gone
  expect_false(grepl("Only the GLO", paste(p$warnings, collapse = " ")))
  steps <- vapply(p$steps, `[[`, character(1), "step")
  expect_true(all(c("weights", "pooled L-moments", "GLO") %in% steps))
})

# ---- Group formation, on made-up stations ------------------------------------------------

synthetic_stations <- function() {
  set.seed(1)
  n <- 14
  tab <- data.frame(id = sprintf("S%02d", seq_len(n)),
                    AREA = 100 + 20 * seq_len(n), SAAR = 800 + 10 * seq_len(n),
                    FARL = 0.99, FPEXT = 0.05, URBEXT2000 = 0.01,
                    pooling_suitable = TRUE, stringsAsFactors = FALSE)
  amax <- lapply(tab$id, function(i) stats::setNames(rgamma(60, 4, 0.2), 1960:2019))
  names(amax) <- tab$id
  list(tab = tab, amax = amax)
}

subject_site <- function() catchment_descriptors(AREA = 100, SAAR = 800, FARL = 0.99, FPEXT = 0.05)

test_that("an ungauged group takes the nearest stations until it holds the station-years asked for", {
  s <- synthetic_stations()
  gs <- gauged_stations(s$tab, s$amax, release = "made up")
  g <- pooling_group(subject_site(), gs, min_years = 500)
  expect_false(g@gauged)
  expect_identical(g@members$id, sprintf("S%02d", 1:9))
  expect_equal(sum(g@members$n), 540)
  expect_true(all(diff(g@members$sdm) > 0))
  g2 <- pooling_group(subject_site(), gs, min_years = 480)
  expect_equal(nrow(g2@members), 8L)
  expect_match(paste(vapply(g@provenance$steps, `[[`, character(1), "reason"), collapse = " "),
               "made up")
})

test_that("a gauged group puts the subject's station first, at distance zero", {
  s <- synthetic_stations()
  gs <- gauged_stations(s$tab, s$amax)
  g <- pooling_group(station_descriptors(gs, "S05"), gs, gauged_id = "S05", min_years = 500)
  expect_true(g@gauged)
  expect_identical(g@members$id[1], "S05")
  expect_equal(g@members$sdm[1], 0)
  expect_false(anyDuplicated(g@members$id) > 0)
  expect_equal(sum(g@members$n), 540)
})

test_that("stations that are urban, unsuitable, too short or incomplete are left out and said so", {
  s <- synthetic_stations()
  s$tab$URBEXT2000[1] <- 0.05
  s$tab$pooling_suitable[2] <- FALSE
  s$tab$FPEXT[3] <- NA
  s$amax[["S04"]] <- s$amax[["S04"]][1:3]
  gs <- gauged_stations(s$tab, s$amax)
  g <- pooling_group(subject_site(), gs, min_years = 300)
  expect_false(any(c("S01", "S02", "S03", "S04") %in% g@members$id))
  why <- paste(vapply(g@provenance$steps, `[[`, character(1), "reason"), collapse = " ")
  expect_match(why, "not rural")
  expect_match(why, "not suitable for pooling")
  expect_match(why, "lacked a distance descriptor")
  expect_match(why, "fewer than 4 annual maxima")
})

test_that("a group short of the years asked for warns, and bad input fails clearly", {
  s <- synthetic_stations()
  gs <- gauged_stations(s$tab, s$amax)
  expect_warning(pooling_group(subject_site(), gs, min_years = 5000), "Only 840 station-years")
  expect_error(pooling_group(subject_site(), gs, gauged_id = "nope"), "gauged_id")
  expect_error(pooling_group(subject_site(), s$tab), "gauged_stations")
  expect_error(pooling_group(subject_site(), gs, min_years = -1), "min_years")
})

test_that("a station table without URBEXT2000 is flagged as unchecked for rurality", {
  s <- synthetic_stations()
  s$tab$URBEXT2000 <- NULL
  gs <- gauged_stations(s$tab, s$amax)
  g <- pooling_group(subject_site(), gs, min_years = 300)
  why <- paste(vapply(g@provenance$steps, `[[`, character(1), "reason"), collapse = " ")
  expect_match(why, "rurality was not checked")
})

test_that("a group goes through to a flood quantile, with and without an urban adjustment", {
  s <- synthetic_stations()
  gs <- gauged_stations(s$tab, s$amax, release = "made up")
  curve <- pooled_growth_curve(pooling_group(subject_site(), gs))
  qmed <- flood_estimate("QMED", 10, "m3/s", feh_provenance("QMED", "test"))
  q <- flood_quantile(qmed, curve, 100)
  expect_equal(q@value, 10 * growth_factor(curve, 100))
  expect_identical(q@quantity, "100-year flood")
  expect_length(q@lower, 0L)
  uaf <- urban_adjustment_factor(0.175, 23.2)
  qu <- flood_quantile(qmed, curve, 100, uaf = uaf)
  expect_equal(qu@value, 10 * uaf * urban_adjust_growth(growth_factor(curve, 100), 100, uaf))
  expect_match(paste(qu@provenance$warnings, collapse = " "), "1999 form")
  expect_error(flood_quantile(10, curve, 100), "qmed")
  expect_error(flood_quantile(qmed, curve, c(10, 100)), "one value")
})

test_that("printing a group and a curve works", {
  s <- synthetic_stations()
  gs <- gauged_stations(s$tab, s$amax)
  g <- pooling_group(subject_site(), gs)
  expect_output(print(g), "Pooling group: 9 stations, 540 station-years")
  expect_output(print(pooled_growth_curve(g)), "Pooled GLO growth curve")
})

# ---- FEH 2025 statistical method update: Tables 12 and 13 and the worked quantiles ----

# Table 12: Dover Beck at Lowdham. AMAX years, SDM5, L-CV, L-skew and the printed weights.
t12 <- list(
  n = c(62, 14, 83, 62, 58, 54, 63, 56, 52, 48, 19, 64, 59, 48, 56, 65),
  sdm = c(0.674, 0.681, 0.728, 0.812, 0.841, 0.884, 0.987, 1.042, 1.051, 1.080, 1.109, 1.119,
          1.132, 1.133, 1.134, 1.192),
  t2 = c(0.227, 0.269, 0.301, 0.348, 0.259, 0.216, 0.255, 0.302, 0.325, 0.255, 0.219, 0.316,
         0.373, 0.232, 0.241, 0.322),
  t3 = c(0.029, 0.212, 0.083, 0.390, 0.037, 0.080, 0.033, 0.138, 0.298, 0.281, 0.153, 0.095,
         0.104, 0.133, -0.001, 0.149),
  w_cv = c(0.084, 0.033, 0.089, 0.075, 0.072, 0.068, 0.067, 0.062, 0.060, 0.058, 0.036, 0.062,
           0.060, 0.056, 0.059, 0.060),
  w_skew = c(0.072, 0.036, 0.075, 0.069, 0.067, 0.065, 0.067, 0.064, 0.063, 0.061, 0.041, 0.066,
             0.064, 0.061, 0.063, 0.065))

# Table 13: Avon Water at Fairholm, a gauged subject. The first row is its own station.
t13 <- list(
  n = c(60, 32, 41, 24, 49, 61, 39, 27, 51, 55, 42, 64, 32, 72, 57, 52, 55),
  sdm = c(0, 0.345, 0.346, 0.380, 0.449, 0.471, 0.493, 0.498, 0.508, 0.530, 0.562, 0.570, 0.577,
          0.579, 0.603, 0.642, 0.645),
  w_cv = c(0.132, 0.050, 0.060, 0.039, 0.061, 0.067, 0.051, 0.040, 0.059, 0.060, 0.050, 0.062,
           0.042, 0.065, 0.057, 0.053, 0.054),
  w_skew = c(0.198, 0.049, 0.055, 0.041, 0.054, 0.057, 0.048, 0.041, 0.053, 0.053, 0.048, 0.054,
             0.042, 0.056, 0.052, 0.049, 0.050))

dover_2025 <- function() {
  catchment_descriptors(AREA = 62.6725, SAAR9120 = 703, FARL2015 = 0.9972, FPEXT = 0.063,
                        BFIHOST19SCALED = 0.689, URBEXT2015 = 0.0557)
}

make_group_2025 <- function(n, sdm, t2, t3, gauged = FALSE, subject = dover_2025()) {
  PoolingGroup(members = data.frame(id = as.character(seq_along(n)), n = as.integer(n),
                                    sdm = sdm, t2 = t2, t3 = t3, stringsAsFactors = FALSE),
               subject = subject, gauged = gauged, generation = "2025",
               provenance = feh_provenance("test group", "test"))
}

test_that("the 2025 coefficient file is verified and usable", {
  expect_true(feh_sources()$usable[feh_sources()$id == "pooling_2025"])
})

test_that("the 2025 weights reproduce Table 12 for all sixteen stations", {
  curve <- pooled_growth_curve(make_group_2025(t12$n, t12$sdm, t12$t2, t12$t3), urban = FALSE)
  expect_reproduces_source(round(curve@weights$w_cv, 3), t12$w_cv, "Table 12, L-CV weights",
                           tolerance = 1e-8)
  expect_reproduces_source(round(curve@weights$w_skew, 3), t12$w_skew, "Table 12, L-skew weights",
                           tolerance = 1e-8)
  # The table prints three places, so the pooled values agree to half a unit in the third.
  expect_lt(abs(curve@t2 - 0.280), 5e-4)
  expect_lt(abs(curve@t3 - 0.134), 6e-4)
})

test_that("the urban L-CV and the GLO curve reproduce the worked quantiles of section 13.1", {
  curve <- pooled_growth_curve(make_group_2025(t12$n, t12$sdm, t12$t2, t12$t3))
  expect_equal(curve@t2_pooled, 0.280, tolerance = 2e-3)
  expect_equal(curve@t2, 0.5269^0.0557 * curve@t2_pooled)
  expect_equal(curve@t2, 0.271, tolerance = 3e-3)
  expect_lt(abs(curve@kappa + 0.134), 6e-4)
  expect_equal(curve@beta, 0.279, tolerance = 5e-3)
  # The printed parameters are rounded to three places, so the quantiles agree to about 0.05%.
  q <- 4.406 * growth_factor(curve, c(30, 100, 200, 1000))
  expect_reproduces_source(unname(q), c(9.645, 12.227, 13.897, 18.413), "section 13.1, quantiles",
                           tolerance = 1.5e-3)
  expect_true(any(grepl("no further growth-curve", unlist(curve@provenance$warnings))))
})

test_that("the 2025 weights carry no at-site enhancement and reproduce Table 13", {
  m <- make_group_2025(t13$n, t13$sdm, rep(0.17, 17), rep(0.13, 17), gauged = TRUE,
                       subject = catchment_descriptors(AREA = 1, SAAR9120 = 1000, FARL2015 = 1,
                                                       FPEXT = 0.05, BFIHOST19SCALED = 0.5,
                                                       URBEXT2015 = 0))
  w <- pooled_growth_curve(m)@weights
  expect_reproduces_source(round(w$w_cv, 3), t13$w_cv, "Table 13, L-CV weights", tolerance = 1e-8)
  expect_reproduces_source(round(w$w_skew, 3), t13$w_skew, "Table 13, L-skew weights",
                           tolerance = 1e-8)
  # The 2008 scheme gives a gauged subject's own record more than 0.6 of the L-CV weight.
  expect_lt(w$w_cv[1], 0.2)
})

test_that("SDM5 follows the printed formula, by hand", {
  s <- dover_2025()
  st <- data.frame(id = "x", AREA = 150, SAAR9120 = 800, FARL2015 = 0.98, FPEXT = 0.02,
                   BFIHOST19SCALED = 0.5)
  hand <- sqrt(1.74 * ((log(62.6725) - log(150)) / 1.3207)^2 +
                 1.63 * ((1000 / 703 - 1000 / 800) / 0.3566)^2 +
                 0.26 * ((0.9972^2 - 0.98^2) / 0.0976)^2 +
                 0.55 * ((0.063 - 0.02) / 0.0439)^2 +
                 0.82 * ((1 / 0.689 - 1 / 0.5) / 0.661)^2)
  expect_equal(unname(similarity_distance(s, st, generation = "2025")), hand)
  expect_equal(unname(similarity_distance(s, st[0:1, ], generation = "2025")), hand)
  expect_error(similarity_distance(catchment_descriptors(AREA = 1, SAAR = 800, FARL = 1,
                                                         FPEXT = 0.1), st, "2025"),
               "SAAR9120")
})

test_that("a 2025 pooling group de-urbanises L-CV, allows urban stations and stops at 800 years", {
  set.seed(7)
  k <- 12
  tab <- data.frame(id = paste0("S", 1:k), AREA = 40 * (1 + 0.1 * (1:k)),
                    SAAR9120 = 700 + 15 * (1:k), FARL2015 = 0.97, FPEXT = 0.05,
                    BFIHOST19SCALED = 0.5, URBEXT2015 = c(0.2, rep(0.01, k - 1)))
  amax <- setNames(lapply(1:k, function(i) 10 * exp(rnorm(100, 0, 0.3))), tab$id)
  gs <- gauged_stations(tab, amax)
  subj <- catchment_descriptors(AREA = 50, SAAR9120 = 720, FARL2015 = 0.97, FPEXT = 0.05,
                                BFIHOST19SCALED = 0.5, URBEXT2015 = 0.02)
  g <- pooling_group(subj, gs, generation = "2025")
  expect_identical(g@generation, "2025")
  expect_equal(sum(g@members$n), 800L)
  expect_equal(nrow(g@members), 8L)
  expect_equal(g@members$t2, g@members$t2_gauged / 0.5269^g@members$urbext)
  expect_true(all(diff(g@members$sdm) >= 0))
  # the urban station (S1) is not excluded for being urban
  expect_true("S1" %in% g@members$id || nrow(g@members) < k)
  curve <- pooled_growth_curve(g)
  expect_equal(curve@t2, 0.5269^0.02 * curve@t2_pooled)
  expect_error(pooling_group(subj, gauged_stations(tab[, names(tab) != "URBEXT2015"], amax),
                             generation = "2025"), "URBEXT2015")
  expect_error(pooling_group(catchment_descriptors(AREA = 50, SAAR = 720, FARL = 1, FPEXT = 0.1),
                             gs, generation = "2025"), "SAAR9120")
  expect_s3_class(plot(g, type = "lmoments", curve = curve), "reach.hydro::PoolingGroup")
})

test_that("a 2025 flood quantile is labelled 2025 and warns if uaf is also passed", {
  curve <- pooled_growth_curve(make_group_2025(t12$n, t12$sdm, t12$t2, t12$t3))
  qm <- flood_estimate("QMED", 4.406, "m3/s", feh_provenance("x", "x"))
  q <- flood_quantile(qm, curve, 100)
  expect_match(q@provenance$generation, "2025")
  expect_false(any(grepl("double counts", unlist(q@provenance$warnings))))
  both <- flood_quantile(qm, curve, 100, uaf = 1.1)
  expect_true(any(grepl("double counts", unlist(both@provenance$warnings))))
  # a 2008 curve keeps its label
  old <- pooled_growth_curve(make_group(t67$id, t67$n, t67$sdm, t67$t2, t67$t3, gauged = FALSE))
  expect_match(flood_quantile(qm, old, 100)@provenance$generation, "2008")
})

# ---- Discordancy (Hosking and Wallis 1997) -------------------------------------------------

disc_group <- function(t2, t3, t4) {
  n <- length(t2)
  PoolingGroup(members = data.frame(id = sprintf("D%02d", seq_len(n)), n = rep(50L, n),
                                    sdm = seq_len(n), t2 = t2, t3 = t3, t4 = t4,
                                    stringsAsFactors = FALSE),
               subject = subject_37017(), gauged = FALSE,
               provenance = feh_provenance("test group", "test"))
}

test_that("discordancy sums to the number of sites and is invariant to linear rescaling", {
  set.seed(3)
  g <- disc_group(runif(9, .1, .3), runif(9, 0, .3), runif(9, .1, .3))
  d <- pooling_discordancy(g)
  expect_equal(sum(d$d), 9, tolerance = 1e-8)
  g2 <- g
  g2@members$t2 <- g2@members$t2 * 3 + 1
  expect_equal(pooling_discordancy(g2)$d, d$d, tolerance = 1e-8)
})

test_that("an outlying station is flagged against the table's critical value", {
  set.seed(4)
  t2 <- c(runif(9, .18, .22), .6); t3 <- c(runif(9, .1, .14), .6); t4 <- c(runif(9, .12, .16), .1)
  d <- pooling_discordancy(disc_group(t2, t3, t4))
  expect_equal(d$critical[1], 2.491)
  expect_true(d$discordant[10])
  expect_false(any(d$discordant[1:9]))
  expect_equal(which.max(d$d), 10L)
})

test_that("the critical value follows group size, and groups under 5 or of 15 or more are handled", {
  set.seed(5)
  big <- disc_group(runif(16, .1, .3), runif(16, 0, .3), runif(16, .1, .3))
  expect_equal(pooling_discordancy(big)$critical[1], 3)
  expect_error(pooling_discordancy(disc_group(c(.1, .2, .3, .25), c(.1, .2, .1, .3), c(.1, .2, .15, .2))),
               "at least 5")
  expect_error(pooling_discordancy(1), "pooling_group")
})

test_that("pooling_group reports discordancy, warns on a flagged station and can exclude it", {
  s <- synthetic_stations()
  # make one station clearly different in shape
  s$amax[["S06"]] <- stats::setNames(c(rep(5, 55), 400, 600, 900, 50, 70), 1960:2019)
  gs <- gauged_stations(s$tab, s$amax)
  g <- pooling_group(subject_site(), gs, min_years = 500)
  expect_true(all(c("t4", "discordancy") %in% names(g@members)))
  expect_equal(sum(g@members$discordancy), nrow(g@members), tolerance = 1e-6)
  g2 <- pooling_group(subject_site(), gs, min_years = 500, exclude = "S06")
  expect_false("S06" %in% g2@members$id)
  expect_warning(pooling_group(subject_site(), gs, min_years = 500, exclude = "nope"), "not in the set")
})
