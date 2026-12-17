# L-moment fits for the flood frequency distributions. The check is the definition of an
# L-moment: lambda_r is the integral of Q(u) times a shifted Legendre polynomial. A fit is correct
# when the L-moments of its own quantile function, by quadrature, return the L-moments it was
# fitted to. That is independent of every fit formula, so it also catches an approximation that is
# not accurate enough. (Before this check existed, the GEV was off by up to 0.03 in L-skew and the
# generalised normal was wrong everywhere.)

quad <- function(Q) {
  v <- reach.hydro:::.lmom_quad(Q, 4L)
  c(l1 = v[[1]], l2 = v[[2]], t3 = v[[3]] / v[[2]], t4 = v[[4]] / v[[2]])
}
fitq <- function(dist, t3, t4 = NA_real_, l1 = 1, l2 = 0.25) {
  pr <- reach.hydro:::.dist_fit(list(l1 = l1, l2 = l2, t2 = l2 / l1, t3 = t3, t4 = t4), dist)
  list(params = pr, lm = quad(function(u) reach.hydro:::.dist_q(u, pr, dist)))
}

test_that("every fit returns the L-moments it was given, by quadrature", {
  grid <- c(-0.2, -0.05, 0.05, 0.1, 0.2, 0.3, 0.4)
  for (d in c("glo", "gev", "gno", "pe3", "gpa")) {
    for (t3 in grid) {
      r <- fitq(d, t3, l1 = 2, l2 = 0.5)$lm
      expect_equal(unname(r[c("l1", "l2", "t3")]), c(2, 0.5, t3), tolerance = 1e-6,
                   label = paste(d, "t3 =", t3))
    }
  }
})

test_that("the GEV and generalised normal fits that were wrong before now agree with the definition", {
  # The old GEV clamped its Newton step and missed at these two skews; the old GNO used a rational
  # approximation of the shape and a wrong scale at every skew.
  for (t3 in c(-0.2, 0.3)) {
    expect_equal(fitq("gev", t3)$lm[["t3"]], t3, tolerance = 1e-8)
  }
  for (t3 in c(-0.2, 0.2)) {
    r <- fitq("gno", t3)$lm
    expect_equal(unname(r[c("l1", "l2", "t3")]), c(1, 0.25, t3), tolerance = 1e-7)
  }
})

test_that("the GEV fit satisfies its closed-form relations (Hosking and Wallis 1997)", {
  pr <- fitq("gev", 0.2)$params
  k <- pr$k
  expect_equal(2 * (1 - 3^-k) / (1 - 2^-k) - 3, 0.2, tolerance = 1e-10)
  expect_equal(pr$alpha * (1 - 2^-k) * gamma(1 + k) / k, 0.25, tolerance = 1e-10)
  expect_equal(pr$xi + pr$alpha * (1 - gamma(1 + k)) / k, 1, tolerance = 1e-10)
})

test_that("the Gumbel has L-skew 2 log(3)/log(2) - 3 and L-kurtosis 0.1504", {
  r <- fitq("gumbel", 0)$lm
  expect_equal(r[["t3"]], 2 * log(3) / log(2) - 3, tolerance = 1e-7)
  expect_equal(r[["t4"]], 16 - 10 * log(3) / log(2), tolerance = 1e-7)
  expect_equal(r[["l2"]], 0.25, tolerance = 1e-8)
  expect_equal(r[["l1"]], 1, tolerance = 1e-8)
})

test_that("the generalised Pareto fit satisfies its closed-form relations", {
  pr <- fitq("gpa", 0.2, l1 = 1.5, l2 = 0.3)$params
  expect_equal(pr$k, (1 - 3 * 0.2) / (1 + 0.2))
  expect_equal(pr$alpha / ((1 + pr$k) * (2 + pr$k)), 0.3, tolerance = 1e-12)
  expect_equal(pr$xi + pr$alpha / (1 + pr$k), 1.5, tolerance = 1e-12)
})

test_that("the Kappa fit returns both L-skew and L-kurtosis, and contains the three-parameter laws", {
  for (tt in list(c(0.1, 0.12), c(0.2, 0.17), c(0.3, 0.2), c(-0.1, 0.15))) {
    f <- fitq("kap", tt[1], tt[2])
    expect_equal(unname(f$lm[c("l1", "l2", "t3", "t4")]), c(1, 0.25, tt), tolerance = 1e-5)
  }
  # h = -1 is the GLO, h = 0 the GEV, h = 1 the generalised Pareto (Hosking and Wallis 1997)
  u <- c(0.05, 0.3, 0.5, 0.9, 0.99)
  kap <- function(k, h) qkap(u, list(xi = 1, alpha = 0.3, k = k, h = h))
  expect_equal(kap(0.2, -1), qglo(u, list(xi = 1, alpha = 0.3, k = 0.2)), tolerance = 1e-10)
  expect_equal(kap(0.2, 0), qgev(u, list(xi = 1, alpha = 0.3, k = 0.2)), tolerance = 1e-10)
  expect_equal(kap(0.2, 1), qgpa(u, list(xi = 1, alpha = 0.3, k = 0.2)), tolerance = 1e-10)
  expect_equal(kap(0, 0), qgumbel(u, list(xi = 1, alpha = 0.3)), tolerance = 1e-10)
})

test_that("a fit says so when the L-moments are outside what the distribution can reach", {
  expect_error(reach.hydro:::.dist_fit(list(l1 = 1, l2 = 0.25, t3 = 1.5), "gno"), "outside the range")
  expect_error(reach.hydro:::.dist_fit(list(l1 = 1, l2 = 0.25, t3 = 0.3, t4 = 0.3), "kap"),
               "No Kappa")
  expect_error(reach.hydro:::.dist_fit(list(l1 = 1, l2 = 0.25, t3 = 0.1), "kap"), "L-kurtosis")
  expect_error(reach.hydro:::.dist_fit(list(l1 = 1, l2 = 0.25, t3 = 0.1), "weibull"), "Unknown")
})

test_that("the POT generalised Pareto fit recovers the exceedance distribution", {
  # Excesses at the plotting positions of a known GPA with xi = 0 (k = 0.2, alpha = 8)
  n <- 4000L
  y <- qgpa((seq_len(n) - 0.5) / n, list(xi = 0, alpha = 8, k = 0.2))
  g <- reach.hydro:::.gpd_fit_lmom(y)
  expect_equal(g$k, 0.2, tolerance = 0.06)
  expect_equal(g$sigma, 8, tolerance = 0.06)
  # exponential excesses: k near zero, sigma near the mean
  e <- reach.hydro:::.gpd_fit_lmom(-10 * log(1 - (seq_len(n) - 0.5) / n))
  expect_lt(abs(e$k), 0.03)
  expect_equal(e$sigma, 10, tolerance = 0.03)
})

# ---- the pooled curve with another distribution ----

# The ungauged group of SC050050 Table 6.7 (15 stations), as the pooling tests use it.
fit_group <- function() {
  PoolingGroup(
    members = data.frame(
      id = c("37020", "36005", "33051", "38004", "33018", "35008", "34003", "30005", "33055",
             "20003", "39037", "21027", "54106", "33012", "54018"),
      n = c(33L, 39L, 34L, 44L, 39L, 37L, 44L, 35L, 27L, 41L, 31L, 29L, 17L, 43L, 41L),
      sdm = c(0.1159, 0.1690, 0.2010, 0.2277, 0.2785, 0.3638, 0.4044, 0.4046, 0.4577, 0.5447,
              0.5588, 0.5731, 0.5752, 0.5812, 0.5952),
      t2 = c(0.2062, 0.3074, 0.2403, 0.3050, 0.2633, 0.3174, 0.2953, 0.2881, 0.3455, 0.4042,
             0.4243, 0.3271, 0.3482, 0.2799, 0.1546),
      t3 = c(-0.2121, 0.1389, -0.1358, 0.1621, 0.2481, 0.0979, 0.2420, 0.0937, 0.3105, 0.2200,
             0.3945, 0.2429, 0.3741, 0.0729, 0.1323),
      stringsAsFactors = FALSE),
    subject = catchment_descriptors(AREA = 140.38, SAAR = 579, FARL = 0.994, FPEXT = 1 - 0.9312),
    gauged = FALSE, provenance = feh_provenance("test group", "test"))
}

test_that("a pooled curve of any distribution is 1 at two years, rises, and says it is not the FEH method", {
  glo <- pooled_growth_curve(fit_group())
  expect_identical(glo@distribution, "glo")
  for (d in c("gev", "gumbel", "gno", "pe3", "gpa")) {
    cv <- pooled_growth_curve(fit_group(), distribution = d)
    expect_identical(cv@distribution, d)
    z <- growth_factor(cv, c(2, 5, 10, 50, 100, 1000))
    expect_equal(z[[1]], 1, tolerance = 1e-10, label = d)
    expect_true(all(diff(z) > 0), label = d)
    expect_true(any(grepl("not part of the FEH method", unlist(cv@provenance$warnings))), label = d)
    # the quantile ratio, by hand
    p <- 1 - 1 / 100
    expect_equal(z[[5]], reach.hydro:::.dist_q(p, cv@params, d) / reach.hydro:::.dist_q(0.5, cv@params, d),
                 tolerance = 1e-12, label = d)
    # the fitted distribution has the pooled L-CV and L-skew (the Gumbel's skew is fixed)
    if (d != "gumbel") {
      r <- quad(function(u) reach.hydro:::.dist_q(u, cv@params, d))
      expect_equal(r[["l2"]] / r[["l1"]], cv@t2, tolerance = 1e-6, label = d)
      expect_equal(r[["t3"]], cv@t3, tolerance = 1e-6, label = d)
    }
  }
})

test_that("the generic route reproduces the GLO curve the FEH reports use", {
  glo <- pooled_growth_curve(fit_group())
  pr <- reach.hydro:::.dist_fit(list(l1 = 1, l2 = glo@t2, t2 = glo@t2, t3 = glo@t3), "glo")
  tt <- c(2, 10, 100, 1000)
  generic <- reach.hydro:::.dist_q(1 - 1 / tt, pr, "glo") / reach.hydro:::.dist_q(0.5, pr, "glo")
  expect_equal(growth_factor(glo, tt), generic, tolerance = 1e-10)
})

test_that("the pooled Kappa is refused with the reason, and a bad name is refused", {
  expect_error(pooled_growth_curve(fit_group(), distribution = "kap"), "pooled L-kurtosis")
  expect_error(pooled_growth_curve(fit_group(), distribution = "weibull"), "one of")
})

test_that("feh_single_site accepts every distribution and its growth factor is 1 at two years", {
  skip_if_not_installed("data.table")
  set.seed(11)
  x <- 40 * exp(rnorm(60, 0, 0.3))
  for (d in c("glo", "gev", "gumbel", "gno", "pe3", "gpa")) {
    fit <- feh_single_site(x, dist = d, return_periods = c(2, 10, 100), n_boot = 0L)
    expect_equal(fit$growth_curve$growth_factor[1], 1, tolerance = 1e-3, label = d)
    expect_true(all(diff(fit$growth_curve$growth_factor) > 0), label = d)
  }
})

test_that("plots draw a pooled curve of another distribution", {
  cv <- pooled_growth_curve(fit_group(), distribution = "gev")
  pdf(NULL); on.exit(dev.off())
  expect_silent(plot(cv, type = "growth"))
  expect_match(reach.hydro:::.feh_curve_spec(cv, "growth")$title, "GEV")
})
