# =============================================================================
# Tool:        reach.hydro — L-moments engine
# Description: Full L-moments and L-moment ratios for fitting and diagnosis.
#              Implements sample L-moments (Hosking 1990), and parameter
#              estimation by L-moments for GLO, GEV, GNO, PE3, and GPA
#              distributions used across FEH Vol 3 methods.
#              No external dependency — avoids lmomco to keep the footprint
#              lean (fastverse principle).
# Flode Module: reach.hydro
# Author:      Forecasting and Warning Team
# Created:     2026-02-23
# Modified:    2026-02-23 - JP: initial implementation
# Tier:        2
# Inputs:      Numeric vectors of data or distribution parameters
# Outputs:     L-moment estimates; distribution parameters; quantiles
# Dependencies: base R only
# References:
#   Hosking, J.R.M. (1990). L-moments: Analysis and estimation of
#     distributions using linear combinations of order statistics.
#     JRSS-B, 52(1), 105-124.
#   Hosking, J.R.M. & Wallis, J.R. (1997). Regional Frequency Analysis.
#     Cambridge University Press.
# =============================================================================

# =============================================================================
# SECTION 1 : SAMPLE L-MOMENTS
# =============================================================================

#' Sample L-moments (first four)
#'
#' Computes the first four sample L-moments and L-moment ratios for a data
#' vector using the unbiased PWM estimator (Hosking 1990, eq. 2.2).
#'
#' @param x       Numeric vector. NAs are removed.
#' @param sort_x  Logical. If `FALSE`, assumes `x` is already sorted ascending.
#'
#' @return A named list:
#'   \describe{
#'     \item{l1}{First L-moment (mean).}
#'     \item{l2}{Second L-moment (L-scale; half the mean absolute difference).}
#'     \item{l3}{Third L-moment.}
#'     \item{l4}{Fourth L-moment.}
#'     \item{t2}{L-CV = l2 / l1.}
#'     \item{t3}{L-skewness = l3 / l2.}
#'     \item{t4}{L-kurtosis = l4 / l2.}
#'     \item{n}{Sample size after NA removal.}
#'   }
#'
#' @references Hosking (1990); Hosking & Wallis (1997) Appendix.
#' @export
sample_lmom <- function(x, sort_x = TRUE) {
  x <- x[!is.na(x)]
  n <- length(x)
  if (n < 4L) stop("sample_lmom: need at least 4 non-NA values.", call. = FALSE)
  if (sort_x) x <- sort(x)

  # Probability weighted moments b0..b3 (unbiased; Hosking 1990 eq 2.2)
  i   <- seq_len(n)
  b0  <- mean(x)
  b1  <- sum(x * (i - 1)) / (n * (n - 1))
  b2  <- sum(x * (i - 1) * (i - 2)) / (n * (n - 1) * (n - 2))
  b3  <- sum(x * (i - 1) * (i - 2) * (i - 3)) /
         (n * (n - 1) * (n - 2) * (n - 3))

  l1  <-  b0
  l2  <-  2 * b1 - b0
  l3  <-  6 * b2 - 6 * b1 + b0
  l4  <- 20 * b3 - 30 * b2 + 12 * b1 - b0

  list(
    l1 = l1, l2 = l2, l3 = l3, l4 = l4,
    t2 = l2 / l1,
    t3 = l3 / l2,
    t4 = l4 / l2,
    n  = n
  )
}

# =============================================================================
# SECTION 2 : DISTRIBUTION PARAMETER ESTIMATION BY L-MOMENTS
# =============================================================================

# ---- Generalised Logistic (GLO) -------------------------------------------
# FEH recommended distribution for GB flood frequency (Robson & Reed 1999).
# Quantile function: x(F) = xi + alpha * [1 - ((1-F)/F)^k] / k
# k = 0 gives the Logistic distribution.
#
# L-moment relations (Hosking & Wallis 1997, Table A2):
#   l1   = xi + alpha * (1/k - pi / sin(pi*k))
#   l2   = alpha * pi * k / (sin(pi*k) * Gamma(1+k) * Gamma(1-k))
#   tau3 = -k   (exact)
#
# @param lmom  Named list from sample_lmom()
# @return list(xi, alpha, k)  with class "GloParams"
.glo_fit_lmom <- function(lmom) {
  k     <- -lmom$t3                        # exact from tau3
  if (abs(k) < 1e-6) {
    # Logistic limit
    alpha <- lmom$l2
    xi    <- lmom$l1
  } else {
    pk    <- pi * k
    alpha <- lmom$l2 * sin(pk) / pk        # exact
    xi    <- lmom$l1 - alpha * (1/k - pi / sin(pk))
  }
  structure(list(xi = xi, alpha = alpha, k = k), class = "GloParams")
}

# Every fit below returns the parameters of the distribution whose first two L-moments are l1 and l2
# and whose L-skewness is t3 (and, for the Kappa, whose L-kurtosis is t4). Where the relation between
# the shape and the L-skewness has a closed form it is used. Where it has none (the generalised
# normal, Pearson III and Kappa) the shape is solved numerically against L-moments computed by
# quadrature from the definition, lambda_r = integral of Q(u) P*_{r-1}(u) du, so no published
# rational approximation is involved. The tests recover the input L-moments by an independent
# quadrature.

# Shifted Legendre weights for the first four L-moments, on u in (0, 1).
.lm_weights <- list(function(u) 1 + 0 * u, function(u) 2 * u - 1,
                    function(u) 6 * u^2 - 6 * u + 1,
                    function(u) 20 * u^3 - 30 * u^2 + 12 * u - 1)

# The first r L-moments of a quantile function Q(u), by quadrature.
.lmom_quad <- function(Q, r = 4L) {
  vapply(.lm_weights[seq_len(r)], function(w) {
    stats::integrate(function(u) Q(u) * w(u), 0, 1, rel.tol = 1e-10, abs.tol = 1e-12,
                     subdivisions = 2000L, stop.on.error = FALSE)$value
  }, numeric(1))
}

# Find the shape in [lo, hi] at which g(shape) equals target, or stop with a clear message.
.solve_shape <- function(g, target, lo, hi, what) {
  glo <- g(lo) - target
  ghi <- g(hi) - target
  if (!is.finite(glo) || !is.finite(ghi) || glo * ghi > 0) {
    stop("The L-skewness ", format(round(target, 4)), " is outside the range the ", what,
         " distribution can reach.", call. = FALSE)
  }
  stats::uniroot(function(k) g(k) - target, c(lo, hi), tol = 1e-12)$root
}

# ---- Generalised Extreme Value (GEV) --------------------------------------
# Quantile function: x(F) = xi + alpha * [1 - (-log F)^k] / k, k = 0 the Gumbel.
# l2   = alpha * (1 - 2^(-k)) * Gamma(1+k) / k
# tau3 = 2(1 - 3^(-k))/(1 - 2^(-k)) - 3, exact, so k is found by solving it.
.gev_fit_lmom <- function(lmom) {
  t3 <- lmom$t3
  t3_k <- function(k) if (abs(k) < 1e-9) 2 * log(3) / log(2) - 3 else
    2 * (1 - 3^(-k)) / (1 - 2^(-k)) - 3
  k <- .solve_shape(t3_k, t3, -0.999, 60, "GEV")
  if (abs(k) < 1e-9) {
    alpha <- lmom$l2 / log(2)
    xi <- lmom$l1 - 0.5772156649015329 * alpha
    k <- 0
  } else {
    alpha <- lmom$l2 * k / ((1 - 2^(-k)) * gamma(1 + k))
    xi <- lmom$l1 - alpha * (1 - gamma(1 + k)) / k
  }
  structure(list(xi = xi, alpha = alpha, k = k), class = "GevParams")
}

# ---- Gumbel (EV1) ----------------------------------------------------------
# x(F) = xi - alpha * log(-log F). The L-skewness is fixed at 2 log(3)/log(2) - 3 = 0.1699, so t3
# is not used.
.gumbel_fit_lmom <- function(lmom) {
  alpha <- lmom$l2 / log(2)
  structure(list(xi = lmom$l1 - 0.5772156649015329 * alpha, alpha = alpha, k = 0),
            class = "GumbelParams")
}

# ---- Generalised Normal (GNO) ---------------------------------------------
# x(F) = xi + alpha * [1 - exp(-k z)] / k, z = qnorm(F); k = 0 the normal.
# Standardised moments (xi = 0, alpha = 1) by quadrature over z.
.gno_std <- function(k) {
  if (abs(k) < 1e-7) return(c(m1 = 0, m2 = 1 / sqrt(pi), t3 = 0))
  # (1 - exp(-k z)) dnorm(z) = dnorm(z) - exp(k^2/2) dnorm(z + k), written so neither term overflows.
  f <- function(w) stats::integrate(function(z) {
    (stats::dnorm(z) - exp(k^2 / 2 + stats::dnorm(z + k, log = TRUE))) / k * w(stats::pnorm(z))
  }, -Inf, Inf, rel.tol = 1e-10, subdivisions = 2000L)$value
  m2 <- f(.lm_weights[[2]])
  c(m1 = (1 - exp(k^2 / 2)) / k, m2 = m2, t3 = f(.lm_weights[[3]]) / m2)
}
.gno_fit_lmom <- function(lmom) {
  k <- .solve_shape(function(k) .gno_std(k)[["t3"]], lmom$t3, -4, 4, "generalised normal")
  s <- .gno_std(k)
  alpha <- lmom$l2 / s[["m2"]]
  structure(list(xi = lmom$l1 - alpha * s[["m1"]], alpha = alpha, k = k), class = "GnoParams")
}

# ---- Pearson Type III (PE3) ------------------------------------------------
# x(F) = mu + sigma * q(F), q the standardised (mean 0, variance 1) Pearson III of skewness gamma.
# L-moments by quadrature over u.
.pe3_std_q <- function(gamma_v) {
  if (abs(gamma_v) < 1e-7) return(function(u) stats::qnorm(u))
  a <- 4 / gamma_v^2
  if (gamma_v > 0) function(u) (stats::qgamma(u, a) - a) / sqrt(a)
  else function(u) -(stats::qgamma(1 - u, a) - a) / sqrt(a)
}
.pe3_std <- function(gamma_v) {
  v <- .lmom_quad(.pe3_std_q(gamma_v), 3L)
  c(m2 = v[2], t3 = v[3] / v[2])
}
.pe3_fit_lmom <- function(lmom) {
  g <- .solve_shape(function(g) .pe3_std(g)[["t3"]], lmom$t3, -8, 8, "Pearson III")
  sigma <- lmom$l2 / .pe3_std(g)[["m2"]]
  structure(list(mu = lmom$l1, sigma = sigma, gamma = g), class = "Pe3Params")
}

# ---- Generalised Pareto (GPA) ----------------------------------------------
# x(F) = xi + alpha * [1 - (1 - F)^k] / k (Hosking and Wallis 1997); k = 0 the exponential.
# tau3 = (1 - k)/(3 + k), l2 = alpha/((1 + k)(2 + k)), l1 = xi + alpha/(1 + k).
.gpa_fit_lmom <- function(lmom) {
  k <- (1 - 3 * lmom$t3) / (1 + lmom$t3)
  alpha <- (1 + k) * (2 + k) * lmom$l2
  structure(list(xi = lmom$l1 - (2 + k) * lmom$l2, alpha = alpha, k = k), class = "GpaParams")
}

# ---- Kappa (4 parameters) ---------------------------------------------------
# x(F) = xi + alpha * [1 - ((1 - F^h)/h)^k] / k. h = -1 is the GLO, h = 0 the GEV and h = 1 the GPA.
# k and h are found so that the L-skewness and L-kurtosis match; xi and alpha then follow. There is
# no closed form, so the fit is numerical, and it stops with a message when no (k, h) in the
# search range reaches both ratios.
.kap_std_q <- function(k, h) {
  function(u) {
    b <- if (abs(h) < 1e-9) -log(u) else (1 - u^h) / h
    if (abs(k) < 1e-9) -log(b) else (1 - b^k) / k
  }
}
.kap_fit_lmom <- function(lmom) {
  if (is.null(lmom$t4) || !is.finite(lmom$t4)) {
    stop("The Kappa fit needs the L-kurtosis, t4.", call. = FALSE)
  }
  obj <- function(par) {
    v <- tryCatch(.lmom_quad(.kap_std_q(par[1], par[2]), 4L), error = function(e) rep(NA_real_, 4))
    if (any(!is.finite(v)) || v[2] <= 0) return(1e6)
    (v[3] / v[2] - lmom$t3)^2 + (v[4] / v[2] - lmom$t4)^2
  }
  gev_k <- tryCatch(.gev_fit_lmom(lmom)$k, error = function(e) 0)
  starts <- list(c(gev_k, 0), c(-lmom$t3, -0.5), c(0.2, 0.5), c(-0.2, 0.2), c(0.5, 1))
  best <- NULL
  for (s in starts) {
    r <- tryCatch(stats::optim(s, obj, method = "L-BFGS-B", lower = c(-0.9, -0.999),
                               upper = c(1.5, 3), control = list(factr = 1e3, pgtol = 1e-12)),
                  error = function(e) NULL)
    if (!is.null(r) && (is.null(best) || r$value < best$value)) best <- r
    if (!is.null(best) && best$value < 1e-14) break
  }
  if (is.null(best) || best$value > 1e-10) {
    stop("No Kappa distribution with k in [-0.9, 1.5] and h in [-0.999, 3] has L-skewness ",
         format(round(lmom$t3, 4)), " and L-kurtosis ", format(round(lmom$t4, 4)), ".",
         call. = FALSE)
  }
  k <- best$par[1]
  h <- best$par[2]
  v <- .lmom_quad(.kap_std_q(k, h), 2L)
  alpha <- lmom$l2 / v[2]
  structure(list(xi = lmom$l1 - alpha * v[1], alpha = alpha, k = k, h = h), class = "KapParams")
}

# =============================================================================
# SECTION 3 : QUANTILE FUNCTIONS
# =============================================================================

#' GLO quantile function
#'
#' @param p      Non-exceedance probability (or vector).
#' @param params A `GloParams` list (xi, alpha, k) or equivalent.
#' @return Quantile(s) at probability p.
#' @export
qglo <- function(p, params) {
  p <- pmax(1e-12, pmin(1 - 1e-12, p))
  k <- params$k
  if (abs(k) < 1e-8) {
    params$xi - params$alpha * log((1 - p) / p)
  } else {
    params$xi + params$alpha * (1 - ((1 - p) / p)^k) / k
  }
}

#' GEV quantile function
#'
#' @inheritParams qglo
#' @export
qgev <- function(p, params) {
  p <- pmax(1e-12, pmin(1 - 1e-12, p))
  k <- params$k
  if (abs(k) < 1e-8) {
    params$xi - params$alpha * log(-log(p))
  } else {
    params$xi + params$alpha * (1 - (-log(p))^k) / k
  }
}

#' GNO quantile function
#'
#' @inheritParams qglo
#' @export
qgno <- function(p, params) {
  k <- params$k
  z <- qnorm(p)
  if (abs(k) < 1e-8) {
    params$xi + params$alpha * z
  } else {
    params$xi + params$alpha * (1 - exp(-k * z)) / k
  }
}

#' Gumbel quantile function
#'
#' @inheritParams qglo
#' @export
qgumbel <- function(p, params) {
  p <- pmax(1e-12, pmin(1 - 1e-12, p))
  params$xi - params$alpha * log(-log(p))
}

#' Pearson type III quantile function
#'
#' @param p Non-exceedance probability.
#' @param params A list with `mu` (mean), `sigma` (standard deviation) and `gamma` (skewness).
#' @export
qpe3 <- function(p, params) {
  p <- pmax(1e-12, pmin(1 - 1e-12, p))
  params$mu + params$sigma * .pe3_std_q(params$gamma)(p)
}

#' Generalised Pareto quantile function
#'
#' @inheritParams qglo
#' @export
qgpa <- function(p, params) {
  p <- pmax(1e-12, pmin(1 - 1e-12, p))
  k <- params$k
  if (abs(k) < 1e-8) params$xi - params$alpha * log(1 - p)
  else params$xi + params$alpha * (1 - (1 - p)^k) / k
}

#' Kappa quantile function
#'
#' @param p Non-exceedance probability.
#' @param params A list with `xi`, `alpha`, `k` and `h`.
#' @export
qkap <- function(p, params) {
  p <- pmax(1e-12, pmin(1 - 1e-12, p))
  params$xi + params$alpha * .kap_std_q(params$k, params$h)(p)
}

# Distributions the single-site and pooled fits can use, and their names.
.dist_names <- c(glo = "generalised logistic", gev = "generalised extreme value",
                 gumbel = "Gumbel", gno = "generalised normal", pe3 = "Pearson type III",
                 gpa = "generalised Pareto", kap = "Kappa")

# Fit by name from a list with l1, l2, t3 (and t4 for the Kappa).
.dist_fit <- function(lmom, dist) {
  switch(dist, glo = .glo_fit_lmom(lmom), gev = .gev_fit_lmom(lmom),
         gumbel = .gumbel_fit_lmom(lmom), gno = .gno_fit_lmom(lmom), pe3 = .pe3_fit_lmom(lmom),
         gpa = .gpa_fit_lmom(lmom), kap = .kap_fit_lmom(lmom),
         stop("Unknown distribution: ", dist, ". Use one of ", paste(names(.dist_names),
                                                                     collapse = ", "), ".",
              call. = FALSE))
}

# Quantiles by name.
.dist_q <- function(p, params, dist) {
  switch(dist, glo = qglo(p, params), gev = qgev(p, params), gumbel = qgumbel(p, params),
         gno = qgno(p, params), pe3 = qpe3(p, params), gpa = qgpa(p, params),
         kap = qkap(p, params),
         stop("Unknown distribution: ", dist, call. = FALSE))
}

# =============================================================================
# SECTION 4 : L-MOMENT RATIO DIAGRAM BOUNDS (for goodness-of-fit)
# =============================================================================

# Theoretical (tau3, tau4) for GLO, GEV, GNO, PE3 at a grid of k values
# Used by fit_diagnostic() to plot where the sample sits relative to
# theoretical lines.

#' L-moment ratio diagram data for common FEH distributions
#'
#' @return A `data.table` with columns `dist`, `t3`, `t4`.
#' @export
lmrd_theoretical <- function() {
  k_seq <- seq(-0.5, 0.5, by = 0.01)

  # GLO: tau4 = (1 + 5*k^2) / 6  (Hosking & Wallis 1997)
  glo_t3 <- -k_seq
  glo_t4 <- (1 + 5 * k_seq^2) / 6

  # GEV: approximate tau4 from tau3
  gev_t3 <- seq(-0.4, 0.8, by = 0.01)
  # Polynomial approximation (Hosking & Wallis 1997, Table A2)
  gev_t4 <- 0.10701 + 0.11090 * gev_t3 + 0.84838 * gev_t3^2 -
             0.06669 * gev_t3^3 - 0.00567 * gev_t3^4

  data.table::rbindlist(list(
    data.table::data.table(dist = "GLO", t3 = glo_t3, t4 = glo_t4),
    data.table::data.table(dist = "GEV", t3 = gev_t3, t4 = gev_t4)
  ))
}
