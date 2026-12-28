# ============================================================ #
# Tool:         postproc_core
# Description:  The arithmetic of 7_postprocessing that needs no AR classes: assess()'s
#               criteria at a model's step, the fixed-lead correction for a whole series, the
#               scores, the recommendation rule, the Ljung-Box statistic and the partial
#               autocorrelation over gaps, and the floods' rising limbs and recessions
# Flode Module: reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-12-06
# Tier:         1
# Inputs:       Plain vectors and data frames
# Outputs:      Vectors, lists and data frames for postprocess_site()
# Dependencies: stats
# ============================================================ #

# assess()'s criteria, in model steps, for a model's step. reach.postproc sets them for
# 15-minute steps: a root may decay for 240 steps (60 hours) at most, and at least one must
# decay for 8 steps (2 hours). At another step the same hours give other numbers of steps.
.pp_criteria <- function(step_minutes) {
  .check(.scalar(step_minutes, 0, strict = TRUE), "step_minutes must be a positive number")
  list(maximum_decay_time = 60 * 60 / step_minutes,
       minimum_useful_decay_time = 2 * 60 / step_minutes)
}

# The weights that give an AR set's correction lead steps ahead from the last order errors,
# newest first. Each forecast error is the coefficients (Deltares convention) times the order
# errors before it, so a forecast is linear in the errors it starts from; the weights are the
# forecast from each unit error in turn.
.pp_lead_weights <- function(coefficients, lead) {
  p <- length(coefficients)
  .check(p >= 1 && all(is.finite(coefficients)), "coefficients must be finite numbers")
  .check(.scalar(lead, 1) && lead == round(lead), "lead must be a whole number of steps, 1 or more")
  vapply(seq_len(p), function(k) {
    state <- replace(numeric(p), k, 1)
    for (step in seq_len(lead)) state <- c(sum(coefficients * state), state[-p])
    state[1]
  }, numeric(1))
}

# The correction lead steps ahead at every row of a series of errors: at row i, from the errors
# at rows i - lead, i - lead - 1, and so on, as reach.postproc::fixed_lead_ar() gives it, but
# for the whole series at once. NA where any of those errors is missing or before the start.
.pp_fixed_lead <- function(errors, coefficients, lead) {
  w <- .pp_lead_weights(coefficients, lead)
  n <- length(errors)
  out <- numeric(n)
  for (k in seq_along(w)) {
    shift <- lead + k - 1L
    lagged <- if (shift >= n) {
      rep(NA_real_, n)
    } else {
      c(rep(NA_real_, shift), errors[seq_len(n - shift)])
    }
    out <- out + w[k] * lagged
  }
  out
}

# Mean absolute errors with and without updating, over the rows where the observed flow, the
# simulated flow and the correction are all known.
.pp_mae <- function(observed, simulated, correction, rows) {
  rows <- rows[is.finite(observed[rows]) & is.finite(simulated[rows]) &
                 is.finite(correction[rows])]
  if (!length(rows)) return(c(steps = 0, mae_none = NA_real_, mae_updated = NA_real_))
  c(steps = length(rows),
    mae_none = mean(abs(observed[rows] - simulated[rows])),
    mae_updated = mean(abs(observed[rows] - simulated[rows] - correction[rows])))
}

# The recommendation (dev/postprocessing-plan.md, decision 5): of the sets that may be recommended
# and pass assess(), the one with the lowest error at the key lead time; a simpler set within
# tolerance of it wins; none when none beats no updating. scores has one row a set: set,
# eligible, passed, mae_updated and mae_none. Returns the set's name, or NA, and the reason.
.pp_recommend <- function(scores, tolerance = 0.02, simplest_first = .postproc_sets) {
  ok <- scores$eligible & scores$passed & is.finite(scores$mae_updated)
  if (!any(ok)) {
    return(list(set = NA_character_,
                reason = "No set both passes the checks and may be recommended."))
  }
  ok <- ok & scores$mae_updated < scores$mae_none
  if (!any(ok)) {
    return(list(set = NA_character_,
                reason = "No set that passes the checks beats no updating at the key lead time."))
  }
  best <- min(scores$mae_updated[ok])
  near <- scores$set[ok & scores$mae_updated <= best * (1 + tolerance)]
  chosen <- simplest_first[simplest_first %in% near][1]
  lowest <- scores$set[ok][which.min(scores$mae_updated[ok])]
  list(set = chosen,
       reason = if (identical(chosen, lowest)) {
         "The lowest error at the key lead time of the sets that pass the checks."
       } else {
         sprintf(paste("Within %g%% of the lowest error (%s), and simpler, so it wins."),
                 100 * tolerance, lowest)
       })
}

# The Ljung-Box statistic from a series' autocorrelation, with missing steps passed over, as
# stats::Box.test() gives it for a series with none: n (n + 2) times the sum over the lags of
# the squared autocorrelation over n - lag, n the steps known; chi-squared on lags - fitdf
# degrees of freedom.
.pp_ljung_box <- function(x, lags, fitdf = 0) {
  n <- sum(is.finite(x))
  .check(n > lags + 1, "too few steps for the Ljung-Box statistic")
  r <- stats::acf(x, lag.max = lags, plot = FALSE, na.action = stats::na.pass)$acf[-1]
  q <- n * (n + 2) * sum(r^2 / (n - seq_len(lags)))
  df <- lags - fitdf
  c(statistic = q, df = df, p_value = stats::pchisq(q, df, lower.tail = FALSE), steps = n)
}

# The partial autocorrelation of a series in pieces, by Burg's method. stats::pacf() assumes one
# unbroken series: fed the autocorrelation of floods with gaps between them, it can give values
# far beyond 1. Here each lag's value is 2 sum(f b) / sum(f^2 + b^2) over the pairs within a
# piece, f and b the errors of predicting each step from the steps after and before it, so it is
# never beyond 1. With no gaps it is close to stats::pacf(). After de Waele and Broersen (2000),
# "The Burg algorithm for segments", IEEE Transactions on Signal Processing 48(10).
.pp_partial_acf <- function(x, lags) {
  value <- rep(NA_real_, lags)
  x[!is.finite(x)] <- NA
  forward <- backward <- x - mean(x, na.rm = TRUE)
  for (k in seq_len(min(lags, length(x) - 1))) {
    f <- forward[-1]
    b <- backward[-length(backward)]
    size <- sum(f^2 + b^2, na.rm = TRUE)
    if (size <= 0) break
    value[k] <- 2 * sum(f * b, na.rm = TRUE) / size
    forward <- f - value[k] * b
    backward <- b - value[k] * f
  }
  value
}

# How many pairs of steps a series has at each lag, both steps and all between them known.
.pp_lag_pairs <- function(x, lags) {
  runs <- rle(is.finite(x))
  pieces <- runs$lengths[runs$values]
  vapply(seq_len(lags), function(k) sum(pmax(pieces - k, 0)), 0)
}

# A series' autocorrelation and partial autocorrelation at each lag. A lag with fewer pairs than
# ten times its own length rests on a few long floods, so it is left missing.
.pp_lag_structure <- function(x, lags) {
  acf <- stats::acf(x, lag.max = lags, plot = FALSE, na.action = stats::na.pass)$acf[-1]
  few <- .pp_lag_pairs(x, lags) < 10 * seq_len(lags)
  data.frame(acf = replace(acf, few, NA), pacf = replace(.pp_partial_acf(x, lags), few, NA))
}

# The rows of each flood's rising limb (start to peak) and recession (peak to end).
.pp_limbs <- function(start, peak, end) {
  list(rising = unlist(Map(seq.int, start, peak)),
       recession = unlist(Map(seq.int, peak, end)))
}

# ---- ARMA sets (0.77.0) ------------------------------------------------------------------

# The weights an ARMA set's forecast lead steps ahead puts on the last p errors and the last q
# innovations, newest first: the forecast from each unit state in turn, with no innovation
# after the origin. The model is e_t = sum a_i e_{t-i} + r_t + sum b_j r_{t-j}. With no MA part
# the error weights are .pp_lead_weights()'s.
.pp_arma_lead_weights <- function(a, b, lead) {
  p <- length(a)
  q <- length(b)
  .check(p >= 1 && all(is.finite(a)) && all(is.finite(b)), "coefficients must be finite numbers")
  .check(.scalar(lead, 1) && lead == round(lead), "lead must be a whole number of steps, 1 or more")
  forecast <- function(e, r) {
    value <- 0
    for (step in seq_len(lead)) {
      value <- sum(a * e) + if (q) sum(b * r) else 0
      e <- c(value, e[-p])[seq_len(p)]
      if (q) r <- c(0, r[-q])[seq_len(q)]
    }
    value
  }
  list(errors = vapply(seq_len(p), function(k) {
         forecast(replace(numeric(p), k, 1), numeric(q))
       }, numeric(1)),
       innovations = vapply(seq_len(q), function(j) {
         forecast(numeric(p), replace(numeric(q), j, 1))
       }, numeric(1)))
}

# x shifted down by k rows, NA filling the top.
.pp_shift <- function(x, k) {
  n <- length(x)
  if (k >= n) return(rep(NA_real_, n))
  c(rep(NA_real_, k), x[seq_len(n - k)])
}

# An ARMA set's correction lead steps ahead at every row, from the errors and innovations
# known lead steps earlier, as reach.postproc::fixed_lead_arma() gives it. With no MA part it
# is .pp_fixed_lead(). NA where any error or innovation it needs is missing.
.pp_fixed_lead_arma <- function(errors, innovations, a, b, lead) {
  if (!length(b)) return(.pp_fixed_lead(errors, a, lead))
  .check(length(innovations) == length(errors), "innovations must be as long as errors")
  w <- .pp_arma_lead_weights(a, b, lead)
  out <- numeric(length(errors))
  for (k in seq_along(w$errors)) out <- out + w$errors[k] * .pp_shift(errors, lead + k - 1L)
  for (j in seq_along(w$innovations)) {
    out <- out + w$innovations[j] * .pp_shift(innovations, lead + j - 1L)
  }
  out
}

# ---- The band from the innovations (item 14) ---------------------------------------------

# The first n impulse weights psi_0 .. psi_{n-1} of an ARMA set: psi_0 = 1 and
# psi_j = sum_i a_i psi_{j-i} + b_j. A forecast lead steps ahead misses by
# r_{t+L} + psi_1 r_{t+L-1} + ... + psi_{L-1} r_{t+1}, so its variance is sigma^2 times the sum
# of the first L squared weights.
.pp_psi <- function(a, b = numeric(), n) {
  psi <- numeric(n)
  psi[1] <- 1
  for (j in seq_len(n - 1L)) {
    ar <- sum(a[seq_len(min(j, length(a)))] * psi[j + 1L - seq_len(min(j, length(a)))])
    psi[j + 1L] <- ar + if (j <= length(b)) b[j] else 0
  }
  psi
}

# The half-width of the band lead steps ahead: the normal quantile for the level times sigma
# times the root of the summed squared impulse weights.
.pp_band_halfwidth <- function(sigma, a, b, lead, level = 0.95) {
  stats::qnorm((1 + level) / 2) * sigma * sqrt(sum(.pp_psi(a, b, lead)^2))
}

# ---- Box-Cox (item 9) ----------------------------------------------------------------------

# The Box-Cox transformation as FEWS documents it: (q^lambda - 1) / lambda, the natural log
# when lambda is 0, and no offset. A flow of 0 or less has no log: NA when lambda is 0.
.pp_boxcox <- function(q, lambda) {
  .check(.scalar(lambda, 0, 1), "lambda must be between 0 and 1")
  if (lambda == 0) return(ifelse(q > 0, log(pmax(q, .Machine$double.xmin)), NA_real_))
  ifelse(q >= 0, (pmax(q, 0)^lambda - 1) / lambda, NA_real_)
}

# Its inverse. A transformed value below -1 / lambda has no flow: 0, the lowest there is.
.pp_boxcox_inverse <- function(z, lambda) {
  .check(.scalar(lambda, 0, 1), "lambda must be between 0 and 1")
  if (lambda == 0) return(exp(z))
  base <- lambda * z + 1
  ifelse(base > 0, pmax(base, 0)^(1 / lambda), 0)
}

