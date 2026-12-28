# ============================================================ #
# Tool:         test-postprocessing
# Description:  The error correction, 7_postprocessing: its settings and template; assess()'s
#               criteria at 15 and 60 minutes; the fixed-lead correction, the scores, the
#               recommendation rule and the Ljung-Box statistic, each by hand; and the module
#               end to end on the practice site, skipped without reach.postproc
# Flode Module: reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-12-06
# Tier:         1
# Inputs:       inst/examples/postproc.yml; the practice site of helper-practice-site.R
# Outputs:      None
# Dependencies: testthat, yaml
# ============================================================ #

template <- function() system.file("examples", "postproc.yml", package = "reach.hydro")

# Writes YAML lines to a temporary postproc.yml and returns its path.
postproc_file <- function(lines, env = parent.frame()) {
  file <- tempfile("postproc-", fileext = ".yml")
  writeLines(lines, file)
  defer_to(function() unlink(file), env)
  file
}

# Guards: the template and the defaults stay in step
test_that("the template reads back as the defaults", {
  s <- read_postproc_settings(template())
  expect_s3_class(s, "pdm_postproc_settings")
  expect_identical(names(unclass(s)), names(.postproc_defaults()))
  defaults <- .postproc_defaults()
  for (key in names(defaults)) expect_equal(s[[key]], defaults[[key]], info = key)
  # A folder stands for the postproc.yml in it.
  folder <- tempfile("postproc-folder-")
  dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  file.copy(template(), file.path(folder, "postproc.yml"))
  expect_equal(unclass(read_postproc_settings(folder)), unclass(s), ignore_attr = TRUE)
})

test_that("a key may sit at the top level or in any group", {
  s <- read_postproc_settings(postproc_file(c("key_lead_h: 3", "feh:", "  order: 2")))
  expect_identical(s$key_lead_h, 3)
  expect_identical(s$order, 2)
  # Candidates come back simplest first, whatever order they are given in.
  s <- read_postproc_settings(postproc_file("candidates: [fitted, default]"))
  expect_identical(s$candidates, c("default", "fitted"))
})

test_that("every problem is reported at once", {
  # A key the module does not know stops the reading at once, naming it.
  expect_error(read_postproc_settings(postproc_file("colour: red")), "colour")
  file <- postproc_file(c("lead_times_h: [1, 3]", "horizon_days: null", "key_lead_h: 2", "order: 4",
                          "candidates: [default, tjar]", "propwet: 0.4", "ma_order: 3",
                          "boxcox_lambda: 2", "warning_thresholds_m3s: [5, -1]"))
  err <- tryCatch(read_postproc_settings(file), error = conditionMessage)
  expect_match(err, "key_lead_h must be one of lead_times_h (1, 3), not 2.", fixed = TRUE)
  expect_match(err, "order must be 2 or 3", fixed = TRUE)
  expect_match(err, "candidates must name one or more of default, family, fitted, arma",
               fixed = TRUE)
  expect_match(err, "ma_order must be 1 or 2", fixed = TRUE)
  expect_match(err, "boxcox_lambda must be a power from 0", fixed = TRUE)
  expect_match(err, "warning_thresholds_m3s must be flows in m3/s", fixed = TRUE)
  expect_match(err, "give all three, or none (dplbar, dpsbar missing)", fixed = TRUE)
})

test_that("settings changed in R are checked again", {
  s <- read_postproc_settings(template())
  s$key_lead_h <- 4
  expect_identical(read_postproc_settings(s)$key_lead_h, 4)
  s$key_lead_h <- 7
  expect_error(read_postproc_settings(s), "key_lead_h must be one of lead_times_h")
})

# Guards: assess()'s criteria in model steps, from the hours reach.postproc sets for 15 minutes
test_that("the criteria are 60 and 2 hours at any step", {
  # 15 minutes: 60 h is 240 steps and 2 h is 8, reach.postproc's own defaults.
  expect_identical(.pp_criteria(15), list(maximum_decay_time = 240,
                                          minimum_useful_decay_time = 8))
  # Hourly: 60 and 2 steps.
  expect_identical(.pp_criteria(60), list(maximum_decay_time = 60,
                                          minimum_useful_decay_time = 2))
  expect_identical(.pp_lead_steps(c(1, 2, 0.5), dt = 1), c(1L, 2L, NA))
  expect_identical(.pp_lead_steps(c(1, 2, 0.5), dt = 0.25), c(4L, 8L, 2L))
})

# Guards: the fixed-lead correction, by hand
test_that("the lead weights are the forecast from each unit error", {
  # AR(1), a = 0.9: three steps ahead, 0.9^3 = 0.729.
  expect_equal(.pp_lead_weights(0.9, 3), 0.729)
  # AR(2), a = (0.5, 0.3), from errors e0 (newest) and e-1:
  #   e1 = 0.5 e0 + 0.3 e-1
  #   e2 = 0.5 e1 + 0.3 e0 = 0.55 e0 + 0.15 e-1
  expect_equal(.pp_lead_weights(c(0.5, 0.3), 1), c(0.5, 0.3))
  expect_equal(.pp_lead_weights(c(0.5, 0.3), 2), c(0.55, 0.15))
})

test_that("the correction at each row comes from the errors lead steps before", {
  # AR(1), a = 0.5, two steps ahead: a weight of 0.25 on the error two rows back.
  expect_equal(.pp_fixed_lead(c(1, 2, 3, 4, 5), 0.5, 2), c(NA, NA, 0.25, 0.5, 0.75))
  # AR(2), a = (0.5, 0.3), one step ahead: 0.5 e[i-1] + 0.3 e[i-2]; a missing error spoils
  # both rows it feeds.
  expect_equal(.pp_fixed_lead(c(1, 2, NA, 4, 5), c(0.5, 0.3), 1),
               c(NA, NA, 0.5 * 2 + 0.3 * 1, NA, NA))
  # A lead longer than the series: nothing to start from.
  expect_true(all(is.na(.pp_fixed_lead(c(1, 2), 0.5, 3))))
})

test_that("the correction matches reach.postproc's fixed_lead_ar()", {
  skip_if_not_installed("reach.postproc")
  set.seed(4)
  n <- 60
  observed <- 10 + cumsum(stats::rnorm(n, 0, 0.3))
  simulated <- observed - stats::filter(stats::rnorm(n, 0, 0.2), 0.8, "recursive")
  data <- data.frame(date_time = seq(as.POSIXct("2020-01-01", tz = "UTC"), by = 900,
                                     length.out = n),
                     observed = observed, simulated = as.numeric(simulated))
  set <- reach.postproc::default_ar_parameters()
  theirs <- reach.postproc::fixed_lead_ar(set, data, lead_times_minutes = c(15, 60, 120),
                                          time_step_minutes = 15)@series
  for (L in c(1L, 4L, 8L)) {
    ours <- .pp_fixed_lead(data$observed - data$simulated, set@coefficients, L)
    expect_equal(ours, theirs$ar_error[theirs$lead_time_minutes == 15 * L], info = L)
  }
})

test_that("the scores leave out rows with anything missing", {
  observed <- c(2, 4, 6)
  simulated <- c(1, 4, 8)
  correction <- c(1, NA, -1)
  # Rows 1 and 3. No updating: |2 - 1| and |6 - 8|, mean 1.5. Updated: |2 - 1 - 1| = 0 and
  # |6 - 8 + 1| = 1, mean 0.5.
  expect_equal(.pp_mae(observed, simulated, correction, 1:3),
               c(steps = 2, mae_none = 1.5, mae_updated = 0.5))
  expect_equal(.pp_mae(observed, simulated, correction, 2L)[["steps"]], 0)
})

# Guards: the recommendation rule (dev/postprocessing-plan.md, decision 5)
test_that("the lowest error wins, unless a simpler set is within 2%", {
  scores <- function(passed, mae, eligible = c(TRUE, TRUE, TRUE), none = 0.5) {
    data.frame(set = c("default", "family", "fitted"), eligible = eligible, passed = passed,
               mae_updated = mae, mae_none = none)
  }
  # The fitted set is lowest, 0.090; 2% above it is 0.0918, which neither other set meets.
  r <- .pp_recommend(scores(c(TRUE, TRUE, TRUE), c(0.100, 0.099, 0.090)))
  expect_identical(r$set, "fitted")
  expect_match(r$reason, "lowest error")
  # The fitted set is lowest, 0.099; 2% above it is 0.10098, which the family meets (0.100):
  # the family is simpler, so it wins. The default fails the checks.
  r <- .pp_recommend(scores(c(FALSE, TRUE, TRUE), c(0.090, 0.100, 0.099)))
  expect_identical(r$set, "family")
  expect_match(r$reason, "Within 2% of the lowest error (fitted)", fixed = TRUE)
  # The default may not be recommended (a model not at 15 minutes): the family wins though the
  # default is lower.
  r <- .pp_recommend(scores(c(TRUE, TRUE, TRUE), c(0.050, 0.100, 0.120),
                            eligible = c(FALSE, TRUE, TRUE)))
  expect_identical(r$set, "family")
  # None beats no updating: none.
  r <- .pp_recommend(scores(c(TRUE, TRUE, TRUE), c(0.6, 0.7, 0.8)))
  expect_true(is.na(r$set))
  expect_match(r$reason, "beats no updating")
  # None passes: none.
  r <- .pp_recommend(scores(c(FALSE, FALSE, FALSE), c(0.1, 0.1, 0.1)))
  expect_true(is.na(r$set))
  expect_match(r$reason, "passes the checks")
})

test_that("within 2%, an AR set wins over the ARMA set", {
  scores <- function(mae) {
    data.frame(set = c("fitted", "arma"), eligible = TRUE, passed = TRUE, mae_updated = mae,
               mae_none = 0.5)
  }
  # The ARMA set is lowest, 0.100; 2% above it is 0.102, which the fitted set (0.101) meets.
  r <- .pp_recommend(scores(c(0.101, 0.100)))
  expect_identical(r$set, "fitted")
  expect_match(r$reason, "Within 2% of the lowest error (arma)", fixed = TRUE)
  # The ARMA set is lowest, 0.097; 2% above it is 0.09894, which the fitted set (0.101) misses.
  expect_identical(.pp_recommend(scores(c(0.101, 0.097)))$set, "arma")
})

# Guards: the ARMA corrections (dev/postprocessing-plan.md, item 1)
test_that("an ARMA set's lead weights fall on the last errors and innovations", {
  # a = 0.5, b = 0.4. One step ahead: 0.5 e_t + 0.4 r_t. Two steps ahead the next innovation is
  # zero, so 0.5 (0.5 e_t + 0.4 r_t) = 0.25 e_t + 0.2 r_t.
  expect_equal(.pp_arma_lead_weights(0.5, 0.4, 1), list(errors = 0.5, innovations = 0.4))
  expect_equal(.pp_arma_lead_weights(0.5, 0.4, 2), list(errors = 0.25, innovations = 0.2))
  # With no MA part the error weights are the AR set's.
  a <- c(1.765, -0.72625, -0.040656)
  w <- .pp_arma_lead_weights(a, numeric(), 4)
  expect_equal(w$errors, .pp_lead_weights(a, 4))
  expect_length(w$innovations, 0)
})

test_that("the ARMA correction at each row comes from the errors and innovations before it", {
  errors <- c(1, 2, 3, 4)
  # The innovations of e_t = 0.5 e_{t-1} + r_t + 0.4 r_{t-1}: none at row 1;
  # r_2 = 2 - 0.5 * 1 = 1.5; r_3 = 3 - 0.5 * 2 - 0.4 * 1.5 = 1.4;
  # r_4 = 4 - 0.5 * 3 - 0.4 * 1.4 = 1.94.
  r <- c(NA, 1.5, 1.4, 1.94)
  # One step: row 3, 0.5 * 2 + 0.4 * 1.5 = 1.6; row 4, 0.5 * 3 + 0.4 * 1.4 = 2.06.
  expect_equal(.pp_fixed_lead_arma(errors, r, 0.5, 0.4, 1L), c(NA, NA, 1.6, 2.06))
  # Two steps: row 4, from row 2, 0.25 * 2 + 0.2 * 1.5 = 0.8.
  expect_equal(.pp_fixed_lead_arma(errors, r, 0.5, 0.4, 2L), c(NA, NA, NA, 0.8))
  # With no MA part it is the AR correction.
  expect_equal(.pp_fixed_lead_arma(errors, NULL, 0.5, numeric(), 1L),
               .pp_fixed_lead(errors, 0.5, 1L))
})

test_that("the ARMA correction matches reach.postproc's fixed_lead_arma()", {
  skip_if_not_installed("reach.postproc", "0.13.0")
  set.seed(7)
  n <- 80
  observed <- 10 + cumsum(stats::rnorm(n, 0, 0.3))
  simulated <- observed - stats::filter(stats::rnorm(n, 0, 0.2), 0.8, "recursive")
  observed[30] <- NA
  data <- data.frame(date_time = seq(as.POSIXct("2020-01-01", tz = "UTC"), by = 900,
                                     length.out = n),
                     observed = observed, simulated = as.numeric(simulated))
  set <- reach.postproc::arma_parameters(c(0.9, -0.1), 0.3)
  theirs <- reach.postproc::fixed_lead_arma(set, data, lead_times_minutes = c(15, 60))@series
  e <- data$observed - data$simulated
  r <- reach.postproc::arma_innovations(e, set)
  for (L in c(1L, 4L)) {
    ours <- .pp_fixed_lead_arma(e, r, c(0.9, -0.1), 0.3, L)
    expect_equal(ours, theirs$ar_error[theirs$lead_time_minutes == 15 * L], info = L)
  }
})

# Guards: the band the innovations give (item 14)
test_that("the impulse weights and the band follow from the coefficients", {
  # a = 0.5, b = 0.4: psi_0 = 1, psi_1 = 0.5 * 1 + 0.4 = 0.9, psi_2 = 0.5 * 0.9 = 0.45.
  expect_equal(.pp_psi(0.5, 0.4, 3), c(1, 0.9, 0.45))
  # AR(2), a = (1, -0.25): psi_1 = 1, psi_2 = 1 * 1 - 0.25 * 1 = 0.75.
  expect_equal(.pp_psi(c(1, -0.25), numeric(), 3), c(1, 1, 0.75))
  # sigma 2, two steps ahead, 95%: 1.959964 * 2 * sqrt(1 + 0.9^2).
  expect_equal(.pp_band_halfwidth(2, 0.5, 0.4, 2), stats::qnorm(0.975) * 2 * sqrt(1.81))
  # One step ahead the band is the innovation's alone.
  expect_equal(.pp_band_halfwidth(2, 0.5, 0.4, 1, level = 0.9), stats::qnorm(0.95) * 2)
})

# Guards: Box-Cox as FEWS documents it, with no offset (item 9)
test_that("the Box-Cox transformation and its inverse", {
  # lambda 0.5: (4^0.5 - 1) / 0.5 = 2; (0 - 1) / 0.5 = -2.
  expect_equal(.pp_boxcox(c(4, 0), 0.5), c(2, -2))
  expect_equal(.pp_boxcox_inverse(c(2, -2), 0.5), c(4, 0))
  # Below -1 / lambda there is no flow: 0.
  expect_equal(.pp_boxcox_inverse(-3, 0.5), 0)
  # lambda 0 is the natural log, which a flow of 0 does not have.
  expect_equal(.pp_boxcox(c(exp(1), 0), 0), c(1, NA))
  expect_equal(.pp_boxcox_inverse(1, 0), exp(1))
  expect_true(is.na(.pp_boxcox(-1, 0.5)))
})

# Guards: the hand-off as FEWS' parameters block
test_that("the recommended set is written as FEWS' parameters block", {
  f <- .pp_fews_parameters(c(a_1 = 1.8, a_2 = -0.9), 0.3)
  expect_false(f$orderSelection)
  expect_identical(c(f$order_ar, f$order_ma), c(2L, 1L))
  expect_identical(vapply(f$parameters, `[[`, "", "type"), c("ar", "ar", "ma"))
  expect_identical(vapply(f$parameters, `[[`, 0L, "order"), c(1L, 2L, 1L))
  expect_identical(vapply(f$parameters, `[[`, 0, "value"), c(1.8, -0.9, 0.3))
  expect_identical(.pp_fews_parameters(0.8)$order_ma, 0L)
})

test_that("the warning thresholds: postproc.yml's, else site.yml's", {
  pp <- list(warning_thresholds_m3s = c(5, 12))
  th <- .pp_thresholds(pp, list(), NULL, NULL, 1)
  expect_identical(unname(th$levels), c(5, 12))
  expect_identical(th$source, "postproc.yml")
  th <- .pp_thresholds(list(), list(thresholds = data.frame(name = "Alert", value = 7)),
                       NULL, NULL, 1)
  expect_identical(th$levels, c(Alert = 7))
  expect_identical(th$source, "site.yml")
})

# Guards: the Ljung-Box statistic over gaps
test_that("the Ljung-Box statistic is as Box.test() gives it", {
  # x = 1, -1, 1, -1: mean 0, so the lag-1 autocorrelation is (-1 - 1 - 1) / 4 = -0.75 and
  # Q = n (n + 2) r^2 / (n - 1) = 4 * 6 * 0.5625 / 3 = 4.5, on 1 degree of freedom.
  lb <- .pp_ljung_box(c(1, -1, 1, -1), lags = 1)
  expect_equal(lb[["statistic"]], 4.5)
  expect_equal(lb[["df"]], 1)
  expect_equal(lb[["p_value"]], stats::pchisq(4.5, 1, lower.tail = FALSE))
  # With fitdf, fewer degrees of freedom, as Box.test() takes them.
  set.seed(2)
  x <- stats::rnorm(80)
  ref <- stats::Box.test(x, lag = 6, type = "Ljung-Box", fitdf = 3)
  lb <- .pp_ljung_box(x, lags = 6, fitdf = 3)
  expect_equal(lb[["statistic"]], unname(ref$statistic))
  expect_equal(lb[["df"]], 3)
  expect_equal(lb[["p_value"]], ref$p.value)
})

test_that("the partial autocorrelation is Burg's, by hand", {
  # x = 1, -1, 1, -1: mean 0. Lag 1: 2 (-3) / (3 + 3) = -1, which leaves nothing to predict.
  expect_equal(.pp_partial_acf(c(1, -1, 1, -1), 3), c(-1, NA, NA))
  # 1, 2 then a gap then -1, -2: mean 0. Lag 1: 2 (2 + 2) / (4 + 1 + 4 + 1) = 0.8, no pair
  # taken across the gap, and no pair two steps apart.
  expect_equal(.pp_partial_acf(c(1, 2, NA, -1, -2), 2), c(0.8, NA))
  expect_equal(.pp_partial_acf(rep(3, 5), 2), c(NA_real_, NA_real_))
})

test_that("a series in pieces gives the partial autocorrelation it was made with", {
  # e_t = 1.6 e_{t-1} - 0.65 e_{t-2} + r_t: 1.6 / (1 + 0.65) = 0.970 at lag 1, -0.65 at lag 2
  # and nothing after. stats::pacf() went past 1 on the same pieces.
  set.seed(1)
  x <- as.numeric(stats::arima.sim(list(ar = c(1.6, -0.65)), 40000))
  expect_equal(.pp_partial_acf(x, 48), as.numeric(stats::pacf(x, 48, plot = FALSE)$acf),
               tolerance = 0.01)
  pieces <- unlist(lapply(seq(1, 39601, 400), function(s) s + 0:(sample(12:60, 1))))
  x[-pieces] <- NA
  p <- .pp_lag_structure(x, 48)$pacf
  expect_lt(max(abs(p[1:2] - c(1.6 / 1.65, -0.65))), 0.03)
  expect_lt(max(abs(p[-(1:2)]), na.rm = TRUE), 0.15)
})

test_that("a lag that few floods reach is left missing", {
  # Pieces of 5 and 3 steps: 4 + 2 pairs at lag 1, 3 + 1 at lag 2, 2 at lag 3, 1 at lag 4.
  expect_equal(.pp_lag_pairs(c(1:5, NA, 1:3), 5), c(6, 4, 2, 1, 0))
  # One piece of 32 steps has 32 - k pairs at lag k, and needs 10 k: 30 of 20 at lag 2, 29 of 30
  # at lag 3.
  s <- .pp_lag_structure(sin(1:32), 4)
  expect_identical(is.na(s$acf), c(FALSE, FALSE, TRUE, TRUE))
  expect_identical(is.na(s$pacf), c(FALSE, FALSE, TRUE, TRUE))
})

test_that("one set to show: the recommended, else the best that passes, else the best", {
  table <- data.frame(set = c("default", "family", "fitted"), passed = c(FALSE, TRUE, TRUE),
                      mae_updated = c(0.1, 0.3, 0.2))
  expect_identical(.pp_judged(table, "family"), "family")
  # Of those that pass, the fitted set's 0.2 is lower than the family's 0.3.
  expect_identical(.pp_judged(table, NA_character_), "fitted")
  # None passes: the lowest of all, the default's 0.1.
  table$passed <- FALSE
  expect_identical(.pp_judged(table, NA_character_), "default")
  table$mae_updated <- NA
  expect_identical(.pp_judged(table, NA_character_), NA_character_)
})

test_that("the rising limbs run from start to peak, the recessions from peak to end", {
  limbs <- .pp_limbs(start = c(1, 10), peak = c(3, 12), end = c(5, 13))
  expect_identical(limbs$rising, c(1:3, 10:12))
  expect_identical(limbs$recession, c(3:5, 12:13))
})

# Guards: the module end to end, on a project whose candidate is its starting structure, so no
# search is needed
test_that("postprocess_site() writes 7_postprocessing", {
  skip_if_not_installed("reach.postproc")
  folder <- file.path(tempfile("postproc-"), "Practice")
  on.exit(unlink(dirname(folder), recursive = TRUE), add = TRUE)
  file <- new_practice_site(folder)
  s <- read_site_settings(file)
  s$stop_after_checks <- FALSE
  # Not yet calibrated: the module names the function to run.
  expect_error(postprocess_site(s), "3_checks has not been run .*check_record\\(\\)")
  s$calibration_mode <- "manual"
  utils::capture.output(calibrate_site(s))
  expect_error(postprocess_site(s), "no candidate yet")
  as_person("Ann Custodian", "custodian", "ann")
  project <- file.path(folder, "4_calibration", "project")
  entries <- .read_entries(.project_path(project))
  structure_id <- entries[[which(vapply(entries, `[[`, "", "type") == "structure_selected")]]$id
  propose_candidate(project, structure_id, "The starting structure, for the test")

  utils::capture.output(x <- postprocess_site(s))
  expect_s3_class(x, "pdm_postprocessing")
  m <- file.path(folder, "7_postprocessing")
  expect_true(all(file.exists(file.path(m, c("report.html", "summary.md", "handoff.yml",
                                             "settings_used.yml")))))
  expect_true(all(file.exists(file.path(m, "plots", c("roots.png", "lead_times.png",
                                                      "error_acf.png")))))
  expect_true(all(file.exists(file.path(m, "tables", c("candidate_sets.csv",
                                                       "lead_time_scores.csv",
                                                       "standard_family.csv",
                                                       "transformed_sets.csv",
                                                       "yearly_sets.csv",
                                                       "warnings_updated.csv",
                                                       "innovation_band.csv",
                                                       "rain_error_updates.csv",
                                                       "calibration_runs_correction.csv")))))
  h <- yaml::read_yaml(file.path(m, "handoff.yml"))
  expect_identical(h$module$name, "7_postprocessing")
  expect_setequal(names(h$module$read), c("3_checks", "4_calibration"))
  # The practice site is hourly: for testing only, the criteria in hourly steps, and the EA
  # default never recommended.
  expect_identical(h$time_step_minutes, 60)
  expect_true(h$testing_only)
  expect_match(h$warning, "Work them out again at 15 minutes")
  expect_identical(h$criteria$maximum_decay_steps, 60)
  expect_identical(h$criteria$minimum_useful_decay_steps, 2)
  expect_false(h$sets$default$may_be_recommended)
  # The recommendation follows the rule on the module's own table, and is never adopted.
  sets <- utils::read.csv(file.path(m, "tables", "candidate_sets.csv"))
  rule <- .pp_recommend(sets)
  expect_identical(h$recommendation$set %||% NA_character_, rule$set)
  expect_false(h$recommendation$adopted)
  # The ARMA set is a candidate; a recommended set is written as FEWS' parameters block, one
  # row a coefficient.
  expect_true("arma" %in% sets$set)
  if (!is.null(h$recommendation$set)) {
    f <- h$recommendation$fews
    expect_length(f$parameters, f$order_ar + f$order_ma)
  }
  # Box-Cox stays a diagnostic.
  expect_false(h$diagnostics$transformed_sets$operational)
  # The candidate run is among the calibration runs scored.
  runs <- utils::read.csv(file.path(m, "tables", "calibration_runs_correction.csv"))
  expect_identical(sum(runs$candidate), 1L)
  # Each proof of concept is recorded as not operational, its tables named poc_*.
  expect_setequal(names(h$proof_of_concept), c("et_ar", "regime_sets"))
  for (p in h$proof_of_concept) expect_false(p$operational)
  expect_true(file.exists(file.path(m, "tables", "poc_regime_sets.csv")))
  expect_match(readLines(file.path(m, "summary.md")),
               "Proof of concept: not for operational use", fixed = TRUE, all = FALSE)
  # Both settings files' values, as they ran.
  used <- yaml::read_yaml(file.path(m, "settings_used.yml"))
  expect_identical(used$postproc$key_lead_h, 2)
  expect_equal(used$site$area_km2, 60)
  # The catchment's status lists it.
  status <- catchment_status(folder, write = FALSE)
  expect_identical(status$status[status$module == "7_postprocessing"], "ok")
})

test_that("the horizon builds the lead times out to 3 or 5 days, and extra times are added", {
  s <- read_postproc_settings(postproc_file(character(0)))
  expect_identical(s$horizon_days, 3)
  expect_identical(.pp_leads(s), c(1, 2, 3, 4, 5, 6, 9, 12, 18, 24, 36, 48, 72))
  s5 <- read_postproc_settings(postproc_file("horizon_days: 5"))
  expect_identical(max(.pp_leads(s5)), 120)
  expect_true(all(c(96, 120) %in% .pp_leads(s5)))
  # null scores lead_times_h alone, and extra times join whichever set there is.
  s0 <- read_postproc_settings(postproc_file(c("horizon_days: null", "extra_lead_times_h: [30, 60]")))
  expect_identical(.pp_leads(s0), c(1, 2, 3, 4, 5, 6, 30, 60))
  # A lead time given twice, in lead_times_h and the grid, is scored once.
  expect_false(anyDuplicated(.pp_leads(read_postproc_settings(postproc_file("lead_times_h: [1, 2, 24]")))) > 0)
  # The key lead time may be any of the lead times scored.
  expect_identical(read_postproc_settings(postproc_file("key_lead_h: 24"))$key_lead_h, 24)
  expect_error(read_postproc_settings(postproc_file("key_lead_h: 7")), "key_lead_h must be one of")
})

test_that("the horizon and the extra lead times are checked", {
  expect_error(read_postproc_settings(postproc_file("horizon_days: 4.5")), "horizon_days")
  expect_error(read_postproc_settings(postproc_file("horizon_days: 8")), "horizon_days")
  expect_error(read_postproc_settings(postproc_file("extra_lead_times_h: [30, 30]")), "extra_lead_times_h")
  expect_error(read_postproc_settings(postproc_file("extra_lead_times_h: [200]")), "extra_lead_times_h")
})

test_that("the forecast path is the correction at every lead, run once forward", {
  # An AR(3) set: the path agrees with the correction at each lead time from the weights.
  a <- c(1.2, -0.4, 0.1)
  e <- c(0.8, 0.5, 0.2)
  path <- .pp_forecast_path(a, numeric(), e, numeric(), 40)
  for (L in c(1, 2, 7, 40)) expect_equal(path[L], sum(.pp_lead_weights(a, L) * e))
  # An ARMA(2,1) set: the same with the innovations.
  a <- c(1.1, -0.3)
  b <- 0.4
  e <- c(0.6, 0.3)
  r <- 0.2
  path <- .pp_forecast_path(a, b, e, r, 30)
  for (L in c(1, 3, 12, 30)) {
    w <- .pp_arma_lead_weights(a, b, L)
    expect_equal(path[L], sum(w$errors * e) + sum(w$innovations * r))
  }
  # The update fades: far enough ahead it is nothing.
  expect_lt(abs(.pp_forecast_path(c(0.9, 0, 0), numeric(), c(1, 1, 1), numeric(), 400)[400]), 1e-6)
})

test_that("the rain centre is the rain-weighted step, and the runs step from it to the peak", {
  rain <- c(0, 0, 2, 0, 4, 0, 0, 0)
  expect_identical(.pp_rain_centre(rain, 2L, 6L), 4L)          # (3*2 + 5*4) / 6 = 4.33
  expect_identical(.pp_rain_centre(rep(0, 8), 2L, 6L), 4L)     # no rain: the middle of the window
  expect_identical(.pp_rain_centre(rain, NA_integer_, 6L), NA_integer_)
  # The furthest origin is the rain centre; whole hours step towards the peak, the last at it.
  expect_identical(.pp_run_leads(5), c(5, 4, 3, 2, 1, 0))
  expect_identical(.pp_run_leads(19.75), c(19.75, 16, 12, 8, 4, 0))
  expect_lte(length(.pp_run_leads(100)), 8L)
  expect_identical(.pp_run_leads(0.5), c(0.5, 0))
  # A step of our own, and runs after the peak as negative leads.
  expect_identical(.pp_run_leads(12, step_h = 6), c(12, 6, 0))
  expect_identical(.pp_run_leads(6, after_h = c(6, 3)), c(6, 5, 4, 3, 2, 1, 0, -3, -6))
  expect_error(.pp_run_leads(24, step_h = 1), "at most 12")
})

test_that("the forecast run settings are read and checked", {
  s <- read_postproc_settings(postproc_file(character(0)))
  expect_null(s$forecast_run_steps_h)
  expect_null(s$forecast_run_after_peak_h)
  s <- read_postproc_settings(postproc_file(c("forecast_run_steps_h: 3",
                                              "forecast_run_after_peak_h: [6, 3]")))
  expect_identical(s$forecast_run_steps_h, 3)
  expect_identical(s$forecast_run_after_peak_h, c(3, 6))
  expect_error(read_postproc_settings(postproc_file("forecast_run_steps_h: 0")), "forecast_run_steps_h")
  expect_error(read_postproc_settings(postproc_file("forecast_run_after_peak_h: [3, 3]")),
               "forecast_run_after_peak_h")
  expect_error(read_postproc_settings(postproc_file("forecast_run_after_peak_h: [100]")),
               "forecast_run_after_peak_h")
})

test_that("the forecast runs table has a row a step, from the rain centre to the peak, out to the horizon", {
  n <- 800
  dt <- 1
  time <- as.POSIXct("2020-01-01", tz = "UTC") + 3600 * (seq_len(n) - 1)
  observed <- 2 + 10 * exp(-((seq_len(n) - 300) / 20)^2)
  simulated <- 2 + 9 * exp(-((seq_len(n) - 305) / 22)^2)
  errors <- observed - simulated
  rain <- numeric(n)
  rain[286:290] <- c(1, 2, 3, 2, 1)           # centred on step 288, 12 hours before the peak
  floods <- data.frame(start = 270L, peak = 300L, end = 380L, peak_flow = 12,
                       rain_start = 286L, rain_end = 290L)
  tab <- .pp_runs_table(floods, c(0.9, 0, 0), numeric(), errors, numeric(), time, observed,
                        simulated, rain, dt, time_to_peak_h = 6, horizon_h = 72)
  # Furthest first, so the panels run left to right in time: the rain centre, then stepping
  # in whole hours (12 hours at 2 hours a step) to the peak.
  expect_identical(unique(tab$peak_lead_h), c(12, 10, 8, 6, 4, 2, 0))
  expect_identical(unique(tab[, c("peak_lead_h", "rain_centre")])$rain_centre, c(TRUE, rep(FALSE, 6)))
  expect_identical(unique(tab$origin[tab$rain_centre]), time[288])
  one <- tab[tab$peak_lead_h == 4, ]
  # One row a step, from 6 hours before the furthest origin to the end of the event window, or
  # the horizon after this origin if that is later;
  # every run counts its hours from the observed peak, and carries the rain.
  expect_identical(range(one$from_peak_h), c(-18, 80))   # to the end of the event window
  expect_identical(range(one$lead_h), c(-14, 84))
  expect_true(all(is.na(one$updated[one$lead_h <= 0])))
  expect_false(anyNA(one$updated[one$lead_h > 0 & one$lead_h <= 72]))   # the forecast stops at the horizon
  expect_identical(one$rain[one$from_peak_h == -12], 3)
  # The first step ahead is the simulation plus the set's weight times the error at the origin.
  step1 <- one[one$lead_h == 1, ]
  expect_equal(step1$updated, simulated[297] + 0.9 * errors[296])
  # The event's flow window comes with every row, in hours from the peak.
  expect_identical(unique(tab$window_start_h), -30)
  expect_identical(unique(tab$window_end_h), 80)
  # The event window shows whole even where it outruns the horizon of an early origin: the
  # observed flow runs to its end, the forecast stops at the horizon.
  long <- .pp_runs_table(transform(floods, end = 380L), c(0.9, 0, 0), numeric(), errors, numeric(),
                         time, observed, simulated, rain, dt, 6, horizon_h = 24)
  early <- long[long$rain_centre, ]
  expect_identical(max(early$from_peak_h), 80)
  expect_false(anyNA(early$observed))
  expect_true(all(is.na(early$updated[early$lead_h > 24])))
  expect_false(anyNA(early$updated[early$lead_h > 0 & early$lead_h <= 24]))
  # A flood with no rain window is forecast from a time to peak before its peak instead.
  floods$rain_start <- NA_integer_
  none <- .pp_runs_table(floods, c(0.9, 0, 0), numeric(), errors, numeric(), time, observed,
                         simulated, rain, dt, 6, 72)
  expect_identical(max(none$peak_lead_h), 6)
  # Runs after the peak, and a step of our own.
  floods$rain_start <- 286L
  after <- .pp_runs_table(floods, c(0.9, 0, 0), numeric(), errors, numeric(), time, observed,
                          simulated, rain, dt, 6, 72, step_h = 6, after_peak_h = c(3, 6))
  expect_identical(unique(after$peak_lead_h), c(12, 6, 0, -3, -6))
  expect_identical(unique(after$origin[after$peak_lead_h == -3]), time[303])
  # No origin is made where the errors are missing, and no floods gives an empty table.
  floods$rain_start <- 286L
  errors[285:289] <- NA
  expect_false(12 %in% .pp_runs_table(floods, c(0.9, 0, 0), numeric(), errors, numeric(), time,
                                      observed, simulated, rain, dt, 6, 72)$peak_lead_h)
  expect_identical(nrow(.pp_runs_table(floods[0, ], c(0.9), numeric(), errors, numeric(), time,
                                       observed, simulated, rain, dt, 6, 72)), 0L)
})

test_that("the forecast runs draw, a panel for each origin, with the rain and the lead times", {
  n <- 800
  time <- as.POSIXct("2020-01-01", tz = "UTC") + 3600 * (seq_len(n) - 1)
  observed <- 2 + 10 * exp(-((seq_len(n) - 300) / 20)^2)
  simulated <- 2 + 9 * exp(-((seq_len(n) - 305) / 22)^2)
  rain <- numeric(n)
  rain[284:292] <- 1
  floods <- data.frame(start = 270L, peak = 300L, end = 380L, peak_flow = 12,
                       rain_start = 284L, rain_end = 292L)
  tab <- .pp_runs_table(floods, c(0.9, 0, 0), numeric(), observed - simulated, numeric(), time,
                        observed, simulated, rain, 1, 6, 72)
  floods$time <- time[floods$peak]
  file <- tempfile(fileext = ".png")
  on.exit(unlink(file), add = TRUE)
  grDevices::png(file, width = 2400, height = 530)
  expect_no_error(.pp_draw_runs(tab, floods, c(1, 6, 24, 72), "grey50", "#0072B2", "AR(3)", 2))
  grDevices::dev.off()
  expect_gt(file.size(file), 5000)
  # Nothing to draw is no error.
  expect_no_error(.pp_draw_runs(tab[0, ], floods, c(1, 6), "grey50", "#0072B2", "AR(3)", 2))
  expect_identical(.pp_lead_title(0), "At the peak")
  expect_identical(.pp_lead_title(6), "+6 h")
  expect_identical(.pp_lead_title(-3), "3 h after the peak")
  expect_identical(.pp_lead_title(19.75, centre = TRUE), "Rain centre, +19.8 h")
})

test_that("every internal helper the error correction calls exists", {
  # postprocess_site() only runs where reach.postproc is installed, so a helper lost in an edit
  # would show only there. Reading the code's own calls finds it anywhere.
  skip_if_not_installed("codetools")
  ns <- asNamespace("reach.hydro")
  mine <- c("postprocess_site", grep("^\\.pp_", ls(ns, all.names = TRUE), value = TRUE))
  mine <- mine[vapply(mine, function(f) is.function(get(f, envir = ns)), NA)]
  called <- unique(unlist(lapply(mine, function(f) {
    codetools::findGlobals(get(f, envir = ns), merge = FALSE)$functions
  })))
  wanted <- grep("^\\.(pp|calib)_", called, value = TRUE)
  missing <- wanted[!vapply(wanted, exists, NA, envir = ns, inherits = FALSE)]
  expect_identical(missing, character(0))
})

# Guards: the recommended set refitted to both windows' floods
test_that("a fitted set is refitted to the calibration and validation floods together", {
  skip_if_not_installed("reach.postproc")
  rp <- asNamespace("reach.postproc")
  set.seed(11)
  n_fl <- 30
  starts <- seq(1, by = 100, length.out = n_fl)
  errors <- rep(NA_real_, 100 * n_fl)
  for (i in seq_len(n_fl)) {
    r <- starts[i]:(starts[i] + 59)
    errors[r] <- as.numeric(stats::arima.sim(list(ar = 0.7), 60, sd = 0.2))
  }
  floods <- data.frame(start = starts, end = starts + 59, complete = TRUE)
  cal <- floods[1:20, ]
  val <- floods[21:30, ]
  pp <- list(order = 3, ma_order = 1)
  crit <- .pp_criteria(60)
  both <- .pp_refit_both(rp, pp, "fitted", errors, cal, val, 60, crit)
  expect_identical(both$floods, 30L)
  expect_length(both$a, 3)
  expect_identical(both$b, numeric())
  expect_true(both$used)
  expect_match(both$note, "Refitted to 30 floods")
  arma <- .pp_refit_both(rp, pp, "arma", errors, cal, val, 60, crit)
  expect_length(arma$b, 1)
  # Sets not fitted to the site, and no recommendation, have nothing to refit.
  expect_null(.pp_refit_both(rp, pp, "default", errors, cal, val, 60, crit))
  expect_null(.pp_refit_both(rp, pp, NA_character_, errors, cal, val, 60, crit))
  # Incomplete floods are left out.
  val$complete[1:4] <- FALSE
  expect_identical(.pp_refit_both(rp, pp, "fitted", errors, cal, val, 60, crit)$floods, 26L)
})

test_that("refit_on_both is a switch, on by default", {
  expect_true(read_postproc_settings(template())$refit_on_both)
  expect_false(read_postproc_settings(postproc_file("refit_on_both: false"))$refit_on_both)
  expect_error(read_postproc_settings(postproc_file("refit_on_both: maybe")), "refit_on_both")
})
