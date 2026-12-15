# Tests for objective = "flood_response" in calibrate_pdm(): the objective is selectable, it finds a
# known time delay, its catalogue is recorded, and the other objectives are not disturbed.

# A noiseless hourly record from a known model with a time delay, so the truth scores zero.
flood_data <- function(n = 24 * 120, td = 2) {
  set.seed(11)
  forcing <- data.frame(rain = ifelse(stats::runif(n) < 0.06, stats::rgamma(n, 0.7, scale = 5), 0),
                        pet = 0.05)
  truth <- pdm_presets("standard")
  truth$area_km2 <- 20
  truth$surface$k1 <- 3
  truth$surface$k2 <- 5
  truth$td <- td
  model <- pdm_from_config(truth)
  observed <- run_pdm(model, forcing, initial_state_from_flow(model, 0.3, 0.7))$output$q_m3s
  list(forcing = forcing, observed = observed, truth = truth)
}

fit_flood <- function(d, ..., start_td = 0) {
  start <- d$truth
  start$td <- start_td
  calibrate_pdm(start, d$forcing, d$observed, lower = c(td = 0), upper = c(td = 5), warmup = 48,
                objective = "flood_response", method = "dds", seed = 1,
                control = list(maxit = 40), ...)
}

test_that("flood_response finds the time delay and records its catalogue", {
  d <- flood_data()
  fit <- fit_flood(d)
  expect_equal(unname(fit$parameters["td"]), 2, tolerance = 0.15)
  expect_lt(fit$objective, 0.01)
  expect_match(fit$objective_name, "flood_response")
  rec <- fit$flood_response
  expect_s3_class(rec$table, "data.frame")
  expect_true(all(c("event_class", "event_weight", "quality_status") %in% names(rec$table)))
  expect_equal(sum(rec$table$event_weight), 1)
  expect_true(all(c("method", "breaks", "source") %in% names(rec$boundaries)))
  expect_equal(names(rec$component_weights), .flood_components)
  expect_equal(unname(rec$scales[["timing"]]), 1)
})

test_that("the truth scores zero and a wrong delay does not", {
  d <- flood_data()
  fit <- fit_flood(d, start_td = 2)
  expect_lt(fit$objective, 1e-9)
  worse <- fit_flood(d, start_td = 0)
  expect_lte(worse$objective, 0.05)
  one <- calibrate_pdm(modifyList(d$truth, list(td = 0)), d$forcing, d$observed,
                       lower = c(td = 0), upper = c(td = 5), warmup = 48,
                       objective = "flood_response", method = "dds", seed = 1,
                       control = list(maxit = 1))
  expect_gt(one$objective, fit$objective)
})

test_that("a gradient search gets a warning, a derivative-free one does not", {
  d <- flood_data()
  start <- d$truth
  start$td <- 1
  expect_warning(
    calibrate_pdm(start, d$forcing, d$observed, lower = c(td = 0), upper = c(td = 5),
                  warmup = 48, objective = "flood_response", method = "lbfgsb",
                  control = list(maxit = 3)),
    "gradient search"
  )
  expect_no_warning(fit_flood(d))
})

test_that("flood settings are passed through and checked", {
  d <- flood_data()
  fit <- fit_flood(d, flood_settings = list(profile = "full", loss_form = "absolute"))
  expect_equal(fit$flood_response$settings$loss_form, "absolute")
  expect_equal(unname(fit$flood_response$component_weights[["peak"]]), 0.2)
  expect_error(fit_flood(d, flood_settings = list(nonsense = 1)), "Unknown")
})

test_that("scales can be set from the starting model", {
  d <- flood_data()
  fit <- fit_flood(d, start_td = 1, flood_settings = list(scale = "reference"))
  expect_true(all(fit$flood_response$scales > 0))
  expect_false(isTRUE(all.equal(unname(fit$flood_response$scales[["timing"]]), 1)))
})

test_that("a rating band is recorded for flood_response, not applied as a dead band", {
  d <- flood_data()
  band <- data.frame(lower = rep(-0.1, length(d$observed)), upper = rep(0.1, length(d$observed)))
  fit <- fit_flood(d, band = band)
  expect_true(all(c("rating_lower", "rating_upper") %in% names(fit$flood_response$table)))
  expect_false(all(is.na(fit$flood_response$table$rating_lower)))
  soft <- fit_flood(d, band = band, flood_settings = list(peak_band = "soft", profile = "full"))
  expect_equal(soft$flood_response$settings$peak_band, "soft")
})

test_that("the existing events objective is untouched", {
  d <- flood_data()
  start <- d$truth
  start$td <- 0
  fit <- calibrate_pdm(start, d$forcing, d$observed, lower = c(td = 0), upper = c(td = 5),
                       warmup = 48, objective = "events", method = "dds", seed = 1,
                       control = list(maxit = 40))
  expect_equal(unname(fit$parameters["td"]), 2, tolerance = 0.1)
  expect_null(fit$flood_response)
})

test_that("pdm_stages(flood = TRUE) swaps the events stage for the flood-response stage", {
  config <- pdm_presets("standard")
  st <- pdm_stages(config, flood = TRUE, flood_settings = list(profile = "full"), event_budget = 50L)
  last <- st[[length(st)]]
  expect_equal(last$name, "flood response")
  expect_equal(last$objective, "flood_response")
  expect_equal(last$method, "dds")
  expect_equal(last$flood_settings$profile, "full")
  expect_true("td" %in% last$parameters)
  expect_match(last$extra_bounds$note, "flood-response")
  expect_equal(vapply(pdm_stages(config, events = TRUE), function(s) s$name, ""),
               c(vapply(st, function(s) s$name, "")[-length(st)], "events"))
  expect_error(pdm_stages(config, events = TRUE, flood = TRUE), "not both")
})

test_that("calibrate_staged runs the flood-response stage and records its catalogue", {
  d <- flood_data()
  start <- d$truth
  start$td <- 0
  stages <- pdm_stages(start, polish = FALSE, flood = TRUE, td_max = 5, event_budget = 40L)
  fit <- calibrate_staged(start, d$forcing, d$observed, stages = stages, warmup = 48,
                          control = list(maxit = 5), seed = 1, method = "dds")
  last <- fit$stages[[length(fit$stages)]]
  expect_s3_class(last$flood_response$table, "data.frame")
  # Forty runs over every fast parameter is a short search: the delay moves most of the way from 0.
  expect_lt(abs(unname(fit$parameters["td"]) - 2), 0.6)
})

test_that("a logged project calibration records the flood-response catalogue", {
  p <- new_project()
  fit <- log_auto_calibration(p$folder, 3, lower = c(fc = 0.5), upper = c(fc = 1.5),
                              objective = "flood_response", method = "dds", seed = 3,
                              control = list(maxit = 10), reasoning = "Fit the flood response")
  expect_equal(fit$objective, "flood_response")
  expect_s3_class(as.data.frame(fit$flood_response$table), "data.frame")
  expect_true(all(verify_project(p$folder, rerun = TRUE)$ok))
})
