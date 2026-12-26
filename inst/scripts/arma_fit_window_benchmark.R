# Which floods should the error-correction set be fitted to: the calibration window's, the
# validation window's, or both? The model is calibrated on the calibration window, so its errors
# there are in-sample: the search has already taken what it could from them. The validation
# window's errors are what the model will do on data it has not seen, which is what the
# correction meets in operation. A set fitted to the in-sample errors can therefore describe
# errors that are smaller and less persistent than the ones it will correct. This script finds
# out, on data the fit has not seen: a third window, the test window, scores every choice.
#
# Usage (from R):
#   source(system.file("scripts", "arma_fit_window_benchmark.R", package = "reach.hydro"))
#
#   # On a catchment's record: columns time, rain, pet, flow (hourly, UTC).
#   out <- arma_fit_window_benchmark(
#     data = "catchment.csv", area_km2 = 123,
#     calibration = c("2010-10-01", "2014-09-30 23:00"),
#     validation  = c("2014-10-01", "2016-09-30 23:00"),
#     test        = c("2016-10-01", "2019-09-30 23:00"))
#   out$table                        # one row per set, lead time and part of the test window
#
#   # On made-up catchments whose errors are known: a spread of seeds and two kinds of error.
#   syn <- arma_fit_window_synthetic(seeds = 1:12)
#   syn$summary                      # the mean skill of each choice, and how often each wins
#
# Seven sets are scored: the EA 2024 default, with no fitting, as the floor; and the AR and the
# ARMA set, each fitted to the floods of the calibration window (what postprocess_site() does
# today), of the validation window, and of the two together. The skill is 1 minus the mean
# absolute error with updating over the mean absolute error without it, at each lead time, over
# the test window's floods and over the whole test window: 0 is no better than no updating, 1 is
# perfect. Nothing is tuned to a catchment.

.arma_sets_fitted <- function(errors, floods, windows, order, ma_order) {
  rp <- asNamespace("reach.postproc")
  segments <- function(rows) {
    use <- floods[rows, , drop = FALSE]
    keep <- vapply(seq_len(nrow(use)), function(i) {
      all(is.finite(errors[use$start[i]:use$end[i]]))
    }, logical(1))
    lapply(which(keep), function(i) errors[use$start[i]:use$end[i]])
  }
  sets <- list(default = list(ar = rp$default_ar_parameters(), ma = numeric()))
  for (w in names(windows)) {
    seg <- segments(windows[[w]])
    if (length(seg) < 3L) next
    ar <- try(rp$fit_ar_from_events(seg, order = order, weighting = "variance",
                                    label = paste("AR", w)), silent = TRUE)
    if (!inherits(ar, "try-error")) {
      sets[[paste0("ar_", w)]] <- list(ar = ar, ma = numeric(), floods = length(seg))
    }
    arma <- try(suppressWarnings(rp$fit_arma_from_events(
      seg, ar_order = order, ma_order = ma_order, weighting = "variance",
      label = paste("ARMA", w))), silent = TRUE)
    if (!inherits(arma, "try-error")) {
      sets[[paste0("arma_", w)]] <- list(ar = rp$ar_parameters(arma@ar@coefficients),
                                         ma = unname(arma@ma), arma = arma,
                                         floods = length(seg))
    }
  }
  sets
}

arma_fit_window_benchmark <- function(data, area_km2, calibration, validation, test,
                                      budget = 300L, lead_times_h = c(1, 2, 3, 6),
                                      order = 3L, ma_order = 1L, seed = 1L, dt_hours = 1,
                                      forcing_rain = NULL) {
  rp <- asNamespace("reach.postproc")
  pp <- asNamespace("reach.hydro")
  `%||%` <- function(a, b) if (is.null(a)) b else a
  d <- if (is.character(data)) utils::read.csv(data, stringsAsFactors = FALSE) else data
  d$time <- as.POSIXct(d$time, tz = "UTC")
  within <- function(w) d$time >= as.POSIXct(w[1], tz = "UTC") & d$time <= as.POSIXct(w[2], tz = "UTC")
  rows <- list(cal = which(within(calibration)), val = which(within(validation)),
               test = which(within(test)))
  forcing <- d[c("rain", "pet")]
  config <- pdm_presets("standard")
  config$area_km2 <- area_km2
  b <- calibration_bounds(config)
  fit <- calibrate_pdm(config, forcing[rows$cal, ], d$flow[rows$cal],
                       lower = stats::setNames(b$lower, b$path),
                       upper = stats::setNames(b$upper, b$path), objective = "nse",
                       method = "dds", control = list(maxit = budget), seed = seed)
  model <- fit$model
  simulated <- run_pdm(model, forcing, initial_state(model, 0.5))$output$q_m3s
  observed <- d$flow
  errors <- observed - simulated
  # Floods, from the whole record; each belongs to the window it lies wholly inside.
  ev <- reach.forcing::find_events(d$rain, d$flow, d$time, dt = dt_hours, area_km2 = area_km2)
  floods <- data.frame(start = ev$flow_start, end = ev$flow_end)
  floods <- floods[is.finite(floods$start) & is.finite(floods$end) & floods$end > floods$start, ]
  inside <- function(r) vapply(seq_len(nrow(floods)), function(i) {
    all(floods$start[i]:floods$end[i] %in% r)
  }, logical(1))
  windows <- list(cal = which(inside(rows$cal)), val = which(inside(rows$val)))
  windows$both <- sort(c(windows$cal, windows$val))
  sets <- .arma_sets_fitted(errors, floods, windows, order, ma_order)
  test_floods <- which(inside(rows$test))
  flood_rows <- unlist(lapply(test_floods, function(i) floods$start[i]:floods$end[i]))
  leads <- as.integer(round(lead_times_h / dt_hours))
  table <- do.call(rbind, lapply(names(sets), function(n) {
    x <- sets[[n]]
    innovations <- if (length(x$ma)) rp$arma_innovations(errors, x$arma) else NULL
    do.call(rbind, lapply(seq_along(leads), function(j) {
      corr <- pp$.pp_fixed_lead_arma(errors, innovations, x$ar@coefficients, x$ma, leads[j])
      rbind(
        data.frame(set = n, part = "test floods", lead_h = lead_times_h[j],
                   t(pp$.pp_mae(observed, simulated, corr, flood_rows))),
        data.frame(set = n, part = "test window", lead_h = lead_times_h[j],
                   t(pp$.pp_mae(observed, simulated, corr, rows$test))))
    }))
  }))
  table$skill <- 1 - table$mae_updated / table$mae_none
  table$fitted_floods <- vapply(table$set, function(n) sets[[n]]$floods %||% NA_integer_, 1L)
  # How the errors change from window to window: the in-sample ones are the smallest.
  rmse <- function(r) sqrt(mean(errors[r]^2, na.rm = TRUE))
  spread <- data.frame(window = c("calibration", "validation", "test"),
                       rmse_m3s = c(rmse(rows$cal), rmse(rows$val), rmse(rows$test)),
                       lag1_autocorrelation = vapply(rows, function(r) {
                         e <- errors[r]
                         stats::cor(e[-1], e[-length(e)], use = "complete.obs")
                       }, 1))
  list(table = table, errors = spread, floods = vapply(windows, length, 1L),
       test_floods = length(test_floods))
}

# Made-up catchments with known errors, over a spread of seeds. `flow` puts the error in the
# observed flow, as a gauge error with memory; `rain` puts it in the rain the model is given, as a
# gauge error with a storm-length memory, so the model's errors are input errors the calibration
# can only partly absorb. The record is nine hourly years: four to calibrate on, two to validate
# on and three to test on.
arma_fit_window_synthetic <- function(seeds = 1:12, scenarios = c("flow", "rain"),
                                      budget = 300L, ...) {
  windows <- list(calibration = c("2010-10-01", "2014-09-30 23:00"),
                  validation = c("2014-10-01", "2016-09-30 23:00"),
                  test = c("2016-10-01", "2019-09-30 23:00"))
  runs <- list()
  for (scenario in scenarios) for (seed in seeds) {
    river <- synthetic_catchment(years = 9, dt = 1, seed = seed, area_km2 = 60,
                                 error = list(sd = if (scenario == "flow") 0.12 else 0.04,
                                              memory_h = 48))
    rain <- river$forcing$rain
    if (scenario == "rain") {
      set.seed(1000 + seed)
      noise <- as.numeric(stats::arima.sim(list(ar = 0.9), n = length(rain), sd = 0.35 * sqrt(1 - 0.81)))
      rain <- rain * exp(noise - 0.35^2 / 2)
    }
    data <- data.frame(time = river$forcing$time, rain = rain, pet = river$forcing$pet,
                       flow = river$observed)
    out <- try(arma_fit_window_benchmark(data, 60, windows$calibration, windows$validation,
                                         windows$test, budget = budget, seed = seed, ...),
               silent = TRUE)
    if (inherits(out, "try-error")) {
      message("seed ", seed, " (", scenario, "): ", conditionMessage(attr(out, "condition")))
      next
    }
    out$table$scenario <- scenario
    out$table$seed <- seed
    out$errors$scenario <- scenario
    out$errors$seed <- seed
    runs[[length(runs) + 1L]] <- out
    message(sprintf("%s, seed %d: %d floods fitted on calibration, %d on validation, %d to test",
                    scenario, seed, out$floods[["cal"]], out$floods[["val"]], out$test_floods))
  }
  table <- do.call(rbind, lapply(runs, `[[`, "table"))
  errors <- do.call(rbind, lapply(runs, `[[`, "errors"))
  # The mean skill of each set, and how often each fitted set has the best skill of the fitted
  # ones (the AR and ARMA sets of each window), at each lead time over the test floods.
  flood <- table[table$part == "test floods", ]
  summary <- stats::aggregate(skill ~ scenario + set + lead_h, flood, mean)
  fitted <- flood[flood$set != "default", ]
  key <- paste(fitted$scenario, fitted$seed, fitted$lead_h)
  best <- fitted[ave(fitted$skill, key, FUN = max) == fitted$skill, ]
  wins <- stats::aggregate(seed ~ scenario + set + lead_h, best, length)
  names(wins)[4] <- "wins"
  summary <- merge(summary, wins, all.x = TRUE)
  summary$wins[is.na(summary$wins)] <- 0L
  summary$runs <- length(unique(paste(table$scenario, table$seed))) / length(unique(table$scenario))
  list(table = table, errors = errors, summary = summary[order(summary$scenario, summary$lead_h, -summary$skill), ])
}
