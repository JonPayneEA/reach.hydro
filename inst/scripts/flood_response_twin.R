# ============================================================ #
# Tool:         flood_response_twin
# Description:  A twin experiment for the flood_response objective: smooth event-shape objectives
#               against exact peak-based ones, under L-BFGS-B and DDS at matched numbers of model
#               runs, on synthetic records whose true parameters are known
# Flode Module: reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-12-16
# Tier:         2
# Inputs:       None: the record is simulated from a known PDM and a stochastic rainfall
# Outputs:      A data frame with one row per objective, optimiser and replicate
# Dependencies: reach.hydro
# ============================================================ #
#
# What it can and cannot show. The twin has no structural error: the calibrated model is the model
# that made the record, with multiplicative noise on the flow. It measures how well each objective
# and optimiser recover known parameters and flood signatures from a random start, and how they
# behave on a validation record the fit never saw. It says nothing about a real catchment, where
# the model is wrong in ways the twin cannot be.
#
# Usage:
#   source(system.file("scripts", "flood_response_twin.R", package = "reach.hydro"))
#   out <- flood_response_twin(replicates = 5, evaluations = 300)
#   print(flood_response_twin_summary(out))
#
# Matching. For each replicate, L-BFGS-B runs first for `evaluations` model runs, counting those
# its finite-difference gradient uses (2 per parameter per gradient), and DDS then gets the same
# number. Both start from the same random point in the parameter box.

.twin_truth <- function() {
  truth <- pdm_presets("standard")
  truth$area_km2 <- 20
  truth$distribution$cmax <- 180
  truth$distribution$b <- 0.7
  truth$surface$k1 <- 3
  truth$surface$k2 <- 6
  truth$td <- 3
  truth
}

.twin_bounds <- function() {
  list(lower = c(distribution.cmax = 50, distribution.b = 0.1, surface.k1 = 0.5, surface.k2 = 1,
                 td = 0),
       upper = c(distribution.cmax = 500, distribution.b = 2, surface.k1 = 8, surface.k2 = 12,
                 td = 6))
}

# Rain in storms, so there are floods of several sizes; the record from the truth with noise.
.twin_record <- function(n, seed, truth, noise = 0.1) {
  set.seed(seed)
  storm <- stats::runif(n) < 0.012
  rain <- numeric(n)
  for (i in which(storm)) {
    len <- sample(3:14, 1)
    j <- i:min(i + len - 1L, n)
    rain[j] <- rain[j] + stats::rgamma(length(j), 1.2, scale = stats::runif(1, 0.6, 3))
  }
  rain <- rain + ifelse(stats::runif(n) < 0.05, stats::rexp(n, 1), 0)
  forcing <- data.frame(rain = rain, pet = 0.05)
  model <- pdm_from_config(truth)
  q <- run_pdm(model, forcing, initial_state_from_flow(model, 0.3, 0.7))$output$q_m3s
  list(forcing = forcing, observed = q * exp(stats::rnorm(n, 0, noise)))
}

.twin_variants <- function() {
  list(
    nse = list(objective = "nse"),
    shape = list(objective = "flood_response", settings = list(component_weights = c(shape = 1))),
    exact = list(objective = "flood_response",
                 settings = list(component_weights = c(response = 0.4, peak = 0.3, timing = 0.3))),
    reduced = list(objective = "flood_response", settings = list(profile = "reduced")),
    full = list(objective = "flood_response", settings = list(profile = "full")),
    `reduced+huber` = list(objective = "flood_response",
                           settings = list(profile = "reduced", peaks = list(timing_loss = "huber")))
  )
}

.twin_fit <- function(v, optimiser, start, rec, bounds, warmup, evaluations, seed) {
  common <- list(config = start, forcing = rec$forcing, observed = rec$observed,
                 lower = bounds$lower, upper = bounds$upper, warmup = warmup,
                 objective = v$objective, start_flow = 0.3)
  if (!is.null(v$settings)) common$flood_settings <- v$settings
  if (optimiser == "lbfgsb") {
    fit <- suppressWarnings(do.call(calibrate_pdm, c(common, list(
      method = "lbfgsb", control = list(maxit = evaluations)))))
    used <- fit$optim$counts[["function"]] + 2L * length(bounds$lower) * fit$optim$counts[["gradient"]]
  } else {
    fit <- do.call(calibrate_pdm, c(common, list(method = "dds", seed = seed,
                                                 control = list(maxit = evaluations))))
    used <- evaluations
  }
  list(fit = fit, used = used)
}

#' @param replicates Random starting points (and noise seeds).
#' @param evaluations Model runs per fit for DDS; for L-BFGS-B the iteration limit is set so its
#'   runs, finite differences included, come to about this many.
#' @param years Length of the calibration record, years (hourly).
flood_response_twin <- function(replicates = 5L, evaluations = 300L, years = 1.5) {
  suppressMessages(library(reach.hydro))
  truth <- .twin_truth()
  bounds <- .twin_bounds()
  n_par <- length(bounds$lower)
  warmup <- 24 * 14
  n <- as.integer(24 * 365 * years)
  variants <- .twin_variants()
  rows <- list()
  for (r in seq_len(replicates)) {
    cal <- .twin_record(n, 100L + r, truth)
    val <- .twin_record(24 * 365, 900L + r, truth)
    set.seed(r)
    z <- stats::runif(n_par)
    start <- truth
    names(z) <- names(bounds$lower)
    for (p in names(z)) {
      value <- bounds$lower[[p]] + z[[p]] * (bounds$upper[[p]] - bounds$lower[[p]])
      path <- strsplit(p, ".", fixed = TRUE)[[1]]
      if (length(path) == 2L) start[[path[1]]][[path[2]]] <- value else start[[path]] <- value
    }
    for (vn in names(variants)) {
      per_run <- max(3L, as.integer(evaluations / (2 * n_par + 1)))
      first <- .twin_fit(variants[[vn]], "lbfgsb", start, cal, bounds, warmup, per_run, r)
      budget <- first$used
      second <- .twin_fit(variants[[vn]], "dds", start, cal, bounds, warmup, budget, r)
      for (opt in c("lbfgsb", "dds")) {
        f <- if (opt == "lbfgsb") first else second
        rows[[length(rows) + 1L]] <- c(
          list(replicate = r, variant = vn, optimiser = opt, evaluations = f$used),
          .twin_scores(f$fit, truth, bounds, val, warmup)
        )
      }
    }
  }
  do.call(rbind, lapply(rows, as.data.frame))
}

# Parameter recovery and validation behaviour of one fit.
.twin_scores <- function(fit, truth, bounds, val, warmup) {
  est <- fit$parameters
  true <- vapply(names(bounds$lower), function(p) {
    path <- strsplit(p, ".", fixed = TRUE)[[1]]
    if (length(path) == 2L) truth[[path[1]]][[path[2]]] else truth[[path]]
  }, numeric(1))
  span <- bounds$upper - bounds$lower
  err <- (est[names(bounds$lower)] - true) / span
  model <- pdm_from_config(fit$config)
  sim <- run_pdm(model, val$forcing, initial_state_from_flow(model, 0.3, 0.7))$output$q_m3s
  keep <- seq_along(sim) > warmup
  nse <- 1 - sum((sim[keep] - val$observed[keep])^2) / sum((val$observed[keep] -
                                                               mean(val$observed[keep]))^2)
  dg <- tryCatch(flood_diagnostics(fit$config, val$forcing, val$observed, warmup = warmup,
                                   start_flow = 0.3),
                 error = function(e) NULL)
  ev <- if (is.null(dg)) NULL else dg$events[dg$events$quality_status == "ok", ]
  list(param_rmse = sqrt(mean(err^2)), td_error_h = unname(est["td"] - true["td"]),
       val_nse = nse,
       val_median_abs_timing_h = if (is.null(ev)) NA_real_ else
         stats::median(abs(ev$timing_error_h), na.rm = TRUE),
       val_median_response_ratio = if (is.null(ev)) NA_real_ else
         stats::median(ev$response_ratio, na.rm = TRUE),
       val_unmatched = if (is.null(ev)) NA_real_ else mean(!ev$matched))
}

#' The twin results by objective and optimiser: medians over replicates.
flood_response_twin_summary <- function(out) {
  key <- paste(out$variant, out$optimiser, sep = " / ")
  cols <- c("evaluations", "param_rmse", "td_error_h", "val_nse", "val_median_abs_timing_h",
            "val_median_response_ratio", "val_unmatched")
  agg <- stats::aggregate(out[cols], list(fit = key), stats::median, na.rm = TRUE)
  agg[order(agg$fit), ]
}
