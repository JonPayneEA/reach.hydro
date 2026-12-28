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
                control = list(maxit = 40), start_flow = 0.3, ...)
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
  st <- pdm_stages(config, flood = TRUE, flood_settings = list(profile = "full"),
                   event_budget = 50L)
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

test_that("feasibility ranking scores 1e6 plus the excess outside the limits", {
  obs <- c(1, 3, 8, 4, 2, 1, 1, 2)
  keep <- rep(TRUE, length(obs))
  con <- .constraint_setup(list(nse_rise = 0.1, bias = 0.05, reference = obs), obs, keep,
                           function() stop("not needed"))
  expect_equal(con$ref_loss, 0)
  expect_equal(.constrain(0.3, obs, con), 0.3)
  # A 20 per cent rise in volume: bias 0.2 is 3 limits over; the loss also rises past 0.1.
  worse <- obs * 1.2
  m <- .constraint_measures(con, worse)
  expect_false(m$feasible)
  expect_equal(.constrain(0.3, worse, con), 1e6 + m$violation)
  expect_gt(m$violation, 3)
  # A smaller excess ranks better than a larger one.
  expect_lt(.constrain(0.3, obs * 1.1, con), .constrain(0.3, obs * 1.3, con))
  expect_equal(.constrain(NA_real_, obs, con), NA_real_)
  expect_null(.constraint_setup(NULL, obs, keep, function() obs))
  expect_error(.constraint_setup(list(bias = -1), obs, keep, function() obs), "positive")
  expect_error(.constraint_setup(list(nse_rise = 0.1, other = 1), obs, keep, function() obs),
               "constraint must be")
})

test_that("calibrate_pdm with a constraint records where the fit stands", {
  d <- flood_data()
  start <- d$truth
  start$td <- 0
  fit <- calibrate_pdm(start, d$forcing, d$observed, lower = c(td = 0), upper = c(td = 5),
                       warmup = 48, objective = "flood_response", method = "dds", seed = 1,
                       control = list(maxit = 40), constraint = list(nse_rise = 0.05, bias = 0.05))
  rec <- fit$constraint
  expect_named(rec, c("nse_rise", "bias", "reference_loss", "reference_bias", "loss_rise",
                      "volume_bias", "violation", "feasible"))
  expect_true(rec$feasible)
  expect_lt(fit$objective, 1e5)
  # A perfect reference and a vanishing limit leave every inexact candidate infeasible, ranked high.
  far <- calibrate_pdm(start, d$forcing, d$observed, lower = c(td = 0), upper = c(td = 5),
                       warmup = 48, objective = "flood_response", method = "dds", seed = 1,
                       control = list(maxit = 3),
                       constraint = list(nse_rise = 1e-9, bias = 1e-9, reference = d$observed))
  expect_gte(far$objective, 1e6)
  expect_false(far$constraint$feasible)
})

test_that("stage C refines inside the limits set by stage A", {
  d <- flood_data()
  start <- d$truth
  start$td <- 0
  stages <- pdm_stages(start, polish = FALSE, flood = TRUE, refine = TRUE, td_max = 5,
                       event_budget = 25L)
  expect_equal(vapply(stages, function(s) s$name, "")[length(stages)], "constrained refinement")
  n_par <- vapply(stages, function(s) length(s$parameters), 1L)
  expect_gt(n_par[length(n_par)], n_par[length(n_par) - 1L])
  expect_error(pdm_stages(start, refine = TRUE), "flood-response stage")
  fit <- calibrate_staged(start, d$forcing, d$observed, stages = stages, warmup = 48,
                          control = list(maxit = 5), seed = 1, method = "dds")
  last <- fit$stages[[length(fit$stages)]]
  expect_true(is.list(last$constraint))
  expect_true(is.logical(last$constraint$feasible))
  expect_true(is.finite(last$constraint$loss_rise))
})

test_that("calibrate_pdm_multi trades the flood response against the continuous fit", {
  d <- flood_data()
  start <- d$truth
  start$td <- 0
  front <- calibrate_pdm_multi(
    start, d$forcing, d$observed, lower = c(td = 0, surface.k1 = 1),
    upper = c(td = 5, surface.k1 = 8),
    objectives = c("flood_response_loss", "nse_loss", "abs_bias"), n_samples = 6, starts = 1,
    control = list(maxit = 25), method = "dds", warmup = 48, seed = 2
  )
  expect_true(all(c("loss_flood_response_loss", "loss_nse_loss", "loss_abs_bias") %in%
                    names(front$archive)))
  expect_gt(nrow(front$pareto), 0L)
  expect_s3_class(front$flood_response$table, "data.frame")
  # A short search: the archive's best flood loss is small and no trial is lost to a bad score.
  expect_lt(min(front$archive$loss_flood_response_loss), 0.2)
  expect_equal(front$failed_evaluations, 0L)
  expect_error(
    calibrate_pdm_multi(start, d$forcing, d$observed, lower = c(td = 0), upper = c(td = 5),
                        objectives = c("flood_response_loss", "nse_loss"), method = "dds",
                        warmup = 48, flood_settings = list(scale = "reference")),
    "tolerance scales"
  )
  expect_error(
    calibrate_pdm_multi(start, d$forcing, d$observed, lower = c(td = 0), upper = c(td = 5),
                        objectives = c("flood_response_loss", "nse_loss"), method = "lbfgsb",
                        warmup = 48),
    "changes in steps"
  )
})

test_that("site.yml's flood_response block is off by default and checked when given", {
  problems <- character(0)
  fail <- function(...) problems <<- c(problems, paste0(...))
  expect_false(.site_flood_response(NULL, fail)$enabled)
  expect_false(.site_flood_response(FALSE, fail)$enabled)
  on <- .site_flood_response(TRUE, fail)
  expect_true(on$enabled)
  expect_false(on$refine)
  expect_equal(on$settings, list())
  full <- .site_flood_response(list(refine = TRUE, profile = "full", loss_form = "absolute",
                                    class_weights = list(small = 0.1, moderate = 0.2,
                                                         significant = 0.3, large = 0.4)), fail)
  expect_true(full$refine)
  expect_equal(full$settings$class_weights[["large"]], 0.4)
  expect_equal(full$settings$profile, "full")
  expect_length(problems, 0L)
  expect_false(.site_flood_response(list(enabled = FALSE, refine = TRUE), fail)$refine)
  expect_false(.site_flood_response(list(nonsense = 1), fail)$enabled)
  expect_match(problems, "Unknown flood_response setting")
})

test_that("a staged project log runs stage C against stage A's fit", {
  p <- new_project()
  start <- p$data$truth
  start$td <- 0
  stages <- pdm_stages(start, polish = FALSE, flood = TRUE, refine = TRUE, td_max = 5,
                       event_budget = 12L)
  written <- log_staged_calibration(p$folder, 3, "Flood response, then refine", stages = stages,
                                    control = list(maxit = 4), method = "dds", seed = 2)
  last <- written[[length(written)]]
  expect_true(is.list(last$constraint))
  expect_true(is.finite(last$constraint$loss_rise))
  expect_equal(last$objective, "flood_response")
  expect_true(all(verify_project(p$folder, rerun = TRUE)$ok))
})

test_that("flood_response settings survive being read twice", {
  fail <- function(...) stop(paste0(...))
  once <- .site_flood_response(list(refine = TRUE, profile = "full"), fail)
  expect_equal(.site_flood_response(once, fail), once)
})

test_that("the project report describes a flood-response calibration", {
  p <- new_project()
  start <- p$data$truth
  start$td <- 0
  stages <- pdm_stages(start, polish = FALSE, flood = TRUE, refine = TRUE, td_max = 5,
                       event_budget = 8L)
  log_staged_calibration(p$folder, 3, "Flood response, then refine", stages = stages,
                         control = list(maxit = 3), method = "dds", seed = 2)
  entries <- .read_entries(.project_path(p$folder))
  autos <- Filter(function(e) e$type == "auto_calibration", entries)
  blocks <- .rpt_flood(autos[[length(autos)]])
  kinds <- vapply(blocks, function(b) b$kind, "")
  expect_true("table" %in% kinds)
  text <- paste(unlist(lapply(blocks, function(b) c(b$text, b$caption))), collapse = " ")
  expect_match(text, "Events and weight by class")
  expect_match(text, "Constrained refinement")
  expect_match(text, "flood magnitude")
  expect_false(any(vapply(blocks, function(b) is.null(b$kind), TRUE)))
  path <- .rpt_path(entries, NULL)
  captions <- vapply(path, function(b) b$caption %||% "", "")
  expect_true("Components of the loss: weight and fixed scale" %in% captions)
  expect_true(any(grepl("by class, and each class's share", captions)))
  html <- paste(readLines(build_report(p$folder, sensitivity = FALSE, rerun = FALSE)),
                collapse = "\n")
  expect_match(html, "Flood response of")
  expect_match(html, "Events scored, heaviest contribution first|Events scored, with their weights")
})

test_that("flood_diagnostics scores a model and flags what looks wrong", {
  d <- flood_data()
  right <- flood_diagnostics(d$truth, d$forcing, d$observed, warmup = 48, start_flow = 0.3)
  expect_s3_class(right, "pdm_flood_diagnostics")
  expect_lt(right$score, 1e-9)
  expect_equal(nrow(right$flags[right$flags$flag %in% c("response_under", "response_over",
                                                         "timing_at_cap", "volume_bias"), ]), 0L)
  late <- d$truth
  late$td <- 0
  wrong <- flood_diagnostics(late, d$forcing, d$observed, warmup = 48)
  expect_gt(wrong$score, right$score)
  expect_true(all(c("timing_error_h", "response_ratio", "loss_timing", "cross_err_h_50") %in%
                    names(wrong$events)))
  # Late by two hours on hourly data: the simulated peak comes two hours early.
  ok <- wrong$events$quality_status == "ok"
  expect_true(all(wrong$events$timing_error_h[ok] <= 0))
  # A model with no rain responds to nothing: the events come from the real rain, found first.
  found <- find_events(d$forcing$rain, d$observed, dt = 1, area_km2 = 20, independent = TRUE)
  dry <- d$forcing
  dry$rain[] <- 0
  none <- flood_diagnostics(d$truth, dry, d$observed, warmup = 48, events = found)
  expect_true("no_simulated_peak" %in% none$flags$flag)
  expect_output(print(wrong), "Flood-response diagnostics")
})

test_that("frozen boundaries carry a calibration's classes into a validation", {
  d <- flood_data()
  fit <- fit_flood(d)
  a <- flood_diagnostics(fit$config, d$forcing, d$observed, warmup = 48,
                         freeze = fit$flood_response)
  expect_equal(a$catalogue$boundaries$breaks, fit$flood_response$boundaries$breaks)
  expect_equal(a$catalogue$boundaries$method, "fixed")
  expect_false(a$catalogue$boundaries$warning_classes)
  # On a different record the frozen boundaries still hold; a fresh classification would move.
  set.seed(77)
  other <- d
  other$forcing$rain <- other$forcing$rain * stats::runif(nrow(other$forcing), 0.5, 1.5)
  m <- pdm_from_config(d$truth)
  other$observed <- run_pdm(m, other$forcing, initial_state_from_flow(m, 0.3, 0.7))$output$q_m3s
  frozen <- flood_diagnostics(fit$config, other$forcing, other$observed, warmup = 48,
                              freeze = fit$flood_response)
  fresh <- flood_diagnostics(fit$config, other$forcing, other$observed, warmup = 48)
  expect_equal(frozen$catalogue$boundaries$breaks, fit$flood_response$boundaries$breaks)
  expect_false(isTRUE(all.equal(fresh$catalogue$boundaries$breaks,
                                fit$flood_response$boundaries$breaks)))
  thr <- flood_diagnostics(fit$config, d$forcing, d$observed, warmup = 48,
                           flood_settings = list(classification = list(thresholds = c(1, 2, 3))))
  back <- flood_diagnostics(fit$config, d$forcing, d$observed, warmup = 48,
                            freeze = thr$catalogue)
  expect_true(back$catalogue$boundaries$warning_classes)
  expect_error(flood_diagnostics(fit$config, d$forcing, d$observed, warmup = 48,
                                 flood_settings = list(classification = list(method = "fixed"))),
               "needs fixed boundaries")
})

test_that("flood_diagnostics returns the series and contributions that add up to the score", {
  d <- flood_data()
  mod <- d$truth
  mod$td <- 0
  dg <- flood_diagnostics(mod, d$forcing, d$observed, warmup = 48, start_flow = 0.3)
  expect_length(dg$observed, length(d$observed))
  expect_length(dg$simulated, length(d$observed))
  expect_equal(sum(dg$events$contribution), dg$score, tolerance = 1e-10)
  expect_true(all(dg$events$contribution[dg$events$quality_status != "ok"] == 0))
})

test_that("the three plots draw, and refuse what cannot be drawn", {
  d <- flood_data()
  mod <- d$truth
  mod$td <- 0
  dg <- flood_diagnostics(mod, d$forcing, d$observed, warmup = 48, start_flow = 0.3)
  draw <- function(...) {
    f <- tempfile(fileext = ".png")
    grDevices::png(f, 900, 700)
    on.exit({ grDevices::dev.off(); unlink(f) })
    plot(dg, ...)
  }
  expect_no_error(draw("events"))
  expect_no_error(draw("classes"))
  expect_no_error(draw("contributions", top = 10))
  ids <- dg$events$event_id[dg$events$quality_status == "ok"][1:2]
  expect_no_error(draw("events", events = ids))
  expect_error(draw("events", events = 99999L), "ids of scored events")
  expect_error(draw("events", events = rep(ids[1], 7)), "one to six")
  expect_identical(plot(dg, "classes") -> out, dg)
  dg$events$quality_status <- "excluded"
  expect_error(draw("events"), "nothing to draw")
})

test_that("autoplot() draws the same three views, and refuses the same things", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  d <- flood_data()
  mod <- d$truth
  mod$td <- 0
  dg <- flood_diagnostics(mod, d$forcing, d$observed, warmup = 48, start_flow = 0.3)
  for (view in c("events", "classes", "contributions")) {
    g <- ggplot2::autoplot(dg, view)
    expect_s3_class(g, "ggplot")
    expect_silent(ggplot2::ggplotGrob(g))
  }
  scored <- dg$events[dg$events$quality_status == "ok", ]
  ids <- scored$event_id[1:3]
  g <- ggplot2::autoplot(dg, "events", events = ids)
  expect_equal(nrow(ggplot2::ggplot_build(g)$layout$layout), 3L)
  bars <- function(g) {
    Filter(function(l) inherits(l$geom, "GeomCol"), g$layers)[[1L]]$data
  }
  # Every event drawn: the shares of the objective add up to all of it.
  all <- bars(ggplot2::autoplot(dg, "contributions", top = nrow(scored)))
  expect_equal(sum(all$share), 100)
  expect_equal(nlevels(bars(ggplot2::autoplot(dg, "contributions", top = 4))$event), 4L)
  # Two sets of shares, of the events and of the weight, each adding up to one.
  shares <- bars(ggplot2::autoplot(dg, "classes"))
  expect_equal(as.numeric(tapply(shares$share, shares$measure, sum)), c(1, 1))
  expect_error(ggplot2::autoplot(dg, "events", events = 99999L), "ids of scored events")
  dg$events$quality_status <- "excluded"
  expect_error(ggplot2::autoplot(dg, "classes"), "nothing to draw")
})

test_that("a perfect model has no contributions to draw", {
  d <- flood_data()
  dg <- flood_diagnostics(d$truth, d$forcing, d$observed, warmup = 48, start_flow = 0.3)
  f <- tempfile(fileext = ".png")
  grDevices::png(f)
  on.exit({ grDevices::dev.off(); unlink(f) })
  expect_error(plot(dg, "contributions"), "score is zero|nothing")
})

test_that("the report shows how the model did on each flood, and draws them on the candidate", {
  p <- new_project()
  start <- p$data$truth
  start$td <- 0
  stages <- pdm_stages(start, polish = FALSE, flood = TRUE, refine = FALSE, td_max = 5,
                       event_budget = 8L)
  written <- log_staged_calibration(p$folder, 3, "Flood response", stages = stages,
                                    control = list(maxit = 3), method = "dds", seed = 2)
  entries <- .read_entries(.project_path(p$folder))
  a <- Filter(function(e) e$type == "auto_calibration", entries)
  a <- a[[length(a)]]
  expect_false(is.null(a$flood_response$events))
  expect_equal(sum(unlist(a$flood_response$events$contribution)), sum(unlist(
    .flood_contribution(.flood_merged(a), a$flood_response$component_weights,
                        a$flood_response$scales))), tolerance = 1e-8)
  blocks <- .rpt_flood(a)
  names <- vapply(blocks, function(b) b$name %||% "", "")
  expect_true(any(grepl("^flood-contributions-", names)))
  tab <- Filter(function(b) identical(b$kind, "table") && !is.null(b$max_rows), blocks)
  expect_length(tab, 1L)
  expect_match(tab[[1L]]$csv, "^flood-events-")
  propose_candidate(p$folder, a$id, "The flood fit")
  validate_candidate(p$folder, "Holds")
  file <- build_report(p$folder, sensitivity = FALSE, rerun = FALSE)
  html <- paste(readLines(file, warn = FALSE), collapse = "\n")
  expect_match(html, "Flood events on the calibration window", fixed = TRUE)
  expect_match(html, "Flood response</td><td>scored", fixed = TRUE)
  expect_true(file.exists(file.path(dirname(file), "figures", "flood-events.png")))
  expect_false(grepl("does not line up", html, fixed = TRUE))
})
