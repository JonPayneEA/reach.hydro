# Squared against absolute relative error in the flood-response objective, on three synthetic
# catchments (flashy, moderate, slow) with 5% multiplicative noise. Each is calibrated on one
# 150-day record and judged on another from the same truth, on both loss forms, so the two
# calibrations are compared on one footing. Synthetic only: it says nothing about a real
# catchment. Run from the package root: Rscript inst/scripts/flood_response_loss_form.R
suppressMessages(library(reach.hydro))
mk <- function(seed, n, truth) {
  set.seed(seed)
  f <- data.frame(rain = ifelse(runif(n) < 0.05, rgamma(n, 0.8, scale = 6), 0), pet = 0.05)
  m <- pdm_from_config(truth)
  o <- run_pdm(m, f, initial_state_from_flow(m, 0.3, 0.7))$output$q_m3s
  o <- o * exp(rnorm(n, 0, 0.05))
  list(f = f, o = o)
}
cases <- list(
  list(name = "flashy", k1 = 2, k2 = 4, td = 1, cmax = 120),
  list(name = "moderate", k1 = 5, k2 = 9, td = 3, cmax = 200),
  list(name = "slow", k1 = 10, k2 = 20, td = 5, cmax = 300))
out <- list()
for (cs in cases) {
  truth <- pdm_presets("standard"); truth$area_km2 <- 25
  truth$surface$k1 <- cs$k1; truth$surface$k2 <- cs$k2; truth$td <- cs$td; truth$distribution$cmax <- cs$cmax
  cal <- mk(21, 24 * 150, truth); val <- mk(22, 24 * 150, truth)
  start <- truth; start$surface$k1 <- cs$k1 * 1.8; start$surface$k2 <- cs$k2 * 0.6; start$td <- 0
  lo <- c(surface.k1 = 0.5, surface.k2 = 1, td = 0); up <- c(surface.k1 = 30, surface.k2 = 40, td = 8)
  for (form in c("squared", "absolute")) {
    fit <- calibrate_pdm(start, cal$f, cal$o, lower = lo, upper = up, warmup = 72,
                         objective = "flood_response", method = "dds", seed = 4,
                         control = list(maxit = 250), flood_settings = list(loss_form = form))
    dv <- flood_diagnostics(fit$config, val$f, val$o, warmup = 72,
                            flood_settings = list(loss_form = "squared"))
    da <- flood_diagnostics(fit$config, val$f, val$o, warmup = 72,
                            flood_settings = list(loss_form = "absolute"))
    ev <- dv$events[dv$events$quality_status == "ok", ]
    out[[length(out) + 1]] <- data.frame(case = cs$name, form = form,
      k1 = fit$parameters[["surface.k1"]], k2 = fit$parameters[["surface.k2"]],
      td = fit$parameters[["td"]], truth_k1 = cs$k1, truth_k2 = cs$k2, truth_td = cs$td,
      val_sq = dv$score, val_abs = da$score,
      val_median_abs_timing_h = median(abs(ev$timing_error_h)),
      val_median_response_ratio = median(ev$response_ratio))
  }
}
res <- do.call(rbind, out); rownames(res) <- NULL
print(res, digits = 3)
