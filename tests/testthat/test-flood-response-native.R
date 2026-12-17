# The compiled flood-response kernel against the R reference. The R functions are the
# specification; the kernel must reproduce them to rounding on every setting that changes the
# arithmetic, on flows that are shifted, scaled, flat-topped, monotone and noisy.

native_case <- function(seed = 1, settings = list(), band = NULL, mask = NULL, n = 24 * 120) {
  set.seed(seed)
  rain <- ifelse(stats::runif(n) < 0.05, stats::rgamma(n, 0.8, scale = 6), 0)
  truth <- pdm_presets("standard")
  truth$area_km2 <- 20
  truth$td <- 2
  model <- pdm_from_config(truth)
  observed <- run_pdm(model, data.frame(rain = rain, pet = 0.05),
                      initial_state_from_flow(model, 0.3, 0.7))$output$q_m3s
  observed <- observed * exp(stats::rnorm(n, 0, 0.03))
  suppressWarnings(.flood_prepare(NULL, rain, observed, 48, 1, 20, NULL, mask, list(), settings,
                                  band))
}

# A simulation that is wrong in every way the losses read: late, scaled, flat-topped in places,
# monotone in others, and noisy.
native_sim <- function(cat, seed = 2) {
  set.seed(seed)
  obs <- cat$observed
  n <- length(obs)
  sim <- c(obs[-seq_len(3)], rep(obs[n], 3)) * 1.3 * exp(stats::rnorm(n, 0, 0.1))
  flat <- sample(n - 6, 40)
  for (i in flat) sim[i + 1:3] <- sim[i]
  sim[is.na(sim)] <- 0.1
  pmax(sim, 1e-3)
}

native_vs_r <- function(cat, sim) {
  cat$native <- .flood_native_args(cat)
  expect_false(is.null(cat$native))
  got <- .flood_native_losses(cat, sim)
  scored <- which(cat$table$quality_status == "ok")
  cols <- as.list(cat$table)
  want <- do.call(rbind, lapply(scored, function(r) .flood_row(cat, r, sim, cols)$loss))
  expect_equal(unname(got), unname(want), tolerance = 1e-12)
  expect_equal(.flood_raw(cat, sim), {
    cat$native <- NULL
    .flood_raw(cat, sim)
  }, tolerance = 1e-12)
}

test_that("the kernel reproduces the R reference on the default settings", {
  cat <- native_case()
  expect_gt(sum(cat$table$quality_status == "ok"), 10L)
  native_vs_r(cat, native_sim(cat))
  # And on the truth, where every loss is zero.
  native_vs_r(cat, cat$observed)
})

test_that("the kernel agrees for each setting that changes the arithmetic", {
  variants <- list(
    list(loss_form = "absolute"),
    list(response = "log_ratio"),
    list(volume_basis = "excess"),
    list(asymmetry = c(under = 2, over = 0.5)),
    list(peaks = list(timing_cap = 1)),
    list(profile = "full", peak_band = "soft", band_blend = 0.4)
  )
  for (v in variants) {
    band <- if (!is.null(v$peak_band)) {
      n <- 24 * 120
      data.frame(lower = rep(-0.1, n), upper = rep(0.2, n))
    }
    cat <- native_case(3, v, band = band)
    native_vs_r(cat, native_sim(cat, 4))
  }
})

test_that("the kernel agrees when steps are masked out of the windows", {
  n <- 24 * 120
  mask <- rep(TRUE, n)
  mask[sample(n, 300)] <- FALSE
  set.seed(9)
  cat <- native_case(5, mask = mask)
  native_vs_r(cat, native_sim(cat, 6))
})

test_that("a native score through the objective equals the R score", {
  cat <- native_case(7)
  sim <- native_sim(cat, 8)
  fast <- .flood_response_objective(cat)$score(sim)
  old <- options(reach.hydro.flood_native = FALSE)
  on.exit(options(old))
  slow <- .flood_response_objective(cat)$score(sim)
  expect_equal(fast, slow, tolerance = 1e-12)
})

test_that("the kernel refuses windows outside the series", {
  cat <- native_case(1)
  cat$native <- .flood_native_args(cat)
  cat$native$peak[[1]] <- as.integer(length(cat$observed) + 5L)
  expect_error(.flood_native_losses(cat, native_sim(cat)), "outside the series")
})
