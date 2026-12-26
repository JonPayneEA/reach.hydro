# Tests for the plots of a water balance.

balance_record <- function(years = 6) {
  rain <- synthetic_rain("2018-10-01", years = years, dt = 1, seed = 4)
  forcing <- data.frame(time = rain$time, rain = rain$rain, pet = rain$pet)
  config <- pdm_presets("standard")
  config$area_km2 <- 20
  model <- pdm_from_config(config)
  flow <- run_pdm(model, forcing, initial_state_from_flow(model, 0.3, 0.7))$output$q_m3s
  list(forcing = forcing, flow = flow)
}

# Guards: the plots draw in both engines, with the limits and Fu's curve on the Budyko plot
test_that("water balance plots draw in both engines", {
  d <- balance_record(years = 4)
  wb <- water_balance(d$forcing, d$flow, 20)
  spec <- .balance_spec(wb, "budyko")
  limits <- spec$series[spec$series$label == "Limits: water and energy", ]
  expect_equal(limits$y, c(0, 1, 1))
  expect_equal(.fu(0), 0)
  expect_lt(.fu(5), 1)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  for (type in c("budyko", "years", "double_mass")) expect_identical(plot(wb, type = type), wb)
  skip_if_not_installed("ggplot2")
  for (type in c("budyko", "years", "double_mass")) {
    expect_silent(ggplot2::ggplot_build(ggplot2::autoplot(wb, type = type)))
  }
})
