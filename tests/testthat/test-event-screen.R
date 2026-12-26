# Tests for the use of reach.forcing::screen_events() in the events objective.

screen_data <- function(base = 0, n = 24 * 150) {
  set.seed(21)
  forcing <- data.frame(rain = ifelse(stats::runif(n) < 0.05, stats::rgamma(n, 0.7, scale = 5), 0),
                        pet = 0.05)
  model <- pdm_model(area_km2 = 20)
  flow <- run_pdm(model, forcing)$output$q_m3s + base
  list(forcing = forcing, flow = flow,
       events = find_events(forcing$rain, flow, dt = 1, area_km2 = 20))
}

# Guards: the events objective leaves screened events out and says how many
test_that("the events objective uses the screen", {
  d <- screen_data(base = 1)
  scored <- .event_objective(NULL, d$forcing$rain, d$flow, 48, 1, area_km2 = 20,
                             screen = list(min_rise = 0.7))
  everything <- .event_objective(NULL, d$forcing$rain, d$flow, 48, 1, area_km2 = 20,
                                 screen = NULL)
  expect_lt(scored$found, everything$found)
  expect_match(scored$name, "screened out")
  expect_false(grepl("screened out", everything$name))
})
