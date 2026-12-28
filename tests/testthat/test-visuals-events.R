# Tests that scored events keep the pdm_events class, so reach.forcing's plots draw them.

visuals_events <- function() {
  set.seed(9)
  n <- 24 * 200
  rain <- ifelse(stats::runif(n) < 0.05, stats::rexp(n, 0.3), 0)
  flow <- as.numeric(stats::filter(rain, 0.96, method = "recursive")) / 8 + 0.2
  time <- seq(as.POSIXct("2021-01-01", tz = "UTC"), by = 3600, length.out = n)
  list(rain = rain, flow = flow,
       events = find_events(rain, flow, time, dt = 1, area_km2 = 15))
}

# Guards: the class survives screening and scoring, so plot() finds every event table
test_that("event tables carry the pdm_events class", {
  d <- visuals_events()
  expect_s3_class(d$events, c("pdm_events", "data.frame"))
  screened <- screen_events(d$events, d$flow)
  expect_s3_class(screened, "pdm_events")
  scored <- event_scores(screened, d$flow * 0.9, d$flow)
  expect_s3_class(scored, "pdm_events")
  expect_true(all(c("use", "peak_error") %in% names(scored)))
})

# Guards: every type draws in base R, and in ggplot2 when it is installed
test_that("event plots draw in both engines", {
  d <- visuals_events()
  scored <- event_scores(screen_events(d$events, d$flow), d$flow * 0.95, d$flow)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  for (type in c("balance", "peaks", "timing")) expect_identical(plot(scored, type = type), scored)
  skip_if_not_installed("ggplot2")
  for (type in c("balance", "peaks", "timing")) {
    g <- ggplot2::autoplot(scored, type = type)
    expect_s3_class(g, "ggplot")
    expect_silent(ggplot2::ggplot_build(g))
  }
})
