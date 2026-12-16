# ============================================================ #
# Tool:         test-events-report
# Description:  Tests for the events report
# Flode Module: reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-12-16
# Modified:     2026-12-16 - First version
# Tier:         1
# Inputs:       Synthetic rain and flow
# Outputs:      testthat expectations
# Dependencies: testthat
# ============================================================ #

# Two years of hourly record from a known model, with a gap and a flat run put in.
er_record <- function(years = 2, seed = 7) {
  set.seed(seed)
  n <- 24 * 365 * years
  time <- seq(as.POSIXct("2019-10-01 00:00", tz = "UTC"), by = "hour", length.out = n)
  rain <- ifelse(stats::runif(n) < 0.05, stats::rgamma(n, 0.7, scale = 5), 0)
  cfg <- pdm_presets("standard")
  cfg$area_km2 <- 30
  model <- pdm_from_config(cfg)
  obs <- run_pdm(model, data.frame(rain = rain, pet = 0.05),
                 initial_state_from_flow(model, 0.4, 0.7))$output$q_m3s
  obs[3000:3060] <- NA
  obs[6000:6199] <- obs[6000]
  list(time = time, rain = rain, observed = obs)
}

test_that("whole numbers print as they are, not in scientific notation", {
  expect_equal(.cell_text(c(1228, 34990, NA)), c("1228", "34990", ""))
  expect_equal(.cell_text(c(0.12345, 2)), c("0.1235", "2"))
})

test_that("the events report writes the report, the catalogue and its checksum", {
  d <- er_record()
  out <- file.path(tempfile("er"))
  file <- events_report(d$rain, d$observed, time = d$time, dt = 1, area_km2 = 30, output = out,
                        name = "Test Brook", accepted_by = "A Reviewer",
                        accepted_on = "2026-12-16")
  expect_true(file.exists(file))
  html <- paste(readLines(file, warn = FALSE), collapse = "\n")
  for (section in c("Summary", "The record", "The catalogue", "Classes and weights",
                    "Season and size", "How the catalogue moves with its settings",
                    "Acceptance")) {
    expect_match(html, paste0(">", section, "<"), fixed = TRUE)
  }
  expect_match(html, "A Reviewer", fixed = TRUE)
  csv <- file.path(out, "catalogue.csv")
  expect_true(file.exists(csv))
  expect_match(html, unname(tools::md5sum(csv)), fixed = TRUE)
  table <- attr(file, "catalogue")
  expect_s3_class(table, "data.frame")
  expect_true(all(c("event_id", "peak_time", "observed_peak", "event_class", "event_weight",
                    "status", "reason") %in% names(table)))
  expect_equal(sum(table$event_weight[table$status == "ok"]), 1, tolerance = 1e-9)
  expect_true(all(nzchar(table$reason[table$status == "excluded"])))
  expect_true(file.exists(file.path(out, "figures", "er-gallery.png")))
  expect_match(html, "Longest flat run", fixed = TRUE)
  expect_match(html, "200 h", fixed = TRUE)
})

test_that("the settings sweep repeats the catalogue seven times", {
  d <- er_record()
  out <- tempfile("er")
  file <- events_report(d$rain, d$observed, time = d$time, dt = 1, area_km2 = 30, output = out)
  md <- readLines(file.path(out, "report.md"), warn = FALSE)
  start <- grep("^\\| setting ", md)
  expect_length(start, 1L)
  rows <- md[(start + 2L):length(md)]
  rows <- rows[seq_len(which(!grepl("^\\|", rows))[1L] - 1L)]
  expect_equal(length(rows), 7L)
  expect_match(rows[1L], "as reported", fixed = TRUE)
})

test_that("without times the report still builds and says water years are not reported", {
  d <- er_record()
  out <- tempfile("er")
  file <- events_report(d$rain, d$observed, dt = 1, area_km2 = 30, output = out, sweep = FALSE,
                        gallery = 0L)
  html <- paste(readLines(file, warn = FALSE), collapse = "\n")
  expect_match(html, "water years are not reported", fixed = TRUE)
  expect_false(grepl("How the catalogue moves", html, fixed = TRUE))
  expect_false(file.exists(file.path(out, "figures", "er-gallery.png")))
})

test_that("a record with no floods reports that no event could be scored", {
  n <- 24 * 30
  out <- tempfile("er")
  file <- events_report(rep(0, n), rep(1, n), dt = 1, output = out)
  html <- paste(readLines(file, warn = FALSE), collapse = "\n")
  expect_match(html, "No event could be scored", fixed = TRUE)
  expect_false(file.exists(file.path(out, "catalogue.csv")))
})

test_that("a class split that barely separates the floods is called out", {
  scored <- data.frame(event_class = c(rep("small", 19), "moderate"))
  blocks <- .er_class_notes(scored)
  kinds <- vapply(blocks, function(b) b$kind, "")
  expect_true("alert" %in% kinds)
  text <- paste(vapply(blocks, function(b) b$text, ""), collapse = " ")
  expect_match(text, "95% of the scored events fall in the small class")
  expect_match(text, "significant or large")
  even <- data.frame(event_class = rep(c("small", "moderate", "significant", "large"), 5))
  expect_length(.er_class_notes(even), 0L)
})

test_that("events_report refuses input that does not line up", {
  expect_error(events_report(1:5, 1:6, output = tempfile()), "as long as observed")
  expect_error(events_report(rep(1, 10), rep(1, 10), time = Sys.time(), output = tempfile()),
               "as long as observed")
})
