# Tests for the chart style (.colours() on top of reach.viz), pdm_save() and the standard run plots
# (pdm_series()).

# A year of hourly flow with a second run, rain, both windows and a threshold.
visuals_series <- function() {
  set.seed(3)
  n <- 24 * 365
  time <- seq(as.POSIXct("2021-01-01", tz = "UTC"), by = 3600, length.out = n)
  rain <- ifelse(stats::runif(n) < 0.05, stats::rexp(n, 0.4), 0)
  sim <- as.numeric(stats::filter(rain, 0.97, method = "recursive")) / 10 + 0.3
  obs <- sim * exp(stats::rnorm(n, 0, 0.1))
  obs[100:150] <- NA
  pdm_series(sim, obs, rain = rain, time = time,
             windows = list(calibration = c(1, 6000), validation = time[c(6001, n)]),
             thresholds = c(Alert = 2), alternative = sim * 0.9,
             labels = c(simulated = "Model"))
}

# Guards: the roles reach.viz defines keep its colours here, and a mistyped role gives NA, not a
# neighbour's colour
test_that("the roles follow reach.viz", {
  shared <- c("observed", "simulated", "rain", "alternative", "threshold", "reference")
  expect_equal(.colours()[shared], reach.viz::flood_colours(shared))
  expect_false(anyNA(.colours()))
  expect_equal(.colour(c("simulated", "observed")), c("#0072B2", "#000000"))
  expect_true(is.na(.colour("observe")))
  expect_equal(.series_colours(3), unname(reach.viz::flood_palette(3)))
  expect_false(anyDuplicated(.series_colours(8)) > 0)
  expect_error(.series_colours(9), "at most 8 series")
  expect_length(unique(.size_colours(4)), 4)
})

# Guards: every role named in the code exists, so no chart draws in a missing colour, and
# reach.viz holds all the colours
test_that("the code names real roles and holds no colours", {
  folder <- testthat::test_path("..", "..", "R")
  skip_if_not(file.exists(file.path(folder, "style.R")), "the source is not here")
  code <- lapply(list.files(folder, full.names = TRUE), readLines)
  code <- sub("^\\s*#.*", "", unlist(code))
  expect_equal(grep("#[0-9A-Fa-f]{6}\\b|[\"']gr[ea]y[0-9]+[\"']", code, value = TRUE), character(0))
  calls <- "(?<=\\.colour\\(\"|\\.tint\\(\")\\w+"
  named <- unlist(regmatches(code, gregexpr(calls, code, perl = TRUE)))
  expect_gt(length(named), 50)
  expect_equal(setdiff(named, names(.colours())), character(0))
})

# Guards: rain has its own panel above the flow, with the depths running down, in both renderers.
# Dropping the rain from a description used to leave spec$rain finding rain_axis.
test_that("a hydrograph draws its rain above the flow", {
  s <- visuals_series()
  g <- ggplot2::ggplot_build(ggplot2::autoplot(s))
  rain <- ggplot2::layer_data(ggplot2::autoplot(s), 1)
  expect_equal(nrow(g$layout$layout), 2)
  expect_equal(unique(as.integer(rain$PANEL)), 1L)
  expect_equal(-min(rain$ymin), max(.series_spec(s, "hydrograph", NULL)$rain$depth))
  expect_true(all(rain$ymax == 0))
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  expect_no_warning(plot(s))
  expect_equal(graphics::par("mfrow"), c(1L, 1L))
})

# Guards: inputs are checked, windows given as times become rows, and print summarises
test_that("pdm_series checks its inputs and normalises windows", {
  s <- visuals_series()
  expect_s3_class(s, "pdm_series")
  expect_equal(s$windows$validation, c(6001L, 8760L))
  expect_equal(unname(s$labels), c("Observed", "Model", "Alternative"))
  expect_output(print(s), "windows: calibration, validation")
  expect_error(pdm_series(1:10, observed = 1:5), "as long as")
  expect_error(pdm_series(1:10, windows = list(c(1, 3))), "named list")
  expect_error(pdm_series(1:10, windows = list(a = c(5, 2))), "end before")
  expect_error(pdm_series(1:10, windows = list(a = Sys.time() + 0:1)), "need time")
  expect_error(pdm_series(1:10, thresholds = 3), "named numeric")
  expect_error(plot(pdm_series(1:10), type = "duration"), "needs observed")
})

# Guards: the hydrograph draws every run under the observed line, clips windows to the period,
# thins rain to at most 1,500 bars and dashes the thresholds
test_that("the hydrograph description holds what the plot shows", {
  s <- visuals_series()
  spec <- .series_spec(s, "hydrograph", NULL)
  expect_equal(unique(spec$series$label), c("Alternative", "Model", "Observed"))
  expect_equal(spec$legend, c("Observed", "Model", "Alternative"))
  expect_lte(nrow(spec$rain), 1500)
  expect_equal(sum(spec$rain$depth), sum(s$rain), tolerance = 1e-9)
  expect_equal(spec$hlines$y, 2)
  expect_equal(spec$bands$label, c("Calibration", "Validation"))
  zoom <- .series_spec(s, "hydrograph", c(5900, 6100))
  expect_equal(nrow(zoom$series), 3 * 201)
  expect_equal(zoom$bands$xmin[2], s$time[6001])
  expect_null(zoom$subtitle)
  valid <- .series_spec(s, "hydrograph", "validation")
  expect_equal(range(valid$series$x), range(s$time[6001:8760]))
  expect_error(.series_spec(s, "hydrograph", "nope"), "No window")
})

# Guards: duration curves fall with exceedance; cumulative volumes add only shared steps;
# residual means are centred running means
test_that("duration, volume and residual descriptions are computed correctly", {
  s <- visuals_series()
  d <- .series_spec(s, "duration", NULL)
  expect_equal(d$log, "y")
  for (label in unique(d$series$label)) {
    expect_true(all(diff(d$series$y[d$series$label == label]) <= 0))
  }
  v <- .series_spec(s, "volume", NULL)
  ok <- is.finite(s$observed)
  last <- function(label) utils::tail(v$series$y[v$series$label == label], 1)
  expect_equal(last("Observed"), sum(s$observed[ok]) * 3600 / 1e6)
  expect_equal(last("Model"), sum(s$simulated[ok]) * 3600 / 1e6)
  change <- 100 * (sum(s$alternative[ok]) / sum(s$observed[ok]) - 1)
  expect_match(v$subtitle, sprintf("Alternative %+.1f%%", change), fixed = TRUE)
  expect_equal(.running_mean(c(1, 2, 3, 4, 5), 3), c(NA, 2, 3, 4, NA))
  # Half the window must be present: one value in three is not enough.
  expect_equal(.running_mean(c(1, NA, 3, NA, NA, NA), 3), c(NA, 2, NA, NA, NA, NA))
  r <- .series_spec(s, "residuals", NULL)
  expect_true(all(c("Model 30-day mean", "Alternative 30-day mean") %in% r$series$label))
  expect_true(r$ylim[1] <= 0 && r$ylim[2] >= 0)
})

# Guards: every type draws in base R, and in ggplot2 when it is installed
test_that("plot and autoplot draw every type", {
  s <- visuals_series()
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  for (type in c("hydrograph", "duration", "volume", "residuals")) {
    expect_identical(plot(s, type = type), s)
  }
  expect_identical(plot(s, period = "calibration"), s)
  expect_identical(plot(pdm_series(1:50 / 10)), pdm_series(1:50 / 10))
  for (type in c("hydrograph", "duration", "volume", "residuals")) {
    g <- ggplot2::autoplot(s, type = type)
    expect_s3_class(g, "ggplot")
    expect_silent(ggplot2::ggplot_build(g))
  }
})

# Guards: figures are written at the preset size, in the format of the file's extension
test_that("pdm_save writes PNG, PDF and SVG at the presets", {
  s <- visuals_series()
  dir <- tempfile("figures-")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  png <- pdm_save(s, file.path(dir, "a.png"), preset = "report_half")
  expect_true(file.exists(png))
  # A PNG's width and height are the two 4-byte integers after its 16-byte header.
  head <- readBin(png, "raw", 24)
  size <- readBin(head[17:24], "integer", 2, size = 4, endian = "big")
  expect_equal(size, c(3.1, 2.6) * 300)
  expect_true(file.exists(pdm_save(s, file.path(dir, "b.pdf"), type = "volume")))
  expect_true(file.exists(pdm_save(function() plot(1:3), file.path(dir, "c.svg"))))
  expect_error(pdm_save(s, file.path(dir, "d.jpg")), "must end in")
  expect_error(pdm_save(s, file.path(dir, "e.png"), preset = "poster"), "preset must be")
  expect_true(file.exists(pdm_save(ggplot2::autoplot(s), file.path(dir, "f.png"),
                                   preset = "slide")))
})

# ---- Flags and the reasons a flood was set aside -----------------------------------------

flags_fixture <- function() {
  set.seed(4)
  n <- 24 * 365 * 2
  time <- seq(as.POSIXct("2019-10-01", tz = "UTC"), by = "hour", length.out = n)
  forcing <- data.frame(rain = ifelse(runif(n) < 0.05, rgamma(n, 0.7, scale = 5), 0), pet = 0.05)
  flow <- run_pdm(pdm_model(area_km2 = 20), forcing)$output$q_m3s
  events <- find_events(forcing$rain, flow, time, dt = 1, area_km2 = 20)
  code <- rep("Good", n)
  code[events$peak_row[c(1, 4)]] <- "Estimated"
  code[seq.int(events$flow_start[2], events$peak_row[2] - 1L)] <- "Suspect"
  flow[events$flow_start[7] + 0:6] <- NA
  code[is.na(flow)] <- "Missing"
  events <- screen_events(find_events(forcing$rain, flow, time, dt = 1, area_km2 = 20), flow,
                          quality = code)
  list(time = time, flow = flow, code = code, events = events)
}

test_that("a flood set aside for flagged rain is drawn in its own colour", {
  f <- flags_fixture()
  ev <- f$events
  i <- which(!ev$use)[1]
  ev$flags[i] <- "flagged_rain"
  g <- .event_groups(ev)
  expect_identical(g$label[i], "Flagged rain")
  expect_identical(g$colour[i], .colour("flagged_rain"))
})

test_that("set-aside floods are told apart by reason, hollow, in the reason's colour", {
  f <- flags_fixture()
  g <- .event_groups(f$events)
  out <- !f$events$use
  expect_true(all(g$geom[out] == "open"))
  expect_true(all(g$geom[!out] == "point"))
  expect_true("Flagged peak" %in% g$label)
  expect_true("Flagged rise" %in% g$label)
  expect_identical(unique(g$colour[g$label == "Flagged peak"]), .colour("flagged_peak"))
  expect_identical(unique(g$colour[g$label == "Flagged rise"]), .colour("flagged_rise"))
  # A table with no flags column keeps the single hollow group.
  plain <- f$events[, setdiff(names(f$events), "flags")]
  expect_true(all(.event_groups(plain)$label[!plain$use] == "Screened out"))
  expect_s3_class(ggplot2::autoplot(f$events, "balance"), "ggplot")
})

test_that("flow_quality draws the band, year and record plots", {
  f <- flags_fixture()
  fq <- flow_quality(f$time, f$flow, f$code)
  expect_true(is.data.frame(fq$record))
  expect_identical(sum(fq$record$missing), 7L)
  for (type in c("band", "year", "record")) {
    expect_s3_class(ggplot2::autoplot(fq, type), "ggplot")
    file <- tempfile(fileext = ".png")
    pdm_save(fq, file, type = type)
    expect_true(file.exists(file))
    unlink(file)
  }
  spec <- .flags_spec(fq, "record", f$events, 1L, NULL, NULL, 48)
  expect_setequal(spec$bands$label, c("Flood window", "Rise to the peak"))
  expect_true(all(c("Flow", "Flagged step") %in% spec$series$label))
  expect_match(spec$subtitle, "of the rise flagged or missing")
  gap <- .flags_spec(fq, "record", NULL, NULL, "2019-10-01", "2019-12-01", 48)
  expect_null(gap$bands)
})

test_that("the flow quality plots refuse what they cannot draw", {
  f <- flags_fixture()
  fq <- flow_quality(f$time, f$flow, f$code)
  expect_error(ggplot2::autoplot(fq, "record", events = f$events, event = 99999L), "row of one event")
  expect_error(ggplot2::autoplot(fq, "record", events = data.frame(a = 1), event = 1L), "from find_events")
  expect_error(ggplot2::autoplot(fq, "record", from = "2030-01-01", to = "2030-02-01"), "no record")
  none <- flow_quality(f$time, f$flow, NULL)
  expect_error(ggplot2::autoplot(none, "band"), "nothing to plot")
})

# Guards: a name defined twice at the top level silently replaces the first (the chart colours
# once took the name of the project log's roles)
test_that("no name is defined twice in the source", {
  folder <- testthat::test_path("..", "..", "R")
  skip_if_not(file.exists(file.path(folder, "style.R")), "the source is not here")
  lines <- unlist(lapply(list.files(folder, full.names = TRUE), readLines))
  found <- regmatches(lines, regexpr("^[.A-Za-z][.A-Za-z0-9_]*(?= <- )", lines, perl = TRUE))
  expect_equal(unique(found[duplicated(found)]), character(0))
})
