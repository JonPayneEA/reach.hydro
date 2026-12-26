# ============================================================ #
# Tool:         visuals_flags
# Description:  Plots of the flow's quality codes: the flagged share by flow band and by water
#               year, and the record itself with flagged and missing steps marked, so a reviewer
#               can see why a flood was set aside
# Flode Module: reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-12-10
# Tier:         1
# Inputs:       A pdm_flow_quality from flow_quality(); optionally screened events
# Outputs:      Plots in the reach.hydro house style, in base R (plot) and ggplot2 (autoplot)
# Dependencies: graphics; ggplot2 (suggested)
# ============================================================ #

#' Plot the quality codes of a flow record
#'
#' Draws the result of [reach.forcing::flow_quality()]:
#'
#' | `type` | Shows |
#' |---|---|
#' | `band` | the share of steps flagged in each flow band, low to peaks |
#' | `year` | the share flagged in each water year |
#' | `record` | the flow, with flagged steps marked on it and missing steps along the foot |
#'
#' The `band` plot is the one to read first. Flags that rise towards the peaks matter most, as
#' the peaks are what a flood model is fitted to, and a flood whose peak or rise is flagged is set
#' aside ([reach.forcing::screen_events()]). The `year` plot shows a gauge fault or a rating change as a year that
#' stands out.
#'
#' The `record` plot shows what is behind a set-aside flood. Give `events` (from
#' [reach.forcing::screen_events()]) and `event`, the row of the flood, to see it with `pad_h` hours either side,
#' its window shaded and its rise darker. Or give `from` and `to`. With neither, the whole record
#' is drawn.
#'
#' @param x A `pdm_flow_quality` from [reach.forcing::flow_quality()].
#' @param object The same, for `autoplot()`.
#' @param type One of the plots above.
#' @param events For the record plot: events from [reach.forcing::find_events()] or [reach.forcing::screen_events()], for the
#'   same flow series, to shade a flood.
#' @param event The row of `events` to show.
#' @param from,to For the record plot: the times to show, POSIXct or text such as
#'   `"2015-12-01"`.
#' @param pad_h Hours of record to show either side of the flood.
#' @param ... Not used.
#' @return `plot()`: `x`, invisibly. `autoplot()`: a ggplot.
#' @examples
#' time <- seq(as.POSIXct("2020-01-01", tz = "UTC"), by = "hour", length.out = 24 * 400)
#' flow <- 2 + 3 * pmax(0, sin(seq_along(time) / 90)) ^ 4
#' code <- ifelse(flow > 4.5 & seq_along(time) %% 2 == 0, "Estimated", "Good")
#' fq <- reach.forcing::flow_quality(time, flow, code)
#' plot(fq, "band")
#' @seealso [reach.forcing::flow_quality()], [reach.forcing::screen_events()], [pdm_colours()]
#' @export
plot.pdm_flow_quality <- function(x, type = c("band", "year", "record"), events = NULL,
                                  event = NULL, from = NULL, to = NULL, pad_h = 48, ...) {
  .draw_base(.flags_spec(x, match.arg(type), events, event, from, to, pad_h))
  invisible(x)
}

#' @rdname plot.pdm_flow_quality
#' @exportS3Method ggplot2::autoplot
autoplot.pdm_flow_quality <- function(object, type = c("band", "year", "record"), events = NULL,
                                      event = NULL, from = NULL, to = NULL, pad_h = 48, ...) {
  .draw_gg(.flags_spec(object, match.arg(type), events, event, from, to, pad_h))
}

.flags_spec <- function(x, type, events, event, from, to, pad_h) {
  .check(!is.null(x$by_band), paste0("There is nothing to plot: ", x$why))
  switch(type,
    band = .spec_flag_band(x),
    year = .spec_flag_year(x),
    record = .spec_flag_record(x, events, event, from, to, pad_h)
  )
}

.spec_flag_band <- function(x) {
  b <- x$by_band
  short <- sub(" \\(.*$", "", b$band)
  at <- seq_len(nrow(b))
  list(series = rbind(.layer(at, 100 * b$share, "Flagged share", .pdm_roles[["flag"]], lwd = 1.5),
                      .layer(at, 100 * b$share, "", .pdm_roles[["flag"]], geom = "point")),
       hlines = data.frame(panel = 1L, y = 100 * x$share, label = "Whole record",
                           colour = .pdm_roles[["reference"]]),
       xticks = list(at = at, labels = short), xlim = c(0.7, nrow(b) + 0.3),
       ylim = c(0, max(2, 1.1 * max(100 * b$share, 100 * x$share, na.rm = TRUE))),
       log = "", xlab = "Flow band", ylab = "Steps flagged (%)",
       title = "Flagged flow by flow band",
       subtitle = x$verdict, legend = "Flagged share")
}

.spec_flag_year <- function(x) {
  y <- x$by_year
  k <- seq_len(nrow(y))
  list(series = rbind(.layer(k, 100 * y$share, "Flagged share",
                             .pdm_roles[["flag"]], lwd = 1.5),
                      .layer(k, 100 * y$share, "", .pdm_roles[["flag"]],
                             geom = "point")),
       hlines = data.frame(panel = 1L, y = 100 * x$share, label = "Whole record",
                           colour = .pdm_roles[["reference"]]),
       xticks = list(at = k, labels = y$water_year), xlim = c(0.7, nrow(y) + 0.3),
       ylim = c(0, max(2, 1.1 * max(100 * y$share, 100 * x$share, na.rm = TRUE))),
       log = "", xlab = "Water year", ylab = "Steps flagged (%)",
       title = "Flagged flow by water year", subtitle = x$verdict, legend = "Flagged share")
}

.spec_flag_record <- function(x, events, event, from, to, pad_h) {
  r <- x$record
  .check(!is.null(r), "This flow_quality() result holds no record: run flow_quality() again")
  n <- nrow(r)
  dt_h <- as.numeric(stats::median(diff(as.numeric(r$time[seq_len(min(n, 1000L))]))), units = "secs") / 3600
  window <- rise <- NULL
  if (!is.null(event)) {
    .check(is.data.frame(events) && all(c("flow_start", "flow_end", "peak_row") %in% names(events)),
           "events must come from find_events() or screen_events() to show a flood")
    .check(length(event) == 1L && event %in% seq_len(nrow(events)),
           "event must be the row of one event in events")
    pad <- ceiling(pad_h / dt_h)
    rows <- seq.int(max(1L, events$flow_start[event] - pad), min(n, events$flow_end[event] + pad))
    window <- c(events$flow_start[event], events$flow_end[event])
    rise <- c(events$flow_start[event], events$peak_row[event])
  } else {
    lo <- if (is.null(from)) r$time[1] else as.POSIXct(from, tz = "UTC")
    hi <- if (is.null(to)) r$time[n] else as.POSIXct(to, tz = "UTC")
    .check(!is.na(lo) && !is.na(hi) && lo < hi, "from and to must be times, from first")
    rows <- which(r$time >= lo & r$time <= hi)
    .check(length(rows) > 1L, "There is no record between from and to")
  }
  d <- r[rows, , drop = FALSE]
  flow <- ifelse(d$missing, NA_real_, d$flow)
  top <- max(flow, na.rm = TRUE)
  series <- .layer(d$time, flow, "Flow", .pdm_roles[["observed"]], lwd = 0.9)
  if (any(d$flagged)) {
    series <- rbind(series, .layer(d$time[d$flagged], d$flow[d$flagged], "Flagged step",
                                   .pdm_roles[["flag"]], geom = "point"))
  }
  if (any(d$missing)) {
    series <- rbind(series, .layer(d$time[d$missing], rep(0, sum(d$missing)), "Missing flow",
                                   .pdm_roles[["gap"]], geom = "open"))
  }
  at <- function(i) r$time[i]
  bands <- rbind(
    if (!is.null(window)) data.frame(panel = 1L, xmin = at(window[1]), xmax = at(window[2]),
                                     label = "Flood window",
                                     fill = grDevices::adjustcolor(.pdm_roles[["reference"]], 0.18)),
    if (!is.null(rise)) data.frame(panel = 1L, xmin = at(rise[1]), xmax = at(rise[2]),
                                   label = "Rise to the peak",
                                   fill = grDevices::adjustcolor(.pdm_roles[["flagged_rise"]], 0.25)))
  rise_rows <- if (!is.null(rise)) seq.int(rise[1], rise[2])
  list(series = series, bands = bands, ylim = c(0, 1.05 * top), log = "",
       xlab = "", ylab = "Flow (m3/s)", title = "Flow with its flagged and missing steps",
       subtitle = sprintf("%d of %d steps flagged, %d missing%s", sum(d$flagged), nrow(d),
                          sum(d$missing),
                          if (!is.null(rise_rows)) {
                            sprintf("; %.0f%% of the rise flagged or missing",
                                    100 * mean(r$flagged[rise_rows] | r$missing[rise_rows]))
                          } else ""),
       legend = c("Flow", "Flagged step", "Missing flow"))
}
