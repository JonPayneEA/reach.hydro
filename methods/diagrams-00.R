# Box and arrow diagrams for 00-events.qmd. Needs diagrams.R (diagram(), %||%) to be sourced first.
# Nothing here reads data: every box states what the chapter states.
.b00 <- function(id, x, y, w, h, label, kind) data.frame(id, x, y, w, h, label, kind)

# The idea of DMCA-ESR in two rows: from the two records to the response time, then from the
# response time to the events table.
fig_events_idea <- function(file) {
  B <- .b00
  boxes <- rbind(
    B("rec", 1.3, 4.1, 2.3, 1.6, "Rain and flow\nrecords", "file"),
    B("s1", 4.2, 4.1, 2.5, 1.6, "1 Accumulate\nrain and flow", "fun"),
    B("s2", 7.1, 4.1, 2.5, 1.6, "2 Subtract a moving\naverage of window\n2h + 1 steps", "fun"),
    B("s3", 10.0, 4.1, 2.5, 1.6, "3 Correlate the two\nfor every h", "fun"),
    B("tr", 12.9, 4.1, 2.5, 1.6, "Response time Tr\nh of the lowest\ncorrelation", "out"),
    B("s4", 12.9, 1.4, 2.5, 1.6, "4 Fluctuations at\nTr: runs where both\nrain and flow move", "fun"),
    B("s5", 10.0, 1.4, 2.5, 1.6, "5 Move the edges\nto where rain and\nflow start and stop", "fun"),
    B("s6", 7.1, 1.4, 2.5, 1.6, "6 Drop events\nwithout dry spells;\nmerge overlaps", "fun"),
    B("s7", 4.2, 1.4, 2.5, 1.6, "7 One flood each:\nindependence rule,\nrecession extended", "fun"),
    B("out", 1.3, 1.4, 2.3, 1.6, "Events table\nand baseflow\nline", "out"))
  arrows <- data.frame(from = c("rec", "s1", "s2", "s3", "tr", "s4", "s5", "s6", "s7"),
                       to = c("s1", "s2", "s3", "tr", "s4", "s5", "s6", "s7", "out"))
  diagram(boxes, arrows, c(0, 14.2), c(0, 5.3), size = 2.5, file = file, width = 6.5, height = 3.2)
}

# Who calls the shared method, and what each caller does with it. Dashed: written but not called by
# the pipeline.
fig_events_uses <- function(file) {
  B <- .b00
  ys <- c(7.4, 6.2, 5.0, 3.8, 2.6, 1.4, 0.2)
  boxes <- rbind(
    B("core", 1.9, 3.8, 3.4, 8.8, "find_events()\nresponse_time_dmca()\n\nC core, with an\nR reference", "fun"),
    B("m1", 8.0, ys[1], 4.7, 1.0, "1_rain: floods on the mean of the gauges", "out"),
    B("m3", 8.0, ys[2], 4.7, 1.0, "3_checks: floods, screen, stops, BFI", "out"),
    B("rc", 8.0, ys[3], 4.7, 1.0, "3_checks: recession dry spell of 3 Tr", "out"),
    B("m4", 8.0, ys[4], 4.7, 1.0, "4_calibration: events stage, timing / Tr", "out"),
    B("m5", 8.0, ys[5], 4.7, 1.0, "5_diagnostics: events scored, Tr of river and model", "out"),
    B("m7", 8.0, ys[6], 4.7, 1.0, "7_postprocessing: reads the floods table", "out"),
    B("sp", 8.0, ys[7], 4.7, 1.0, "split_responses(), score_responses(): not called", "note"))
  arrows <- data.frame(from = "core", to = "m4")  # level with the core: the others are drawn by `direct`
  direct <- data.frame(x = 3.6, y = ys[-4], xend = 5.6, yend = ys[-4],
                       dashed = c(rep(FALSE, 5), TRUE), label = "")
  diagram(boxes, arrows, c(0, 10.6), c(-0.8, 8.4), size = 2.6, file = file, width = 6.5,
          height = 4.4, direct = direct)
}
