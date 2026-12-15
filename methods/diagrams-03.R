# Box and arrow diagrams for 03-checks.qmd. Needs diagrams.R (diagram(), %||%) to be sourced first.
# Nothing here reads data: every box states what the chapter states.
.b03 <- function(id, x, y, w, h, label, kind) data.frame(id, x, y, w, h, label, kind)

# The order of the calls made by check_record() (the call path list in the chapter).
fig_checks_sequence <- function(file) {
  B <- .b03
  boxes <- rbind(
    B("s1", 1.7, 5.2, 3.0, 1.5, "1 Settings\nread_site_settings()", "fun"),
    B("s2", 5.2, 5.2, 3.0, 1.5, "2 Series\nunits, grid, gaps", "fun"),
    B("s3", 8.7, 5.2, 3.0, 1.5, "3 Inputs\ncheck_inputs()", "fun"),
    B("s4", 12.2, 5.2, 3.0, 1.5, "4 Balance\nwater_balance()", "fun"),
    B("s5", 12.2, 2.6, 3.0, 1.5, "5 Floods\nfind_events()\nscreen_events()", "fun"),
    B("s6", 8.7, 2.6, 3.0, 1.5, "6 Quality\nflow_quality()\nif codes exist", "fun"),
    B("s7", 5.2, 2.6, 3.0, 1.5, "7 Recessions\nrecession_\nanalysis()", "fun"),
    B("s8", 1.7, 2.6, 3.0, 1.5, "8 Gauges\ngauge_response()\nif rain_gauges set", "fun"),
    B("h", 1.7, 0.4, 3.0, 0.8, "handoff.yml", "out"))
  arrows <- data.frame(from = c("s1", "s2", "s3", "s4", "s5", "s6", "s7", "s8"),
                       to = c("s2", "s3", "s4", "s5", "s6", "s7", "s8", "h"))
  diagram(boxes, arrows, c(0, 13.9), c(0, 6.2), size = 2.6, file = file, width = 6.5, height = 3.2)
}

# What stops the run and what is only noted (section "What stops the run, and what is only noted").
fig_checks_stops <- function(file) {
  B <- .b03
  boxes <- rbind(
    B("g1", 5.4, 6.6, 4.2, 1.0, "1 whole-record runoff ratio > 1", "gate"),
    B("g2", 5.4, 5.1, 4.2, 1.0, "2 whole-record loss over PE > 1", "gate"),
    B("g3", 5.4, 3.6, 4.2, 1.0, "3 missing flow > limit (25%)", "gate"),
    B("g4", 5.4, 2.1, 4.2, 1.0, "4 floods kept < limit (10)", "gate"),
    B("n", 5.4, 0.2, 4.2, 1.4, "Notes: flagged rain or flow,\nset-aside share, ratio shift", "note"),
    B("st", 10.2, 4.35, 3.0, 5.6, "stops in the handoff\nrun halts before\n4_calibration", "out"),
    B("nt", 10.2, 0.2, 3.0, 1.0, "notes in the handoff\nthe run goes on", "out"))
  arrows <- data.frame(from = "n", to = "nt")
  ys <- c(6.6, 5.1, 3.6, 2.1)
  direct <- data.frame(x = 7.5, y = ys, xend = 8.7, yend = ys, dashed = FALSE, label = "")
  diagram(boxes, arrows, c(2.9, 12.1), c(-0.8, 7.4), size = 2.7, file = file, width = 6.5, height = 4,
          direct = direct)
}
