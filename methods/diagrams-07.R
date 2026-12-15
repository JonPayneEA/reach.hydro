# Diagram for chapter 07. Needs diagram() from diagrams.R, which the chunk sources first.
# Nothing here reads data: every box states what the chapter states.

# From the hand-offs to a recommendation (07-postprocessing.qmd, Candidate sets and the recommendation).
fig_pp_flow <- function(file) {
  B <- function(id, x, y, w, h, label, kind) data.frame(id, x, y, w, h, label, kind)
  boxes <- rbind(
    B("in", 2.1, 5.0, 3.6, 1.5, "Hand-offs read\n3_checks: floods, flow\n4_calibration: candidate", "file"),
    B("sets", 6.6, 5.0, 3.6, 1.5, "Build four sets\ndefault, family,\nfitted AR, ARMA", "fun"),
    B("chk", 11.1, 5.0, 3.6, 1.5, "Check each set\nroots, decay time,\ninvertible MA part", "gate"),
    B("out", 2.1, 2.4, 3.6, 1.5, "handoff.yml\nrecommendation, adopted: false\nFEWS parameters block", "store"),
    B("rec", 6.6, 2.4, 3.6, 1.5, "Recommend\nlowest MAE at key lead;\nsimpler set within 2% wins", "gate"),
    B("sc", 11.1, 2.4, 3.6, 1.5, "Score each set\nMAE with and without\nupdate, validation floods", "fun"))
  arrows <- data.frame(from = c("in", "sets", "chk", "sc", "rec"),
                       to = c("sets", "chk", "sc", "rec", "out"),
                       label = c("", "", "", "", ""))
  diagram(boxes, arrows, c(0, 13.2), c(1.4, 5.9), size = 2.6, file = file, width = 6.5)  # height from the axis limits
}
