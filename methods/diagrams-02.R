# Diagrams for module 2 (02-rating.qmd). Helpers (diagram(), B()) come from diagrams.R, which the
# chapter sources first. Nothing here reads data: every box states what the chapter states.

# What 2_rating/handoff.yml carries and who reads it (02-rating.qmd, "The handoff").
fig_rating_handoff <- function(file) {
  boxes <- rbind(
    B("in", 1.8, 5.2, 3.2, 2.1, "Inputs\narchived flow and stage\ngaugings\nratings export", "file"),
    B("rv", 5.9, 5.2, 3.2, 2.1, "review_rating()\nrecord check\ngaugings vs rating\ncandidate and band", "fun"),
    B("fu", 5.9, 2.6, 3.2, 1.1, "rating_follow_up()\none verdict", "fun"),
    B("ho", 10.0, 3.9, 3.4, 1.2, "2_rating/handoff.yml\nthe only file read on", "out"),
    B("rb", 10.0, 6.4, 3.4, 1.1, "rating_band\nfor peak tolerance", "note"),
    B("mk", 10.0, 1.4, 3.4, 1.1, "mask\nflow off the applied curve", "note"),
    B("rn", 14.2, 5.2, 2.8, 1.1, "1_rain\nwater balance", "store"),
    B("ca", 14.2, 2.6, 2.8, 1.1, "Calibration\nband, mask, top flow", "store"))
  arrows <- data.frame(from = c("in", "rv", "rv", "fu", "ho", "ho", "rb", "mk", "ho"),
                       to = c("rv", "fu", "ho", "ho", "rb", "mk", "ca", "ca", "rn"))
  diagram(boxes, arrows, c(0, 16), c(0.2, 7.6), size = 2.8, file = file, width = 9, height = 4.6)
}
