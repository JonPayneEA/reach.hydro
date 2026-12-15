# Rain module method (01-rain.qmd). Uses diagram() and B() from diagrams.R.
fig_rain <- function(file) {
  boxes <- rbind(
    B("g", 1.7, 4.2, 3.0, 1.2, "Gauge files\nor hydrology API\nboundary, positions", "file"),
    B("a", 5.5, 4.2, 3.0, 1.2, "One regular step\ngaps stay gaps\nPET interpolated", "fun"),
    B("m", 9.3, 4.2, 3.2, 1.2, "Missing-gauge rule\nweights renormalised\nall missing gives NA", "gate"),
    B("w", 13.1, 4.2, 3.0, 1.2, "Averages\nThiessen, equal, idw,\nmultiquadric, kriging", "fun"),
    B("c", 13.1, 1.6, 3.0, 1.2, "Compare with flow\nmissed events, double mass,\nresponse, lag", "fun"),
    B("r", 9.3, 1.6, 3.2, 1.2, "Rank with 90% ranges\ndrop near-copies", "fun"),
    B("o", 5.5, 1.6, 3.0, 1.2, "Recommended rain\nand handoff.yml", "out"))
  arrows <- data.frame(from = c("g", "a", "m", "w", "c", "r"), to = c("a", "m", "w", "c", "r", "o"))
  diagram(boxes, arrows, c(0, 14.9), c(0.6, 5.2), size = 2.7, file = file, width = 9, height = 3.4)
}
