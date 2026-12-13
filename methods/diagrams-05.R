# Diagrams for chapter 5 (diagnostics). Needs diagrams.R sourced first (diagram(), B()).
# Every box states what the chapter states; nothing here reads data.

fig_diag_method <- function(file) {
  boxes <- rbind(
    B("cal", 2.0, 5.6, 3.2, 1.5, "4_calibration\ncandidate model\nand project", "file"),
    B("dg", 6.6, 5.6, 3.4, 1.5, "diagnose_site()\nnever recalibrates\nvalidation years only", "fun"),
    B("out", 11.4, 5.1, 3.8, 4.4, paste("Validation plots", "Parameters at a bound", "Largest events",
        "Warning thresholds", "Lead time and forecast skill", "Recession slopes", "Sensitivity (Morris)",
        "Stress tests", sep = "\n"), "out"),
    B("gate", 6.6, 2.7, 3.4, 2.1, "Effort decides which\nof the last three run:\nsensitivity, forecast,\nstress tests", "gate"),
    B("hf", 11.4, 1.6, 3.8, 1.2, "5_diagnostics/handoff.yml\nnothing reads it", "store"))
  arrows <- data.frame(from = c("cal", "dg", "gate", "out"), to = c("dg", "out", "out", "hf"),
                       dashed = c(FALSE, FALSE, TRUE, FALSE))
  diagram(boxes, arrows, c(0, 13.6), c(0.7, 7.9), size = 3, file = file, width = 6.5, height = 4)
}
