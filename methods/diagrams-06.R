# Diagram for chapter 06. Needs diagram() from diagrams.R, which the chunk sources first.
# Nothing here reads data: every box states what the chapter states.

# The three methods of input_uncertainty() and what each writes (06-uncertainty.qmd, Purpose).
fig_unc_methods <- function(file) {
  B <- function(id, x, y, w, h, label, kind) data.frame(id, x, y, w, h, label, kind)
  boxes <- rbind(
    B("in", 1.5, 2.4, 2.7, 5.4, "Inputs\n\nmodel from\n4_calibration\n\nrain, PET, flow\n\nrain_error\neffort", "file"),
    B("m1", 5.1, 4.8, 3.3, 1.6, "Method 1: scenarios\nrain and PET 10% out\n5 runs", "fun"),
    B("m2", 5.1, 2.4, 3.3, 1.6, "Method 2: storm runs\none rain factor a storm\n50, 100 or 200 runs", "fun"),
    B("m3", 5.1, 0, 3.3, 1.6, "Method 3: Bayesian\nDREAM(ZS), Box-Cox AR(1)\nthorough only", "gate"),
    B("o1", 9.3, 4.8, 3.9, 1.6, "Volume, peak and NSE\nchange for each scenario", "out"),
    B("o2", 9.3, 2.4, 3.9, 1.6, "5, 50 and 95% band at\nthe ten largest floods", "out"),
    B("o3", 9.3, 0, 3.9, 1.6, "100 posterior runs plus\nerror: band and coverage", "out"),
    B("h", 12.6, 2.4, 1.9, 5.4, "6_uncertainty/\nhandoff.yml\nreport\nplots", "store"))
  arrows <- data.frame(from = c("in", "in", "in", "m1", "m2", "m3", "o1", "o2", "o3"),
                       to = c("m1", "m2", "m3", "o1", "o2", "o3", "h", "h", "h"))
  diagram(boxes, arrows, c(0, 13.7), c(-1, 5.8), size = 2.6, file = file, width = 6.5)  # height from the axis limits
}
