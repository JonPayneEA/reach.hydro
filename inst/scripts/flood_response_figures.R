# ============================================================ #
# Tool:         flood_response_figures
# Description:  Draws the diagrams of the flood-response guide (vignettes/flood-response-objective)
#               from hand-built hydrographs and the package's own catalogue and scoring code
# Flode Module: reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-12-16
# Tier:         2
# Inputs:       None
# Outputs:      Ten PNG files in `out` (two are schematics, not results)
# Dependencies: reach.hydro, grDevices (cairo)
# ============================================================ #
#
# Usage, from the package folder:
#   out <- "vignettes/flood-response-objective"; source("inst/scripts/flood_response_figures.R")

if (!exists("out")) out <- "flood-response-figures"
dir.create(out, showWarnings = FALSE, recursive = TRUE)
if (!"package:reach.hydro" %in% search() && !exists(".flood_prepare")) {
  suppressMessages(pkgload::load_all(".", quiet = TRUE))
}
ink <- "#191919"; mute <- "#666666"; blue <- "#257de0"; orange <- "#f47230"; grid <- "#e6e6e6"
tint <- c(base = "#dcdcdc", peak = "#fbe3d4", shape = "#d6e6f8", vol = "#e6e6e6")

fr_flow <- function(n = 400, base = 20, peaks = list(c(100, 80)), rise = 6, fall = 14) {
  q <- rep(base, n); t <- seq_len(n)
  for (p in peaks) {
    up <- t > p[1] - rise & t <= p[1]; q[up] <- q[up] + p[2] * (1 - (p[1] - t[up]) / rise)
    down <- t > p[1]; q[down] <- q[down] + p[2] * exp(-(t[down] - p[1]) / fall)
  }
  q
}
fr_events <- function(spans, response_h = 6) {
  ev <- data.frame(event = seq_along(spans), flow_start = vapply(spans, `[`, 1, 1),
                   flow_end = vapply(spans, `[`, 1, 2), use = TRUE, flags = "")
  attr(ev, "response") <- list(response_h = response_h); ev
}
cat_of <- function(q, spans, settings = list(), qmed = 50) {
  settings$classification <- utils::modifyList(list(method = "qmed", qmed = qmed),
                                               settings$classification %||% list())
  suppressWarnings(.flood_prepare(fr_events(spans), NULL, q, warmup = 10, dt = 1, screen = NULL,
                                  settings = settings))
}
png_ <- function(name, w = 1500, h = 850) png(file.path(out, name), w, h, res = 170, type = "cairo")
par_ <- function(...) par(mar = c(4.2, 4.4, 2.2, 1), family = "sans", col.axis = mute, col.lab = ink,
                          col.main = ink, cex.main = 1.05, font.main = 1, las = 1, ...)
base_plot <- function(x, y, xlab = "Time (hours)", ylab = "Flow (m3/s)", main = "", ...) {
  plot(x, y, type = "n", xlab = xlab, ylab = ylab, main = main, bty = "n", ...)
  abline(h = pretty(y), col = grid, lwd = 1)
}
band <- function(a, b, col, ytop = par("usr")[4], ybot = par("usr")[3]) rect(max(a - 0.5, par("usr")[1]), ybot, min(b + 0.5, par("usr")[2]), ytop, col = col, border = NA)
lab <- function(x, y, txt, col = ink, adj = c(0, 0.5), cex = 0.8, ...) text(x, y, txt, col = col, adj = adj, cex = cex, ...)

## 1. Anatomy of one catalogue row
q <- fr_flow(); cat <- cat_of(q, list(c(94, 180)))
w <- cat$windows[[1]]; tab <- cat$table
png_("f1_anatomy.png")
par_(); xs <- 60:200; base_plot(xs, q[xs], main = "One observed flood and the windows the objective reads", ylim = c(0, 125))
band(min(w$baseline), max(w$baseline), tint[["base"]]); abline(h = pretty(c(0, 125)), col = grid)
band(min(w$shape), max(w$shape), adjustcolor(blue, 0.12), ytop = 118, ybot = 0)
lines(xs, q[xs], lwd = 2.4, col = ink)
abline(h = tab$observed_baseline, lty = 2, col = mute)
segments(tab$observed_peak_index + 4, tab$observed_baseline, tab$observed_peak_index + 4, tab$observed_peak, col = orange, lwd = 2)
points(tab$observed_peak_index, tab$observed_peak, pch = 19, cex = 1.3, col = orange)
lab(tab$observed_peak_index + 7, 78, "peak rise\n80 m3/s", col = orange)
lab(tab$observed_peak_index + 1, 106, "observed peak", col = ink, adj = c(0, 0.5))
lab(150, 26, "dashed: the baseline", col = mute)
lab(min(w$baseline) - 2, 45, "baseline\nwindow", col = mute, adj = c(1, 0.5))
lab(118, 112, "shape window (blue): start of event to peak plus two response times", col = blue, adj = c(0, 0.5), cex = 0.72)
arrows(94, 6, 180, 6, length = 0.06, code = 3, col = mute); lab(125, 11, "volume window: the whole event", col = mute)
dev.off()

## 2. Response against peak
q <- fr_flow(peaks = list(c(100, 80), c(250, 40))); spans <- list(c(94, 180), c(244, 330))
cat <- cat_of(q, spans, list(profile = "full")); sim <- 95 + (q - 20) * 5 / 80
dg <- .flood_diagnose(cat, sim)
png_("f2_response.png")
par_(); xs <- 60:200; base_plot(xs, q[xs], main = "A model with the right peak and no response", ylim = c(0, 125))
lines(xs, q[xs], lwd = 2.4, col = ink); lines(xs, sim[xs], lwd = 2.4, col = blue)
points(100, 100, pch = 19, col = ink, cex = 1.2); points(100, sim[100], pch = 21, bg = "white", col = blue, cex = 1.2, lwd = 2)
lab(108, 68, "observed", col = ink); lab(150, 101.5, "simulated", col = blue)
text(70.5, 60, "observed\nrise 80", col = ink, cex = 0.72, adj = c(1, 0.5)); segments(72, 20, 72, 100, col = ink, lwd = 1.5)
text(75.5, 112, "simulated\nrise 5", col = blue, cex = 0.72, adj = c(0.5, 0.5)); segments(74, 95, 74, 100, col = blue, lwd = 1.5)
lab(125, 78, sprintf("peak error %.0f%%: the conventional view sees nothing wrong", 100 * dg$peak_error[1]), col = mute, cex = 0.75)
lab(125, 71, sprintf("response ratio %.3f: the response loss is large", dg$response_ratio[1]), col = orange, cex = 0.75)
dev.off()

## 3. Timing
q <- fr_flow(); cat <- cat_of(q, list(c(94, 180)))
shifts <- c(early = -9, right = 0, late = 9)
png_("f3_timing.png", 1700, 800)
layout(matrix(1:2, 1), widths = c(1.35, 1)); par_()
xs <- 70:150; base_plot(xs, q[xs], main = "Timing is the shift of the peak", ylim = c(0, 110))
lines(xs, q[xs], lwd = 2.6, col = ink)
cols <- c(early = orange, late = blue)
for (nm in c("early", "late")) { s <- c(q[-seq_len(abs(shifts[[nm]]))], rep(20, abs(shifts[[nm]]))); if (shifts[[nm]] > 0) s <- c(rep(20, shifts[[nm]]), q[seq_len(length(q) - shifts[[nm]])]); lines(xs, s[xs], lwd = 2, col = cols[[nm]]) }
lab(72, 100, "observed", col = ink); lab(72, 93, "9 h early", col = orange); lab(72, 86, "9 h late", col = blue)
lab(113, 108, "response time Tr = 6 h", col = mute, cex = 0.75)
err <- seq(-4, 4, by = 0.02); capped <- pmax(pmin(err, 3), -3)
base_plot(err, capped^2, xlab = "Timing error (response times)", ylab = "Timing loss (squared)", main = "The loss caps at three response times", ylim = c(0, 10))
lines(err, capped^2, lwd = 2.6, col = blue); abline(v = c(-3, 3), lty = 2, col = mute)
lab(-3.2, 8.2, "cap", col = mute, adj = c(1, 0.5)); lab(3.2, 8.2, "cap", col = mute)
lab(0, 9.4, "a missing response scores as the cap", col = orange, adj = c(0.5, 0.5), cex = 0.75)
dev.off()

## 4. Shape and volume
q <- fr_flow(); cat <- cat_of(q, list(c(94, 180)))
slow <- fr_flow(fall = 28); fast <- fr_flow(fall = 7)
dgs <- lapply(list(slow = slow, fast = fast), function(s) .flood_diagnose(cat, s))
w <- cat$windows[[1]]
png_("f4_shape_volume.png")
par_(); xs <- 80:210; base_plot(xs, q[xs], main = "Right peak, wrong recession: shape and volume", ylim = c(0, 110))
band(min(w$shape), max(w$shape), adjustcolor(blue, 0.10), ytop = 105, ybot = 0)
lines(xs, q[xs], lwd = 2.6, col = ink); lines(xs, slow[xs], lwd = 2, col = orange); lines(xs, fast[xs], lwd = 2, col = blue)
lab(150, 76, "observed", col = ink); lab(150, 69, sprintf("slow recession: volume %+.0f%%", 100 * dgs$slow$volume_error[1]), col = orange)
lab(150, 62, sprintf("fast recession: volume %+.0f%%", 100 * dgs$fast$volume_error[1]), col = blue)
lab(118, 104, "shaded: shape window, read step by step", col = blue, cex = 0.72)
lab(118, 98, "volume window: the whole event, read as one total", col = mute, cex = 0.72)
dev.off()

## 5. Two peaks in one event
q <- fr_flow(peaks = list(c(100, 80), c(150, 60)), fall = 10); cat <- cat_of(q, list(c(94, 230)))
png_("f5_multipeak.png")
par_(); xs <- 70:240; base_plot(xs, q[xs], main = "Two peaks in one event: windows that do not overlap", ylim = c(0, 125))
cols2 <- c("#fbe3d4", "#d6e6f8")
for (i in seq_len(nrow(cat$table))) { ww <- cat$windows[[i]]; band(min(ww$peak), max(ww$peak), cols2[(i - 1) %% 2 + 1]) }
abline(h = pretty(c(0, 125)), col = grid)
lines(xs, q[xs], lwd = 2.6, col = ink)
pk <- cat$table$observed_peak_index; points(pk, q[pk], pch = 19, col = orange, cex = 1.3)
lab(pk[1] + 3, q[pk[1]] + 4, "peak 1", col = ink); lab(pk[2] + 3, q[pk[2]] + 4, "peak 2", col = ink)
lab(72, 120, "each peak is scored in its own window; the event splits at the lowest flow between them", col = mute, cex = 0.72)
dev.off()

## 6. False responses
q <- fr_flow(); cat <- cat_of(q, list(c(94, 180)), list(component_weights = c(response = 0.3, peak = 0, timing = 0.2, shape = 0.2, volume = 0.1, false = 0.2)))
sim <- q; sim[300:312] <- sim[300:312] + c(2, 8, 20, 30, 28, 20, 14, 9, 6, 4, 3, 2, 1)
png_("f6_false.png")
par_(); xs <- 60:380; base_plot(xs, q[xs], main = "A false response: a flood the model makes that did not happen", ylim = c(0, 125))
lines(xs, q[xs], lwd = 2.6, col = ink); lines(xs, sim[xs], lwd = 2, col = blue)
abline(h = cat$false$marker, lty = 2, col = mute); lab(175, cat$false$marker + 5, "flood marker", col = mute)
lab(212, 75, "no observed event here", col = mute); lab(212, 66, "the false-response term penalises\nsimulated flow above the marker", col = blue, cex = 0.72)
dev.off()

## 7. Classes and weights
set.seed(3)
peaks <- c(round(runif(4, 8, 14)), round(runif(4, 18, 38)), round(runif(4, 42, 88)), round(runif(2, 95, 190)), 260)
q <- rep(10, 3000); spans <- list(); at <- 80
for (p in peaks) { q <- q + fr_flow(n = 3000, base = 0, peaks = list(c(at, p)), rise = 5, fall = 10); spans[[length(spans) + 1]] <- c(at - 6, at + 70); at <- at + 200 }
cat7 <- cat_of(q, spans, qmed = 50); t7 <- cat7$table[cat7$table$quality_status == "ok", ]
png_("f7_classes.png", 1700, 800); layout(matrix(1:2, 1), widths = c(1.2, 1)); par_()
cl <- c("#9ecae1", "#6baed6", "#3182bd", "#08519c")
o <- order(t7$observed_peak); pk <- t7$observed_peak[o]
plot(seq_along(pk), pk, type = "n", xlab = "Events, smallest to largest", ylab = "Observed peak (m3/s)", main = "Events fall into four classes", bty = "n", ylim = c(0, 290))
abline(h = pretty(c(0, 290)), col = grid)
abline(h = cat7$boundaries$breaks, lty = 2, col = mute)
points(seq_along(pk), pk, pch = 19, col = cl[t7$class_index[o]], cex = 1.5)
lab(11, cat7$boundaries$breaks[1] - 9, "0.5 x QMED", col = mute, cex = 0.7); lab(11, cat7$boundaries$breaks[2] + 9, "QMED", col = mute, cex = 0.7); lab(11, cat7$boundaries$breaks[3] + 9, "2 x QMED", col = mute, cex = 0.7)
legend("topleft", legend = c("small", "moderate", "significant", "large"), pch = 19, col = cl, bty = "n", cex = 0.8, text.col = ink)
ew <- t7$event_weight[o]
barplot(ew, col = cl[t7$class_index[o]], border = NA, xlab = "Events, smallest to largest", ylab = "Weight in the objective", main = "Each class counts for a fixed share", ylim = c(0, max(ew) * 1.25), names.arg = rep("", length(ew)))
cw <- cat7$weights$effective
mtext(sprintf("class shares: %s", paste(sprintf("%.0f%%", 100 * cw), collapse = " / ")), side = 3, line = -1.2, col = mute, cex = 0.7)
dev.off()

## 8. What each component sees: three simulations
q <- fr_flow(peaks = list(c(100, 80), c(250, 40))); spans <- list(c(94, 180), c(244, 330))
cat <- cat_of(q, spans); obj <- .flood_response_objective(cat)
late <- c(rep(20, 5), q[seq_len(length(q) - 5)])
flat <- 20 + (q - 20) * 0.35
fatrec <- fr_flow(peaks = list(c(100, 80), c(250, 40)), fall = 40)
sims <- list("Right but 5 h late" = late, "Rise only 35% of observed" = flat, "Recession three times too slow" = fatrec)
terms <- sapply(sims, function(s) obj$terms(s)[c("response", "timing", "shape", "volume")])
png_("f8_components.png", 1700, 850); layout(matrix(c(1, 2, 3, 4), 2, byrow = TRUE)); par_()
xs <- 70:200
for (i in seq_along(sims)) { base_plot(xs, q[xs], main = names(sims)[i], ylim = c(0, 110), xlab = "", ylab = "Flow"); lines(xs, q[xs], lwd = 2.4, col = ink); lines(xs, sims[[i]][xs], lwd = 2.2, col = blue) }
par(mar = c(4.2, 6.2, 2.2, 1))
m <- terms; bp <- barplot(m, beside = TRUE, horiz = TRUE, col = c("#c9dffa", "#f9c9ad", "#a4c8f2", "#e7e7e7"), border = NA, names.arg = c("late", "low rise", "slow recession"), xlab = "Scaled loss (1 = a miss of the stated tolerance)", main = "Which component sees which failure", cex.names = 0.75, xlim = c(0, max(m) * 1.1))
legend("topright", legend = rownames(m), fill = c("#c9dffa", "#f9c9ad", "#a4c8f2", "#e7e7e7"), border = NA, bty = "n", cex = 0.75)
dev.off()

## 0. How the objective is built: fixed once, scored many times
png_("f0_flow.png", 1600, 760)
par(mar = c(0.5, 0.5, 2.4, 0.5), family = "sans", col.main = ink, cex.main = 1.05, font.main = 1)
plot(NULL, xlim = c(0, 100), ylim = c(0, 52), axes = FALSE, xlab = "", ylab = "",
     main = "Schematic: what is fixed before the search, and what the search changes")
box_ <- function(x, y, w, h, txt, col, border = mute, cex = 0.78) {
  rect(x, y, x + w, y + h, col = col, border = border, lwd = 1.4)
  text(x + w / 2, y + h / 2, txt, col = ink, cex = cex)
}
arr <- function(x0, y0, x1, y1) arrows(x0, y0, x1, y1, length = 0.08, col = mute, lwd = 1.4)
rect(1, 20, 62, 49, col = adjustcolor(blue, 0.06), border = NA)
text(2, 47, "Fixed before the search, from the observations alone", adj = c(0, 0.5), col = blue, cex = 0.8, font = 2)
box_(3, 34, 16, 9, "Observed flow,\nevents and rain", "#ffffff")
box_(25, 34, 17, 9, "Catalogue: one row per\nobserved flood peak,\nwith its windows", "#ffffff")
box_(47, 34, 14, 9, "Classes and\nclass weights", "#ffffff")
box_(25, 22, 17, 8, "Fixed scales\n(tolerances)", "#ffffff")
box_(47, 22, 14, 8, "Event weights:\nclass share / events", "#ffffff")
arr(19, 38.5, 25, 38.5); arr(42, 38.5, 47, 38.5); arr(54, 34, 54, 30); arr(42, 26, 47, 26)
rect(1, 3, 99, 17, col = adjustcolor(orange, 0.07), border = NA)
text(2, 15, "Changed by every trial of the search", adj = c(0, 0.5), col = orange, cex = 0.8, font = 2)
box_(3, 5, 16, 8, "Parameters", "#ffffff", orange)
box_(25, 5, 16, 8, "PDM run:\nsimulated flow", "#ffffff", orange)
box_(44, 5, 27, 8, "Per event: response, peak, timing,\nshape, volume (and false)", "#ffffff", orange, cex = 0.7)
box_(75, 5, 22, 8, "Scaled, weighted\nsum: one score", "#ffffff", orange)
arr(19, 9, 25, 9); arr(41, 9, 44, 9); arr(71, 9, 75, 9)
arr(34, 34, 34, 30)
arr(54, 22, 56, 13.2)
arr(87, 13, 87, 33); text(88, 28, "feeds the optimiser:\nDDS or Nelder-Mead\n(not L-BFGS-B)", adj = c(0, 0.5), col = ink, cex = 0.74)
text(68, 44, "The catalogue, the scales and the weights\nnever see a simulation.", adj = c(0, 0.5), col = mute, cex = 0.74)
dev.off()

## 9. Stage C feasibility illustration (schematic)
set.seed(5)
x <- c(runif(60, -0.02, 0.12)); y <- 0.2 + 0.5 * exp(-8 * pmax(x, 0)) * runif(60, 0.4, 1.3) + 0.1 * pmax(x, 0)
png_("f9_stagec.png", 1400, 800); par_()
plot(x, y, type = "n", bty = "n", xlim = c(-0.04, 0.125), ylim = c(0.2, 0.9), xlab = "Rise in (1 - NSE) over the continuous fit", ylab = "Flood-response loss", main = "Stage C: feasible candidates always rank above infeasible ones")
abline(h = pretty(y), col = grid); rect(-0.03, par("usr")[3], 0.05, par("usr")[4], col = adjustcolor(blue, 0.07), border = NA)
abline(v = 0.05, lty = 2, col = mute); points(x, y, pch = 19, cex = 1.1, col = ifelse(x <= 0.05, blue, "#b0b0b0"))
lab(0.052, par("usr")[4] - 0.015, "limit: 0.05", col = mute); lab(-0.027, par("usr")[4] - 0.015, "feasible", col = blue)
lab(0.065, par("usr")[3] + 0.06, "ranked below every feasible point,\nby how far outside (1e6 + excess)", col = mute, cex = 0.72)
lab(-0.027, par("usr")[3] + 0.02, "illustration, not a result", col = mute, cex = 0.7)
dev.off()

