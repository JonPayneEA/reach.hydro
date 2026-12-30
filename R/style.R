# ============================================================ #
# Tool:         style
# Description:  What each colour means in this package's charts, on top of the Flode chart style
# Flode Module: reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-12-27
# Modified:     2026-12-27 - First version
# Tier:         1
# Inputs:       Names of roles
# Outputs:      Hex colours
# Dependencies: reach.viz
# ============================================================ #

# The colours come from reach.viz, and no file here holds a hex colour: a test checks that. These
# are functions, not constants, so a change there needs no rebuild here.

# Every role: the ones reach.viz gives a meaning to, and those only this package draws.
.colours <- function() {
  flood <- reach.viz::flood_colours()
  group <- reach.viz::flood_palette()
  c(
    flood[c("observed", "simulated", "rain", "alternative", "threshold", "reference",
            "band_inner", "band_outer", "soft", "pale")],
    text = flood[["ink"]], grid = flood[["rule"]],
    # The windows of a calibration.
    calibration = flood[["reference"]], validation = group[["orange"]],
    test = group[["green"]],
    # The verdict on a run in the project's log.
    better = group[["green"]], worse = group[["vermillion"]],
    # Why a flood was set aside: reach.forcing gives each reason its colour.
    flag = flood[["alternative"]], reach.forcing::event_flag_colours()
  )
}

.colour <- function(which) unname(.colours()[which])

.tint <- function(role, alpha) grDevices::adjustcolor(.colour(role), alpha)

# How strongly the window bands are filled.
.band_alpha <- c(calibration = 0.18, validation = 0.2)

# Series of equal standing. Black and grey follow the six group colours, for charts with no
# observed line to confuse them with.
.series_colours <- function(n) {
  colours <- unname(c(reach.viz::flood_palette(), .colour(c("observed", "reference"))))
  .check(.whole(n, 1, length(colours)),
         sprintf("A chart takes at most %d series; choose fewer", length(colours)))
  colours[seq_len(n)]
}

# Small to large in one blue.
.size_colours <- function(n) {
  ends <- reach.viz::flood_colours(c("band_inner", "simulated", "ink"))
  grDevices::colorRampPalette(ends)(n + 1L)[seq_len(n)]
}

# One series of a chart, and the two ways to draw a chart's description.
.layer <- function(...) reach.viz::flood_layer(...)

.draw_base <- function(spec) reach.viz::flood_draw(spec)

.draw_gg <- function(spec) reach.viz::flood_ggplot(spec)
