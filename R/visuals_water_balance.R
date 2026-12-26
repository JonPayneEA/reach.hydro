# ============================================================ #
# Tool:         visuals_water_balance
# Description:  Plots of a water balance: the Budyko limits, year by year, and a double-mass curve
# Flode Module: reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-12-26
# Tier:         1
# Inputs:       A pdm_water_balance from reach.forcing::water_balance()
# Outputs:      Base or ggplot2 plots
# Dependencies: stats; graphics; ggplot2 (suggested)
# ============================================================ #

#' Plot a water balance
#'
#' Draws what [reach.forcing::water_balance()] finds:
#'
#' | `type` | Shows |
#' |---|---|
#' | `budyko` | each year's loss over rain against aridity, with both limits and Fu's curve |
#' | `years` | each year's runoff ratio and loss over potential evaporation, flagged years marked |
#' | `double_mass` | cumulative flow against cumulative rain, with a line through the ends |
#'
#' @param x,object A `pdm_water_balance` from [reach.forcing::water_balance()].
#' @param type One of the plots above.
#' @param ... Not used.
#' @return `plot()`: `x`, invisibly. `autoplot()`: a ggplot.
#' @references Budyko, M. I. (1974). Climate and Life. Academic Press.
#'
#'   Fu, B. P. (1981). On the calculation of the evaporation from land surface. Scientia
#'   Atmospherica Sinica, 5, 23-31.
#' @examples
#' rain <- synthetic_rain("2019-10-01", years = 4, dt = 1, seed = 4)
#' forcing <- data.frame(time = rain$time, rain = rain$rain, pet = rain$pet)
#' config <- modifyList(pdm_presets("standard"), list(area_km2 = 20))
#' flow <- run_pdm(pdm_from_config(config), forcing)$output$q_m3s
#' wb <- reach.forcing::water_balance(forcing, flow, area_km2 = 20)
#' plot(wb)
#' plot(wb, type = "years")
#' @export
plot.pdm_water_balance <- function(x, type = c("budyko", "years", "double_mass"), ...) {
  .draw_base(.balance_spec(x, match.arg(type)))
  invisible(x)
}

#' @rdname plot.pdm_water_balance
#' @exportS3Method ggplot2::autoplot
autoplot.pdm_water_balance <- function(object, type = c("budyko", "years", "double_mass"), ...) {
  .draw_gg(.balance_spec(object, match.arg(type)))
}

.balance_spec <- function(x, type) {
  switch(type, budyko = .spec_budyko(x), years = .spec_balance_years(x),
         double_mass = .spec_double_mass(x))
}

# Fu's curve: loss over rain for an aridity, with the usual catchment parameter.
.fu <- function(aridity, w = 2.6) 1 + aridity - (1 + aridity^w)^(1 / w)

.spec_budyko <- function(x) {
  y <- x$years[x$years$flags != "incomplete", ]
  flagged <- nzchar(y$flags)
  top <- max(2, y$aridity * 1.1, na.rm = TRUE)
  a <- seq(0, top, length.out = 100)
  series <- rbind(
    .layer(c(0, 1, top), c(0, 1, 1), "Limits: water and energy", .pdm_roles[["threshold"]],
           lty = 2, lwd = 1.3),
    .layer(a, .fu(a), "Fu's curve, a typical catchment", .pdm_roles[["reference"]], lwd = 1.2),
    if (any(!flagged)) .layer(y$aridity[!flagged], 1 - y$runoff_ratio[!flagged], "Water years",
                              .pdm_roles[["observed"]], geom = "point", lwd = 2.6),
    if (any(flagged)) .layer(y$aridity[flagged], 1 - y$runoff_ratio[flagged], "Flagged years",
                             .pdm_roles[["flag"]], geom = "point", lwd = 3),
    .layer(x$record$aridity, 1 - x$record$runoff_ratio, "Whole record",
           .pdm_roles[["simulated"]], geom = "open", lwd = 3.4)
  )
  list(series = series, log = "", zero = FALSE, xlim = c(0, top),
       ylim = c(min(0, 1 - y$runoff_ratio, na.rm = TRUE), 1.1),
       xlab = "Potential evaporation / rain (aridity)", ylab = "Loss / rain (1 - runoff ratio)",
       title = "Water balance against the Budyko limits",
       subtitle = "Above the dashed lines is impossible; far from the curve is unusual")
}

.spec_balance_years <- function(x) {
  y <- x$years
  k <- seq_len(nrow(y))
  judged <- y$flags != "incomplete"
  flagged <- judged & nzchar(y$flags)
  pal <- pdm_palette(2)
  series <- rbind(
    .layer(k, y$runoff_ratio, "Runoff ratio", pal[[1]], lwd = 1.6),
    .layer(k, y$loss_over_pet, "Loss / potential evaporation", pal[[2]], lwd = 1.6),
    .layer(k[judged], y$runoff_ratio[judged], ".ratio points", pal[[1]], geom = "point",
           lwd = 2.4),
    if (any(!judged)) .layer(k[!judged], y$runoff_ratio[!judged], "Incomplete year",
                             .pdm_roles[["reference"]], geom = "open", lwd = 2.6),
    if (any(flagged)) .layer(k[flagged], y$runoff_ratio[flagged], "Flagged year",
                             .pdm_roles[["flag"]], geom = "point", lwd = 3)
  )
  list(series = series, log = "", ylab = "Ratio",
       xlab = if (x$water_year_start == 1) "Year" else "Water year",
       hlines = data.frame(panel = 1L, y = 1, label = "limit", colour = .pdm_roles[["threshold"]]),
       title = "The water balance year by year", xlim = c(0.6, nrow(y) + 0.4),
       xticks = list(at = k, labels = y$period),
       subtitle = sprintf("Median runoff ratio %.2f", stats::median(y$runoff_ratio[judged])))
}

.spec_double_mass <- function(x) {
  d <- x$double_mass
  keep <- unique(round(seq(1, nrow(d), length.out = min(nrow(d), 2000))))
  d <- d[keep, ]
  ends <- d[c(1, nrow(d)), ]
  series <- rbind(
    .layer(ends$rain_mm, ends$flow_mm, "Straight line through the ends",
           .pdm_roles[["reference"]], lty = 2, lwd = 1.2),
    .layer(d$rain_mm, d$flow_mm, "Cumulative flow", .pdm_roles[["observed"]], lwd = 1.6)
  )
  list(series = series, log = "", xlab = "Cumulative rain (mm)", ylab = "Cumulative flow (mm)",
       title = "Double-mass curve",
       subtitle = "Straight when rain and flow agree throughout; a kink marks a change in one")
}
