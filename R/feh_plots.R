# ============================================================ #
# Tool:         feh_plots
# Description:  Standard plots for the FEH pooling workflow: the pooling group (distance and
#               L-moment ratios) and the pooled growth curve (growth curve, weights, flood
#               frequency curve), as plot() and autoplot() methods
# Flode Module: reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-12-06
# Modified:     2026-12-06 - First version
# Tier:         1
# Inputs:       PoolingGroup and PooledGrowthCurve objects; optionally a QMED estimate
# Outputs:      Plots in the reach.hydro house style
# Dependencies: graphics; ggplot2 (suggested)
# ============================================================ #

# Return periods are drawn on the logistic reduced variate ln(T - 1), on which the logistic
# growth curve is a straight line, labelled in years.
.feh_t_ticks <- function(t = c(1.5, 2, 5, 10, 20, 50, 100, 200, 500, 1000)) {
  list(at = log(t - 1), labels = as.character(t))
}

.feh_group_types <- c("distance", "lmoments")
.feh_curve_types <- c("growth", "weights", "flood")

#' Plot a pooling group
#'
#' Two views of a [pooling_group()].
#'
#' * `"distance"`: the similarity distance of each station, nearest first. The subject's own
#'   station, at distance zero, is drawn in a second colour when the subject is gauged.
#' * `"lmoments"`: the stations' L-skew against L-CV, the two ratios the pooled curve is built
#'   from. Give `curve` to add the weighted pooled point.
#'
#' @param x,object A [PoolingGroup].
#' @param y Not used.
#' @param type `"distance"` or `"lmoments"`.
#' @param curve Optional [pooled_growth_curve()] of this group, for the pooled point in the
#'   `"lmoments"` view.
#' @param ... Not used.
#' @return `plot()`: `x`, invisibly. `autoplot()`: a ggplot.
#' @examples
#' \dontrun{
#' group <- pooling_group(subject, stations)
#' plot(group)
#' plot(group, type = "lmoments", curve = pooled_growth_curve(group))
#' ggplot2::autoplot(group)
#' }
#' @seealso [pooling_group()], [pooled_growth_curve()]
#' @name plot.PoolingGroup
NULL

#' @rdname plot.PoolingGroup
#' @exportS3Method graphics::plot reach.hydro::PoolingGroup
`plot.reach.hydro::PoolingGroup` <- function(x, y, type = .feh_group_types, curve = NULL, ...) {
  .draw_base(.feh_group_spec(x, match.arg(type, .feh_group_types), curve))
  invisible(x)
}

#' @rdname plot.PoolingGroup
#' @exportS3Method ggplot2::autoplot reach.hydro::PoolingGroup
`autoplot.reach.hydro::PoolingGroup` <- function(object, type = .feh_group_types, curve = NULL,
                                                 ...) {
  .draw_gg(.feh_group_spec(object, match.arg(type, .feh_group_types), curve))
}

.feh_group_spec <- function(x, type, curve = NULL) {
  .check(S7::S7_inherits(x, PoolingGroup), "x must be a pooling_group()")
  m <- x@members
  first <- if (x@gauged) 1L else integer(0)
  rest <- setdiff(seq_len(nrow(m)), first)
  if (type == "distance") {
    rank <- seq_len(nrow(m))
    series <- rbind(
      .layer(rank[rest], m$sdm[rest], "Pooled stations", .pdm_roles[["simulated"]], "point",
             lwd = 4),
      if (length(first)) .layer(rank[first], m$sdm[first], "Subject's station",
                                .pdm_roles[["alternative"]], "point", lwd = 5)
    )
    return(list(series = series, xlab = "Station, nearest first",
                ylab = "Similarity distance", title = "Pooling group: distance from the subject",
                subtitle = paste0(nrow(m), " stations, ", sum(m$n), " station-years"),
                xlim = c(0.5, nrow(m) + 0.5), zero = TRUE))
  }
  series <- rbind(
    .layer(m$t3[rest], m$t2[rest], "Pooled stations", .pdm_roles[["simulated"]], "point",
           lwd = 4),
    if (length(first)) .layer(m$t3[first], m$t2[first], "Subject's station",
                              .pdm_roles[["alternative"]], "point", lwd = 5)
  )
  if (!is.null(curve)) {
    .check(S7::S7_inherits(curve, PooledGrowthCurve), "curve must be a pooled_growth_curve()")
    series <- rbind(series, .layer(curve@t3, if (length(curve@t2_pooled)) curve@t2_pooled else curve@t2,
                                   "Pooled (weighted)",
                                   .pdm_roles[["observed"]], "open", lwd = 5))
  }
  list(series = series, xlab = "L-skew", ylab = "L-CV",
       title = "Pooling group: L-moment ratios",
       subtitle = if (identical(x@generation, "2025")) {
         "2025: station L-CV de-urbanised, pooled value before the urban adjustment"
       }, zero = FALSE)
}

#' Plot a pooled growth curve
#'
#' Three views of a [pooled_growth_curve()].
#'
#' * `"growth"`: the growth factor against return period, from 1.1 to 1000 years, on the
#'   logistic reduced variate. The factor is 1 at 2 years.
#' * `"weights"`: the weight each station carries in the pooled L-CV and L-skew, nearest first.
#'   For a gauged subject the first station's L-CV weight is large by design (equations 8.13
#'   and 8.14 of the 2008 report).
#' * `"flood"`: the flood frequency curve, QMED times the growth factor, from 2 to 1000 years.
#'   Give `qmed`, a QMED estimate. Give `uaf`, the urban adjustment factor, to add the urban
#'   curve as [flood_quantile()] computes it. If `qmed` carries an interval, dashed lines show
#'   it scaled by the growth factor. That band is QMED's own uncertainty and nothing more: the
#'   sources held give no uncertainty for the growth curve, and the plot says so.
#'
#' @param x,object A [PooledGrowthCurve].
#' @param y Not used.
#' @param type `"growth"`, `"weights"` or `"flood"`.
#' @param qmed A QMED [FloodEstimate], for `"flood"`.
#' @param uaf An urban adjustment factor, for `"flood"`.
#' @param ... Not used.
#' @return `plot()`: `x`, invisibly. `autoplot()`: a ggplot.
#' @examples
#' \dontrun{
#' curve <- pooled_growth_curve(group)
#' plot(curve)
#' plot(curve, type = "flood", qmed = qmed_cds(subject))
#' ggplot2::autoplot(curve, type = "weights")
#' }
#' @seealso [pooled_growth_curve()], [flood_quantile()]
#' @name plot.PooledGrowthCurve
NULL

#' @rdname plot.PooledGrowthCurve
#' @exportS3Method graphics::plot reach.hydro::PooledGrowthCurve
`plot.reach.hydro::PooledGrowthCurve` <- function(x, y, type = .feh_curve_types, qmed = NULL,
                                                  uaf = NULL, ...) {
  .draw_base(.feh_curve_spec(x, match.arg(type, .feh_curve_types), qmed, uaf))
  invisible(x)
}

#' @rdname plot.PooledGrowthCurve
#' @exportS3Method ggplot2::autoplot reach.hydro::PooledGrowthCurve
`autoplot.reach.hydro::PooledGrowthCurve` <- function(object, type = .feh_curve_types,
                                                      qmed = NULL, uaf = NULL, ...) {
  .draw_gg(.feh_curve_spec(object, match.arg(type, .feh_curve_types), qmed, uaf))
}

.feh_curve_spec <- function(x, type, qmed = NULL, uaf = NULL) {
  .check(S7::S7_inherits(x, PooledGrowthCurve), "x must be a pooled_growth_curve()")
  if (type == "weights") return(.feh_weights_spec(x))
  if (type == "flood") return(.feh_flood_spec(x, qmed, uaf))
  y <- seq(log(0.1), log(999), length.out = 200L)
  tt <- exp(y) + 1
  z <- .curve_growth(x, tt)
  list(series = .layer(y, z, "Pooled growth curve", .pdm_roles[["simulated"]]),
       hlines = data.frame(panel = 1L, y = 1, label = "QMED (T = 2)",
                           colour = .pdm_roles[["reference"]], stringsAsFactors = FALSE),
       xlab = "Return period (years)", ylab = "Growth factor",
       title = paste0("Pooled growth curve (", toupper(x@distribution), ")"),
       subtitle = paste0("L-CV ", format(round(x@t2, 4)), ", L-skew ", format(round(x@t3, 4))),
       xticks = .feh_t_ticks(), zero = FALSE)
}

.feh_weights_spec <- function(x) {
  w <- x@weights
  rank <- seq_len(nrow(w))
  list(series = rbind(
         .layer(rank, w$w_cv, "L-CV weight", .pdm_roles[["simulated"]], "point", lwd = 4),
         .layer(rank, w$w_skew, "L-skew weight", .pdm_roles[["alternative"]], "point", lwd = 4)),
       xlab = "Station, nearest first", ylab = "Weight",
       title = "Weights in the pooled L-moments",
       subtitle = paste0(nrow(w), " stations; weights of each set sum to 1"),
       xlim = c(0.5, nrow(w) + 0.5), zero = TRUE)
}

.feh_flood_spec <- function(x, qmed, uaf) {
  .check(S7::S7_inherits(qmed, FloodEstimate) && length(qmed@value) == 1L &&
           identical(qmed@quantity, "QMED"),
         "type = \"flood\" needs qmed, one QMED estimate")
  y <- seq(0, log(999), length.out = 200L)
  tt <- pmin(pmax(exp(y) + 1, 2), 1000) # rounding must not leave the adjustment's range
  z <- .curve_growth(x, tt)
  curve <- function(q) if (is.null(uaf)) q * z else q * uaf * urban_adjust_growth(z, tt, uaf)
  series <- .layer(y, curve(qmed@value), if (is.null(uaf)) "Flood frequency curve"
                   else "Urban flood frequency curve", .pdm_roles[["simulated"]])
  if (!is.null(uaf)) {
    series <- rbind(.layer(y, qmed@value * z, "As rural", .pdm_roles[["reference"]], lty = 2),
                    series)
  }
  caption <- "No uncertainty is shown for the growth curve."
  if (length(qmed@lower)) {
    label <- paste0("QMED ", format(100 * qmed@level), "% interval")
    series <- rbind(
      .layer(y, curve(qmed@lower), label, .pdm_roles[["alternative"]], lty = 2, lwd = 1),
      .layer(y, curve(qmed@upper), ".upper", .pdm_roles[["alternative"]], lty = 2, lwd = 1),
      series)
    caption <- "Dashed lines are QMED's interval alone; the growth curve's uncertainty is not shown."
  }
  list(series = series, xlab = "Return period (years)", ylab = "Flow (m3/s)",
       title = "Flood frequency curve", subtitle = caption,
       xticks = .feh_t_ticks(c(2, 5, 10, 20, 50, 100, 200, 500, 1000)), zero = TRUE)
}
