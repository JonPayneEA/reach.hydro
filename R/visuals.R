# ============================================================ #
# Tool:         visuals
# Description:  Figure presets and the two renderers every standard plot shares
# Flode Module: reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-11-08
# Modified:     2026-11-08 - First version
# Tier:         1
# Inputs:       Plot descriptions built by each standard plot
# Outputs:      Base R graphics, ggplot objects, figure files
# Dependencies: graphics; grDevices; reach.viz; ggplot2
# ============================================================ #

# Figure presets: size in inches, resolution, and text size in points.
.pdm_presets <- data.frame(
  preset = c("screen", "report", "report_half", "slide", "journal_single", "journal_double"),
  width = c(8, 6.3, 3.1, 10, 3.35, 6.9),
  height = c(4.5, 3.6, 2.6, 5.625, 2.6, 3.6),
  dpi = c(110, 300, 300, 200, 600, 600),
  pointsize = c(11, 10, 8, 14, 8, 9)
)

#' Save a reach.hydro figure at a standard size
#'
#' Writes a figure to PNG, PDF or SVG, chosen by the file's extension, at one of the standard
#' sizes:
#'
#' | Preset | Size (inches) | Resolution | Text | Use |
#' |---|---|---|---|---|
#' | `screen` | 8 x 4.5 | 110 dpi | 11 pt | screens, articles, the app |
#' | `report` | 6.3 x 3.6 | 300 dpi | 10 pt | full width of an A4 report |
#' | `report_half` | 3.1 x 2.6 | 300 dpi | 8 pt | half width of an A4 report |
#' | `slide` | 10 x 5.6 | 200 dpi | 14 pt | 16:9 slides |
#' | `journal_single` | 3.35 x 2.6 | 600 dpi | 8 pt | one journal column |
#' | `journal_double` | 6.9 x 3.6 | 600 dpi | 9 pt | two journal columns |
#'
#' `plot` may be a ggplot (from `autoplot()`), any object with a `plot()` method, such as a
#' [pdm_series()], or a function of no arguments that draws in base graphics.
#'
#' @param plot What to draw.
#' @param file Output path ending in `.png`, `.pdf` or `.svg`.
#' @param preset One of the presets above.
#' @param width,height Size in inches, overriding the preset.
#' @param dpi Resolution for PNG, overriding the preset.
#' @param ... Passed to `plot()` when `plot` is an object, such as `type = "duration"`.
#' @return `file`, invisibly.
#' @examples
#' s <- pdm_series(simulated = sin(1:200 / 10) + 2, observed = sin(1:200 / 10 + 0.2) + 2)
#' f <- tempfile(fileext = ".png")
#' pdm_save(s, f, preset = "report")
#' file.exists(f)
#' @seealso [reach.viz::flood_colours()], [reach.viz::theme_flood()]
#' @export
pdm_save <- function(plot, file, preset = "screen", width = NULL, height = NULL, dpi = NULL,
                     ...) {
  .check(is.character(file) && length(file) == 1L, "file must be a path")
  ext <- tolower(tools::file_ext(file))
  .check(ext %in% c("png", "pdf", "svg"), "file must end in .png, .pdf or .svg")
  .check(is.character(preset) && length(preset) == 1L && preset %in% .pdm_presets$preset,
         paste("preset must be one of", paste(.pdm_presets$preset, collapse = ", ")))
  p <- .pdm_presets[.pdm_presets$preset == preset, ]
  width <- width %||% p$width
  height <- height %||% p$height
  dpi <- dpi %||% p$dpi
  if (inherits(plot, "ggplot")) {
    plot <- plot + ggplot2::theme(text = ggplot2::element_text(size = p$pointsize))
    ggplot2::ggsave(file, plot, width = width, height = height, dpi = dpi, units = "in")
    return(invisible(file))
  }
  switch(ext,
    png = grDevices::png(file, width = width, height = height, units = "in", res = dpi,
                         pointsize = p$pointsize),
    pdf = grDevices::pdf(file, width = width, height = height, pointsize = p$pointsize,
                         useDingbats = FALSE),
    svg = grDevices::svg(file, width = width, height = height, pointsize = p$pointsize)
  )
  on.exit(grDevices::dev.off(), add = TRUE)
  if (is.function(plot)) plot() else graphics::plot(plot, ...)
  invisible(file)
}

# ---- Shared drawing ----------------------------------------------------------------------

# Every standard plot builds a description and hands it to one of two renderers, so base R and
# ggplot2 always draw the same thing. A description is a list:
#   series  data frame: panel, x, y, label, colour, geom ("line", "point" or "step"), lty,
#           lwd; NA in y breaks a line
#   bands   data frame: panel, xmin, xmax, label, fill (shaded windows), or NULL
#   hlines  data frame: panel, y, label, colour (dashed lines, such as thresholds), or NULL
#   rain    data frame: panel, xmin, xmax, depth, top, scale, or NULL. With rain_axis TRUE it has
#           a panel of its own above the flow; otherwise, in charts of many small panels, bars
#           hang from y = top, each depth * scale tall
#   panels  data frame: panel, title (panel titles), or NULL for a single panel
#   xlab, ylab, title, subtitle, log ("" or "y" or "xy"), ncol (panels per row), ylim
#   legend  labels in legend order, or NULL for their order of appearance
#   xlim    x range, or NULL for the data's
#   zero    FALSE to let a linear y axis start where the data do, rather than at zero
#   xticks, yticks  list(at, labels) for labelled positions, such as stages or parameter names
# geom "open" draws hollow points, used for screened-out or secondary values.
# Series are drawn in the order of their rows, so later rows sit on top.
# A series label starting with "." is drawn but left out of the legend.

# A series layer for a description.
.layer <- function(x, y, label, colour, geom = "line", lty = 1, lwd = 1.5, panel = 1L) {
  n <- length(x)
  data.frame(panel = rep(panel, length.out = n), x = x, y = y, label = label, colour = colour,
             geom = geom, lty = lty, lwd = lwd, stringsAsFactors = FALSE)
}

# Bars of rain hanging from the top of a panel whose highest value is `peak`: the panel is
# raised by 45% and the rain takes the top 30%.
.rain_layer <- function(xmin, xmax, depth, peak, panel = 1L) {
  keep <- is.finite(depth) & depth > 0
  if (!any(keep)) return(NULL)
  top <- peak * 1.45
  data.frame(panel = panel, xmin = xmin[keep], xmax = xmax[keep], depth = depth[keep],
             top = top, scale = 0.3 * peak / max(depth[keep]))
}

# Draws a description in base graphics.
.draw_base <- function(spec) {
  keep <- c("mar", "mgp", "tcl", "las", "bty", "cex.axis", "cex.lab", "col.axis", "col.lab",
            "omi", "mfrow", "cex")
  old <- graphics::par(keep)
  on.exit(graphics::par(old), add = TRUE)
  panels <- sort(unique(spec$series$panel))
  single <- length(panels) == 1L
  ncol <- min(spec$ncol %||% 2L, length(panels))
  head <- .head_inches(spec)
  own <- single && .rain_panel(spec)
  if (!own) graphics::par(mfrow = c(ceiling(length(panels) / ncol), ncol))
  graphics::par(omi = c(0, 0, head, 0))
  left <- .left_margin(spec)
  if (own) {
    graphics::layout(matrix(1:2), heights = c(1, 2.8))
    s <- spec$series
    reach.viz::flood_rain(spec$rain$xmin, spec$rain$xmax, spec$rain$depth,
                          xlim = spec$xlim %||% range(s$x[is.finite(as.numeric(s$x))]),
                          mar = c(0.5, left, 0.4, 1))
    # Kept as an empty element: with it gone, spec$rain would find rain_axis.
    spec["rain"] <- list(NULL)
  }
  reach.viz::flood_par(mar = c(if (single) 3.6 else 2.4, left, if (single) 0.6 else 2.2, 1))
  for (p in panels) .draw_base_panel(spec, p, single = single)
  .draw_base_head(spec, head)
  invisible(spec)
}

.rain_panel <- function(spec) isTRUE(spec$rain_axis) && !is.null(spec$rain)

.draw_base_panel <- function(spec, p, single) {
  s <- spec$series[spec$series$panel == p, ]
  hlines <- .panel_rows(spec$hlines, p)
  rain <- .panel_rows(spec$rain, p)
  log <- spec$log %||% ""
  xlim <- spec$xlim %||% range(s$x[is.finite(as.numeric(s$x))])
  .base_frame(spec, p, single, xlim, .base_ylim(spec, s, hlines, rain))
  .draw_base_bands(.panel_rows(spec$bands, p), log)
  if (!is.null(rain)) {
    graphics::rect(rain$xmin, rain$top - rain$depth * rain$scale, rain$xmax, rain$top,
                   col = .colour("rain"), border = NA)
  }
  .draw_base_series(s)
  if (!is.null(hlines)) {
    graphics::abline(h = hlines$y, col = hlines$colour, lty = 2, lwd = 1.2)
    graphics::text(xlim[1], hlines$y, hlines$label, adj = c(0, -0.4), cex = 0.7,
                   col = hlines$colour)
  }
}

# The y range of a panel: its values and thresholds, up to the top of any rain, from zero on a
# linear axis, unless the description fixes it.
.base_ylim <- function(spec, s, hlines, rain) {
  if (!is.null(spec$ylim)) return(spec$ylim)
  log <- spec$log %||% ""
  ok <- is.finite(s$y) & (!grepl("y", log) | s$y > 0)
  ylim <- range(c(s$y[ok], hlines$y), na.rm = TRUE)
  if (!is.null(rain)) ylim[2] <- rain$top[1]
  if (log == "" && !isFALSE(spec$zero)) ylim[1] <- min(0, ylim[1])
  ylim
}

# An empty panel with its axes, the y title and the grid.
.base_frame <- function(spec, p, single, xlim, ylim) {
  title <- if (single) NULL else spec$panels$title[spec$panels$panel == p]
  reach.viz::flood_plot(xlim, ylim, type = "n", log = spec$log %||% "",
                        xlab = if (single) spec$xlab else "", ylab = "", main = title,
                        grid = if (is.null(spec$yticks)) "y" else "none",
                        xaxt = if (is.null(spec$xticks)) "s" else "n",
                        yaxt = if (is.null(spec$yticks)) "s" else "n")
  if (!is.null(spec$yticks)) graphics::abline(h = spec$yticks$at, col = .colour("grid"))
  .base_axis(1, spec$xticks)
  .base_axis(2, spec$yticks)
  if (single || (p - 1L) %% (spec$ncol %||% 2L) == 0L) .base_ylab(spec$ylab)
}

# An axis with given labelled positions.
.base_axis <- function(side, ticks) {
  if (is.null(ticks)) return(invisible())
  graphics::axis(side, at = ticks$at, labels = ticks$labels, cex.axis = 0.75,
                 las = if (side == 2) 1 else 0, lwd = if (side == 1) 1 else 0,
                 col = .colour("reference"), col.axis = .colour("soft"))
}

# Room on the left for the y labels: wider for log axes, wider still for named positions.
.left_margin <- function(spec) {
  if (!is.null(spec$yticks)) return(max(4.2, 0.45 * max(nchar(spec$yticks$labels)) + 1))
  if (grepl("y", spec$log %||% "")) 5.4 else 4.2
}

.draw_base_bands <- function(bands, log) {
  if (is.null(bands)) return(invisible())
  usr <- graphics::par("usr")[3:4]
  if (grepl("y", log)) usr <- 10^usr
  graphics::rect(bands$xmin, usr[1], bands$xmax, usr[2], col = bands$fill, border = NA)
}

# Labels that appear in a legend: not empty and not starting with ".".
.shown <- function(label) nzchar(label) & !startsWith(label, ".")

.panel_rows <- function(df, p) {
  if (is.null(df)) return(NULL)
  out <- df[df$panel == p, , drop = FALSE]
  if (nrow(out)) out else NULL
}

# The y-axis title, set just clear of the widest tick label.
.base_ylab <- function(ylab) {
  if (is.null(ylab) || !nzchar(ylab)) return(invisible())
  labels <- graphics::axTicks(2)
  if (graphics::par("ylog")) labels <- .plain_numbers(labels)
  width <- max(graphics::strwidth(as.character(labels), units = "inches", cex = 0.85))
  line <- min(width / graphics::par("csi") + 1, graphics::par("mar")[2] - 1)
  graphics::title(ylab = ylab, line = line)
}

# Numbers as a hydrologist writes them: 0.01, 1, 100, not 1e-02.
.plain_numbers <- function(x) {
  format(x, scientific = FALSE, drop0trailing = TRUE, trim = TRUE, big.mark = ",")
}

.draw_base_series <- function(s) {
  for (label in unique(s$label)) {
    one <- s[s$label == label, ]
    if (one$geom[1] %in% c("point", "open")) {
      graphics::points(one$x, one$y, pch = if (one$geom[1] == "open") 1 else 16,
                       cex = 0.45 * one$lwd[1], col = one$colour[1])
    } else {
      graphics::lines(one$x, one$y, col = one$colour[1], lty = one$lty[1], lwd = one$lwd[1],
                      type = if (one$geom[1] == "step") "s" else "l")
    }
  }
}

# The legend's entries: the series, then the shaded bands.
.base_key <- function(spec) {
  keys <- .legend_keys(spec)
  bands <- if (is.null(spec$bands)) NULL else unique(spec$bands[, c("label", "fill")])
  point <- keys$geom %in% c("point", "open")
  nb <- length(bands$label)
  list(labels = c(keys$label, bands$label), col = c(keys$colour, bands$fill),
       lty = c(ifelse(point, NA, keys$lty), rep(NA, nb)), lwd = c(keys$lwd, rep(NA, nb)),
       pch = c(ifelse(point, ifelse(keys$geom == "open", 1, 16), NA), rep(15, nb)),
       pt.cex = c(rep(1, nrow(keys)), rep(1.8, nb)))
}

# Room above the panels for the title, the subtitle and the legend, however many rows it takes.
.head_inches <- function(spec) {
  line <- graphics::par("csi") / graphics::par("cex")
  labels <- .base_key(spec)$labels
  wide <- sum(0.46 * nchar(labels) + 3.6) * 0.85 * line
  rows <- if (length(labels)) ceiling(wide / graphics::par("din")[1L]) else 0
  titles <- c(!is.null(spec$title), !is.null(spec$subtitle))
  line * (0.5 + 1.1 * rows + sum(c(1.3, 1.05)[titles]))
}

# The title and legend, across the top of the whole figure.
.draw_base_head <- function(spec, inches) {
  graphics::par(mfrow = c(1, 1), omi = c(0, 0, 0, 0))
  graphics::par(mai = c(0, 0, inches, 0), new = TRUE)
  graphics::plot.new()
  key <- .base_key(spec)
  if (length(key$labels)) {
    do.call(reach.viz::flood_key, c(key, list(main = spec$title, sub = spec$subtitle)))
  } else {
    reach.viz::flood_plot(0:1, 0:1, type = "n", main = spec$title, sub = spec$subtitle,
                          axes = FALSE, ann = FALSE, grid = "none")
  }
}

# One row per legend entry, in the description's legend order.
.legend_keys <- function(spec) {
  keys <- spec$series[!duplicated(spec$series$label), c("label", "colour", "geom", "lty", "lwd")]
  keys <- keys[.shown(keys$label), ]
  if (!is.null(spec$legend)) keys <- keys[order(match(keys$label, spec$legend)), ]
  keys
}

# Columns named inside ggplot2::aes().
utils::globalVariables(c("x", "y", "xmin", "xmax", "label", "segment", "panel", "depth",
                         "top", "scale"))

# Draws a description as a ggplot.
.draw_gg <- function(spec) {
  s <- spec$series
  s$segment <- stats::ave(is.na(s$y), s$panel, s$label, FUN = cumsum)
  s <- s[is.finite(s$y) & (!grepl("y", spec$log %||% "") | s$y > 0), ]
  keys <- s[!duplicated(s$label), ]
  g <- ggplot2::ggplot()
  own <- length(unique(s$panel)) == 1L && .rain_panel(spec)
  if (own) {
    # Rain is panel 0, above the flow, and its depths run down from zero.
    g <- g + ggplot2::geom_rect(
      data = transform(spec$rain, panel = 0L),
      ggplot2::aes(xmin = xmin, xmax = xmax, ymin = -depth, ymax = 0),
      fill = .colour("rain"), colour = NA
    )
    # Kept as an empty element: with it gone, spec$rain would find rain_axis.
    spec["rain"] <- list(NULL)
  }
  if (!is.null(spec$bands)) {
    g <- g + ggplot2::geom_rect(
      data = spec$bands,
      ggplot2::aes(xmin = xmin, xmax = xmax, fill = label),
      ymin = -Inf, ymax = Inf
    ) + ggplot2::scale_fill_manual(values = stats::setNames(spec$bands$fill, spec$bands$label))
  }
  if (!is.null(spec$rain)) {
    g <- g + ggplot2::geom_rect(
      data = spec$rain,
      ggplot2::aes(xmin = xmin, xmax = xmax, ymin = top - depth *
                     scale, ymax = top),
      fill = .colour("rain"), colour = NA
    )
  }
  g <- .gg_series(g, s)
  if (!is.null(spec$hlines)) {
    g <- g + ggplot2::geom_hline(data = spec$hlines, ggplot2::aes(yintercept = y),
                                 colour = spec$hlines$colour, linetype = 2)
    named <- spec$hlines[nzchar(spec$hlines$label), ]
    if (nrow(named)) {
      g <- g + ggplot2::geom_text(data = named, ggplot2::aes(y = y, label = label), x = -Inf,
                                  hjust = -0.05, vjust = -0.4, size = 2.6,
                                  colour = named$colour)
    }
  }
  shown <- .legend_keys(spec)$label
  # Both scales get the same limits and breaks, so their legends merge into one.
  g <- g + ggplot2::scale_colour_manual(values = stats::setNames(keys$colour, keys$label),
                                        breaks = shown, limits = keys$label)
  # The same breaks as the colour scale, so the two legends merge; none at all for a plot of
  # points only, which has no line types to map.
  if (any(keys$geom %in% c("line", "step"))) {
    g <- g + ggplot2::scale_linetype_manual(values = stats::setNames(keys$lty, keys$label),
                                            breaks = shown, limits = keys$label)
  }
  g <- if (own) .gg_rain_above(g, spec) else .gg_scales(g, spec)
  if (!is.null(spec$ylim) || !is.null(spec$xlim)) {
    g <- g + ggplot2::coord_cartesian(xlim = spec$xlim, ylim = spec$ylim)
  }
  g <- g + ggplot2::labs(x = spec$xlab, y = if (own) NULL else spec$ylab, title = spec$title,
                         subtitle = spec$subtitle) + reach.viz::theme_flood()
  if (own) g + .rain_above_theme() else g
}

# Rain in its own panel above the flow. The panels' strips, set on the left, stand in for the two
# axis titles.
.gg_rain_above <- function(g, spec) {
  titles <- c("0" = "Rain (mm)", "1" = spec$ylab)
  g + ggplot2::facet_wrap(ggplot2::vars(panel), ncol = 1L, scales = "free_y",
                          strip.position = "left", labeller = ggplot2::as_labeller(titles)) +
    ggplot2::expand_limits(y = 0) +
    ggplot2::scale_y_continuous(labels = function(v) .plain_numbers(abs(v)),
                                expand = ggplot2::expansion(mult = c(0, 0.04)))
}

.rain_above_theme <- function() {
  side <- ggplot2::element_text(angle = 90, face = "plain", colour = .colour("soft"), hjust = 0.5,
                                size = ggplot2::rel(1.05))
  ggplot2::theme(strip.placement = "outside", strip.text.y.left = side,
                 panel.heights = ggplot2::unit(c(1, 2.8), "null"))
}

# Each label is its own layer, added in row order, so the stacking matches base R.
.gg_series <- function(g, s) {
  for (label in unique(s$label)) {
    one <- s[s$label == label, ]
    if (one$geom[1] %in% c("point", "open")) {
      g <- g + ggplot2::geom_point(data = one, ggplot2::aes(x, y, colour = label),
                                   size = 0.5 * one$lwd[1],
                                   shape = if (one$geom[1] == "open") 1 else 16)
    } else {
      g <- g + ggplot2::geom_line(
        data = one,
        ggplot2::aes(x, y, colour = label, linetype = label,
                     group = interaction(segment, panel)),
        linewidth = 0.4 * one$lwd[1]
      )
    }
  }
  g
}

.gg_scales <- function(g, spec) {
  panels <- unique(spec$series$panel)
  log_x <- grepl("x", spec$log %||% "")
  log_y <- grepl("y", spec$log %||% "")
  if (log_x) g <- g + ggplot2::scale_x_log10(labels = .plain_numbers)
  if (!is.null(spec$xticks)) {
    g <- g + ggplot2::scale_x_continuous(breaks = spec$xticks$at, labels = spec$xticks$labels)
  }
  if (length(panels) > 1L) {
    titles <- stats::setNames(spec$panels$title, spec$panels$panel)
    g <- g + ggplot2::facet_wrap(ggplot2::vars(panel), scales = "free",
                                 ncol = spec$ncol %||% 2L,
                                 labeller = ggplot2::as_labeller(titles))
    if (log_y) g <- g + ggplot2::scale_y_log10(labels = .plain_numbers)
    return(g)
  }
  if (log_y) return(g + ggplot2::scale_y_log10(labels = .plain_numbers))
  .gg_linear_y(g, spec)
}

# A linear y axis: named positions if given; otherwise flows start at zero, as in base R, and
# scores and errors get a margin below.
.gg_linear_y <- function(g, spec) {
  if (!is.null(spec$yticks)) {
    return(g + ggplot2::scale_y_continuous(breaks = spec$yticks$at,
                                           labels = spec$yticks$labels))
  }
  y <- spec$series$y[is.finite(spec$series$y)]
  floor <- !isFALSE(spec$zero) && length(y) && min(y) >= 0
  if (floor) g <- g + ggplot2::expand_limits(y = 0)
  below <- if (floor) 0 else 0.04
  g + ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(below, 0.04)))
}
