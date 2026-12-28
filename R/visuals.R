# ============================================================ #
# Tool:         visuals
# Description:  Figure presets, and the rain that standard plots hang above a flow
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

# Every standard plot builds a description of itself, and reach.viz draws it in base R or ggplot2,
# so both always show the same thing: see reach.viz::flood_draw() for what a description holds.
# .layer(), .draw_base() and .draw_gg() in style.R hand over to reach.viz.

# Bars of rain hanging from the top of a panel whose highest value is `peak`: the panel is
# raised by 45% and the rain takes the top 30%.
.rain_layer <- function(xmin, xmax, depth, peak, panel = 1L) {
  keep <- is.finite(depth) & depth > 0
  if (!any(keep)) return(NULL)
  top <- peak * 1.45
  data.frame(panel = panel, xmin = xmin[keep], xmax = xmax[keep], depth = depth[keep],
             top = top, scale = 0.3 * peak / max(depth[keep]))
}
