# ============================================================ #
# Tool:         responses_plot
# Description:  Diagnostic plot of one DMCA episode and its flood responses: where DMCA ends,
#               where primary scoring stops, which peaks became responses and which did not,
#               and why a response was truncated or flagged
# Flode Module: reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-12-06
# Tier:         1
# Inputs:       A pdm_responses table from split_responses()
# Outputs:      A base-graphics plot or a ggplot; the plot data it draws
# Dependencies: graphics, grDevices, ggplot2
# ============================================================ #

#' Plot a DMCA episode and its flood responses
#'
#' Draws one DMCA episode so that every decision of [split_responses()] can be read off it. The
#' top panel shows the rain as bars hanging from the top, with each response's rainfall
#' attribution window. The lower panel shows the raw observed flow (and the simulated flow, if
#' there is one) and, over it:
#'
#' - the **DMCA episode** (grey band, with its start and end labelled): where DMCA ends;
#' - each **response's evaluation window** (coloured band, labelled with its id, class and
#'   flags): where primary scoring stops; excluded responses are drawn grey and say why;
#' - the **extended diagnostic window** (a line under the flow, from the response start to its
#'   end) and a hatched tint over a truncated recession;
#' - **principal peaks** (triangles), **internal subpeaks** (open diamonds, labelled with the
#'   reason in the legend text when few), and the **intervening minima** (open squares);
#' - the estimated **local baseline** (dotted line), the **90% recovery point** (cross), and
#'   the **5 Tr maximum evaluation boundary** (dotted vertical line).
#'
#' `plot()` on the table calls `plot_episode()`, and `ggplot2::autoplot()` draws the same episode
#' in ggplot2.
#'
#' The data behind the plot are separate from the drawing: `draw = FALSE` returns them without
#' plotting, so the same elements can be drawn another way or tested.
#'
#' @param x,object A `pdm_responses` table from [split_responses()].
#' @param episode The `episode_id` to draw. By default the first.
#' @param simulated Optional simulated flow to overlay; defaults to the one given to
#'   [split_responses()].
#' @param xlim Optional limits of the time axis, as step times or step numbers like the table.
#' @param draw Draw the plot. `FALSE` only returns the plot data.
#' @param main Title. By default names the episode.
#' @param ... For `plot()`: the other arguments of `plot_episode()`. Not used otherwise.
#' @return `autoplot()`: a ggplot. Otherwise the plot data, invisibly: a list with `flow`, `rain`, `episode`, `windows`, `peaks`,
#'   `subpeaks`, `minima`, `markers` and `labels`, all in steps and in time.
#' @examples
#' d <- example_response_series()
#' r <- split_responses(d$events, d$rain, d$flow, d$time, dt = d$dt, tr_h = d$tr_h, qmed = d$qmed)
#' plot_episode(r, 1)
#' pd <- plot_episode(r, 1, draw = FALSE)
#' pd$windows[, c("response_id", "kind", "start", "end")]
#' @seealso [split_responses()], [score_responses()]
#' @export
plot_episode <- function(x, episode = NULL, simulated = NULL, xlim = NULL, draw = TRUE,
                         main = NULL, ...) {
  pd <- .episode_to_plot(x, episode, simulated, xlim)
  if (isTRUE(draw)) .draw_episode(pd, main %||% .episode_title(pd))
  invisible(pd)
}

# The plot data of the episode asked for, or of the first.
.episode_to_plot <- function(x, episode, simulated, xlim) {
  .check(inherits(x, "pdm_responses"), "x must come from split_responses()")
  eps <- attr(x, "episodes")
  episode <- episode %||% eps$episode_id[1L]
  .check(length(episode) == 1L && episode %in% eps$episode_id,
         paste0("episode must be one of: ", paste(eps$episode_id, collapse = ", ")))
  .episode_plot_data(x, episode, simulated, xlim)
}

.episode_title <- function(pd) {
  sprintf("DMCA episode %s: %d flood response(s)", pd$episode$episode_id, nrow(pd$responses))
}

#' @rdname plot_episode
#' @exportS3Method ggplot2::autoplot
autoplot.pdm_responses <- function(object, episode = NULL, simulated = NULL, xlim = NULL,
                                   main = NULL, ...) {
  pd <- .episode_to_plot(object, episode, simulated, xlim)
  .gg_episode(pd, main %||% .episode_title(pd))
}

#' @rdname plot_episode
#' @export
plot.pdm_responses <- function(x, ...) plot_episode(x, ...)

# The drawable pieces for one episode, with no drawing done.
.episode_plot_data <- function(x, episode, simulated, xlim) {
  ser <- attr(x, "series")
  prov <- attr(x, "provenance")
  eps <- attr(x, "episodes")
  ep <- eps[eps$episode_id == episode, , drop = FALSE]
  rr <- x[x$episode_id == episode, , drop = FALSE]
  sp <- attr(x, "subpeaks")
  sp <- sp[sp$episode_id == episode, , drop = FALSE]
  tr_steps <- prov$tr_steps
  a <- ep$buffer_start_row
  b <- ep$buffer_end_row
  if (any(!is.na(rr$extended_end_row))) b <- max(b, rr$extended_end_row, na.rm = TRUE)
  if (!is.null(xlim)) {
    conv <- function(v) if (is.null(ser$time)) v else match(v, ser$time)
    lim <- conv(xlim)
    if (!anyNA(lim)) {
      a <- max(1L, min(lim))
      b <- min(length(ser$flow), max(lim))
    }
  }
  rows <- a:b
  xv <- function(i) if (is.null(ser$time)) i else ser$time[i]
  sim <- simulated %||% ser$simulated
  flow <- data.frame(row = rows, x = xv(rows), observed = ser$flow[rows],
                     simulated = if (!is.null(sim)) sim[rows] else NA_real_)
  rain <- data.frame(row = rows, x = xv(rows), depth = ser$rain[rows])
  win <- list()
  win[[1L]] <- data.frame(response_id = NA_character_, kind = "dmca_flow", start = ep$dmca_flow_start_row,
                          end = ep$dmca_flow_end_row, label = "DMCA", excluded = FALSE)
  win[[2L]] <- data.frame(response_id = NA_character_, kind = "dmca_rain", start = ep$dmca_rain_start_row,
                          end = ep$dmca_rain_end_row, label = "DMCA rain", excluded = FALSE)
  peaks <- data.frame(response_id = rr$response_id, row = rr$principal_peak_time_row, flow = rr$peak_flow)
  minima <- data.frame(response_id = rr$response_id, row = rr$preceding_minimum_time_row,
                       flow = rr$preceding_minimum_flow)
  markers <- list()
  labels <- data.frame(response_id = character(), row = integer(), text = character(),
                       flags = character(), stringsAsFactors = FALSE)
  for (i in seq_len(nrow(rr))) {
    id <- rr$response_id[i]
    flags <- setdiff(strsplit(rr$quality_flags[i], ";")[[1L]], "")
    short <- paste(c(id, sub("_response$", "", rr$response_class[i]), if (rr$excluded[i]) "EXCLUDED"),
                   collapse = " | ")
    shown <- flags[flags %in% c("recession_truncated", "compound_response", "unexplained_response",
                                "elevated_baseline", "peak_in_gap", "qmed_missing", "missing_flow",
                                "low_confidence_tr")]
    if (rr$excluded[i] && nzchar(rr$exclusion_reason[i])) shown <- c(shown, rr$exclusion_reason[i])
    labels <- rbind(labels, data.frame(response_id = id, row = rr$response_start_row[i], text = short,
                                       flags = paste(shown, collapse = ", "), stringsAsFactors = FALSE))
    if (!is.na(rr$response_start_row[i]) && !is.na(rr$evaluation_end_row[i])) {
      win[[length(win) + 1L]] <- data.frame(response_id = id, kind = "evaluation",
                                            start = rr$response_start_row[i], end = rr$evaluation_end_row[i],
                                            label = short, excluded = rr$excluded[i])
      win[[length(win) + 1L]] <- data.frame(response_id = id, kind = "extended",
                                            start = rr$response_start_row[i], end = rr$extended_end_row[i],
                                            label = "extended diagnostic window", excluded = rr$excluded[i])
      if (isTRUE(rr$recession_truncated[i])) {
        win[[length(win) + 1L]] <- data.frame(response_id = id, kind = "truncated_recession",
                                              start = rr$evaluation_end_row[i], end = rr$extended_end_row[i],
                                              label = "recession truncated at 5 Tr", excluded = FALSE)
      }
    }
    if (!is.na(rr$rain_start_row[i])) {
      win[[length(win) + 1L]] <- data.frame(response_id = id, kind = "rain_attribution",
                                            start = rr$rain_start_row[i], end = rr$rain_end_row[i],
                                            label = sprintf("rain %.1f mm", rr$rain_depth[i]), excluded = FALSE)
    }
    markers[[length(markers) + 1L]] <- data.frame(
      response_id = id, kind = c("baseline", "recovery_90", "maximum_end"),
      row = c(NA, rr$recovery_time_row[i], rr$maximum_end_row[i]),
      flow = c(rr$baseline_flow[i], if (is.na(rr$recovery_time_row[i])) NA else ser$flow[rr$recovery_time_row[i]], NA))
  }
  windows <- do.call(rbind, win)
  windows$x_start <- xv(windows$start)
  windows$x_end <- xv(windows$end)
  sub <- data.frame(response_id = sp$response_id, row = sp$subpeak_time_row, flow = sp$subpeak_flow,
                    trough_row = sp$trough_time_row, trough_flow = sp$trough_flow, reason = sp$reason,
                    classification = sp$classification)
  keep <- sub$row >= a & sub$row <= b
  sub <- sub[keep, , drop = FALSE]
  list(flow = flow, rain = rain, episode = ep, responses = rr, windows = windows, peaks = peaks,
       minima = minima, subpeaks = sub, markers = do.call(rbind, markers), labels = labels,
       tr_steps = tr_steps, tr_h = prov$tr_hours, dt = ser$dt, time = ser$time, range = c(a, b))
}

.draw_episode <- function(pd, main) {
  col <- .colours()
  tint <- function(c, a) grDevices::adjustcolor(c, a)
  pal <- rep_len(unname(reach.viz::flood_palette()), max(3L, nrow(pd$responses)))
  xv <- function(i) if (is.null(pd$time)) i else pd$time[i]
  xr <- range(pd$flow$x)
  q_all <- c(pd$flow$observed, pd$flow$simulated)
  ymax <- max(q_all, na.rm = TRUE) * 1.18
  ymin <- min(0, min(q_all, na.rm = TRUE))
  rain_h <- max(pd$rain$depth, na.rm = TRUE)
  old <- graphics::par(no.readonly = TRUE)
  on.exit(graphics::par(old), add = TRUE)
  graphics::layout(matrix(1:2, ncol = 1), heights = c(2, 3.2))
  # rain
  reach.viz::flood_par(mar = c(0.5, 4.4, 4.6, 1))
  reach.viz::flood_plot(xr, c(rain_h * 1.05, 0), type = "n", xaxt = "n", xlab = "",
                        ylab = "Rain (mm)", ylim = c(rain_h * 1.05, 0), yaxs = "i", xaxs = "i")
  w <- pd$windows
  for (i in which(w$kind == "dmca_rain")) {
    graphics::rect(w$x_start[i], rain_h * 1.05, w$x_end[i], rain_h * 0.98, col = tint(col[["grid"]], 0.9), border = NA)
  }
  for (i in which(w$kind == "rain_attribution")) {
    id <- match(w$response_id[i], pd$responses$response_id)
    graphics::rect(w$x_start[i], rain_h * 1.05, w$x_end[i], 0, col = tint(pal[id], 0.18), border = tint(pal[id], 0.6),
                   lty = 2)
    graphics::text(w$x_end[i], rain_h * 0.9, paste0(" ", w$label[i]), adj = c(0, 1), cex = 0.62, col = col[["text"]])
  }
  graphics::rect(pd$rain$x - 0.5 * pd$dt * 3600 * (!is.null(pd$time)) - 0.4 * (is.null(pd$time)), 0,
                 pd$rain$x + 0.5 * pd$dt * 3600 * (!is.null(pd$time)) + 0.4 * (is.null(pd$time)),
                 ifelse(is.na(pd$rain$depth), 0, pd$rain$depth), col = col[["rain"]], border = NA)
  miss <- which(is.na(pd$rain$depth))
  if (length(miss)) graphics::points(pd$rain$x[miss], rep(rain_h * 0.02, length(miss)), pch = 4, cex = 0.5, col = col[["flag"]])
  .episode_key(pd, col, pal, main)
  # flow
  reach.viz::flood_par(mar = c(if (is.null(pd$time)) 3.8 else 2.6, 4.4, 0.4, 1))
  reach.viz::flood_plot(xr, c(ymin, ymax), type = "n", xlab = if (is.null(pd$time)) "Step" else "",
                        ylab = "Flow (m3/s)", xaxs = "i", yaxs = "i")
  dm <- w[w$kind == "dmca_flow", ]
  graphics::rect(dm$x_start, ymin, dm$x_end, ymax, col = tint(col[["grid"]], 0.55), border = NA)
  graphics::abline(v = c(dm$x_start, dm$x_end), col = col[["reference"]], lwd = 1.4)
  graphics::text(dm$x_start, ymax, " DMCA start", adj = c(0, 1.2), cex = 0.7, col = col[["text"]])
  graphics::text(dm$x_end, ymax, "DMCA end ", adj = c(1, 1.2), cex = 0.7, col = col[["text"]])
  for (i in which(w$kind == "truncated_recession")) {
    graphics::rect(w$x_start[i], ymin, w$x_end[i], ymax * 0.97, col = tint(col[["flag"]], 0.07), border = NA)
    graphics::text(w$x_start[i], ymax * 0.07, " recession truncated here", adj = c(0, 0), cex = 0.62, col = col[["flag"]])
  }
  for (i in which(w$kind == "evaluation")) {
    id <- match(w$response_id[i], pd$responses$response_id)
    fill <- if (isTRUE(w$excluded[i])) col[["calibration"]] else pal[id]
    graphics::rect(w$x_start[i], ymin, w$x_end[i], ymax * 0.97, col = tint(fill, if (w$excluded[i]) 0.12 else 0.16),
                   border = tint(fill, 0.8), lwd = 1.2, lty = if (w$excluded[i]) 3 else 1)
    lab <- pd$labels[pd$labels$response_id == w$response_id[i], ]
    y0 <- ymax * (0.96 - 0.085 * ((id - 1L) %% 3L))
    graphics::text(w$x_start[i], y0, paste0(" ", w$label[i]), adj = c(0, 1), cex = 0.66, font = 2,
                   col = col[["text"]])
    if (nzchar(lab$flags[1L])) {
      graphics::text(w$x_start[i], y0 - 0.032 * ymax, paste0(" ", lab$flags[1L]), adj = c(0, 1), cex = 0.56,
                     col = col[["text"]])
    }
  }
  for (i in which(w$kind == "extended")) {
    id <- match(w$response_id[i], pd$responses$response_id)
    graphics::segments(w$x_start[i], ymin + 0.03 * (ymax - ymin) * id, w$x_end[i], ymin + 0.03 * (ymax - ymin) * id,
                       col = tint(pal[id], 0.7), lty = 2, lwd = 1.4)
  }
  graphics::lines(pd$flow$x, pd$flow$observed, col = col[["observed"]], lwd = 1.5)
  if (any(is.finite(pd$flow$simulated))) {
    graphics::lines(pd$flow$x, pd$flow$simulated, col = col[["simulated"]], lwd = 1.4)
  }
  gaps <- which(is.na(pd$flow$observed))
  if (length(gaps)) graphics::points(pd$flow$x[gaps], rep(ymin, length(gaps)), pch = "|", col = col[["flag"]], cex = 0.6)
  # baselines, recovery, maximum end
  mk <- pd$markers
  for (i in seq_len(nrow(pd$responses))) {
    r <- pd$responses[i, ]
    id <- match(r$response_id, pd$responses$response_id)
    if (is.finite(r$baseline_flow) && !is.na(r$response_start_row)) {
      graphics::segments(xv(r$response_start_row), r$baseline_flow, xv(r$evaluation_end_row), r$baseline_flow,
                         col = col[["text"]], lty = 3, lwd = 1.2)
    }
    if (!is.na(r$maximum_end_row) && r$maximum_end_row <= pd$range[2L]) {
      graphics::abline(v = xv(r$maximum_end_row), col = col[["flag"]], lty = 3)
      graphics::text(xv(r$maximum_end_row), ymax * 0.72, "5 Tr", srt = 90, adj = c(0.5, -0.4), cex = 0.62, col = col[["flag"]])
    }
    if (!is.na(r$recovery_time_row)) {
      graphics::points(xv(r$recovery_time_row), pd$flow$observed[match(r$recovery_time_row, pd$flow$row)],
                       pch = 4, cex = 1.3, lwd = 2, col = col[["threshold"]])
    }
  }
  if (nrow(pd$minima)) {
    ok <- !is.na(pd$minima$row)
    graphics::points(xv(pd$minima$row[ok]), pd$minima$flow[ok], pch = 0, cex = 1, col = col[["text"]])
  }
  if (nrow(pd$subpeaks)) {
    graphics::points(xv(pd$subpeaks$row), pd$subpeaks$flow, pch = 5, cex = 1.1, lwd = 1.4, col = col[["alternative"]])
    ok <- !is.na(pd$subpeaks$trough_row)
    graphics::points(xv(pd$subpeaks$trough_row[ok]), pd$subpeaks$trough_flow[ok], pch = 0, cex = 0.8, col = col[["alternative"]])
  }
  graphics::points(xv(pd$peaks$row), pd$peaks$flow, pch = 25, bg = col[["observed"]], col = col[["observed"]], cex = 1.2)
  invisible(pd)
}

# The legend, in three rows across the top.
.episode_key <- function(pd, col, pal, main) {
  sim <- any(is.finite(pd$flow$simulated))
  keep <- c(TRUE, sim, rep(TRUE, 9L))
  reach.viz::flood_key(
    c("Observed", "Simulated", "Principal peak", "Internal subpeak", "Minimum before rise",
      "Local baseline", "90% recovery", "5 Tr maximum", "DMCA episode", "Evaluation window",
      "Extended window")[keep],
    col = c(col[["observed"]], col[["simulated"]], col[["observed"]], col[["alternative"]],
            col[["text"]], col[["text"]], col[["threshold"]], col[["flag"]], col[["reference"]],
            pal[1L], pal[1L])[keep],
    pch = c(NA, NA, 25, 5, 0, NA, 4, NA, NA, 15, NA)[keep],
    lty = c(1, 1, NA, NA, NA, 3, NA, 3, 1, NA, 2)[keep], lwd = 1.5, cex = 0.7, main = main,
    pt.bg = col[["observed"]]
  )
}

# ---- The same episode in ggplot2 ---------------------------------------------------------------

utils::globalVariables(c("x", "y", "xmin", "xmax", "ymin", "ymax", "xend", "label", "kind"))

# Rain hangs from the top of a panel of its own, so its depths are negative there.
.gg_episode <- function(pd, main) {
  col <- .colours()
  time <- function(i) if (is.null(pd$time)) i else pd$time[i]
  panels <- c("Rain (mm)", "Flow (m3/s)")
  in_panel <- function(d, i) {
    if (nrow(d)) cbind(d, panel = factor(panels[i], panels)) else NULL
  }
  w <- pd$windows
  ids <- pd$responses$response_id
  each <- rep_len(unname(reach.viz::flood_palette()), max(3L, length(ids)))
  w$colour <- each[match(w$response_id, ids)]
  w$colour[w$excluded] <- col[["calibration"]]
  flow <- c(pd$flow$observed, pd$flow$simulated)
  top <- 1.18 * max(flow, na.rm = TRUE)
  floor <- min(0, flow, na.rm = TRUE)
  deepest <- max(pd$rain$depth, na.rm = TRUE)
  half <- if (is.null(pd$time)) 0.4 else 0.5 * pd$dt * 3600
  box <- function(kind, low, high, i) {
    k <- w[w$kind == kind & !is.na(w$start) & !is.na(w$end), ]
    in_panel(data.frame(xmin = k$x_start, xmax = k$x_end, ymin = rep(low, nrow(k)),
                        ymax = rep(high, nrow(k)), label = k$label, id = k$response_id,
                        colour = k$colour, excluded = k$excluded), i)
  }
  rect <- function(d, ...) {
    if (is.null(d)) return(NULL)
    ggplot2::geom_rect(data = d, ggplot2::aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
                       ...)
  }
  write_at <- function(d, size, ...) {
    if (is.null(d)) return(NULL)
    ggplot2::geom_text(data = d, ggplot2::aes(x, y, label = label), size = size,
                       colour = col[["text"]], lineheight = 0.9, ...)
  }
  caught <- box("rain_attribution", -1.05 * deepest, 0, 1L)
  episode <- box("dmca_flow", floor, top, 2L)
  scored <- box("evaluation", floor, 0.97 * top, 2L)
  cut_off <- box("truncated_recession", floor, 0.97 * top, 2L)
  words <- .episode_words(pd, scored, episode, top)
  rain <- pd$rain[!is.na(pd$rain$depth), ]
  g <- ggplot2::ggplot() +
    rect(box("dmca_rain", -1.05 * deepest, -0.98 * deepest, 1L), fill = .tint("grid", 0.9)) +
    rect(caught, fill = grDevices::adjustcolor(caught$colour, 0.18),
         colour = grDevices::adjustcolor(caught$colour, 0.6), linetype = 2, linewidth = 0.3) +
    rect(in_panel(data.frame(xmin = rain$x - half, xmax = rain$x + half, ymin = -rain$depth,
                             ymax = rep(0, nrow(rain))), 1L), fill = col[["rain"]]) +
    write_at(if (!is.null(caught)) {
      transform(caught, x = xmax, y = -0.9 * deepest, label = paste0(" ", label))
    }, 2.6, hjust = 0, vjust = 0) +
    rect(episode, fill = .tint("grid", 0.55)) +
    ggplot2::geom_vline(data = in_panel(words$ends, 2L), ggplot2::aes(xintercept = x),
                        colour = col[["reference"]], linewidth = 0.5) +
    rect(cut_off, fill = .tint("flag", 0.07)) +
    rect(scored, fill = grDevices::adjustcolor(scored$colour, 0.16),
         colour = grDevices::adjustcolor(scored$colour, 0.8), linewidth = 0.4,
         linetype = ifelse(scored$excluded, 3, 1)) +
    write_at(in_panel(words$ends, 2L), 2.6, hjust = c(-0.05, 1.05), vjust = 1.4) +
    write_at(in_panel(words$scored, 2L), 2.6, hjust = 0, vjust = 1) +
    write_at(if (!is.null(cut_off)) {
      transform(cut_off, x = xmin, y = 0.07 * top, label = " recession truncated here")
    }, 2.4, hjust = 0)
  g <- .gg_episode_lines(g, pd, w, in_panel, time, floor, top)
  .gg_episode_marks(g, pd, in_panel, time, floor, deepest) +
    ggplot2::facet_wrap(ggplot2::vars(panel), ncol = 1L, scales = "free_y",
                        strip.position = "left") +
    ggplot2::scale_y_continuous(labels = function(v) format(abs(v), trim = TRUE),
                                expand = c(0, 0)) +
    ggplot2::coord_cartesian(xlim = range(pd$flow$x), expand = FALSE) +
    ggplot2::labs(x = if (is.null(pd$time)) "Step", y = NULL, colour = NULL, linetype = NULL,
                  shape = NULL, title = main, subtitle = .episode_subtitle(pd)) +
    reach.viz::theme_flood() +
    ggplot2::theme(strip.placement = "outside", legend.box = "vertical",
                   legend.box.just = "left", legend.spacing.y = ggplot2::unit(0, "pt"),
                   strip.text.y.left = ggplot2::element_text(angle = 90, face = "plain",
                                                             hjust = 0.5, colour = col[["soft"]]),
                   panel.heights = ggplot2::unit(c(1, 2), "null"))
}

# What the shaded bands are, since each response's has a colour of its own.
.episode_subtitle <- function(pd) {
  paste0("Grey: the DMCA episode. Coloured: each response's evaluation window",
         if (any(pd$responses$excluded)) ", dotted if left out")
}

# The words on the flow panel: each scored window's label and flags, stepped down in threes so that
# neighbours do not collide, and the two ends of the episode.
.episode_words <- function(pd, scored, episode, top) {
  ends <- data.frame(x = c(episode$xmin, episode$xmax), y = top,
                     label = c("DMCA start", "DMCA end"))
  if (is.null(scored)) return(list(ends = ends, scored = ends[0L, ]))
  flags <- pd$labels$flags[match(scored$id, pd$labels$response_id)]
  step <- (match(scored$id, pd$responses$response_id) - 1L) %% 3L
  list(ends = ends,
       scored = data.frame(x = scored$xmin, y = top * (0.955 - 0.085 * step),
                           label = paste0(" ", scored$label,
                                          ifelse(nzchar(flags), paste0("\n ", flags), ""))))
}

# A scale's colours, line types and shapes, in legend order. A label is in one of the two lists.
.episode_line_types <- function() {
  c(Observed = 1, Simulated = 1, "Local baseline" = 3, "5 Tr maximum" = 3, "Extended window" = 2)
}

.episode_shapes <- function() {
  c("Principal peak" = 25, "Minimum before rise" = 0, "Internal subpeak" = 5,
    "Minimum before subpeak" = 0, "90% recovery" = 4)
}

.gg_episode_lines <- function(g, pd, w, in_panel, time, floor, top) {
  col <- .colours()
  colours <- c(Observed = col[["observed"]], Simulated = col[["simulated"]],
               "Local baseline" = col[["text"]], "5 Tr maximum" = col[["flag"]],
               "Extended window" = col[["reference"]])
  r <- pd$responses
  flat <- r[is.finite(r$baseline_flow) & !is.na(r$response_start_row), ]
  ext <- w[w$kind == "extended" & !is.na(w$end), ]
  late <- r[!is.na(r$maximum_end_row) & r$maximum_end_row <= pd$range[2L], ]
  lines <- rbind(
    data.frame(x = ext$x_start, xend = ext$x_end, label = rep("Extended window", nrow(ext)),
               y = floor + 0.03 * (top - floor) * match(ext$response_id, r$response_id)),
    data.frame(x = time(flat$response_start_row), xend = time(flat$evaluation_end_row),
               label = rep("Local baseline", nrow(flat)), y = flat$baseline_flow)
  )
  up <- in_panel(data.frame(x = time(late$maximum_end_row),
                            label = rep("5 Tr maximum", nrow(late))), 2L)
  series <- data.frame(x = rep(pd$flow$x, 2), y = c(pd$flow$observed, pd$flow$simulated),
                       label = rep(c("Observed", "Simulated"), each = nrow(pd$flow)))
  if (!any(is.finite(pd$flow$simulated))) series <- series[series$label == "Observed", ]
  lines <- in_panel(lines, 2L)
  if (!is.null(lines)) {
    g <- g + ggplot2::geom_segment(data = lines, ggplot2::aes(x, y, xend = xend, yend = y,
                                                              colour = label, linetype = label))
  }
  if (!is.null(up)) {
    g <- g + ggplot2::geom_vline(data = up, ggplot2::aes(xintercept = x, colour = label,
                                                         linetype = label))
  }
  used <- intersect(names(colours), c(series$label, lines$label, up$label))
  g + ggplot2::geom_line(data = in_panel(series, 2L),
                         ggplot2::aes(x, y, colour = label, linetype = label), linewidth = 0.6,
                         na.rm = TRUE) +
    ggplot2::scale_colour_manual(values = colours, breaks = used) +
    ggplot2::scale_linetype_manual(values = .episode_line_types(), breaks = used)
}

# Peaks, troughs and recovery points, and a mark wherever rain or flow is missing.
.gg_episode_marks <- function(g, pd, in_panel, time, floor, deepest) {
  col <- .colours()
  r <- pd$responses
  back <- r$recovery_time_row[!is.na(r$recovery_time_row)]
  points <- rbind(
    data.frame(x = time(pd$minima$row), y = pd$minima$flow,
               label = rep("Minimum before rise", nrow(pd$minima))),
    data.frame(x = time(back), y = pd$flow$observed[match(back, pd$flow$row)],
               label = rep("90% recovery", length(back))),
    data.frame(x = time(pd$subpeaks$trough_row), y = pd$subpeaks$trough_flow,
               label = rep("Minimum before subpeak", nrow(pd$subpeaks))),
    data.frame(x = time(pd$subpeaks$row), y = pd$subpeaks$flow,
               label = rep("Internal subpeak", nrow(pd$subpeaks))),
    data.frame(x = time(pd$peaks$row), y = pd$peaks$flow,
               label = rep("Principal peak", nrow(pd$peaks)))
  )
  points <- in_panel(points[is.finite(points$y), ], 2L)
  colours <- c("Principal peak" = col[["observed"]], "Internal subpeak" = col[["alternative"]],
               "Minimum before subpeak" = col[["alternative"]],
               "Minimum before rise" = col[["text"]], "90% recovery" = col[["threshold"]])
  if (!is.null(points)) {
    used <- intersect(names(.episode_shapes()), points$label)
    g <- g + ggplot2::geom_point(data = points, ggplot2::aes(x, y, shape = label), size = 2.2,
                                 stroke = 0.8, colour = colours[points$label],
                                 fill = col[["observed"]]) +
      ggplot2::scale_shape_manual(values = .episode_shapes(), breaks = used) +
      ggplot2::guides(colour = ggplot2::guide_legend(order = 1),
                      linetype = ggplot2::guide_legend(order = 1),
                      shape = ggplot2::guide_legend(
                        order = 2, override.aes = list(colour = unname(colours[used]))))
  }
  dry <- pd$rain$x[is.na(pd$rain$depth)]
  gap <- pd$flow$x[is.na(pd$flow$observed)]
  missing <- rbind(in_panel(data.frame(x = dry, y = rep(-0.02 * deepest, length(dry))), 1L),
                   in_panel(data.frame(x = gap, y = rep(floor, length(gap))), 2L))
  if (is.null(missing)) return(g)
  g + ggplot2::geom_point(data = missing, ggplot2::aes(x, y), shape = 4, size = 1,
                          colour = col[["flag"]])
}
