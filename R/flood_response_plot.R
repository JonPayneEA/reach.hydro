# ============================================================ #
# Tool:         flood_response_plot
# Description:  Three views of a flood-response score: the events on the hydrograph, the classes
#               and their weights, and where the objective comes from, event by event
# Flode Module: reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-12-15
# Modified:     2026-12-15 - First version
#               2026-12-28 - autoplot() beside plot(), from the same figures
# Tier:         1
# Inputs:       A pdm_flood_diagnostics from flood_diagnostics(), or a logged flood-response record
# Outputs:      Base R graphics, or a ggplot
# Dependencies: graphics; grDevices; ggplot2
# ============================================================ #

# Class colours run light to dark, so the largest floods read darkest. Components keep one colour
# each.
.flood_classes <- c("small", "moderate", "significant", "large")

.flood_class_cols <- function() {
  stats::setNames(.size_colours(length(.flood_classes)), .flood_classes)
}

.flood_component_cols <- function() {
  group <- reach.viz::flood_palette()[c("blue", "sky", "orange", "purple", "green")]
  stats::setNames(c(group, .colour("reference")),
                  c("response", "peak", "timing", "shape", "volume", "false"))
}

# Each event's share of the composite: its weight times the weighted, scaled loss of every
# component. The shares add up to the composite score. Events not scored count as zero.
.flood_contribution <- function(table, component_weights, scales) {
  w <- unlist(component_weights)
  s <- unlist(scales)
  total <- rep(0, nrow(table))
  for (k in names(w)) {
    col <- paste0("loss_", k)
    if (col %in% names(table) && w[[k]] > 0) {
      loss <- table[[col]] / s[[k]]
      total <- total + w[[k]] * ifelse(is.na(loss), 0, loss)
    }
  }
  w_event <- ifelse(is.na(table$event_weight), 0, table$event_weight)
  w_event * total
}

#' Plot a flood-response score
#'
#' Three views of what [flood_diagnostics()] found, in the Flode chart style. `plot()` draws them
#' in base R and `autoplot()` in ggplot2, from the same figures.
#'
#' * `"events"`: observed and simulated flow around chosen events, with the baseline, both peaks
#'   and the peak and shape windows the objective read. Without `events`, it picks the largest
#'   flood, the one that adds most to the loss, one with no simulated peak if there is one, and
#'   the median flood.
#' * `"classes"`: the observed peaks sorted and coloured by class, beside each class's share of
#'   the events and of the weight.
#' * `"contributions"`: the events that add most to the composite, stacked by component. A dashed
#'   line marks the share each event would have if all counted equally. Components with no
#'   weight are not drawn.
#'
#' @param x,object A `pdm_flood_diagnostics` from [flood_diagnostics()].
#' @param which One of `"events"`, `"classes"` or `"contributions"`.
#' @param events For `"events"`, the `event_id`s to draw, up to six. `NULL` picks them as above.
#' @param top For `"contributions"`, how many events to show. Default 30.
#' @param ... Not used.
#' @return `plot()`: `x`, invisibly. `autoplot()`: a ggplot.
#' @seealso [flood_diagnostics()], [reach.viz::flood_colours()]
#' @export
plot.pdm_flood_diagnostics <- function(x, which = c("events", "classes", "contributions"),
                                       events = NULL, top = 30L, ...) {
  which <- match.arg(which)
  switch(which,
         events = .draw_flood_events(x, events),
         classes = .draw_flood_classes(x$events, x$catalogue$class_weights),
         contributions = .draw_flood_contributions(x, top))
  invisible(x)
}

#' @rdname plot.pdm_flood_diagnostics
#' @exportS3Method ggplot2::autoplot
autoplot.pdm_flood_diagnostics <- function(object, which = c("events", "classes", "contributions"),
                                           events = NULL, top = 30L, ...) {
  switch(match.arg(which),
         events = .gg_flood_events(object, events),
         classes = .gg_flood_classes(object$events, object$catalogue$class_weights),
         contributions = .gg_flood_contributions(object, top))
}

# The events to show when the caller names none.
.flood_pick_events <- function(ev) {
  ok <- ev[ev$quality_status == "ok", , drop = FALSE]
  heavy <- ok$event_id[which.max(ok$contribution)]
  largest <- ok$event_id[which.max(ok$observed_peak)]
  unmatched <- ok$event_id[!ok$matched][1L]
  median <- ok$event_id[which.min(abs(ok$observed_peak - stats::median(ok$observed_peak)))]
  tags <- c(largest = largest, heaviest = heavy, unmatched = unmatched, median = median)
  tags <- tags[!is.na(tags)]
  keep <- !duplicated(tags)
  words <- c(largest = "largest flood", heaviest = "most of the loss",
             unmatched = "no simulated peak", median = "median flood")
  list(ids = unname(tags[keep]), labels = words[names(tags)[keep]])
}

# One entry for each event to draw: its row, the steps shown, its title and the note under it.
.flood_event_panels <- function(x, events) {
  ev <- x$events
  ok <- ev[ev$quality_status == "ok", , drop = FALSE]
  .check(nrow(ok) > 0L, "no event was scored, so there is nothing to draw")
  .check(!is.null(x$observed) && !is.null(x$simulated),
         "the diagnostics carry no series; rerun flood_diagnostics()")
  pick <- if (is.null(events)) {
    .flood_pick_events(ev)
  } else {
    .check(all(events %in% ok$event_id), "events must be ids of scored events")
    .check(length(events) >= 1L && length(events) <= 6L, "events takes one to six ids")
    list(ids = events, labels = rep("", length(events)))
  }
  lapply(seq_along(pick$ids), function(i) {
    e <- ok[ok$event_id == pick$ids[i], ]
    from <- max(1L, min(e$baseline_start_index, e$event_start_index, na.rm = TRUE) - 6L)
    to <- min(length(x$observed),
              max(e$volume_window_end_index, e$peak_window_end_index, na.rm = TRUE) + 30L)
    label <- if (nzchar(pick$labels[i])) paste0(" (", pick$labels[i], ")") else ""
    note <- if (isTRUE(e$matched)) {
      sprintf("rise ratio %.2f, timing %+d h", e$response_ratio, as.integer(e$timing_error_h))
    } else {
      "no simulated peak in the window: scored as unmatched"
    }
    list(event = e, steps = from:to, note = note,
         title = sprintf("Event %d%s: %s, weight %.1f%%", e$event_id, label, e$event_class,
                         100 * e$event_weight))
  })
}

.draw_flood_events <- function(x, events) {
  shown <- .flood_event_panels(x, events)
  col <- .colours()
  n <- length(shown)
  op <- reach.viz::flood_par(mfrow = c(ceiling(n / 2), min(n, 2L)), oma = c(0, 0, 2.4, 0),
                             mar = c(3.4, 4, 2.8, 0.8))
  on.exit(graphics::par(op), add = TRUE)
  for (one in shown) {
    e <- one$event
    idx <- one$steps
    yl <- range(x$observed[idx], x$simulated[idx], na.rm = TRUE)
    reach.viz::flood_plot(idx, x$observed[idx], type = "n", ylim = yl, xlab = "Time step",
                          ylab = "Flow (m3/s)", xaxs = "i")
    u <- graphics::par("usr")
    graphics::rect(e$peak_window_start_index, u[3], e$peak_window_end_index, u[4],
                   col = .tint("pale", 0.45), border = NA)
    graphics::rect(e$shape_window_start_index, u[3], e$shape_window_end_index, u[4],
                   col = col[["band_outer"]], border = NA)
    graphics::segments(e$baseline_start_index, e$observed_baseline, e$baseline_end_index,
                       e$observed_baseline, col = col[["reference"]], lwd = 4)
    graphics::abline(h = e$observed_baseline, col = col[["reference"]], lty = 3)
    graphics::lines(idx, x$observed[idx], col = col[["observed"]], lwd = 1.6)
    graphics::lines(idx, x$simulated[idx], col = col[["simulated"]], lwd = 1.6)
    graphics::points(e$observed_peak_index, e$observed_peak, pch = 19, col = col[["observed"]])
    if (isTRUE(e$matched)) {
      graphics::points(e$simulated_peak_index, e$simulated_peak, pch = 19, col = col[["flag"]])
    }
    left <- graphics::grconvertX(0.012, "nfc", "user")
    size <- graphics::par("cex")
    graphics::mtext(one$title, side = 3, line = 1.5, at = left, adj = 0, font = 2,
                    cex = 0.95 * size, col = col[["text"]])
    graphics::mtext(one$note, side = 3, line = 0.4, at = left, adj = 0, cex = 0.8 * size,
                    col = col[["soft"]])
  }
  graphics::par(mfrow = c(1, 1), oma = c(0, 0, 0, 0), mar = c(0, 0, 2.2, 0), new = TRUE)
  graphics::plot.new()
  reach.viz::flood_key(c("Observed", "Simulated", "Observed peak", "Simulated peak", "Baseline",
                         "Shape window", "Peak window"),
                       col = c(col[["observed"]], col[["simulated"]], col[["observed"]],
                               col[["flag"]], col[["reference"]], col[["band_outer"]],
                               .tint("pale", 0.45)),
                       lty = c(1, 1, NA, NA, 1, NA, NA), lwd = c(1.6, 1.6, NA, NA, 3, NA, NA),
                       pch = c(NA, NA, 19, 19, NA, 15, 15), pt.cex = c(1, 1, 1, 1, 1, 1.8, 1.8),
                       cex = 0.75)
  invisible(NULL)
}

# The scored events by size, each class's share of the events and of the weight, and a warning if
# one event carries too much. Needs only the event table and the class weights, so the report can
# draw it from a log.
.flood_class_shares <- function(table, class_weights) {
  ev <- table[table$quality_status == "ok" & is.finite(table$observed_peak), , drop = FALSE]
  .check(nrow(ev) > 0L, "no event was scored, so there is nothing to draw")
  ev <- ev[order(ev$observed_peak), , drop = FALSE]
  cls <- factor(ev$event_class, .flood_classes)
  weight <- as.numeric(tapply(ev$event_weight, cls, sum))
  weight[is.na(weight)] <- 0
  note <- if (isTRUE(class_weights$influence_warn)) {
    sprintf("One event carries %.0f%% of the weight", 100 * class_weights$max_weight)
  }
  list(peaks = ev$observed_peak, class = as.character(cls),
       events = as.numeric(table(cls)) / nrow(ev), weight = weight, note = note)
}

.draw_flood_classes <- function(table, class_weights) {
  s <- .flood_class_shares(table, class_weights)
  classes <- .flood_classes
  op <- reach.viz::flood_par(mfrow = c(1, 2))
  on.exit(graphics::par(op), add = TRUE)
  reach.viz::flood_plot(seq_along(s$peaks), s$peaks, pch = 19, cex = 0.8,
                        col = .flood_class_cols()[s$class],
                        xlab = "Events, smallest to largest", ylab = "Observed peak (m3/s)")
  reach.viz::flood_key(classes, col = .flood_class_cols(), pch = 19,
                       main = "Events fall into classes")
  shades <- .colour(c("pale", "simulated"))
  reach.viz::flood_bars(rbind(s$events, s$weight), beside = TRUE, names.arg = classes,
                        col = shades, ylim = c(0, 1), ylab = "Share", cex.names = 0.85)
  reach.viz::flood_key(c("Share of events", "Share of weight"), col = shades, pch = 15,
                       pt.cex = 1.8, main = "Share of events and share of weight")
  if (!is.null(s$note)) {
    graphics::mtext(s$note, side = 1, line = 2.9, cex = 0.7, col = .colour("flag"))
  }
  invisible(NULL)
}

# What the `top` events add to the objective, in per cent: a row for each event, largest first, and
# a column for each component with a weight. `equal` is an event's share if all counted equally.
.flood_contribution_shares <- function(x, top) {
  .check(is.numeric(top) && length(top) == 1L && top >= 1, "top must be a positive number")
  ev <- x$events[x$events$quality_status == "ok", , drop = FALSE]
  .check(nrow(ev) > 0L, "no event was scored, so there is nothing to draw")
  rec <- x$catalogue
  w <- unlist(rec$component_weights)
  s <- unlist(rec$scales)
  parts <- names(w)[w > 0]
  m <- vapply(parts, function(k) {
    loss <- ev[[paste0("loss_", k)]] / s[[k]]
    ev$event_weight * w[[k]] * ifelse(is.na(loss), 0, loss)
  }, numeric(nrow(ev)))
  m <- matrix(m, nrow = nrow(ev), dimnames = list(NULL, parts))
  total <- sum(m)
  .check(total > 0, "the score is zero, so no event adds to it")
  o <- order(-rowSums(m))
  o <- o[seq_len(min(as.integer(top), length(o)))]
  list(share = m[o, , drop = FALSE] / total * 100, id = ev$event_id[o], equal = 100 / nrow(ev),
       labels = paste0(toupper(substring(parts, 1, 1)), substring(parts, 2)),
       colours = unname(.flood_component_cols()[parts]))
}

.draw_flood_contributions <- function(x, top) {
  s <- .flood_contribution_shares(x, top)
  op <- reach.viz::flood_par()
  on.exit(graphics::par(op), add = TRUE)
  reach.viz::flood_bars(t(s$share), col = s$colours, names.arg = s$id, las = 2, cex.names = 0.6,
                        xlab = "Event id, largest contribution first",
                        ylab = "Share of the objective (%)")
  graphics::abline(h = s$equal, lty = 2, col = .colour("text"))
  reach.viz::flood_key(
    c(s$labels, "Share if every event counted equally"),
    col = c(s$colours, .colour("text")), pch = c(rep(15, length(s$labels)), NA), pt.cex = 1.8,
    lty = c(rep(NA, length(s$labels)), 2),
    main = "Which events carry the objective, and through which component"
  )
  invisible(NULL)
}

# ---- The same three views in ggplot2 -----------------------------------------------------------

utils::globalVariables(c("x", "y", "xmin", "xmax", "xend", "label", "panel", "class", "share",
                         "measure", "event", "component"))

# Series, points and bands each carry their legend label, so a chart needs one colour scale.
.gg_flood_events <- function(x, events) {
  shown <- .flood_event_panels(x, events)
  col <- .colours()
  titles <- vapply(shown, function(one) paste(one$title, one$note, sep = "\n"), "")
  # One data frame for each kind of mark, a row or more for each event.
  each <- function(f) {
    out <- do.call(rbind, lapply(seq_along(shown), function(i) {
      d <- f(shown[[i]]$event, shown[[i]]$steps)
      if (!is.null(d)) cbind(d, panel = i)
    }))
    out$panel <- factor(titles[out$panel], titles)
    out
  }
  bands <- each(function(e, i) {
    data.frame(xmin = c(e$peak_window_start_index, e$shape_window_start_index),
               xmax = c(e$peak_window_end_index, e$shape_window_end_index),
               label = c("Peak window", "Shape window"))
  })
  base <- each(function(e, i) {
    data.frame(x = e$baseline_start_index, xend = e$baseline_end_index, y = e$observed_baseline,
               label = "Baseline")
  })
  flow <- each(function(e, i) {
    data.frame(x = rep(i, 2), y = c(x$observed[i], x$simulated[i]),
               label = rep(c("Observed", "Simulated"), each = length(i)))
  })
  peaks <- each(function(e, i) {
    d <- data.frame(x = c(e$observed_peak_index, e$simulated_peak_index),
                    y = c(e$observed_peak, e$simulated_peak),
                    label = c("Observed peak", "Simulated peak"))
    d[c(TRUE, isTRUE(e$matched)), ]
  })
  colours <- c(Observed = col[["observed"]], Simulated = col[["simulated"]],
               "Observed peak" = col[["observed"]], "Simulated peak" = col[["flag"]],
               Baseline = col[["reference"]])
  fills <- c("Shape window" = col[["band_outer"]], "Peak window" = .tint("pale", 0.45))
  ggplot2::ggplot() +
    ggplot2::geom_rect(data = bands, ggplot2::aes(xmin = xmin, xmax = xmax, fill = label),
                       ymin = -Inf, ymax = Inf) +
    ggplot2::geom_hline(data = base, ggplot2::aes(yintercept = y), colour = col[["reference"]],
                        linetype = 3) +
    ggplot2::geom_segment(data = base, ggplot2::aes(x, y, xend = xend, yend = y, colour = label),
                          linewidth = 1.4) +
    ggplot2::geom_line(data = flow, ggplot2::aes(x, y, colour = label), linewidth = 0.6,
                       na.rm = TRUE) +
    ggplot2::geom_point(data = peaks, ggplot2::aes(x, y, colour = label), size = 2) +
    ggplot2::facet_wrap(ggplot2::vars(panel), scales = "free", ncol = min(length(shown), 2L)) +
    ggplot2::scale_colour_manual(values = colours, breaks = names(colours)) +
    ggplot2::scale_fill_manual(values = fills, breaks = names(fills)) +
    ggplot2::scale_x_continuous(expand = c(0, 0)) +
    ggplot2::labs(x = "Time step", y = "Flow (m3/s)", colour = NULL, fill = NULL) +
    reach.viz::theme_flood()
}

# Two panels with an x axis of their own each, so the classes are named under their bars and the
# events, which are only in order, go without numbers.
.gg_flood_classes <- function(table, class_weights) {
  s <- .flood_class_shares(table, class_weights)
  panels <- c("Observed peak (m3/s), smallest event to largest",
              "Share of events and share of weight")
  in_panel <- function(d, i) cbind(d, panel = factor(panels[i], panels))
  peaks <- in_panel(data.frame(x = seq_along(s$peaks), y = s$peaks,
                               class = factor(s$class, .flood_classes)), 1L)
  at <- seq_along(.flood_classes)
  measures <- c("Share of events", "Share of weight")
  bars <- in_panel(data.frame(x = rep(at, 2), share = c(s$events, s$weight),
                              measure = rep(measures, each = length(at))), 2L)
  names <- in_panel(data.frame(x = at, label = .flood_classes), 2L)
  shades <- stats::setNames(.colour(c("pale", "simulated")), measures)
  ggplot2::ggplot() +
    ggplot2::geom_point(data = peaks, ggplot2::aes(x, y, colour = class), size = 1.8) +
    ggplot2::geom_col(data = bars, ggplot2::aes(x, share, fill = measure), position = "dodge",
                      width = 0.75) +
    ggplot2::geom_text(data = names, ggplot2::aes(x, label = label), y = 0, vjust = 1.6,
                       size = 2.9, colour = .colour("soft")) +
    ggplot2::geom_blank(data = in_panel(data.frame(x = 1, y = c(0, 1)), 2L),
                        ggplot2::aes(x, y)) +
    ggplot2::facet_wrap(ggplot2::vars(panel), scales = "free") +
    ggplot2::scale_colour_manual(values = .flood_class_cols(), drop = FALSE) +
    ggplot2::scale_fill_manual(values = shades) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0.08, 0.04))) +
    ggplot2::labs(x = NULL, y = NULL, colour = NULL, fill = NULL, caption = s$note) +
    reach.viz::theme_flood() +
    ggplot2::theme(axis.text.x = ggplot2::element_blank(),
                   axis.ticks.x = ggplot2::element_blank())
}

.gg_flood_contributions <- function(x, top) {
  s <- .flood_contribution_shares(x, top)
  bars <- data.frame(event = factor(rep(s$id, ncol(s$share)), s$id), share = c(s$share),
                     component = factor(rep(s$labels, each = nrow(s$share)), s$labels))
  equal <- "Share if every event counted equally"
  ggplot2::ggplot() +
    # The first component sits at the foot of its bar, as in base R.
    ggplot2::geom_col(data = bars, ggplot2::aes(event, share, fill = component), width = 0.8,
                      position = ggplot2::position_stack(reverse = TRUE)) +
    ggplot2::geom_hline(data = data.frame(y = s$equal, label = equal),
                        ggplot2::aes(yintercept = y, linetype = label),
                        colour = .colour("text")) +
    ggplot2::scale_fill_manual(values = stats::setNames(s$colours, s$labels)) +
    ggplot2::scale_linetype_manual(values = stats::setNames(2, equal)) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.04))) +
    ggplot2::labs(x = "Event id, largest contribution first", y = "Share of the objective (%)",
                  fill = NULL, linetype = NULL,
                  title = "Which events carry the objective, and through which component") +
    reach.viz::theme_flood() +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 90, vjust = 0.5, hjust = 1))
}
