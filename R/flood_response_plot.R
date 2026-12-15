# ============================================================ #
# Tool:         flood_response_plot
# Description:  Three views of a flood-response score: the events on the hydrograph, the classes
#               and their weights, and where the objective comes from, event by event
# Flode Module: reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-12-15
# Modified:     2026-12-15 - First version
# Tier:         1
# Inputs:       A pdm_flood_diagnostics from flood_diagnostics(), or a logged flood-response record
# Outputs:      Base R graphics
# Dependencies: graphics; grDevices
# ============================================================ #

# Class colours run light to dark, so the largest floods read darkest. Components keep one colour
# each, drawn from the house palette.
.flood_class_cols <- c(small = "#A9D2EE", moderate = "#56B4E9", significant = "#0072B2",
                       large = "#00406A")
.flood_component_cols <- c(response = "#0072B2", peak = "#56B4E9", timing = "#E69F00",
                           shape = "#CC79A7", volume = "#009E73", false = "#999999")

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
#' Three views of what [flood_diagnostics()] found. Each is drawn in the reach.hydro colours
#' ([pdm_colours()]).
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
#' @param x A `pdm_flood_diagnostics` from [flood_diagnostics()].
#' @param which One of `"events"`, `"classes"` or `"contributions"`.
#' @param events For `"events"`, the `event_id`s to draw, up to six. `NULL` picks them as above.
#' @param top For `"contributions"`, how many events to show. Default 30.
#' @param ... Not used.
#' @return `x`, invisibly.
#' @seealso [flood_diagnostics()], [pdm_colours()]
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

.draw_flood_events <- function(x, events) {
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
  col <- pdm_colours()
  n <- length(pick$ids)
  op <- graphics::par(mfrow = c(ceiling(n / 2), min(n, 2L)), oma = c(2.4, 0, 0, 0),
                      mar = c(3.4, 4, 3.6, 0.8), mgp = c(2.3, 0.6, 0), las = 1, bty = "n",
                      col.axis = col[["text"]], col.lab = col[["text"]], cex.axis = 0.8,
                      cex.lab = 0.9)
  on.exit(graphics::par(op), add = TRUE)
  n_obs <- length(x$observed)
  for (i in seq_len(n)) {
    e <- ok[ok$event_id == pick$ids[i], ]
    a <- max(1L, min(e$baseline_start_index, e$event_start_index, na.rm = TRUE) - 6L)
    b <- min(n_obs, max(e$volume_window_end_index, e$peak_window_end_index, na.rm = TRUE) + 30L)
    idx <- a:b
    yl <- range(x$observed[idx], x$simulated[idx], na.rm = TRUE)
    graphics::plot(idx, x$observed[idx], type = "n", ylim = yl, xlab = "Time step",
                   ylab = "Flow (m3/s)", xaxs = "i")
    u <- graphics::par("usr")
    graphics::rect(e$peak_window_start_index, u[3], e$peak_window_end_index, u[4],
                   col = "#E7EFF7", border = NA)
    graphics::rect(e$shape_window_start_index, u[3], e$shape_window_end_index, u[4],
                   col = "#C9DCEE", border = NA)
    graphics::segments(e$baseline_start_index, e$observed_baseline, e$baseline_end_index,
                       e$observed_baseline, col = col[["reference"]], lwd = 4)
    graphics::abline(h = e$observed_baseline, col = col[["reference"]], lty = 3)
    graphics::lines(idx, x$observed[idx], col = col[["observed"]], lwd = 1.6)
    graphics::lines(idx, x$simulated[idx], col = col[["simulated"]], lwd = 1.6)
    graphics::points(e$observed_peak_index, e$observed_peak, pch = 19, col = col[["observed"]])
    if (isTRUE(e$matched)) {
      graphics::points(e$simulated_peak_index, e$simulated_peak, pch = 19, col = col[["flag"]])
    }
    label <- if (nzchar(pick$labels[i])) paste0(" (", pick$labels[i], ")") else ""
    graphics::title(sprintf("Event %d%s: %s, weight %.1f%%", e$event_id, label, e$event_class,
                            100 * e$event_weight), cex.main = 0.85, font.main = 1, line = 1.4,
                    col.main = col[["text"]])
    note <- if (isTRUE(e$matched)) {
      sprintf("rise ratio %.2f, timing %+d h", e$response_ratio, as.integer(e$timing_error_h))
    } else {
      "no simulated peak in the window: scored as unmatched"
    }
    graphics::title(note, cex.main = 0.7, font.main = 1, line = 0.4, col.main = col[["reference"]])
  }
  graphics::par(fig = c(0, 1, 0, 1), oma = c(0, 0, 0, 0), mar = c(0, 0, 0, 0), new = TRUE)
  graphics::plot.new()
  graphics::legend("bottom", c("observed", "simulated", "observed peak", "simulated peak",
                               "baseline", "shape window", "peak window"),
                   col = c(col[["observed"]], col[["simulated"]], col[["observed"]],
                           col[["flag"]], col[["reference"]], "#C9DCEE", "#E7EFF7"),
                   lwd = c(1.6, 1.6, NA, NA, 3, NA, NA), pch = c(NA, NA, 19, 19, NA, 15, 15),
                   pt.cex = c(1, 1, 1, 1, 1, 1.8, 1.8), bty = "n", cex = 0.6, horiz = TRUE,
                   x.intersp = 0.5, text.width = c(0.07, 0.08, 0.1, 0.11, 0.08, 0.09, 0.09),
                   text.col = col[["text"]])
  invisible(NULL)
}

# Needs only the event table and the class weights, so the report can draw it from a log.
.draw_flood_classes <- function(table, class_weights) {
  ev <- table[table$quality_status == "ok" & is.finite(table$observed_peak), , drop = FALSE]
  .check(nrow(ev) > 0L, "no event was scored, so there is nothing to draw")
  col <- pdm_colours()
  classes <- names(.flood_class_cols)
  ev <- ev[order(ev$observed_peak), , drop = FALSE]
  cls <- factor(ev$event_class, classes)
  op <- graphics::par(mfrow = c(1, 2), mar = c(4, 4.2, 2.4, 1), mgp = c(2.4, 0.6, 0), las = 1,
                      bty = "n", col.axis = col[["text"]], col.lab = col[["text"]],
                      cex.axis = 0.85)
  on.exit(graphics::par(op), add = TRUE)
  graphics::plot(seq_len(nrow(ev)), ev$observed_peak, pch = 19, cex = 0.8,
                 col = .flood_class_cols[as.character(cls)], xlab = "Events, smallest to largest",
                 ylab = "Observed peak (m3/s)", main = "Events fall into classes",
                 cex.main = 0.95, font.main = 1, col.main = col[["text"]])
  graphics::legend("topleft", classes, col = .flood_class_cols, pch = 19, bty = "n", cex = 0.8,
                   text.col = col[["text"]])
  share_n <- as.numeric(table(cls)) / nrow(ev)
  share_w <- as.numeric(tapply(ev$event_weight, cls, sum))
  share_w[is.na(share_w)] <- 0
  graphics::barplot(rbind(share_n, share_w), beside = TRUE, names.arg = classes, border = NA,
                    col = c(col[["grid"]], col[["simulated"]]), ylim = c(0, 1),
                    ylab = "Share", main = "Share of events and share of weight",
                    cex.main = 0.95, font.main = 1, col.main = col[["text"]], cex.names = 0.85)
  graphics::legend("topright", c("share of events", "share of weight"),
                   fill = c(col[["grid"]], col[["simulated"]]), border = NA, bty = "n",
                   cex = 0.8, text.col = col[["text"]])
  if (isTRUE(class_weights$influence_warn)) {
    note <- sprintf("One event carries %.0f%% of the weight", 100 * class_weights$max_weight)
    graphics::mtext(note, side = 1, line = 2.9, cex = 0.7, col = col[["flag"]])
  }
  invisible(NULL)
}

.draw_flood_contributions <- function(x, top) {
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
  col <- pdm_colours()
  op <- graphics::par(mar = c(4, 4.6, 2.4, 1), mgp = c(2.6, 0.6, 0), las = 1, bty = "n",
                      col.axis = col[["text"]], col.lab = col[["text"]], cex.axis = 0.85)
  on.exit(graphics::par(op), add = TRUE)
  graphics::barplot(t(m[o, , drop = FALSE]) / total * 100, col = .flood_component_cols[parts],
                    border = NA, names.arg = ev$event_id[o], las = 2, cex.names = 0.6,
                    xlab = "Event id, largest contribution first",
                    ylab = "Share of the objective (%)",
                    main = "Which events carry the objective, and through which component",
                    cex.main = 0.95, font.main = 1, col.main = col[["text"]])
  graphics::abline(h = 100 / nrow(ev), lty = 2, col = col[["text"]])
  graphics::legend("topright", c(parts, "share if every event counted equally"),
                   fill = c(.flood_component_cols[parts], NA), border = NA,
                   lty = c(rep(NA, length(parts)), 2), bty = "n", cex = 0.8, x.intersp = 0.8,
                   text.col = col[["text"]])
  invisible(NULL)
}
