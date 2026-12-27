# ============================================================ #
# Tool:         events_report
# Description:  A report on the flood events of an observed record, before any model is fitted:
#               the record's fitness, the catalogue, why events were set aside, every event
#               drawn, the classes, seasonality and how the catalogue moves with its settings
# Flode Module: reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-12-16
# Modified:     2026-12-16 - First version
# Tier:         1
# Inputs:       Rain and observed flow on one time step, and optional times and quality codes
# Outputs:      report.html, report.md, catalogue.csv and figures in a folder
# Dependencies: graphics; grDevices
# ============================================================ #

#' A report on the events of an observed record
#'
#' Builds the catalogue of floods that the flood-response objective of [calibrate_pdm()] would
#' score, and reports on it, before any model is fitted. A reviewer can then accept the events,
#' or not, on their own. The report needs only rain and observed flow.
#'
#' It holds: a summary; the fitness of the record for event work (gaps, flat runs, quality codes,
#' complete water years); the catalogue, with each event's class and weight; why events were set
#' aside; every event drawn, scored and excluded; the classes and their weights; events by month
#' and by size; and how the catalogue moves when its own settings change, one at a time. The
#' whole catalogue is also written as `catalogue.csv`, and its checksum is in the report, so a
#' calibration can cite the catalogue it was fitted to.
#'
#' The report scores no model. A class is a warning class only where thresholds were supplied
#' (`flood_settings = list(classification = list(thresholds = ...))`); otherwise the classes
#' describe flood magnitude, and the report says so.
#'
#' @param rain Rain per step, mm.
#' @param observed Observed flow per step, m3/s.
#' @param time Optional times of the steps (POSIXct), for water years, months and dates.
#' @param dt Time step, hours.
#' @param area_km2 Optional catchment area, km2.
#' @param output Folder to write to; created if needed.
#' @param name A name for the record, used in the title.
#' @param screen A list of arguments for [reach.forcing::screen_events()], such as `min_rise`.
#' @param flood_settings Settings of the flood-response catalogue, as in [calibrate_pdm()].
#' @param quality,rain_quality Optional quality codes of the flow and of the rain, as text, one
#'   per step. They are passed to [reach.forcing::screen_events()] and summarised in the report.
#' @param qmed Optional QMED, m3/s, for the classes; see [calibrate_pdm()].
#' @param warmup Steps at the start that are not scored.
#' @param gallery How many events to draw: the largest scored ones and the largest excluded.
#' @param sweep If `TRUE`, repeat the catalogue with each of a few settings changed in turn.
#' @param accepted_by,accepted_on Optional text, written into the report as the acceptance of
#'   this catalogue. The report records the acceptance; it does not decide it.
#' @param svg,pdf As in [build_report()].
#' @return The path of `report.html`, invisibly, with the catalogue table as attribute
#'   `"catalogue"`.
#' @seealso [reach.forcing::find_events()], [reach.forcing::screen_events()], [flood_diagnostics()], [build_report()]
#' @export
events_report <- function(rain, observed, time = NULL, dt = 1, area_km2 = NULL,
                          output = "events-report", name = "Observed record", screen = list(),
                          flood_settings = list(), quality = NULL, rain_quality = NULL,
                          qmed = NULL, warmup = 0L, gallery = 12L, sweep = TRUE,
                          accepted_by = NULL, accepted_on = NULL, svg = FALSE, pdf = FALSE) {
  n <- length(observed)
  .check(is.numeric(observed) && n > 2L, "observed must be a numeric flow series")
  .check(is.numeric(rain) && length(rain) == n, "rain must be numeric and as long as observed")
  .check(is.null(time) || length(time) == n, "time must be as long as observed")
  .check(.scalar(dt, 0, strict = TRUE), "dt must be a positive number of hours")
  .check(.scalar(gallery, 0) && gallery == floor(gallery), "gallery must be a whole number")
  found <- tryCatch(.er_events(rain, observed, time, dt, area_km2, screen, quality,
                               rain_quality), error = function(e) e)
  cat <- if (inherits(found, "error")) {
    found
  } else {
    tryCatch(.flood_prepare(found$screened, rain, observed, warmup, dt, area_km2, time,
                            settings = flood_settings, qmed = qmed), error = function(e) e)
  }
  dir.create(output, recursive = TRUE, showWarnings = FALSE)
  table <- if (inherits(cat, "flood_catalogue")) .er_table(cat, found$screened, observed, time)
  csv <- file.path(output, "catalogue.csv")
  if (!is.null(table)) {
    utils::write.csv(table, csv, row.names = FALSE, na = "")
  } else if (file.exists(csv)) {
    unlink(csv)
  }
  sum_md5 <- if (file.exists(csv)) unname(tools::md5sum(csv)) else NA_character_
  blocks <- c(
    list(report_heading(paste("Events report:", name), 1L),
         report_text(paste("Generated on", .timestamp(), "by reach.hydro",
                           as.character(utils::packageVersion("reach.hydro")),
                           "- rebuild it rather than editing it."))),
    .er_summary(found, cat, table, observed, time, dt, sum_md5, accepted_by, accepted_on),
    .er_fitness(observed, time, dt, quality),
    if (inherits(cat, "flood_catalogue")) {
      c(.er_catalogue(cat, table),
        .er_reasons(found$screened),
        .er_gallery(cat, found, rain, observed, time, gallery),
        .er_classes(cat),
        .er_seasonality(table, time),
        if (isTRUE(sweep)) .er_sweep(found$screened, rain, observed, warmup, dt, area_km2, time,
                                     flood_settings, qmed))
    },
    list(report_heading("Acceptance"), report_table(data.frame(
      item = c("Accepted by", "Accepted on", "Catalogue checksum (md5)"),
      value = c(accepted_by %||% "not recorded", accepted_on %||% "not recorded",
                sum_md5 %||% "no catalogue")
    )), report_note(paste("The checksum is of catalogue.csv. A calibration can cite it to show",
                          "which events it was fitted to.")))
  )
  file <- write_report(blocks, output, paste("Events report:", name), svg = svg, pdf = pdf)
  logger::log_info("Events report written to {file}")
  out <- file
  attr(out, "catalogue") <- table
  invisible(out)
}

# Find the events and screen them. The screen's own arguments win over the quality codes given.
.er_events <- function(rain, observed, time, dt, area_km2, screen, quality, rain_quality) {
  events <- find_events(rain, observed, time = time, dt = dt, area_km2 = area_km2,
                        independent = TRUE)
  args <- c(list(events, observed), screen)
  if (!is.null(quality) && is.null(screen$quality)) args$quality <- quality
  if (!is.null(rain_quality) && is.null(screen$rain_quality)) args$rain_quality <- rain_quality
  list(events = events, screened = do.call(screen_events, args))
}

# One row per event found: where it peaks, how big, its class and weight, and why it was left
# out if it was.
.er_table <- function(cat, screened, observed, time) {
  t <- cat$table
  peak_row <- ifelse(is.na(t$observed_peak_index), screened$peak_row[t$parent_event_id],
                     t$observed_peak_index)
  peak <- ifelse(is.na(t$observed_peak), observed[peak_row], t$observed_peak)
  out <- data.frame(
    event_id = t$event_id,
    peak_time = if (!is.null(time)) format(time[peak_row], "%Y-%m-%d %H:%M") else NA_character_,
    peak_row = peak_row, observed_peak = peak, observed_baseline = t$observed_baseline,
    observed_rise = t$observed_peak_rise, event_class = t$event_class,
    event_weight = t$event_weight, status = t$quality_status,
    reason = ifelse(nzchar(t$exclusion_reason), t$exclusion_reason, t$note),
    stringsAsFactors = FALSE
  )
  if (is.null(time)) out$peak_time <- NULL
  out$parent_event_id <- t$parent_event_id
  out
}

# The outcome in one place.
.er_summary <- function(found, cat, table, observed, time, dt, md5, by, on) {
  ev <- if (inherits(found, "error")) NULL else found$screened
  facts <- data.frame(item = "Record", value = sprintf(
    "%d steps of %g h%s", length(observed), dt,
    if (!is.null(time)) paste0(", ", format(min(time), "%Y-%m-%d"), " to ",
                               format(max(time), "%Y-%m-%d")) else ""))
  add <- function(item, value) facts <<- rbind(facts, data.frame(item = item, value = value))
  add("Events found", as.character(if (is.null(ev)) 0L else nrow(ev)))
  add("Set aside by the screen", as.character(if (is.null(ev)) 0L else sum(!ev$use)))
  if (!inherits(cat, "flood_catalogue")) {
    add("Catalogue", "none: no event could be scored")
    return(list(report_heading("Summary"),
                report_alert(paste("No event could be scored:", conditionMessage(cat)), FALSE),
                report_table(facts)))
  }
  scored <- table[table$status == "ok", ]
  b <- cat$boundaries
  add("Catalogue entries", sprintf("%d (a flood with several peaks counts once for each)",
                                   nrow(table)))
  add("Entries scored", as.character(nrow(scored)))
  add("Response time used", sprintf("%.1f h", cat$response_h))
  add("Classes by", paste0(gsub("_", " ", b$method), " (", b$source, ")"))
  add("Classes mean", if (isTRUE(b$warning_classes)) "warning thresholds you supplied" else
        "flood magnitude, not warning performance")
  c(list(report_heading("Summary"),
         report_alert(sprintf("%d of %d catalogue entries scored.", nrow(scored), nrow(table)),
                      nrow(scored) >= 5L),
         report_table(facts)),
    if (nrow(scored) < 5L) list(report_note(paste("Fewer than five events are scored: the weights",
                                                  "rest on very little."))),
    .er_class_notes(scored),
    if (!is.null(b$note) && nzchar(b$note)) list(report_note(paste0(b$note, "."))))
}

# What the class split says in words: an empty class, or one class holding nearly every event,
# means the weights do little and the boundaries deserve a look.
.er_class_notes <- function(scored) {
  counts <- table(factor(scored$event_class, names(.flood_class_cols)))
  out <- list()
  if (any(counts == 0L)) {
    out <- c(out, list(report_note(paste0("No scored event is in the ",
                                          paste(names(counts)[counts == 0L], collapse = " or "),
                                          " class; its weight is shared among the others."))))
  }
  if (sum(counts) > 0L && max(counts) / sum(counts) > 0.9) {
    out <- c(out, list(report_alert(sprintf(paste(
      "%.0f%% of the scored events fall in the %s class. The classes barely separate the floods;",
      "check the class boundaries and the length of the record."),
      100 * max(counts) / sum(counts), names(counts)[which.max(counts)]), FALSE)))
  }
  out
}

# Is the record fit for event work: gaps, flat runs, quality codes, complete water years.
.er_fitness <- function(observed, time, dt, quality) {
  fin <- is.finite(observed)
  run <- function(x) if (any(x)) max(rle(x)$lengths[rle(x)$values]) else 0L
  flat <- c(FALSE, diff(observed) == 0 & fin[-1L] & fin[-length(fin)])
  flat_steps <- if (any(flat)) run(flat) + 1L else 0L
  facts <- data.frame(
    item = c("Missing flow", "Longest gap", "Longest flat run"),
    value = c(sprintf("%.1f%%", 100 * mean(!fin)), sprintf("%.0f h", run(!fin) * dt),
              sprintf("%.0f h", flat_steps * dt))
  )
  out <- list(report_heading("The record"), report_table(facts),
              report_note(paste("A long flat run is usually a gauge fault, not a steady river, and",
                                "a long gap can hide a flood.")))
  if (!is.null(quality)) {
    codes <- as.data.frame(table(code = quality, useNA = "ifany"), responseName = "steps")
    codes$share <- round(codes$steps / length(quality), 4L)
    out <- c(out, list(report_table(codes, "Flow quality codes")))
  }
  if (is.null(time)) {
    return(c(out, list(report_note("No times were given, so water years are not reported."))))
  }
  per_year <- 365.25 * 24 / dt
  wy <- .year_name(reach.utils::record_water_year(time))
  have <- tapply(fin, wy, sum)
  peak <- tapply(observed, wy, function(x) if (any(is.finite(x))) max(x, na.rm = TRUE) else NA)
  years <- data.frame(water_year = names(have), observed_share = as.numeric(have) / per_year,
                      annual_max = as.numeric(peak[names(have)]))
  years$observed_share <- pmin(years$observed_share, 1)
  years$complete <- years$observed_share >= 0.9
  n_ok <- sum(years$complete)
  c(out, list(
    report_figure("er-years", function() .draw_er_years(years),
                  "Annual maximum flow by water year; hatched bars are incomplete years.",
                  height = 3.4),
    report_note(sprintf(paste("%d complete water years (at least 90%% observed).%s"), n_ok,
                        if (n_ok < 2L) {
                        " QMED cannot be estimated, so the classes use the event quantiles."
                        } else if (n_ok < 10L) {
                        " QMED from fewer than ten years is uncertain."
                        } else {
                        ""
                        })),
    report_table(years, "Water years", max_rows = 25L, csv = "water-years", digits = 3L)))
}

.draw_er_years <- function(years) {
  col <- pdm_colours()
  op <- graphics::par(mar = c(5, 4.4, 1, 1), mgp = c(2.6, 0.6, 0), las = 2, bty = "n",
                      col.axis = col[["text"]], col.lab = col[["text"]], cex.axis = 0.75)
  on.exit(graphics::par(op))
  mx <- ifelse(is.finite(years$annual_max), years$annual_max, 0)
  graphics::barplot(mx, names.arg = years$water_year, border = NA,
                    col = ifelse(years$complete, col[["simulated"]], col[["grid"]]),
                    density = ifelse(years$complete, NA, 25), ylab = "Annual maximum (m3/s)")
}

# The catalogue table, heaviest first, cut at 20 rows with the whole in the CSV.
.er_catalogue <- function(cat, table) {
  shown <- table[order(-ifelse(is.na(table$event_weight), 0, table$event_weight),
                       -table$observed_peak), setdiff(names(table), c("peak_row",
                                                                     "parent_event_id"))]
  list(report_heading("The catalogue"),
       report_table(shown, "Every event found, heaviest weight first", max_rows = 20L,
                    csv = "events", digits = 3L),
       report_note(paste("Weight is the event's share of a flood-response objective. Excluded",
                         "events carry the reason they were left out. The whole table is in",
                         "catalogue.csv.")))
}

# Why events were set aside: each screen flag and how many events it caught.
.er_reasons <- function(screened) {
  flags <- unlist(strsplit(screened$flags[nzchar(screened$flags)], "; ", fixed = TRUE))
  out <- list(report_heading("Why events were set aside"))
  if (!length(flags)) {
    return(c(out, list(report_alert("The screen set no event aside.", TRUE))))
  }
  counts <- sort(table(flags), decreasing = TRUE)
  tab <- data.frame(reason = names(counts), events = as.integer(counts))
  c(out, list(
    report_figure("er-reasons", function() .draw_er_reasons(tab),
                  "Events by the reason the screen flagged them; an event can carry several.",
                  height = 3.2),
    report_table(tab, "Reasons"),
    report_note(paste("If one reason dominates, look at the data behind it: a run of flagged rain",
                      "or flow can remove a wet year."))))
}

.draw_er_reasons <- function(tab) {
  col <- pdm_colours()
  roles <- c(small_rise = "small_rise", quickflow_above_rain = "quickflow_above_rain",
             gaps = "gap", flagged_peak = "flagged_peak", flagged_rise = "flagged_rise",
             flagged_rain = "flagged_rain", above_gauging = "flag")
  fill <- col[roles[tab$reason]]
  fill[is.na(fill)] <- col[["reference"]]
  op <- graphics::par(mar = c(4, 11, 1, 1), mgp = c(2.4, 0.6, 0), las = 1, bty = "n",
                      col.axis = col[["text"]], col.lab = col[["text"]])
  on.exit(graphics::par(op))
  graphics::barplot(rev(tab$events), names.arg = rev(tab$reason), horiz = TRUE, border = NA,
                    col = rev(unname(fill)), xlab = "Events")
}

# Every event of interest drawn: the largest scored and the largest excluded.
.er_gallery <- function(cat, found, rain, observed, time, gallery) {
  if (gallery < 1L) {
    return(NULL)
  }
  t <- cat$table
  ev <- found$screened
  scored <- t$parent_event_id[t$quality_status == "ok"]
  other <- setdiff(seq_len(nrow(ev)), scored)
  top <- function(ids, k) head(ids[order(-ev$peak_flow[ids])], k)
  n_out <- min(length(other), max(2L, gallery %/% 3L))
  pick <- c(top(scored, gallery - n_out), top(other, n_out))
  pick <- head(pick, gallery)
  if (!length(pick)) {
    return(NULL)
  }
  info <- data.frame(row = pick, scored = pick %in% scored,
                     label = vapply(pick, function(e) {
                       k <- which(t$parent_event_id == e)[1L]
                       if (e %in% scored) {
                         sprintf("Event %d: %s", t$event_id[k], t$event_class[k])
                       } else {
                         sprintf("Excluded: %s", ev$flags[e])
                       }
                     }, ""))
  list(report_heading("Every event, drawn"),
       report_figure("er-gallery", function() .draw_er_gallery(info, ev, rain, observed, time),
                     paste("The largest scored events and the largest excluded ones. Rain hangs",
                           "from the top, flow is the black line, the grey line is the baseflow",
                           "the event rises from, and the dot is the observed peak (hollow if",
                           "excluded)."),
                     height = max(3, 1.9 * ceiling(nrow(info) / 3L))),
       report_note(paste("Look for a merged double peak, a baseline that sits on a previous flood,",
                         "and a flood set aside for a reason that looks wrong.")))
}

.draw_er_gallery <- function(info, ev, rain, observed, time) {
  col <- pdm_colours()
  base <- attr(ev, "baseflow")
  rows <- nrow(info)
  op <- graphics::par(mfrow = c(ceiling(rows / 3L), 3L), mar = c(2.4, 3.6, 2.2, 0.6),
                      mgp = c(2, 0.5, 0), las = 1, bty = "n", col.axis = col[["text"]],
                      col.lab = col[["text"]], cex.axis = 0.7)
  on.exit(graphics::par(op))
  for (i in seq_len(rows)) {
    e <- info$row[i]
    pad <- max(3L, round(0.25 * (ev$flow_end[e] - ev$flow_start[e])))
    idx <- max(1L, ev$flow_start[e] - pad):min(length(observed), ev$flow_end[e] + pad)
    q <- observed[idx]
    top <- max(q, na.rm = TRUE)
    graphics::plot(idx, q, type = "n", ylim = c(0, top * 1.25), xlab = "", ylab = "m3/s")
    r <- rain[idx]
    scale <- if (max(r, na.rm = TRUE) > 0) 0.25 * top * 1.25 / max(r, na.rm = TRUE) else 0
    graphics::segments(idx, top * 1.25, idx, top * 1.25 - ifelse(is.finite(r), r, 0) * scale,
                       col = col[["rain"]])
    graphics::lines(idx, base[idx], col = col[["reference"]], lwd = 1.4)
    graphics::lines(idx, q, col = col[["observed"]], lwd = 1.4)
    flag_col <- if (info$scored[i]) col[["observed"]] else col[["flag"]]
    graphics::points(ev$peak_row[e], ev$peak_flow[e], pch = if (info$scored[i]) 19 else 1,
                     col = flag_col, cex = 1.1)
    graphics::title(info$label[i], cex.main = 0.75, font.main = 1, line = 0.6,
                    col.main = if (info$scored[i]) col[["text"]] else col[["flag"]])
  }
}

# The classes and weights, from the catalogue's own table.
.er_classes <- function(cat) {
  tab <- cat$table
  list(report_heading("Classes and weights"),
       report_figure("er-classes", function() .draw_flood_classes(tab, cat$weights),
                     paste("Scored events by class, and each class's share of the events and of",
                           "the weight."),
                     height = 3.6),
       report_note(paste("Small floods are many and large floods are few. The weights raise the",
                         "large ones, so a class holds more of the objective than of the events.")),
       report_table(data.frame(
         class = names(.flood_class_cols), events = unlist(cat$weights$counts),
         requested = unlist(cat$weights$requested), effective = unlist(cat$weights$effective)
       ), "Events and weight by class, requested and effective"))
}

# Events by month and by size.
.er_seasonality <- function(table, time) {
  ok <- table[table$status == "ok", , drop = FALSE]
  if (!nrow(ok)) {
    return(NULL)
  }
  month <- if (!is.null(time)) as.POSIXlt(time[ok$peak_row], tz = "UTC")$mon + 1L
  list(report_heading("Season and size"),
       report_figure("er-season", function() .draw_er_season(ok, month),
                     "Scored events by month of the peak, and peak against rise coloured by class.",
                     height = 3.6),
       report_note(paste("Events bunched into a few months mean the fit will be decided by that",
                         "season. A rise far below its peak means the flood rose from a high",
                         "baseline.")))
}

.draw_er_season <- function(ok, month) {
  col <- pdm_colours()
  op <- graphics::par(mfrow = c(1, 2), mar = c(4, 4.2, 2.2, 1), mgp = c(2.4, 0.6, 0), las = 1,
                      bty = "n", col.axis = col[["text"]], col.lab = col[["text"]],
                      cex.axis = 0.85)
  on.exit(graphics::par(op))
  if (is.null(month)) {
    graphics::plot.new()
    graphics::text(0.5, 0.5, "No times were given")
  } else {
    counts <- tabulate(month, 12L)
    graphics::barplot(counts, names.arg = month.abb, border = NA, col = col[["simulated"]],
                      ylab = "Events", main = "Events by month", cex.main = 0.95,
                      font.main = 1, cex.names = 0.7, col.main = col[["text"]])
  }
  cls <- factor(ok$event_class, names(.flood_class_cols))
  graphics::plot(ok$observed_peak, ok$observed_rise, pch = 19, cex = 0.8,
                 col = .flood_class_cols[as.character(cls)], xlab = "Observed peak (m3/s)",
                 ylab = "Rise above baseline (m3/s)", main = "Peak and rise", cex.main = 0.95,
                 font.main = 1, col.main = col[["text"]])
  graphics::abline(0, 1, col = col[["reference"]], lty = 2)
}

# The catalogue rebuilt with one setting changed at a time.
.er_sweep <- function(screened, rain, observed, warmup, dt, area_km2, time, settings, qmed) {
  changes <- list(
    list("baseline window", "0.25 of the response time", list(baseline = list(window = 0.25))),
    list("baseline window", "1 response time", list(baseline = list(window = 1))),
    list("peak prominence", "0.15", list(peaks = list(prominence = 0.15))),
    list("peak prominence", "0.40", list(peaks = list(prominence = 0.4))),
    list("smallest rise", "0.01 of the median peak", list(min_rise_share = 0.01)),
    list("smallest rise", "0.05 of the median peak", list(min_rise_share = 0.05))
  )
  run <- function(change) {
    s <- .flood_merge_settings(settings)
    for (nm in names(change)) {
      s[[nm]] <- if (is.list(change[[nm]])) utils::modifyList(s[[nm]], change[[nm]]) else
        change[[nm]]
    }
    cat <- tryCatch(.flood_prepare(screened, rain, observed, warmup, dt, area_km2, time,
                                   settings = s, qmed = qmed), error = function(e) NULL)
    .er_sweep_row(cat)
  }
  base <- tryCatch(.flood_prepare(screened, rain, observed, warmup, dt, area_km2, time,
                                  settings = settings, qmed = qmed), error = function(e) NULL)
  rows <- c(list(c(list(setting = "as reported", value = "-"), .er_sweep_row(base))),
            lapply(changes, function(ch) {
              c(list(setting = ch[[1L]], value = ch[[2L]]), run(ch[[3L]]))
            }))
  tab <- do.call(rbind, lapply(rows, as.data.frame, stringsAsFactors = FALSE))
  list(report_heading("How the catalogue moves with its settings"),
       report_table(tab, "Each setting changed on its own, the rest as reported", digits = 3L),
       report_note(paste("If a small change reshuffles the classes or drops many events, the",
                         "objective rests on a fragile catalogue. Steady counts mean the events",
                         "do not depend on these choices.")))
}

.er_sweep_row <- function(cat) {
  if (is.null(cat)) {
    return(list(scored = NA_integer_, small = NA_integer_, moderate = NA_integer_,
                significant = NA_integer_, large = NA_integer_, median_peak = NA_real_))
  }
  ok <- cat$table[cat$table$quality_status == "ok", ]
  cls <- table(factor(ok$event_class, names(.flood_class_cols)))
  counts <- stats::setNames(as.list(as.integer(cls)), names(cls))
  c(list(scored = nrow(ok)), counts, list(median_peak = stats::median(ok$observed_peak)))
}
