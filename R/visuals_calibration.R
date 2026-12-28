# ============================================================ #
# Tool:         visuals_calibration
# Description:  Standard calibration and plots: the path through the stages, starts, windows and
#               parameters within their bounds, in base R (plot) and ggplot2 (autoplot)
# Flode Module: reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-11-08
# Modified:     2026-11-08 - First version (standard visuals, part 2)
# Tier:         1
# Inputs:       A calibration project; calibration_checks() results
# Outputs:      Plots in the Flode chart style
# Dependencies: graphics; ggplot2 (suggested)
# ============================================================ #

# ---- Calibration checks ------------------------------------------------------------------

#' Plot the acceptance checks of a calibration
#'
#' `plot()` and `autoplot()` draw the checks of [calibration_checks()]:
#'
#' | `type` | Shows |
#' |---|---|
#' | `bounds` | where each parameter sits within its search range; one at an end is flagged |
#' | `peaks`, `timing`, `balance` | the project's events by window, as [reach.forcing::plot.pdm_events()] draws |
#'
#' A parameter at an end of its range is the clearest warning sign a calibration gives: the
#' search wanted to go further than a sensible value, usually to make up for something the
#' structure cannot do.
#'
#' @param x,object A result of [calibration_checks()].
#' @param type One of the plots above.
#' @param ... Passed to [reach.forcing::plot.pdm_events()] for the event plots.
#' @return `plot()`: `x`, invisibly. `autoplot()`: a ggplot.
#' @examples
#' \dontrun{
#' checks <- calibration_checks("projects/beggearn_huish")
#' plot(checks)
#' plot(checks, type = "peaks")
#' }
#' @seealso [calibration_checks()], [reach.forcing::plot.pdm_events()]
#' @export
plot.pdm_calibration_checks <- function(x, type = c("bounds", "peaks", "timing", "balance"),
                                        ...) {
  type <- match.arg(type)
  if (type == "bounds") .draw_base(.bounds_spec(x)) else plot(x$events, type, ...)
  invisible(x)
}

#' @rdname plot.pdm_calibration_checks
#' @exportS3Method ggplot2::autoplot
autoplot.pdm_calibration_checks <- function(object, type = c("bounds", "peaks", "timing",
                                                             "balance"), ...) {
  type <- match.arg(type)
  if (type == "bounds") .draw_gg(.bounds_spec(object)) else
    ggplot2::autoplot(object$events, type, ...)
}

# Each parameter's place in its range, 0 at the lower end and 1 at the upper, on the scale the
# search used (logarithmic for those searched on logs).
.bounds_spec <- function(x) {
  p <- x$parameters
  logs <- p$scale %in% "log"
  pos <- ifelse(logs, log(p$value / p$lower) / log(p$upper / p$lower),
                (p$value - p$lower) / (p$upper - p$lower))
  y <- rev(seq_len(nrow(p)))
  flagged <- !is.na(p$at_bound)
  series <- rbind(
    .layer(rep(c(0, 1, NA), nrow(p)), rep(y, each = 3) + c(0, 0, NA), ".range",
           .colour("grid"), lwd = 3),
    if (any(!flagged)) .layer(pos[!flagged], y[!flagged], "Within its range",
                              .colour("simulated"), geom = "point", lwd = 2.6),
    if (any(flagged)) .layer(pos[flagged], y[flagged], "At a bound", .colour("flag"),
                             geom = "point", lwd = 3)
  )
  labels <- sprintf("%s = %s", p$path, signif(p$value, 3))
  list(series = series, log = "", xlab = "Place in the search range (0 lower, 1 upper)",
       ylab = "", title = "Parameters within their bounds", xlim = c(-0.02, 1.02),
       ylim = c(0.5, nrow(p) + 0.5), yticks = list(at = y, labels = labels),
       subtitle = if (any(flagged)) sprintf("%d at a bound: review before use", sum(flagged))
       else "None at a bound")
}

# ---- The calibration path ----------------------------------------------------------------

#' The path of a calibration through its stages
#'
#' Gathers the automatic calibrations of a project in the order they ran, with each stage's
#' scores, every start's result, and the candidate's scores in each window, for three
#' standard plots:
#'
#' | `type` | Shows |
#' |---|---|
#' | `stages` | NSE, log NSE and volume error after each stage |
#' | `starts` | each start's objective in each stage, the best filled |
#' | `windows` | the candidate's scores in the calibration, validation and test windows |
#'
#' @param project A calibration project folder.
#' @param x,object A `pdm_calibration_path`.
#' @param type One of the plots above.
#' @param ... Not used.
#' @return `calibration_path()`: a `pdm_calibration_path` list with `stages` (one row per
#'   automatic calibration entry), `starts` (one row per start) and `windows` (the candidate's
#'   scores by window, or `NULL`). `plot()`: `x`, invisibly. `autoplot()`: a ggplot.
#' @examples
#' \dontrun{
#' path <- calibration_path("projects/beggearn_huish")
#' plot(path)
#' plot(path, type = "windows")
#' }
#' @seealso [log_staged_calibration()], [calibration_checks()]
#' @export
calibration_path <- function(project) {
  entries <- .read_entries(.project_path(project))
  fits <- Filter(function(e) e$type == "auto_calibration", entries)
  .check(length(fits) > 0, "The project has no automatic calibration yet")
  stages <- do.call(rbind, lapply(seq_along(fits), function(i) {
    e <- fits[[i]]
    data.frame(step = i, id = e$id, stage = e$stage %||% paste("Calibration", e$id),
               objective = e$objective_name %||% e$objective, evaluations = e$evaluations,
               nse = e$scores$nse %||% NA_real_, log_nse = e$scores$log_nse %||% NA_real_,
               volume_error = e$scores$volume_error %||% NA_real_)
  }))
  starts <- do.call(rbind, lapply(seq_along(fits), function(i) {
    s <- as.data.frame(lapply(fits[[i]]$start_results[c("start", "objective", "best")],
                              unlist))
    data.frame(step = i, id = fits[[i]]$id, start = s$start, objective = s$objective,
               best = s$best %in% TRUE)
  }))
  structure(list(stages = stages, starts = starts, windows = .path_windows(entries)),
            class = "pdm_calibration_path")
}

# The candidate's scores in each window it has been scored on.
.path_windows <- function(entries) {
  validation <- .latest(entries, "validation")
  test <- .latest(entries, "test")
  sets <- list(calibration = validation$calibration_scores,
               validation = validation$validation_scores,
               test = test$test_scores %||% test$scores)
  sets <- Filter(Negate(is.null), sets)
  if (!length(sets)) return(NULL)
  do.call(rbind, lapply(names(sets), function(w) {
    s <- sets[[w]]
    data.frame(window = w, metric = c("nse", "log_nse", "kge"),
               value = c(s$nse %||% NA_real_, s$log_nse %||% NA_real_, s$kge %||% NA_real_))
  }))
}

#' @export
print.pdm_calibration_path <- function(x, ...) {
  cat(sprintf("Calibration path: %d automatic calibration%s\n", nrow(x$stages),
              if (nrow(x$stages) == 1L) "" else "s"))
  s <- x$stages
  for (i in seq_len(nrow(s))) {
    cat(sprintf("  %s  %-34s NSE %.3f, log NSE %.3f, volume %+.1f%%, %d runs\n", s$id[i],
                s$stage[i], s$nse[i], s$log_nse[i], 100 * s$volume_error[i], s$evaluations[i]))
  }
  if (!is.null(x$windows)) {
    w <- x$windows[x$windows$metric == "nse", ]
    cat("Candidate NSE by window:", paste(sprintf("%s %.3f", w$window, w$value),
                                          collapse = ", "), "\n")
  }
  invisible(x)
}

#' @rdname calibration_path
#' @export
plot.pdm_calibration_path <- function(x, type = c("stages", "starts", "windows"), ...) {
  .draw_base(.path_spec(x, match.arg(type)))
  invisible(x)
}

#' @rdname calibration_path
#' @exportS3Method ggplot2::autoplot
autoplot.pdm_calibration_path <- function(object, type = c("stages", "starts", "windows"),
                                          ...) {
  .draw_gg(.path_spec(object, match.arg(type)))
}

.path_spec <- function(x, type) {
  switch(type, stages = .spec_stages(x), starts = .spec_starts(x), windows = .spec_windows(x))
}

# Short names for the stage axis: "1 volume and baseflow" from "1 of 4: volume and baseflow".
.stage_labels <- function(s) {
  short <- sub("^([0-9]+) of [0-9]+: ", "\\1 ", s$stage)
  ifelse(nchar(short) > 22, paste0(substr(short, 1, 20), "..."), short)
}

.spec_stages <- function(x) {
  s <- x$stages
  pal <- .series_colours(3)
  series <- rbind(
    .layer(s$step, s$nse, "NSE", pal[[1]], lwd = 1.8),
    .layer(s$step, s$nse, ".nse points", pal[[1]], geom = "point", lwd = 2.4),
    .layer(s$step, s$log_nse, "log NSE", pal[[3]], lwd = 1.8),
    .layer(s$step, s$log_nse, ".log points", pal[[3]], geom = "point", lwd = 2.4),
    .layer(s$step, 1 - abs(s$volume_error), "1 - |volume error|", pal[[2]], lty = 2,
           lwd = 1.5)
  )
  list(series = series, log = "", zero = FALSE, xlab = "",
       ylab = "Score on the calibration window",
       title = "Scores after each stage", xlim = c(0.7, nrow(s) + 0.3),
       xticks = list(at = s$step, labels = .stage_labels(s)),
       subtitle = "Higher is better; 1 is perfect")
}

.spec_starts <- function(x) {
  s <- x$starts
  stages <- x$stages
  series <- rbind(
    if (any(!s$best)) .layer(s$step[!s$best], s$objective[!s$best], "Other starts",
                             .colour("reference"), geom = "open", lwd = 2.4),
    .layer(s$step[s$best], s$objective[s$best], "Best start", .colour("simulated"),
           geom = "point", lwd = 2.6)
  )
  list(series = series, log = "", xlab = "", ylab = "Objective (lower is better)",
       title = "Each start's result in each stage", xlim = c(0.7, nrow(stages) + 0.3),
       xticks = list(at = stages$step, labels = .stage_labels(stages)),
       subtitle = "Starts that end far apart mean the search has more than one valley")
}

.spec_windows <- function(x) {
  w <- x$windows
  .check(!is.null(w), "The candidate has not been validated yet")
  metrics <- c("nse", "log_nse", "kge")
  colours <- c(calibration = .colour("observed"), validation = .colour("validation"),
               test = .colour("alternative"))
  windows <- intersect(names(colours), unique(w$window))
  offset <- (seq_along(windows) - (length(windows) + 1) / 2) * 0.12
  series <- do.call(rbind, lapply(seq_along(windows), function(i) {
    one <- w[w$window == windows[i], ]
    .layer(match(one$metric, metrics) + offset[i], one$value,
           paste(toupper(substring(windows[i], 1, 1)), substring(windows[i], 2), sep = ""),
           colours[[windows[i]]], geom = "point", lwd = 3)
  }))
  list(series = series, log = "", zero = FALSE, xlab = "", ylab = "Score",
       title = "The candidate in each window",
       xlim = c(0.5, 3.5), xticks = list(at = 1:3, labels = c("NSE", "log NSE", "KGE")),
       subtitle = paste("A large fall from calibration to validation means the model learnt",
                        "the years, not the catchment"))
}
