# Box and arrow diagrams for the book, drawn with ggplot2 so they render the same in HTML, Word
# and PDF. Nothing here reads data: every box states what the chapters state.
library(ggplot2)

.dia_cols <- c(file = "#E8F1F4", fun = "#1B6F80", out = "#F3EBD9", gate = "#F6D7C3",
               note = "#FFFFFF", store = "#DCE9D5")
.dia_txt <- c(file = "#10343B", fun = "#FFFFFF", out = "#3B2F12", gate = "#5A2A10",
              note = "#333333", store = "#1F3A17")

# boxes: id, x, y (centre), w, h, label, kind. arrows: from, to, label (optional), dashed.
diagram <- function(boxes, arrows, xlim, ylim, size = 3.3, file = NULL, width = 8, height = NULL,
                    direct = NULL) {
  b <- boxes
  b$kind <- factor(b$kind, levels = names(.dia_cols))
  b$xmin <- b$x - b$w / 2; b$xmax <- b$x + b$w / 2
  b$ymin <- b$y - b$h / 2; b$ymax <- b$y + b$h / 2
  edge <- function(from, to) {
    f <- b[match(from, b$id), ]; t <- b[match(to, b$id), ]
    dx <- t$x - f$x; dy <- t$y - f$y
    clip <- function(r, dx, dy) {
      s <- min(if (dx != 0) (r$w / 2) / abs(dx) else Inf, if (dy != 0) (r$h / 2) / abs(dy) else Inf)
      s
    }
    sf <- mapply(function(i) clip(f[i, ], dx[i], dy[i]), seq_len(nrow(f)))
    st <- mapply(function(i) clip(t[i, ], dx[i], dy[i]), seq_len(nrow(t)))
    data.frame(x = f$x + dx * sf, y = f$y + dy * sf, xend = t$x - dx * st, yend = t$y - dy * st)
  }
  a <- arrows
  if (is.null(a$dashed)) a$dashed <- FALSE
  if (is.null(a$label)) a$label <- ""
  e <- cbind(edge(a$from, a$to), dashed = a$dashed, label = a$label)
  if (!is.null(direct)) {
    if (is.null(direct$dashed)) direct$dashed <- FALSE
    if (is.null(direct$label)) direct$label <- ""
    e <- rbind(e, direct[c("x", "y", "xend", "yend", "dashed", "label")])
  }
  p <- ggplot() +
    geom_segment(data = e[!e$dashed, ], aes(x = x, y = y, xend = xend, yend = yend),
                 arrow = arrow(length = unit(0.12, "inches"), type = "closed"),
                 colour = "#555555", linewidth = 0.5) +
    geom_segment(data = e[e$dashed, ], aes(x = x, y = y, xend = xend, yend = yend),
                 arrow = arrow(length = unit(0.12, "inches"), type = "closed"),
                 colour = "#555555", linewidth = 0.5, linetype = "dashed") +
    geom_rect(data = b, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = kind),
              colour = "#33566A", linewidth = 0.4) +
    geom_text(data = b, aes(x = x, y = y, label = label, colour = kind), size = size,
              lineheight = 0.95) +
    geom_text(data = e[nzchar(e$label), ], aes(x = (x + xend) / 2, y = (y + yend) / 2, label = label),
              size = size - 0.4, colour = "#444444", fontface = "italic", vjust = -0.4) +
    scale_fill_manual(values = .dia_cols, guide = "none") +
    scale_colour_manual(values = .dia_txt, guide = "none") +
    coord_cartesian(xlim = xlim, ylim = ylim, expand = FALSE) +
    theme_void() + theme(plot.background = element_rect(fill = "white", colour = NA))
  if (!is.null(file)) {
    dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
    ragg::agg_png(file, width = width, height = height %||% (width * diff(ylim) / diff(xlim)),
                  units = "in", res = 200)
    print(p); dev.off()
  }
  invisible(p)
}
`%||%` <- function(a, b) if (is.null(a)) b else a

fig_route <- function(file) {
  B <- function(id, x, y, w, h, label, kind) data.frame(id, x, y, w, h, label, kind)
  ys <- c(rating = 8.4, rain = 7.0, checks = 5.6, cal = 4.2, diag = 2.8, unc = 1.4, post = 0)
  boxes <- rbind(
    B("rating", 1.3, ys[["rating"]], 2.2, 0.8, "rating.yml", "file"),
    B("rain", 1.3, ys[["rain"]], 2.2, 0.8, "rain.yml", "file"),
    B("site", 1.3, mean(ys[c("checks", "unc")]), 2.2, 5.2, "site.yml", "file"),
    B("pp", 1.3, ys[["post"]], 2.2, 0.8, "postproc.yml", "file"),
    B("fr", 4.9, ys[["rating"]], 3.4, 0.95, "review_rating()", "fun"),
    B("fn", 4.9, ys[["rain"]], 3.4, 0.95, "compare_rain()\nreads 2_rating (optional)", "fun"),
    B("fc", 4.9, ys[["checks"]], 3.4, 0.95, "check_record()", "fun"),
    B("fk", 4.9, ys[["cal"]], 3.4, 0.95, "calibrate_site()\nreads 1_rain, 2_rating, 3_checks", "fun"),
    B("fd", 4.9, ys[["diag"]], 3.4, 0.95, "diagnose_site()\nreads 4_calibration", "fun"),
    B("fu", 4.9, ys[["unc"]], 3.4, 0.95, "input_uncertainty()\nreads 4_calibration", "fun"),
    B("fp", 4.9, ys[["post"]], 3.4, 0.95, "postprocess_site()\nreads 3_checks, 4_calibration", "fun"),
    B("o2", 8.4, ys[["rating"]], 2.8, 0.8, "2_rating/handoff.yml", "out"),
    B("o1", 8.4, ys[["rain"]], 2.8, 0.8, "1_rain/handoff.yml", "out"),
    B("o3", 8.4, ys[["checks"]], 2.8, 0.8, "3_checks/handoff.yml", "out"),
    B("o4", 8.4, ys[["cal"]], 2.8, 0.8, "4_calibration/", "out"),
    B("o5", 8.4, ys[["diag"]], 2.8, 0.8, "5_diagnostics/", "out"),
    B("o6", 8.4, ys[["unc"]], 2.8, 0.8, "6_uncertainty/", "out"),
    B("o7", 8.4, ys[["post"]], 2.8, 0.8, "7_postprocessing/", "out"))
  arrows <- data.frame(from = c("rating", "rain", "pp", "fr", "fn", "fc", "fk", "fd", "fu", "fp"),
                       to = c("fr", "fn", "fp", "o2", "o1", "o3", "o4", "o5", "o6", "o7"))
  direct <- data.frame(x = 2.4, y = ys[c("checks", "cal", "diag", "unc")],
                       xend = 3.2, yend = ys[c("checks", "cal", "diag", "unc")])
  diagram(boxes, arrows, c(0, 9.9), c(-0.8, 9.1), size = 3, file = file, width = 8, height = 7.2,
          direct = direct)
}

B <- function(id, x, y, w, h, label, kind) data.frame(id, x, y, w, h, label, kind)

# The four settings files and the groups of keys each holds (yaml-guide.md, section 5).
fig_files <- function(file) {
  boxes <- rbind(
    B("t1", 1.7, 9.1, 3.2, 0.8, "rating.yml\nread_rating_settings()", "fun"),
    B("g1", 1.7, 6.5, 3.2, 4.4, paste("files", "stage", "gaugings", "dry_weather", "candidate", sep = "\n"), "file"),
    B("t2", 5.3, 9.1, 3.2, 0.8, "rain.yml\nread_rain_settings()", "fun"),
    B("g2", 5.3, 6.5, 3.2, 4.4, paste("catchment", "files", "period", "rain_gauges", "averages", "long_term_average",
                                       "radar", "other_rain", "events", sep = "\n"), "file"),
    B("t3", 8.9, 9.1, 3.2, 0.8, "site.yml\nread_site_settings()", "fun"),
    B("g3", 8.9, 6.5, 3.2, 4.4, paste("site", "data", "windows (calibration,\nvalidation)", "run (effort,\ncalibration_mode)",
                                       "rain", "snow", "floods (thresholds)", "scoring", "comparison", "record", sep = "\n"), "file"),
    B("t4", 12.5, 9.1, 3.2, 0.8, "postproc.yml\nread_postproc_settings()", "fun"),
    B("g4", 12.5, 6.5, 3.2, 4.4, paste("scoring", "sets", "feh", "diagnostics", "proof_of_concept", sep = "\n"), "file"),
    B("m1", 1.7, 3.4, 3.2, 0.8, "2_rating", "out"),
    B("m2", 5.3, 3.4, 3.2, 0.8, "1_rain", "out"),
    B("m3", 8.9, 3.4, 3.2, 0.8, "3_checks to 6_uncertainty", "out"),
    B("m4", 12.5, 3.4, 3.2, 0.8, "7_postprocessing", "out"))
  arrows <- data.frame(from = c("g1", "g2", "g3", "g4"), to = c("m1", "m2", "m3", "m4"))
  diagram(boxes, arrows, c(0, 14.2), c(2.8, 9.6), size = 2.9, file = file, width = 9, height = 4.3)
}

# One interval of the model (04-pdm.qmd, "One model step").
fig_step <- function(file) {
  boxes <- rbind(
    B("rain", 2.0, 10.8, 3.2, 0.8, "Rain x fc", "file"),
    B("td", 2.0, 9.2, 3.2, 0.8, "Time delay td\n(rain queue)", "fun"),
    B("pet", 6.3, 9.2, 3.0, 0.8, "PET", "file"),
    B("soil", 4.0, 7.4, 6.6, 1.0, "Soil store (capacity distribution: cmax, b)\nevaporation met first, recharge takes the rest", "store"),
    B("ro", 1.7, 5.4, 3.0, 0.9, "Direct runoff\n(what the soil cannot hold)", "note"),
    B("rc", 6.3, 5.4, 3.0, 0.9, "Recharge\n(rule: standard, split, demand)", "note"),
    B("sur", 1.7, 3.5, 3.0, 0.9, "Surface store\ncascade k1, k2", "store"),
    B("gw", 6.3, 3.5, 3.0, 0.9, "Groundwater store\ncubic (kb), or linear, quadratic", "store"),
    B("q", 4.0, 1.6, 6.6, 0.9, "x area / 3.6, plus constant flow qc\nFlow in m3/s (not delayed)", "out"))
  arrows <- data.frame(from = c("rain", "td", "pet", "soil", "soil", "ro", "rc", "sur", "gw"),
                       to = c("td", "soil", "soil", "ro", "rc", "sur", "gw", "q", "q"))
  diagram(boxes, arrows, c(-0.4, 8.4), c(0.9, 11.4), size = 3, file = file, width = 7, height = 7.6)
}

# The search loop of calibrate_pdm() (04-calibration.qmd, Method 1).
fig_search <- function(file) {
  boxes <- rbind(
    B("in", 1.8, 5.6, 3.2, 1.3, "Inputs\nrain, PET, observed flow\nbounds, log scale, locked", "file"),
    B("u", 5.6, 5.6, 3.0, 1.3, "Unit box\neach parameter in [0, 1]\nlog parameters uniform in log", "note"),
    B("s", 9.4, 5.6, 3.6, 1.3, "Search\nlbfgsb, nelder_mead or dds\nbudget: control$maxit", "fun"),
    B("m", 8.7, 3.5, 2.6, 1.0, "Run the PDM\nwarm-up run, not scored", "store"),
    B("o", 9.4, 1.6, 3.6, 1.0, "Score\nobjective on the unmasked steps", "fun"),
    B("b", 2.0, 3.3, 3.4, 1.0, "A trial that fails to run\nscores 1e30", "note"),
    B("out", 4.0, 1.2, 4.4, 1.0, "Best parameters, objective,\nrun count (calibrate_pdm result)", "out"))
  arrows <- data.frame(from = c("in", "u", "s", "m"), to = c("u", "s", "m", "o"))
  direct <- data.frame(x = c(10.6, 8.0), y = c(2.1, 4.95), xend = c(10.6, 5.4), yend = c(4.95, 1.7),
                       dashed = c(FALSE, TRUE), label = c("", "after the budget"))
  diagram(boxes, arrows, c(0, 11.4), c(0.4, 6.6), size = 2.9, file = file, width = 8, height = 4.9,
          direct = direct)
}

# The five stages of calibrate_staged() (04-calibration.qmd, Method 5).
fig_stages <- function(file) {
  boxes <- rbind(
    B("s1", 1.6, 3, 2.8, 1.8, "1 Volume and\nbaseflow\nslow parameters\nlog_nse", "fun"),
    B("s2", 5.0, 3, 2.8, 1.8, "2 Fast response\nsurface and\ndistribution.b\nnse", "fun"),
    B("s3", 8.4, 3, 2.8, 1.8, "3 Polish\nall parameters,\nfull bounds\nnse", "fun"),
    B("s4", 11.8, 3, 2.8, 1.8, "4 Events\ntd and fast\nparameters\nevents, DDS", "gate"),
    B("s5", 15.2, 3, 2.8, 1.8, "5 Pareto\nchosen objectives\nPA-DDS, knee", "gate"),
    B("n4", 11.8, 0.7, 2.8, 0.7, "only if events = TRUE", "note"),
    B("n5", 15.2, 0.7, 2.8, 0.7, "only if pareto is set", "note"))
  arrows <- data.frame(from = c("s1", "s2", "s3", "s4"), to = c("s2", "s3", "s4", "s5"),
                       label = rep("starts where the last ended", 4))
  arrows$label <- ""
  diagram(boxes, arrows, c(0, 16.8), c(0, 4.4), size = 2.8, file = file, width = 9, height = 2.6)
}

# calibration_mode (yaml-guide.md, section 5.3).
fig_calmode <- function(file) {
  boxes <- rbind(
    B("cm", 6.4, 6.4, 3.6, 0.8, "calibration_mode", "gate"),
    B("a1", 1.8, 4.6, 3.2, 0.9, "auto\ncalibrate_site() searches", "fun"),
    B("a2", 1.8, 3.0, 3.2, 0.8, "Proposes the best as candidate", "store"),
    B("a3", 1.8, 1.5, 3.2, 0.8, "Validates it", "store"),
    B("m1", 6.4, 4.6, 3.2, 0.9, "manual\nregisters the data, stops", "fun"),
    B("m2", 6.4, 3.0, 3.2, 0.8, "calibration_app(): each\ntrial logged with reasoning", "store"),
    B("m3", 6.4, 1.5, 3.2, 0.8, "calibrate_site() again\nto validate", "store"),
    B("b1", 11.0, 4.6, 3.2, 0.9, "both\ncalibrate_site() searches", "fun"),
    B("b2", 11.0, 3.0, 3.2, 0.8, "calibration_app() refines\nthe candidate", "store"),
    B("log", 6.4, 0.2, 5.4, 0.6, "4_calibration/project: one log of every trial", "out"))
  arrows <- data.frame(from = c("cm", "cm", "cm", "a1", "a2", "m1", "m2", "b1", "b2", "a3", "m3"),
                       to = c("a1", "m1", "b1", "a2", "a3", "m2", "m3", "b2", "m3", "log", "log"))
  diagram(boxes, arrows, c(0, 12.8), c(-0.2, 7), size = 2.9, file = file, width = 8, height = 4.8)
}
