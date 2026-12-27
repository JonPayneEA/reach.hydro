# ============================================================ #
# Tool:         calib_check_plots
# Description:  Two views for the checks report that put the water balance in time: the Budyko
#               plot with each water year named, and each flood's runoff ratio against its date
# Flode Module: standalone; target reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-12-17
# Tier:         1
# Inputs:       water_balance()'s years table; find_events()'s table
# Outputs:      PNG files, and one line of trend for the report
# Dependencies: graphics, grDevices, stats
# ============================================================ #

# Each complete water year on the Budyko plot, named, so a year that breaks the limits can be
# found. A year above the energy limit (loss over rain above aridity) has more rain lost than
# potential evaporation allows: rain too high, flow too low, or water going into storage.
.calib_budyko_years <- function(path, years) {
  y <- years[years$flags != "incomplete" & is.finite(years$aridity) &
               is.finite(years$runoff_ratio), , drop = FALSE]
  loss <- 1 - y$runoff_ratio
  over <- loss > pmin(y$aridity, 1) + 1e-9
  top <- max(1.2, y$aridity * 1.1)
  a <- seq(0, top, length.out = 100)
  .calib_png(path, function() {
    graphics::par(mar = c(4.5, 4.5, 3, 1))
    graphics::plot(NA, xlim = c(0, top), ylim = c(0, max(1.1, loss * 1.05)),
                   xlab = "Potential evaporation / rain (aridity)",
                   ylab = "Loss / rain (1 - runoff ratio)",
                   main = "Each water year against the Budyko limits")
    graphics::lines(c(0, 1, top), c(0, 1, 1), lty = 2, col = "grey40")
    graphics::lines(a, fu_curve(a), col = "grey40", lwd = 1.2)
    graphics::points(y$aridity, loss, pch = 19, col = ifelse(over, "#E3A51C", "#1B6F80"))
    graphics::text(y$aridity, loss, labels = y$period, pos = 3, cex = 0.7,
                   col = ifelse(over, "#9A6A00", "grey25"))
    graphics::legend("bottomright", bty = "n", cex = 0.8,
                     legend = c("Energy and water limits", "Fu's curve, a typical catchment",
                                "Water year", "Water year above the energy limit"),
                     lty = c(2, 1, NA, NA), pch = c(NA, NA, 19, 19),
                     col = c("grey40", "grey40", "#1B6F80", "#E3A51C"))
  })
  invisible(y$period[over])
}

# Each flood's runoff ratio at its date: the floods used, the floods set aside, and the median of
# the used floods of at least `min_rain_mm` each complete water year. Small floods are left out of the
# median because the event separation has a minimum rise, which lifts their ratio. Returns the
# Kendall trend of the yearly medians and the Theil-Sen change per decade (NA with fewer than
# five years).
.calib_ratio_by_date <- function(path, events, min_rain_mm = 5) {
  ok <- is.finite(events$runoff_ratio) & events$rain_mm > 0
  e <- events[ok, , drop = FALSE]
  time <- as.POSIXct(e$rain_start_time, tz = "UTC")
  use <- if ("use" %in% names(e)) e$use else rep(TRUE, nrow(e))
  big <- use & e$rain_mm >= min_rain_mm
  # Water years (October to September): the ratio is seasonal, so a part year would lean the
  # median. The first and last years of the record are the ones likely to be part years.
  year <- reach.utils::record_water_year(time)
  span <- range(year)
  med <- tapply(e$runoff_ratio[big], year[big], stats::median)
  n <- tapply(e$runoff_ratio[big], year[big], length)
  med <- med[n >= 3 & as.integer(names(n)) > span[1] & as.integer(names(n)) < span[2]]
  .calib_png(path, function() {
    graphics::par(mar = c(4.5, 4.5, 3, 1))
    top <- max(1.1, stats::quantile(e$runoff_ratio, 0.99, na.rm = TRUE))
    graphics::plot(time, pmin(e$runoff_ratio, top), pch = ifelse(use, 19, 1), cex = 0.6,
                   col = ifelse(use, "#1B6F8080", "#E3A51C"), ylim = c(0, top * 1.15),
                   xlab = "Date of the rain", ylab = "Event runoff ratio (quick flow / rain)",
                   main = "Each flood's runoff ratio through the record")
    graphics::abline(h = 1, lty = 2, col = "grey40")
    if (length(med)) {
      # Each median is drawn at the middle of its water year, 1 April of the year it ends in.
      middle <- as.POSIXct(paste0(as.integer(names(med)) + 1L, "-04-01"), tz = "UTC")
      graphics::lines(middle, med, lwd = 2,
                      col = "#B03A2E", type = "b", pch = 15)
    }
    graphics::legend("topright", bty = "n", cex = 0.8,
                     legend = c("Flood used", "Flood set aside",
                                sprintf("Water-year median, floods of %g mm or more", min_rain_mm)),
                     pch = c(19, 1, 15), lty = c(NA, NA, 1),
                     col = c("#1B6F80", "#E3A51C", "#B03A2E"))
  })
  if (length(med) < 5) return(NA_real_)
  test <- suppressWarnings(stats::cor.test(as.integer(names(med)), as.numeric(med),
                                           method = "kendall", exact = FALSE))
  # The Theil-Sen slope of the yearly medians, as a share of their median per decade.
  yr <- as.integer(names(med))
  pairs <- utils::combn(length(med), 2)
  slope <- stats::median((med[pairs[2, ]] - med[pairs[1, ]]) / (yr[pairs[2, ]] - yr[pairs[1, ]]))
  c(tau = unname(test$estimate), p = test$p.value, years = length(med),
    per_decade_pct = 100 * 10 * unname(slope) / stats::median(med))
}
