# ============================================================ #
# Tool:         print_parts
# Description:  How the model, its parts, its states and its fitted distributions print
# Flode Module: reach.hydro
# Author:       Forecasting and Warning Team
# Created:      2026-12-28
# Tier:         1
# Inputs:       The package's S7 components, and the S3 parameter sets of feh_lmoments.R
# Outputs:      Text on the console; each method returns its object, invisibly
# Dependencies: S7
# ============================================================ #

# Printing says what a thing is and gives its numbers with their units. It works nothing out that
# the object does not hold, except a store's mean capacity, which is Moore's Smax.

# Numbers for reading, not for copying back: four significant figures.
.show <- function(x, unit = "") {
  text <- trimws(vapply(as.numeric(x), format, "", digits = 4, big.mark = ","))
  paste0(paste(text, collapse = ", "), if (nzchar(unit)) paste0(" ", unit))
}

# Names on the left and values on the right, under a title.
.cat_values <- function(title, values) {
  cat(title, "\n", sep = "")
  if (length(values)) cat(paste0("  ", format(names(values)), "  ", values, "\n"), sep = "")
}

# A part in words: `name`, and its parameters as text, named.
.part <- function(name, ...) list(name = name, values = c(...))

.part_text <- S7::new_generic(".part_text", "x")

S7::method(.part_text, FlodeParetoCapacity) <- function(x) {
  .part("Pareto", cmin = .show(x@cmin, "mm"), cmax = .show(x@cmax, "mm"), b = .show(x@b))
}

S7::method(.part_text, FlodeRectangularCapacity) <- function(x) {
  .part("Rectangular", cmin = .show(x@cmin, "mm"), cmax = .show(x@cmax, "mm"))
}

S7::method(.part_text, FlodeTriangularCapacity) <- function(x) {
  .part("Triangular", cmin = .show(x@cmin, "mm"), cmax = .show(x@cmax, "mm"))
}

S7::method(.part_text, FlodeExponentialCapacity) <- function(x) {
  .part("Exponential", mean = .show(x@mean, "mm"))
}

S7::method(.part_text, FlodeLognormalCapacity) <- function(x) {
  .part("Lognormal", meanlog = .show(x@meanlog), sdlog = .show(x@sdlog))
}

S7::method(.part_text, FlodeStandardRecharge) <- function(x) {
  .part("Standard", kg = .show(x@kg, "h mm^(bg-1)"), bg = .show(x@bg), st = .show(x@st, "mm"))
}

S7::method(.part_text, FlodeDemandRecharge) <- function(x) {
  .part("Demand", alpha = .show(x@alpha), beta = .show(x@beta), qsat = .show(x@qsat, "mm/h"))
}

S7::method(.part_text, FlodeSplitRecharge) <- function(x) {
  .part("Split", alpha = .show(x@alpha))
}

S7::method(.part_text, FlodeUnrestrictedSplitRecharge) <- function(x) {
  .part("Unrestricted split", alpha = .show(x@alpha), beta = .show(x@beta))
}

S7::method(.part_text, FlodePowerRouting) <- function(x) {
  shape <- match(x@m, 1:3)
  name <- if (is.na(shape)) "Power" else c("Linear", "Quadratic", "Cubic")[shape]
  .part(paste(name, "store"), k = .show(x@k, "mm^(1-m)/h"), m = .show(x@m), solver = x@solver)
}

S7::method(.part_text, FlodeCascadeRouting) <- function(x) {
  .part("Two linear stores", k1 = .show(x@k1, "h"), k2 = .show(x@k2, "h"))
}

S7::method(.part_text, FlodeExponentialRouting) <- function(x) {
  .part("Exponential store", a = .show(x@a, "per mm"), gamma = .show(x@gamma))
}

S7::method(.part_text, FlodeExtendedGroundwater) <- function(x) {
  store <- .part_text(x@store)
  .part(paste0(store$name, ", extended"), store$values,
        ku = if (is.finite(x@ku)) .show(x@ku, "h") else "no underflow",
        dbu = .show(x@dbu, "mm"), alpha_b = .show(x@alpha_b), ca = .show(x@ca, "mm/h"),
        fa = .show(x@fa), smax_b = .show(x@smax_b, "mm"), ys = .show(x@ys, "m per mm"),
        hw = .show(x@hw, "m"))
}

# A part on one line, for the model's own listing.
.part_line <- function(x) {
  text <- .part_text(x)
  paste0(text$name, ": ", paste(names(text$values), text$values, collapse = ", "))
}

.print_part <- function(x, title, extra = NULL) {
  text <- .part_text(x)
  .cat_values(paste0(title, ": ", text$name), c(text$values, extra))
  invisible(x)
}

S7::method(.s7_print, FlodeCapacityDistribution) <- function(x, ...) {
  .print_part(x, "Soil store capacity", c("mean capacity" = .show(capacity_mean(x), "mm")))
}

S7::method(.s7_print, FlodeRecharge) <- function(x, ...) .print_part(x, "Recharge")

S7::method(.s7_print, FlodeRouting) <- function(x, ...) .print_part(x, "Routing")

S7::method(.s7_print, FlodePdmModel) <- function(x, ...) {
  soil <- paste0(.part_line(x@distribution), " (mean ",
                 .show(capacity_mean(x@distribution), "mm"), ")")
  .cat_values(paste0("PDM model, ", .show(x@area_km2, "km2"), ", ", .show(x@dt, "h"), " steps"),
              c("soil store" = soil, recharge = .part_line(x@recharge),
                surface = .part_line(x@surface), groundwater = .part_line(x@groundwater),
                be = .show(x@be), fc = .show(x@fc), td = .show(x@td, "h"),
                qc = .show(x@qc, "m3/s")))
  invisible(x)
}

S7::method(.s7_print, FlodePdmState) <- function(x, ...) {
  waiting <- sum(x@delay_surface) + sum(x@delay_groundwater)
  .cat_values(paste("PDM state after", .show(x@step), if (x@step == 1) "step" else "steps"),
              c(soil = .show(x@soil, "mm"), surface = .show(x@surface, "mm"),
                groundwater = .show(x@groundwater, "mm"),
                if (waiting > 0) c("in the delay" = .show(waiting, "mm"))))
  invisible(x)
}

# The names of a list of zones, or their numbers where it has none.
.zone_names <- function(zones) {
  if (is.null(names(zones))) paste("zone", seq_along(zones)) else names(zones)
}

S7::method(.s7_print, FlodeMultiZoneModel) <- function(x, ...) {
  zones <- vapply(x@zones, function(z) {
    paste0(.show(z@area_km2, "km2"), "; ", .part_line(z@distribution))
  }, "")
  names(zones) <- .zone_names(x@zones)
  .cat_values(paste0("PDM model of ", length(zones), " zones, ", .show(x@area_km2, "km2"), ", ",
                     .show(x@dt, "h"), " steps"), zones)
  cat("  One zone in full: x@zones[[1]]\n")
  invisible(x)
}

S7::method(.s7_print, FlodeMultiZoneState) <- function(x, ...) {
  zones <- vapply(x@states, function(s) {
    paste0("soil ", .show(s@soil, "mm"), "; surface ", .show(s@surface, "mm"), "; groundwater ",
           .show(s@groundwater, "mm"))
  }, "")
  names(zones) <- .zone_names(x@states)
  .cat_values(paste("PDM state of", length(zones), "zones"), zones)
  invisible(x)
}

S7::method(.s7_print, FlodePackModel) <- function(x, ...) {
  .cat_values(paste("Snow model,", if (x@areal_depletion) {
    "cover shrinks as the pack melts"
  } else {
    "full cover while there is snow"
  }), c(precipitation_factor = .show(x@precipitation_factor),
        melt_factor_mmh_c = .show(x@melt_factor_mmh_c, "mm/h per C"),
        lower_rate_h = .show(x@lower_rate_h, "per h"),
        upper_rate_h = .show(x@upper_rate_h, "per h"),
        retention_fraction = .show(x@retention_fraction),
        adc_alpha = .show(x@adc_alpha), adc_depth_mm = .show(x@adc_depth_mm, "mm"),
        melt_threshold_c = .show(x@melt_threshold_c, "C"),
        snow_threshold_c = .show(x@snow_threshold_c, "C"),
        drain_threshold_c = .show(x@drain_threshold_c, "C"),
        max_step_min = .show(x@max_step_min, "min")))
  invisible(x)
}

S7::method(.s7_print, FlodePackState) <- function(x, ...) {
  .cat_values(paste("Snow pack,", .show(x@dry_mm + x@wet_mm, "mm of water")),
              c(dry = .show(x@dry_mm, "mm"), wet = .show(x@wet_mm, "mm"),
                "fresh snow" = .show(x@fresh_mm, "mm"),
                "before the fresh snow" = paste0(.show(x@anchor_mm, "mm"), ", cover ",
                                                 .show(x@anchor_fraction))))
  invisible(x)
}

S7::method(.s7_print, FlodeStateUpdater) <- function(x, ...) {
  .cat_values(paste("State correction:", gsub("_", " ", x@scheme)),
              c(gb = .show(x@gb), gs = .show(x@gs), gg = .show(x@gg, "h"),
                if (x@scheme == "super_proportional") {
                  c(beta1 = .show(x@beta1), beta2 = .show(x@beta2))
                },
                soil_proportional = if (x@soil_proportional) "yes" else "no"))
  invisible(x)
}

S7::method(.s7_print, FlodeErrorUpdater) <- function(x, ...) {
  .cat_values(sprintf("Error correction: ARMA(%d, %d), %s errors", length(x@ar), length(x@ma),
                      x@scale),
              c(if (length(x@ar)) c(ar = .show(x@ar)), if (length(x@ma)) c(ma = .show(x@ma)),
                if (x@scale == "log") c(offset = .show(x@offset, "m3/s"))))
  invisible(x)
}

# ---- fitted distributions (feh_lmoments.R) ---------------------------------------------------

.print_params <- function(x, name) {
  .cat_values(paste(name, "parameters"), vapply(unclass(x), .show, ""))
  invisible(x)
}

#' @export
print.GloParams <- function(x, ...) .print_params(x, "Generalised logistic")

#' @export
print.GevParams <- function(x, ...) .print_params(x, "Generalised extreme value")

#' @export
print.GumbelParams <- function(x, ...) .print_params(x, "Gumbel")

#' @export
print.GnoParams <- function(x, ...) .print_params(x, "Generalised normal")

#' @export
print.Pe3Params <- function(x, ...) .print_params(x, "Pearson type III")

#' @export
print.GpaParams <- function(x, ...) .print_params(x, "Generalised Pareto")

#' @export
print.KapParams <- function(x, ...) .print_params(x, "Kappa")

# ---- working objects -------------------------------------------------------------------------

#' @export
print.flood_catalogue <- function(x, ...) {
  scored <- sum(x$table$quality_status == "ok")
  cat(sprintf("Flood catalogue: %d events, %d scored\n", nrow(x$table), scored))
  invisible(x)
}

#' @export
print.pdm_complexes <- function(x, ...) {
  cat(sprintf("Response complexes: %d, from %d candidate peaks\n", length(x$groups),
              nrow(x$cand)))
  invisible(x)
}
