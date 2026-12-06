# ============================================================ #
# Tool:         feh_urban
# Description:  The urban adjustment of the FEH (Volume 3, Chapter 18): the urban adjustment
#               factor for QMED, its use on a rural QMED estimate, and the adjustment of the
#               growth curve. The 1999 form only. Every coefficient is read from a verified file
# Flode Module: reach.hydro
# Author:       Forecasting and Warning Team
# Created:      2026-12-06
# Tier:         1
# Inputs:       URBEXT and SPRHOST; a rural QMED estimate; a rural growth curve
# Outputs:      Adjustment factors, a FloodEstimate, adjusted growth factors
# Dependencies: yaml
# ============================================================ #

.urban_generation <- function(generation) {
  .check(is.character(generation) && length(generation) == 1L, "generation must be one name")
  if (!generation %in% c("1999", "2025")) {
    stop("Not implemented: the urban adjustment for generation '", generation, "'. Only '1999' ",
         "(FEH Volume 3, Chapter 18) and '2025' are verified. The update to URBEXT2000 (Bayliss ",
         "et al., 2006) needs its source document.", call. = FALSE)
  }
  invisible(generation)
}

#' Urban adjustment factor
#'
#' The factor by which urbanisation raises QMED, from the FEH Volume 3 (1999), equations 18.1 and
#' 18.2:
#' \deqn{\mathrm{UAF} = (1 + \mathrm{URBEXT})^{0.83}\,\mathrm{PRUAF}, \quad
#' \mathrm{PRUAF} = 1 + 0.615\,\mathrm{URBEXT}\,(70/\mathrm{SPRHOST} - 1)}
#' `URBEXT` must be the urban extent at the date the estimate is for, which is not the value on the
#' FEH CD-ROM unless that date is the CD-ROM's. The package does not bring `URBEXT` forward or
#' back. Volume 3 does this with an inverse-tangent model of urban growth, which is not
#' implemented.
#'
#' The model was calibrated on 115 catchments with `URBEXT` of 0.05 or more. It is not verified
#' here for the update that uses `URBEXT2000` (Bayliss et al., 2006), and asking for it is an
#' error.
#'
#' With `generation = "2025"` the factor is the recalibrated one of the FEH 2025 statistical method
#' update (UKCEH, 2025, section 5.1 and Table 5), which uses `URBEXT2015` and `BFIHOST19SCALED`
#' and applies to every catchment, not only to urban ones:
#' \deqn{\mathrm{UAF} = (1 + 0.3\,\mathrm{URBEXT2015})^{1.8838}
#' \left(1 + 0.3\,\mathrm{URBEXT2015}\left(\frac{\mathrm{PRIMP}}
#' {67.0674 - 63.82\,\mathrm{BFIHOST19SCALED}} - 1\right)\right)^{3.52}}
#' with `PRIMP` 70, capped at 10 as the report says WINFAP 5.3 does. It is a different quantity
#' from the 1999 factor, and the two are not interchangeable.
#'
#' @param urbext Urban extent, a proportion from 0 to 1. `URBEXT2015` for the 2025 generation.
#' @param sprhost Standard percentage runoff from HOST soils, in per cent, above 0 and up to 100.
#'   For `"1999"` only.
#' @param generation `"1999"` or `"2025"`. Any other generation is not implemented.
#' @param bfihost `BFIHOST19SCALED`, from 0 to 1. For `"2025"` only.
#' @param primp The percentage runoff of impervious surfaces. For `"2025"` only. The report
#'   recommends 70.
#' @return A numeric vector of factors, one per site.
#' @examples
#' # Example 9.1 of the FEH Volume 3: the Tawd at Skelmersdale
#' urban_adjustment_factor(urbext = 0.175, sprhost = 23.2)
#' @export
urban_adjustment_factor <- function(urbext, sprhost = NULL, generation = "1999", bfihost = NULL,
                                    primp = 70) {
  .urban_generation(generation)
  .check(is.numeric(urbext) && length(urbext) >= 1L && !anyNA(urbext) &&
           all(urbext >= 0 & urbext <= 1), "urbext must be proportions from 0 to 1")
  if (generation == "2025") return(.uaf_2025(urbext, bfihost, primp)$uaf)
  .check(!is.null(sprhost), "sprhost is needed for the 1999 adjustment")
  .check(is.numeric(sprhost) && !anyNA(sprhost) && all(sprhost > 0 & sprhost <= 100),
         "sprhost must be percentages above 0 and up to 100")
  .check(length(sprhost) == length(urbext) || length(sprhost) == 1L || length(urbext) == 1L,
         "urbext and sprhost must be the same length, or one of them a single value")
  v <- .feh_coef("urban_adjustment_1999")$values
  pruaf <- 1 + v$pruaf_slope * urbext * (v$sprhost_reference / sprhost - 1)
  (1 + urbext)^v$urbext_exponent * pruaf
}

# The 2025 factor (section 5.1, Table 5): the uncapped value, and the value capped at 10.
.uaf_2025 <- function(urbext, bfihost, primp) {
  .check(is.numeric(bfihost) && length(bfihost) >= 1L && !anyNA(bfihost) &&
           all(bfihost >= 0 & bfihost <= 1),
         "bfihost (BFIHOST19SCALED) is needed for the 2025 adjustment, from 0 to 1")
  .check(is.numeric(primp) && length(primp) == 1L && is.finite(primp) && primp > 0,
         "primp must be one positive number")
  .check(length(bfihost) == length(urbext) || length(bfihost) == 1L || length(urbext) == 1L,
         "urbext and bfihost must be the same length, or one of them a single value")
  v <- .feh_coef("urban_adjustment_2025")$values
  scaled <- v$urbext_scale * urbext
  second <- 1 + scaled * (primp / (v$sprhost_intercept - v$sprhost_slope * bfihost) - 1)
  raw <- (1 + scaled)^v$first_exponent * second^v$second_exponent
  list(raw = raw, uaf = pmin(raw, v$uaf_cap), cap = v$uaf_cap)
}

#' Urban adjustment of QMED
#'
#' Scales a rural QMED estimate by the urban adjustment factor (FEH Volume 3, equation 18.3). The
#' result carries no interval. Volume 3 gives no uncertainty for the factor, so scaling the rural
#' interval would understate it.
#'
#' The factor was calibrated against QMED from the 1999 catchment-descriptor equation. Applying it
#' to a 2008 estimate from [qmed_cds()] mixes generations, and the provenance says so.
#'
#' @param qmed_rural A one-site QMED estimate from [qmed_cds()] or [qmed_donor_adjust()]. It must
#'   be the as-rural value.
#' @param urbext,sprhost,bfihost,primp See [urban_adjustment_factor()].
#' @param generation `"1999"` or `"2025"`. For `"2025"` give `bfihost` (`BFIHOST19SCALED`) and
#'   `urbext` (`URBEXT2015`) and leave `sprhost` out. The 2025 report applies the adjustment to
#'   every catchment, including essentially rural ones, and it is applied to a donor-adjusted
#'   estimate: donor transfer and urbanisation give the same result in either order.
#' @return A [flood_estimate()] for the urban QMED, in m3/s, without an interval.
#' @examples
#' rural <- flood_estimate("QMED", 4.45, "m3/s", feh_provenance("example", "example"))
#' qmed_urban(rural, urbext = 0.175, sprhost = 23.2)
#' @export
qmed_urban <- function(qmed_rural, urbext, sprhost = NULL, generation = "1999", bfihost = NULL,
                       primp = 70) {
  .check(S7::S7_inherits(qmed_rural, FloodEstimate) && length(qmed_rural@value) == 1L &&
           identical(qmed_rural@quantity, "QMED"), "qmed_rural must be one QMED estimate")
  .urban_generation(generation)
  if (generation == "2025") return(.qmed_urban_2025(qmed_rural, urbext, bfihost, primp))
  .check(length(urbext) == 1L && length(sprhost) == 1L, "give one urbext and one sprhost")
  uaf <- urban_adjustment_factor(urbext, sprhost, generation)
  co <- .feh_coef("urban_adjustment_1999")
  p <- feh_provenance("QMED urban adjustment", "FEH 1999 (Volume 3, Chapter 18)",
                      inputs = list(qmed_rural = qmed_rural@value, urbext = urbext,
                                    sprhost = sprhost),
                      sources = unique(c(qmed_rural@provenance$sources, co$id)))
  p <- feh_step(p, "factor", "UAF = (1 + URBEXT)^0.83 PRUAF (equations 18.1 and 18.2)", value = uaf)
  p <- feh_step(p, "scaling", "QMED = UAF x as-rural QMED (equation 18.3)",
                value = qmed_rural@value * uaf)
  if (urbext < co$values$urban_urbext_min) {
    p <- feh_warning(p, paste0("URBEXT is below ", co$values$urban_urbext_min, ", the level at ",
                               "which the FEH calls a catchment urbanised."))
  } else if (urbext < co$values$calibration_urbext_min) {
    p <- feh_warning(p, paste0("URBEXT is below ", co$values$calibration_urbext_min, ", the ",
                               "least urban catchment the model was calibrated on."))
  }
  if (any(grepl("2008", qmed_rural@provenance$generation, fixed = TRUE))) {
    p <- feh_warning(p, paste0("The factor was calibrated against the 1999 rural QMED equation, ",
                               "and the rural estimate is from the 2008 equation."))
  }
  p <- feh_warning(p, paste0("URBEXT is used as given. It must be the urban extent at the date ",
                             "the estimate is for."))
  p <- feh_warning(p, "No interval is given: Volume 3 gives no uncertainty for the factor.")
  flood_estimate("QMED", qmed_rural@value * uaf, "m3/s", p)
}

.qmed_urban_2025 <- function(qmed_rural, urbext, bfihost, primp) {
  .check(length(urbext) == 1L && length(bfihost) == 1L,
         "give one urbext (URBEXT2015) and one bfihost (BFIHOST19SCALED)")
  .check(is.numeric(urbext) && is.finite(urbext) && urbext >= 0 && urbext <= 1,
         "urbext must be a proportion from 0 to 1")
  f <- .uaf_2025(urbext, bfihost, primp)
  co <- .feh_coef("urban_adjustment_2025")
  p <- feh_provenance("QMED urban adjustment", "FEH 2025 (UKCEH, 2025)",
                      inputs = list(qmed_rural = qmed_rural@value, urbext = urbext,
                                    bfihost = bfihost, primp = primp),
                      sources = unique(c(qmed_rural@provenance$sources, co$id)))
  p <- feh_step(p, "factor", "UAF of section 5.1 and Table 5, capped at 10", value = f$uaf)
  p <- feh_step(p, "scaling", "QMED = UAF x as-rural QMED", value = qmed_rural@value * f$uaf)
  if (f$raw > f$cap) {
    p <- feh_warning(p, paste0("The factor, ", format(f$raw, digits = 4), ", is above the cap of ",
                               f$cap, ", and the cap is applied (section 5.1)."))
  }
  if (!any(grepl("2025", qmed_rural@provenance$generation, fixed = TRUE))) {
    p <- feh_warning(p, paste0("The factor was calibrated against the 2025 rural QMED equation, ",
                               "and the rural estimate is not from it."))
  }
  p <- feh_warning(p, paste0("The factor's own uncertainty is difficult to determine (section ",
                             "13.1), so no interval is given."))
  flood_estimate("QMED", qmed_rural@value * f$uaf, "m3/s", p)
}

#' Urban adjustment of the growth curve
#'
#' Adjusts as-rural growth factors for urbanisation (FEH Volume 3, equation 18.4):
#' \deqn{x_T = \mathrm{UAF}^{-(\ln T - \ln 2)/(\ln 1000 - \ln 2)}\,x^{rural}_T}
#' At `T = 2` the factor is 1, so the growth curve still passes through 1. At `T = 1000` it is
#' `1 / UAF`, so the urban effect on the 1000-year flood vanishes. Volume 3 says the procedure
#' is intended for return periods of 2 to 200 years and must not be used outside 2 to 1000, and
#' this function refuses return periods outside that range.
#'
#' @param growth_rural As-rural growth factors.
#' @param return_period Return periods in years, 2 to 1000, the same length as `growth_rural` or
#'   one value.
#' @param uaf One urban adjustment factor from [urban_adjustment_factor()].
#' @return The urban growth factors.
#' @examples
#' # Example 9.1: the rural 50-year growth factor of 2.92 becomes 2.46
#' uaf <- urban_adjustment_factor(0.175, 23.2)
#' urban_adjust_growth(2.92, 50, uaf)
#' @export
urban_adjust_growth <- function(growth_rural, return_period, uaf) {
  .check(is.numeric(growth_rural) && !anyNA(growth_rural) && length(growth_rural) >= 1L &&
           all(growth_rural > 0), "growth_rural must be positive numbers")
  .check(is.numeric(uaf) && length(uaf) == 1L && is.finite(uaf) && uaf > 0,
         "uaf must be one positive number")
  .check(is.numeric(return_period) && !anyNA(return_period) &&
           (length(return_period) == length(growth_rural) || length(return_period) == 1L),
         "return_period must be one value or the same length as growth_rural")
  v <- .feh_coef("urban_adjustment_1999")$values
  if (any(return_period < v$t_min | return_period > v$t_max)) {
    stop("The urban adjustment is defined for return periods of ", v$t_min, " to ", v$t_max,
         " years only (FEH Volume 3, section 18.1.3).", call. = FALSE)
  }
  exponent <- -(log(return_period) - log(v$t_min)) / (log(v$t_max) - log(v$t_min))
  uaf^exponent * growth_rural
}
