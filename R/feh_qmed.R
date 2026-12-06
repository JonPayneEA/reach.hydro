# ============================================================ #
# Tool:         feh_qmed
# Description:  QMED from catchment descriptors for rural catchments, and the donor adjustment,
#               using the 2008 FEH statistical procedures update (Science Report SC050050). Every
#               coefficient is read from a verified file in inst/feh
# Flode Module: reach.hydro
# Author:       Forecasting and Warning Team
# Created:      2026-12-06
# Tier:         1
# Inputs:       Catchment descriptors; for the adjustment, a donor's observed and modelled QMED
# Outputs:      FloodEstimate objects with intervals and provenance
# Dependencies: yaml
# ============================================================ #

# The report gives intervals only at 68 and 95 per cent, as QMED divided and multiplied by the
# factorial standard error raised to the power 1 and 2 (section 4.6.2). Other levels are not given
# there, so they are refused and not interpolated.
.qmed_levels <- c("0.68" = 1, "0.95" = 2)

.qmed_site_table <- function(cds) {
  need <- c("AREA", "SAAR", "FARL", "BFIHOST")
  if (S7::S7_inherits(cds, CatchmentDescriptors)) {
    tab <- as.data.frame(as.list(cds@values))
    id <- if (is.null(cds@site$id)) NA_character_ else cds@site$id
  } else if (is.data.frame(cds)) {
    .check(nrow(cds) >= 1L, "cds has no rows")
    tab <- cds
    names(tab) <- .cd_normalise(names(tab))
    id <- if ("ID" %in% names(tab)) as.character(tab$ID) else rep(NA_character_, nrow(tab))
  } else {
    stop("cds must be a catchment_descriptors() object, or a data frame with one row per site",
         call. = FALSE)
  }
  absent <- setdiff(need, names(tab))
  if (length(absent)) {
    stop("QMED from catchment descriptors needs ", paste(need, collapse = ", "),
         ". Missing: ", paste(absent, collapse = ", "), ".", call. = FALSE)
  }
  catalogue <- .cd_catalogue()
  problems <- character(0)
  for (i in seq_len(nrow(tab))) {
    p <- .cd_range_problems(unlist(tab[i, need], use.names = TRUE), catalogue)
    if (length(p)) problems <- c(problems, paste0("Site ", i, ": ", p))
  }
  .stop_with_problems(problems, "The catchment descriptors are not valid for QMED.")
  # FARL must be above zero for its logarithm.
  .check(all(tab$FARL > 0), "FARL must be above zero")
  list(tab = tab, id = id)
}

#' QMED from catchment descriptors
#'
#' Estimates the median annual maximum flood, QMED, at an ungauged site from four catchment
#' descriptors, using the equation of the 2008 update to the FEH statistical procedures (Science
#' Report SC050050, equation 4.13):
#' \deqn{\ln \mathrm{QMED} = 2.1170 + 0.8510 \ln \mathrm{AREA} - 1.8734 (1000/\mathrm{SAAR}) +
#' 3.4451 \ln \mathrm{FARL} - 3.0800\, \mathrm{BFIHOST}^2}
#' The equation is for rural catchments. Above `URBEXT2000` of 0.030 the estimate carries a
#' warning, because the urban adjustment is not implemented yet. The coefficients are read from
#' a file in `inst/feh` that names the source and the worked example they reproduce. See
#' [feh_sources()].
#'
#' The interval is QMED divided and multiplied by the factorial standard error raised to the
#' power 1 for 68 per cent and 2 for 95 per cent, as the report defines them (section 4.6.2). The
#' factorial standard error is 1.431.
#'
#' @param cds A [catchment_descriptors()] object, or a data frame with one row per site and the
#'   columns `AREA`, `SAAR`, `FARL` and `BFIHOST`.
#' @param level The interval level, `0.68` or `0.95`. Other levels are not given in the report and
#'   are refused.
#' @param generation The method generation. Only `"2008"` is implemented. The original FEH
#'   equation (1999) is not, because its coefficients are not verified here.
#' @return A [flood_estimate()] with the QMED in m3/s, its interval and its provenance.
#' @examples
#' cds <- catchment_descriptors(AREA = 150.95, SAAR = 578, FARL = 0.994, BFIHOST = 0.496)
#' qmed_cds(cds)
#' @export
qmed_cds <- function(cds, level = 0.95, generation = "2008") {
  .check(is.character(generation) && length(generation) == 1L, "generation must be one name")
  if (generation != "2008") {
    stop("Not implemented: QMED from catchment descriptors for generation '", generation,
         "'. Only '2008' is verified against its source.", call. = FALSE)
  }
  k <- unname(.qmed_levels[as.character(level)])
  if (length(level) != 1L || is.na(k)) {
    stop("Not implemented: the 2008 report gives intervals at levels 0.68 and 0.95 only.",
         call. = FALSE)
  }
  co <- .feh_coef("qmed_cds_2008")
  v <- co$values
  site <- .qmed_site_table(cds)
  t <- site$tab
  ln_q <- v$intercept + v$area * log(t$AREA) + v$saar_inverse * (1000 / t$SAAR) +
    v$farl * log(t$FARL) + v$bfihost_sq * t$BFIHOST^2
  q <- exp(ln_q)
  fse <- exp(sqrt(v$sigma2_eta))
  inputs <- list(AREA = t$AREA, SAAR = t$SAAR, FARL = t$FARL, BFIHOST = t$BFIHOST)
  p <- feh_provenance("QMED from catchment descriptors, rural", "FEH 2008 (SC050050)",
                      inputs = inputs, sources = co$id)
  p <- feh_step(p, "regression", paste0("Equation 4.13 of ", co$source$citation), value = q)
  p <- feh_step(p, "interval", paste0("QMED divided and multiplied by the factorial standard ",
                                      "error ", format(fse, digits = 4), " to the power ", k,
                                      " (section 4.6.2)"), value = fse^k)
  urbext <- if ("URBEXT2000" %in% names(t)) t$URBEXT2000 else rep(NA_real_, nrow(t))
  limit <- v$rural_urbext2000_max
  if (any(urbext > limit, na.rm = TRUE)) {
    p <- feh_warning(p, paste0("URBEXT2000 is above ", limit, " at ",
                               sum(urbext > limit, na.rm = TRUE), " site(s). The equation is for ",
                               "rural catchments and the urban adjustment is not implemented."))
  }
  if (all(is.na(urbext))) {
    p <- feh_warning(p, paste0("URBEXT2000 was not given, so the catchment was not checked ",
                               "against the rural limit of ", limit, "."))
  }
  flood_estimate("QMED", q, "m3/s", p, lower = q / fse^k, upper = q * fse^k, level = level)
}

# The model error correlation between two sites a distance d km apart (equation 4.15).
.qmed_error_correlation <- function(d, values) {
  values$weight_1 * exp(-values$rate_1 * d) + (1 - values$weight_1) * exp(-values$rate_2 * d)
}

#' Donor adjustment of QMED
#'
#' Adjusts a catchment-descriptor estimate of QMED at a subject site using a gauged donor site,
#' by the 2008 scheme (Science Report SC050050, equations 5.2 and 8.2):
#' \deqn{\mathrm{QMED}_{s,adj} = \mathrm{QMED}_{s,cds}
#' \left(\mathrm{QMED}_{g,obs} / \mathrm{QMED}_{g,cds}\right)^a}
#' with \eqn{a = 0.4598 e^{-0.0200 d} + 0.5402 e^{-0.4785 d}} and `d` the distance in km between
#' the two catchment centroids. The weight falls with distance, so a far donor changes little.
#' The report notes that `a` reduces to this when the donor's record is reasonably long, because
#' the sampling variance of the donor's QMED is then small against the model error. The
#' correction for a short record is not implemented, and the estimate says so.
#'
#' The report gives no interval for the adjusted value, so none is returned. Quoting the
#' catchment-descriptor interval would overstate the uncertainty, and narrowing it would need a
#' result the report does not give.
#'
#' @param subject The subject site's estimate from [qmed_cds()], one site.
#' @param donor_observed The donor's QMED from its annual maxima, in m3/s.
#' @param donor_cds The donor's QMED from catchment descriptors, from [qmed_cds()], one site.
#' @param distance_km The distance between the two catchment centroids, in km.
#' @param scheme `"2008"`, the distance-weighted scheme of equation 5.2, or `"feh"`, the original
#'   unweighted ratio of equation 5.1.
#' @return A [flood_estimate()] for the adjusted QMED, without an interval, with the weight and the
#'   adjustment factor in its provenance.
#' @examples
#' subject <- qmed_cds(catchment_descriptors(AREA = 150.95, SAAR = 578, FARL = 0.994,
#'                                           BFIHOST = 0.496))
#' donor <- qmed_cds(catchment_descriptors(AREA = 140.38, SAAR = 579, FARL = 0.994,
#'                                         BFIHOST = 0.493))
#' qmed_donor_adjust(subject, donor_observed = 13.8, donor_cds = donor, distance_km = 1.6)
#' @export
qmed_donor_adjust <- function(subject, donor_observed, donor_cds, distance_km,
                              scheme = c("2008", "feh")) {
  scheme <- match.arg(scheme)
  .check(S7::S7_inherits(subject, FloodEstimate) && length(subject@value) == 1L &&
           identical(subject@quantity, "QMED"), "subject must be one QMED estimate from qmed_cds()")
  .check(S7::S7_inherits(donor_cds, FloodEstimate) && length(donor_cds@value) == 1L &&
           identical(donor_cds@quantity, "QMED"),
         "donor_cds must be one QMED estimate from qmed_cds()")
  .check(is.numeric(donor_observed) && length(donor_observed) == 1L && is.finite(donor_observed) &&
           donor_observed > 0, "donor_observed must be one positive number")
  .check(is.numeric(distance_km) && length(distance_km) == 1L && is.finite(distance_km) &&
           distance_km >= 0, "distance_km must be one number, zero or more")
  co <- .feh_coef("qmed_donor_2008")
  ratio <- donor_observed / donor_cds@value
  a <- if (scheme == "2008") .qmed_error_correlation(distance_km, co$values) else 1
  factor <- ratio^a
  adjusted <- subject@value * factor
  p <- feh_provenance("QMED donor adjustment", if (scheme == "2008") "FEH 2008 (SC050050)" else
                        "FEH 1999 scheme (as restated in SC050050)",
                      inputs = list(subject = subject@value, donor_observed = donor_observed,
                                    donor_cds = donor_cds@value, distance_km = distance_km),
                      sources = unique(c(subject@provenance$sources, co$id)))
  p <- feh_step(p, "ratio", "Observed over catchment-descriptor QMED at the donor", value = ratio)
  p <- feh_step(p, "weight",
                if (scheme == "2008") {
                  "Weight a from the model error correlation at the centroid distance (equation 4.15)"
                } else {
                  "The original scheme uses no weight, so a is 1 (equation 5.1)"
                }, value = a)
  p <- feh_step(p, "adjustment", "Subject QMED multiplied by the ratio to the power a",
                value = factor)
  if (scheme == "2008") {
    p <- feh_warning(p, paste0("The weight assumes the donor's QMED has a small sampling variance. ",
                               "The correction for a short donor record is not implemented ",
                               "(section 5.2)."))
  }
  p <- feh_warning(p, "No interval is given: the report gives none for an adjusted estimate.")
  flood_estimate("QMED", adjusted, "m3/s", p)
}
