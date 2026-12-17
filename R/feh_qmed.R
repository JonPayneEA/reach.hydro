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

# The 2025 report gives only the 95 per cent interval, as QMED divided and multiplied by fse to
# the power 1.96 (section 13.1).
.qmed_levels_2025 <- c("0.95" = 1.96)

# When a needed descriptor is missing but another vintage of it is present, say so. SAAR6190 is the
# same quantity as SAAR (UKCEH, 2025). The newer vintages are different quantities, and the
# package does not convert between them.
.cd_vintage_hint <- function(present, absent, generation = "2008") {
  hints <- character(0)
  if (generation == "2025") {
    if ("SAAR9120" %in% absent && any(c("SAAR", "SAAR6190") %in% present)) {
      hints <- c(hints, "SAAR is the 1961 to 1990 average, not SAAR9120.")
    }
    if ("FARL2015" %in% absent && "FARL" %in% present) {
      hints <- c(hints, "FARL is a different quantity from FARL2015.")
    }
    if ("BFIHOST19SCALED" %in% absent && any(c("BFIHOST", "BFIHOST19") %in% present)) {
      hints <- c(hints, "BFIHOST and BFIHOST19 are different quantities from BFIHOST19SCALED.")
    }
  } else {
    if ("SAAR" %in% absent && "SAAR6190" %in% present) {
      hints <- c(hints, "SAAR6190 is the same quantity as SAAR: rename it to SAAR.")
    }
    if ("SAAR" %in% absent && "SAAR9120" %in% present) {
      hints <- c(hints, "SAAR9120 is the 1991 to 2020 average, not the SAAR (1961 to 1990).")
    }
    if ("FARL" %in% absent && "FARL2015" %in% present) {
      hints <- c(hints, "FARL2015 is a different quantity from FARL.")
    }
    if ("BFIHOST" %in% absent && any(c("BFIHOST19", "BFIHOST19SCALED") %in% present)) {
      hints <- c(hints, "BFIHOST19 and BFIHOST19SCALED are different quantities from BFIHOST.")
    }
  }
  if (length(hints)) paste0(" ", paste(hints, collapse = " "), " No conversion is made.") else ""
}

.qmed_site_table <- function(cds, need = c("AREA", "SAAR", "FARL", "BFIHOST"),
                             generation = "2008") {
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
         ". Missing: ", paste(absent, collapse = ", "), ".", .cd_vintage_hint(names(tab), absent, generation),
         call. = FALSE)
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
#' warning, and [qmed_urban()] adjusts it. The coefficients are read from
#' a file in `inst/feh` that names the source and the worked example they reproduce. See
#' [feh_sources()].
#'
#' **The 2025 equation.** With `generation = "2025"` the function uses the recalibrated
#' equation of the FEH 2025 statistical method update (UKCEH, 2025, Table 3):
#' \deqn{\ln \mathrm{QMED} = 1.920553 + 0.849896 \ln \mathrm{AREA} - 1.725942
#' (1000/\mathrm{SAAR9120}) + 3.044989 \ln \mathrm{FARL2015} - 3.438080\,
#' \mathrm{BFIHOST19SCALED}^2}
#' It needs `SAAR9120`, `FARL2015` and `BFIHOST19SCALED`, the newer descriptors. Its only interval
#' is the 95 per cent one, QMED divided and multiplied by the factorial standard error 1.4307 to the
#' power 1.96. The report says the equation must never be used without donor transfer.
#'
#' **Descriptor vintages.** The 2008 equation was fitted with SAAR (1961 to 1990, also called
#' SAAR6190), FARL and BFIHOST as they stood in 2008. The newer `SAAR9120`, `FARL2015`,
#' `URBEXT2015`, `BFIHOST19` and `BFIHOST19SCALED` are different quantities, and the package does
#' not convert between them. The 2025 report (section 3) says WINFAP 5 has used `BFIHOST19` in the
#' 2008 equation in place of `BFIHOST`, although the equation was fitted with `BFIHOST`. This
#' function takes `BFIHOST` for the 2008 equation, as the 2008 report's worked example does, and
#' never `BFIHOST19`. Passing the wrong vintage gives a different answer.
#'
#' The 2008 interval is QMED divided and multiplied by the factorial standard error raised to the
#' power 1 for 68 per cent and 2 for 95 per cent, as the report defines them (section 4.6.2). The
#' factorial standard error is 1.431.
#'
#' @param cds A [catchment_descriptors()] object, or a data frame with one row per site and the
#'   columns `AREA`, `SAAR`, `FARL` and `BFIHOST` (2008), or `AREA`, `SAAR9120`, `FARL2015` and
#'   `BFIHOST19SCALED` (2025).
#' @param level The interval level. `0.68` or `0.95` for 2008, `0.95` only for 2025. Other levels
#'   are not given in the reports and are refused.
#' @param generation The method generation, `"2008"` or `"2025"`. The original FEH equation (1999)
#'   is not implemented, because its coefficients are not verified here.
#' @return A [flood_estimate()] with the QMED in m3/s, its interval and its provenance.
#' @examples
#' cds <- catchment_descriptors(AREA = 150.95, SAAR = 578, FARL = 0.994, BFIHOST = 0.496)
#' qmed_cds(cds)
#' @export
qmed_cds <- function(cds, level = 0.95, generation = "2008") {
  .check(is.character(generation) && length(generation) == 1L, "generation must be one name")
  if (!generation %in% c("2008", "2025")) {
    stop("Not implemented: QMED from catchment descriptors for generation '", generation,
         "'. Only '2008' and '2025' are verified against their sources.", call. = FALSE)
  }
  levels <- if (generation == "2025") .qmed_levels_2025 else .qmed_levels
  k <- unname(levels[as.character(level)])
  if (length(level) != 1L || is.na(k)) {
    stop("Not implemented: the ", generation, " report gives intervals at ",
         if (generation == "2025") "level 0.95 only." else "levels 0.68 and 0.95 only.",
         call. = FALSE)
  }
  if (generation == "2025") return(.qmed_cds_2025(cds, level, k))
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
                               "rural catchments. Adjust it with qmed_urban()."))
  }
  if (all(is.na(urbext))) {
    p <- feh_warning(p, paste0("URBEXT2000 was not given, so the catchment was not checked ",
                               "against the rural limit of ", limit, "."))
  }
  flood_estimate("QMED", q, "m3/s", p, lower = q / fse^k, upper = q * fse^k, level = level)
}

# The 2025 equation (Table 3 of the FEH 2025 statistical method update): the same structure with
# SAAR9120, FARL2015 and BFIHOST19SCALED.
.qmed_cds_2025 <- function(cds, level, k) {
  co <- .feh_coef("qmed_cds_2025")
  v <- co$values
  t <- .qmed_site_table(cds, c("AREA", "SAAR9120", "FARL2015", "BFIHOST19SCALED"), "2025")$tab
  q <- exp(v$intercept + v$area * log(t$AREA) + v$saar_inverse * (1000 / t$SAAR9120) +
             v$farl * log(t$FARL2015) + v$bfihost_sq * t$BFIHOST19SCALED^2)
  fse <- exp(sqrt(v$sigma2_eta))
  inputs <- list(AREA = t$AREA, SAAR9120 = t$SAAR9120, FARL2015 = t$FARL2015,
                 BFIHOST19SCALED = t$BFIHOST19SCALED)
  p <- feh_provenance("QMED from catchment descriptors, rural", "FEH 2025 (UKCEH, 2025)",
                      inputs = inputs, sources = co$id)
  p <- feh_step(p, "regression", paste0("Table 3 of ", co$source$citation), value = q)
  p <- feh_step(p, "interval", paste0("QMED divided and multiplied by the factorial standard ",
                                      "error ", format(fse, digits = 5), " to the power ", k,
                                      " (section 13.1)"), value = fse^k)
  urbext <- if ("URBEXT2015" %in% names(t)) t$URBEXT2015 else rep(NA_real_, nrow(t))
  limit <- v$rural_urbext_max
  if (any(urbext > limit, na.rm = TRUE)) {
    p <- feh_warning(p, paste0("URBEXT2015 is above ", limit, " at ",
                               sum(urbext > limit, na.rm = TRUE), " site(s). The equation is for ",
                               "rural catchments. Adjust it with qmed_urban()."))
  }
  p <- feh_warning(p, paste0("The 2025 report says the equation must not be used without donor ",
                             "transfer, and that the urban adjustment applies to every ",
                             "catchment, not only to urban ones (sections 3.3 and 13.1)."))
  flood_estimate("QMED", q, "m3/s", p, lower = q / fse^k, upper = q * fse^k, level = level)
}

# The sampling variance of ln QMED at a donor with n years of data: 4 beta^2 / n (equation 4.6),
# with beta from its regression on descriptors (equation 4.8, Table 4.2).
.qmed_donor_sampling_variance <- function(descriptors, n) {
  v <- .feh_coef("qmed_donor_short_2008")$values
  .check(S7::S7_inherits(descriptors, CatchmentDescriptors),
         "donor_descriptors must be a catchment_descriptors() object for one site")
  t <- as.list(descriptors@values)
  absent <- setdiff(c("AREA", "SAAR", "BFIHOST"), names(t))
  if (length(absent)) {
    stop("The donor's sampling variance needs AREA, SAAR and BFIHOST. Missing: ",
         paste(absent, collapse = ", "), ".", call. = FALSE)
  }
  .check(all(vapply(t[c("AREA", "SAAR", "BFIHOST")], function(x) is.finite(x) && x > 0, logical(1))),
         "AREA, SAAR and BFIHOST must be positive for the donor")
  ln_beta <- v$intercept + v$area * log(t$AREA) + v$saar * log(t$SAAR / 1000) +
    v$bfihost * log(t$BFIHOST)
  v$variance_factor * exp(ln_beta)^2 / n
}

# The model error correlation between two sites a distance d km apart (equation 4.15).
.qmed_error_correlation <- function(d, values) {
  values$weight_1 * exp(-values$rate_1 * d) + (1 - values$weight_1) * exp(-values$rate_2 * d)
}

# The nearest suitable donors to a site, from a GaugedStations object, as a donor table for
# qmed_donor_transfer(). Suitable is the NRFA's QMED flag (pooling-suitable stations are included)
# and a rural catchment (URBEXT2015 within the 2025 equation's limit).
# Distance is between catchment centroids. The gauged QMED is the exponentiated median of ln AMAX
# over the years held. The catchment-descriptor QMED is the 2025 equation on the station's own
# descriptors.
.qmed_find_donors <- function(stations, easting, northing, n, exclude) {
  tab <- stations@stations
  names(tab) <- .cd_normalise(names(tab))
  need <- c("CENTROIDEASTING", "CENTROIDNORTHING", "AREA", "SAAR9120", "FARL2015",
            "BFIHOST19SCALED", "URBEXT2015")
  absent <- setdiff(need, names(tab))
  if (length(absent)) {
    stop("The station table lacks ", paste(absent, collapse = ", "), ", which the donor search ",
         "needs. read_nrfa_peak_flows() supplies them from a recent Peak Flow release.",
         call. = FALSE)
  }
  flag <- rep(FALSE, nrow(tab))
  for (f in c("QMEDSUITABLE", "POOLINGSUITABLE")) {
    if (f %in% names(tab)) flag <- flag | (!is.na(tab[[f]]) & tab[[f]])
  }
  .check(any(c("QMEDSUITABLE", "POOLINGSUITABLE") %in% names(tab)),
         paste0("The station table has no qmed_suitable or pooling_suitable column, so donors ",
                "cannot be chosen. Read it with read_nrfa_peak_flows(suitable_for = \"qmed\")."))
  complete <- stats::complete.cases(tab[, need])
  # The 2025 equation is for rural catchments, so a donor's catchment-descriptor QMED is only
  # defined for URBEXT2015 up to the equation's limit (0.03). The report's Table 11 donors all lie
  # inside it, and the nearer urban stations are not chosen.
  limit <- .feh_coef("qmed_cds_2025")$values$rural_urbext_max
  rural <- !is.na(tab$URBEXT2015) & tab$URBEXT2015 <= limit
  ok <- flag & complete & rural & !(tab$ID %in% exclude)
  .check(sum(ok) >= 1L, "No station is suitable as a donor")
  d <- sqrt((tab$CENTROIDEASTING - easting)^2 + (tab$CENTROIDNORTHING - northing)^2) / 1000
  idx <- which(ok)
  idx <- idx[order(d[idx], tab$ID[idx])]
  if (length(idx) < n) {
    warning("Only ", length(idx), " suitable donors are available, fewer than the ", n,
            " asked for.", call. = FALSE)
  }
  idx <- idx[seq_len(min(n, length(idx)))]
  ids <- tab$ID[idx]
  observed <- vapply(ids, function(i) exp(stats::median(log(stations@amax[[i]]))), numeric(1))
  cd <- vapply(ids, function(i) {
    qmed_cds(station_descriptors(stations, i), generation = "2025")@value
  }, numeric(1))
  data.frame(id = ids, easting = tab$CENTROIDEASTING[idx], northing = tab$CENTROIDNORTHING[idx],
             observed = unname(observed), cd = unname(cd), urbext = tab$URBEXT2015[idx],
             bfihost = tab$BFIHOST19SCALED[idx], stringsAsFactors = FALSE)
}

#' Donor transfer of QMED from several donors (2025)
#'
#' Adjusts a catchment-descriptor QMED with the observed QMED at several gauged donors, by the
#' procedure of Kjeldsen, Jones and Morris (2014) as adopted in the FEH 2025 statistical method
#' update (UKCEH, 2025, section 4). With donors `1..n` the adjusted value is
#'
#' `ln QMED = ln QMED_cd + sum(alpha_i * (ln QMED_rural,i - ln QMED_cd,i))`
#'
#' with `alpha = solve(Omega, b)`. `b` holds the model error correlation between the subject and
#' each donor, and `Omega` that between each pair of donors, 1 on the diagonal. The correlation is
#' `0.4814 exp(-0.0333 d) + 0.5186 exp(-0.4610 d)`, with `d` the distance in km between centroids.
#' The report recommends eight donors, chosen by centroid distance alone.
#'
#' Each donor's gauged QMED is **de-urbanised** first: divided by its own 2025 urban adjustment
#' factor ([urban_adjustment_factor()]), which the report applies at every level of urbanisation.
#' The report says donor transfer and the urban adjustment commute, and this is what makes it so.
#' Its Table 11 prints the gauged values before this step. With it, the Dover Beck example gives
#' 3.797 m3/s from the printed rural QMED of 3.823, as the report does. Without it the result is
#' 3.854. The donor table therefore needs each donor's `urbext` (`URBEXT2015`) and `bfihost`
#' (`BFIHOST19SCALED`), or `deurbanise = FALSE` if the gauged values are already rural.
#'
#' Give `donors` as a [gauged_stations()] object, for example from [read_nrfa_peak_flows()], and
#' the donors are found for you: the `n` nearest stations that the archive flags as suitable for
#' QMED, by centroid distance alone, with the subject's own station left out through `exclude`.
#' The weights reproduce the report's Table 11 to four decimals. No interval is returned: the
#' report gives a factorial standard error after transfer only for its worked example.
#'
#' @param subject A rural QMED [FloodEstimate] from [qmed_cds()] with `generation = "2025"`.
#' @param donors A [gauged_stations()] object, or a data frame with one row per donor and columns
#'   `easting` and `northing` (the donor's centroid, metres), `observed` (gauged QMED, m3/s) and
#'   `cd` (its catchment-descriptor QMED, m3/s, 2025 equation), and `urbext` and `bfihost` unless
#'   `deurbanise = FALSE`. A column `id` is kept if present.
#' @param easting,northing The subject's centroid, in metres.
#' @param n How many donors to use when `donors` is a station set. The report recommends 8.
#' @param exclude Station ids to leave out of the search, for instance the subject's own station
#'   when it is to be treated as ungauged.
#' @param deurbanise Divide each donor's gauged QMED by its urban adjustment factor. On by default.
#' @return A [FloodEstimate] for QMED, with the donors, weights and urban factors in its
#'   provenance.
#' @references UK Centre for Ecology & Hydrology (2025). FEH 2025 statistical method update.
#'   Kjeldsen, Jones and Morris (2014), Water Resources Research 50.
#' @seealso [qmed_cds()], [qmed_urban()], [qmed_donor_adjust()]
#' @export
qmed_donor_transfer <- function(subject, donors, easting, northing, n = 8L, exclude = NULL,
                                deurbanise = TRUE) {
  .check(S7::S7_inherits(subject, FloodEstimate) && length(subject@value) == 1L &&
           identical(subject@quantity, "QMED"), "subject must be one QMED estimate from qmed_cds()")
  .check(is.numeric(easting) && is.numeric(northing) && length(easting) == 1L &&
           length(northing) == 1L && is.finite(easting) && is.finite(northing),
         "easting and northing must be one number each, in metres")
  .check(is.logical(deurbanise) && length(deurbanise) == 1L && !is.na(deurbanise),
         "deurbanise must be TRUE or FALSE")
  found <- S7::S7_inherits(donors, GaugedStations)
  if (found) {
    .check(is.numeric(n) && length(n) == 1L && n >= 1L && n == round(n), "n must be a whole number")
    donors <- .qmed_find_donors(donors, easting, northing, n, exclude)
  }
  .check(is.data.frame(donors) && nrow(donors) >= 1L &&
           all(c("easting", "northing", "observed", "cd") %in% names(donors)),
         "donors must be a data frame with columns easting, northing, observed and cd")
  num <- c("easting", "northing", "observed", "cd")
  .check(all(vapply(donors[num], function(x) is.numeric(x) && all(is.finite(x)), logical(1))),
         "donor columns easting, northing, observed and cd must be finite numbers")
  .check(all(donors$observed > 0) && all(donors$cd > 0), "donor QMEDs must be positive")
  uaf <- rep(1, nrow(donors))
  if (deurbanise) {
    .check(all(c("urbext", "bfihost") %in% names(donors)),
           paste0("Each donor's gauged QMED must be de-urbanised, which needs the columns urbext ",
                  "(URBEXT2015) and bfihost (BFIHOST19SCALED). Give them, or set deurbanise = ",
                  "FALSE if the gauged values are already rural."))
    uaf <- mapply(function(u, b) urban_adjustment_factor(u, generation = "2025", bfihost = b),
                  donors$urbext, donors$bfihost)
  }
  rural <- donors$observed / uaf
  co <- .feh_coef("qmed_donor_multi_2025")
  n <- nrow(donors)
  d0 <- sqrt((donors$easting - easting)^2 + (donors$northing - northing)^2) / 1000
  dd <- sqrt(outer(donors$easting, donors$easting, "-")^2 +
               outer(donors$northing, donors$northing, "-")^2) / 1000
  omega <- .qmed_error_correlation(dd, co$values)
  diag(omega) <- 1
  alpha <- as.vector(solve(omega, .qmed_error_correlation(d0, co$values)))
  shift <- sum(alpha * (log(rural) - log(donors$cd)))
  p <- feh_provenance("QMED donor transfer", "FEH 2025 (UKCEH, 2025)",
                      inputs = list(subject = subject@value, donors = donors,
                                    easting = easting, northing = northing),
                      sources = unique(c(subject@provenance$sources, co$id,
                                         if (deurbanise) "urban_adjustment_2025")))
  if (found) {
    p <- feh_step(p, "donors", paste0("The ", n, " nearest stations suitable for QMED, by centroid ",
                                      "distance: ", paste(donors$id, collapse = ", ")),
                  value = donors$id)
  }
  p <- feh_step(p, "distance", "Centroid distance from the subject to each donor (km)", value = d0)
  if (deurbanise) {
    p <- feh_step(p, "de-urbanise", "Each donor's gauged QMED divided by its 2025 urban factor",
                  value = uaf)
  }
  p <- feh_step(p, "weights", "alpha = solve(Omega, b) from the model error correlation",
                value = alpha)
  p <- feh_step(p, "adjustment", "Subject QMED times exp(sum alpha (ln rural - ln cd))",
                value = exp(shift))
  if (n != co$values$recommended_donors) {
    p <- feh_warning(p, paste0("The report recommends ", co$values$recommended_donors,
                               " donors; this uses ", n, "."))
  }
  p <- feh_warning(p, paste0("No interval is given: the report gives a factorial standard error ",
                             "after transfer only for its worked example."))
  flood_estimate("QMED", subject@value * exp(shift), "m3/s", p)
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
#' the sampling variance of the donor's QMED is then small against the model error. For a short
#' record the weight is smaller (section 5.2, equation 5.3):
#' \deqn{a = r_{\eta,sg} \frac{\sigma_\eta^2}{\sigma_\eta^2 + h_{gg}}}
#' where \eqn{r_{\eta,sg}} is the distance weight above, \eqn{\sigma_\eta^2 = 0.1286} is the model
#' error variance of the QMED equation, and \eqn{h_{gg} = 4\beta^2 / n} is the sampling variance
#' of the donor's log QMED (equation 4.6). The report replaces the donor's own scale parameter
#' \eqn{\beta} by its regression on AREA, SAAR and BFIHOST (equation 4.8, Table 4.2), to remove
#' noise. Give `donor_years` and `donor_descriptors` to apply it. The report says "short" means
#' fewer than 14 years in the QMED context (section 2), but the weight is defined for any record
#' length and is applied to whatever `donor_years` you give. The report prints no worked example
#' of it.
#'
#' The report gives no interval for the adjusted value, so none is returned. Quoting the
#' catchment-descriptor interval would overstate the uncertainty, and narrowing it would need a
#' result the report does not give.
#'
#' @param subject The subject site's estimate from [qmed_cds()], one site.
#' @param donor_observed The donor's QMED from its annual maxima, in m3/s.
#' @param donor_cds The donor's QMED from catchment descriptors, from [qmed_cds()], one site.
#' @param distance_km The distance between the two catchment centroids, in km.
#' @param donor_years The number of annual maxima in the donor's record. Optional. With it, the
#'   weight allows for the sampling variance of the donor's QMED. Without it, the weight assumes a
#'   long record, and the estimate says so. Only for `scheme = "2008"`.
#' @param donor_descriptors The donor's [catchment_descriptors()], with `AREA`, `SAAR` and
#'   `BFIHOST`. Needed with `donor_years`.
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
                              donor_years = NULL, donor_descriptors = NULL,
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
  if (!is.null(donor_years)) {
    .check(scheme == "2008", "donor_years applies to the 2008 scheme only")
    .check(is.numeric(donor_years) && length(donor_years) == 1L && is.finite(donor_years) &&
             donor_years >= 1 && donor_years == round(donor_years),
           "donor_years must be one whole number of years, 1 or more")
    .check(!is.null(donor_descriptors), "donor_years needs donor_descriptors: AREA, SAAR and BFIHOST")
  }
  co <- .feh_coef("qmed_donor_2008")
  ratio <- donor_observed / donor_cds@value
  r <- if (scheme == "2008") .qmed_error_correlation(distance_km, co$values) else 1
  a <- r
  h <- NA_real_
  if (!is.null(donor_years)) {
    h <- .qmed_donor_sampling_variance(donor_descriptors, donor_years)
    sigma2 <- .feh_coef("qmed_cds_2008")$values$sigma2_eta
    a <- r * sigma2 / (sigma2 + h)
  }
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
  if (!is.na(h)) {
    p <- feh_step(p, "short record",
                  paste0("The weight is scaled by sigma2 / (sigma2 + h), with h = 4 beta^2 / n the ",
                         "sampling variance of the donor's log QMED (equations 4.6, 4.8 and 5.3). ",
                         "The distance weight alone was ", format(r, digits = 4), "."),
                  value = c(distance_weight = r, sampling_variance = h, weight = a))
    p$sources <- unique(c(p$sources, "qmed_donor_short_2008", "qmed_cds_2008"))
  }
  p <- feh_step(p, "adjustment", "Subject QMED multiplied by the ratio to the power a",
                value = factor)
  if (scheme == "2008" && is.null(donor_years)) {
    p <- feh_warning(p, paste0("The weight assumes the donor's QMED has a small sampling variance. ",
                               "For a short donor record give donor_years and donor_descriptors ",
                               "(section 5.2)."))
  }
  p <- feh_warning(p, "No interval is given: the report gives none for an adjusted estimate.")
  flood_estimate("QMED", adjusted, "m3/s", p)
}

#' Gauged QMED and its interval (2025)
#'
#' QMED from a gauged annual maximum series, by the FEH 2025 statistical method update (UKCEH,
#' 2025, sections 13.2 and 13.3). QMED is the median of the logged annual maxima, exponentiated.
#' For an even number of years it is the geometric mean of the two middle values. Assuming the
#' series is generalised logistic, the standard error of ln QMED is
#' \eqn{se = 2\beta/\sqrt{n}}, with \eqn{\beta} the GLO parameter from the series' own sample
#' L-CV and L-skew, and the 95 per cent interval is QMED divided and multiplied by
#' \eqn{e^{1.96\,se}}.
#'
#' The report says a gauged QMED should have no donor transfer, urban adjustment or other
#' modification. Only years the NRFA treats as valid should be given: excluded years are the
#' caller's to remove. Whether the record is suitable for QMED is also the caller's to decide.
#'
#' The interval formula reproduces the Cynon at Abercynon example from its printed standard error
#' and the Avon Water example to 0.1 per cent. The report prints the AMAX of neither, so the
#' standard error is not rebuilt from a printed record.
#'
#' @param amax Annual maxima, m3/s, positive, valid years only, at least 4.
#' @param level Only `0.95`.
#' @return A QMED [FloodEstimate] with `lower` and `upper`. The standard error is in the
#'   provenance.
#' @references UK Centre for Ecology & Hydrology (2025). FEH 2025 statistical method update.
#' @seealso [qmed_cds()], [qmed_donor_transfer()]
#' @examples
#' qmed_gauged(c(12.1, 15.4, 9.8, 22.3, 18.0, 13.6, 11.2, 30.5, 16.7, 14.2))
#' @export
qmed_gauged <- function(amax, level = 0.95) {
  .check(is.numeric(amax) && length(amax) >= 4L && all(is.finite(amax)) && all(amax > 0),
         "amax must be at least 4 finite, positive annual maxima")
  .check(is.numeric(level) && length(level) == 1L && isTRUE(all.equal(level, 0.95)),
         "Only the 95 per cent interval is given by the 2025 report")
  co <- .feh_coef("qmed_gauged_2025")
  n <- length(amax)
  q <- exp(stats::median(log(amax)))
  lm <- sample_lmom(amax)
  .check(is.finite(lm$t2) && lm$t2 > 0 && abs(lm$t3) < 1,
         "The sample L-moments are outside the range of a GLO fit")
  kappa <- -lm$t3
  beta <- if (abs(kappa) < 1e-8) lm$t2 else
    lm$t2 * kappa * sin(pi * kappa) / (kappa * pi * (kappa + lm$t2) - lm$t2 * sin(pi * kappa))
  se <- co$values$se_factor * beta / sqrt(n)
  f <- exp(co$values$level_exponent * se)
  p <- feh_provenance("Gauged QMED", "FEH 2025 (UKCEH, 2025)",
                      inputs = list(n = n, level = level), sources = co$id)
  p <- feh_step(p, "QMED", "Exponentiated median of ln AMAX", value = q)
  p <- feh_step(p, "standard error", "se = 2 beta / sqrt(n), beta from the sample L-moments (GLO)",
                value = c(t2 = lm$t2, t3 = lm$t3, beta = beta, se = se))
  p <- feh_warning(p, paste0("A gauged QMED takes no donor transfer, urban adjustment or other ",
                             "modification (section 13.2). Remove excluded years first."))
  flood_estimate("QMED", q, "m3/s", p, lower = q / f, upper = q * f, level = 0.95)
}
