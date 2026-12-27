# ============================================================ #
# Tool:         feh_pooling
# Description:  Pooling groups and the pooled growth curve of the 2008 FEH statistical procedures
#               update (Science Report SC050050): the similarity distance, group formation, the
#               record-length and distance weights for L-CV and L-skew, and the pooled GLO
#               growth curve. Every constant is read from a verified file in inst/feh
# Flode Module: reach.hydro
# Author:       Forecasting and Warning Team
# Created:      2026-12-06
# Tier:         1
# Inputs:       A subject site's descriptors and a GaugedStations object
# Outputs:      PoolingGroup and PooledGrowthCurve objects, and flood quantiles
# Dependencies: S7
# ============================================================ #

.pool_descriptors <- c("AREA", "SAAR", "FARL", "FPEXT")
.pool_descriptors_2025 <- c("AREA", "SAAR9120", "FARL2015", "FPEXT", "BFIHOST19SCALED")

#' Similarity distance between a subject site and gauged stations
#'
#' The standard distance measure of the 2008 FEH statistical procedures update (Science Report
#' SC050050, equation 8.3), on the descriptors ln `AREA`, ln `SAAR`, `FARL` and `FPEXT`:
#' \deqn{\mathrm{SDM}_{ij} = \sqrt{3.2\left(\frac{\ln A_i - \ln A_j}{1.28}\right)^2 +
#' 0.5\left(\frac{\ln S_i - \ln S_j}{0.37}\right)^2 + 0.1\left(\frac{F_i - F_j}{0.05}\right)^2 +
#' 0.2\left(\frac{E_i - E_j}{0.04}\right)^2}}
#' The distances for the 15 sites of the report's example reproduce to four decimal places.
#'
#' @param subject A [catchment_descriptors()] object with `AREA`, `SAAR`, `FARL` and `FPEXT`.
#' @param stations A [gauged_stations()] object, or a data frame with those four columns.
#' @param generation `"2008"`, the distance above, or `"2025"`, SDM5 of the FEH 2025 statistical
#'   method update (UKCEH, 2025, section 6):
#'   \deqn{\sqrt{1.74\left(\frac{\Delta\ln A}{1.3207}\right)^2 + 1.63\left(\frac{\Delta(1000/S)}{0.3566}\right)^2 + 0.26\left(\frac{\Delta F^2}{0.0976}\right)^2 + 0.55\left(\frac{\Delta E}{0.0439}\right)^2 + 0.82\left(\frac{\Delta(1/B)}{0.661}\right)^2}}
#'   on `AREA`, `SAAR9120`, `FARL2015`, `FPEXT` and `BFIHOST19SCALED` (the vintages are different
#'   quantities from the 2008 descriptors, and are never converted). The report prints no
#'   descriptors for its pooled stations, so SDM5 is checked by hand arithmetic only.
#' @return A numeric vector with one distance per station. It is `NA` for a station that lacks a
#'   descriptor. Named by station `id` when there is one.
#' @examples
#' subject <- catchment_descriptors(AREA = 140.38, SAAR = 579, FARL = 0.994, FPEXT = 0.0688)
#' stations <- data.frame(id = c("A", "B"), AREA = c(132.96, 161.41), SAAR = c(588, 669),
#'                        FARL = c(0.982, 0.974), FPEXT = c(0.0659, 0.0851))
#' similarity_distance(subject, stations)
#' @export
similarity_distance <- function(subject, stations, generation = c("2008", "2025")) {
  generation <- match.arg(generation)
  .check(S7::S7_inherits(subject, CatchmentDescriptors), "subject must be a catchment_descriptors() object")
  tab <- if (S7::S7_inherits(stations, GaugedStations)) stations@stations else stations
  .check(is.data.frame(tab), "stations must be a gauged_stations() object or a data frame")
  names(tab) <- .cd_normalise(names(tab))
  need <- if (generation == "2025") .pool_descriptors_2025 else .pool_descriptors
  absent <- setdiff(need, names(subject@values))
  if (length(absent)) {
    stop("The similarity distance needs ", paste(need, collapse = ", "),
         " for the subject. Missing: ", paste(absent, collapse = ", "), ".",
         .cd_vintage_hint(names(subject@values), absent, generation), call. = FALSE)
  }
  absent <- setdiff(need, names(tab))
  if (length(absent)) {
    stop("The stations lack the descriptor(s): ", paste(absent, collapse = ", "), ".",
         call. = FALSE)
  }
  s <- subject@values
  if (generation == "2025") {
    v <- .feh_coef("pooling_2025")$values$sdm
    d <- sqrt(v$area_weight * ((log(s[["AREA"]]) - log(tab$AREA)) / v$area_scale)^2 +
                v$saar_weight * ((1000 / s[["SAAR9120"]] - 1000 / tab$SAAR9120) / v$saar_scale)^2 +
                v$farl_weight * ((s[["FARL2015"]]^2 - tab$FARL2015^2) / v$farl_scale)^2 +
                v$fpext_weight * ((s[["FPEXT"]] - tab$FPEXT) / v$fpext_scale)^2 +
                v$bfihost_weight * ((1 / s[["BFIHOST19SCALED"]] - 1 / tab$BFIHOST19SCALED) /
                                      v$bfihost_scale)^2)
  } else {
    v <- .feh_coef("pooling_2008")$values$sdm
    d <- sqrt(v$area_weight * ((log(s[["AREA"]]) - log(tab$AREA)) / v$area_scale)^2 +
                v$saar_weight * ((log(s[["SAAR"]]) - log(tab$SAAR)) / v$saar_scale)^2 +
                v$farl_weight * ((s[["FARL"]] - tab$FARL) / v$farl_scale)^2 +
                v$fpext_weight * ((s[["FPEXT"]] - tab$FPEXT) / v$fpext_scale)^2)
  }
  if ("ID" %in% names(tab)) names(d) <- tab$ID
  d
}

# The weights of equations 8.7 to 8.15 for a group with columns n and sdm. The first row is the
# target when the site is gauged.
.pool_weights <- function(members, gauged, v, generation = "2008") {
  n <- members$n
  sdm <- members$sdm
  b_cv <- if (generation == "2025") {
    v$l_cv$b_scale * (1 - exp(-sdm / v$l_cv$b_range))
  } else {
    v$l_cv$b_sqrt * sqrt(sdm) + v$l_cv$b_const / v$l_cv$b_const_divisor
  }
  c_cv <- v$l_cv$c_numerator / (n - v$l_cv$c_offset)
  b_sk <- v$l_skew$b_scale * (1 - exp(-sdm / v$l_skew$b_range))
  c_sk <- v$l_skew$c_numerator / (n - v$l_skew$c_offset)
  inv_cv <- 1 / (c_cv + b_cv)
  inv_sk <- 1 / (c_sk + b_sk)
  w_sk <- inv_sk / sum(inv_sk)
  # The 2025 update does not enhance the at-site weight: a station's weight is the same function
  # of its record length and distance whether or not it is the subject's own.
  if (gauged && generation != "2025") {
    total <- sum(inv_cv)
    w_cv <- c_cv[1L] * (1 / (c_cv[1L] + b_cv[1L])) * inv_cv / total
    w_cv[1L] <- b_cv[1L] / (c_cv[1L] + b_cv[1L]) + c_cv[1L] * (c_cv[1L] + b_cv[1L])^-2 / total
  } else {
    w_cv <- inv_cv / sum(inv_cv)
  }
  data.frame(id = members$id, n = n, sdm = sdm, b_cv = b_cv, c_cv = c_cv, w_cv = w_cv,
             b_skew = b_sk, c_skew = c_sk, w_skew = w_sk, stringsAsFactors = FALSE)
}

#' A pooling group
#'
#' The gauged stations pooled for a subject site, with each station's record length, similarity
#' distance and L-moment ratios. Made by [pooling_group()].
#'
#' @param members A data frame with `id`, `n`, `sdm`, `t2` and `t3`, one row per station. For a
#'   gauged subject the first row is the subject's own station.
#' @param subject The subject's [catchment_descriptors()].
#' @param gauged Whether the subject site has its own record in the group.
#' @param provenance A [feh_provenance()] record.
#' @return A `PoolingGroup` object.
#' @rdname pooling_group
#' @export
PoolingGroup <- S7::new_class(
  "PoolingGroup", package = "reach.hydro",
  properties = list(members = S7::class_data.frame, subject = S7::class_any,
                    gauged = S7::class_logical, provenance = S7::class_any,
                    generation = S7::new_property(S7::class_character, default = "2008")),
  validator = function(self) {
    m <- self@members
    if (!all(c("id", "n", "sdm", "t2", "t3") %in% names(m))) {
      return("members needs the columns id, n, sdm, t2 and t3")
    }
    if (nrow(m) < 2L) return("a pooling group needs at least two stations")
    if (!S7::S7_inherits(self@subject, CatchmentDescriptors)) {
      return("subject must be a catchment_descriptors() object")
    }
    if (!inherits(self@provenance, "feh_provenance")) {
      return("provenance must be a feh_provenance record")
    }
    if (length(self@gauged) != 1L || is.na(self@gauged)) return("gauged must be TRUE or FALSE")
    if (length(self@generation) != 1L || !self@generation %in% c("2008", "2025")) {
      return("generation must be \"2008\" or \"2025\"")
    }
    NULL
  }
)

#' @exportS3Method print reach.hydro::PoolingGroup
`print.reach.hydro::PoolingGroup` <- function(x, ...) {
  m <- x@members
  cat("Pooling group: ", nrow(m), " stations, ", sum(m$n), " station-years, ",
      if (x@gauged) "gauged" else "ungauged", " subject\n", sep = "")
  show <- m[seq_len(min(nrow(m), 8L)), c("id", "n", "sdm")]
  show$sdm <- round(show$sdm, 4)
  print(show, row.names = FALSE)
  if (nrow(m) > 8L) cat("  ... and ", nrow(m) - 8L, " more\n", sep = "")
  print(x@provenance)
  invisible(x)
}

#' Form a pooling group
#'
#' Selects the stations most similar to a subject site, as the 2008 FEH statistical procedures
#' update does (Science Report SC050050, section 8.2.1). Stations are ranked by the similarity
#' distance of [similarity_distance()] and added, nearest first, until the group holds at least
#' 500 station-years of annual maxima. Only stations that pass these tests are candidates:
#' \itemize{
#'   \item suitable for pooling, when the station table says (as the NRFA reader's table does);
#'   \item rural, meaning `URBEXT2000` below 0.030;
#'   \item all four distance descriptors present, and at least 4 annual maxima, which the
#'     L-moment estimator needs.
#' }
#' A gauged subject goes first, with distance 0, whatever its own suitability, and its record
#' counts towards the 500. The report leaves open whether the total must reach or exceed 500. This
#' function stops at the first group that reaches it.
#'
#' The group is a starting point. The FEH asks the analyst to review it (section 6.7.2 of the
#' report), and this function does not.
#'
#' @param subject The subject's [catchment_descriptors()], with `AREA`, `SAAR`, `FARL` and `FPEXT`.
#' @param stations A [gauged_stations()] object.
#' @param gauged_id The `id` of the subject's own station if it is gauged, otherwise `NULL`.
#' @param exclude Station ids to leave out, for instance the subject's own station when it is
#'   in the set and is to be treated as ungauged, or a discordant station to see its effect.
#' @param min_years The least number of station-years. The default is the report's 500, or 800
#'   for `generation = "2025"`.
#' @param generation `"2008"` or `"2025"`. For 2025, urban stations are allowed (each L-CV is
#'   de-urbanised with `URBEXT2015`, which the station table must hold), the distance is SDM5,
#'   and the group holds 800 station-years.
#' @return A [PoolingGroup] object.
#' @examples
#' \dontrun{
#' stations <- read_nrfa_peak_flows("NRFAPeakFlow_v15", "pooling")
#' subject <- station_descriptors(stations, "37017")
#' pooling_group(subject, stations, gauged_id = "37017")
#' }
#' @export
pooling_group <- function(subject, stations, gauged_id = NULL, min_years = NULL,
                          generation = c("2008", "2025"), exclude = NULL) {
  generation <- match.arg(generation)
  .check(S7::S7_inherits(stations, GaugedStations), "stations must be a gauged_stations() object")
  co <- .feh_coef(if (generation == "2025") "pooling_2025" else "pooling_2008")
  v <- co$values
  min_years <- if (is.null(min_years)) v$min_years else min_years
  .check(is.numeric(min_years) && length(min_years) == 1L && min_years > 0,
         "min_years must be one positive number")
  tab <- stations@stations
  names(tab) <- .cd_normalise(names(tab))
  if (!is.null(gauged_id)) {
    .check(is.character(gauged_id) && length(gauged_id) == 1L && gauged_id %in% tab$ID,
           "gauged_id must be the id of one station in stations")
  }
  d <- similarity_distance(subject, stations, generation)
  n <- record_length(stations)[tab$ID]
  ok <- !is.na(d) & n >= 4L
  if (length(exclude)) {
    .check(is.character(exclude), "exclude must be station ids")
    unknown <- setdiff(exclude, tab$ID)
    if (length(unknown)) warning("exclude names stations not in the set: ", .some(unknown), call. = FALSE)
    ok <- ok & !(tab$ID %in% exclude)
  }
  skipped <- character(0)
  note <- function(why, flag) {
    if (any(flag)) skipped <<- c(skipped, paste0(sum(flag), " ", why))
  }
  note("lacked a distance descriptor", is.na(d))
  note("had fewer than 4 annual maxima", !is.na(d) & n < 4L)
  # Names are normalised, so the table's pooling_suitable column is POOLINGSUITABLE here.
  if ("POOLINGSUITABLE" %in% names(tab)) {
    suitable <- !is.na(tab$POOLINGSUITABLE) & tab$POOLINGSUITABLE
    note("not suitable for pooling", ok & !suitable)
    ok <- ok & suitable
  }
  if (generation == "2025") {
    # Urban stations are allowed: their L-CV is de-urbanised. A station without URBEXT2015 cannot be.
    .check("URBEXT2015" %in% names(tab),
           "The 2025 pooling group needs URBEXT2015 in the station table, to de-urbanise each L-CV")
    flag <- ok & (is.na(tab$URBEXT2015) | tab$URBEXT2015 < 0)
    note("lacked URBEXT2015", flag)
    ok <- ok & !flag
  } else if ("URBEXT2000" %in% names(tab)) {
    flag <- ok & (is.na(tab$URBEXT2000) | tab$URBEXT2000 >= v$rural_urbext2000_max)
    note("not rural (URBEXT2000 of 0.030 or more, or missing)", flag)
    ok <- ok & !(is.na(tab$URBEXT2000) | tab$URBEXT2000 >= v$rural_urbext2000_max)
  } else {
    skipped <- c(skipped, "URBEXT2000 was not in the station table, so rurality was not checked")
  }
  target <- if (is.null(gauged_id)) integer(0) else match(gauged_id, tab$ID)
  cand <- setdiff(which(ok), target)
  if (length(target) && n[target] < 4L) {
    stop("The subject's own station has fewer than 4 annual maxima.", call. = FALSE)
  }
  cand <- cand[order(d[cand], tab$ID[cand])]
  take <- target
  total <- if (length(target)) n[target] else 0L
  for (i in cand) {
    if (total >= min_years) break
    take <- c(take, i)
    total <- total + n[i]
  }
  if (total < min_years) {
    warning("Only ", total, " station-years are available, below the ", min_years, " asked for.",
            call. = FALSE)
  }
  .check(length(take) >= 2L, "Too few suitable stations to form a pooling group")
  sdm <- d[take]
  if (length(target)) sdm[1L] <- 0
  lm <- lapply(take, function(i) sample_lmom(stations@amax[[tab$ID[i]]]))
  members <- data.frame(id = tab$ID[take], n = as.integer(n[take]), sdm = unname(sdm),
                        t2 = vapply(lm, `[[`, numeric(1), "t2"),
                        t3 = vapply(lm, `[[`, numeric(1), "t3"), stringsAsFactors = FALSE)
  members$t4 <- vapply(lm, `[[`, numeric(1), "t4")
  if (generation == "2025") {
    members$urbext <- tab$URBEXT2015[take]
    members$t2_gauged <- members$t2
    members$t2 <- members$t2_gauged / v$lcv_urban_base^members$urbext
  }
  p <- feh_provenance("Pooling group", if (generation == "2025") "FEH 2025 (UKCEH, 2025)" else
                        "FEH 2008 (SC050050)",
                      inputs = list(subject = as.list(subject@values), min_years = min_years,
                                    stations = members$id, release = stations@release),
                      sources = co$id)
  p <- feh_step(p, "candidates", paste0("Stations ranked by the similarity distance (",
                                        if (generation == "2025") "SDM5" else "equation 8.3",
                                        ") and added nearest first to ", min_years,
                                        " station-years"), value = nrow(members))
  if (generation == "2025") {
    p <- feh_step(p, "de-urbanise", paste0("Each station's L-CV divided by ", v$lcv_urban_base,
                                           " to the power of its URBEXT2015"))
  }
  p <- feh_step(p, "data", paste0("Station data: ", if (is.na(stations@release)) "release not stated"
                                  else stations@release))
  for (s in skipped) p <- feh_step(p, "excluded", s)
  dis <- .discordancy_table(members)
  if (!is.null(dis)) {
    members$discordancy <- dis$d
    flagged <- dis$id[!is.na(dis$discordant) & dis$discordant]
    if (length(flagged)) {
      p <- feh_warning(p, paste0("Discordant stations (D above the critical value ",
                                 format(dis$critical[1L]), "): ", paste(flagged, collapse = ", "),
                                 ". The FEH advises interrogating them. They are kept; leave one ",
                                 "out with exclude = to see its effect."))
    }
    p <- feh_step(p, "discordancy", paste0("Hosking and Wallis discordancy of each station on ",
                                           "L-CV, L-skew and L-kurtosis, critical value ",
                                           format(dis$critical[1L])),
                  value = c(max = max(dis$d), flagged = length(flagged)))
    p$sources <- unique(c(p$sources, "discordancy_hw1997"))
  }
  PoolingGroup(members = members, subject = subject, gauged = length(target) == 1L,
               provenance = p, generation = generation)
}

# Discordancy of each station in a group: D_i = (N/3) (u_i - ubar)' S^-1 (u_i - ubar), u = (t2, t3,
# t4), S the sum of (u_i - ubar)(u_i - ubar)' (Hosking and Wallis 1997, equations 3.1 to 3.3). The
# critical value is from their table for groups of 5 to 14, and 3 for 15 or more. For a 2025 group
# t2 is the de-urbanised L-CV, which is the quantity that is pooled.
.discordancy_table <- function(members) {
  if (!"t4" %in% names(members)) return(NULL)
  N <- nrow(members)
  U <- as.matrix(members[c("t2", "t3", "t4")])
  if (N < 5L || anyNA(U)) return(NULL)
  S <- crossprod(sweep(U, 2L, colMeans(U)))
  if (abs(det(S)) < 1e-14) return(NULL)
  dev <- sweep(U, 2L, colMeans(U))
  d <- (N / 3) * rowSums((dev %*% solve(S)) * dev)
  cv <- .feh_coef("discordancy_hw1997")$values$critical
  crit <- if (N >= 15L) cv$n15 else cv[[paste0("n", N)]]
  data.frame(id = members$id, d = d, critical = crit, discordant = d > crit,
             stringsAsFactors = FALSE)
}

#' Discordancy of the stations in a pooling group
#'
#' The Hosking and Wallis (1997) discordancy measure of each station: how far its L-CV, L-skew and
#' L-kurtosis lie from those of the rest of the group. A station whose `D` is above the critical
#' value for a group of that size is flagged. The FEH advises interrogating such stations (UKCEH,
#' 2025). It does not say to drop them, and neither does this function: [pooling_group()] keeps
#' them and names them in a warning, and `exclude =` drops one so its effect can be seen.
#'
#' For a 2025 group the L-CV is the de-urbanised one, which is what is pooled. UKFE computes the
#' measure on the gauged L-CV, so its values can differ a little for a group with urban stations.
#' The measure needs at least 5 stations.
#'
#' @param group A [PoolingGroup] from [pooling_group()].
#' @return A data frame with `id`, `d`, the `critical` value and `discordant`.
#' @references Hosking, J.R.M. and Wallis, J.R. (1997). Regional Frequency Analysis. Cambridge
#'   University Press.
#' @seealso [pooling_group()]
#' @export
pooling_discordancy <- function(group) {
  .check(S7::S7_inherits(group, PoolingGroup), "group must be a pooling_group()")
  .check("t4" %in% names(group@members),
         "The group holds no L-kurtosis, so discordancy cannot be computed. Make it with pooling_group().")
  out <- .discordancy_table(group@members)
  .check(!is.null(out), "Discordancy needs at least 5 stations with varied L-moments")
  out
}

#' The pooled growth curve
#'
#' Weights the group's L-CV and L-skew, pools them, and fits the generalised logistic (GLO)
#' growth curve, as in the 2008 FEH statistical procedures update (Science Report SC050050,
#' section 8.2.2, equations 8.5 to 8.15). The weights fall with a station's distance from the
#' subject and rise with its record length, with separate sets for L-CV and L-skew. For a gauged
#' subject the subject's own record carries a large weight in the L-CV (equations 8.13 and 8.14).
#' The pooled L-moments of the report's worked example reproduce (Tables 6.6 and 6.7).
#'
#' The GLO curve is
#' \deqn{z_T = 1 + \frac{\beta}{\kappa}\left(1 - (T-1)^{-\kappa}\right), \quad \kappa = -t_3}
#' (FEH Volume 3, equations 15.6 and 15.8), with \eqn{\kappa = 0} as the logistic curve. Equation
#' 8.4 of the report prints the exponent as \eqn{\kappa}, without the minus. That form returns the
#' negatives of the L-moments it was fitted to, and the Volume 3 form returns them exactly, so the
#' Volume 3 form is used.
#'
#' The GLO is the FEH method. `distribution` offers the others.
#'
#' @param group A [PoolingGroup] from [pooling_group()].
#' @param distribution The growth curve: `"glo"` (the FEH method and the default), `"gev"`,
#'   `"gumbel"`, `"gno"`, `"pe3"` or `"gpa"`. Any other than the GLO is a standard L-moment fit
#'   to the pooled L-CV and L-skew, not part of the FEH method, and the provenance says so. The
#'   Kappa is refused because the reports give no weights for a pooled L-kurtosis.
#' @param urban For a 2025 group, whether to apply the urban adjustment of L-CV,
#'   `0.5269^URBEXT2015` times the pooled value, with the subject's `URBEXT2015`. The report
#'   recommends it for every catchment. The 2025 weights carry no enhancement of the at-site
#'   record, gauged or not; the worked example of Table 12 reproduces (weights to three
#'   decimals, pooled L-CV 0.280 and L-skew 0.134). Ignored for 2008.
#' @param weights,t2,t3,kappa,beta For the class: the table of weights, the pooled L-CV and L-skew,
#'   and the GLO parameters.
#' @param t2_pooled For the class: the pooled L-CV before any urban adjustment.
#' @param params For the class: the parameters of the fitted distribution, in a list.
#' @param provenance For the class: the `feh_provenance` record of how the curve was made.
#' @return A `PooledGrowthCurve` object. `x@weights` is the table of weights, `x@t2` and `x@t3`
#'   the pooled L-moment ratios, `x@kappa` and `x@beta` the GLO parameters. Evaluate it with
#'   [growth_factor()].
#' @examples
#' \dontrun{
#' group <- pooling_group(subject, stations)
#' curve <- pooled_growth_curve(group)
#' growth_factor(curve, c(10, 100))
#' }
#' @export
pooled_growth_curve <- function(group, urban = TRUE, distribution = "glo") {
  .check(S7::S7_inherits(group, PoolingGroup), "group must be a PoolingGroup")
  .check(is.character(distribution) && length(distribution) == 1L &&
           distribution %in% names(.dist_names),
         paste0("distribution must be one of ", paste(names(.dist_names), collapse = ", ")))
  if (identical(distribution, "kap")) {
    stop("A pooled Kappa curve is not implemented: it needs a pooled L-kurtosis, and neither FEH ",
         "report gives weights for one. Pool the L-CV and L-skew with another distribution, or ",
         "fit the Kappa to a single site with feh_single_site(dist = \"kap\").", call. = FALSE)
  }
  y25 <- identical(group@generation, "2025")
  co <- .feh_coef(if (y25) "pooling_2025" else "pooling_2008")
  m <- group@members
  w <- .pool_weights(m, group@gauged, co$values, group@generation)
  t2 <- sum(w$w_cv * m$t2)
  t3 <- sum(w$w_skew * m$t3)
  t2_pooled <- t2
  if (y25 && isTRUE(urban)) {
    s <- group@subject@values
    .check("URBEXT2015" %in% names(s),
           paste0("The 2025 urban adjustment of L-CV needs URBEXT2015 for the subject.",
                  .cd_vintage_hint(names(s), "URBEXT2015", "2025")))
    t2 <- t2 * co$values$lcv_urban_base^s[["URBEXT2015"]]
  }
  .check(is.finite(t2) && t2 > 0, "The pooled L-CV is not positive")
  .check(is.finite(t3) && abs(t3) < 1, "The pooled L-skew is outside -1 to 1 and has no GLO fit")
  kappa <- -t3
  beta <- if (abs(kappa) < 1e-8) {
    t2
  } else {
    t2 * kappa * sin(pi * kappa) / (kappa * pi * (kappa + t2) - t2 * sin(pi * kappa))
  }
  # Other distributions: fit to mean 1, L-CV t2 and L-skew t3. The growth factor is the quantile over
  # the median, so the scale of the index does not matter.
  params <- if (distribution == "glo") list() else
    unclass(.dist_fit(list(l1 = 1, l2 = t2, t2 = t2, t3 = t3, t4 = NA_real_), distribution))
  p <- group@provenance
  p$method <- "Pooled growth curve"
  p$sources <- unique(c(p$sources, co$id))
  p <- feh_step(p, "weights", paste0("L-CV and L-skew weighted by distance and record length ",
                                     if (y25) "(2025 update, no at-site enhancement), "
                                     else "(equations 8.7 to 8.15), ",
                                     if (group@gauged) "gauged subject" else "ungauged subject"),
                value = c(w_cv_first = w$w_cv[1L], w_skew_first = w$w_skew[1L]))
  p <- feh_step(p, "pooled L-moments", "Weighted averages of the stations' L-CV and L-skew (equation 8.6)",
                value = c(t2 = t2, t3 = t3))
  p <- feh_step(p, "GLO", "Parameters from the pooled ratios (equation 8.5, FEH Volume 3 equation 15.8)",
                value = c(kappa = kappa, beta = beta))
  if (y25) {
    p <- feh_step(p, "urban L-CV", paste0("Pooled L-CV times ", co$values$lcv_urban_base,
                                          " to the power of the subject's URBEXT2015; ",
                                          "L-skew is not adjusted"),
                  value = c(rural = t2_pooled, urban = t2))
    p <- feh_warning(p, paste0("The 2025 curve already carries the urban adjustment of L-CV. ",
                               "Multiply it by the urban QMED, with no further growth-curve ",
                               "adjustment (do not pass uaf to flood_quantile())."))
  }
  if (distribution == "glo") {
    p <- feh_warning(p, paste0("Equation 8.4 of SC050050 omits a minus in the exponent. The Volume 3 ",
                               "form (equation 15.6), which returns the fitted L-moments, is used."))
  } else {
    p <- feh_step(p, "distribution", paste0("The ", .dist_names[[distribution]],
                                            " distribution fitted to the pooled L-moments"),
                  value = unlist(params))
    p <- feh_warning(p, paste0("The FEH statistical method specifies the GLO. This ",
                               .dist_names[[distribution]], " growth curve is a standard ",
                               "L-moment fit and is not part of the FEH method."))
  }
  PooledGrowthCurve(weights = w, t2 = t2, t3 = t3, kappa = kappa, beta = beta, provenance = p,
                    t2_pooled = t2_pooled, distribution = distribution, params = params)
}

#' @rdname pooled_growth_curve
#' @export
PooledGrowthCurve <- S7::new_class(
  "PooledGrowthCurve", package = "reach.hydro",
  properties = list(weights = S7::class_data.frame, t2 = S7::class_numeric,
                    t3 = S7::class_numeric, kappa = S7::class_numeric, beta = S7::class_numeric,
                    provenance = S7::class_any,
                    t2_pooled = S7::new_property(S7::class_numeric, default = numeric(0)),
                    distribution = S7::new_property(S7::class_character, default = "glo"),
                    params = S7::new_property(S7::class_list, default = list())),
  validator = function(self) {
    if (!inherits(self@provenance, "feh_provenance")) {
      return("provenance must be a feh_provenance record")
    }
    NULL
  }
)

#' @exportS3Method print reach.hydro::PooledGrowthCurve
`print.reach.hydro::PooledGrowthCurve` <- function(x, ...) {
  cat("Pooled ", toupper(x@distribution), " growth curve\n", sep = "")
  cat("  L-CV ", format(round(x@t2, 4)), ", L-skew ", format(round(x@t3, 4)), "\n", sep = "")
  cat("  kappa ", format(round(x@kappa, 4)), ", beta ", format(round(x@beta, 4)), "\n", sep = "")
  z <- growth_factor(x, c(2, 10, 100))
  cat("  Growth factor at T = 2, 10, 100: ", paste(format(round(z, 3)), collapse = ", "), "\n",
      sep = "")
  print(x@provenance)
  invisible(x)
}

#' Growth factors from a pooled growth curve
#'
#' @param curve A [pooled_growth_curve()].
#' @param return_period Return periods in years, above 1 and not above 1000. The FEH says its
#'   procedures should not be applied beyond 1000 years (Volume 3, section 18.1.3).
#' @return The growth factors, which are 1 at 2 years.
#' @examples
#' \dontrun{
#' growth_factor(curve, c(2, 10, 100))
#' }
#' @export
growth_factor <- function(curve, return_period) {
  .check(S7::S7_inherits(curve, PooledGrowthCurve), "curve must be a pooled_growth_curve()")
  .check(is.numeric(return_period) && length(return_period) >= 1L && !anyNA(return_period) &&
           all(return_period > 1), "return_period must be years above 1")
  if (any(return_period > 1000)) {
    stop("The FEH procedures should not be applied beyond 1000 years (Volume 3, section 18.1.3).",
         call. = FALSE)
  }
  .curve_growth(curve, return_period)
}

# The growth factor of a pooled curve at the given return periods, for whichever distribution it uses.
.curve_growth <- function(curve, return_period) {
  if (identical(curve@distribution, "glo")) {
    return(.glo_growth(curve@kappa, curve@beta, return_period))
  }
  p <- 1 - 1 / return_period
  .dist_q(p, curve@params, curve@distribution) / .dist_q(0.5, curve@params, curve@distribution)
}

# The GLO growth curve of FEH Volume 3 equation 15.6, with no limit on the return period.
.glo_growth <- function(kappa, beta, return_period) {
  if (abs(kappa) < 1e-8) {
    1 + beta * log(return_period - 1)
  } else {
    1 + beta / kappa * (1 - (return_period - 1)^(-kappa))
  }
}

#' A flood quantile: QMED times the growth factor
#'
#' The index-flood method: the flood of a given return period is QMED multiplied by the growth
#' factor (Science Report SC050050, equation 8.16). For an urban catchment pass the urban
#' adjustment factor and give an as-rural QMED. The growth factor is then adjusted by
#' [urban_adjust_growth()], and QMED is scaled by the factor, as Volume 3 does in Chapter 18.
#'
#' The result carries no interval. The uncertainty of the growth curve is not given by the sources
#' held so far.
#'
#' @param qmed A one-site QMED estimate. For an urban catchment this is the as-rural estimate.
#' @param curve A [pooled_growth_curve()].
#' @param return_period The return period in years, one value.
#' @param uaf The urban adjustment factor from [urban_adjustment_factor()], or `NULL` for a rural
#'   catchment.
#' @return A [flood_estimate()] in m3/s with its provenance.
#' @examples
#' \dontrun{
#' flood_quantile(qmed, curve, 100)
#' }
#' @export
flood_quantile <- function(qmed, curve, return_period, uaf = NULL) {
  .check(S7::S7_inherits(qmed, FloodEstimate) && length(qmed@value) == 1L &&
           identical(qmed@quantity, "QMED"), "qmed must be one QMED estimate")
  .check(is.numeric(return_period) && length(return_period) == 1L, "return_period must be one value")
  z <- growth_factor(curve, return_period)
  q <- qmed@value
  y25 <- "pooling_2025" %in% curve@provenance$sources
  p <- feh_provenance(paste0(return_period, "-year flood"),
                      if (y25) "FEH 2025 (UKCEH, 2025), index-flood method"
                      else "FEH 2008 (SC050050), index-flood method",
                      inputs = list(qmed = q, return_period = return_period, uaf = uaf),
                      sources = unique(c(qmed@provenance$sources, curve@provenance$sources)))
  p <- feh_step(p, "growth factor", "From the pooled GLO growth curve", value = z)
  if (!is.null(uaf)) {
    z <- urban_adjust_growth(z, return_period, uaf)
    q <- q * uaf
    p <- feh_step(p, "urban adjustment", paste0("Growth factor by equation 18.4 and QMED scaled ",
                                                 "by the urban adjustment factor (FEH Volume 3)"),
                  value = c(uaf = uaf, growth = z))
    p <- feh_warning(p, if (y25) {
      paste0("A 2025 curve already carries the urban adjustment of L-CV. Passing uaf applies the ",
             "1999 adjustment on top and double counts it.")
    } else "The urban adjustment is the 1999 form, applied to a 2008 pooled curve.")
  }
  p <- feh_step(p, "quantile", if (y25) "QMED multiplied by the growth factor"
                else "QMED multiplied by the growth factor (equation 8.16)", value = q * z)
  p <- feh_warning(p, "No interval is given: the sources held do not give the growth curve's uncertainty.")
  flood_estimate(paste0(return_period, "-year flood"), q * z, "m3/s", p)
}
