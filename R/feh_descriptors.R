# ============================================================ #
# Tool:         feh_descriptors
# Description:  Typed catchment descriptors (CDs) for the FEH methods: a validated object, a
#               catalogue of the descriptor names, and range checks that report every problem
#               at once
# Flode Module: reach.hydro
# Author:       Forecasting and Warning Team
# Created:      2026-12-07
# Tier:         1
# Inputs:       Named descriptor values, a one-row data frame, or a named list
# Outputs:      A validated CatchmentDescriptors object
# Dependencies: S7
# ============================================================ #

# The descriptors the package knows, with units and PHYSICAL bounds. The bounds are what a value
# cannot be (a proportion above 1, a negative area), not limits taken from a source document. The
# names and units come from the FEH's descriptor list and must be checked against it when the
# methods that use them are written; each method checks the descriptors it needs. A descriptor
# not in this table is refused unless the caller says it is allowed, so a misspelt name never
# passes silently.
#
# Vintages are different quantities. SAAR is the 1961 to 1990 average, which UKCEH (2025) renames
# SAAR6190 to remove the ambiguity. SAAR9120, FARL2015, URBEXT2015 and BFIHOST19SCALED are newer
# descriptors, listed in "New FEH Catchment Descriptors 2025" (Vesuviano et al., issue 3.2,
# 2025-07-08). The equations in this package were fitted with the older vintages and must not be
# given the newer ones, so the catalogue keeps every name apart and never converts between them.
.cd_catalogue <- function() {
  row <- function(name, unit, lower, upper, strict, what) {
    data.frame(name = name, unit = unit, lower = lower, upper = upper, strict = strict,
               description = what, stringsAsFactors = FALSE)
  }
  rbind(
    row("AREA", "km2", 0, Inf, TRUE, "Catchment drainage area"),
    row("ALTBAR", "m", -Inf, Inf, FALSE, "Mean catchment altitude"),
    row("ASPBAR", "degrees", 0, 360, FALSE, "Mean catchment aspect"),
    row("ASPVAR", "1", 0, 1, FALSE, "Invariability of catchment aspect"),
    row("BFIHOST", "1", 0, 1, FALSE, "Baseflow index from HOST soil classes (original)"),
    row("BFIHOST19", "1", 0, 1, FALSE, "Baseflow index from HOST soil classes, revised 2019"),
    row("BFIHOST19SCALED", "1", 0, 1, FALSE,
        "BFIHOST19 from the 29 soil classes only, surface water removed and the rest rescaled"),
    row("DPLBAR", "km", 0, Inf, TRUE, "Mean drainage path length"),
    row("DPSBAR", "m/km", 0, Inf, FALSE, "Mean drainage path slope"),
    row("FARL", "1", 0, 1, FALSE, "Flood attenuation by reservoirs and lakes (original)"),
    row("FARL2015", "1", 0, 1, FALSE,
        "Flood attenuation by reservoirs and lakes, from 2014 to 2015 land cover data"),
    row("FPEXT", "1", 0, 1, FALSE, "Floodplain extent"),
    row("LDP", "km", 0, Inf, TRUE, "Longest drainage path"),
    row("PROPWET", "1", 0, 1, FALSE, "Proportion of time soils are wet"),
    row("RMED1H", "mm", 0, Inf, TRUE, "Median annual maximum 1-hour rainfall"),
    row("RMED1D", "mm", 0, Inf, TRUE, "Median annual maximum 1-day rainfall"),
    row("RMED2D", "mm", 0, Inf, TRUE, "Median annual maximum 2-day rainfall"),
    row("SAAR", "mm", 0, Inf, TRUE, "Standard average annual rainfall, 1961 to 1990 (SAAR6190)"),
    row("SAAR4170", "mm", 0, Inf, TRUE, "Standard average annual rainfall, 1941 to 1970"),
    row("SAAR6190", "mm", 0, Inf, TRUE, "Standard average annual rainfall, 1961 to 1990 (the FEH's SAAR)"),
    row("SAAR9120", "mm", 0, Inf, TRUE, "Average annual rainfall, 1991 to 2020"),
    row("SPRHOST", "%", 0, 100, FALSE, "Standard percentage runoff from HOST soil classes"),
    row("URBCONC1990", "1", 0, 1, FALSE, "Concentration of urban and suburban land cover, 1990"),
    row("URBCONC2000", "1", 0, 1, FALSE, "Concentration of urban and suburban land cover, 2000"),
    row("URBEXT1990", "1", 0, 1, FALSE, "Extent of urban and suburban land cover, 1990"),
    row("URBEXT2000", "1", 0, 1, FALSE, "Extent of urban and suburban land cover, 2000"),
    row("URBEXT2015", "1", 0, 1, FALSE, "Extent of urban and suburban land cover, 2014 to 2015"),
    row("URBLOC1990", "1", 0, Inf, FALSE, "Location of urban and suburban land cover, 1990"),
    row("URBLOC2000", "1", 0, Inf, FALSE, "Location of urban and suburban land cover, 2000")
  )
}

#' The catchment descriptors the package knows
#'
#' Lists each descriptor with its unit, the physical bounds a value is checked against, and a
#' short description. The bounds say what a value cannot be, such as a proportion above 1. They
#' are not limits taken from a source document. [catchment_descriptors()] checks values against
#' this table.
#'
#' @return A data frame with columns `name`, `unit`, `lower`, `upper`, `strict` (`TRUE` when the
#'   lower bound is excluded) and `description`.
#' @examples
#' descriptor_catalogue()
#' @export
descriptor_catalogue <- function() .cd_catalogue()

# Names are matched without case or hyphens, so the FEH Web Service's RMED-1H and a typed
# rmed1h both mean RMED1H.
.cd_normalise <- function(x) toupper(gsub("[-_ ]", "", x))

#' Catchment descriptors
#'
#' The catchment descriptors (CDs) a flood estimation method needs, as one validated object.
#' Values are checked against the physical bounds in [descriptor_catalogue()], and every problem
#' is reported together, by name.
#'
#' @param values Named numeric vector, named list or one-row data frame of descriptor values. Names
#'   are matched without case or hyphens, so `RMED-1H` and `rmed1h` are the same descriptor.
#' @param ... Further descriptors as named scalars, such as `AREA = 36.7`.
#' @param site A named list describing the site: any of `id`, `name`, `easting`, `northing` and
#'   `source`. It is kept with the values and recorded in the provenance of any estimate.
#' @param allow_unknown Keep descriptors that are not in the catalogue, unchecked. Off by default, so
#'   a misspelt name is an error. Newer descriptors, such as ones a later FEH release adds, need it.
#' @return A `CatchmentDescriptors` object. `x@values` holds the named numeric values and `x@site`
#'   the site list.
#' @examples
#' cds <- catchment_descriptors(AREA = 36.7, SAAR = 1250, BFIHOST = 0.42, FARL = 0.98,
#'                              site = list(id = "12345", name = "Example at Gauge"))
#' cds
#' cds@values[["SAAR"]]
#' @export
catchment_descriptors <- function(values = NULL, ..., site = list(), allow_unknown = FALSE) {
  given <- .cd_collect(values, list(...))
  catalogue <- .cd_catalogue()
  problems <- character(0)
  names(given) <- .cd_normalise(names(given))
  if (anyDuplicated(names(given))) {
    problems <- c(problems, paste0("Descriptors given more than once: ",
                                   paste(unique(names(given)[duplicated(names(given))]),
                                         collapse = ", "), "."))
  }
  unknown <- setdiff(names(given), catalogue$name)
  if (length(unknown) && !isTRUE(allow_unknown)) {
    problems <- c(problems, paste0("Descriptors the package does not know: ",
                                   paste(unknown, collapse = ", "),
                                   ". Check the spelling, or use allow_unknown = TRUE."))
  }
  problems <- c(problems, .cd_range_problems(given, catalogue))
  .check(is.list(site), "site must be a named list")
  if (length(site)) {
    .check(!is.null(names(site)) && all(nzchar(names(site))), "site must be a named list")
    bad <- setdiff(names(site), c("id", "name", "easting", "northing", "source"))
    if (length(bad)) {
      problems <- c(problems, paste0("site keys the package does not know: ",
                                     paste(bad, collapse = ", "), "."))
    }
  }
  .stop_with_problems(problems, "The catchment descriptors are not valid.")
  CatchmentDescriptors(values = given, site = site)
}

# Turns the accepted inputs into one named numeric vector, or stops saying what it was given.
.cd_collect <- function(values, dots) {
  parts <- list()
  if (!is.null(values)) {
    if (is.data.frame(values)) {
      .check(nrow(values) == 1L, "A data frame of descriptors must have exactly one row")
      values <- as.list(values)
    }
    .check(!is.null(names(values)) && all(nzchar(names(values))),
           "values must be named: give each descriptor its name")
    parts <- c(parts, as.list(values))
  }
  if (length(dots)) {
    .check(!is.null(names(dots)) && all(nzchar(names(dots))),
           "Descriptors given in ... must all be named, such as AREA = 36.7")
    parts <- c(parts, dots)
  }
  .check(length(parts) > 0L, "No descriptors given")
  ok <- vapply(parts, function(v) is.numeric(v) && length(v) == 1L, logical(1))
  if (!all(ok)) {
    stop("Each descriptor must be one number. Not numbers: ",
         paste(names(parts)[!ok], collapse = ", "), call. = FALSE)
  }
  stats::setNames(vapply(parts, as.numeric, numeric(1)), names(parts))
}

# Missing and out-of-range values, one message each.
.cd_range_problems <- function(values, catalogue) {
  problems <- character(0)
  for (nm in names(values)) {
    v <- values[[nm]]
    if (is.na(v) || !is.finite(v)) {
      problems <- c(problems, paste0(nm, " is missing or not finite."))
      next
    }
    k <- match(nm, catalogue$name)
    if (is.na(k)) next
    lo <- catalogue$lower[k]
    hi <- catalogue$upper[k]
    below <- if (catalogue$strict[k]) v <= lo else v < lo
    if (below || v > hi) {
      problems <- c(problems, sprintf("%s is %s, outside its physical range (%s%s to %s, %s).",
                                      nm, format(v), if (catalogue$strict[k]) "above " else "",
                                      format(lo), format(hi), catalogue$unit[k]))
    }
  }
  problems
}

#' @rdname catchment_descriptors
#' @export
CatchmentDescriptors <- S7::new_class(
  "CatchmentDescriptors", package = "reach.hydro",
  properties = list(values = S7::class_numeric, site = S7::class_list),
  validator = function(self) {
    if (is.null(names(self@values)) || anyNA(names(self@values))) {
      return("values must be a named numeric vector")
    }
    NULL
  }
)

#' @exportS3Method print reach.hydro::CatchmentDescriptors
`print.reach.hydro::CatchmentDescriptors` <- function(x, ...) {
  cat("Catchment descriptors")
  if (!is.null(x@site$name)) cat(" for ", x@site$name, sep = "")
  if (!is.null(x@site$id)) cat(" (", x@site$id, ")", sep = "")
  cat("\n")
  catalogue <- .cd_catalogue()
  unit <- catalogue$unit[match(names(x@values), catalogue$name)]
  unit[is.na(unit)] <- "unchecked"
  width <- max(nchar(names(x@values)))
  for (i in seq_along(x@values)) {
    cat("  ", formatC(names(x@values)[i], width = -width), "  ",
        formatC(format(x@values[[i]]), width = 10), "  ", unit[i], "\n", sep = "")
  }
  invisible(x)
}

# Stops with every problem listed, as the settings readers do.
.stop_with_problems <- function(problems, intro) {
  if (length(problems)) {
    stop(intro, "\n", paste0("  - ", problems, collapse = "\n"), call. = FALSE)
  }
  invisible(TRUE)
}
