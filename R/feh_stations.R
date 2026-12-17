# ============================================================ #
# Tool:         feh_stations
# Description:  A validated table of gauged stations with their catchment descriptors and annual
#               maxima, the input to pooling. Nothing is bundled: the table is built from files
#               the user supplies, so the data's release and terms stay with the user
# Flode Module: reach.hydro
# Author:       Forecasting and Warning Team
# Created:      2026-12-07
# Tier:         1
# Inputs:       A station table (id, name, descriptors) and annual maxima by station
# Outputs:      A validated GaugedStations object
# Dependencies: S7
# ============================================================ #

#' Gauged stations for pooling
#'
#' A validated set of gauged stations: each with an identifier, catchment descriptors and a series
#' of annual maxima. This is the input to pooling group formation. The package ships no station
#' data. Build the object from data you hold, such as the National River Flow Archive's peak flow
#' dataset and descriptor table, and say which release it is.
#'
#' @param stations A data frame with one row per station. It needs `id`. It may have `name`,
#'   `easting` and `northing`, and any descriptor columns from [descriptor_catalogue()]. A descriptor
#'   a station lacks is `NA`. Descriptor names are matched without case or hyphens.
#' @param amax The annual maxima, in m3/s. Either a named list of numeric vectors keyed by station
#'   `id` (the names of each vector may be the water years), or a data frame with columns `id`,
#'   `year` and `flow`.
#' @param release A short text naming the data release, such as the archive's version. It is kept
#'   and recorded in the provenance of every estimate that uses the stations.
#' @return A `GaugedStations` object. `x@stations` is the table, `x@amax` the named list of annual
#'   maxima and `x@release` the release text.
#' @examples
#' stations <- data.frame(id = c("A", "B"), name = c("Alpha", "Beta"),
#'                        AREA = c(40, 85), SAAR = c(900, 1100), BFIHOST = c(0.4, 0.5))
#' amax <- list(A = c(12, 18, 9, 22, 15), B = c(30, 41, 28, 55, 36, 33))
#' gs <- gauged_stations(stations, amax, release = "example, not real data")
#' gs
#' record_length(gs)
#' @export
gauged_stations <- function(stations, amax, release = NA_character_) {
  .check(is.data.frame(stations), "stations must be a data frame")
  problems <- character(0)
  names(stations) <- vapply(names(stations), function(n) {
    key <- .cd_normalise(n)
    if (key %in% .cd_catalogue()$name) key else n
  }, character(1), USE.NAMES = FALSE)
  if (!"id" %in% names(stations)) {
    stop("stations needs an id column", call. = FALSE)
  }
  stations$id <- as.character(stations$id)
  if (anyNA(stations$id) || any(!nzchar(stations$id))) {
    problems <- c(problems, "Every station needs an id.")
  }
  if (anyDuplicated(stations$id)) {
    problems <- c(problems, paste0("Station ids given more than once: ",
                                   paste(unique(stations$id[duplicated(stations$id)]),
                                         collapse = ", "), "."))
  }
  amax <- .amax_list(amax)
  missing_series <- setdiff(stations$id, names(amax))
  extra_series <- setdiff(names(amax), stations$id)
  if (length(missing_series)) {
    problems <- c(problems, paste0("No annual maxima for: ", .some(missing_series), "."))
  }
  if (length(extra_series)) {
    problems <- c(problems, paste0("Annual maxima for stations not in the table: ",
                                   .some(extra_series), "."))
  }
  for (nm in intersect(names(amax), stations$id)) {
    x <- amax[[nm]]
    if (!is.numeric(x) || anyNA(x) || any(!is.finite(x)) || any(x < 0) || !any(x > 0)) {
      problems <- c(problems, paste0("Annual maxima for ", nm,
                                     " must be finite, not negative, and not all zero."))
    }
  }
  catalogue <- .cd_catalogue()
  descriptor_cols <- intersect(names(stations), catalogue$name)
  for (col in descriptor_cols) {
    v <- stations[[col]]
    if (!is.numeric(v)) {
      problems <- c(problems, paste0("Column ", col, " must be numeric."))
      next
    }
    for (i in which(!is.na(v))) {
      p <- .cd_range_problems(stats::setNames(v[i], col), catalogue)
      if (length(p)) problems <- c(problems, paste0("Station ", stations$id[i], ": ", p))
    }
  }
  .check(length(release) == 1L && (is.na(release) || is.character(release)),
         "release must be one piece of text")
  .stop_with_problems(problems, "The gauged stations are not valid.")
  amax <- amax[stations$id]
  GaugedStations(stations = stations, amax = amax, release = as.character(release))
}

# At most six names, then a count, so a long list does not bury the message.
.some <- function(x) {
  if (length(x) <= 6L) return(paste(x, collapse = ", "))
  paste0(paste(x[1:6], collapse = ", "), " and ", length(x) - 6L, " more")
}

# A data frame of id, year and flow becomes a named list of flows, each named by year.
.amax_list <- function(amax) {
  if (is.data.frame(amax)) {
    .check(all(c("id", "year", "flow") %in% names(amax)),
           "An annual maxima data frame needs the columns id, year and flow")
    amax$id <- as.character(amax$id)
    return(lapply(split(amax, amax$id), function(d) {
      d <- d[order(d$year), ]
      stats::setNames(as.numeric(d$flow), d$year)
    }))
  }
  .check(is.list(amax) && !is.null(names(amax)) && all(nzchar(names(amax))),
         "amax must be a named list keyed by station id, or a data frame")
  amax
}

#' @rdname gauged_stations
#' @export
GaugedStations <- S7::new_class(
  "GaugedStations", package = "reach.hydro",
  properties = list(stations = S7::class_data.frame, amax = S7::class_list,
                    release = S7::class_character),
  validator = function(self) {
    if (!all(self@stations$id %in% names(self@amax))) return("every station needs annual maxima")
    NULL
  }
)

#' Record length of each station
#'
#' @param x A `GaugedStations` object.
#' @return A named integer vector: the number of annual maxima for each station.
#' @examples
#' gs <- gauged_stations(data.frame(id = "A"), list(A = c(5, 7, 6)))
#' record_length(gs)
#' @export
record_length <- function(x) {
  .check(S7::S7_inherits(x, GaugedStations), "x must be a GaugedStations object")
  vapply(x@amax, length, integer(1))
}

#' Catchment descriptors of one station
#'
#' @param x A `GaugedStations` object.
#' @param id The station's identifier.
#' @return A [catchment_descriptors()] object holding the descriptors the station has. A station
#'   with none is an error.
#' @examples
#' gs <- gauged_stations(data.frame(id = "A", AREA = 40, SAAR = 900), list(A = c(5, 7, 6)))
#' station_descriptors(gs, "A")
#' @export
station_descriptors <- function(x, id) {
  .check(S7::S7_inherits(x, GaugedStations), "x must be a GaugedStations object")
  .check(is.character(id) && length(id) == 1L && id %in% x@stations$id,
         "id must be the identifier of one station in x")
  row <- x@stations[x@stations$id == id, , drop = FALSE]
  cols <- intersect(names(row), .cd_catalogue()$name)
  have <- cols[!vapply(row[cols], is.na, logical(1))]
  .check(length(have) > 0L, paste0("Station ", id, " has no catchment descriptors"))
  site <- list(id = id)
  if ("name" %in% names(row) && !is.na(row$name)) site$name <- as.character(row$name)
  for (k in c("easting", "northing")) {
    if (k %in% names(row) && !is.na(row[[k]])) site[[k]] <- as.numeric(row[[k]])
  }
  site$source <- if (is.na(x@release)) "gauged stations" else x@release
  catchment_descriptors(stats::setNames(as.list(unlist(row[have])), have), site = site)
}

#' @exportS3Method print reach.hydro::GaugedStations
`print.reach.hydro::GaugedStations` <- function(x, ...) {
  n <- nrow(x@stations)
  cat("Gauged stations: ", n, " station", if (n != 1L) "s", ", ",
      sum(record_length(x)), " station-years\n", sep = "")
  cat("  Release: ", if (is.na(x@release)) "not stated" else x@release, "\n", sep = "")
  cols <- intersect(names(x@stations), .cd_catalogue()$name)
  cat("  Descriptors: ", if (length(cols)) paste(cols, collapse = ", ") else "none", "\n", sep = "")
  invisible(x)
}
