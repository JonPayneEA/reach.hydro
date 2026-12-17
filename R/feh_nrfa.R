# ============================================================ #
# Tool:         feh_nrfa
# Description:  Reads the National River Flow Archive's Peak Flow Dataset (the folder of .cd3 and
#               .am files with its manifest) into a GaugedStations object. The files are read as
#               text and never run. Their checksums are checked against the manifest, and the
#               release is recorded
# Flode Module: reach.hydro
# Author:       Forecasting and Warning Team
# Created:      2026-12-06
# Tier:         1
# Inputs:       The NRFA peak flow zip, its https address, or an unpacked folder
# Outputs:      A validated GaugedStations object
# Dependencies: tools
# ============================================================ #

# The text between a "[NAME]" line and its "[END]" line, or NULL.
.nrfa_section <- function(lines, name) {
  start <- which(trimws(lines) == paste0("[", name, "]"))
  if (length(start) != 1L) return(NULL)
  rest <- lines[(start + 1L):length(lines)]
  end <- which(trimws(rest) == "[END]")
  if (!length(end)) return(NULL)
  rest[seq_len(end[1L] - 1L)]
}

# "KEY,value" lines to a named list of text, splitting at the first comma only.
.nrfa_pairs <- function(x) {
  x <- x[nzchar(trimws(x))]
  k <- trimws(sub(",.*$", "", x))
  v <- trimws(sub("^[^,]*,", "", x))
  stats::setNames(as.list(v), k)
}

.nrfa_read_cd3 <- function(path) {
  lines <- readLines(path, warn = FALSE, encoding = "latin1")
  num <- suppressWarnings(as.integer(trimws(.nrfa_section(lines, "STATION NUMBER"))))
  if (length(num) != 1L || is.na(num)) {
    stop("No station number in ", basename(path), call. = FALSE)
  }
  details <- .nrfa_pairs(.nrfa_section(lines, "CDS DETAILS"))
  d <- .nrfa_pairs(.nrfa_section(lines, "DESCRIPTORS"))
  suit <- .nrfa_pairs(.nrfa_section(lines, "SUITABILITY"))
  ngr <- function(key) {
    v <- suppressWarnings(as.numeric(trimws(strsplit(d[[key]], ",")[[1L]])))
    if (length(v) != 3L || anyNA(v[2:3])) {
      stop(key, " is not a grid reference with an easting and a northing in ", basename(path),
           call. = FALSE)
    }
    v[2:3]
  }
  centroid <- ngr("CENTROID NGR")
  outlet <- ngr("IHDTM NGR")
  # DTM AREA is the FEH descriptor AREA. The nominal area in the details is not used.
  names(d)[names(d) == "DTM AREA"] <- "AREA"
  d <- d[setdiff(names(d), c("IHDTM NGR", "CENTROID NGR"))]
  # RMED-1H and RMED1H are the same descriptor.
  names(d) <- .cd_normalise(names(d))
  values <- suppressWarnings(lapply(d, function(v) as.numeric(v)))
  # The archive marks a descriptor it does not have as -9999.
  values <- lapply(values, function(v) if (isTRUE(v == -9999)) NA_real_ else v)
  list(id = as.character(num),
       name = paste(c(details$NAME, details$LOCATION)[nzchar(c(details$NAME, details$LOCATION))],
                    collapse = " at "),
       descriptors = values, centroid = centroid, outlet = outlet,
       qmed = identical(toupper(suit$QMED), "YES"),
       pooling = identical(toupper(suit$POOLING), "YES"))
}

# Annual maxima by water year. The water year starts in October, as the file says, and is labelled
# by the year it starts in, as the archive's own amax.csv labels it. The hydrometric day starts
# at 09:00 GMT, so a peak before 09:00 on 1 October belongs to the water year that has just ended.
.nrfa_read_am <- function(path) {
  lines <- readLines(path, warn = FALSE, encoding = "latin1")
  yt <- .nrfa_pairs(.nrfa_section(lines, "AM Details"))[["Year Type"]]
  if (!identical(yt, "Water Year,Oct")) {
    stop("Annual maxima in ", basename(path), " are not by water year starting in October ",
         "(found '", yt, "'). Only that is supported.", call. = FALSE)
  }
  rejected <- .nrfa_section(lines, "AM Rejected")
  vals <- .nrfa_section(lines, "AM Values")
  vals <- vals[nzchar(trimws(vals))]
  parts <- strsplit(vals, ",")
  when <- as.POSIXct(sub("Z$", "", trimws(vapply(parts, `[`, character(1), 1L))),
                     format = "%Y-%m-%d %H:%M:%S", tz = "UTC")
  flow <- as.numeric(vapply(parts, `[`, character(1), 2L))
  if (anyNA(when) || anyNA(flow)) {
    stop("Annual maxima in ", basename(path), " have a date or flow that cannot be read.",
         call. = FALSE)
  }
  day <- when - 9 * 3600
  year <- as.integer(format(day, "%Y")) - as.integer(as.integer(format(day, "%m")) < 10L)
  if (anyDuplicated(year)) {
    stop("Annual maxima in ", basename(path), " have two peaks in water year ",
         paste(unique(year[duplicated(year)]), collapse = ", "), ".", call. = FALSE)
  }
  list(amax = stats::setNames(flow[order(year)], sort(year)),
       rejected = if (length(rejected)) {
         paste(sub(",.*$", "", trimws(rejected[nzchar(trimws(rejected))])), collapse = " ")
       } else {
         ""
       })
}

.nrfa_manifest <- function(dir) {
  path <- file.path(dir, "manifest.xml")
  if (!file.exists(path)) {
    stop("No manifest.xml in ", dir, ". Give the NRFA zip, or the folder it unpacks to.", call. = FALSE)
  }
  text <- paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  attr <- function(name) {
    m <- regmatches(text, regexec(paste0('<manifest[^>]*\\b', name, '="([^"]*)"'), text))[[1L]]
    if (length(m) == 2L) m[2L] else NA_character_
  }
  files <- regmatches(text, gregexpr('<file checksum="[0-9a-fA-F]{32}">[^<]+</file>', text))[[1L]]
  list(name = attr("name"), version = attr("version"), released = attr("released"),
       checksum = stats::setNames(
         tolower(sub('^<file checksum="([0-9a-fA-F]{32})">.*$', "\\1", files)),
         sub('^<file checksum="[0-9a-fA-F]{32}">([^<]+)</file>$', "\\1", files)))
}

# Where the files are. A folder is used as it is. A zip is unpacked, and an https address is first
# downloaded, both into the session's temporary folder, which the caller deletes on exit. Nothing is
# kept between sessions. A zip entry that would land outside the folder is refused. Returns the
# folder that holds manifest.xml.
# The download belongs to reach.io, which fetches the zip over https and unpacks it. This wrapper is
# the only place reach.hydro calls it, so tests can replace the network.
.nrfa_io_download <- function(url, dest_dir) {
  if (!requireNamespace("reach.io", quietly = TRUE) ||
      !"download_nrfa_peak_flows" %in% getNamespaceExports("reach.io")) {
    stop("Downloading the NRFA Peak Flow Dataset needs a version of the 'reach.io' package that has ",
         "download_nrfa_peak_flows(). Install it with remotes::install_github(\"JonPayneEA/reach.io\"), ",
         "or give a zip or a folder instead.", call. = FALSE)
  }
  reach.io::download_nrfa_peak_flows(url, dest_dir = dest_dir)
}

.nrfa_resolve <- function(source, scratch) {
  if (dir.exists(source)) return(source)
  if (grepl("^https://", source)) {
    return(tryCatch(.nrfa_io_download(source, file.path(scratch, "download")),
                    error = function(e) stop("Could not download ", source, ": ",
                                             conditionMessage(e), call. = FALSE)))
  }
  if (grepl("^[a-zA-Z]+://", source)) {
    stop("Only https addresses are read, not ", source, call. = FALSE)
  }
  zip <- source
  .check(file.exists(zip), paste0("No folder, zip file or https address at ", source))
  entries <- utils::unzip(zip, list = TRUE)$Name
  unsafe <- entries[grepl("(^|/)\\.\\.(/|$)", entries) | grepl("^(/|[A-Za-z]:)", entries)]
  if (length(unsafe)) {
    stop("The zip holds paths that leave its folder, such as ", unsafe[1L], ". It was not opened.",
         call. = FALSE)
  }
  out <- file.path(scratch, "peakflow")
  utils::unzip(zip, exdir = out)
  hit <- list.files(out, pattern = "^manifest\\.xml$", recursive = TRUE, full.names = TRUE)
  .check(length(hit) >= 1L, paste0("No manifest.xml inside ", source))
  dirname(hit[order(nchar(hit))][1L])
}

#' Read the NRFA Peak Flow Dataset
#'
#' Reads the National River Flow Archive's Peak Flow Dataset into a [gauged_stations()] object:
#' the catchment descriptors, the centroid and outlet grid references, and the annual maxima of
#' each station. Give it the archive's zip as downloaded, an https address of that zip, or a folder
#' it has been unpacked to. A zip or a download is unpacked into R's temporary folder and deleted
#' when the call ends, so there is nothing to store or manage. The package bundles no station data.
#' The files are read as text and never run.
#'
#' The checksum of each file read is compared with the manifest, so a corrupt or altered file is
#' an error. The release named in the manifest is kept in the object and in the provenance of
#' every estimate that uses it. Annual maxima are by water year starting in October, and each
#' value is named by the year its water year starts in, so 1975 is 1975/76. The hydrometric day
#' starts at 09:00 GMT, which decides the year of a peak near the turn of the water year. Years the archive lists as rejected are left out and kept
#' in the `rejected_years` column.
#'
#' The `AREA` descriptor is the file's `DTM AREA`. The archive writes a descriptor it does not have
#' as -9999, and that becomes `NA`. Any other value outside a descriptor's physical range stops the
#' read and names the station, because the package does not guess what it should be. The archive
#' has a few such values, which look like typing slips.
#'
#' @param dir The downloaded zip file, an `https://` address of it, or the folder that holds
#'   `manifest.xml`. The checksums are checked whichever you give.
#' @param suitable_for Which stations to read: `"pooling"` for those the archive judges suitable
#'   for pooling, `"qmed"` for those suitable for QMED (which includes the pooling ones), or
#'   `"all"`.
#' @param verify Check each file's checksum against the manifest. On by default.
#' @param invalid What to do with a descriptor value outside its physical range: `"error"`, the
#'   default, or `"na"`, which sets it to `NA` and warns, naming each one.
#' @return A `GaugedStations` object. Besides the descriptors, the table has `name`,
#'   `centroid_easting`, `centroid_northing`, `outlet_easting`, `outlet_northing` (metres),
#'   `qmed_suitable`, `pooling_suitable` and `rejected_years`.
#' @examples
#' \dontrun{
#' stations <- read_nrfa_peak_flows("NRFAPeakFlow_v15", suitable_for = "pooling")
#' stations
#' }
#' @export
read_nrfa_peak_flows <- function(dir, suitable_for = c("pooling", "qmed", "all"), verify = TRUE,
                                 invalid = c("error", "na")) {
  suitable_for <- match.arg(suitable_for)
  invalid <- match.arg(invalid)
  .check(is.character(dir) && length(dir) == 1L && !is.na(dir) && nzchar(dir),
         "dir must be a folder, a zip file or an https address")
  if (!dir.exists(dir)) {
    scratch <- tempfile("reach_nrfa_")
    dir.create(scratch)
    on.exit(unlink(scratch, recursive = TRUE, force = TRUE), add = TRUE)
    dir <- .nrfa_resolve(dir, scratch)
  }
  .check(is.logical(verify) && length(verify) == 1L && !is.na(verify), "verify must be TRUE or FALSE")
  man <- .nrfa_manifest(dir)
  cd3 <- list.files(dir, pattern = "\\.cd3$", recursive = TRUE, full.names = FALSE)
  .check(length(cd3) > 0L, paste0("No .cd3 files found under ", dir))
  stations <- lapply(cd3, function(f) c(.nrfa_read_cd3(file.path(dir, f)), list(file = f)))
  keep <- vapply(stations, function(s) {
    switch(suitable_for, pooling = s$pooling, qmed = s$qmed || s$pooling, all = TRUE)
  }, logical(1))
  stations <- stations[keep]
  .check(length(stations) > 0L, paste0("No stations are suitable for ", suitable_for))
  ids <- vapply(stations, `[[`, character(1), "id")
  if (anyDuplicated(ids)) {
    stop("Station numbers appear in more than one file: ",
         paste(unique(ids[duplicated(ids)]), collapse = ", "), call. = FALSE)
  }
  am <- lapply(stations, function(s) .nrfa_read_am(file.path(dir, sub("\\.cd3$", ".am", s$file))))
  if (verify) {
    read <- c(vapply(stations, `[[`, character(1), "file"),
              vapply(stations, function(s) sub("\\.cd3$", ".am", s$file), character(1)))
    expected <- man$checksum[read]
    unlisted <- read[is.na(expected)]
    if (length(unlisted)) {
      stop("Files not listed in the manifest: ", .some(unlisted), ". Use verify = FALSE only ",
           "if you accept files the manifest does not vouch for.", call. = FALSE)
    }
    actual <- unname(tools::md5sum(file.path(dir, read)))
    wrong <- read[actual != expected]
    if (length(wrong)) {
      stop("Checksum does not match the manifest for: ", .some(wrong),
           ". The files are corrupt or have been altered.", call. = FALSE)
    }
  }
  catalogue <- .cd_catalogue()$name
  keys <- unique(unlist(lapply(stations, function(s) names(s$descriptors))))
  keys <- c(intersect(catalogue, .cd_normalise(keys)),
            setdiff(.cd_normalise(keys), catalogue))
  column <- function(k) vapply(stations, function(s) {
    v <- s$descriptors[[k]]
    if (is.null(v)) NA_real_ else v
  }, numeric(1))
  tab <- data.frame(id = ids, name = vapply(stations, `[[`, character(1), "name"),
                    stringsAsFactors = FALSE)
  for (k in keys) tab[[k]] <- column(k)
  tab$centroid_easting <- vapply(stations, function(s) s$centroid[1L], numeric(1))
  tab$centroid_northing <- vapply(stations, function(s) s$centroid[2L], numeric(1))
  tab$outlet_easting <- vapply(stations, function(s) s$outlet[1L], numeric(1))
  tab$outlet_northing <- vapply(stations, function(s) s$outlet[2L], numeric(1))
  tab$qmed_suitable <- vapply(stations, `[[`, logical(1), "qmed")
  tab$pooling_suitable <- vapply(stations, `[[`, logical(1), "pooling")
  tab$rejected_years <- vapply(am, `[[`, character(1), "rejected")
  if (invalid == "na") {
    catalogue_tab <- .cd_catalogue()
    blanked <- character(0)
    for (k in intersect(names(tab), catalogue_tab$name)) {
      for (i in which(!is.na(tab[[k]]))) {
        if (length(.cd_range_problems(stats::setNames(tab[[k]][i], k), catalogue_tab))) {
          blanked <- c(blanked, paste0(tab$id[i], " ", k, "=", format(tab[[k]][i])))
          tab[[k]][i] <- NA_real_
        }
      }
    }
    if (length(blanked)) {
      warning("Descriptor values outside their physical range were set to NA: ", .some(blanked),
              ".", call. = FALSE)
    }
  }
  ord <- order(as.integer(tab$id))
  tab <- tab[ord, , drop = FALSE]
  rownames(tab) <- NULL
  amax <- stats::setNames(lapply(am, `[[`, "amax"), ids)[tab$id]
  release <- paste0(man$name, if (!is.na(man$released)) paste0(", released ", substr(man$released, 1, 10)))
  gauged_stations(tab, amax, release = release)
}
