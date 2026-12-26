# ============================================================ #
# Tool:         set_catchment
# Description:  Changes settings in a catchment's rain.yml and site.yml by name, without
#               editing the files: the same keys, written in place
# Flode Module: reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-12-16
# Tier:         1
# Inputs:       A catchment's folder and named settings
# Outputs:      The settings files, changed in place
# Dependencies: yaml
# ============================================================ #

#' Change a catchment's settings by name
#'
#' Writes settings into a catchment folder's `rain.yml` and `site.yml` without editing the
#' files by hand. A setting goes where it belongs: `gauge_ids` in `rain.yml`, `effort` in
#' `site.yml`, and `area_km2` and `step_hours` in both, as they are in both files. The line
#' in the file is replaced (its comment goes with it); a setting the short `site.yml` leaves
#' out is added at the end, where the file reads it at the top level.
#'
#' Two arguments stand for pairs: `period = c(from, to)` sets `period_from` and `period_to`
#' in `rain.yml`. A setting's name is the one in the files, listed with their defaults in
#' `system.file("examples", "site.yml", package = "reach.hydro")` and
#' `system.file("examples", "rain.yml", package = "reach.forcing")`.
#' A name in neither is refused. Values are checked when a module reads the file, as always.
#'
#' [new_catchment()] takes the same arguments, to set a catchment up in one call.
#'
#' @param folder A catchment's folder, from [new_catchment()].
#' @param ... Settings by name, such as `area_km2 = 52.3`, `gauge_ids = c("254336TP",
#'   "SS92F014")`, `calibration = c("2016-10-01", "2021-09-30 23:45")`, `effort = "quick"`
#'   or `flood_response = TRUE`. `NULL` writes `null`.
#' @return The names of the settings written, with the files, invisibly.
#' @seealso [new_catchment()]
#' @export
#' @examples
#' folder <- new_catchment(file.path(tempdir(), "set_example"))
#' set_catchment(folder, area_km2 = 52.3, step_hours = 0.25,
#'               period = c("2015-10-01", "2024-10-01"), flood_response = TRUE)
#' readLines(file.path(folder, "site.yml"), n = 12)
set_catchment <- function(folder, ...) {
  .check(is.character(folder) && length(folder) == 1 && dir.exists(folder),
         "folder must be a catchment's folder that exists")
  args <- list(...)
  if (!length(args)) return(invisible(character(0)))
  .check(!is.null(names(args)) && all(nzchar(names(args))), "Every setting must be named")
  .check(!anyDuplicated(names(args)), "A setting is given twice")
  if ("period" %in% names(args)) {
    p <- args$period
    .check(length(p) == 2, "period must be c(from, to)")
    args$period <- NULL
    args <- c(args, list(period_from = as.character(p[1]), period_to = as.character(p[2])))
  }
  rain_keys <- rain_setting_names()
  site_keys <- names(.site_keys)
  unknown <- setdiff(names(args), c(rain_keys, site_keys))
  .check(!length(unknown), paste0(
    "Not a setting of rain.yml or site.yml: ", paste(unknown, collapse = ", "),
    ". Check the spelling against the examples' files."))
  files <- c(rain = file.path(folder, "rain.yml"), site = file.path(folder, "site.yml"))
  written <- character(0)
  for (key in names(args)) {
    value <- .yml_value(args[[key]])
    for (which in c("rain", "site")) {
      keys <- if (which == "rain") rain_keys else site_keys
      if (!key %in% keys) next
      .check(file.exists(files[[which]]), paste0("There is no ", basename(files[[which]]),
                                                 " in ", folder, " to set ", key, " in"))
      path <- if (which == "site") .site_keys[[key]] else key
      .set_yml_key(files[[which]], key, value, group = if (length(path) == 2) path[1])
      written <- c(written, stats::setNames(basename(files[[which]]), key))
    }
  }
  invisible(written)
}

# One line of YAML for an R value: text quoted, logicals true or false, vectors as [a, b],
# NULL and NA as null.
.yml_value <- function(x) {
  if (is.null(x) || (length(x) == 1 && is.na(x))) return("null")
  one <- function(v) {
    if (is.logical(v)) tolower(as.character(v))
    else if (is.numeric(v)) format(v, digits = 15, trim = TRUE)
    else paste0("\"", gsub("\"", "\\\\\"", as.character(v)), "\"")
  }
  # A list of vectors, such as a window of blocks: list(c("2010-10-01", "2012-09-30"), ...)
  if (is.list(x)) {
    .check(all(vapply(x, is.atomic, TRUE)),
           "A setting set here must be a number, text, TRUE or FALSE, a vector of them, or a list of vectors")
    return(paste0("[", paste(vapply(x, function(v) .yml_value(I(v)), ""), collapse = ", "), "]"))
  }
  .check(is.atomic(x), "A setting set here must be a number, text, TRUE or FALSE, a vector of them, or a list of vectors")
  if (length(x) == 1 && !inherits(x, "AsIs")) return(one(x))
  paste0("[", paste(vapply(x, one, ""), collapse = ", "), "]")
}

# Replaces the first uncommented line for `key` (and any lines indented under it), or adds the
# key at the end of its group, or of the file. The file must still be valid YAML afterwards, or it is put back.
.set_yml_key <- function(file, key, value, group = NULL) {
  lines <- readLines(file, warn = FALSE)
  at <- grep(paste0("^\\s*", key, ":(\\s|$)"), lines)[1]
  new <- if (is.na(at) && !is.null(group)) {
    # A setting that sits inside a group (data: rain) goes at the end of that group.
    g <- grep(paste0("^", group, ":"), lines)[1]
    .check(!is.na(g), paste0("There is no ", group, ": group in ", basename(file)))
    end <- g
    while (end < length(lines) && (grepl("^\\s+\\S", lines[end + 1]) || !nzchar(lines[end + 1]) ||
                                   grepl("^\\s*#", lines[end + 1]))) end <- end + 1
    while (end > g && !grepl("^\\s+\\S", lines[end])) end <- end - 1
    c(lines[seq_len(end)], paste0("  ", key, ": ", value), lines[-seq_len(end)])
  } else if (is.na(at)) {
    c(lines, if (length(lines) && nzchar(lines[length(lines)])) "", paste0(key, ": ", value))
  } else {
    indent <- sub("^(\\s*).*", "\\1", lines[at])
    deeper <- integer(0)
    i <- at + 1
    while (i <= length(lines) && grepl("^\\s+\\S", lines[i]) && !grepl("^\\s*#", lines[i]) &&
           nchar(sub("^(\\s*).*", "\\1", lines[i])) > nchar(indent)) {
      deeper <- c(deeper, i)
      i <- i + 1
    }
    lines[at] <- paste0(indent, key, ": ", value)
    if (length(deeper)) lines[-deeper] else lines
  }
  writeLines(new, file)
  ok <- tryCatch({ yaml::read_yaml(file); TRUE }, error = function(e) FALSE)
  if (!ok) {
    writeLines(lines, file)
    stop("Setting ", key, " would leave ", basename(file), " unreadable, so it is unchanged.",
         call. = FALSE)
  }
  invisible(file)
}
