# ============================================================ #
# Tool:         feh_provenance
# Description:  The provenance record carried by every flood estimate: the method and its
#               generation, the sources behind each coefficient, a checksum of the inputs, each
#               step taken and why, the seed, and any warnings. Printable, and written to YAML
# Flode Module: reach.hydro
# Author:       Forecasting and Warning Team
# Created:      2026-12-07
# Tier:         1
# Inputs:       The method, its inputs and the steps taken
# Outputs:      A feh_provenance list
# Dependencies: yaml
# ============================================================ #

#' A provenance record for a flood estimate
#'
#' Every estimate carries one, so it can be defended and reproduced: the method and its
#' generation, the source behind each coefficient, a checksum of the inputs, each step and the
#' reason for it, the seed of any simulation, and warnings. Estimates make their own; this is
#' for building one by hand or for testing.
#'
#' @param method The method, such as `"QMED from catchment descriptors"`.
#' @param generation The generation of the method, such as `"FEH 2008"`.
#' @param inputs A list of the inputs. Only a checksum is kept, so two estimates on the same inputs
#'   can be recognised without storing them.
#' @param sources A character vector of source identifiers from [feh_sources()], for the
#'   coefficients used.
#' @param seed The seed of any random draw, or `NULL`.
#' @return A `feh_provenance` list.
#' @examples
#' p <- feh_provenance("example method", "example generation", inputs = list(AREA = 36.7))
#' p <- feh_step(p, "adjustment", "scaled by a factor of 2", value = 2)
#' p
#' @export
feh_provenance <- function(method, generation, inputs = list(), sources = character(0),
                           seed = NULL) {
  .check(is.character(method) && length(method) == 1L, "method must be one piece of text")
  .check(is.character(generation) && length(generation) == 1L,
         "generation must be one piece of text")
  .check(is.list(inputs), "inputs must be a list")
  .check(is.character(sources), "sources must be a character vector")
  structure(
    list(method = method, generation = generation,
         package_version = as.character(utils::packageVersion("reach.hydro")),
         r_version = paste(R.version$major, R.version$minor, sep = "."),
         created = format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = "UTC"),
         inputs_md5 = .md5_text(yaml::as.yaml(.yaml_ready(inputs))),
         sources = sources, seed = seed, steps = list(), warnings = character(0)),
    class = "feh_provenance"
  )
}

#' Add a step or a warning to a provenance record
#'
#' @param x A `feh_provenance` record.
#' @param step A short name for the step, such as `"donor adjustment"`.
#' @param reason Why it was taken, in a sentence.
#' @param value The value or values the step produced, if any.
#' @param message The warning text.
#' @return The record, with the step or warning added.
#' @examples
#' p <- feh_provenance("m", "g")
#' p <- feh_step(p, "scale", "the catchment is urban", value = 1.1)
#' p <- feh_warning(p, "only 4 donors passed the screen")
#' p
#' @rdname feh_step
#' @export
feh_step <- function(x, step, reason, value = NULL) {
  .check(inherits(x, "feh_provenance"), "x must be a feh_provenance record")
  .check(is.character(step) && length(step) == 1L && nzchar(step), "step must be one name")
  .check(is.character(reason) && length(reason) == 1L, "reason must be one sentence")
  x$steps[[length(x$steps) + 1L]] <- list(step = step, reason = reason, value = value)
  x
}

#' @rdname feh_step
#' @export
feh_warning <- function(x, message) {
  .check(inherits(x, "feh_provenance"), "x must be a feh_provenance record")
  .check(is.character(message) && length(message) == 1L && nzchar(message),
         "message must be one piece of text")
  x$warnings <- c(x$warnings, message)
  x
}

#' Write and read a provenance record
#'
#' Writes the record as YAML, with every number exact, and reads it back.
#'
#' @param x A `feh_provenance` record.
#' @param path The file to write or read.
#' @return `write_provenance()` returns `path`, invisibly. `read_provenance()` returns the record.
#' @examples
#' p <- feh_step(feh_provenance("m", "g", inputs = list(a = 1)), "s", "because", value = 1 / 3)
#' path <- tempfile(fileext = ".yml")
#' write_provenance(p, path)
#' identical(read_provenance(path)$steps[[1]]$value, 1 / 3)
#' @rdname write_provenance
#' @export
write_provenance <- function(x, path) {
  .check(inherits(x, "feh_provenance"), "x must be a feh_provenance record")
  .check(is.character(path) && length(path) == 1L, "path must be a file path")
  text <- yaml::as.yaml(.yaml_ready(unclass(x)))
  writeBin(charToRaw(enc2utf8(paste0("# reach.hydro provenance\n", text))), path)
  invisible(path)
}

#' @rdname write_provenance
#' @export
read_provenance <- function(path) {
  .check(is.character(path) && length(path) == 1L && file.exists(path),
         "path must identify an existing provenance file")
  text <- readLines(path, warn = FALSE)
  .check(!any(grepl("!expr", text, fixed = TRUE)), "YAML !expr expressions are not permitted")
  x <- yaml::yaml.load(paste(text, collapse = "\n"), eval.expr = FALSE)
  .check(is.list(x) && all(c("method", "generation", "inputs_md5") %in% names(x)),
         "The file is not a provenance record")
  x$warnings <- as.character(unlist(x$warnings))
  x$sources <- as.character(unlist(x$sources))
  structure(x, class = "feh_provenance")
}

#' @export
print.feh_provenance <- function(x, ...) {
  cat("Provenance: ", x$method, " (", x$generation, ")\n", sep = "")
  cat("  reach.hydro ", x$package_version, ", R ", x$r_version, ", ", x$created, " UTC\n", sep = "")
  cat("  Inputs checksum: ", x$inputs_md5, "\n", sep = "")
  if (!is.null(x$seed)) cat("  Seed: ", x$seed, "\n", sep = "")
  cat("  Sources: ", if (length(x$sources)) paste(x$sources, collapse = ", ") else "none", "\n",
      sep = "")
  for (s in x$steps) cat("  Step - ", s$step, ": ", s$reason, "\n", sep = "")
  for (w in x$warnings) cat("  Warning: ", w, "\n", sep = "")
  invisible(x)
}
