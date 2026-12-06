# ============================================================ #
# Tool:         feh_coefficients
# Description:  The registry that stops an unverified coefficient reaching an estimate. Every
#               fitted coefficient lives in a YAML file in inst/feh, with the source document,
#               the equation or table it came from, who checked it and the worked example it
#               reproduces. A coefficient without all of that cannot be loaded
# Flode Module: reach.hydro
# Author:       Forecasting and Warning Team
# Created:      2026-12-07
# Tier:         1
# Inputs:       YAML files describing coefficients and their sources
# Outputs:      Coefficient lists, and a table of the sources
# Dependencies: yaml
# ============================================================ #

# Fields every coefficient file must give. There is no switch to load one that lacks them: a
# method whose coefficients are not verified raises a not-implemented error, and is never run on
# a guess.
.coef_required <- c("id", "title", "citation", "location", "verified", "verified_by",
                    "verified_on", "worked_example", "values")

.feh_dir <- function() system.file("feh", package = "reach.hydro")

# Reads one coefficient file and lists what is wrong with it, or returns it.
.coef_read <- function(path) {
  text <- readLines(path, warn = FALSE)
  if (any(grepl("!expr", text, fixed = TRUE))) {
    return(list(file = path, problems = "YAML !expr expressions are not permitted"))
  }
  x <- tryCatch(yaml::yaml.load(paste(text, collapse = "\n"), eval.expr = FALSE),
                error = function(e) NULL)
  if (!is.list(x)) return(list(file = path, problems = "The file is not valid YAML"))
  problems <- character(0)
  absent <- setdiff(.coef_required, names(x))
  if (length(absent)) problems <- c(problems, paste("missing:", paste(absent, collapse = ", ")))
  text_fields <- c("id", "title", "citation", "location", "verified_by", "verified_on",
                   "worked_example")
  for (f in intersect(text_fields, names(x))) {
    v <- x[[f]]
    if (!is.character(v) || length(v) != 1L || !nzchar(trimws(v))) {
      problems <- c(problems, paste(f, "must be given as text"))
    }
  }
  if ("verified" %in% names(x) && !isTRUE(x$verified)) {
    problems <- c(problems, "verified is not true")
  }
  if ("values" %in% names(x) &&
      (!is.list(x$values) || is.null(names(x$values)) || !length(x$values))) {
    problems <- c(problems, "values must be a named list of coefficients")
  }
  list(file = path, entry = x, problems = problems)
}

#' The sources behind the package's coefficients
#'
#' Lists every coefficient file the package holds: the source document, the equation or table it
#' came from, who verified it and whether it is usable. A coefficient is usable only when its
#' file names the source and location, says who verified it and when, records the worked example
#' it reproduces, and says `verified: true`. A method whose coefficients are not usable raises a
#' not-implemented error. It is never run on a value that has not been checked.
#'
#' @param dir A folder of coefficient files. The default is the package's own.
#' @return A data frame with one row per file: `id`, `title`, `citation`, `location`,
#'   `verified_by`, `verified_on`, `usable` and `problems`. It has no rows when there are none.
#' @examples
#' feh_sources()
#' @export
feh_sources <- function(dir = .feh_dir()) {
  files <- if (nzchar(dir) && dir.exists(dir)) {
    list.files(dir, pattern = "\\.ya?ml$", full.names = TRUE)
  } else {
    character(0)
  }
  field <- function(r, f) {
    v <- r$entry[[f]]
    if (is.character(v) && length(v) == 1L) v else NA_character_
  }
  rows <- lapply(files, function(f) {
    r <- .coef_read(f)
    data.frame(id = field(r, "id") %|NA|% sub("\\.ya?ml$", "", basename(f)),
               title = field(r, "title"), citation = field(r, "citation"),
               location = field(r, "location"), verified_by = field(r, "verified_by"),
               verified_on = field(r, "verified_on"), usable = !length(r$problems),
               problems = paste(r$problems, collapse = "; "), stringsAsFactors = FALSE)
  })
  if (!length(rows)) {
    return(data.frame(id = character(0), title = character(0), citation = character(0),
                      location = character(0), verified_by = character(0),
                      verified_on = character(0), usable = logical(0), problems = character(0),
                      stringsAsFactors = FALSE))
  }
  do.call(rbind, rows)
}

`%|NA|%` <- function(a, b) if (is.na(a)) b else a

# The coefficients with the given id, or a not-implemented error that says why. Returns the
# values and the source, ready to go into a provenance record.
.feh_coef <- function(id, dir = .feh_dir()) {
  files <- if (nzchar(dir) && dir.exists(dir)) {
    list.files(dir, pattern = "\\.ya?ml$", full.names = TRUE)
  } else {
    character(0)
  }
  for (f in files) {
    r <- .coef_read(f)
    named <- identical(r$entry$id, id) || identical(sub("\\.ya?ml$", "", basename(f)), id)
    if (!named) next
    if (length(r$problems)) {
      stop("Not implemented: the coefficients '", id, "' have not been verified against a ",
           "source (", paste(r$problems, collapse = "; "), "). They are never used on a guess.",
           call. = FALSE)
    }
    return(list(id = id, values = r$entry$values,
                source = list(citation = r$entry$citation, location = r$entry$location,
                              worked_example = r$entry$worked_example,
                              verified_by = r$entry$verified_by,
                              verified_on = r$entry$verified_on)))
  }
  stop("Not implemented: there are no verified coefficients called '", id, "'. The method needs ",
       "its source document before it can be added.", call. = FALSE)
}
