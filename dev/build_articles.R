# ============================================================ #
# Tool:         build_articles
# Description:  Runs the articles that need a whole catchment, and writes them with their output.
#               They use flode, which sits above this package, so they cannot run when the
#               package or its site is built: vignettes/<name>.Rmd.orig is the source, and
#               vignettes/<name>.Rmd is what this script makes of it
# Flode Module: reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-12-27
# Tier:         1
# Inputs:       vignettes/*.Rmd.orig; flode installed, with this version of reach.hydro
# Outputs:      vignettes/*.Rmd and their figures, to commit
# Dependencies: flode, knitr
# ============================================================ #
#
# Edit the .Rmd.orig, never the .Rmd, then from the package's folder: Rscript dev/build_articles.R

setwd("vignettes")
for (source in list.files(pattern = "\\.Rmd\\.orig$")) {
  name <- sub("\\.Rmd\\.orig$", "", source)
  knitr::opts_chunk$set(fig.path = paste0(name, "/"))
  knitr::knit(source, paste0(name, ".Rmd"), quiet = TRUE, envir = new.env())
  lines <- readLines(paste0(name, ".Rmd"))
  # The session's temporary folder is different every time: name it plainly.
  lines <- gsub(normalizePath(tempdir()), "/tmp/articles", lines, fixed = TRUE)
  end <- which(lines == "---")[2]
  note <- sprintf("<!-- Made from %s by dev/build_articles.R. Edit that file, not this one. -->",
                  source)
  writeLines(c(lines[seq_len(end)], "", note, lines[-seq_len(end)]), paste0(name, ".Rmd"))
}
