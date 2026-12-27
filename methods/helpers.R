# The rating review knits its own report, and knitr allows no repeated chunk label ("setup") in a
# report built inside another document unless told to.
options(knitr.duplicate.label = "allow")

# Option tables for print: three columns, so long names and effects wrap instead of breaking words.
opt_table <- function(d) {
  invisible(Sys.setlocale("LC_CTYPE", "C.UTF-8"))
  labs <- c("1" = "Published", "2" = "Adapted", "3" = "Not traced", "4" = "Decision")
  lab1 <- function(x) { x <- sub(" to a published source$", "", as.character(x)); if (x %in% names(labs)) labs[[x]] else x }
  cl <- function(x) gsub("\\|", "/", gsub("[\r\n]+", " ", as.character(x)))
  brk <- function(x) gsub("([._])", "\\1\u200b", x)
  rows <- vapply(seq_len(nrow(d)), function(i)
    paste0("| ", brk(cl(d$option[i])), " | ", cl(d$default[i]), "; ", cl(d$allowed[i]), " | ",
           cl(d$effect[i]), " *(", lab1(d$label[i]), ")* |"), "")
  hdr <- c("| Option | Default and allowed | Effect |",
           paste0("|", strrep("-", 30), "|", strrep("-", 26), "|", strrep("-", 44), "|"))
  structure(paste(c("", hdr, rows, ""), collapse = "\n"), class = "knit_asis")
}

# The calibration chapters' practice site: six years of hourly synthetic data with known true
# parameters, the same one the package's tests use. Returns the path of its site.yml.
book_site <- function(folder) {
  env <- new.env(parent = asNamespace("reach.hydro"))
  sys.source(file.path("..", "tests", "testthat", "helper-practice-site.R"), envir = env)
  env$new_practice_site(folder)
}
