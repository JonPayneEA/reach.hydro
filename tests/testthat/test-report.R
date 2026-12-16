# ============================================================ #
# Tool:         test-report
# Description:  Tests for the calibration report
# Flode Module: reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-11-01
# Modified:     2026-11-01 - Add report tests
# Tier:         1
# Inputs:       Temporary calibration projects
# Outputs:      testthat expectations
# Dependencies: testthat
# ============================================================ #

# Guards: the embedded-image encoder matches RFC 4648 test vectors
test_that("base64 encoding matches the standard", {
  expect_equal(.base64(charToRaw("Man")), "TWFu")
  expect_equal(.base64(charToRaw("Ma")), "TWE=")
  expect_equal(.base64(charToRaw("M")), "TQ==")
  expect_equal(.base64(raw(0)), "")
  expect_equal(.base64(as.raw(0:255))[1], paste0(
    "AAECAwQFBgcICQoLDA0ODxAREhMUFRYXGBkaGxwdHh8gISIjJCUmJygpKissLS4vMDEyMzQ1Njc4OTo7PD0+P0BB",
    "QkNERUZHSElKS0xNTk9QUVJTVFVWV1hZWltcXV5fYGFiY2RlZmdoaWprbG1ub3BxcnN0dXZ3eHl6e3x9fn+AgYKD",
    "hIWGh4iJiouMjY6PkJGSk5SVlpeYmZqbnJ2en6ChoqOkpaanqKmqq6ytrq+wsbKztLW2t7i5uru8vb6/wMHCw8TF",
    "xsfIycrLzM3Oz9DR0tPU1dbX2Nna29zd3t/g4eLj5OXm5+jp6uvs7e7v8PHy8/T19vf4+fr7/P3+/w=="
  ))
})

# Guards: a report on an unfinished project still renders and says what is missing
test_that("an early report says what is missing and embeds its figures", {
  p <- new_project()
  file <- build_report(p$folder)
  expect_true(file.exists(file))
  html <- paste(readLines(file, warn = FALSE), collapse = "\n")
  expect_match(html, "All [0-9]+ integrity checks passed")
  expect_match(html, "No candidate proposed yet")
  expect_match(html, "Not yet signed off")
  expect_false(grepl("Parameter sensitivity", html))
  expect_false(grepl("src=\"(?!data:)", html, perl = TRUE))
  expect_match(html, "data:image/png;base64,")
  md <- readLines(file.path(p$folder, "report", "report.md"), warn = FALSE)
  links <- sub(".*\\((figures/[^)]+)\\).*", "\\1", grep("!\\[", md, value = TRUE))
  expect_true(length(links) >= 2)
  expect_true(all(file.exists(file.path(p$folder, "report", links))))
  expect_true(all(verify_project(p$folder)$ok))
})

# Guards: a complete project's report has every section
test_that("a validated project reports candidate, sensitivity and sign-off", {
  p <- new_project()
  log_trial(p$folder, 3, c(fc = 1), "better", "Volume too low")
  propose_candidate(p$folder, 4, "Best so far")
  validate_candidate(p$folder, "Holds up")
  as_person("Sam Steward", "steward", "sam")
  sign_off_project(p$folder, "Accepted", all_reviewed)
  file <- build_report(p$folder, sensitivity_steps = 3L)
  html <- paste(readLines(file, warn = FALSE), collapse = "\n")
  for (section in c("Integrity", "Data", "Model structure", "Calibration path", "Candidate",
                    "Validation window", "Parameter sensitivity", "Sign-off",
                    "Signed-off configuration")) {
    expect_match(html, paste0(">", section, "<"))
  }
  expect_match(html, "Sam Steward")
  expect_true(file.exists(file.path(p$folder, "report", "figures", "sensitivity.png")))
  quick <- build_report(p$folder, output = tempfile("report-"), sensitivity = FALSE,
                        rerun = FALSE)
  expect_false(grepl("Parameter sensitivity", paste(readLines(quick), collapse = "")))
  expect_match(paste(readLines(quick), collapse = ""), "runs not repeated")
})

# Guards: a tampered project is flagged at the head of its report
test_that("failed integrity is flagged at the top", {
  p <- new_project()
  log_trial(p$folder, 3, c(fc = 1), "better", "Volume too low")
  file <- file.path(p$folder, "entries", "0003-structure_selected.yml")
  writeLines(sub("Standard structure", "Edited", readLines(file)), file)
  html <- paste(readLines(build_report(p$folder, rerun = FALSE)), collapse = "\n")
  expect_match(html, "integrity checks FAILED")
  expect_lt(regexpr("FAILED", html), regexpr("<h2 id=\"data\">Data<", html, fixed = TRUE))
})

# Guards: invalid report settings are refused
test_that("report arguments are checked", {
  p <- new_project()
  expect_error(build_report(p$folder, sensitivity_range = 1), "sensitivity_range")
  expect_error(build_report(p$folder, sensitivity_steps = 2), "sensitivity_steps")
})

# Guards: each window's figures show that window (they once all showed the last), the largest
# events are tabled and drawn, and each held-back wettest year gets its own hydrograph
test_that("the report's window, event and wettest-year figures", {
  p <- new_project()
  propose_candidate(p$folder, 3, "Starting structure")
  validate_candidate(p$folder, "Holds up")
  build_report(p$folder, sensitivity = FALSE, rerun = FALSE)
  figures <- file.path(p$folder, "report", "figures")
  hydro <- file.path(figures, paste0("hydrograph-", c("calibration", "validation"), ".png"))
  expect_true(all(file.exists(hydro)))
  expect_false(identical(unname(tools::md5sum(hydro[1])), unname(tools::md5sum(hydro[2]))))
  md <- paste(readLines(file.path(p$folder, "report", "report.md")), collapse = "\n")
  if (file.exists(file.path(figures, "top-events.png"))) {
    expect_match(md, "### Largest events")
    expect_match(md, "largest events of the record by observed peak")
  }

  folder <- file.path(tempfile("wet-"), "brook")
  on.exit(unlink(dirname(folder), recursive = TRUE), add = TRUE)
  rain <- synthetic_rain("2018-10-01", years = 6, dt = 1, seed = 4)
  forcing <- data.frame(time = rain$time, rain = rain$rain, pet = rain$pet)
  cfg <- pdm_presets("standard")
  cfg$area_km2 <- 20
  model <- pdm_from_config(cfg)
  flow <- run_pdm(model, forcing, initial_state_from_flow(model, 0.3, 0.7))$output$q_m3s
  suppressWarnings(calibrate_project(
    folder, forcing, flow, 20, calibration = c("2018-10-01", "2021-09-30 23:00"),
    validation = c("2021-10-01", "2024-09-30 23:00"), structure = cfg, starts = 1L,
    control = list(maxit = 2L), stages = pdm_stages(cfg, polish = FALSE), wettest_years = 2,
    report = TRUE
  ))
  wet <- list.files(file.path(folder, "report", "figures"), "^hydrograph-wettest-")
  expect_length(wet, 2)
  md <- paste(readLines(file.path(folder, "report", "report.md")), collapse = "\n")
  expect_match(md, "### Held-back wettest years")
  expect_match(md, "### Largest events")
  expect_true(file.exists(file.path(folder, "report", "figures", "top-events.png")))
})

# Guards: the summary comes first, the contents list links every section, and headings carry ids
test_that("the report opens with a summary and a contents list that link to the sections", {
  p <- new_project()
  log_trial(p$folder, 3, c(fc = 1), "better", "Volume too low")
  propose_candidate(p$folder, 4, "Best so far")
  validate_candidate(p$folder, "Holds up")
  html <- paste(readLines(build_report(p$folder, sensitivity = FALSE), warn = FALSE),
                collapse = "\n")
  expect_lt(regexpr(">Summary<", html), regexpr("<nav>", html))
  expect_lt(regexpr("<nav>", html), regexpr("<h2 id=\"integrity\">", html, fixed = TRUE))
  expect_match(html, "href=\"#candidate\"", fixed = TRUE)
  expect_match(html, "<h2 id=\"candidate\">Candidate</h2>", fixed = TRUE)
  expect_match(html, "Headline:", fixed = TRUE)
  md <- paste(readLines(file.path(p$folder, "report", "report.md"), warn = FALSE), collapse = "\n")
  expect_match(md, "**Contents**", fixed = TRUE)
  expect_match(md, "(#candidate)", fixed = TRUE)
})

# Guards: the scorecard shows how each later window differs from the calibration window
test_that("the scorecard carries the change from the calibration window", {
  s <- .score_changes(data.frame(score = c("a", "b"), calibration = c(0.8, 10),
                                 validation = c(0.7, 12)))
  expect_equal(s$validation_change, c(-0.1, 2))
  expect_false("test_change" %in% names(s))
  s <- .score_changes(data.frame(score = "a", calibration = 1, validation = 2, test = 4))
  expect_equal(s$test_change, 3)
})

# Guards: a long table is cut, says so, and the whole of it is written beside the report
test_that("a long table is cut with a note and written in full as a CSV", {
  out <- file.path(tempfile("rep"))
  dir.create(out)
  big <- data.frame(id = 1:30, value = seq(0.123456, 3, length.out = 30))
  blocks <- list(.blk_h("Big", 1L), .blk_h("One", 2L), .blk_h("Two", 2L),
                 .blk_table(big, "Rows", max_rows = 5L, csv = "rows", digits = 2L),
                 .blk_note("Read it so."))
  file <- .render_report(blocks, out, "Big", svg = TRUE)
  html <- paste(readLines(file, warn = FALSE), collapse = "\n")
  expect_match(html, "The first 5 of 30 rows are shown; the whole table is in tables/rows.csv",
               fixed = TRUE)
  expect_match(html, "<p class=\"note\">Read it so.</p>", fixed = TRUE)
  expect_equal(nrow(utils::read.csv(file.path(out, "tables", "rows.csv"))), 30L)
  expect_match(html, "<td class=\"num\">0.12</td>", fixed = TRUE)
  expect_false(grepl("<td class=\"num\">6</td>", html, fixed = TRUE))
})

# Guards: heading anchors are unique, and no PDF engine is a warning, not an error
test_that("heading anchors are unique and a missing PDF engine only warns", {
  expect_equal(.slugs(c("Data", "Data", "A & B!", "")), c("data", "data-2", "a-b", "section"))
  skip_if(requireNamespace("pagedown", quietly = TRUE))
  f <- tempfile(fileext = ".html")
  writeLines("<html></html>", f)
  expect_false(suppressMessages(.report_pdf(f)))
})
