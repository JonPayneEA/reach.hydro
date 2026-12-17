# ============================================================ #
# Tool:         report_render
# Description:  Renders report blocks to self-contained HTML and to Markdown
# Flode Module: reach.hydro
# Author:       reach.hydro contributors
# Created:      2026-11-01
# Modified:     2026-11-26 - images already on disk, embedded as they are
#               2026-11-01 - Add the calibration report
# Tier:         1
# Inputs:       A list of report blocks
# Outputs:      HTML with embedded PNG figures; Markdown with PNG files
# Dependencies: grDevices
# ============================================================ #

# The report is built as a list of blocks (heading, paragraph, list, code, alert, table, figure)
# and rendered twice: as one self-contained HTML file and as Markdown. Keeping the content
# separate from the format means both outputs always say the same thing. Base R only.

# ---- Blocks ------------------------------------------------------------------------------

.blk_h <- function(text, level = 2L) list(kind = "heading", text = text, level = level)
.blk_p <- function(text) list(kind = "paragraph", text = paste(text, collapse = " "))
.blk_list <- function(items) list(kind = "list", items = as.character(items))
.blk_code <- function(text) list(kind = "code", text = paste(text, collapse = "\n"))
.blk_alert <- function(text, ok) list(kind = "alert", text = text, ok = isTRUE(ok))
# A table block. `max_rows` shows only the first rows and says how many there are; with `csv` the
# whole table is also written to tables/<csv>.csv beside the report. `digits` is the number of
# significant figures for numbers, four unless set.
.blk_table <- function(table, caption = NULL, max_rows = NULL, csv = NULL, digits = 4L) {
  list(kind = "table", table = as.data.frame(table), caption = caption, max_rows = max_rows,
       csv = csv, digits = digits)
}
# A figure block holds a function that draws it, called once when the report is rendered.
.blk_fig <- function(name, draw, caption, width = 9, height = 4.5) {
  list(kind = "figure", name = name, draw = draw, caption = caption, width = width,
       height = height)
}
# One short line under a table or figure: how to read it.
.blk_note <- function(text) list(kind = "note", text = paste(text, collapse = " "))

# ---- Figures -----------------------------------------------------------------------------

# Draws a figure to a PNG file, with the cairo device where available for clean text, and
# restores the graphics settings afterwards.
.draw_png <- function(file, draw, width, height, res = 150) {
  type <- if (isTRUE(capabilities("cairo"))) "cairo" else NULL
  args <- list(filename = file, width = width, height = height, units = "in", res = res)
  if (!is.null(type)) args$type <- type
  do.call(grDevices::png, args)
  on.exit(grDevices::dev.off())
  old <- graphics::par(no.readonly = TRUE)
  on.exit(graphics::par(old), add = TRUE, after = FALSE)
  draw()
  invisible(file)
}

# The same figure as an SVG file, where the cairo device is there to draw it. Returns whether it
# was written.
.draw_svg <- function(file, draw, width, height) {
  if (!isTRUE(capabilities("cairo"))) {
    return(FALSE)
  }
  grDevices::svg(file, width = width, height = height)
  on.exit(grDevices::dev.off())
  old <- graphics::par(no.readonly = TRUE)
  on.exit(graphics::par(old), add = TRUE, after = FALSE)
  draw()
  TRUE
}

# Base64 encoding, so figures can be embedded in the HTML and the report is one file that can be
# emailed or archived. Three bytes become four characters; the tail is padded with '='.
.base64 <- function(bytes) {
  chars <- c(LETTERS, letters, 0:9, "+", "/")
  n <- length(bytes)
  if (!n) return("")
  pad <- (3L - n %% 3L) %% 3L
  m <- matrix(c(as.integer(bytes), integer(pad)), nrow = 3L)
  v <- m[1L, ] * 65536L + m[2L, ] * 256L + m[3L, ]
  idx <- rbind(v %/% 262144L, (v %/% 4096L) %% 64L, (v %/% 64L) %% 64L, v %% 64L)
  out <- chars[idx + 1L]
  if (pad) out[(length(out) - pad + 1L):length(out)] <- "="
  paste(out, collapse = "")
}

# ---- Formatting --------------------------------------------------------------------------

# Every piece of text written into HTML is escaped, including user-written reasoning, so a note
# cannot break or inject markup.
.html_escape <- function(x) {
  x <- gsub("&", "&amp;", as.character(x), fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  gsub("\"", "&quot;", x, fixed = TRUE)
}

# Table cell text: numbers to four significant figures, missing values blank.
.cell_text <- function(x, digits = 4L) {
  if (is.numeric(x)) {
    shown <- x[is.finite(x)]
    # Counts and ids print as they are, not as 1.21e+03.
    if (length(shown) && all(shown == round(shown)) && all(abs(shown) < 1e15)) {
      return(ifelse(is.na(x), "", format(x, scientific = FALSE, trim = TRUE)))
    }
    out <- ifelse(is.na(x), "", formatC(x, digits = digits, format = "g", flag = "-"))
    return(trimws(out))
  }
  out <- as.character(x)
  out[is.na(out)] <- ""
  out
}

# The rows a table block shows, and the line saying how many were left out.
.table_shown <- function(block) {
  df <- block$table
  n <- nrow(df)
  if (is.null(block$max_rows) || n <= block$max_rows) {
    return(list(table = df, more = NULL))
  }
  more <- sprintf("The first %d of %d rows are shown%s.", block$max_rows, n,
                  if (!is.null(block$csv)) {
                    paste0("; the whole table is in tables/", block$csv, ".csv")
                  } else {
                    ""
                  })
  list(table = df[seq_len(block$max_rows), , drop = FALSE], more = more)
}

# A Markdown table cell may not contain a pipe or a line break.
.md_cell <- function(x) gsub("|", "\\|", gsub("\n", " ", x, fixed = TRUE), fixed = TRUE)

# ---- HTML --------------------------------------------------------------------------------

.report_css <- "
:root { --ink: #1d2730; --muted: #5b6770; --rule: #d7dde2; --head: #236b83;
  --ok: #2f6b2f; --okbg: #e9f3e6; --bad: #a12a2a; --badbg: #f8e6e6; --bg: #ffffff;
  --code: #f4f6f8; }
@media (prefers-color-scheme: dark) { :root { --ink: #e3e8ec; --muted: #9aa7b0;
  --rule: #3a4650; --head: #7cc0d8; --ok: #9fd39a; --okbg: #1f3320; --bad: #f0a0a0;
  --badbg: #3a1f1f; --bg: #12181d; --code: #1c252c; } img { background: #fff; } }
body { font: 15px/1.5 system-ui, -apple-system, 'Segoe UI', sans-serif; color: var(--ink);
  background: var(--bg); max-width: 1000px; margin: 0 auto; padding: 24px 16px 64px; }
h1 { font-size: 1.7em; margin-bottom: 0.2em; }
h2 { color: var(--head); border-bottom: 1px solid var(--rule); padding-bottom: 4px;
  margin-top: 2em; }
h3 { margin-top: 1.5em; }
table { border-collapse: collapse; width: 100%; margin: 12px 0; font-size: 0.9em;
  display: block; overflow-x: auto; }
th, td { border-bottom: 1px solid var(--rule); padding: 5px 8px; text-align: left;
  vertical-align: top; }
th { color: var(--muted); font-weight: 600; }
td.num { text-align: right; font-variant-numeric: tabular-nums; }
caption { caption-side: top; text-align: left; color: var(--muted); padding-bottom: 4px; }
.note { color: var(--muted); font-size: 0.9em; margin-top: -4px; }
nav { background: var(--code); padding: 8px 16px; border-radius: 4px; margin: 12px 0; }
nav ol { margin: 4px 0; columns: 2; } nav a { color: var(--head); text-decoration: none; }
figure { margin: 16px 0; } figure img { max-width: 100%; height: auto; }
figcaption { color: var(--muted); font-size: 0.9em; }
pre { background: var(--code); padding: 12px; overflow-x: auto; font-size: 0.85em; }
.alert { padding: 10px 14px; border-radius: 4px; margin: 12px 0; font-weight: 600; }
.ok { background: var(--okbg); color: var(--ok); }
.bad { background: var(--badbg); color: var(--bad); }
@media print { body { max-width: none; } h2 { break-after: avoid; }
  figure { break-inside: avoid; }
  figure img { max-height: 170mm; width: auto; max-width: 100%; } }
"

.html_table <- function(block) {
  shown <- .table_shown(block)
  df <- shown$table
  if (!nrow(df)) return("<p><em>None.</em></p>")
  numeric <- vapply(df, is.numeric, logical(1))
  head <- paste0("<th>", .html_escape(names(df)), "</th>", collapse = "")
  body <- vapply(seq_len(nrow(df)), function(i) {
    cells <- vapply(seq_along(df), function(j) {
      cls <- if (numeric[[j]]) " class=\"num\"" else ""
      paste0("<td", cls, ">", .html_escape(.cell_text(df[[j]][i], block$digits %||% 4L)),
             "</td>")
    }, character(1))
    paste0("<tr>", paste(cells, collapse = ""), "</tr>")
  }, character(1))
  caption <- if (is.null(block$caption)) "" else
    paste0("<caption>", .html_escape(block$caption), "</caption>")
  paste0("<table>", caption, "<thead><tr>", head, "</tr></thead><tbody>",
         paste(body, collapse = "\n"), "</tbody></table>",
         if (!is.null(shown$more)) paste0("<p class=\"note\">", .html_escape(shown$more), "</p>"))
}

# A heading's anchor: lower case, words joined by hyphens, unique within the report.
.slugs <- function(text) {
  base <- gsub("(^-+|-+$)", "", gsub("[^a-z0-9]+", "-", tolower(text)))
  base[!nzchar(base)] <- "section"
  out <- base
  for (i in seq_along(out)) {
    n <- sum(out[seq_len(i - 1L)] == base[i])
    if (n > 0L) out[i] <- paste0(base[i], "-", n + 1L)
  }
  out
}

# Gives every heading an id, and puts a contents list before the second section (so after the
# title, the project details and the first section) when the report has two or more sections.
.with_contents <- function(blocks) {
  is_h <- vapply(blocks, function(b) b$kind == "heading", logical(1))
  ids <- .slugs(vapply(blocks[is_h], function(b) b$text, ""))
  blocks[is_h] <- Map(function(b, id) c(b, list(id = id)), blocks[is_h], ids)
  top <- Filter(function(b) b$kind == "heading" && b$level == 2L, blocks)
  if (length(top) < 2L) {
    return(blocks)
  }
  second <- which(vapply(blocks, function(b) b$kind == "heading" && b$level == 2L, logical(1)))[2L]
  contents <- list(kind = "contents", items = lapply(top, function(b) list(text = b$text,
                                                                           id = b$id)))
  append(blocks, list(contents), after = second - 1L)
}

.html_block <- function(block, figure_dir) {
  switch(block$kind,
    heading = sprintf("<h%d id=\"%s\">%s</h%d>", block$level, block$id %||% "",
                      .html_escape(block$text), block$level),
    note = paste0("<p class=\"note\">", .html_escape(block$text), "</p>"),
    contents = paste0("<nav><strong>Contents</strong><ol>", paste0(
      "<li><a href=\"#", vapply(block$items, function(i) i$id, ""), "\">",
      .html_escape(vapply(block$items, function(i) i$text, "")), "</a></li>", collapse = ""),
      "</ol></nav>"),
    paragraph = paste0("<p>", .html_escape(block$text), "</p>"),
    list = paste0("<ul>", paste0("<li>", .html_escape(block$items), "</li>", collapse = ""),
                  "</ul>"),
    code = paste0("<pre><code>", .html_escape(block$text), "</code></pre>"),
    alert = sprintf("<div class=\"alert %s\">%s</div>", if (block$ok) "ok" else "bad",
                    .html_escape(block$text)),
    table = .html_table(block),
    figure = .html_figure(file.path(figure_dir, paste0(block$name, ".png")), block$caption),
    image = .html_figure(block$file, block$caption)
  )
}

# A PNG embedded in the page, with its caption.
.html_figure <- function(file, caption) {
  data <- .base64(readBin(file, "raw", file.info(file)$size))
  caption <- .html_escape(caption)
  paste0("<figure><img alt=\"", caption, "\" src=\"data:image/png;base64,", data,
         "\"><figcaption>", caption, "</figcaption></figure>")
}

# ---- Markdown ----------------------------------------------------------------------------

.md_table <- function(block) {
  shown <- .table_shown(block)
  df <- shown$table
  if (!nrow(df)) return("*None.*")
  cells <- lapply(df, function(col) .md_cell(.cell_text(col, block$digits %||% 4L)))
  rows <- vapply(seq_len(nrow(df)), function(i) {
    paste0("| ", paste(vapply(cells, `[`, character(1), i), collapse = " | "), " |")
  }, character(1))
  caption <- if (is.null(block$caption)) character(0) else paste0("*", block$caption, "*\n")
  paste(c(caption, paste0("| ", paste(names(df), collapse = " | "), " |"),
          paste0("|", paste(rep("---", ncol(df)), collapse = "|"), "|"), rows,
          if (!is.null(shown$more)) paste0("\n*", shown$more, "*")),
        collapse = "\n")
}

.md_block <- function(block) {
  switch(block$kind,
    note = paste0("*", block$text, "*"),
    contents = paste0("**Contents**\n\n", paste0(
      seq_along(block$items), ". [", vapply(block$items, function(i) i$text, ""), "](#",
      vapply(block$items, function(i) i$id, ""), ")", collapse = "\n")),
    heading = paste(strrep("#", block$level), block$text),
    paragraph = block$text,
    list = paste0("- ", block$items, collapse = "\n"),
    code = paste0("```yaml\n", block$text, "\n```"),
    alert = paste0("> **", block$text, "**"),
    table = .md_table(block),
    figure = sprintf("![%s](figures/%s.png)\n\n*%s*", block$caption, block$name, block$caption),
    image = sprintf("![%s](%s)\n\n*%s*", block$caption, basename(block$file), block$caption)
  )
}

# ---- Writing -----------------------------------------------------------------------------

# Draws the figures, then writes report.html (figures embedded) and report.md (figures linked
# from the figures folder). Returns the HTML path.
.render_report <- function(blocks, output, title, svg = FALSE, pdf = FALSE) {
  blocks <- .with_contents(blocks)
  figure_dir <- file.path(output, "figures")
  figures <- Filter(function(x) x$kind == "figure", blocks)
  if (length(figures)) dir.create(figure_dir, recursive = TRUE, showWarnings = FALSE)
  for (b in figures) {
    .draw_png(file.path(figure_dir, paste0(b$name, ".png")), b$draw, b$width, b$height)
    if (isTRUE(svg)) .draw_svg(file.path(figure_dir, paste0(b$name, ".svg")), b$draw, b$width,
                               b$height)
  }
  .write_table_csvs(blocks, output)
  html <- c(
    "<!DOCTYPE html>", "<html lang=\"en-GB\">", "<head>", "<meta charset=\"utf-8\">",
    "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">",
    paste0("<title>", .html_escape(title), "</title>"),
    paste0("<style>", .report_css, "</style>"), "</head>", "<body>",
    vapply(blocks, .html_block, character(1), figure_dir = figure_dir), "</body>", "</html>"
  )
  md <- paste(vapply(blocks, .md_block, character(1)), collapse = "\n\n")
  html_file <- file.path(output, "report.html")
  writeBin(charToRaw(enc2utf8(paste0(paste(html, collapse = "\n"), "\n"))), html_file)
  writeBin(charToRaw(enc2utf8(paste0(md, "\n"))), file.path(output, "report.md"))
  if (isTRUE(pdf)) .report_pdf(html_file)
  html_file
}

# The whole of every table that was cut short, beside the report.
.write_table_csvs <- function(blocks, output) {
  cut <- Filter(function(b) b$kind == "table" && !is.null(b$csv) && !is.null(b$max_rows) &&
                  nrow(b$table) > b$max_rows, blocks)
  if (!length(cut)) {
    return(invisible(NULL))
  }
  dir.create(file.path(output, "tables"), recursive = TRUE, showWarnings = FALSE)
  for (b in cut) {
    utils::write.csv(b$table, file.path(output, "tables", paste0(b$csv, ".csv")),
                     row.names = FALSE, na = "")
  }
  invisible(NULL)
}

# A PDF of the HTML report, through headless Chrome when the pagedown package and a browser are
# there. Without them the report says how to get a PDF from the HTML and carries on.
.report_pdf <- function(html_file) {
  pdf_file <- sub("\\.html$", ".pdf", html_file)
  ok <- requireNamespace("pagedown", quietly = TRUE) && tryCatch({
    pagedown::chrome_print(html_file, output = pdf_file, verbose = 0)
    file.exists(pdf_file)
  }, error = function(e) FALSE)
  if (!ok) {
    logger::log_warn(paste("No PDF written: it needs the pagedown package and Chrome. Open",
                           "report.html in a browser and print it to PDF; the page is set up for it."))
  }
  invisible(ok)
}
