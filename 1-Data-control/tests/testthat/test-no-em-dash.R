# Text a submitter or curator reads uses the hyphen, never the em-dash. These
# tests keep it out of the review workbook's "About this file" note, the flag
# descriptions, the rejection reasons, the workbook's section headings, both PDF
# templates and the messages that reach the run log a submitter is asked to
# email to us. The em-dash reaches them as the character, as its escape in an R
# string, or as LaTeX's "---".

test_that("the review workbook's About note has no em-dash", {
  skip_if_not_installed("openxlsx")
  sdf <- data.frame(
    `Flag code` = "SCHEMA_RANGE_VIOLATION", Severity = "MAJOR", Kind = "issue",
    Source = "", Description = "", Sheet = "METADATA", Column = "ELEVATION",
    `Example value` = "", `Rows affected` = "1", `Sample rows` = "1",
    `Suggested action` = "", check.names = FALSE, stringsAsFactors = FALSE)
  path <- file.path(withr::local_tempdir(), "X_for_review.xlsx")
  mebr:::.write_for_review_xlsx_styled(path, sdf, augmented_sheets = list(),
                                       verdict = "PASS")
  cells <- unlist(openxlsx::read.xlsx(path, "Summary", colNames = FALSE,
                                      skipEmptyRows = FALSE))
  about <- grep("About this file", cells, fixed = TRUE, value = TRUE)
  expect_length(about, 1L)
  expect_false(grepl("—", about, fixed = TRUE))
})

# The first argument of a regex call is a pattern, not text anyone reads.
.is_pattern_arg <- function(pd, id) {
  wrap <- pd$parent[pd$id == id]
  call <- pd$parent[pd$id == wrap]
  kids <- pd[pd$parent == call, , drop = FALSE]
  kids <- kids[order(kids$line1, kids$col1), , drop = FALSE]
  fn <- pd$text[pd$parent == kids$id[1] & pd$token == "SYMBOL_FUNCTION_CALL"]
  length(fn) == 1L &&
    fn %in% c("sub", "gsub", "grepl", "regexpr", "gregexpr", "regmatches") &&
    identical(kids$id[kids$token == "expr"][2], wrap)
}

# Every string literal in `code` that writes an em-dash, other than the pattern
# argument of a regex call. In HTML the em-dash can also be written as an entity
# (&mdash;, &#8212; or &#x2014;), and with latex = TRUE LaTeX's "---" counts
# too.
.em_dash_strings <- function(code, label, latex = FALSE) {
  exprs <- parse(text = code, keep.source = TRUE)
  pd <- utils::getParseData(exprs)
  s  <- pd[pd$token == "STR_CONST", , drop = FALSE]
  out <- character(0)
  for (i in seq_len(nrow(s))) {
    val <- eval(parse(text = s$text[i]))
    dash <- grepl("—", val, fixed = TRUE) ||
      grepl("&mdash;|&#8212;|&#x2014;", val, ignore.case = TRUE) ||
      (latex && grepl("---", val, fixed = TRUE))
    if (!dash || .is_pattern_arg(pd, s$id[i])) next
    out <- c(out, sprintf("%s:%d: %s", label, s$line1[i], s$text[i]))
  }
  out
}

test_that("no string in R/ writes an em-dash", {
  dir <- testthat::test_path("..", "..", "R")
  skip_if(!dir.exists(dir), "package sources not available")
  bad <- character(0)
  for (f in list.files(dir, "[.][Rr]$", full.names = TRUE))
    bad <- c(bad, .em_dash_strings(readLines(f, warn = FALSE, encoding = "UTF-8"),
                                   basename(f)))
  expect_identical(bad, character(0))
})

test_that("neither PDF template writes an em-dash", {
  skip_if_not_installed("knitr")
  for (rmd in c("pipeline_report.Rmd", "rejection_report.Rmd")) {
    path <- system.file("report", rmd, package = "mebr")
    skip_if_not(nzchar(path) && file.exists(path))
    lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
    # The R chunks, through the same parse as R/, with LaTeX's "---" too.
    code <- withr::local_tempfile(fileext = ".R")
    knitr::purl(path, output = code, quiet = TRUE, documentation = 0L)
    expect_identical(.em_dash_strings(readLines(code, warn = FALSE, encoding = "UTF-8"),
                                      rmd, latex = TRUE), character(0))
    # The body text (and the inline R in it), outside the YAML header and chunks.
    fence <- grepl("^```", lines)
    in_chunk <- (cumsum(fence) %% 2L == 1L) | fence
    yaml_end <- which(lines == "---")[2]
    body <- seq_along(lines) > yaml_end & !in_chunk
    hit <- body & (grepl("—", lines, fixed = TRUE) |
                   grepl("\\u2014", lines, fixed = TRUE) |
                   grepl("---", lines, fixed = TRUE))
    expect_identical(sprintf("%s:%d: %s", rmd, which(hit), lines[hit]), character(0))
  }
})

# Nor the en-dash: the PDF's dataset overview writes both of its ranges with
# "to" ("2018 to 2020", "-75 to -1 cm"). This prevents the en-dash from coming
# back between the two ends of a range.
test_that("neither PDF template writes an en-dash", {
  skip_if_not_installed("knitr")
  en <- "–"
  for (rmd in c("pipeline_report.Rmd", "rejection_report.Rmd")) {
    path <- system.file("report", rmd, package = "mebr")
    skip_if_not(nzchar(path) && file.exists(path))
    code <- withr::local_tempfile(fileext = ".R")
    knitr::purl(path, output = code, quiet = TRUE, documentation = 0L)
    pd <- utils::getParseData(parse(code, keep.source = TRUE, encoding = "UTF-8"))
    s <- pd[pd$token == "STR_CONST", , drop = FALSE]
    vals <- vapply(s$text, function(t) eval(parse(text = t)), character(1), USE.NAMES = FALSE)
    bad <- grepl(en, vals, fixed = TRUE) & !vapply(s$id, function(i) .is_pattern_arg(pd, i),
                                                    logical(1))
    expect_identical(sprintf("%s:%d: %s", rmd, s$line1[bad], s$text[bad]), character(0))
    lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
    fence <- grepl("^```", lines)
    in_chunk <- (cumsum(fence) %% 2L == 1L) | fence
    body <- seq_along(lines) > which(lines == "---")[2] & !in_chunk
    hit <- body & (grepl(en, lines, fixed = TRUE) | grepl("\\u2013", lines, fixed = TRUE))
    expect_identical(sprintf("%s:%d: %s", rmd, which(hit), lines[hit]), character(0))
  }
})

test_that("the dataset overview gives its ranges with 'to'", {
  skip_if_not_installed("knitr")
  path <- system.file("report", "pipeline_report.Rmd", package = "mebr")
  skip_if_not(nzchar(path) && file.exists(path))
  txt <- paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect_match(txt, 'sprintf("%d to %d", y1, y2)', fixed = TRUE)
  expect_match(txt, 'sprintf("%s to %s cm", format(h1), format(h2))', fixed = TRUE)
  # One height once, as one year is.
  expect_match(txt, 'if (h1 == h2) sprintf("%s cm", format(h1))', fixed = TRUE)
})
