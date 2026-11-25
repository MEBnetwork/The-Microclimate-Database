# knitr splices the output of an inline `r ... ` expression into the .tex
# verbatim - it does not escape it. Table cells are protected by
# latex_break_at_underscore() before kable(escape = FALSE), and the inline
# helpers by latex_escape_inline(). Without that, a submitter with "&" or "%" in
# a metadata field would produce broken LaTeX, and because the pipeline
# deliberately survives a failed render, the result would be a run with no PDF
# and no stated reason.
#
# These tests pin the escaping so a future edit cannot quietly drop it.

test_that("latex_escape_inline escapes every LaTeX special", {
  esc <- mebr:::latex_escape_inline
  expect_identical(esc("50% & rising"), "50\\% \\& rising")
  expect_identical(esc("a_b"),          "a\\_b")
  expect_identical(esc("$x$"),          "\\$x\\$")
  expect_identical(esc("#1"),           "\\#1")
  expect_identical(esc("{x}"),          "\\{x\\}")
  # The backslash is parked as a placeholder first and turned into
  # \textbackslash{} last. Otherwise the backslashes added when escaping the
  # other specials would be escaped again, or the brace rules would escape the
  # braces of \textbackslash{}.
  expect_identical(esc("a\\b"), "a\\textbackslash{}b")
  expect_identical(esc(NA),     "")
})

test_that("safe_col escapes submitter text for inline interpolation", {
  df  <- data.frame(HABITAT_TYPE = "forest & scrub 50%_cover",
                    stringsAsFactors = FALSE)
  out <- mebr:::safe_col(df, "HABITAT_TYPE")
  # No BARE special survives: every & % _ is preceded by a backslash.
  expect_false(grepl("(?<!\\\\)[&%_]", out, perl = TRUE))
  expect_true(grepl("\\\\&", out))
})

test_that("latex_break_at_underscore handles a literal backslash", {
  brk <- mebr:::latex_break_at_underscore
  # Turning the backslash into \textbackslash{} before the brace rules would let
  # them escape its braces, giving \textbackslash\{\} - typeset as "\{}" rather
  # than a backslash. The table escaper avoids this with a placeholder, as the
  # inline one does.
  expect_identical(brk("a\\b"), "a\\textbackslash{}b")
  expect_false(grepl("textbackslash\\\\\\{", brk("a\\b")))
  # Its distinguishing behaviour - a break opportunity after each underscore -
  # must stay.
  expect_identical(brk("a_b"), "a\\_\\allowbreak{}b")
  # And the other specials still escape.
  expect_identical(brk("50% & x"), "50\\% \\& x")
})

test_that("escaping is a no-op on ordinary submitter text", {
  # The common case must be untouched, otherwise every existing report changes.
  plain <- "Temperature, Sweden (12 sites) from 2022 to 2023"
  expect_identical(mebr:::latex_escape_inline(plain), plain)
})

test_that("a \\input file-read payload in submitter text is neutralised", {
  # A submitter putting \input{/etc/passwd} in an author name or a sheet name
  # would, unescaped, make xelatex read that file. Escaping parks the backslash
  # so the command becomes inert literal text.
  out <- mebr:::latex_escape_inline("\\input{/etc/passwd}")
  expect_false(grepl("(?<!textbackslash\\{\\})\\\\input", out, perl = TRUE))
  expect_true(grepl("textbackslash", out))
})

# -- CSV formula-injection defuse -------------------------------------------
# A submitter cell that begins with = + - @ is executed as a formula when a
# curator opens the exported CSV in Excel/Sheets. .csv_defuse_df() prefixes a
# quote so it renders as text - on CHARACTER columns only, so numeric science
# values (negative temperatures, depths) stay byte-identical.

test_that("formula-trigger cells in character columns are defused", {
  df <- data.frame(
    note  = c("=HYPERLINK(\"http://x\")", "+1+1", "-cmd", "@SUM(A1)", "plain"),
    stringsAsFactors = FALSE)
  out <- mebr:::.csv_defuse_df(df)
  expect_identical(out$note[1:4], paste0("'", df$note[1:4]))
  expect_identical(out$note[5], "plain")             # ordinary text untouched
})

test_that("numeric columns (incl. negatives) are never touched", {
  df <- data.frame(
    temp   = c(-5.3, 0, 12.1),          # negative temperatures must survive
    height = c(-10L, 0L, 200L),
    label  = c("-9 (text)", "ok", "=x"),
    stringsAsFactors = FALSE)
  out <- mebr:::.csv_defuse_df(df)
  expect_identical(out$temp, df$temp)                # numeric: byte-identical
  expect_identical(out$height, df$height)
  expect_identical(out$label[1], "'-9 (text)")       # text that looks numeric: defused
  expect_identical(out$label[3], "'=x")
})

test_that("defuse is safe on an empty frame and on NA cells", {
  expect_identical(mebr:::.csv_defuse_df(data.frame()), data.frame())
  df <- data.frame(x = c(NA_character_, "=1"), stringsAsFactors = FALSE)
  out <- mebr:::.csv_defuse_df(df)
  expect_true(is.na(out$x[1]))
  expect_identical(out$x[2], "'=1")
})

# ---------------------------------------------------------------------------
# The TeX sandbox must not break the render it is protecting.
#
# openin_any=p (paranoid) refuses to read any absolute path outside TEXMFOUTPUT,
# and rmarkdown hands xelatex the absolute path of the generated .tex. Without
# TEXMFOUTPUT, every PDF render would stop with "Not reading from <...>.tex",
# leaving a .tex and no PDF. The pipeline deliberately survives a failed render,
# so the run would still report success without producing a report. TEXMFOUTPUT
# must therefore name the render's own output directory.
# ---------------------------------------------------------------------------

test_that("the TeX guard whitelists the render output dir (else paranoid mode blocks it)", {
  src <- readLines(system.file("R", "render_report.R", package = "mebr"),
                   warn = FALSE)
  if (!length(src)) {
    src <- readLines(file.path("..", "..", "R", "render_report.R"), warn = FALSE)
  }
  skip_if(!length(src), "render_report.R source not available")
  # The guard assignment spans more than one line, so match against the whole file.
  flat <- paste(src, collapse = " ")
  expect_match(flat, "[.]tex_guard[[:space:]]*<-")
  # The three protections stay on ...
  expect_match(flat, 'openin_any[[:space:]]*=[[:space:]]*"p"')
  expect_match(flat, 'openout_any[[:space:]]*=[[:space:]]*"p"')
  expect_match(flat, 'shell_escape[[:space:]]*=[[:space:]]*"f"')
  # ... and TEXMFOUTPUT names the render's own output dir, so xelatex can read
  # the absolute path of the .tex it was just handed.
  expect_match(flat, "TEXMFOUTPUT[[:space:]]*=[[:space:]]*[.]tex_out")
  expect_match(flat, "[.]tex_out[[:space:]]*<-.*dirname[(]pdf_path[)]")
})
