# The PDF's authorship section prints each author's email address as its own
# mail link, written with latex_mailto() (report_helpers.R). This prevents an
# address such as "first_last@..." from being printed in full but linked to
# "last@...", because pandoc starts a new link after the escaped underscore.
# Only a plain address becomes a link (letters, digits and . _ + - before the @,
# letters, digits, . and - after it). Anything else stays escaped, so raw TeX in
# a People cell cannot reach xelatex.

test_that("an author's address with an underscore links to the whole address", {
  skip_if_not(isTRUE(rmarkdown::pandoc_available()), "pandoc unavailable")
  rmd <- testthat::test_path("..", "..", "inst", "report", "pipeline_report.Rmd")
  skip_if_not(file.exists(rmd), "package sources not available")
  src <- readLines(rmd, warn = FALSE)
  from <- grep("^```[{]r authorship", src)
  to <- from + grep("^```$", src[(from + 1L):length(src)])[1]
  env <- new.env(parent = asNamespace("mebr"))
  env$DF <- list(PEOPLE = data.frame(
    FIRSTNAME = c("FirstnameA", "FirstnameB"), LASTNAME = c("LastnameA", "LastnameB"),
    STATUS_TIMESERIES = c("Owner", "Contact"),
    EMAIL = c("firstnamea_lastnamea@example.org", "firstnameb.lastnameb@example.org"),
    SECOND_EMAIL = c("x}\\input{/etc/passwd}@example.org", NA),
    stringsAsFactors = FALSE))
  md <- utils::capture.output(eval(parse(text = src[(from + 1L):(to - 1L)]), envir = env))
  inp <- withr::local_tempfile(fileext = ".md")
  writeLines(md, inp)
  out <- withr::local_tempfile(fileext = ".tex")
  # The markdown flavour rmarkdown's pdf_document hands pandoc.
  rmarkdown::pandoc_convert(inp, to = "latex", output = out,
                            from = "markdown+autolink_bare_uris+tex_math_single_backslash")
  tex <- paste(readLines(out, warn = FALSE), collapse = " ")
  expect_match(tex, "\\href{mailto:firstnamea_lastnamea@example.org}", fixed = TRUE)
  expect_false(grepl("mailto:lastnamea@example.org", tex, fixed = TRUE))
  expect_match(tex, "\\href{mailto:firstnameb.lastnameb@example.org}", fixed = TRUE)
  # Anything that is not a plain address stays escaped text: no raw TeX.
  expect_false(grepl("\\input{", tex, fixed = TRUE))
})
