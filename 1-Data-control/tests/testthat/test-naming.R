# One name per thing. The glossary is what the Findings tab, the PDF and the
# review workbook show a submitter, so retired words must not come back into it:
# no actor named "the pipeline", "check" rather than "validate", "finding"
# rather than "issue", "Locations" for the tab, "correct your file and upload it
# again" rather than "resubmit", "the submission template", and the severity
# names written as the pills write them.

.glossary_text <- function() {
  g <- mebr:::.FLAG_GLOSSARY
  unname(c(vapply(g, function(e) e$description, character(1)),
    vapply(g, function(e) e$suggestion, character(1)),
    unlist(mebr:::.FLAG_EXAMPLES), unlist(mebr:::.FLAG_LOCATIONS)))
}

test_that("the glossary names no actor called the pipeline", {
  txt <- .glossary_text()
  expect_identical(txt[grepl("pipeline", txt, ignore.case = TRUE)], character(0))
})

test_that("the glossary uses the decided words", {
  txt <- .glossary_text()
  retired <- c("validat", "\\bissues?\\b", "re-?submi", "re-?upload",
               "MDB template", "Geolocation", "Flagged timeseries",
               "\\bworkbook level\\b", "source workbook", "submission workbook",
               # "flag" stays the internal word: in a sentence the noun is
               # "finding". "flagged", the ordinary verb, stays, and so does "we
               # flag" / "and flag" in the "We flag ..." sentences in place of
               # "This fires when ...".
               "(?<!we )(?<!and )\\bflags?\\b",
               # "the submission template", never a bare "template".
               "(?<!submission )\\btemplate")
  for (w in retired)
    expect_identical(txt[grepl(w, txt, ignore.case = TRUE, perl = TRUE)],
                     character(0), info = w)
})

test_that("severity names inside glossary sentences read as the pills do", {
  # The pills say Critical, Major, Minor. Code-like tier strings in the
  # severity field are not prose and are not checked here.
  txt <- .glossary_text()
  bad <- txt[grepl("\\b(CRITICAL|MAJOR|MINOR|critical|major|minor)\\b", txt)]
  expect_identical(bad, character(0))
})

# One built run, read back as the submitter receives it: the PDF (from its
# .tex) and the review workbook. A longitude that lost its decimal point makes
# an automatic correction, so the PDF draws a findings table with its headers.
.naming_built_run <- function() {
  fx <- test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  out <- withr::local_tempdir(.local_envir = parent.frame())
  wb  <- openxlsx::loadWorkbook(fx)
  md  <- openxlsx::read.xlsx(wb, "Metadata")
  openxlsx::writeData(wb, "Metadata", as.numeric(md$Longitude) * 100,
                      startCol = which(names(md) == "Longitude"), startRow = 2L,
                      colNames = FALSE)
  openxlsx::saveWorkbook(wb, file.path(dir, "ExamplePass.xlsx"))
  pdf_doc <- rmarkdown::pdf_document
  testthat::local_mocked_bindings(
    pdf_document = function(...) { a <- list(...); a$keep_tex <- TRUE; do.call(pdf_doc, a) },
    .package = "rmarkdown")
  utils::capture.output(suppressWarnings(suppressMessages(
    run_pipeline(mdb_config(dir, out, reference_year = 2026L)))))
  list(
    tex = list.files(out, "-report[.]tex$", recursive = TRUE, full.names = TRUE),
    wbk = list.files(out, "_for_review[.]xlsx$", recursive = TRUE, full.names = TRUE))
}

test_that("the PDF and the review workbook report findings by code", {
  skip_on_cran()
  skip_if_not_installed("openxlsx")
  skip_if_not(isTRUE(rmarkdown::pandoc_available()), "pandoc unavailable")
  skip_if(!nzchar(Sys.which("xelatex")) && !nzchar(Sys.which("tectonic")),
          "no LaTeX engine available")
  run <- .naming_built_run()

  # The PDF: a data check, with its findings in section 4.
  expect_length(run$tex, 1L)
  tex <- paste(readLines(run$tex[[1]], warn = FALSE), collapse = "\n")
  expect_match(tex, "The Microclimate DataBase (MDB) data check", fixed = TRUE)
  expect_match(tex, "Verdict: (PASS|FAIL)")   # as the workbook says it
  expect_match(tex, "4. Check findings", fixed = TRUE)
  expect_match(tex, "Code & Column & Finding", fixed = TRUE)
  expect_false(grepl("Data control", tex, fixed = TRUE))
  expect_false(grepl("[Tt]he pipeline", tex))
  expect_false(grepl("Flag & Column & Issue", tex, fixed = TRUE))

  # The review workbook: no tab named after flags or issues, and the label
  # column reads Code wherever a finding or a correction is listed.
  expect_true(length(run$wbk) >= 1L)
  wbk <- run$wbk[[1]]
  tabs <- openxlsx::getSheetNames(wbk)
  expect_identical(tabs[grepl("flag|issue|geolocation|TS plots", tabs,
                              ignore.case = TRUE)], character(0))
  summ <- unlist(openxlsx::read.xlsx(wbk, "Summary", colNames = FALSE,
                                     skipEmptyRows = FALSE))
  expect_true("Code" %in% summ)
  expect_false(any(c("Flag code", "Flag") %in% summ))
  expect_true(any(grepl("this review workbook shows your file", summ, fixed = TRUE)))
  expect_false(any(grepl("pipeline|re-submit", summ)))
  adv <- names(openxlsx::read.xlsx(wbk, "Automatic corrections", rows = 1:2))
  expect_true("Code" %in% adv)
  expect_false("Flag" %in% adv)
  if ("Glossary" %in% tabs) {
    gl <- unlist(openxlsx::read.xlsx(wbk, "Glossary", colNames = FALSE, rows = 2L))
    expect_true("code" %in% gl)
    expect_false("flag_code" %in% gl)
  }
})
