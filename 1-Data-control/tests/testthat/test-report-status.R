# What the PDF report and the review workbook say about things that did not
# happen: a submission package that was never asked for, location checks that
# stopped with an error, and plots that could not be drawn. These tests keep
# each from being reported as something else (a failed export to take up with
# the curator, a clean pass, a sensor with nothing to show).

test_that("an archive skipped on purpose is not an export failure", {
  sk <- mebr:::.export_skipped
  expect_true(sk(list(success = FALSE, skipped = TRUE,
                      error = "Skipped: FAIL (no submittable archive is built for a non-PASS)")))
  # An older result, from before the exporter marked its skips.
  expect_true(sk(list(success = FALSE,
                      error = "Skipped: review-only run (report + workbook, no submittable archive)")))
  expect_false(sk(list(success = FALSE, error = "Dataset too large for R serialize()")))
  expect_false(sk(list(success = TRUE)))
  expect_false(sk(NULL))
})

test_that("whether the location checks ran is read from their results", {
  st <- mebr:::.geo_check_status
  gr <- list(A = list(error = "Loop 0 is not valid"), B = list(),
             C = list(range = list(status = "pass")))
  expect_identical(st(gr, "A"), "error")
  expect_identical(st(gr, "B"), "none")
  expect_identical(st(gr, "C"), "ran")
  expect_identical(st(gr, "Z"), NA_character_)
  expect_identical(st(NULL, "A"), NA_character_)
})

.temp_per_row <- function()
  data.frame(flag_code = "TEMP_RANGE_UNUSUAL", rdi = "R1", sensor_col = "T1",
             sheet = "TS", row = 1L, value = -1001, note = NA_character_,
             stringsAsFactors = FALSE)

test_that("a submitter's sheet named like one of the review workbook's tabs keeps the workbook", {
  skip_if_not_installed("openxlsx")
  p <- withr::local_tempfile(fileext = ".xlsx")
  suppressMessages(mebr:::.write_for_review_xlsx_styled(p,
    summary_df = mebr:::.build_summary_df(data.frame()),
    augmented_sheets = list(Glossary = data.frame(a = 1), Summary = data.frame(b = 2)),
    fired_codes = "TEMP_RANGE_UNUSUAL", verdict = "FAIL"))
  expect_true(file.exists(p))
  tabs <- openxlsx::getSheetNames(p)
  expect_true(all(c("Summary", "Glossary") %in% tabs))
  # The submitter's sheets are there, under names of their own.
  expect_true(all(c("GLOSSARY_SHEET", "SUMMARY_SHEET") %in% tabs))
  expect_identical(anyDuplicated(toupper(tabs)), 0L)
})

test_that("the review workbook does not clear timeseries findings it could not plot", {
  skip_if_not_installed("openxlsx")
  p <- withr::local_tempfile(fileext = ".xlsx")
  per_row <- .temp_per_row()
  # No timeseries sheet to draw from, so no plot.
  suppressMessages(mebr:::.write_for_review_xlsx_styled(p,
    summary_df = mebr:::.build_summary_df(data.frame()),
    augmented_sheets = list(Metadata = data.frame(a = 1)),
    temperature_bundle = list(per_row = per_row),
    dataset_sheets = list(Other = data.frame(a = 1)),
    fired_codes = "TEMP_RANGE_UNUSUAL", verdict = "FAIL"))
  tabs <- openxlsx::getSheetNames(p)
  expect_true(all(c("Timeseries findings", "Temperature findings") %in% tabs))
  ts_tab <- unlist(openxlsx::read.xlsx(p, "Timeseries findings", colNames = FALSE))
  expect_false(any(grepl("No temperature findings|Every sensor passed", ts_tab)))
  expect_true(any(grepl("could not be drawn", ts_tab, fixed = TRUE)))
  expect_true(any(grepl("Temperature findings tab", ts_tab, fixed = TRUE)))

  # With no findings at all, the tab still says every sensor passed.
  p2 <- withr::local_tempfile(fileext = ".xlsx")
  suppressMessages(mebr:::.write_for_review_xlsx_styled(p2,
    summary_df = mebr:::.build_summary_df(data.frame()),
    augmented_sheets = list(Metadata = data.frame(a = 1)),
    temperature_bundle = list(per_row = per_row[0, ]),
    dataset_sheets = list(Other = data.frame(a = 1)), verdict = "PASS"))
  ts_tab <- unlist(openxlsx::read.xlsx(p2, "Timeseries findings", colNames = FALSE))
  expect_true(any(grepl("No temperature findings", ts_tab, fixed = TRUE)))
})

test_that(".unique_tab_name adds a suffix only on a clash, in any case", {
  u <- mebr:::.unique_tab_name
  expect_identical(u("METADATA", c("Summary", "Glossary")), "METADATA")
  expect_identical(u("GLOSSARY", c("Summary", "Glossary")), "GLOSSARY_SHEET")
  expect_identical(u("GLOSSARY", c("Glossary", "GLOSSARY_SHEET")), "GLOSSARY_SHEET2")
  long <- strrep("A", 31)
  expect_identical(nchar(u(long, long)), 31L)
})

test_that("a report-and-workbook build's PDF reports no failed package, and no pass for unchecked coordinates (end to end)", {
  skip_on_cran()
  skip_if_not_installed("openxlsx")
  skip_if_not(isTRUE(rmarkdown::pandoc_available()), "pandoc unavailable")
  skip_if(!nzchar(Sys.which("xelatex")) && !nzchar(Sys.which("tectonic")),
          "no LaTeX engine available")
  fx <- test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  dir <- withr::local_tempdir()
  out <- withr::local_tempdir()
  file.copy(fx, file.path(dir, "ExamplePass.xlsx"))
  pdf_doc <- rmarkdown::pdf_document
  testthat::local_mocked_bindings(
    pdf_document = function(...) { a <- list(...); a$keep_tex <- TRUE; do.call(pdf_doc, a) },
    .package = "rmarkdown")
  # The location checks stop with an error: validate_geo() is mocked to fail
  # with the error the sphere engine gives for a country outline it rejects.
  testthat::local_mocked_bindings(
    validate_geo = function(...) stop("Loop 0 is not valid: Edge 14 crosses edge 76"),
    .package = "mebr")
  utils::capture.output(suppressWarnings(suppressMessages(
    run_pipeline(mdb_config(dir, out, reference_year = 2026L, review_only = TRUE)))))
  tex_path <- list.files(out, "-report[.]tex$", recursive = TRUE, full.names = TRUE)
  expect_length(tex_path, 1L)
  tex <- paste(readLines(tex_path[[1]], warn = FALSE), collapse = "\n")
  # No archive was asked for, so nothing failed and nobody needs contacting,
  # and the passing report does not ask for a folder to be sent for upload.
  expect_false(grepl("intake zip|could not be built|resolve this manually", tex))
  expect_match(tex, "File identifier: none (no submission package was built)", fixed = TRUE)
  expect_false(grepl("Email the submission package", tex, fixed = TRUE))
  expect_match(tex, "There is nothing to send yet", fixed = TRUE)
  # When there is one, the package goes to the MDB team by email.
  expect_match(gsub("\n", " ", tex), "and email it to the MDB team at \\href{mailto:",
               fixed = TRUE)
  # The location checks did not run, and section 7 says so.
  expect_match(tex, "The location checks could not be run on this dataset", fixed = TRUE)
  expect_false(grepl("passed all location checks", tex, fixed = TRUE))
  # The run info says nothing was packaged.
  info <- list.files(out, "^_RUN_INFO[.]txt$", recursive = TRUE, full.names = TRUE)
  expect_true(length(info) >= 1L)
  stamp <- readLines(info[[1]], warn = FALSE)
  expect_true(any(grepl("^Checked with mebr ", stamp)))
  expect_false(any(grepl("packaged", stamp, fixed = TRUE)))
})
