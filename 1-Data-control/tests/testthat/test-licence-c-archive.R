# These tests cover the note on data licensed C (controlled access) in the app
# banner and the PDF (.licence_c_note in validate_licence.R). It says that using
# the data needs the MDB Committee approval and that the data gets no DOI. Data
# only partly licensed C gets the same note, worded for that part.
#
# Where the download includes the encrypted archive (-BEXIS.zip), the note adds
# that this file can still be sent to the MDB whatever the licence. The banner
# adds it before a build and after a build whose package holds it, not when no
# archive is offered (e.g. report and workbook only, failed build).

skip_if_not_installed("shiny")

html_of <- function(x) paste(as.character(x), collapse = " ")
c_line <- "It gets no DOI."
archive_line <-"The submission package contains the encrypted archive (the file ending in -BEXIS.zip). This file can still be sent to the MDB for further processing, regardless of the licence."

test_that("the C note says why the package holds a -BEXIS.zip only beside the archive", {
  expect_match(mebr:::.licence_c_note("C", archive = TRUE), archive_line, fixed = TRUE)
  expect_match(mebr:::.licence_c_note(c("C", "CC-BY"), archive = TRUE), archive_line,
               fixed = TRUE)
  expect_false(grepl("encrypted archive", mebr:::.licence_c_note("C"), fixed = TRUE))
  expect_null(mebr:::.licence_c_note("CC-BY", archive = TRUE))
  # Plain words: the hyphen, never the em-dash.
  expect_false(grepl("—", mebr:::.licence_c_note("C", archive = TRUE), fixed = TRUE))
})

test_that("the banner's C note and the download agree about the archive", {
  rv <- list(dl_kind = NULL, proc = NULL, mode = NULL, build_note = NULL,
    verdicts = c(SamplePersonG = "PASS"), sheet_detections = list(), has_heights = FALSE,
    height_detections = list(), unit_detections = list(), licence_detections = list(),
    missing_height_detections = list(), geo_transforms = NULL, meta_preview = NULL,
    decimal_restore = FALSE, licence_values = "C",
    flags = data.frame(severity = character(0), flag_code = character(0),
                       sheet = character(0), column = character(0),
                       stringsAsFactors = FALSE))
  banner <- function(rv) html_of(mebr:::.render_verdict_banner(rv, uncertain_acked = TRUE))
  # Before the build: the button lists the encrypted archive, the note says why.
  before <- banner(rv)
  expect_match(before, "encrypted archive", fixed = TRUE)
  expect_match(before, paste(c_line, archive_line), fixed = TRUE)
  # After a package build whose zip holds it.
  rv$dl_kind <- "package"; rv$dl_id <- "SamplePersonG"
  rv$dl_names <- c("SamplePersonG-report.pdf", "SamplePersonG_for_review.xlsx",
                   "SamplePersonG-BEXIS.zip", "csv", "SamplePersonG-source.xlsx")
  built <- banner(rv)
  expect_match(built, "encrypted archive", fixed = TRUE)
  expect_match(built, archive_line, fixed = TRUE)
  # The report and workbook alone hold no archive, so the note does not name one.
  rv$dl_kind <- "revision"
  rv$dl_names <- c("SamplePersonG-report.pdf", "SamplePersonG_for_review.xlsx")
  review <- banner(rv)
  expect_match(review, c_line, fixed = TRUE)
  expect_false(grepl("BEXIS.zip", review, fixed = TRUE))
})

test_that("the PDF's next steps say it where the box lists the archive", {
  rmd <- testthat::test_path("..", "..", "inst", "report", "pipeline_report.Rmd")
  skip_if_not(file.exists(rmd), "package sources not available")
  src <- readLines(rmd, warn = FALSE)
  from <- grep("^\\.render_next_steps <- function", src)
  to <- which(grepl("^```[[:space:]]*$", src) & seq_along(src) > from)[1]
  box <- function(fail, built) {
    env <- new.env(parent = asNamespace("mebr"))
    env$contact <- "beta_desk@example.org"
    env$DF <- list(METADATA = data.frame(LICENCE = "C", stringsAsFactors = FALSE))
    env$BEXIS.eval <- fail
    env$params <- list(package_built = built, identifier = "SamplePersonG",
                       source_files = "SamplePersonG.xlsx")
    paste(utils::capture.output(eval(parse(text = src[from:(to - 1L)]), envir = env)),
          collapse = " ")
  }
  pass <- box(FALSE, TRUE)
  expect_match(pass, "the encrypted archive", fixed = TRUE)
  expect_match(pass, "\\textbf{Licence C.}", fixed = TRUE)
  expect_match(pass, archive_line, fixed = TRUE)
  # A report built without a package, and a failing report, list no archive.
  expect_false(grepl("BEXIS.zip", box(FALSE, FALSE), fixed = TRUE))
  # A passing report whose archive failed to build (package_built NA): the red
  # banner above says the archive is missing, so the C note does not say the
  # package holds it.
  failed <- box(FALSE, NA)
  expect_match(failed, "\\textbf{Licence C.}", fixed = TRUE)
  expect_false(grepl("BEXIS.zip", failed, fixed = TRUE))
  fail <- box(TRUE, NA)
  expect_match(fail, "\\textbf{Licence C.}", fixed = TRUE)
  expect_false(grepl("BEXIS.zip", fail, fixed = TRUE))
})
