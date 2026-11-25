# The PDF shows a long levels-violation row whole, the glossary says where the workbook
# marks a copied pair, and the height unit context line has no "readings".

test_that("the PDF shows a long SCHEMA_LEVELS_VIOLATION row whole", {
  long <- paste("26 invalid values (e.g. 'MicroLog', 'Rotronic', 'TRAX elektronik', 'SKYE',",
                "'Onset'): Values should be in the list. Fix: Replace the value with one from",
                "the standard list shown with the finding in the review workbook, using the",
                "exact spelling from that list (for example 'YES', not 'Y'). Please check",
                "spaces, capitals and dashes too. If your value is something the list does not",
                "have yet, please get in touch with the MDB team so it can be added.")
  expect_gt(nchar(long), 350L)
  shown <- mebr:::.pdf_cut_issue(c(long, long), c("SCHEMA_LEVELS_VIOLATION", "SCHEMA_RANGE_VIOLATION"))
  expect_identical(shown[1], long)
  expect_match(shown[2], "... (*)", fixed = TRUE)
})

test_that("the glossary says where the workbook marks a copied pair", {
  # The location names both kinds of copied pair: two Raw_data_identifiers, or
  # two columns of one.
  expect_identical(unname(mebr:::.FLAG_LOCATIONS[["TS_DUPLICATE_SERIES"]]),
                   paste("Timeseries sheet: the measurements of two Raw_data_identifiers, or of two",
                         "columns of one; the review workbook marks their rows on the Metadata tab and",
                         "lists them on the Identical measurements tab"))
  # Still a timeseries finding for mdb_explain_flag.
  expect_true(isTRUE(mdb_explain_flag("TS_DUPLICATE_SERIES")$timeseries))
})

test_that("no 'readings' in the height unit context line", {
  f <- testthat::test_path("..", "..", "R", "detect_height.R")
  skip_if_not(file.exists(f), "package source not at hand")
  src <- readLines(f, warn = FALSE)
  expect_false(any(grepl("These readings come from", src, fixed = TRUE)))
  expect_true(any(grepl("These measurements come from more than one logger type,", src, fixed = TRUE)))
})
