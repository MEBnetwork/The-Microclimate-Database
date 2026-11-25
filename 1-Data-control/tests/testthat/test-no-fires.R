# "fires" is kept out of the texts the submitter reads, because it is developer
# jargon. The glossary uses the "We flag ..." form instead, as TS_VALUE_CONFLICT
# does.

test_that("the glossary lines say what we flag, verbatim", {
  g <- mebr:::.FLAG_GLOSSARY
  expect_true(endsWith(g$ELEVATION_IMPLAUSIBLE_FOR_COUNTRY$description, paste(
    "A generous margin is allowed above the country's highest point and below its lowest, so we",
    "flag values that are out by a lot rather than by a few metres.")))
  expect_identical(g$HABITAT_PAIR_INCOMPLETE$description, paste(
    "HABITAT_TYPE and HABITAT_SUB_TYPE go together: both must be filled in on the same row. We",
    "flag a row where one of the two is filled in and the other is left empty."))
  expect_identical(g$CROSSREF_PEOPLE_LINKAGE_INCOMPLETE$description, paste(
    "Some Metadata rows are not owned by anyone: their meta_id is not referenced by any row in",
    "the People sheet. Every timeseries needs a data owner, so no row may be left unassigned. We",
    "flag this only when we cannot fill the gap safely ourselves, for example when different",
    "people each own a different set of rows and some rows fall outside all of them."))
  # TS_VALUE_CONFLICT's general line, no "fires", no "agree".
  expect_identical(g$TS_VALUE_CONFLICT$description, paste(
    "A sensor can only record one value at a given moment, so each Raw_data_identifier should",
    "have one measurement per date and time. We flag a sensor that has two or more different",
    "values at the same timestamp. Repeated timestamps with the same value, or where the extra",
    "copy is blank, are not flagged."))
  # Nowhere in the glossary any more: no general line, advice, location or
  # example says "fires" or "fired".
  txt <- c(unlist(lapply(g, function(e) c(e$description, e$suggestion, e$severity_descriptions,
                                          e$severity_suggestions))),
           mebr:::.FLAG_LOCATIONS, mebr:::.FLAG_EXAMPLES)
  expect_false(any(grepl("\\bfire[sd]?\\b", txt, ignore.case = TRUE)))
})

test_that("the Date findings tab says why we flagged it", {
  skip_if_not_installed("openxlsx")
  sdf <- data.frame(
    `Flag code` = "TS_YEAR_UNUSUAL", Severity = "MAJOR", Kind = "issue",
    Source = "", Description = "", Sheet = "TIMESERIES", Column = "Year",
    `Example value` = "", `Rows affected` = "1", `Sample rows` = "2",
    `Suggested action` = "", check.names = FALSE, stringsAsFactors = FALSE)
  pr <- data.frame(identifier = "DS", sheet = "Raw time series data", row = 2L, column = "Year",
                   flag_code = "TS_YEAR_UNUSUAL", severity = "MAJOR", detail = "YEAR 2080",
                   stringsAsFactors = FALSE)
  ts <- data.frame(Raw_data_identifier = "A", Year = c(2020L, 2080L), Month = 5L, Day = 3L,
                   Time = "12:00", clim_ts_values = c(1, 2), stringsAsFactors = FALSE)
  path <- file.path(withr::local_tempdir(), "DS_for_review.xlsx")
  mebr:::.write_for_review_xlsx_styled(path, sdf, augmented_sheets = list(), verdict = "PASS",
                                       pr_one = pr,
                                       dataset_sheets = list(`Raw time series data` = ts))
  expect_true("Date findings" %in% openxlsx::getSheetNames(path))
  cells <- unlist(openxlsx::read.xlsx(path, "Date findings", colNames = FALSE,
                                      skipEmptyRows = FALSE))
  expect_true("Why we flagged it:" %in% cells)
  expect_true("Expected:" %in% cells)
  expect_false(any(grepl("fired", cells, fixed = TRUE)))
})
