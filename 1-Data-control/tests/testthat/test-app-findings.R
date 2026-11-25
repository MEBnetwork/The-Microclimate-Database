# The Findings tab names the sheet a TS_TIME_MISSING finding is about.
#
# Its "How to fix" says "Add a Time column to the named sheet(s)", so the tab
# names the sheet. Otherwise the name would sit only in the finding's detail (in
# _FLAGS.csv and rv$flags), which the tab shows only to tell twin findings
# apart.

skip_if_not_installed("shiny")

html_of <- function(x) paste(as.character(x), collapse = " ")

# A TS_TIME_MISSING row as _FLAGS.csv carries it, from the validator's own text
# for two sheets of which the second has no Time column.
time_missing_row <- function(with_time = "Logger A", without = "Logger B readings") {
  a <- data.frame(Raw_data_identifier = "R1", Year = 2020L, Month = 6L,
                  Day = 1:3, Time = "12:00", T1 = c(5, 6, 7),
                  stringsAsFactors = FALSE)
  b <- data.frame(Raw_data_identifier = "R2", Year = 2020L, Month = 6L,
                  Day = 1:3, T1 = c(5, 6, 7), stringsAsFactors = FALSE)
  res <- suppressMessages(mebr:::validate_timeseries(
    stats::setNames(list(a, b), c(with_time, without)), "D"))
  f <- res$flags[res$flags$flag == "TS_TIME_MISSING", , drop = FALSE]
  data.frame(sheet = "TIMESERIES", column = "TIME", severity = "Critical",
             flag_code = "TS_TIME_MISSING",
             detail = paste0(f$description, " Fix: ", f$suggestion),
             stringsAsFactors = FALSE)
}

test_that("the Findings tab names the sheet that has no Time column", {
  fl <- time_missing_row()
  h <- html_of(mebr:::.render_flags_accordion(fl))
  expect_match(h, "Sheet without a Time column: Logger B readings", fixed = TRUE)
  # Only that sheet, and in plain words rather than the validator's own text.
  expect_false(grepl("Logger A", h, fixed = TRUE))
  expect_false(grepl("downstream joins", h, fixed = TRUE))
  expect_match(h, "How to fix")
})

test_that("several sheets without a Time column are all named", {
  fl <- time_missing_row()
  fl$detail <- sub("Logger B readings", "Logger B readings, Logger C", fl$detail,
                   fixed = TRUE)
  h <- html_of(mebr:::.render_flags_accordion(fl))
  expect_match(h, "Sheets without a Time column: Logger B readings, Logger C",
               fixed = TRUE)
})

test_that("a detail the sheet cannot be read from is shown as written", {
  fl <- time_missing_row()
  fl$detail <- "Logger B readings has no time of day."
  h <- html_of(mebr:::.render_flags_accordion(fl))
  expect_match(h, "Logger B readings has no time of day.", fixed = TRUE)
  # Other findings keep their detail to themselves unless they are twins.
  fl2 <- data.frame(sheet = "METADATA", column = "UNIT", severity = "Critical",
                    flag_code = "MC_UNIT_MISSING", detail = "Row 4 has no unit.",
                    stringsAsFactors = FALSE)
  expect_false(grepl("Row 4 has no unit.", html_of(mebr:::.render_flags_accordion(fl2)),
                     fixed = TRUE))
})

test_that("a second sheet without Time is named on the Findings tab (end to end)", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr", "openxlsx", "readxl", "withr"))
    skip_if_not_installed(p)
  skip_if_not(file.exists(testthat::test_path("fixtures", "ExamplePass.xlsx")))
  local_app_worker()
  got <- check_in_app(example_pass_variant(second_without_time = "Raw time series data B"))
  expect_identical(got$verdict, "FAIL")
  expect_match(got$findings, "TS_TIME_MISSING", fixed = TRUE)
  expect_match(got$findings, "Sheet without a Time column: Raw time series data B",
               fixed = TRUE)
})
