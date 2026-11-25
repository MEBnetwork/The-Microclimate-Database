# The upload panel says what a file holds before the check runs. For a parquet
# (one wide table whose SheetName column says which sheet each row came from),
# it reads only that column to get the sheet names, and names what is missing by
# the same rules the check rejects on: Metadata and People are found by sheet
# name, the timeseries by its columns. Otherwise, the panel would say "This file
# has everything we need" for any parquet with a SheetName column, and a parquet
# with no People sheet would be promised a check and then REJECTED.

ts_sheet <- "Raw time series data"

example_sheets <- function() {
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  sh <- readxl::excel_sheets(fx)
  stats::setNames(lapply(sh, function(s) as.data.frame(readxl::read_excel(fx, sheet = s))), sh)
}

# ExamplePass as a SheetName parquet (the converter's layout: one wide table,
# a SheetName column), holding only `keep` of its sheets. Small row groups, so
# the sheet names are read across several of them.
example_parquet <- function(keep = names(example_sheets())) {
  sh <- example_sheets()[keep]
  rows <- lapply(names(sh), function(s) {
    d <- sh[[s]]
    if (!nrow(d)) return(NULL)        # an empty sheet has no rows to carry its name
    d[] <- lapply(d, as.character)
    d$SheetName <- s
    d
  })
  p <- tempfile(fileext = ".parquet")
  arrow::write_parquet(dplyr::bind_rows(rows), p, chunk_size = 7L)
  p
}

example_workbook <- function(drop = character(0), keep = NULL) {
  sh <- example_sheets()
  sh <- sh[if (is.null(keep)) setdiff(names(sh), drop) else keep]
  wb <- openxlsx::createWorkbook()
  for (s in names(sh)) { openxlsx::addWorksheet(wb, s); openxlsx::writeData(wb, s, sh[[s]]) }
  p <- tempfile(fileext = ".xlsx")
  openxlsx::saveWorkbook(wb, p, overwrite = TRUE)
  p
}

nonempty <- function() {
  sh <- example_sheets()
  names(sh)[vapply(sh, nrow, integer(1)) > 0L]
}

test_that("a parquet's sheet names are read from its SheetName column", {
  skip_if_not_installed("arrow")
  p <- example_parquet()
  expect_gt(arrow::ParquetFileReader$create(p)$num_row_groups, 1L)
  expect_setequal(.app_parquet_sheet_names(p), nonempty())
  p2 <- example_parquet(setdiff(nonempty(), "People"))
  expect_setequal(.app_parquet_sheet_names(p2), setdiff(nonempty(), "People"))
})

test_that("a SheetName parquet without People is not 'everything we need'", {
  skip_if_not_installed("arrow")
  all_sheets <- names(example_sheets())
  full <- .app_peek_file("Demo.parquet", example_parquet())
  expect_true(full$multi)
  expect_true(full$complete)
  expect_length(full$missing, 0L)
  expect_true(all(c("metadata", "people", "timeseries") %in% full$roles_inside))

  nopeople <- .app_peek_file("SamplePersonK.parquet",
                             example_parquet(setdiff(all_sheets, "People")))
  expect_true(nopeople$multi)
  expect_false(nopeople$complete)
  expect_identical(nopeople$missing, "people")
  expect_false("people" %in% nopeople$roles_inside)

  nots <- .app_peek_file("Demo.parquet", example_parquet(setdiff(all_sheets, ts_sheet)))
  expect_identical(nots$missing, "timeseries")
})

test_that("a workbook is held to the same parts, and one table alone is never complete", {
  full <- .app_peek_file("Demo.xlsx", example_workbook())
  expect_true(full$complete)
  nopeople <- .app_peek_file("Demo.xlsx", example_workbook(drop = "People"))
  expect_false(nopeople$complete)
  expect_identical(nopeople$missing, "people")
  meta_only <- .app_peek_file("Demo.xlsx", example_workbook(drop = ts_sheet))
  expect_identical(meta_only$missing, "timeseries")
  # A timeseries on its own is a part of a split, not a submission.
  ts_only <- .app_peek_file("Demo.xlsx", example_workbook(keep = ts_sheet))
  expect_false(ts_only$multi)
  expect_false(ts_only$complete)
  expect_identical(.app_detect_role(ts_only), "timeseries")
})

test_that("a sheet with no cells at all does not count as a part of a workbook", {
  # The loader drops such a sheet, so a workbook whose People sheet has no cells
  # is rejected for having no People sheet; the panel now says so before the
  # check, and Excel's empty Sheet2 is not listed (v0.9.96).
  p <- example_workbook(drop = "People")
  wb <- openxlsx::loadWorkbook(p)
  openxlsx::addWorksheet(wb, "People")
  openxlsx::addWorksheet(wb, "Sheet2")
  openxlsx::saveWorkbook(wb, p, overwrite = TRUE)
  pk <- .app_peek_file("Demo.xlsx", p)
  expect_true(pk$multi)
  expect_false(pk$complete)
  expect_identical(pk$missing, "people")
  expect_false(any(c("People", "Sheet2") %in% pk$sheets))
  # A full workbook with an empty Sheet2 is still everything a check needs.
  p2 <- example_workbook()
  wb <- openxlsx::loadWorkbook(p2); openxlsx::addWorksheet(wb, "Sheet2")
  openxlsx::saveWorkbook(wb, p2, overwrite = TRUE)
  expect_true(.app_peek_file("Demo.xlsx", p2)$complete)
})

test_that("a column name that is not valid UTF-8 does not hide the timeseries", {
  # A name that is not valid UTF-8 (e.g., a mangled column name such as
  # "\xc3.\xc2.add") is left out before the names are upper-cased
  # (.app_upper_names). This holds for sheet names too, and the test passes the
  # bad name as both. Otherwise, toupper() would throw an error, and the panel
  # would say the file has "no timeseries".
  bad <- rawToChar(as.raw(c(0xc3, 0x2e, 0xc2, 0x2e, 0x61, 0x64, 0x64)))
  Encoding(bad) <- "UTF-8"
  expect_false(validUTF8(bad))
  cols <- c("meta_id", "Raw_data_identifier", bad, "SheetName", "Year", "Time (24H)", "value")
  expect_setequal(.app_roles_by_sheet_name(c("Metadata", "People", ts_sheet), cols),
                  c("metadata", "people", "timeseries"))
  expect_length(.app_missing_parts(c("Metadata", "People", bad), TRUE), 0L)
})

test_that("the note names what is missing", {
  # Since v0.9.96 a separate People or Metadata file joins a workbook that
  # lacks that sheet, as a separate timeseries file does, so the note offers it.
  expect_identical(.app_missing_parts_note("people"),
    "This file has no People sheet. Add it to your file or as a separate file before checking.")
  expect_identical(.app_missing_parts_note("timeseries"),
    paste("This file has your metadata but no timeseries. If your timeseries is a",
          "separate file, add it before checking."))
  expect_identical(.app_missing_parts_note(c("metadata", "people")),
    paste("This file has no Metadata sheet and no People sheet. Add them to your file",
          "or as separate files before checking."))
  expect_identical(.app_missing_parts_note(c("people", "timeseries")),
    paste("This file has no People sheet and no timeseries. Add the People sheet to",
          "your file or as a separate file. If your timeseries is a separate file, add",
          "it before checking."))
  # A file that has none of the three parts a check needs: no Metadata sheet, no
  # People sheet and no timeseries.
  expect_identical(.app_missing_parts_note(c("metadata", "people", "timeseries")),
    paste("This file has no Metadata sheet, no People sheet and no timeseries. Add the",
          "Metadata and People sheets to your file or as separate files. If your",
          "timeseries is a separate file, add it before checking."))
  expect_match(.app_missing_parts_note(NA_character_), "could not read which sheets")
  expect_false(any(grepl("—", c(.app_missing_parts_note("people"),
                                      .app_missing_parts_note(c("people", "timeseries")),
                                      .app_missing_parts_note(NA_character_)))))
})

upload_panel_text <- function(paths, names) {
  got <- new.env()
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(name = names, size = file.size(paths), type = "",
                                        datapath = paths, stringsAsFactors = FALSE))
    # The reading spinner holds the panel for 0.6 s of real time, not virtual.
    Sys.sleep(0.8); session$elapse(1000); session$flushReact()
    got$panel <- paste(unlist(output$upload_panel), collapse = " ")
    got$warnings <- paste(unlist(output$role_warnings), collapse = " ")
    got$copies <- paste(unlist(output$copy_questions), collapse = " ")
    session$close()
  })
  as.list(got)
}

test_that("the upload panel tells a parquet without People what it lacks", {
  for (p in c("shiny", "bslib", "DT", "arrow")) skip_if_not_installed(p)
  all_sheets <- names(example_sheets())
  got <- upload_panel_text(example_parquet(setdiff(all_sheets, "People")), "SamplePersonK.parquet")
  expect_match(got$panel, "This file has no People sheet")
  expect_no_match(got$panel, "everything we need")
  got <- upload_panel_text(example_parquet(), "Demo.parquet")
  expect_match(got$panel, "This file has everything we need")
})

test_that("a People file beside a parquet without People is not called a second copy", {
  for (p in c("shiny", "bslib", "DT", "arrow")) skip_if_not_installed(p)
  all_sheets <- names(example_sheets())
  pq <- example_parquet(setdiff(all_sheets, "People"))
  pp <- tempfile(fileext = ".csv")
  utils::write.csv(example_sheets()$People, pp, row.names = FALSE, na = "")
  got <- upload_panel_text(c(pq, pp), c("Demo.parquet", "People_Demo.csv"))
  expect_no_match(got$warnings, "already contains a People sheet")
  expect_identical(got$copies, "")
  # ... while one beside a parquet that has People is asked about (v0.9.97:
  # which copy to use, before the check).
  got <- upload_panel_text(c(example_parquet(), pp), c("Demo.parquet", "People_Demo.csv"))
  expect_match(got$copies, paste("Your file Demo.parquet has a People sheet (1 row), and",
                                 "you also uploaded People_Demo.csv (1 row). Which should",
                                 "we use?"), fixed = TRUE)
})
