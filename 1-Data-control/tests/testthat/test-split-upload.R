# A split upload is a metadata workbook plus the timeseries in a file of its
# own. The app copies the files for the check as <id>.xlsx and
# TIMESERIES_<id>.<ext>, <id> being the submission's name, so the loader groups
# them.
#
# A CSV, TXT or TSV timeseries always joins its <id> group. An .xlsx or .ods
# timeseries joins only when another file in the upload has the same <id>.
# Otherwise, it would stay a dataset of its own, giving two REJECTED datasets.

# ExamplePass cut in two in `dir`: every sheet but the timeseries in
# <id>.xlsx (or `meta_name`), the timeseries sheet alone in `ts_name`. An .xlsx
# timeseries can carry extra sheets: `ts_empty` with no cells at all (Excel's
# Sheet2), `ts_notes` with one line of text each.
split_example <- function(dir, ts_ext = "xlsx", id = "Demo",
                          meta_name = paste0(id, ".xlsx"),
                          ts_name = sprintf("TIMESERIES_%s.%s", id, ts_ext),
                          ts_empty = character(0), ts_notes = character(0)) {
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  ts_sheet <- "Raw time series data"
  wb <- openxlsx::createWorkbook()
  for (s in setdiff(readxl::excel_sheets(fx), ts_sheet)) {
    openxlsx::addWorksheet(wb, s)
    openxlsx::writeData(wb, s, readxl::read_excel(fx, sheet = s))
  }
  meta <- file.path(dir, meta_name)
  openxlsx::saveWorkbook(wb, meta, overwrite = TRUE)
  ts <- as.data.frame(readxl::read_excel(fx, sheet = ts_sheet))
  tsp <- file.path(dir, ts_name)
  if (ts_ext == "xlsx") {
    w <- openxlsx::createWorkbook()
    openxlsx::addWorksheet(w, "Logger readings")
    openxlsx::writeData(w, "Logger readings", ts)
    for (s in ts_empty) openxlsx::addWorksheet(w, s)
    for (s in ts_notes) {
      openxlsx::addWorksheet(w, s)
      openxlsx::writeData(w, s, "Loggers moved to the north plot in 2021.")
    }
    openxlsx::saveWorkbook(w, tsp, overwrite = TRUE)
  } else if (ts_ext == "parquet") {
    arrow::write_parquet(ts, tsp)
  } else {
    utils::write.csv(ts, tsp, row.names = FALSE, na = "")
  }
  c(meta = meta, ts = tsp)
}

load_norm <- function(paths) {
  suppressMessages(normalise_structure(load_files(paths), paths = paths))
}

# ExamplePass as <id>.xlsx in `dir` without the sheets in `drop`, and one of
# its sheets (or `df`) as a file of its own named `name`.
example_without <- function(dir, drop, id = "Demo") {
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  wb <- openxlsx::createWorkbook()
  for (s in setdiff(readxl::excel_sheets(fx), drop)) {
    openxlsx::addWorksheet(wb, s)
    openxlsx::writeData(wb, s, readxl::read_excel(fx, sheet = s))
  }
  p <- file.path(dir, paste0(id, ".xlsx"))
  openxlsx::saveWorkbook(wb, p, overwrite = TRUE)
  p
}
sheet_as_file <- function(dir, name, sheet = NULL, df = NULL) {
  if (is.null(df)) df <- as.data.frame(readxl::read_excel(
    testthat::test_path("fixtures", "ExamplePass.xlsx"), sheet = sheet))
  p <- file.path(dir, name)
  if (tolower(tools::file_ext(name)) == "xlsx") {
    wb <- openxlsx::createWorkbook()
    openxlsx::addWorksheet(wb, "Sheet1")
    openxlsx::writeData(wb, "Sheet1", df)
    openxlsx::saveWorkbook(wb, p, overwrite = TRUE)
  } else {
    utils::write.csv(df, p, row.names = FALSE, na = "")
  }
  p
}

test_that("a spreadsheet named for a role joins its identifier's group, as a CSV does", {
  expect_identical(
    .joins_by_name(c("TIMESERIES_Demo.csv", "Data_Demo.csv", "Demo.csv",
                     "TIMESERIES_Demo.xlsx", "Timeseries_Demo.xlsx",
                     "PEOPLE_Demo.ods", "VEGETATION DATA_Demo.xlsx",
                     "Demo.xlsx", "SamplePersonJ_Extra.xlsx", "TIMESERIES.xlsx",
                     "TIMESERIES_Demo.parquet")),
    c(TRUE, TRUE, TRUE,
      TRUE, TRUE,
      TRUE, TRUE,
      FALSE, FALSE, FALSE,
      FALSE))
  # The tokens the app writes for a split are the ones the loader joins on.
  app_tokens <- Filter(function(t) !is.na(t),
                       vapply(.APP_ROLES, function(r) r$token, character(1)))
  expect_setequal(unname(app_tokens), .ROLE_FILE_TOKENS)
})

test_that("a spreadsheet joins by its name only when there is a group to join", {
  # The app names the workbook after the submission, so a name that starts with
  # a role token could be read as {ROLE}_{Identifier}. .joins_by_name() reads a
  # spreadsheet that way only when another uploaded file can join it under that
  # identifier. This prevents a split under the name "People_Alps" from giving
  # two REJECTED datasets, Alps and People_Alps, and a lone "Metadata_Alps.xlsx"
  # from being renamed to Alps.
  expect_identical(.joins_by_name(c("People_Alps.xlsx", "TIMESERIES_People_Alps.csv")),
                   c(FALSE, TRUE))
  expect_identical(.joins_by_name(c("metadata_alps.xlsx", "TIMESERIES_metadata_alps.csv")),
                   c(FALSE, TRUE))
  expect_identical(.joins_by_name(c("People_Alps.xlsx", "TIMESERIES_People_Alps.xlsx")),
                   c(FALSE, TRUE))
  expect_false(.joins_by_name("Metadata_Alps.xlsx"))
  expect_false(.joins_by_name("TIMESERIES_Demo.xlsx"))
  # Files that are all named for a role join each other.
  expect_true(all(.joins_by_name(c("METADATA_X.xlsx", "PEOPLE_X.xlsx", "TIMESERIES_X.xlsx"))))
  expect_identical(.joins_by_name(c("METADATA_X.xlsx", "TIMESERIES_X.csv")), c(TRUE, TRUE))
  expect_identical(.joins_by_name(c("Demo.parquet", "TIMESERIES_Demo.ods")), c(FALSE, TRUE))
})

test_that("a submission named like a role keeps its name and its timeseries", {
  for (ext in c("csv", "xlsx")) {
    d <- withr::local_tempdir()
    p <- split_example(d, ext, id = "People_Alps")
    norm <- load_norm(unname(p))
    expect_identical(names(norm$data), "People_Alps", info = ext)
    expect_true("TIMESERIES" %in% names(norm$data$People_Alps), info = ext)
    expect_true(all(c("Metadata", "People") %in% names(norm$data$People_Alps)), info = ext)
    expect_length(norm$collisions, 0L)
    hit <- .source_files_for_id(unname(p), "People_Alps")
    expect_identical(basename(hit$path), basename(unname(p)), info = ext)
    expect_identical(hit$type, c(NA, "TIMESERIES"), info = ext)
  }
  # One workbook named like a role keeps that name.
  d <- withr::local_tempdir()
  one <- file.path(d, "Metadata_Alps.xlsx")
  file.copy(testthat::test_path("fixtures", "ExamplePass.xlsx"), one)
  expect_identical(names(load_norm(one)$data), "Metadata_Alps")
})

test_that("a split whose timeseries is an .xlsx file loads as one dataset", {
  d <- withr::local_tempdir()
  p <- split_example(d, "xlsx")
  norm <- load_norm(unname(p))
  expect_identical(names(norm$data), "Demo")
  expect_true("TIMESERIES" %in% names(norm$data$Demo))
  expect_true(all(c("Metadata", "People") %in% names(norm$data$Demo)))
  expect_length(norm$collisions, 0L)
  # The timeseries is recognised by its columns, whatever its sheet was called.
  expect_true(is_timeseries_sheet(norm$data$Demo$TIMESERIES))
})

test_that("a split whose timeseries is a parquet or a CSV loads as one dataset too", {
  for (ext in c("parquet", "csv")) {
    d <- withr::local_tempdir()
    p <- split_example(d, ext)
    norm <- load_norm(unname(p))
    expect_identical(names(norm$data), "Demo", info = ext)
    expect_true("TIMESERIES" %in% names(norm$data$Demo), info = ext)
    expect_length(norm$collisions, 0L)
  }
})

# A People or Metadata file beside a workbook that lacks that sheet fills it.
# Otherwise, normalise_structure would add only a timeseries file to the
# workbook and set the People file aside as a collision (norm$collisions), so
# its data would be silently left out and the check would reject the upload for
# having no People sheet, although the app's role list offers People for a
# split.
test_that("a People or Metadata file fills the sheet the workbook lacks", {
  for (ext in c("csv", "xlsx")) {
    d <- withr::local_tempdir()
    p <- c(example_without(d, "People"),
           sheet_as_file(d, paste0("PEOPLE_Demo.", ext), "People"))
    norm <- load_norm(p)
    expect_identical(names(norm$data), "Demo", info = ext)
    expect_true("PEOPLE" %in% names(norm$data$Demo), info = ext)
    expect_length(norm$collisions, 0L)
    roles <- classify_sheets(norm$data$Demo)
    expect_identical(roles$people, "PEOPLE", info = ext)
    expect_identical(roles$metadata, "Metadata", info = ext)
    expect_identical(nrow(norm$data$Demo$PEOPLE),
                     nrow(readxl::read_excel(testthat::test_path("fixtures", "ExamplePass.xlsx"),
                                             sheet = "People")), info = ext)
  }
  # The same for a missing Metadata sheet.
  d <- withr::local_tempdir()
  p <- c(example_without(d, "Metadata"), sheet_as_file(d, "METADATA_Demo.csv", "Metadata"))
  norm <- load_norm(p)
  expect_length(norm$collisions, 0L)
  expect_identical(classify_sheets(norm$data$Demo)$metadata, "METADATA")
  expect_identical(classify_sheets(norm$data$Demo)$people, "People")
})

test_that("a second copy of a sheet the workbook already has is a sheet given twice", {
  # The reverse case: the workbook has People, and a People file with other
  # content comes beside it. Which copy is used is the submitter's choice
  # (test-sheet-copies.R); with none made, the workbook's copy is used and the
  # run records that the file was not used (norm$unused_files), so the file is
  # not dropped in silence.
  d <- withr::local_tempdir()
  ppl <- as.data.frame(readxl::read_excel(testthat::test_path("fixtures", "ExamplePass.xlsx"),
                                          sheet = "People"))
  ppl$Lastname <- paste0(ppl$Lastname, "_newer")
  p <- c(example_without(d, character(0)), sheet_as_file(d, "PEOPLE_Demo.csv", df = ppl))
  norm <- load_norm(p)
  expect_length(norm$collisions, 0L)
  expect_identical(norm$unused_files, "PEOPLE_Demo.csv")
  expect_identical(norm$copies[[1]]$by, "default")
  expect_false("PEOPLE" %in% names(norm$data$Demo))
  expect_identical(classify_sheets(norm$data$Demo)$people, "People")
  expect_false(any(grepl("_newer", norm$data$Demo$People$Lastname)))
  # A lower-case name is the same sheet as the template's, as classify_sheets reads it.
  expect_false(.fills_missing_role_sheet("people", c("Metadata", "PEOPLE")))
  expect_true(.fills_missing_role_sheet("People", c("Metadata", "Raw time series data")))
  # A timeseries is not filled by its name: it joins by its columns.
  expect_false(.fills_missing_role_sheet("TIMESERIES", "Metadata"))
})

test_that("a second workbook under the same identifier is never mixed into the first", {
  # Only a file named for its role fills a missing sheet. Demo.xlsx without
  # People and a full Demo.parquet are two versions of one dataset, so the
  # parquet's People sheet is not taken into the workbook.
  skip_if_not_installed("arrow")
  d <- withr::local_tempdir()
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  rows <- lapply(readxl::excel_sheets(fx), function(s) {
    x <- as.data.frame(readxl::read_excel(fx, sheet = s))
    if (!nrow(x)) return(NULL)
    x[] <- lapply(x, as.character); x$SheetName <- s; x
  })
  pq <- file.path(d, "Demo.parquet")
  arrow::write_parquet(dplyr::bind_rows(rows), pq)
  norm <- load_norm(c(example_without(d, "People"), pq))
  expect_named(norm$collisions, "Demo")
  expect_null(classify_sheets(norm$data$Demo)$people)
})

test_that("a role-named file joins a SheetName parquet whose name has an underscore", {
  # A SheetName parquet is loaded under its whole name ("Demo_Site"), while a
  # single-table parquet is grouped by the part after its first "_" ("Site").
  # .joins_by_name() counts a parquet under both, because which applies is known
  # only once it is read. If it counted the parquet only under "Site",
  # PEOPLE_Demo_Site.xlsx would find no group to join and would become a dataset
  # of its own: two REJECTED datasets.
  skip_if_not_installed("arrow")
  expect_identical(.joins_by_name(c("Demo_Site.parquet", "PEOPLE_Demo_Site.xlsx")),
                   c(FALSE, TRUE))
  expect_identical(.joins_by_name(c("Demo_Site.parquet", "TIMESERIES_Demo_Site.xlsx")),
                   c(FALSE, TRUE))
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  as_parquet <- function(dir, drop) {
    rows <- lapply(setdiff(readxl::excel_sheets(fx), drop), function(s) {
      x <- as.data.frame(readxl::read_excel(fx, sheet = s))
      if (!nrow(x)) return(NULL)
      x[] <- lapply(x, as.character); x$SheetName <- s; x
    })
    pq <- file.path(dir, "Demo_Site.parquet")
    arrow::write_parquet(dplyr::bind_rows(rows), pq)
    pq
  }
  d <- withr::local_tempdir()
  p <- c(as_parquet(d, "People"), sheet_as_file(d, "PEOPLE_Demo_Site.xlsx", "People"))
  norm <- load_norm(p)
  expect_identical(names(norm$data), "Demo_Site")
  expect_length(norm$collisions, 0L)
  expect_identical(classify_sheets(norm$data$Demo_Site)$people, "PEOPLE")
  hit <- .source_files_for_id(p, "Demo_Site")
  expect_identical(.bundled_source_names(hit, "Demo_Site"),
                   c("Demo_Site-source.parquet", "Demo_Site-source-PEOPLE.xlsx"))
  # The same for a timeseries .xlsx beside the parquet.
  d <- withr::local_tempdir()
  ts <- as.data.frame(readxl::read_excel(fx, sheet = "Raw time series data"))
  p <- c(as_parquet(d, "Raw time series data"),
         sheet_as_file(d, "TIMESERIES_Demo_Site.xlsx", df = ts))
  norm <- load_norm(p)
  expect_identical(names(norm$data), "Demo_Site")
  expect_true("TIMESERIES" %in% names(norm$data$Demo_Site))
  expect_length(norm$collisions, 0L)
})

test_that("every single-file role the app offers for a split joins a workbook that lacks it", {
  # The app's role list (.APP_ROLES) and what the loader joins agree: the
  # timeseries by its columns, every other role by the sheet it is named for.
  app_tokens <- Filter(function(t) !is.na(t),
                       vapply(.APP_ROLES, function(r) r$token, character(1)))
  expect_setequal(setdiff(unname(app_tokens), "TIMESERIES"), .ROLE_SHEETS_BY_NAME)
  fx_sheets <- readxl::excel_sheets(testthat::test_path("fixtures", "ExamplePass.xlsx"))
  for (tok in .ROLE_SHEETS_BY_NAME) {
    d <- withr::local_tempdir()
    drop <- fx_sheets[toupper(fx_sheets) == tok]
    p <- c(example_without(d, drop),
           sheet_as_file(d, paste0(tok, "_Demo.csv"),
                         df = data.frame(meta_id = c("a", "b"), Note = c("x", "y"))))
    norm <- load_norm(p)
    expect_true(tok %in% names(norm$data$Demo), info = tok)
    expect_length(norm$collisions, 0L)
  }
})

test_that("a spreadsheet not named for a role stays a dataset of its own", {
  d <- withr::local_tempdir()
  p <- split_example(d, "xlsx", ts_name = "Readings_Demo.xlsx")
  norm <- load_norm(unname(p))
  expect_setequal(names(norm$data), c("Demo", "Readings_Demo"))
})

test_that("the package copies a role-named spreadsheet as a source file of its dataset", {
  hit <- .source_files_for_id(c("/in/Demo.xlsx", "/in/TIMESERIES_Demo.xlsx",
                                "/in/Other.xlsx", "/in/Readings_Demo.xlsx"), "Demo")
  expect_identical(basename(hit$path), c("Demo.xlsx", "TIMESERIES_Demo.xlsx"))
  expect_identical(hit$type, c(NA, "TIMESERIES"))
  expect_identical(.bundled_source_names(hit, "Demo"),
                   c("Demo-source.xlsx", "Demo-source-TIMESERIES.xlsx"))
})

# The app end to end, with the real worker: the panel guesses the roles, the
# check gives one dataset, and it passes like the whole file.
split_check_in_app <- function(p, names, typed = NULL, expect_run = TRUE) {
  got <- new.env()
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(name = names, size = file.size(p), type = "",
                                        datapath = unname(p), stringsAsFactors = FALSE))
    got$roles <- vapply(detected()$info, function(i) i$role, character(1))
    got$guess <- detected()$guess_id
    # The panel holds off for the reading spinner, 0.6 s of real time.
    Sys.sleep(0.8); session$elapse(1000); session$flushReact()
    got$panel <- paste(unlist(output$upload_panel), collapse = " ")
    got$warnings <- paste(unlist(output$role_warnings), collapse = " ")
    # The submission name as the submitter typed it.
    if (!is.null(typed)) session$setInputs(submission_id = typed)
    session$setInputs(check = 1)
    if (expect_run) {
      testthat::expect_true(pump_until(session, function() run_finished(rv)),
                            info = "the check did not finish")
    } else {
      session$flushReact()
      got$started <- !is.null(rv$proc)
    }
    got$notice <- rv$notice
    got$verdicts <- rv$verdicts
    got$flag_codes <- if (is.null(rv$flags)) character(0) else rv$flags$flag_code
    session$close()
  })
  as.list(got)
}

test_that("the app checks a split with an .xlsx or a parquet timeseries as one dataset", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr", "arrow")) skip_if_not_installed(p)
  local_app_worker()
  for (ext in c("xlsx", "parquet")) {
    d <- withr::local_tempdir()
    p <- split_example(d, ext, meta_name = "SamplePersonH.xlsx",
                       ts_name = paste0("TIMESERIES_SamplePersonH.", ext))
    got <- split_check_in_app(p, basename(p))
    expect_identical(got$roles, c("workbook", "timeseries"), info = ext)
    expect_identical(got$guess, "SamplePersonH", info = ext)
    expect_identical(names(got$verdicts), "SamplePersonH", info = ext)
    expect_identical(unname(got$verdicts), "PASS", info = ext)
  }
})

test_that("the app checks a split under a typed name that starts with a role", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr")) skip_if_not_installed(p)
  local_app_worker()
  # A workbook and a timeseries CSV checked under the typed name 'People_Alps'
  # must give one dataset, People_Alps, that passes, and not two REJECTED
  # datasets (Alps and People_Alps).
  d <- withr::local_tempdir()
  p <- split_example(d, "csv", meta_name = "my_data.xlsx", ts_name = "loggers.csv")
  got <- split_check_in_app(p, basename(p), typed = "People_Alps")
  expect_identical(got$roles, c("workbook", "timeseries"))
  expect_identical(names(got$verdicts), "People_Alps")
  expect_identical(unname(got$verdicts), "PASS")
})

test_that("the app checks a workbook without People and a People file as one dataset", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr")) skip_if_not_installed(p)
  local_app_worker()
  # This prevents the People file from being left out and the check from
  # rejecting the upload for having no People sheet.
  d <- withr::local_tempdir()
  p <- c(example_without(d, "People", id = "SamplePersonH"),
         sheet_as_file(d, "People_SamplePersonH.csv", "People"))
  got <- split_check_in_app(p, basename(p))
  expect_identical(got$roles, c("workbook", "people"))
  expect_identical(got$guess, "SamplePersonH")
  expect_no_match(got$warnings, "already contains")
  expect_identical(names(got$verdicts), "SamplePersonH")
  expect_identical(unname(got$verdicts), "PASS")
  expect_false("CROSSREF_MISSING_SHEET" %in% got$flag_codes)

  # The reverse: a workbook that has People and a second People file. The panel
  # asks which copy to use and Check waits for the answer (test-sheet-copies.R
  # drives the answer); the panel shows no warning that the workbook already
  # contains that sheet.
  d <- withr::local_tempdir()
  ppl <- as.data.frame(readxl::read_excel(testthat::test_path("fixtures", "ExamplePass.xlsx"),
                                          sheet = "People"))
  ppl$Email <- NA
  p <- c(example_without(d, character(0), id = "SamplePersonH"),
         sheet_as_file(d, "People_SamplePersonH.csv", df = ppl))
  got <- split_check_in_app(p, basename(p), expect_run = FALSE)
  expect_identical(got$roles, c("workbook", "people"))
  expect_no_match(got$warnings, "already contains")
  expect_false(got$started)
  expect_match(got$notice, "Choose which copy to use", fixed = TRUE)
  expect_null(got$verdicts)
})

# A sheet with no cells at all is left out when the panel reads the file.
# Otherwise, a timeseries .xlsx with Excel's empty Sheet2 would be read as a
# second "Metadata file (all sheets)", and the split would be refused before the
# check. A sheet with content is not guessed at: the split is still refused, and
# the refusal names the sheet.
test_that("an empty extra sheet is left out when the panel reads a timeseries workbook", {
  d <- withr::local_tempdir()
  p <- split_example(d, "xlsx", ts_empty = c("Sheet2", "Sheet3"))
  pk <- .app_peek_file(basename(p[["ts"]]), p[["ts"]])
  expect_false(pk$multi)
  expect_identical(pk$sheets, "Logger readings")
  expect_identical(.app_detect_role(pk), "timeseries")
  # The loader drops the empty sheets too, so the split is one dataset.
  norm <- load_norm(unname(p))
  expect_identical(names(norm$data), "Demo")
  expect_true("TIMESERIES" %in% names(norm$data$Demo))
  expect_length(norm$collisions, 0L)
})

test_that("an extra sheet with content is not guessed at: the split is refused, naming it", {
  d <- withr::local_tempdir()
  p <- split_example(d, "xlsx", ts_empty = "Sheet3", ts_notes = "Notes")
  pk <- .app_peek_file(basename(p[["ts"]]), p[["ts"]])
  expect_true(pk$multi)
  expect_identical(pk$sheets, c("Logger readings", "Notes"))
  expect_identical(pk$besides_ts, "Notes")
  # The metadata workbook has sheets named for roles, so nothing is "besides".
  meta <- .app_peek_file(basename(p[["meta"]]), p[["meta"]])
  expect_true(meta$multi)
  expect_length(meta$besides_ts, 0L)
  info <- list(list(name = "SamplePersonH.xlsx", multi = TRUE, besides_ts = meta$besides_ts),
               list(name = "TIMESERIES_SamplePersonH.xlsx", multi = TRUE,
                    besides_ts = pk$besides_ts))
  expect_identical(.app_split_sheets_problem(info), paste(
    "TIMESERIES_SamplePersonH.xlsx has another sheet besides your timeseries: 'Notes'.",
    "Remove that sheet from the file, or upload your timeseries as a file on its own."))
  info[[2]]$besides_ts <- c("Notes", "Plot map", "Read me")
  expect_match(.app_split_sheets_problem(info), paste(
    "has other sheets besides your timeseries: 'Notes', 'Plot map' and 'Read me'.",
    "Remove those sheets from the file"), fixed = TRUE)
  # One multi-sheet file is the workbook, not a problem; two plain workbooks
  # are left to the role check, as before.
  expect_null(.app_split_sheets_problem(info[2]))
  expect_null(.app_split_sheets_problem(list(info[[1]], info[[1]])))
  expect_match(.app_roles_problem(c("workbook", "workbook")), "single file")
  expect_false(any(grepl("—", .app_split_sheets_problem(info))))

  # A cell anywhere is content, not only in the first row.
  w <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(w, "Logger readings")
  openxlsx::writeData(w, "Logger readings",
                      as.data.frame(readxl::read_excel(p[["ts"]], sheet = "Logger readings")))
  openxlsx::addWorksheet(w, "Sheet2")
  openxlsx::writeData(w, "Sheet2", "x", startCol = 3, startRow = 5)
  far <- file.path(d, "far.xlsx")
  openxlsx::saveWorkbook(w, far, overwrite = TRUE)
  expect_identical(.app_peek_file("far.xlsx", far)$besides_ts, "Sheet2")
})

test_that("the app checks a split whose timeseries has an empty Sheet2, and names a notes sheet", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr")) skip_if_not_installed(p)
  local_app_worker()
  d <- withr::local_tempdir()
  p <- split_example(d, "xlsx", meta_name = "SamplePersonH.xlsx",
                     ts_name = "TIMESERIES_SamplePersonH.xlsx",
                     ts_empty = c("Sheet2", "Sheet3"))
  got <- split_check_in_app(p, basename(p))
  expect_identical(got$roles, c("workbook", "timeseries"))
  expect_no_match(got$panel, "besides your timeseries")
  expect_identical(names(got$verdicts), "SamplePersonH")
  expect_identical(unname(got$verdicts), "PASS")

  d <- withr::local_tempdir()
  p <- split_example(d, "xlsx", meta_name = "SamplePersonH.xlsx",
                     ts_name = "TIMESERIES_SamplePersonH.xlsx", ts_notes = "Notes")
  got <- split_check_in_app(p, basename(p), expect_run = FALSE)
  said <- paste("TIMESERIES_SamplePersonH.xlsx has another sheet besides your timeseries:",
                "'Notes'. Remove that sheet from the file, or upload your timeseries as a",
                "file on its own.")
  expect_identical(got$roles, c("workbook", "workbook"))
  expect_match(got$panel, said, fixed = TRUE)
  expect_identical(got$notice, said)
  expect_false(got$started)
  expect_null(got$verdicts)
})
