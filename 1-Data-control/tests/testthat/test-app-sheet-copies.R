# A sheet given twice: in the workbook and as a separate file, in two files, or
# as two timeseries sheets of one workbook. The submitter picks the copy on the
# upload panel before the check; the loader uses exactly that copy and records
# it; a batch run with no choice keeps the first copy and says so. A timeseries
# file of another logger is no copy and joins. This prevents the second copy
# from being set aside in silence (or, as a parquet, packaged twice), and a
# second logger from being set aside as a copy.

# ---- The upload panel -----------------------------------------------------------

.panel_info <- function(paths) {
  lapply(paths, function(p) {
    pk <- .app_peek_file(basename(p), p)
    list(name = basename(p), multi = pk$multi, role = .app_detect_role(pk),
         roles_inside = pk$roles_inside, sheets = pk$sheets, sheet_cols = pk$sheet_cols)
  })
}
.questions <- function(paths, roles = NULL) {
  info <- .panel_info(paths)
  roles <- roles %||% vapply(info, `[[`, character(1), "role")
  .app_copy_questions(.app_copy_members(info, paths, roles), .app_copy_evidence, gen = 3L)
}

test_that("the panel asks which copy to use, naming both with their rows", {
  d <- withr::local_tempdir()
  ppl <- rbind(.ex_sheet("People"), .people_bad())
  p <- c(.wb(d, id = "Alps"), .csv(d, "people.csv", ppl))
  qs <- .questions(p, c("workbook", "people"))
  expect_length(qs, 1L)
  q <- qs[[1]]
  expect_identical(q$text, paste("Your workbook Alps.xlsx has a People sheet (1 row), and",
                                 "you also uploaded people.csv (2 rows). Which should we use?"))
  expect_identical(vapply(q$options, `[[`, character(1), "label"),
                   c("The 'People' sheet in Alps.xlsx", "people.csv"))
  expect_false(any(grepl("—", q$text)))
  # No answer, no plan: Check waits.
  expect_null(.app_copy_plan(qs, list(), "Alps"))
  expect_null(.app_copy_plan(qs, stats::setNames(list("file:9"), q$key), "Alps"))
  # The workbook's copy: the file is not handed to the run.
  plan <- .app_copy_plan(qs, stats::setNames(list(q$options[[1]]$value), q$key), "Alps")
  expect_identical(plan$unstaged, 2L)
  e <- plan$entries[[1]]
  expect_identical(c(e$id, e$role, e$keep$kind, e$drop$kind), c("Alps", "PEOPLE", "sheet", "unstaged"))
  expect_identical(e$drop$rows, 2L)
  rec <- .app_copy_record_entries(plan$record)[[1]]
  expect_identical(rec$answer, "The 'People' sheet in Alps.xlsx")
  expect_identical(rec$asked, paste("Use the 'People' sheet in Alps.xlsx as your People sheet.",
                                    "people.csv is not used."))
  expect_identical(rec$stage, "choose_sheet_copy")
  # The file's copy: the workbook's sheet is left out by the loader.
  plan <- .app_copy_plan(qs, stats::setNames(list(q$options[[2]]$value), q$key), "Alps")
  expect_length(plan$unstaged, 0L)
  expect_identical(plan$entries[[1]]$drop[c("kind", "sheet")], list(kind = "sheet", sheet = "People"))
  # The same question whatever order the files were chosen in.
  expect_identical(.questions(rev(p), c("people", "workbook"))[[1]]$text, q$text)
})

test_that("a timeseries is asked about only when it shares an identifier", {
  d <- withr::local_tempdir()
  tl <- .two_loggers()
  p <- c(.wb(d, set = list(Metadata = tl$md)), .csv(d, "loggerB.csv", tl$ts2))
  expect_length(.questions(p, c("workbook", "timeseries")), 0L)       # a file of another logger: no question
  d <- withr::local_tempdir()
  both <- rbind(.ex_sheet("Raw time series data"), tl$ts2)
  p <- c(.wb(d, set = list(Metadata = tl$md)), .csv(d, "loggers.csv", both))
  q <- .questions(p, c("workbook", "timeseries"))
  expect_length(q, 1L)
  expect_identical(q[[1]]$text, paste(
    "Your workbook Demo.xlsx has a timeseries sheet, 'Raw time series data' (24 rows),",
    "and you also uploaded loggers.csv (48 rows), with measurements of the same sensors.",
    "loggers.csv also has measurements of 1 sensor that the 'Raw time series data' sheet",
    "in Demo.xlsx does not. Which should we use?"))
  # Two timeseries sheets of one workbook.
  ts <- .ex_sheet("Raw time series data")
  w <- .wb(withr::local_tempdir(), set = list("Raw time series data 2" = ts))
  q <- .questions(w)
  expect_length(q, 1L)
  expect_match(q[[1]]$text, "has two timeseries sheets, with measurements of the same sensors",
               fixed = TRUE)
})

test_that("an empty copy, or one holding only the instruction row, is not asked about", {
  d <- withr::local_tempdir()
  p <- c(.wb(d), .csv(d, "VEGETATION DATA_Demo.csv",
                      data.frame(Survey_id = "1", Site_id = "DemoPlot1",
                                 Species_name = "Poa annua", Presence = "YES")))
  # ExamplePass's Vegetation data sheet has a header and no rows.
  expect_length(.questions(p, c("workbook", "veg_data")), 0L)
})

test_that("an empty or template-only timeseries sheet is no copy of the logger file", {
  .ts_sheet_member <- function(p) Filter(function(x) identical(x$role, "TIMESERIES") &&
    x$kind == "sheet", .app_copy_members(.panel_info(p), p, c("workbook", "timeseries")))
  d <- withr::local_tempdir()
  ts <- .ex_sheet("Raw time series data")
  p <- c(.wb(d, set = list("Raw time series data" = ts[0, ])),
         .csv(d, "TIMESERIES_Demo.csv", ts))
  m <- .ts_sheet_member(p)
  expect_length(m, 1L)
  # readxl refuses a sheet with a header and no rows when columns are skipped,
  # so .app_copy_evidence() reads such a sheet as text instead. Otherwise, that
  # error would make the panel ask "which copy?" about the template's empty
  # timeseries sheet, with Check closed until answered.
  expect_identical(.app_copy_evidence(m[[1]]), list(rows = 0L, ids = character(0)))
  expect_length(.questions(p, c("workbook", "timeseries")), 0L)
  # The template's own example readings (Plot3_1, ...) are no data either, even
  # beside a logger file that took the template's identifier.
  d <- withr::local_tempdir()
  e <- intToUtf8(8230L)
  tpl <- data.frame(Raw_data_identifier = c("Plot3_1", "Plot3_1", e),
                    Year = c(2023, 2023, NA), Month = c(1, 1, NA), Day = c(1, 1, NA),
                    `Time (24h)` = c(0.5, 13 / 24, NA), Temperature = c(20, 20.1, NA),
                    check.names = FALSE)
  ts2 <- ts; ts2$Raw_data_identifier <- "Plot3_1"
  p <- c(.wb(d, set = list("Raw time series data" = tpl)), .csv(d, "TIMESERIES_Demo.csv", ts2))
  expect_identical(.app_copy_evidence(.ts_sheet_member(p)[[1]]), list(rows = 0L, ids = character(0)))
  expect_length(.questions(p, c("workbook", "timeseries")), 0L)
})

test_that("two separate files for one role are asked about, not refused", {
  d <- withr::local_tempdir()
  p <- c(.csv(d, "people_old.csv", .ex_sheet("People")),
         .csv(d, "people_new.csv", .people_bad()))
  q <- .questions(p, c("people", "people"))
  expect_identical(q[[1]]$text, paste("You uploaded two People files: people_old.csv (1 row)",
                                      "and people_new.csv (1 row). Which should we use?"))
  plan <- .app_copy_plan(q, stats::setNames(list("file:2"), q[[1]]$key), "Demo")
  expect_identical(plan$unstaged, 1L)
  expect_null(.app_roles_problem(c("people", "people")[-plan$unstaged]))
})

test_that("the yellow note is left for a sheet that only looks like the role", {
  d <- withr::local_tempdir()
  sh <- .ex_sheets()
  names(sh)[names(sh) == "People"] <- "Contacts"
  w <- .write_xlsx(file.path(d, "Demo.xlsx"), sh)
  p <- c(w, .csv(d, "people.csv", .ex_sheet("People")))
  info <- .panel_info(p)
  notes <- .app_container_overlap_notes(info, c("workbook", "people"))
  expect_identical(notes, paste("Demo.xlsx has a sheet that looks like a People sheet",
    "('Contacts'), and you also uploaded people.csv as People. We use people.csv as",
    "your People sheet."))
  # A sheet named for the role is the question's, never the note's: no "data data".
  p <- c(.wb(d, id = "Other"), .csv(d, "veg.csv", .ex_sheet("People")))
  expect_length(.app_container_overlap_notes(.panel_info(p), c("workbook", "people")), 0L)
  expect_length(.app_container_overlap_notes(.panel_info(p), c("workbook", "veg_data")), 0L)
})

# ---- The app, end to end ----------------------------------------------------------

test_that("with a People sheet in the workbook and a people.csv, the app asks which copy to use before the check, refuses to check until then, and checks the copy picked", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr")) skip_if_not_installed(p)
  local_app_worker()
  d <- withr::local_tempdir()
  # The People file has no last name: a Critical when it is the copy checked,
  # nothing when it is the copy left out.
  p <- c(.wb(d, id = "Alps"), .csv(d, "people.csv", .people_bad()))
  got <- new.env()
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(name = basename(p), size = file.size(p), type = "",
                                        datapath = p, stringsAsFactors = FALSE))
    Sys.sleep(0.8); session$elapse(1000); session$flushReact()
    # Two names, so the submission is named by hand.
    session$setInputs(submission_id = "Alps")
    qs <- copy_questions()
    got$n_q <- length(qs)
    got$panel <- paste(unlist(output$copy_questions), collapse = " ")
    got$ready_before <- isTRUE(upload_ready())
    # A click that reaches Check anyway is refused, by name.
    session$setInputs(check = 1); session$flushReact()
    got$started_unanswered <- !is.null(rv$proc)
    got$notice <- rv$notice
    # The file's copy.
    do.call(session$setInputs, stats::setNames(list("file:2"), qs[[1]]$input_id))
    got$held <- rv$sheet_copies
    got$ready_after <- isTRUE(upload_ready())
    session$setInputs(check = 2)
    testthat::expect_true(pump_until(session, function() run_finished(rv)))
    got$file_verdict <- unname(rv$verdicts)
    got$file_sev <- rv$flags$severity
    got$file_staged <- list.files(file.path(rv$run_dir, "input"))
    got$file_record <- rv$confirmations
    # The workbook's copy, on the split's Re-check.
    do.call(session$setInputs, stats::setNames(list(qs[[1]]$options[[1]]$value), qs[[1]]$input_id))
    session$setInputs(recheck = 1)
    testthat::expect_true(pump_until(session, function() run_finished(rv)))
    got$wb_verdict <- unname(rv$verdicts)
    got$wb_sev <- rv$flags$severity
    got$wb_staged <- list.files(file.path(rv$run_dir, "input"))
    # The build: the package holds the copy used, and the record says so.
    session$setInputs(heights_unit = "cm")
    session$setInputs(major_choice = "as_is")   # ExamplePass's one Major finding
    session$setInputs(generate = 1)
    testthat::expect_true(pump_until(session, function()
      run_finished(rv) && !is.null(rv$dl_kind)))
    got$dl_kind <- rv$dl_kind
    got$dl_names <- rv$dl_names
    got$built_record <- rv$confirmations
    got$review <- paste(unlist(output$verify_checklist), collapse = " ")
    session$close()
  })
  expect_identical(got$n_q, 1L)
  expect_match(got$panel, paste("Your workbook Alps.xlsx has a People sheet (1 row), and",
                                "you also uploaded people.csv (1 row). Which should we use?"),
               fixed = TRUE)
  # Nothing picked for them, so Check waits.
  expect_false(grepl("checked", got$panel, fixed = TRUE))
  expect_false(got$ready_before)
  expect_false(got$started_unanswered)
  expect_match(got$notice, "Choose which copy to use", fixed = TRUE)
  expect_true(got$ready_after)
  expect_length(got$held, 1L)
  # The file's copy was checked: it has no last name.
  expect_identical(got$file_verdict, "FAIL")
  expect_true("Critical" %in% got$file_sev)
  expect_setequal(got$file_staged, c("Alps.xlsx", "PEOPLE_Alps.csv"))
  rec <- Filter(function(e) identical(e$stage, "choose_sheet_copy"), got$file_record)
  expect_length(rec, 1L)
  expect_identical(rec[[1]]$answer, "people.csv")
  expect_identical(rec[[1]]$asked, paste("Use people.csv as your People sheet. The 'People'",
                                         "sheet in Alps.xlsx is not used."))
  # The workbook's copy was checked, and no finding comes from the file left out.
  expect_identical(got$wb_verdict, "PASS")
  expect_false("Critical" %in% got$wb_sev)
  expect_identical(got$wb_staged, "Alps.xlsx")
  # The package: no source copy of the file not used, and the record keeps the choice.
  expect_identical(got$dl_kind, "package")
  expect_false(any(grepl("PEOPLE", got$dl_names)))
  expect_true("Alps-source.xlsx" %in% got$dl_names)
  rec <- Filter(function(e) identical(e$stage, "choose_sheet_copy"), got$built_record)
  expect_length(rec, 1L)
  expect_identical(rec[[1]]$answer, "The 'People' sheet in Alps.xlsx")
  expect_match(got$review, "Sheets given twice (People)", fixed = TRUE)
  expect_true("sheet_copies" %in% .APP_DECISION_FIELDS)
})
