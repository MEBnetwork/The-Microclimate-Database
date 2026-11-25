# A sheet given twice: in the workbook and as a separate file, in two files, or
# as two timeseries sheets of one workbook. The submitter picks the copy on the
# upload panel before the check; the loader uses that copy and records it; a
# batch run with no choice keeps the first copy and says so. A timeseries file
# of another logger is not a copy and joins the dataset. This prevents the
# second copy from being set aside in silence (or, as a parquet, packaged
# twice), and a second logger from being set aside as a copy. The codes in
# brackets in some test names and comments (e.g., A03, A12p, A20) are case
# numbers from a table of test cases that is not part of the package.

# ---- The loader ----------------------------------------------------------------

test_that("a timeseries file of another logger joins the dataset (A03)", {
  d <- withr::local_tempdir()
  tl <- .two_loggers()
  p <- c(.wb(d, set = list(Metadata = tl$md)), .csv(d, "TIMESERIES_Demo.csv", tl$ts2))
  n <- .norm(p)
  expect_length(n$collisions, 0L)
  expect_length(n$copies, 0L)
  expect_setequal(.ts_names(n$data$Demo), c("Raw time series data", "TIMESERIES"))
  expect_identical(nrow(n$data$Demo$TIMESERIES), 24L)
})

test_that("a sheet given twice with no choice keeps the first copy, and says so", {
  d <- withr::local_tempdir()
  p <- c(.wb(d), .csv(d, "PEOPLE_Demo.csv", .people_bad()))
  n <- .norm(p)
  expect_length(n$collisions, 0L)
  expect_identical(classify_sheets(n$data$Demo)$people, "People")
  expect_identical(as.character(n$data$Demo$People$meta_id), as.character(.ex_sheet("People")$meta_id))
  expect_length(n$copies, 1L)
  u <- n$copies[[1]]
  expect_identical(u$role, "PEOPLE")
  expect_identical(u$by, "default")
  expect_identical(u$kept, "the 'People' sheet in Demo.xlsx")
  expect_identical(u$dropped, "PEOPLE_Demo.csv")
  expect_identical(n$unused_files, "PEOPLE_Demo.csv")
  # The same for a timeseries that shares its identifier.
  d <- withr::local_tempdir()
  ts <- .ex_sheet("Raw time series data"); ts$clim_ts_values <- ts$clim_ts_values + 1
  n <- .norm(c(.wb(d), .csv(d, "TIMESERIES_Demo.csv", ts)))
  expect_identical(.ts_names(n$data$Demo), "Raw time series data")
  expect_identical(n$copies[[1]]$role, "TIMESERIES")
  expect_identical(n$unused_files, "TIMESERIES_Demo.csv")
})

test_that("a parquet of one table given twice is no longer added beside the copy (A12t, A12p)", {
  skip_if_not_installed("arrow")
  d <- withr::local_tempdir()
  ts <- .ex_sheet("Raw time series data"); ts$clim_ts_values <- ts$clim_ts_values + 1
  pq <- file.path(d, "TIMESERIES_Demo.parquet"); arrow::write_parquet(ts, pq)
  n <- .norm(c(.wb(d), pq))
  # Otherwise both timeseries would be kept: 48 readings, every timestamp twice.
  expect_identical(.ts_names(n$data$Demo), "Raw time series data")
  expect_identical(n$unused_files, "TIMESERIES_Demo.parquet")
  d <- withr::local_tempdir()
  pp <- file.path(d, "PEOPLE_Demo.parquet"); arrow::write_parquet(.people_bad(), pp)
  n <- .norm(c(.wb(d), pp))
  people <- names(n$data$Demo)[toupper(names(n$data$Demo)) == "PEOPLE"]
  expect_identical(people, "People")
  expect_identical(n$unused_files, "PEOPLE_Demo.parquet")
})

test_that("the copy the submitter picked is the one used", {
  d <- withr::local_tempdir()
  p <- c(.wb(d), .csv(d, "PEOPLE_Demo.csv", .people_bad()))
  # The file: the workbook's sheet is left out when the workbook is read.
  n <- .norm(p, list(list(id = "Demo", role = "PEOPLE",
    keep = list(kind = "file", label = "people.csv", rows = 1),
    drop = list(kind = "sheet", sheet = "People", label = "the 'People' sheet in Demo.xlsx",
                rows = 1))))
  expect_identical(classify_sheets(n$data$Demo)$people, "PEOPLE")
  expect_identical(as.character(n$data$Demo$PEOPLE$meta_id), "99")
  expect_false("People" %in% names(n$data$Demo))
  expect_length(n$copies, 1L)
  expect_identical(n$copies[[1]]$by, "submitter")
  expect_identical(n$copies[[1]]$kept, "people.csv")
  expect_length(n$unused_files, 0L)
  # The workbook, with the file present (a batch hook): the file is left out.
  n <- .norm(p, list(list(role = "PEOPLE", keep = list(kind = "sheet", sheet = "People"),
                          drop = list(kind = "file"))))
  expect_identical(as.character(n$data$Demo$People$meta_id), as.character(.ex_sheet("People")$meta_id))
  expect_identical(n$unused_files, "PEOPLE_Demo.csv")
  expect_identical(n$copies[[1]]$kept, "the 'People' sheet in Demo.xlsx")
  expect_identical(n$copies[[1]]$dropped, "PEOPLE_Demo.csv")
  # The workbook, the file never handed to the run (the app): recorded only.
  n <- .norm(.wb(withr::local_tempdir()), list(list(id = "Demo", role = "PEOPLE",
    keep = list(kind = "sheet", sheet = "People", label = "the 'People' sheet in Demo.xlsx"),
    drop = list(kind = "unstaged", label = "people.csv", rows = 1))))
  expect_identical(n$copies[[1]]$dropped, "people.csv")
  expect_identical(n$copies[[1]]$by, "submitter")
  # Two timeseries sheets of one workbook (A20): the one not picked is left out.
  ts <- .ex_sheet("Raw time series data"); ts$clim_ts_values <- ts$clim_ts_values + 1
  w <- .wb(withr::local_tempdir(), set = list("Raw time series data 2" = ts))
  n <- .norm(w, list(list(id = "Demo", role = "TIMESERIES",
    keep = list(kind = "sheet", sheet = "Raw time series data 2"),
    drop = list(kind = "sheet", sheet = "Raw time series data"))))
  expect_identical(.ts_names(n$data$Demo), "Raw time series data 2")
  # A choice that is not one is refused before anything is read.
  expect_error(.mdb_check_sheet_copies(list(list(role = "LOGGERS",
    keep = list(kind = "file"), drop = list(kind = "sheet", sheet = "x")))), "LOGGERS")
  expect_error(mdb_config(withr::local_tempdir(), withr::local_tempdir(),
    sheet_copies = list(list(role = "PEOPLE", keep = list(kind = "file"),
                             drop = list(kind = "sheet")))), "sheet")
})

test_that("a sheet holding only the template's instruction row is no copy", {
  d <- withr::local_tempdir()
  ins <- .ex_sheet("People")[0, ]
  ins[1, ] <- NA
  ins$Firstname <- "Initials (or middlename)"
  ins$Email <- "Stable email address"
  ins$Second_email <- "Recovery email address"
  ins$Coauthor_name <- "Only to fill out if your 'authorship name' is different from what is provided in the previous three columns"
  expect_identical(.sheet_data_rows(ins), 0L)
  n <- .norm(c(.wb(d, set = list(People = ins)), .csv(d, "PEOPLE_Demo.csv", .ex_sheet("People"))))
  expect_length(n$copies, 0L)
  expect_identical(classify_sheets(n$data$Demo)$people, "PEOPLE")
  expect_false("People" %in% names(n$data$Demo))
})

test_that("the run records which copy was used, and leaves the unused file out", {
  d <- withr::local_tempdir()
  .wb(d); .csv(d, "PEOPLE_Demo.csv", .people_bad())
  st <- suppressMessages(phase_load(d))
  expect_identical(basename(st$unused_paths), "PEOPLE_Demo.csv")
  expect_identical(basename(.mdb_used_paths(st)), "Demo.xlsx")
  st <- suppressMessages(phase_clean(st, .mebr_asset("extdata/columns_v3.xlsx")))
  tx <- get_transformations("Demo")
  tx <- tx[tx$stage == "choose_sheet_copy", ]
  expect_identical(nrow(tx), 1L)
  expect_identical(tx$sheet, "People")
  expect_identical(tx$note, paste(
    "The People sheet was given twice: the 'People' sheet in Demo.xlsx (1 row) and",
    "PEOPLE_Demo.csv (1 row). With no choice made, we used the copy read first, the",
    "'People' sheet in Demo.xlsx. PEOPLE_Demo.csv was not used."))
  expect_identical(c(tx$original, tx$canonical),
                   c("PEOPLE_Demo.csv", "the 'People' sheet in Demo.xlsx"))
  expect_true("choose_sheet_copy" %in% .STAGE_VOCABULARY)
  expect_identical(plain_stage_label("choose_sheet_copy"), "Used one copy of a sheet given twice")
  # Submitter's choice wording.
  .transform_env$records <- list()
  .record_sheet_copies(list(.copy_used_entry("Demo", "TIMESERIES", "data.csv", 48L,
    "the 'Raw time series data' sheet in Demo.xlsx", 24L, by = "submitter")))
  expect_identical(get_transformations("Demo")$note, paste(
    "Used data.csv (48 rows) as the timeseries, as the submitter chose in the app.",
    "The 'Raw time series data' sheet in Demo.xlsx (24 rows) gives the same sheet and",
    "was not used."))
  .transform_env$records <- list()
})


test_that("the report says which copy was used and names only the files used as raw data", {
  skip_on_cran()
  skip_if_not(isTRUE(rmarkdown::pandoc_available()), "pandoc unavailable")
  skip_if(!nzchar(Sys.which("xelatex")) && !nzchar(Sys.which("tectonic")),
          "no LaTeX engine available")
  .tex_of <- function(dir, out, ...) {
    pdf_doc <- rmarkdown::pdf_document
    testthat::local_mocked_bindings(
      pdf_document = function(...) { a <- list(...); a$keep_tex <- TRUE; do.call(pdf_doc, a) },
      .package = "rmarkdown")
    st <- suppressWarnings(suppressMessages(
      run_pipeline(mdb_config(dir, out, reference_year = 2026L, ...))))
    tex <- list.files(out, "-report[.]tex$", recursive = TRUE, full.names = TRUE)
    list(st = st, tex = paste(readLines(tex[[1]], warn = FALSE), collapse = " "),
         sub = list.files(file.path(out), recursive = TRUE))
  }
  # A batch run, no choice: the workbook's People is used, recorded in section
  # 5, and the abstract names the workbook alone as the raw data, not
  # "...-source-PEOPLE.csv and ...-source.xlsx".
  d <- withr::local_tempdir()
  .wb(d); .csv(d, "PEOPLE_Demo.csv", .people_bad())
  r <- .tex_of(d, withr::local_tempdir())
  expect_identical(unname(r$st$verdicts), "PASS")
  expect_match(r$tex, "the raw data can be found in Demo-source.xlsx", fixed = TRUE)
  expect_false(grepl("source-PEOPLE", r$tex, fixed = TRUE))
  expect_false(any(grepl("source-PEOPLE", r$sub, fixed = TRUE)))
  expect_match(r$tex, "Used one copy of a sheet given twice", fixed = TRUE)
  # The submitter's choice of the file: section 6 says it, and that it was applied.
  d <- withr::local_tempdir()
  .wb(d); .csv(d, "PEOPLE_Demo.csv", .ex_sheet("People"))
  # The record entry as the app writes it (.app_copy_record_entries).
  rec <- list(class = "changed_on_request", topic = "Sheets given twice", subject = "People",
              question = paste("Your workbook Demo.xlsx has a People sheet (1 row), and you",
                               "also uploaded people.csv (1 row). Which should we use?"),
              answer = "people.csv",
              asked = paste("Use people.csv as your People sheet. The 'People' sheet in",
                            "Demo.xlsx is not used."),
              stage = "choose_sheet_copy")
  r <- .tex_of(d, withr::local_tempdir(),
    sheet_copies = list(list(id = "Demo", role = "PEOPLE",
      keep = list(kind = "file", label = "people.csv", rows = 1),
      drop = list(kind = "sheet", sheet = "People", label = "the 'People' sheet in Demo.xlsx",
                  rows = 1))),
    submitter_confirmations = list(rec))
  expect_identical(unname(r$st$verdicts), "PASS")
  expect_match(r$tex, "Sheets given twice (People)", fixed = TRUE)
  expect_match(r$tex, "Use people.csv as your People sheet.", fixed = TRUE)
  expect_match(r$tex, "[Applied]", fixed = TRUE)
  expect_match(r$tex, "Demo-source-PEOPLE.csv", fixed = TRUE)
})
