# Text a submitter reads names the MDB, not "SoilTemp" (the project the
# collection grew out of). Code identifiers, file names and comments about
# where something came from keep the old name.

test_that("the cadence notes name the submission template", {
  rs <- data.table::data.table(rdi = "S1", n_rows = 96L, n_artifact_rows = 96L,
                               is_time_artifact = TRUE,
                               artifact_type = "A2_blank_time",
                               interval_too_long = TRUE,
                               median_gap_secs = 86400,
                               series_too_short = TRUE, series_days = 14)
  notes <- rbind(mebr:::.cad_flag_time_not_distinct(rs, NULL),
                 mebr:::.cad_flag_interval_too_long(rs),
                 mebr:::.cad_flag_series_too_short(rs))
  expect_identical(nrow(notes), 3L)
  expect_true(all(grepl("The submission template", notes$description, fixed = TRUE)))
  expect_false(any(grepl("SoilTemp", notes$description, fixed = TRUE)))
})

test_that("a missing Time column gives the glossary's advice", {
  ts <- data.frame(Raw_data_identifier = "R1", Year = 2020L,
                   Month = 1L, Day = 1:3, T1 = c(5, 6, 7),
                   stringsAsFactors = FALSE)
  res <- suppressMessages(mebr:::validate_timeseries(list(Data = ts), "D"))
  f <- res$flags[res$flags$flag == "TS_TIME_MISSING", , drop = FALSE]
  expect_identical(nrow(f), 1L)
  expect_identical(f$suggestion, mebr:::.FLAG_GLOSSARY$TS_TIME_MISSING$suggestion)
  # "no more than, ideally, 4 hours apart".
  expect_match(f$suggestion, paste("The submission template expects measurements no more than,",
                                   "ideally, 4 hours apart, so each record needs its own time of day."),
               fixed = TRUE)
})

test_that("the run info and the data README say what made them", {
  # Files that travel with the data name mebr and its version, never "the
  # pipeline".
  d <- tempfile("runinfo"); dir.create(d)
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  info <- function() readLines(file.path(d, "_RUN_INFO.txt"))
  mebr:::write_run_info_start(d, version = "test")
  expect_identical(info()[1], "MDB run info")
  expect_true("mebr version      : test" %in% info())
  # A check alone (no export) packaged nothing.
  suppressMessages(mebr:::write_run_info(d, ids = "D",
                                         verdicts = list(D = "PASS"),
                                         version = "test"))
  expect_identical(info()[1], "MDB run info")
  expect_true("Checked with mebr test" %in% info())
  # Nor did a build whose archive was skipped: the report and workbook only, or
  # a dataset that did not pass.
  for (why in c("Skipped: review-only run (report + workbook, no submittable archive)",
                "Skipped: FAIL (no submittable archive is built for a non-PASS)")) {
    suppressMessages(mebr:::write_run_info(d, ids = "D",
      verdicts = list(D = "PASS"),
      exports = list(D = list(success = FALSE, skipped = TRUE, error = why)),
      version = "test"))
    expect_true("Checked with mebr test" %in% info(), info = why)
    expect_false(any(grepl("packaged", info(), fixed = TRUE)), info = why)
  }
  suppressMessages(mebr:::write_run_info(d, ids = "D",
                                         verdicts = list(D = "PASS"),
                                         exports = list(D = list(success = TRUE)),
                                         version = "test"))
  expect_true("Checked and packaged with mebr test" %in% info())
  expect_false(any(grepl("pipeline", info(), ignore.case = TRUE)))
  # The batch summary still reads the version off the stamp.
  expect_identical(mebr:::.read_run_info_field(d, "mebr version"), "test")

  out <- file.path(d, "data")
  suppressMessages(mebr:::export_canonical_data_one(
    list(METADATA = data.frame(META_ID = 1L, Raw_data_identifier = "R1")),
    "D", out, version = "test"))
  readme <- readLines(file.path(out, "_README.txt"))
  expect_true("Checked and packaged with mebr test" %in% readme)
  expect_false(any(grepl("pipeline", readme, ignore.case = TRUE)))
  expect_false(any(grepl("SoilTemp", readme, fixed = TRUE)))
})

test_that("the batch summary reads the version from old and new run stamps", {
  root <- withr::local_tempdir()
  new_run <- file.path(root, "batchA", "2026-10-08")
  old_run <- file.path(root, "batchB", "2026-09-01")
  dir.create(new_run, recursive = TRUE); dir.create(old_run, recursive = TRUE)
  suppressMessages(mebr:::write_run_info(new_run, ids = "D",
                                         verdicts = list(D = "PASS"),
                                         version = "new"))
  writeLines(c("MDB pipeline - run info", "STATUS            : COMPLETE",
               "Pipeline version  : old"), file.path(old_run, "_RUN_INFO.txt"))
  for (rd in c(new_run, old_run))
    utils::write.csv(data.frame(identifier = "D", sheet = "METADATA",
                                severity = "Critical", kind = "issue",
                                flag_code = "CROSSREF_MISSING_SHEET", column = "",
                                detail = "x"),
                     file.path(rd, "_FLAGS.csv"), row.names = FALSE)
  res <- suppressMessages(suppressWarnings(
    mebr:::summarise_batches(c(new_run, old_run), out_dir = root)))
  expect_identical(res$run_info$version, c("new", "old"))
})

test_that("the unusual-year note in the review workbook names the MDB", {
  txt <- mebr:::.DATE_ISSUE_FLAG_BOILERPLATE$TS_YEAR_UNUSUAL$expected
  expect_match(txt, "for MDB recordings", fixed = TRUE)
})

test_that("the note on an unlisted measurement speaks to the submitter", {
  # The review workbook that shows this note goes to the submitter, so the note
  # speaks to the submitter ("Contact the MDB team") and not to curators;
  # otherwise it would talk about "coercing the submitter".
  sr <- list(`D/Metadata` = list(
    flags = data.frame(flag = "schema_levels",
                       column = "MICROCLIMATE_MEASUREMENT",
                       severity = "CRITICAL", stringsAsFactors = FALSE),
    details = list(MICROCLIMATE_MEASUREMENT = data.frame(
      row = 1L, MICROCLIMATE_MEASUREMENT = "Light_intensity",
      error = "Values should be in the list", stringsAsFactors = FALSE))))
  schema <- list(rules = list(METADATA = list(MICROCLIMATE_MEASUREMENT = list(
    values = c("Temperature", "Soil_moisture")))))
  pr <- mebr:::.schema_to_per_row("D", sr, list(Metadata = data.frame()),
                                  schema = schema)
  expect_identical(nrow(pr), 1L)
  expect_match(pr$detail, "Contact the MDB team", fixed = TRUE)
  expect_false(grepl("SoilTemp|submitter|coercing", pr$detail))
})

test_that("no text in the package code says SoilTemp", {
  # Strings only: comments and code identifiers may keep the old name.
  r_dir <- testthat::test_path("..", "..", "R")
  skip_if(!dir.exists(r_dir), "package R/ sources not available")
  hits <- character(0)
  for (f in list.files(r_dir, pattern = "[.]R$", full.names = TRUE)) {
    # The submission template's own example rows, cell for cell, so they can be
    # matched exactly (v0.9.97). Its People columns include "SoilTemp_update":
    # reference data, never shown as text.
    if (basename(f) == "template_rows_data.R") next
    pd <- utils::getParseData(parse(f, keep.source = TRUE))
    s <- pd$text[pd$token == "STR_CONST"]
    bad <- s[grepl("SoilTemp", s, fixed = TRUE)]
    if (length(bad)) hits <- c(hits, paste(basename(f), bad))
  }
  expect_identical(hits, character(0))
})
