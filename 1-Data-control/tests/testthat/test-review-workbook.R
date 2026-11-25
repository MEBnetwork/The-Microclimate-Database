# The review workbook's Summary table is built from per-row records, while the
# PDF and _FLAGS.csv are built from the flags. These tests make sure that two
# kinds of finding the PDF lists also get a row of the Summary table.

.per_row_for <- function(st, id) {
  mebr:::gather_per_row_issues(
    id, mc_results = st$mc_results, sl_results = st$sl_results,
    hb_results = st$hb_results, schema_results = st$schema_results,
    crossref_results = st$crossref_results, ts_results = st$ts_validate_results,
    geo_results = st$geo_results, report = st$batch_tr$report,
    norm_orig = st$norm_orig, schema = st$schema)
}

test_that("a metadata date the logger's data does not reach is in the Summary", {
  # validate_metadata_date_span gives one record per Metadata row but none for
  # the finding itself. Without the record that .sl_bridge_unrecorded_flags
  # adds, the finding would be in the PDF and on the app's chips but have no row
  # of its own in the Summary.
  skip_on_cran()
  skip_if_not_installed("openxlsx")
  fx <- test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  dir <- withr::local_tempdir()
  out <- withr::local_tempdir()
  wb <- openxlsx::loadWorkbook(fx)
  md <- openxlsx::read.xlsx(wb, "Metadata")
  # Two years before the first reading.
  openxlsx::writeData(wb, "Metadata", as.numeric(md$Start_date_year) - 2,
                      startCol = which(names(md) == "Start_date_year"),
                      startRow = 2L, colNames = FALSE)
  openxlsx::saveWorkbook(wb, file.path(dir, "ExamplePass.xlsx"))
  utils::capture.output(st <- suppressWarnings(suppressMessages(
    run_pipeline(mdb_config(dir, out, validate_only = TRUE)))))
  id <- names(st$verdicts)[1]
  expect_true("METADATA_DATE_TS_MISMATCH" %in%
                build_error_table(st$batch_tr$report[[id]])$Flag)   # the PDF's
  sdf <- mebr:::.build_summary_df(.per_row_for(st, id))
  row <- sdf[sdf[["Flag code"]] == "METADATA_DATE_TS_MISMATCH", , drop = FALSE]
  expect_identical(nrow(row), 1L)
  expect_identical(row$Severity, "MAJOR")
  expect_identical(row$Sheet, "METADATA")
  expect_match(row$Description, "outside the logger's recorded timeseries span",
               fixed = TRUE)
  # The owner-link correction in the same channel is an automatic correction: where it
  # has rows it is a row of the Summary of the kind "advisory", which the overview line
  # counts apart.
  pl <- sdf[sdf[["Flag code"]] == "PEOPLE_LINKAGE_RECOVERED", , drop = FALSE]
  expect_true(all(pl$Kind == "advisory"))
  expect_true(all(pl$Severity == "ADJUSTED"))
  # The metadata date's own row has its record of the finding, its rows' column and count.
  expect_match(row[["Rows affected"]], "^[0-9]+$")
  expect_match(row$Column, "Start_date_year", ignore.case = TRUE)
})

test_that("the bridge adds a record only for a finding that has none", {
  sl <- list(DS = list(
    flags = rbind(
      mebr:::make_flag("MAJOR", "metadata_date_ts_mismatch", "START_DATE / END_DATE",
                       "1 Metadata row(s) ...", "Check."),
      mebr:::make_flag("ADJUSTED", "ts_duplicate_row_collapsed", NA_character_,
                       "2 rows removed.", "Check."),
      mebr:::make_flag("MAJOR", "SOIL_MOISTURE_UNIT_SUSPICIOUS", "UNIT",
                       "1 sensor.", "Check.")),
    per_row = data.frame(sheet = "Metadata", row = 3L, column = "UNIT",
                         flag_code = "SOIL_MOISTURE_UNIT_SUSPICIOUS",
                         severity = "MAJOR", detail = "row 3", rdi = "R1",
                         stringsAsFactors = FALSE)))
  pr <- mebr:::.sl_bridge_unrecorded_flags(sl)$DS$per_row
  expect_identical(sort(pr$flag_code),
                   c("METADATA_DATE_TS_MISMATCH", "SOIL_MOISTURE_UNIT_SUSPICIOUS"))
  expect_true(is.na(pr$row[pr$flag_code == "METADATA_DATE_TS_MISMATCH"]))
  expect_identical(names(pr), names(sl$DS$per_row))
  # Run twice, nothing doubles.
  again <- mebr:::.sl_bridge_unrecorded_flags(mebr:::.sl_bridge_unrecorded_flags(sl))
  expect_identical(nrow(again$DS$per_row), 2L)
})

test_that("sensors that share a value column keep a Summary row each", {
  # A long-format file has one value column for every sensor, so a timeseries
  # finding on two sensors is two records with the same flag, sheet and column.
  # Grouped on those three alone, they would make one row that showed only the
  # first sensor's finding, while the PDF lists both.
  pr <- data.frame(
    identifier = "DS", sheet = "TIMESERIES", row = NA_integer_,
    column = "clim_ts_values", flag_code = "TS_REGIME_CHANGE_AMPLITUDE",
    severity = "MINOR",
    detail = c("S1 / clim_ts_values shows 1 sustained amplitude regime shift",
               "S2 / clim_ts_values shows 1 sustained amplitude regime shift"),
    stringsAsFactors = FALSE)
  sdf <- mebr:::.build_summary_df(pr)
  expect_identical(nrow(sdf), 2L)
  expect_setequal(sdf$Description, pr$detail)
  # The same finding recorded twice is still one row ...
  expect_identical(nrow(mebr:::.build_summary_df(pr[c(1, 1), ])), 1L)
  # ... and findings with a row index still roll up per column.
  rows <- data.frame(
    identifier = "DS", sheet = "Metadata", row = c(2L, 5L), column = "LICENCE",
    flag_code = "SCHEMA_LEVELS_VIOLATION", severity = "CRITICAL",
    detail = c("Values should be in the list: 'CC0'",
               "Values should be in the list: 'CC-BY 4'"),
    stringsAsFactors = FALSE)
  one <- mebr:::.build_summary_df(rows)
  expect_identical(nrow(one), 1L)
  expect_identical(one[["Rows affected"]], "2")
})

test_that("a finding on more sensors than the PDF lists one by one is one Summary row", {
  # The PDF folds a per-sensor finding on more than eight sensors of a sheet
  # into one row (.PER_SENSOR_COLLAPSE_THRESHOLD), and the app's chips count
  # that row. The Summary table folds it the same way; otherwise its count would
  # match neither.
  shifts <- function(n, column = "clim_ts_values") data.frame(
    identifier = "DS", sheet = "TIMESERIES", row = NA_integer_,
    column = column, flag_code = "TS_REGIME_CHANGE_AMPLITUDE", severity = "MINOR",
    detail = sprintf("S%d / clim_ts_values shows 1 sustained amplitude regime shift",
                     seq_len(n)),
    stringsAsFactors = FALSE)
  pdf_rows <- function(pr) nrow(mebr:::.collapse_per_sensor_flag_rows(data.frame(
    Sheet = pr$sheet, Severity = pr$severity, Kind = "issue", Flag = pr$flag_code,
    Column = pr$column, Issue = pr$detail, stringsAsFactors = FALSE)))
  ten <- shifts(10)
  sdf <- mebr:::.build_summary_df(ten)
  expect_identical(nrow(sdf), pdf_rows(ten))
  expect_identical(nrow(sdf), 1L)
  expect_match(sdf$Description, "10 sensors", fixed = TRUE)
  expect_match(sdf$Description, "'Temperature findings' tab", fixed = TRUE)
  expect_identical(sdf$Column, "clim_ts_values")
  expect_identical(sdf[["Example value"]], "")
  expect_identical(mebr:::.review_overview_line(sdf),
                   "1 finding across 1 sheet: 1 Minor")
  # Eight are still listed one by one, in both.
  eight <- shifts(8)
  expect_identical(nrow(mebr:::.build_summary_df(eight)), pdf_rows(eight))
  expect_identical(nrow(mebr:::.build_summary_df(eight)), 8L)
  # A wide-format file, one column per sensor, folds the same way, as the PDF does.
  wide <- shifts(10, column = sprintf("T%d", 1:10))
  wsdf <- mebr:::.build_summary_df(wide)
  expect_identical(nrow(wsdf), pdf_rows(wide))
  expect_identical(wsdf$Column, "")
  # Other findings on the sheet keep their rows.
  other <- data.frame(
    identifier = "DS", sheet = "TIMESERIES", row = NA_integer_, column = NA_character_,
    flag_code = "TS_SERIES_TOO_SHORT", severity = "MINOR", detail = "short",
    stringsAsFactors = FALSE)
  expect_identical(nrow(mebr:::.build_summary_df(rbind(ten, other))), 2L)
})

test_that("an apostrophe in a description is not read as a quoted value", {
  # A bridged finding's detail is the flag's own sentence. This keeps its
  # apostrophes ("logger's", "doesn't") from being taken for quotes, which would
  # put the middle of the sentence in the Example value cell.
  d <- paste("1 Metadata row(s) have a START_DATE or END_DATE outside the logger's",
             "recorded timeseries span: X: START 2021-06-01 vs data",
             "2023-06-01..2023-06-01 (730d off). The date is a valid number but",
             "doesn't match the data.")
  expect_identical(mebr:::.extract_example_value(d), "")
  pr <- data.frame(identifier = "DS", sheet = "METADATA", row = NA_integer_,
                   column = "START_DATE / END_DATE",
                   flag_code = "METADATA_DATE_TS_MISMATCH", severity = "MAJOR",
                   detail = d, stringsAsFactors = FALSE)
  expect_identical(mebr:::.build_summary_df(pr)[["Example value"]], "")
  # A quoted value is still found, an apostrophe inside the sentence or not.
  expect_identical(mebr:::.extract_example_value(
    "Values should be in the list: 'CC0'. Allowed: 'CC-BY', 'CC-Zero'"), "CC0")
  expect_identical(mebr:::.extract_example_value(
    "TIMEZONE 'GMT (UTC-5)': the zone's offset is unclear"), "GMT (UTC-5)")
  expect_identical(mebr:::.extract_example_value(
    "The sensor's unit 'mm' is unusual"), "mm")
  expect_identical(mebr:::.extract_example_value(c("Value: 'a'", "Value: 'b'")),
                   "a, b")
})

# The "About this file" note says where the record of repairs is, never a
# literal "<id>-transformations.csv". In the app's download, which holds no
# transformations CSV, the note names Section 5 of the PDF only; in a batch run
# it also names the dataset's own CSV, in data/ next to it.
test_that("the About note says where the repair log is, never a placeholder", {
  skip_if_not_installed("openxlsx")
  sdf <- data.frame(
    `Flag code` = "SCHEMA_RANGE_VIOLATION", Severity = "MAJOR", Kind = "issue",
    Source = "", Description = "", Sheet = "METADATA", Column = "ELEVATION",
    `Example value` = "", `Rows affected` = "1", `Sample rows` = "1",
    `Suggested action` = "", check.names = FALSE, stringsAsFactors = FALSE)
  about <- function(in_app) {
    withr::local_options(mebr.submitter_app = in_app)
    path <- file.path(withr::local_tempdir(), "SamplePersonI_for_review.xlsx")
    mebr:::.write_for_review_xlsx_styled(path, sdf, augmented_sheets = list(),
                                         verdict = "FAIL")
    cells <- unlist(openxlsx::read.xlsx(path, "Summary", colNames = FALSE,
                                        skipEmptyRows = FALSE))
    grep("About this file", cells, fixed = TRUE, value = TRUE)
  }
  app <- about(TRUE)
  expect_length(app, 1L)
  expect_match(app, "(Section 5: Transformations applied). Use it", fixed = TRUE)
  expect_false(grepl("transformations.csv", app, fixed = TRUE))
  expect_false(grepl("<id>", app, fixed = TRUE))
  batch <- about(FALSE)
  expect_match(batch, "and in data/SamplePersonI-transformations.csv. Use it", fixed = TRUE)
  expect_false(grepl("<id>", batch, fixed = TRUE))
})

# The "About this file" note on the review workbook's Summary sheet tells the
# submitter what to do with the workbook. For a passing file, it asks them to
# check whether any of the findings are of concern. For FAIL, REJECTED or
# UNKNOWN, it keeps the instruction to correct the file and upload it again.
# This prevents a passing file's workbook from telling the submitter to "correct
# your file and upload it again" when nothing has to be corrected.
test_that("the About note says to correct the file only when it did not pass", {
  skip_if_not_installed("openxlsx")
  sdf <- data.frame(
    `Flag code` = "SCHEMA_RANGE_VIOLATION", Severity = "MINOR", Kind = "issue",
    Source = "", Description = "", Sheet = "METADATA", Column = "ELEVATION",
    `Example value` = "", `Rows affected` = "1", `Sample rows` = "1",
    `Suggested action` = "", check.names = FALSE, stringsAsFactors = FALSE)
  about <- function(verdict) {
    withr::local_options(mebr.submitter_app = TRUE)
    path <- file.path(withr::local_tempdir(), "SamplePersonC_for_review.xlsx")
    mebr:::.write_for_review_xlsx_styled(path, sdf, augmented_sheets = list(),
                                         verdict = verdict)
    cells <- unlist(openxlsx::read.xlsx(path, "Summary", colNames = FALSE,
                                        skipEmptyRows = FALSE))
    grep("About this file", cells, fixed = TRUE, value = TRUE)
  }
  pass <- about("PASS")
  expect_match(pass, paste0("Use it to see where each finding is, and check whether ",
                            "any of them are of concern.$"))
  expect_false(grepl("correct your file", pass, fixed = TRUE))
  for (v in c("FAIL", "REJECTED", "UNKNOWN"))
    expect_match(about(v), paste0("Use it to see where each finding is, then correct ",
                                  "your file and upload it again.$"), info = v)
})

# When the meta_ids on a Metadata sheet repeat (e.g., 1 to 10, then 1 to 16),
# the cleaning step (CLEAN) renumbers them 1 to N in row order. The schema check
# runs on the cleaned sheet, so it names a bad row by the new meta_id, but the
# review workbook shows the sheet as submitted. After a renumbering, the new
# meta_id is the row's position on the sheet, and the workbook reads it that way
# (.meta_id_renumbered in validate_schema.R).
#
# Otherwise, the new meta_id would be looked up among the submitted ones. A row
# whose new meta_id is higher than any submitted one would lose its mark, and
# other marks would land on the wrong row. E.g., a Critical in rows 18 and 26
# would not be marked at all.
.mid_schema <- function() mebr:::.apply_schema_overrides(mebr:::parse_schema(
  system.file("extdata", "columns_v3.xlsx", package = "mebr")))
.mid_meta <- function(sch) {
  ok <- sch$rules$METADATA$MICROCLIMATE_MEASUREMENT$values[1]
  data.frame(META_ID = c("1", "2", "1", "2", "3", "4"),
             RAW_DATA_IDENTIFIER = paste0("R", 1:6),
             MICROCLIMATE_MEASUREMENT = c(ok, ok, "Not_listed_a", ok, ok, "Not_listed_b"),
             stringsAsFactors = FALSE)
}
# The per-row records of the measurement column, through the real clean and
# schema steps, with and without the sheets as validated.
.mid_records <- function(sheets, sch) {
  res <- suppressMessages(mebr:::canonicalise_meta_id(sheets))
  sr <- list(`DS/Metadata` = mebr:::validate_schema(res$sheets$Metadata, "Metadata", sch))
  get <- function(cleaned) {
    pr <- mebr:::gather_per_row_issues("DS", schema_results = sr,
                                       norm_orig = list(DS = sheets), schema = sch,
                                       cleaned_data = cleaned)
    pr[pr$column == "MICROCLIMATE_MEASUREMENT", , drop = FALSE]
  }
  list(status = res$status, with = get(list(DS = res$sheets)), without = get(NULL))
}

test_that("a renumbered meta_id puts the schema finding on its own row, none dropped", {
  sch <- .mid_schema()
  sheets <- list(Metadata = .mid_meta(sch))
  r <- .mid_records(sheets, sch)
  expect_match(r$status, "^renumbered_")
  # Rows 3 and 6 break the vocabulary; their new ids are 3 and 6. Matched
  # against the submitted ids, 3 landed on row 5 and 6 matched nothing.
  expect_identical(r$with$row, c(3L, 6L))
  expect_identical(unique(r$with$flag_code), "SCHEMA_LEVELS_VIOLATION")
  expect_identical(unique(r$with$severity), "CRITICAL")
  # Each mark quotes the value in the cell of its row.
  cells <- sheets$Metadata$MICROCLIMATE_MEASUREMENT[r$with$row]
  for (i in seq_along(cells))
    expect_match(r$with$detail[i], sprintf("'%s'", cells[i]), fixed = TRUE)
  expect_identical(r$without$row, 5L)   # what a run without the clean sheets gives
  sdf <- mebr:::.build_summary_df(r$with)
  expect_identical(sdf$Severity, "CRITICAL")
  expect_identical(sdf[["Rows affected"]], "2")
})

test_that("a renumber refused as unsafe keeps matching the submitted ids", {
  sch <- .mid_schema()
  # Two people, each tied to a meta_id that repeats: clean cannot tell whose row
  # is whose, so it leaves the ids alone and the duplicate finding fires.
  people <- data.frame(FIRSTNAME = c("Ann", "Bo"), LASTNAME = c("Ex", "Ample"),
                       META_ID = c("1", "2"), stringsAsFactors = FALSE)
  sheets <- list(Metadata = .mid_meta(sch), People = people)
  r <- .mid_records(sheets, sch)
  expect_identical(r$status, "unsafe")
  expect_identical(r$with, r$without)
  expect_identical(r$with$row, c(1L, 6L))   # "1" and "4", first match as before
})

test_that("a meta_id counts as renumbered only when clean made it 1..N", {
  orig  <- data.frame(META_ID = c("1", "2", "1"), stringsAsFactors = FALSE)
  clean <- data.frame(META_ID = c("1", "2", "3"), stringsAsFactors = FALSE)
  expect_true(mebr:::.meta_id_renumbered(orig, clean, "META_ID"))
  expect_false(mebr:::.meta_id_renumbered(orig, orig, "META_ID"))       # left alone
  expect_false(mebr:::.meta_id_renumbered(clean, clean, "META_ID"))     # never repeated
  expect_false(mebr:::.meta_id_renumbered(orig, clean[1:2, , drop = FALSE], "META_ID"))
  expect_false(mebr:::.meta_id_renumbered(orig, NULL, "META_ID"))
  names(orig) <- names(clean) <- "SITE_ID"
  expect_false(mebr:::.meta_id_renumbered(orig, clean, "SITE_ID"))
})
