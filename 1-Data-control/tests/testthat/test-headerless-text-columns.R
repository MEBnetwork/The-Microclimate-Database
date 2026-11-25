# Columns without a header that hold only text, on a time series sheet. The
# Excel reader reads the cells below row 1,000 (.XLSX_GUESS_MAX), so without
# this step a few short words far down in columns with no header (e.g., 7 words
# in three columns) would count as sensor columns without a Metadata row, and
# the file would fail on the Critical CROSSREF_RDI_MULTISENSOR_UNRESOLVED. Such
# a column is left out in CLEAN with the Adjusted finding
# TS_HEADERLESS_TEXT_COLUMNS_REMOVED. A header-less column with any number is
# kept. The fixtures are synthetic. The finding's texts are checked word for
# word.

hl_note_several <- paste("We left out 3 columns without a header on your Raw data sheet.",
                         "They hold only text, such as notes, and no measurements.")
hl_note_one <- paste("We left out 1 column without a header on your Raw data sheet.",
                     "It holds only text, such as notes, and no measurements.")
hl_fix_several <- paste("Nothing to do; if these columns hold measurements, please give them",
                        "a header and upload your file again.")
hl_fix_one <- paste("Nothing to do; if this column holds measurements, please give it",
                    "a header and upload your file again.")
hl_code <- "TS_HEADERLESS_TEXT_COLUMNS_REMOVED"

hl_reset <- function() .transform_env$records <- list()

# A time series sheet of `n` rows with the key columns, one value column and the
# columns given in `...` (named, so a name such as "...7" is a header-less column).
hl_sheet <- function(n = 1500L, ...) {
  d <- data.frame(Raw_data_identifier = rep("S1", n), Year = 2023, Month = 6, Day = 1,
                  `Time (24H)` = "00:00:00", clim_ts_values = seq_len(n) / 10,
                  check.names = FALSE, stringsAsFactors = FALSE)
  extra <- list(...)
  for (nm in names(extra)) d[[nm]] <- extra[[nm]]
  d
}
# A column of `n` blanks with `vals` placed at `at`.
hl_far <- function(vals, at, n = 1500L, type = NA_character_) {
  x <- rep(type, n)
  x[at] <- vals
  x
}
hl_meta <- function() data.frame(Raw_data_identifier = "S1", Sensor_code = "T1",
                                 stringsAsFactors = FALSE)

test_that("a column without a header is told by its name", {
  expect_identical(
    mebr:::.is_blank_header(c("...15", "X__2", "Unnamed: 4", "Unnamed:4", "", "  ", NA,
                              "Temp...5", "Notes", "...x", "15", "V3")),
    c(TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE))
})

test_that("the rule's edges: text only goes, a number or a placeholder-only column stays", {
  f <- mebr:::.headerless_text_only
  expect_true(f(c(NA, "sensor moved", NA, "battery changed")))
  expect_true(f(c("sensor moved", "NA", "-", "")))                  # text and placeholders: text
  expect_true(f(c("see email", "12 mm", "<0.5")))                   # not numbers
  expect_false(f(c(NA, "sensor moved", "3.5")))                     # a number
  expect_false(f(c("sensor moved", "12,5")))                        # a decimal-comma number
  expect_false(f(c("-3,25", "note")))
  expect_false(f(c("1e3", "note")))
  expect_false(f(c("NA", "N/A", "n/a", "NaN", "nan", "-", "", "  ", "null", "None", NA)))  # placeholders only
  expect_false(f(c(NA_character_, NA_character_)))                  # nothing at all
  expect_false(f(c(NA, 3.5, 7)))                                    # typed as numbers
  expect_false(f(c(NA, TRUE, FALSE)))                               # typed as logicals
  expect_false(f(as.POSIXct(c(NA, "2023-06-01 10:00:00"), tz = "UTC")))
  expect_false(f(NULL))
})

test_that("on a time series sheet only the header-less text-only columns are left out", {
  hl_reset()
  ts <- hl_sheet(
    `...7`  = hl_far(c("sensor moved", "battery changed"), c(1100L, 1190L)),   # text, far down: out
    `...8`  = hl_far(c("3.5", "check"), c(1120L, 1130L)),                       # a number as text: stays
    `...9`  = hl_far(c("12,5", "note"), c(1125L, 1135L)),                       # a decimal comma: stays
    `...10` = hl_far(c("NA", "NaN"), c(1105L, 1106L)),                          # placeholders only: stays
    `...11` = hl_far(7, 1140L, type = NA_real_),                                # typed numbers: stays
    Notes   = hl_far("a note", 1160L),                                          # has a header: stays
    `...13` = hl_far("see email", 1170L),                                       # text, far down: out
    `...14` = hl_far(c("moved", "Raw 5"), c(1180L, 1181L)))                     # text: out
  res <- suppressMessages(mebr:::drop_headerless_text_columns(
    list(Metadata = hl_meta(), `Raw data` = ts), identifier = "D"))
  expect_identical(res$n_dropped, 3L)
  expect_identical(res$per_sheet, c(`Raw data` = 3L))
  expect_identical(names(res$sheets$`Raw data`),
                   c("Raw_data_identifier", "Year", "Month", "Day", "Time (24H)", "clim_ts_values",
                     "...8", "...9", "...10", "...11", "Notes"))
  expect_identical(nrow(res$sheets$`Raw data`), 1500L)
  # Nothing else changed: the cells that stay are the cells that were there.
  expect_identical(res$sheets$`Raw data`[["...9"]], ts[["...9"]])
  expect_identical(res$sheets$`Raw data`$clim_ts_values, ts$clim_ts_values)
  expect_identical(names(res$sheets$Metadata), c("Raw_data_identifier", "Sensor_code"))
  # One Adjusted finding for the sheet, no column, with the texts
  # hl_note_several and hl_fix_several.
  f <- res$flags
  expect_identical(nrow(f), 1L)
  expect_identical(f$severity, "ADJUSTED")
  expect_identical(f$flag, "headerless_text_columns_removed")
  expect_true(is.na(f$column))
  expect_identical(f$description, hl_note_several)
  expect_identical(f$suggestion, hl_fix_several)
  hl_reset()
})

test_that("the finding for one column and for several, on one sheet or two", {
  expect_identical(mebr:::.headerless_note(3L, "Raw data"), hl_note_several)
  expect_identical(mebr:::.headerless_note(1L, "Raw data"), hl_note_one)
  expect_identical(mebr:::.headerless_fix(3L), hl_fix_several)
  expect_identical(mebr:::.headerless_fix(1L), hl_fix_one)
  expect_identical(mebr:::.headerless_fix(2L), hl_fix_several)
  expect_identical(mebr:::.headerless_fix(3L), mebr:::.FLAG_GLOSSARY[[hl_code]]$suggestion)
  # Two sheets: one finding for each, each with its own count and name.
  hl_reset()
  a <- hl_sheet(n = 1200L, `...7` = hl_far("moved", 1100L, n = 1200L))
  b <- hl_sheet(n = 1200L, `...7` = hl_far("moved", 1100L, n = 1200L),
                `...8` = hl_far("see email", 1110L, n = 1200L))
  res <- suppressMessages(mebr:::drop_headerless_text_columns(
    list(Metadata = hl_meta(), `Raw data` = a, `Raw data 2` = b), identifier = "D2"))
  expect_identical(res$n_dropped, 3L)
  expect_identical(nrow(res$flags), 2L)
  expect_identical(res$flags$description,
                   c(hl_note_one,
                     "We left out 2 columns without a header on your Raw data 2 sheet. They hold only text, such as notes, and no measurements."))
  expect_identical(res$flags$suggestion, c(hl_fix_one, hl_fix_several))
  hl_reset()
})

test_that("the transformation is recorded with its step name, and holds no words of the submitter", {
  hl_reset()
  ts <- hl_sheet(`...7` = hl_far(c("sensor moved", "battery changed"), c(1100L, 1190L)))
  res <- suppressMessages(mebr:::drop_headerless_text_columns(
    list(Metadata = hl_meta(), `Raw data` = ts), identifier = "D3"))
  tx <- get_transformations("D3")
  expect_identical(nrow(tx), 1L)
  expect_identical(tx$stage, "drop_headerless_text_cols")
  expect_identical(tx$kind, "drop_column")
  expect_identical(tx$sheet, "Raw data")
  expect_identical(tx$column, "...7")
  expect_identical(tx$n_affected, 2L)
  expect_identical(tx$sample, "1100;1190")
  expect_false(any(grepl("sensor moved|battery", unlist(tx), ignore.case = TRUE)))
  expect_true("drop_headerless_text_cols" %in% mebr:::.STAGE_VOCABULARY)
  expect_identical(unname(mebr:::.STAGE_LABELS["drop_headerless_text_cols"]),
                   "Left out columns without a header that hold only text")
  hl_reset()
})

test_that("only time series sheets are looked at, and a sheet with nothing to leave out is untouched", {
  hl_reset()
  ts <- hl_sheet(`...7` = hl_far("moved", 1100L))
  # A sheet without a Raw_data_identifier is not a time series sheet; Metadata is not either.
  other <- data.frame(Site = c("a", "b"), `...3` = c("moved", NA), check.names = FALSE,
                      stringsAsFactors = FALSE)
  meta <- cbind(hl_meta(), `...3` = "moved")
  names(meta)[3] <- "...3"
  res <- suppressMessages(mebr:::drop_headerless_text_columns(
    list(Metadata = meta, Sites = other)))
  expect_identical(res$n_dropped, 0L)
  expect_identical(nrow(res$flags), 0L)
  expect_identical(res$sheets$Metadata, meta)
  expect_identical(res$sheets$Sites, other)
  clean <- hl_sheet(Notes = hl_far("a note", 1160L))
  res2 <- suppressMessages(mebr:::drop_headerless_text_columns(list(Metadata = hl_meta(), D = clean)))
  expect_identical(res2$n_dropped, 0L)
  expect_identical(res2$sheets$D, clean)
  expect_length(mebr:::drop_headerless_text_columns_batch(NULL)$results, 0L)
  # The batch hands the finding on in the validators' shape, for the datasets it changed only.
  b <- suppressMessages(mebr:::drop_headerless_text_columns_batch(
    list(A = list(Metadata = hl_meta(), `Raw data` = ts), B = list(Metadata = hl_meta(), D = clean))))
  expect_identical(names(b$results), "A")
  expect_identical(b$results$A$flags$flag, "headerless_text_columns_removed")
  expect_identical(nrow(b$results$A$per_row), 0L)
  expect_false("...7" %in% names(b$norm_data$A$`Raw data`))
  expect_identical(b$norm_data$B$D, clean)
  hl_reset()
})

test_that("the finding is registered like the other automatic corrections", {
  g <- mebr:::.FLAG_GLOSSARY[[hl_code]]
  expect_identical(g$severity, "ADJUSTED")
  expect_true(nzchar(mebr:::.FLAG_EXAMPLES[[hl_code]]))
  expect_true(nzchar(mebr:::.FLAG_LOCATIONS[[hl_code]]))
  expect_identical(mebr:::flag_kind(hl_code), "advisory")
  expect_true(hl_code %in% mebr:::.FLAG_ADVISORY_KINDS)
  expect_identical(unname(mebr:::.FLAG_RENAME["headerless_text_columns_removed"]), hl_code)
  expect_identical(unname(mebr:::.BUILD_ERROR_TABLE_FLAG_RENAME["headerless_text_columns_removed"]), hl_code)
  expect_true(hl_code %in% mebr:::.OWN_FIX_FLAGS)
  expect_true(mebr:::.is_own_fix("headerless_text_columns_removed"))
  expect_length(setdiff(names(mebr:::.FLAG_GLOSSARY), names(mebr:::.FLAG_EXAMPLES)), 0L)
  expect_length(setdiff(names(mebr:::.FLAG_GLOSSARY), names(mebr:::.FLAG_LOCATIONS)), 0L)
})

test_that("the approved texts, word for word, in the app's voice", {
  g <- mebr:::.FLAG_GLOSSARY[[hl_code]]
  expect_identical(g$description, paste(
    "A column without a header on a time series sheet held only text, such as notes,",
    "and no measurements, so we left it out."))
  expect_identical(g$suggestion, hl_fix_several)
  expect_identical(mebr:::.FLAG_EXAMPLES[[hl_code]], paste(
    "Three columns without a header on the Raw data sheet held 7 short notes far down",
    "the sheet; we left them out."))
  expect_identical(mebr:::.FLAG_LOCATIONS[[hl_code]], "Time series sheet: a column without a header")
  txt <- c(g$description, g$suggestion, mebr:::.FLAG_EXAMPLES[[hl_code]], mebr:::.FLAG_LOCATIONS[[hl_code]],
           hl_note_several, hl_note_one, hl_fix_several, hl_fix_one,
           unname(mebr:::.STAGE_LABELS["drop_headerless_text_cols"]))
  expect_false(any(grepl(intToUtf8(8212L), txt, fixed = TRUE)))   # no em-dash
  expect_false(any(grepl(intToUtf8(8211L), txt, fixed = TRUE)))   # no en-dash
  expect_false(any(grepl("fires|readings?", txt, ignore.case = TRUE)))
  expect_match(g$suggestion, "please ", fixed = TRUE)
})

test_that("the app's card shows the sheet's line and its own advice", {
  d <- paste(hl_note_several, "Fix:", hl_fix_several)
  expect_identical(mebr:::.app_finding_detail(hl_code, d), hl_note_several)
  expect_identical(mebr:::.app_finding_fix(hl_code, d), hl_fix_several)
  d1 <- paste(hl_note_one, "Fix:", hl_fix_one)
  expect_identical(mebr:::.app_finding_detail(hl_code, d1), hl_note_one)
  expect_identical(mebr:::.app_finding_fix(hl_code, d1), hl_fix_one)
})

# ---- from a file to the findings ----------------------------------------------------------

# ExamplePass with 1,200 more measurements (hourly from 2 June 2023) and, far below row
# 1,000, cells in columns without a header (row 1 empty there): columns 7, 11 and 12 hold
# text only; 8 a number as text, 9 a decimal-comma number, 10 placeholders only, 13 a typed number.
hl_book <- function(dir, with_notes = TRUE) {
  fx <- test_path("fixtures", "ExamplePass.xlsx")
  wb <- openxlsx::loadWorkbook(fx)
  n <- 1200L
  tt <- seq(as.POSIXct("2023-06-02 00:00:00", tz = "UTC"), by = "hour", length.out = n)
  rows <- data.frame(rdi = "DemoPlot1_Temperature",
                     y = as.integer(format(tt, "%Y")), m = as.integer(format(tt, "%m")),
                     d = as.integer(format(tt, "%d")), tm = format(tt, "%H:%M:%S"),
                     v = round(10 + sin(seq_len(n) / 7), 2), stringsAsFactors = FALSE)
  openxlsx::writeData(wb, "Raw time series data", rows, startCol = 1L, startRow = 26L,
                      colNames = FALSE)
  put <- function(v, col, row)
    openxlsx::writeData(wb, "Raw time series data", data.frame(v), startCol = col, startRow = row,
                        colNames = FALSE)
  if (with_notes) {
    put("sensor moved", 7L, 1100L); put("battery changed", 7L, 1190L)
    put("see email", 11L, 1150L)
    put("logger reset", 12L, 1160L); put("again", 12L, 1161L)
  }
  put("3.5", 8L, 1120L);  put("check", 8L, 1130L)
  put("12,5", 9L, 1125L); put("note", 9L, 1135L)
  put("NA", 10L, 1105L);  put("NaN", 10L, 1106L)
  put(7, 13L, 1140L)
  openxlsx::saveWorkbook(wb, file.path(dir, "ExamplePass.xlsx"), overwrite = TRUE)
}
hl_run <- function(with_notes) {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  out <- withr::local_tempdir(.local_envir = parent.frame())
  hl_book(dir, with_notes)
  utils::capture.output(st <- suppressWarnings(suppressMessages(
    run_pipeline(mdb_config(dir, out, validate_only = TRUE)))))
  f <- list.files(out, "_FLAGS[.]csv$", recursive = TRUE, full.names = TRUE)
  list(st = st, flags = utils::read.csv(f[[1]], stringsAsFactors = FALSE))
}

test_that("a file with note columns far down passes, like the same file without them", {
  skip_on_cran()
  skip_if_not_installed("openxlsx")
  skip_if_not(file.exists(test_path("fixtures", "ExamplePass.xlsx")))
  hl_reset()
  without <- hl_run(FALSE)
  hl_reset()
  with <- hl_run(TRUE)
  sh <- function(r) r$st$norm$data$ExamplePass$`Raw time series data`
  # The note columns are read (the reader looks at every row) and left out; the
  # columns with a number or only placeholders are kept.
  expect_false(any(c("...7", "...11", "...12") %in% names(sh(with))))
  expect_true(all(c("...8", "...9", "...10", "...13") %in% names(sh(with))))
  expect_identical(names(sh(with)), names(sh(without)))
  expect_identical(nrow(sh(with)), nrow(sh(without)))
  expect_equal(unname(with$st$verdicts), "PASS")
  expect_identical(unname(with$st$verdicts), unname(without$st$verdicts))
  # One Adjusted finding on the time series section; every other finding is the one the
  # file has without the note columns.
  row <- with$flags[with$flags$flag_code == hl_code, , drop = FALSE]
  expect_identical(nrow(row), 1L)
  expect_identical(row$severity, "Adjusted")
  expect_identical(row$sheet, "TIMESERIES")
  expect_true(is.na(row$column) || !nzchar(row$column))
  expect_identical(row$kind, "advisory")
  expect_identical(row$detail, paste(
    "We left out 3 columns without a header on your Raw time series data sheet.",
    "They hold only text, such as notes, and no measurements.",
    "Fix:", hl_fix_several))
  key <- function(r) sort(paste(r$flags$flag_code, r$flags$severity))
  expect_identical(setdiff(key(with), key(without)), paste(hl_code, "Adjusted"))
  expect_identical(setdiff(key(without), key(with)), character(0))
  # The record, one for each column, with the step drop_headerless_text_cols.
  tx <- get_transformations("ExamplePass")
  tx <- tx[tx$stage == "drop_headerless_text_cols", , drop = FALSE]
  expect_setequal(tx$column, c("...7", "...11", "...12"))
  expect_true(all(tx$sheet == "Raw time series data"))
  hl_reset()
})
