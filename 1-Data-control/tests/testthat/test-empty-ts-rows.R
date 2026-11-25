# These tests cover drop_empty_timeseries_rows() in clean_values.R, which leaves
# out timeseries rows that hold only a sensor name, with or without a time. A
# logger file whose Raw_data_identifier column is filled down past the data has
# such rows below its last measurement (e.g., "S1" at 00:00:00). An Adjusted
# finding (TS_EMPTY_ROWS_REMOVED) counts them. Adjusted means the app corrected
# something itself; it is not a problem severity.
#
# The tests also cover the edges: a row with any part of the date, any value or
# a blank sensor name is kept, and so is a row whose date is in a single Date
# column. A sheet that would lose every row is not changed.
#
# The finding's texts are checked for long dashes and avoided words (e.g.,
# "readings"); the description and card lines must also give the count, and the
# advice and step label are checked word for word.

ets_ts <- function(...) {
  # One row per argument set: rdi, y, m, d, tm, v (NA where not given).
  rows <- list(...)
  data.frame(
    Raw_data_identifier = vapply(rows, function(r) r$rdi %||% NA_character_, character(1)),
    Year  = vapply(rows, function(r) as.numeric(r$y %||% NA), numeric(1)),
    Month = vapply(rows, function(r) as.numeric(r$m %||% NA), numeric(1)),
    Day   = vapply(rows, function(r) as.numeric(r$d %||% NA), numeric(1)),
    `Time (24H)` = vapply(rows, function(r) r$tm %||% NA_character_, character(1)),
    clim_ts_values = vapply(rows, function(r) as.numeric(r$v %||% NA), numeric(1)),
    check.names = FALSE, stringsAsFactors = FALSE)
}
ets_meta <- function() data.frame(Raw_data_identifier = "S1", Sensor_code = "T1",
                                  stringsAsFactors = FALSE)
ets_reset <- function() .transform_env$records <- list()

test_that("the rule's edges: a sensor name with nothing else but a time goes, anything else stays", {
  ts <- ets_ts(
    list(rdi = "S1"),                                      # 1 sensor name alone: out
    list(rdi = "S1", tm = "00:00:00"),                     # 2 and the template's default time: out
    list(rdi = "S1", tm = "08:15:00"),                     # 3 a real time but no date or value: out
    list(rdi = "S1", d = 3),                               # 4 only a Day: stays
    list(rdi = "S1", y = 2020),                            # 5 only a Year: stays
    list(rdi = "S1", m = 6),                               # 6 only a Month: stays
    list(rdi = "S1", v = 4.5),                             # 7 only a value: stays
    list(rdi = "S1", y = 2020, m = 6, d = 3, tm = "08:15:00", v = 4.5),   # 8 a whole row: stays
    list(v = 4.5),                                         # 9 a value, no sensor name: stays
    list(),                                                # 10 nothing at all, no sensor name: stays
    list(rdi = "S1", v = 0))                               # 11 a value of zero is a value: stays
  m <- mebr:::.empty_ts_row_mask(ts)
  expect_identical(as.vector(m), c(TRUE, TRUE, TRUE, rep(FALSE, 8)))
  expect_identical(attr(m, "sensors"), "S1")
  res <- suppressMessages(mebr:::drop_empty_timeseries_rows(list(Metadata = ets_meta(), Data = ts)))
  expect_identical(res$n_dropped, 3L)
  expect_identical(nrow(res$sheets$Data), 8L)
  # The order of the rest is kept, and the Metadata sheet is not looked at.
  expect_identical(res$sheets$Data$Day[1:2], c(3, NA))
  expect_identical(nrow(res$sheets$Metadata), 1L)
})

test_that("empty text cells count as empty, and the other columns of a wide sheet count as values", {
  ts <- data.frame(Raw_data_identifier = c("S1", "S1", "S1", "S1", " ", ""),
                   Year = c(NA, NA, NA, NA, NA, NA), Month = NA_real_, Day = NA_real_,
                   Time = c("", "00:00:00", NA, NA, "00:00:00", "00:00:00"),
                   T1 = c("", NA, "5.5", NA, NA, NA), T2 = c(NA, "", NA, "7", NA, NA),
                   stringsAsFactors = FALSE)
  m <- mebr:::.empty_ts_row_mask(ts)
  # Rows 1 and 2 hold empty strings only; 3 and 4 have a value in T1 and T2; 5 is a
  # blank sensor name and 6 has none, so neither is a sensor-name-only row.
  expect_identical(as.vector(m), c(TRUE, TRUE, FALSE, FALSE, FALSE, FALSE))
})

test_that("the count, the record and the finding", {
  ets_reset()
  pad <- replicate(1234, list(list(rdi = "S1", tm = "00:00:00")), simplify = TRUE)
  ts <- rbind(ets_ts(list(rdi = "S1", y = 2020, m = 6, d = 1, tm = "01:00:00", v = 1),
                     list(rdi = "S1", y = 2020, m = 6, d = 1, tm = "02:00:00", v = 2)),
              do.call(ets_ts, pad))
  res <- suppressMessages(mebr:::drop_empty_timeseries_rows(
    list(Metadata = ets_meta(), `Raw time series data` = ts), identifier = "D"))
  expect_identical(res$n_dropped, 1234L)
  expect_identical(unname(res$per_sheet), 1234L)
  expect_identical(names(res$per_sheet), "Raw time series data")
  expect_identical(nrow(res$sheets$`Raw time series data`), 2L)
  expect_identical(rownames(res$sheets$`Raw time series data`), c("1", "2"))
  # One Adjusted finding with the lowercase key ts_empty_rows_removed (the
  # report renames it TS_EMPTY_ROWS_REMOVED through .FLAG_RENAME) and no column;
  # its description has the count.
  f <- res$flags
  expect_identical(nrow(f), 1L)
  expect_identical(f$severity, "ADJUSTED")
  expect_identical(f$flag, "ts_empty_rows_removed")
  expect_true(is.na(f$column))
  expect_match(f$description, "1,234 rows", fixed = TRUE)
  expect_match(f$description, "'Raw time series data'", fixed = TRUE)
  expect_identical(f$suggestion, mebr:::.FLAG_GLOSSARY$TS_EMPTY_ROWS_REMOVED$suggestion)
  # One record on the Transformations tab with the count.
  tx <- get_transformations("D")
  expect_identical(nrow(tx), 1L)
  expect_identical(tx$stage, "drop_empty_ts_rows")
  expect_identical(tx$kind, "drop_row")
  expect_identical(tx$n_affected, 1234L)
  expect_identical(tx$sheet, "Raw time series data")
  expect_match(tx$sample, "1 sensor: S1", fixed = TRUE)
  ets_reset()
  # One row: singular.
  one <- suppressMessages(mebr:::drop_empty_timeseries_rows(
    list(Data = rbind(ets_ts(list(rdi = "S1", y = 2020, m = 6, d = 1, tm = "01:00:00", v = 1)),
                      ets_ts(list(rdi = "S1"))))))
  expect_identical(one$n_dropped, 1L)
  expect_match(one$flags$description, "^1 row on the 'Data' sheet holds ")
  expect_match(one$flags$description, "it was left out[.]$")
  # Two timeseries sheets: both are counted.
  two <- suppressMessages(mebr:::drop_empty_timeseries_rows(
    list(A = rbind(ets_ts(list(rdi = "S1", d = 1)), ets_ts(list(rdi = "S1"), list(rdi = "S1"))),
         B = rbind(ets_ts(list(rdi = "S2", d = 1)), ets_ts(list(rdi = "S2"))))))
  expect_identical(two$per_sheet, c(A = 2L, B = 1L))
  expect_match(two$flags$description, "2 rows on the 'A' sheet and 1 row on the 'B' sheet hold", fixed = TRUE)
})

test_that("nothing to do, nothing left, and not a timeseries sheet: the sheet is left as it is", {
  ets_reset()
  clean <- ets_ts(list(rdi = "S1", y = 2020, m = 6, d = 1, tm = "01:00:00", v = 1))
  r0 <- suppressMessages(mebr:::drop_empty_timeseries_rows(list(Data = clean), identifier = "D"))
  expect_identical(r0$n_dropped, 0L)
  expect_identical(nrow(r0$flags), 0L)
  expect_identical(r0$sheets$Data, clean)
  # Every row would go: the sheet stays, so the checks after this say what is wrong with it.
  allpad <- ets_ts(list(rdi = "S1"), list(rdi = "S1", tm = "00:00:00"))
  r1 <- suppressMessages(mebr:::drop_empty_timeseries_rows(list(Data = allpad), identifier = "D"))
  expect_identical(r1$n_dropped, 0L)
  expect_identical(nrow(r1$sheets$Data), 2L)
  # A Metadata sheet with only a sensor name in a row is not a timeseries sheet.
  md <- data.frame(Raw_data_identifier = c("S1", "S2"), Sensor_code = c("T1", NA), stringsAsFactors = FALSE)
  r2 <- suppressMessages(mebr:::drop_empty_timeseries_rows(list(Metadata = md, Data = clean), identifier = "D"))
  expect_identical(nrow(r2$sheets$Metadata), 2L)
  # A sheet with the date in one Date column (not Year, Month, Day): the date is a value.
  dd <- data.frame(Raw_data_identifier = c("S1", "S1"), Date = c("2020-06-01", "2020-06-02"),
                   Time = c("01:00:00", "00:00:00"), stringsAsFactors = FALSE)
  r3 <- suppressMessages(mebr:::drop_empty_timeseries_rows(list(Data = dd), identifier = "D"))
  expect_identical(r3$n_dropped, 0L)
  expect_identical(nrow(get_transformations("D")), 0L)
  ets_reset()
})

test_that("the NA_* ghost rows keep their own rule: they go first, and are not in the count", {
  ets_reset()
  ts <- rbind(ets_ts(list(rdi = "S1", y = 2020, m = 6, d = 1, tm = "01:00:00", v = 1)),
              ets_ts(list(rdi = "NA_T1", tm = "00:00:00"), list(rdi = "NA_T1", tm = "00:00:00")),
              ets_ts(list(rdi = "S1", tm = "00:00:00"), list(rdi = "S1", tm = "00:00:00"),
                     list(rdi = "S1", tm = "00:00:00")))
  nd <- list(D = list(Metadata = ets_meta(), `Raw time series data` = ts))
  nd <- suppressMessages(mebr:::drop_na_ghost_rows_batch(nd))
  expect_identical(nrow(nd$D$`Raw time series data`), 4L)
  out <- suppressMessages(mebr:::drop_empty_timeseries_rows_batch(nd))
  expect_identical(nrow(out$norm_data$D$`Raw time series data`), 1L)
  expect_match(out$results$D$flags$description, "^3 rows on the ")
  tx <- get_transformations("D")
  expect_setequal(tx$stage, c("drop_na_ghost_rows", "drop_empty_ts_rows"))
  ets_reset()
})

test_that("a batch with nothing to leave out gives no results, and one dataset's error does not stop the rest", {
  ets_reset()
  clean <- ets_ts(list(rdi = "S1", y = 2020, m = 6, d = 1, tm = "01:00:00", v = 1))
  padded <- rbind(clean, ets_ts(list(rdi = "S1")))
  out <- suppressMessages(mebr:::drop_empty_timeseries_rows_batch(
    list(A = list(Data = clean), B = list(Data = padded))))
  expect_named(out$results, "B")
  expect_identical(nrow(out$norm_data$A$Data), 1L)
  expect_identical(nrow(out$norm_data$B$Data), 1L)
  expect_identical(out$results$B$flags$flag, "ts_empty_rows_removed")
  expect_identical(nrow(out$results$B$per_row), 0L)
  expect_length(mebr:::drop_empty_timeseries_rows_batch(NULL)$results, 0L)
  ets_reset()
})

test_that("the finding is registered like the other automatic corrections", {
  code <- "TS_EMPTY_ROWS_REMOVED"
  g <- .FLAG_GLOSSARY[[code]]
  expect_identical(g$severity, "ADJUSTED")
  expect_true(nzchar(.FLAG_EXAMPLES[[code]]))
  expect_true(nzchar(.FLAG_LOCATIONS[[code]]))
  expect_identical(flag_kind(code), "advisory")
  expect_true(code %in% .FLAG_ADVISORY_KINDS)
  expect_identical(unname(.FLAG_RENAME["ts_empty_rows_removed"]), code)
  expect_identical(unname(.BUILD_ERROR_TABLE_FLAG_RENAME["ts_empty_rows_removed"]), code)
  expect_true("drop_empty_ts_rows" %in% .STAGE_VOCABULARY)
  expect_true(nzchar(unname(.STAGE_LABELS["drop_empty_ts_rows"])))
})

test_that("the approved texts keep the app's voice", {
  code <- "TS_EMPTY_ROWS_REMOVED"
  card <- mebr:::.empty_ts_rows_note(c(`Raw time series data` = 79219548L))
  one  <- mebr:::.empty_ts_rows_note(c(`Raw time series data` = 1L))
  txt <- c(.FLAG_GLOSSARY[[code]]$description, .FLAG_GLOSSARY[[code]]$suggestion,
           .FLAG_EXAMPLES[[code]], .FLAG_LOCATIONS[[code]], card, one,
           unname(.STAGE_LABELS["drop_empty_ts_rows"]))
  expect_false(any(grepl(intToUtf8(8212L), txt, fixed = TRUE)))   # no em-dash
  expect_false(any(grepl(intToUtf8(8211L), txt, fixed = TRUE)))   # no en-dash
  expect_false(any(grepl("fires|readings?", txt, ignore.case = TRUE)))
  expect_false(any(grepl("(?<!submission )template", txt, perl = TRUE)))
  expect_match(.FLAG_GLOSSARY[[code]]$suggestion, "please ", fixed = TRUE)
  expect_identical(unname(.STAGE_LABELS["drop_empty_ts_rows"]),
                   "Left out time series rows that hold only a Raw_data_identifier")
  expect_match(.FLAG_GLOSSARY[[code]]$suggestion, "Raw_data_identifier column is filled down", fixed = TRUE)
  expect_match(card, "^79,219,548 rows on the 'Raw time series data' sheet hold a Raw_data_identifier")
  # The advice, word for word.
  expect_identical(.FLAG_GLOSSARY[[code]]$suggestion, paste(
    "Nothing needs fixing in this submission. This usually happens when the",
    "Raw_data_identifier column is filled down past the last measurement, for example",
    "to the end of the sheet. Before you send this file again, please clear those rows."))
})

test_that("the app's card shows the count line", {
  d <- paste("1,234 rows on the 'Raw time series data' sheet hold a Raw_data_identifier but",
             "no date and no measurement; they were left out. Fix: Nothing needs fixing.")
  expect_identical(.app_finding_detail("TS_EMPTY_ROWS_REMOVED", d), paste(
    "1,234 rows on the 'Raw time series data' sheet hold a Raw_data_identifier but",
    "no date and no measurement; they were left out."))
})

test_that("a run drops the padding of a small submission, files the Adjusted finding and still passes", {
  skip_on_cran()
  skip_if_not_installed("openxlsx")
  fx <- test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  dir <- withr::local_tempdir()
  out <- withr::local_tempdir()
  wb <- openxlsx::loadWorkbook(fx)
  # Below the 24 measurements: 2,500 rows holding the sensor name and, for every
  # second one, the default time; and 3 NA_* ghost rows, which
  # drop_na_ghost_rows() removes first.
  n_pad <- 2500L
  rdi <- c(rep("DemoPlot1_Temperature", n_pad), rep("NA_Temperature", 3L))
  tm <- c(rep(c("00:00:00", NA), length.out = n_pad), rep("00:00:00", 3L))
  openxlsx::writeData(wb, "Raw time series data", data.frame(rdi, NA, NA, NA, tm, NA),
                      startCol = 1L, startRow = 26L, colNames = FALSE)
  openxlsx::saveWorkbook(wb, file.path(dir, "ExamplePass.xlsx"))
  utils::capture.output(st <- suppressWarnings(suppressMessages(
    run_pipeline(mdb_config(dir, out, validate_only = TRUE)))))
  f <- list.files(out, "_FLAGS[.]csv$", recursive = TRUE, full.names = TRUE)
  fl <- utils::read.csv(f[[1]], stringsAsFactors = FALSE)
  row <- fl[fl$flag_code == "TS_EMPTY_ROWS_REMOVED", , drop = FALSE]
  expect_identical(nrow(row), 1L)
  expect_identical(row$severity, "Adjusted")
  expect_identical(row$sheet, "TIMESERIES")   # filed under the timeseries section, as the duplicate-row note is
  expect_true(is.na(row$column) || !nzchar(row$column))
  expect_identical(row$kind, "advisory")
  expect_match(row$detail, "^2,500 rows on the 'Raw time series data' sheet hold ")
  # The padding did not make the file fail: none of the checks it used to trip.
  expect_false(any(fl$flag_code %in% c("TS_TIME_NOT_DISTINCT", "TS_DATE_USABILITY")))
  expect_equal(unname(st$verdicts), "PASS")
  expect_identical(nrow(st$norm$data$ExamplePass$`Raw time series data`), 24L)
  tx <- get_transformations("ExamplePass")
  expect_true(all(c("drop_na_ghost_rows", "drop_empty_ts_rows") %in% tx$stage))
  expect_identical(tx$n_affected[tx$stage == "drop_empty_ts_rows"], 2500L)
})
