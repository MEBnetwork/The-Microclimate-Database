# Two checks of the time series dates and times.
#
# TS_DATE_USABILITY counts a day that does not exist (30 February, 31 April, 29
# February outside a leap year) as unusable, with the same reading of a valid
# date as the copied-timeframe check. Such rows are left out of the
# copied-timeframe check, so without this finding nothing would tell the
# submitter.
#
# TS_TIME_UNPARSEABLE counts the TIME values as submitted. The cleaning step
# empties every TIME it cannot read before the validators run, so a check on the
# cleaned column could never fire, and a submitter who wrote '8h30' would be
# told the time was missing. Below 50% readable it is Critical, below 90% Major,
# and 90% or more with any unreadable value Minor; the unreadable values are
# listed; and those rows are not also counted as "time of day missing" under
# TS_TIME_NOT_DISTINCT. Its severity is the higher of that share tier and the
# severity TS_TIME_NOT_DISTINCT would have given those rows: a measurement whose
# time we cannot read, on a day where the same sensor has other measurements,
# cannot be told apart from them.

# ---- a day that exists ------------------------------------------------------------

test_that("a day exists in its month, leap years included", {
  expect_identical(.ymd_day_exists(c(2023L, 2023L, 2023L, 2023L), c(2L, 2L, 4L, 4L), c(28L, 29L, 30L, 31L)),
                   c(TRUE, FALSE, TRUE, FALSE))
  expect_identical(.ymd_day_exists(c(2024L, 2024L, 1900L, 2000L, 2100L), c(2L, 2L, 2L, 2L, 2L), c(29L, 30L, 29L, 29L, 29L)),
                   c(TRUE, FALSE, FALSE, TRUE, FALSE))
  expect_identical(.ymd_day_exists(2023L, 1:12, 31L),
                   c(TRUE, FALSE, TRUE, FALSE, TRUE, FALSE, TRUE, TRUE, FALSE, TRUE, FALSE, TRUE))
  expect_identical(.ymd_day_exists(integer(0), integer(0), integer(0)), logical(0))
  expect_true(is.na(.ymd_day_exists(2023L, NA_integer_, 1L)))
})

test_that("the copied-timeframe check reads a valid date the same way", {
  st <- data.table::data.table(sid = 1:4, y = 2023L, m = c(2L, 2L, 4L, 3L), d = c(28L, 30L, 31L, 31L),
                               tm = "12:00:00")
  k <- .dup_stamp_keys(st)$key
  expect_identical(is.na(k), c(FALSE, TRUE, TRUE, FALSE))
})

# ---- TS_DATE_USABILITY -------------------------------------------------------------------

td_rows <- function(month, day, year = 2023L) {
  n <- length(day)
  data.frame(Raw_data_identifier = "R1", Year = year, Month = month, Day = day, Time = "12:00",
             T1 = seq_len(n) / 2, stringsAsFactors = FALSE)
}
td_flag <- function(df, code = "TS_DATE_USABILITY")
  suppressMessages(validate_timeseries(list(A = df), "D"))$flags |> (\(f) f[f$flag == code, , drop = FALSE])()

test_that("a 30 February is an unusable date: Major while 90% or more of the rows are usable", {
  # 2 of 50 rows: 30 and 31 February.
  df <- td_rows(c(rep(2L, 5), rep(3L, 45)), c(26:28, 30L, 31L, rep(1L, 45)))
  f <- td_flag(df)
  expect_identical(nrow(f), 1L)
  expect_identical(f$severity, "MAJOR")
  expect_identical(f$column, "YEAR/MONTH/DAY")
  expect_identical(f$description, paste(
    "4.0% of TIMESERIES rows (2 of 50) have invalid YEAR+MONTH+DAY components and will be dropped during",
    "assembly. 2 rows have a day that does not exist in its month (for example 30 February 2023 and 31 February 2023)."))
  # No empty "Per-column:" phrase, as no column is wrong on its own.
  expect_false(grepl("Per-column", f$description, fixed = TRUE))
})

test_that("the same file without a day that does not exist gives no finding", {
  # 29 February 2024 exists; 28 February 2023 too.
  df <- td_rows(c(2L, 2L, 3L), c(28L, 29L, 1L), year = c(2023L, 2024L, 2024L))
  expect_identical(nrow(td_flag(df)), 0L)
  df2 <- td_rows(c(2L, 2L), c(28L, 29L), year = c(2023L, 2023L))
  expect_identical(td_flag(df2)$description, paste(
    "Only 1 of 2 TIMESERIES rows (50.0%) have usable YEAR+MONTH+DAY components; threshold for submission is",
    "90%. 1 row has a day that does not exist in its month (for example 29 February 2023)."))
})

test_that("below 90% usable it is Critical, as for any other unusable date", {
  df <- td_rows(c(rep(2L, 10), rep(3L, 40)), c(rep(30L, 6), 1:4, rep(1L, 40)))
  f <- td_flag(df)
  expect_identical(f$severity, "CRITICAL")
  expect_identical(f$description, paste(
    "Only 44 of 50 TIMESERIES rows (88.0%) have usable YEAR+MONTH+DAY components; threshold for",
    "submission is 90%. 6 rows have a day that does not exist in its month (for example 30 February 2023)."))
})

test_that("a day that does not exist beside another unusable component says both", {
  df <- td_rows(c(2L, 13L, rep(3L, 48)), c(30L, 1L, rep(1L, 48)))
  f <- td_flag(df)
  expect_identical(f$severity, "MAJOR")
  expect_match(f$description, "Per-column: MONTH 1 invalid (sample: 13). 1 row has a day that does not exist in its month (for example 30 February 2023).",
               fixed = TRUE)
  expect_match(f$description, "(2 of 50)", fixed = TRUE)
})

test_that("the review workbook's samples show such a day, with its reason", {
  ts <- data.frame(RAW_DATA_IDENTIFIER = "R1", YEAR = 2023L, MONTH = c(2L, 3L, 4L, 13L),
                   DAY = c(30L, 1L, 31L, 5L), TIME = "12:00:00", stringsAsFactors = FALSE)
  cols <- .resolve_ts_columns(ts)
  s <- .date_usability_issue_examples(ts, cols)
  expect_identical(s$`Sheet row`, c(1L, 3L, 4L))
  expect_identical(s$`Why this row`[1:2], c("30 February 2023 is not a day that exists",
                                            "31 April 2023 is not a day that exists"))
  expect_match(s$`Why this row`[3], "MONTH=13 outside wide range", fixed = TRUE)
  expect_identical(attr(s, "total_bad"), 3L)
  # A file in which every day exists has no sample.
  expect_null(.date_usability_issue_examples(ts[2, ], cols))
})

# ---- the TIME step notes what it read -------------------------------------------------------

tt_df <- function(tm) data.frame(Raw_data_identifier = "R1", Year = 2023L, Month = 6L, Day = 1L,
                                 Time = tm, T1 = seq_along(tm) / 2, stringsAsFactors = FALSE)

test_that("canonicalise_time_sheet notes how many TIME cells it read and which it could not", {
  .time_read_reset()
  withr::defer(.time_read_reset())
  df <- tt_df(c("08:00", "8h30", "noon", NA, "25:99", "12:00", "8h30", ""))
  r <- canonicalise_time_sheet(df, sheet = "Data", identifier = "DS")
  note <- .time_read_take()
  rd <- note$readability$DS$Data
  # 2 read (08:00, 12:00), 4 cells could not be read; the blank and the NA are not cells written.
  expect_identical(rd$n_total, 6L)
  expect_identical(rd$n_unreadable, 4L)
  expect_identical(rd$sample, c("8h30", "noon", "25:99"))
  expect_identical(note$unreadable$DS$Data, list(n_rows = 8L, idx = c(2L, 3L, 5L, 7L)))
  # The cleaned column is what it always was: the times it could not read are blank.
  expect_identical(is.na(r$df$Time), c(FALSE, TRUE, TRUE, TRUE, TRUE, FALSE, TRUE, TRUE))
  # Nothing unreadable: a note of the counts and no rows.
  r2 <- canonicalise_time_sheet(tt_df(c("08:00", "09:00")), sheet = "Data", identifier = "DS")
  n2 <- .time_read_take()
  expect_identical(n2$readability$DS$Data$n_unreadable, 0L)
  expect_null(n2$unreadable$DS)
  # No identifier: no note. The collector is empty after it is taken.
  canonicalise_time_sheet(df, sheet = "Data")
  expect_length(.time_read_take()$readability, 0L)
})

# ---- TS_TIME_UNPARSEABLE: the tiers on the TIME as submitted ---------------------------------

# The note a dataset's TIME step leaves for one sheet, in the shape validate_timeseries reads it.
tt_note <- function(n_total, n_unreadable, sample = c("8h30", "noon"), sheet = "A")
  stats::setNames(list(list(n_total = n_total, n_unreadable = n_unreadable, sample = sample)), sheet)
tt_flag <- function(note, df = tt_df(rep("08:00:00", 4)), unread_severity = NULL)
  suppressMessages(validate_timeseries(list(A = df), "D", time_readability = note,
                                       unread_severity = unread_severity))$flags |>
  (\(f) f[f$flag == "TS_TIME_UNPARSEABLE", , drop = FALSE])()

test_that("below 50% readable is Critical, below 90% Major, 90% or more with any unreadable value Minor", {
  expect_identical(tt_flag(tt_note(1000L, 501L))$severity, "CRITICAL")   # 49.9% readable
  expect_identical(tt_flag(tt_note(1000L, 500L))$severity, "MAJOR")      # 50.0% readable
  expect_identical(tt_flag(tt_note(1000L, 101L))$severity, "MAJOR")      # 89.9% readable
  expect_identical(tt_flag(tt_note(1000L, 100L))$severity, "MINOR")      # 90.0% readable
  expect_identical(tt_flag(tt_note(1000L, 1L))$severity, "MINOR")        # 99.9% readable
  expect_identical(nrow(tt_flag(tt_note(1000L, 0L))), 0L)                # all readable
  # 51% and 89% are Major.
  expect_identical(tt_flag(tt_note(100L, 49L))$severity, "MAJOR")
  expect_identical(tt_flag(tt_note(100L, 11L))$severity, "MAJOR")
})

test_that("the finding counts the TIME as submitted, lists the unreadable values, and names the column", {
  f <- tt_flag(tt_note(2000L, 30L, sample = c("8h30", "noon", "25:99")))
  expect_identical(f$severity, "MINOR")
  expect_identical(f$column, "TIME")
  expect_identical(f$description, paste(
    "30 of 2000 TIME values (1.5%) could not be parsed to HH:MM:SS. A wide range of input formats is",
    "accepted (HH:MM, HH:MM:SS, HH.MM.SS, decimal-hour numerics, Excel time cells), but the values in this",
    "submission don't match any of them. Example unparseable value(s): '8h30', 'noon', '25:99'."))
  # The cleaned column (all readable) does not hide them.
  expect_true(all(!is.na(tt_df(rep("08:00:00", 4))$Time)))
})

test_that("sheets are pooled, and a sheet with no note is read from its own column", {
  a <- tt_df(rep("08:00:00", 4))
  b <- tt_df(c("08:00:00", "8h30", "09:00:00", "10:00:00"))   # no note: read as it is, 3 of 4 readable
  note <- stats::setNames(list(list(n_total = 96L, n_unreadable = 0L, sample = character(0))), "A")
  f <- suppressMessages(validate_timeseries(list(A = a, B = b), "D", time_readability = note))$flags
  f <- f[f$flag == "TS_TIME_UNPARSEABLE", ]
  expect_identical(nrow(f), 1L)
  # 96 + 4 cells, 1 unreadable: 99% readable.
  expect_identical(f$severity, "MINOR")
  expect_match(f$description, "^1 of 100 TIME values \\(1.0%\\)")
  expect_match(f$description, "Example unparseable value(s): '8h30'.", fixed = TRUE)
})

test_that("called with no note it behaves as before, on the column it is given", {
  f <- suppressMessages(validate_timeseries(list(A = tt_df(c("8h30", "25:99", "noon", "12:00"))), "D"))$flags
  expect_identical(f$severity[f$flag == "TS_TIME_UNPARSEABLE"], "CRITICAL")
  g <- suppressMessages(validate_timeseries(list(A = tt_df(c(rep("08:00", 9), "noon"))), "D"))$flags
  expect_identical(g$severity[g$flag == "TS_TIME_UNPARSEABLE"], "MINOR")
})

test_that("it is never lower than the severity TS_TIME_NOT_DISTINCT would have given the rows (option C)", {
  # 99.9% readable is a Minor on the share alone; the floor lifts it.
  one <- tt_note(1000L, 1L)
  expect_identical(tt_flag(one, unread_severity = NULL)$severity, "MINOR")
  expect_identical(tt_flag(one, unread_severity = NA_character_)$severity, "MINOR")
  expect_identical(tt_flag(one, unread_severity = "MAJOR")$severity, "MAJOR")
  expect_identical(tt_flag(one, unread_severity = "CRITICAL")$severity, "CRITICAL")
  # 60% readable is a Major on the share: lifted by a Critical floor, kept against a Major or no floor.
  most <- tt_note(1000L, 400L)
  expect_identical(tt_flag(most)$severity, "MAJOR")
  expect_identical(tt_flag(most, unread_severity = "MAJOR")$severity, "MAJOR")
  expect_identical(tt_flag(most, unread_severity = "CRITICAL")$severity, "CRITICAL")
  # 45% readable is a Critical on the share: a lower floor never lowers it.
  half <- tt_note(1000L, 550L)
  expect_identical(tt_flag(half, unread_severity = "MAJOR")$severity, "CRITICAL")
  # No unreadable value, no finding, whatever the floor says.
  expect_identical(nrow(tt_flag(tt_note(1000L, 0L), unread_severity = "CRITICAL")), 0L)
  # The wording of the finding does not change with the floor.
  expect_identical(tt_flag(one, unread_severity = "CRITICAL")$description, tt_flag(one)$description)
})

test_that("the batch hands each dataset its own floor", {
  norm <- list(Lifted = list(A = tt_df(rep("08:00:00", 4))), Plain = list(A = tt_df(rep("08:00:00", 4))))
  note <- list(Lifted = tt_note(1000L, 1L), Plain = tt_note(1000L, 1L))
  r <- suppressMessages(validate_timeseries_batch(norm, verbose = FALSE, time_readability = note,
                                                  unread_severity = c(Lifted = "CRITICAL", Plain = NA_character_)))
  sev <- function(id) r[[id]]$flags$severity[r[[id]]$flags$flag == "TS_TIME_UNPARSEABLE"]
  expect_identical(sev("Lifted"), "CRITICAL")
  expect_identical(sev("Plain"), "MINOR")
  # A dataset the vector does not name keeps its share tier.
  r2 <- suppressMessages(validate_timeseries_batch(norm, verbose = FALSE, time_readability = note,
                                                   unread_severity = c(Lifted = "CRITICAL")))
  expect_identical(r2$Plain$flags$severity[r2$Plain$flags$flag == "TS_TIME_UNPARSEABLE"], "MINOR")
})

test_that("the glossary says the tiers", {
  g <- .FLAG_GLOSSARY$TS_TIME_UNPARSEABLE
  expect_identical(g$severity, "CRITICAL/MAJOR/MINOR")
  # The last two sentences, word for word.
  expect_true(endsWith(g$description, paste(
    "Below 50% readable it is Critical, below 90% Major, and otherwise Minor.",
    "It is more serious when an unreadable time means that two measurements of one sensor on the",
    "same day cannot be told apart: then it is at least Major, and Critical if that happens to more",
    "than 1% of all measurements, or to more than 5% of one sensor's.")))
  expect_false(grepl("always Critical|treated as Critical", g$description))
  expect_identical(mdb_flag_glossary()$Severity[mdb_flag_glossary()[["Flag code"]] == "TS_TIME_UNPARSEABLE"],
                   "CRITICAL/MAJOR/MINOR")
})

# ---- no double count under TS_TIME_NOT_DISTINCT ------------------------------------------------

# A sensor read every hour for 20 days (24 readings a day), `bad` of whose TIME cells are unreadable
# text and `blank` of them empty.
tn_sheet <- function(bad = integer(0), blank = integer(0), n = 480L) {
  t <- as.POSIXct("2023-06-01", tz = "UTC") + (seq_len(n) - 1L) * 3600
  tm <- format(t, "%H:%M:%S"); tm[bad] <- "8h30"; tm[blank] <- NA
  data.frame(Raw_data_identifier = "R1", Year = as.integer(format(t, "%Y")),
             Month = as.integer(format(t, "%m")), Day = as.integer(format(t, "%d")),
             `Time (24H)` = tm, clim_ts_values = round(12 + 6 * sin(seq_len(n) / 9), 2),
             check.names = FALSE, stringsAsFactors = FALSE)
}
# The same for a sensor read once a day at 08:00 for `n` days: no day has a second measurement.
td_sheet <- function(bad = integer(0), n = 120L) {
  t <- as.POSIXct("2023-01-01", tz = "UTC") + (seq_len(n) - 1L) * 86400
  tm <- rep("08:00:00", n); tm[bad] <- "8h30"
  data.frame(Raw_data_identifier = "R1", Year = as.integer(format(t, "%Y")),
             Month = as.integer(format(t, "%m")), Day = as.integer(format(t, "%d")),
             `Time (24H)` = tm, clim_ts_values = round(12 + 6 * sin(seq_len(n) / 9), 2),
             check.names = FALSE, stringsAsFactors = FALSE)
}
# The TIME step and the cadence probe over one sheet, as phase_clean runs them.
tn_probe <- function(df) {
  .time_read_reset()
  withr::defer(.time_read_reset())
  norm <- list(DS = list(Data = df))
  norm <- canonicalise_time_batch(norm)
  note <- .time_read_take()
  list(note = note,
       with = cadence_probe_batch(norm, verbose = FALSE, unreadable = note$unreadable)$DS,
       without = cadence_probe_batch(norm, verbose = FALSE)$DS)
}

test_that("rows the TIME step emptied are not 'time of day missing', but are still set aside as time artifacts", {
  bad <- c(5L, 100L, 250L, 400L)
  p <- tn_probe(tn_sheet(bad = bad))
  expect_identical(p$note$readability$DS$Data$n_unreadable, 4L)
  # Counted under TS_TIME_NOT_DISTINCT when the probe is not told which rows the
  # TIME step emptied: 4 rows of the sensor are blank on days with 24 readings.
  expect_true("TS_TIME_NOT_DISTINCT" %in% p$without$flags$flag)
  expect_identical(p$without$rdi_stats$n_artifact_rows, 4L)
  # Told, it does not report them under TS_TIME_NOT_DISTINCT ...
  expect_false("TS_TIME_NOT_DISTINCT" %in% p$with$flags$flag)
  expect_identical(nrow(p$with$time_kinds), 0L)
  expect_identical(p$with$rdi_stats$n_reported_rows, 0L)
  # ... yet the conflict step still sets them aside as it did.
  expect_identical(p$with$rdi_stats$n_artifact_rows, 4L)
  expect_true(p$with$rdi_stats$is_time_artifact)
})

test_that("a TIME that is really blank is still 'time of day missing', beside the unreadable ones", {
  p <- tn_probe(tn_sheet(bad = c(5L, 100L), blank = c(250L, 251L, 400L)))
  fl <- p$with$flags[p$with$flags$flag == "TS_TIME_NOT_DISTINCT", ]
  expect_identical(nrow(fl), 1L)
  expect_identical(p$with$rdi_stats$n_reported_rows, 3L)
  expect_identical(p$with$rdi_stats$n_artifact_rows, 5L)
  expect_identical(p$with$time_kinds$n, 3L)
  expect_match(fl$description, "About 3 of the dataset's 480 measurements are affected", fixed = TRUE)
})

test_that("the probe gives the severity TS_TIME_NOT_DISTINCT would have given the rows, by the same tiers", {
  # 480 measurements of one sensor, 24 a day: 1% of the dataset is 4.8 rows. Up to 4 rows is a
  # Major, 5 and more a Critical (and a sensor is the whole dataset here, so the 5% gate is far off).
  for (k in c(1L, 4L, 5L, 12L, 40L)) {
    bad <- seq(7L, by = 11L, length.out = k)
    p <- tn_probe(tn_sheet(bad = bad))
    expect_identical(p$with$rdi_stats$n_unread_rows, k)
    tnd <- p$without$flags$severity[p$without$flags$flag == "TS_TIME_NOT_DISTINCT"]
    expect_identical(p$with$unread_severity, tnd)            # the finding, had it counted them
    expect_identical(p$with$unread_severity, if (k >= 5L) "CRITICAL" else "MAJOR")
  }
  # The tiers are one function, used by the finding.
  expect_identical(.cad_tnd_tier(0.01, 0.05), "MAJOR")
  expect_identical(.cad_tnd_tier(0.0101, 0.05), "CRITICAL")
  expect_identical(.cad_tnd_tier(0.001, c(0.02, 0.0501)), "CRITICAL")
  expect_identical(.cad_tnd_tier(0.001, c(0.02, 0.05)), "MAJOR")
})

test_that("no unreadable times on a day with other measurements, no floor", {
  # Nothing unreadable.
  expect_true(is.na(tn_probe(tn_sheet())$with$unread_severity))
  # Really blank times are not unreadable ones: they are 'time of day missing', as ever.
  expect_true(is.na(tn_probe(tn_sheet(blank = c(5L, 100L, 250L)))$with$unread_severity))
  # One measurement a day: an unreadable time is told apart by its day, so nothing to lift.
  p <- tn_probe(td_sheet(bad = c(5L, 40L, 90L)))
  expect_identical(p$note$readability$DS$Data$n_unreadable, 3L)
  expect_true(is.na(p$with$unread_severity))
  expect_identical(p$with$rdi_stats$n_unread_rows, 0L)
  expect_false("TS_TIME_NOT_DISTINCT" %in% p$without$flags$flag)
  # The probe not told what the TIME step emptied has nothing to report.
  expect_true(is.na(p$without$unread_severity))
  # A sheet the probe skips still gives the field.
  expect_true(is.na(cadence_probe_dataset(list(Metadata = data.frame(a = 1)), "x")$unread_severity))
})

test_that("a note that no longer fits the sheet is ignored, and the rows count as before", {
  p <- tn_probe(tn_sheet(bad = c(5L, 100L)))
  stale <- p$note$unreadable
  stale$DS$Data$n_rows <- 479L
  r <- cadence_probe_batch(list(DS = list(Data = tn_sheet(blank = c(5L, 100L)))),
                           verbose = FALSE, unreadable = stale)$DS
  expect_identical(r$rdi_stats$n_reported_rows, 2L)
})

# ---- end to end -----------------------------------------------------------------------------------

te_check <- function(df) {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  .wb(dir, id = "Demo", set = list(`Raw time series data` = df))
  out <- withr::local_tempdir(.local_envir = parent.frame())
  st <- suppressWarnings(suppressMessages(run_pipeline(mdb_config(dir, out, validate_only = TRUE))))
  tb <- build_error_table(st$batch_tr$report[["Demo"]])
  list(state = st, verdict = unname(st$verdicts[["Demo"]]), table = tb)
}
te_sheet <- function(...) {
  x <- tn_sheet(..., n = 960L)
  x$Raw_data_identifier <- "DemoPlot1_Temperature"
  x
}
te_sev <- function(r, code) r$table$Severity[r$table$Flag == code]

test_that("through the pipeline: Minor, Major and Critical on the TIME as written, and the rows are not double counted", {
  skip_on_cran()
  skip_if_not_installed("openxlsx")
  base <- te_check(te_sheet())
  expect_false("TS_TIME_UNPARSEABLE" %in% base$table$Flag)
  # 99% readable, on days where the sensor has 23 other measurements: Critical,
  # whatever the share says, because the severity is the higher of the share
  # tier and the severity TS_TIME_NOT_DISTINCT would have given these rows. 10
  # of 960 rows is 1.04%, over the 1% TS_TIME_NOT_DISTINCT allows a dataset, so
  # that check would have made them Critical too, and the verdict is FAIL either
  # way. They are not also counted as "time of day missing".
  lifted <- te_check(te_sheet(bad = seq(10L, 960L, by = 100L)))
  expect_identical(te_sev(lifted, "TS_TIME_UNPARSEABLE"), "Critical")
  expect_identical(lifted$verdict, "FAIL")
  expect_false("TS_TIME_NOT_DISTINCT" %in% lifted$table$Flag)
  expect_match(lifted$table$Issue[lifted$table$Flag == "TS_TIME_UNPARSEABLE"],
               "Example unparseable value(s): '8h30'.", fixed = TRUE)
  # 2 of 960 rows: a Major there, so a Major here (99.8% readable is a Minor on the share
  # alone), and no Critical, so no change from the base verdict.
  few <- te_check(te_sheet(bad = c(10L, 500L)))
  expect_identical(te_sev(few, "TS_TIME_UNPARSEABLE"), "Major")
  expect_identical(few$verdict, base$verdict)
  # The same rows really blank are "time of day missing" as ever, and no unreadable-time finding.
  blank <- te_check(te_sheet(blank = seq(10L, 960L, by = 100L)))
  expect_false("TS_TIME_UNPARSEABLE" %in% blank$table$Flag)
  expect_true("TS_TIME_NOT_DISTINCT" %in% blank$table$Flag)
  # 55% unreadable (45% readable): Critical on the share as well.
  crit <- te_check(te_sheet(bad = 1:528))
  expect_identical(te_sev(crit, "TS_TIME_UNPARSEABLE"), "Critical")
  expect_identical(crit$verdict, "FAIL")
  expect_false("TS_TIME_NOT_DISTINCT" %in% crit$table$Flag)
})

test_that("through the pipeline: one measurement a day stays on the share tiers", {
  skip_on_cran()
  skip_if_not_installed("openxlsx")
  tdd <- function(...) { x <- td_sheet(...); x$Raw_data_identifier <- "DemoPlot1_Temperature"; x }
  base <- te_check(tdd())
  expect_false("TS_TIME_UNPARSEABLE" %in% base$table$Flag)
  # 3 of 120 unreadable (97.5% readable): no other measurement on their days to confuse them with.
  minor <- te_check(tdd(bad = c(5L, 40L, 90L)))
  expect_identical(te_sev(minor, "TS_TIME_UNPARSEABLE"), "Minor")
  expect_identical(minor$verdict, base$verdict)
  expect_false("TS_TIME_NOT_DISTINCT" %in% minor$table$Flag)
  # 40% unreadable (60% readable): Major. 55% unreadable (45% readable): Critical.
  major <- te_check(tdd(bad = 1:48))
  expect_identical(te_sev(major, "TS_TIME_UNPARSEABLE"), "Major")
  crit <- te_check(tdd(bad = 1:66))
  expect_identical(te_sev(crit, "TS_TIME_UNPARSEABLE"), "Critical")
  expect_identical(crit$verdict, "FAIL")
})

test_that("through the pipeline: a 30 February is a Major finding and changes no verdict", {
  skip_on_cran()
  skip_if_not_installed("openxlsx")
  ts <- te_sheet()
  base <- te_check(ts)
  expect_false("TS_DATE_USABILITY" %in% base$table$Flag)
  ts$Month[c(5L, 400L, 800L)] <- 2L; ts$Day[c(5L, 400L, 800L)] <- 30L
  r <- te_check(ts)
  expect_identical(te_sev(r, "TS_DATE_USABILITY"), "Major")
  expect_match(r$table$Issue[r$table$Flag == "TS_DATE_USABILITY"],
               "3 rows have a day that does not exist in its month (for example 30 February", fixed = TRUE)
  expect_identical(r$verdict, base$verdict)
})
