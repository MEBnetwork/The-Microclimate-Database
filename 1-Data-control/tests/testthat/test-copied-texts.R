# The texts of the copied findings (TS_DUPLICATE_SERIES and
# TS_DUPLICATE_TIMEFRAME). The shapes of several timeframes, the confirmed
# pair's mark and the Critical TS_DUPLICATE_TIMEFRAME_NOT_RUN are in
# test-duplicate-timeframe.R, test-dup-series-marks.R and
# test-dup-series-when.R; this file holds the cases that cut across both
# findings: a file with dates only, a sensor entered twice, two columns of one
# identifier, the checklist line, and the voice of every text.

cx_ts <- function(series, start = as.POSIXct("2021-11-04", tz = "UTC"), step = 900, time = TRUE) {
  x <- do.call(rbind, lapply(names(series), function(id) {
    v <- series[[id]]; t <- start + (seq_along(v) - 1L) * step
    data.frame(Raw_data_identifier = id, Year = as.integer(format(t, "%Y")),
               Month = as.integer(format(t, "%m")), Day = as.integer(format(t, "%d")),
               `Time (24H)` = format(t, "%H:%M:%S"), clim_ts_values = v,
               check.names = FALSE, stringsAsFactors = FALSE)
  }))
  if (!time) x[["Time (24H)"]] <- NULL
  x
}
cx_wave <- function(n, shift = 0) round(10 + 5 * sin((seq_len(n) + shift) / 20), 4)
cx_md <- function(ids, logger = ids, height = 100)
  data.frame(meta_id = seq_along(ids), Raw_data_identifier = ids, Logger_code = logger,
             Microclimate_measurement = "TEMPERATURE", Sensor_height = height,
             stringsAsFactors = FALSE)
cx_find <- function(series, md = cx_md(names(series)), ..., not_copies = NULL)
  .dup_series_findings(list(Metadata = md, Timeseries = cx_ts(series, ...)),
                       not_copies = not_copies, timeframe = TRUE)
cx_lines <- function(f, code) strsplit(f$flags$description[f$flags$flag == code], "\n", fixed = TRUE)[[1]]

test_that("a file with dates only: 'on the same days', the note and '(date only)' in every text", {
  n <- 400L; a <- cx_wave(n); c3 <- cx_wave(n, 40)
  d <- cx_wave(n, 90); d[101:330] <- c3[101:330]
  f <- cx_find(list(A = a, B = a, C = c3, D = d), step = 86400, time = FALSE)
  # The copied series: "on the same days", with the note after the days.
  expect_identical(f$flags$flag, c("TS_DUPLICATE_SERIES", "TS_DUPLICATE_TIMEFRAME"))
  s <- cx_lines(f, "TS_DUPLICATE_SERIES")
  expect_identical(s[length(s) - 1L], paste(
    "• A (Temperature, +100 cm) and B (Temperature, +100 cm): 400 measurements on the same days,",
    "all of them the same in both sensors, from 4 November 2021 to 8 December 2022 (your file gives",
    "dates only, no time of day). These are all the measurements of both sensors."))
  # 995 of them the same: the same bullet, with the count.
  g <- cx_wave(1000); h <- g; h[c(10, 300, 500, 800, 990)] <- h[c(10, 300, 500, 800, 990)] + 1
  fg <- cx_find(list(A = g, B = h), step = 86400, time = FALSE)
  expect_match(cx_lines(fg, "TS_DUPLICATE_SERIES")[2],
               ": 1,000 measurements on the same days, 995 of them the same in both sensors, from ",
               fixed = TRUE)
  # The copied timeframe: the note in the bullet and the mark, "(date only)" on the sheet.
  tl <- cx_lines(f, "TS_DUPLICATE_TIMEFRAME")
  expect_match(tl[2], paste("^• C \\(Temperature, \\+100 cm\\) and D \\(Temperature, \\+100 cm\\): 230",
                            "consecutive measurements, all of them the same in both sensors, from 12",
                            "February 2022 to 29 September 2022 \\(your file gives dates only, no time",
                            "of day\\)\\. These are 58% of the 400 measurements of each sensor\\.$"))
  tm <- f$marks[f$marks$flag_code == "TS_DUPLICATE_TIMEFRAME", ]
  expect_match(tm$text[1], paste("from 12 February 2022 to 29 September 2022 \\(230 consecutive",
                                 "measurements; your file gives dates only, no time of day\\); at their"))
  expect_true(all(grepl("(date only)", f$table$From, fixed = TRUE)))
  expect_true(all(grepl("(date only)", f$table$To, fixed = TRUE)))
  expect_identical(f$table$From[f$table$Pair == 2L], rep("2022-02-12 (date only)", 2L))
  # One day without a time of day: the day, then the note.
  expect_identical(.dup_when_phrase(as.Date("2024-07-31"), NA_real_, as.Date("2024-07-31"), NA_real_),
                   " on 31 July 2024 (your file gives dates only, no time of day)")
  # A file with a time of day says "at the same times" and shows the time.
  ft <- cx_find(list(A = a, B = a))
  expect_match(cx_lines(ft, "TS_DUPLICATE_SERIES")[2], ": 400 measurements at the same times, all of them",
               fixed = TRUE)
  expect_identical(ft$table$From, rep("2021-11-04 00:00", 2L))
})

test_that("a sensor entered twice: the Raw_data_identifier and meta_id, and the one line of advice", {
  a <- cx_wave(500); b <- cx_wave(500, 9)
  # A and C: Metadata the same apart from the Raw_data_identifier and meta_id.
  md <- cx_md(c("A", "B", "C"), logger = c("L1", "L2", "L1"))
  f <- cx_find(list(A = a, B = b, C = a), md = md)
  d <- cx_lines(f, "TS_DUPLICATE_SERIES")
  expect_identical(d[1], paste(
    "Two sensors have the same measurements: exactly the same value at 99% or more of the times",
    "they both have a measurement. Two separate sensors almost never do that. We suspect that one",
    "sensor was entered twice, under two Raw_data_identifiers whose Metadata rows are the same apart",
    "from the Raw_data_identifier and meta_id:"))
  expect_identical(f$flags$suggestion, paste(
    paste("The same sensor appears to have been entered twice: the two Metadata rows are the same apart",
          "from the Raw_data_identifier and meta_id, and so are the measurements. Please keep one of the",
          "two Raw_data_identifiers, for example the one your original data file uses, and remove the",
          "measurements and the Metadata row of the other."),
    paste("If both sensors really recorded these values, please say so for that pair on the Review tab:",
          "the finding then becomes Major and no longer blocks the submission."), sep = "\n"))
  # No contact line: one sensor entered twice has no "which of the two recorded it" to find
  # out, and keeping either identifier is fine.
  expect_false(grepl("please contact the MDB team", f$flags$suggestion, fixed = TRUE))
  # Several pairs entered twice: "in each pair", the same words.
  md2 <- cx_md(c("A", "B", "C", "D"), logger = c("L1", "L2", "L1", "L2"))
  f2 <- cx_find(list(A = a, B = b, C = a, D = b), md = md2)
  expect_identical(cx_lines(f2, "TS_DUPLICATE_SERIES")[1], paste(
    "2 pairs of sensors have the same measurements: in each pair, exactly the same value at 99% or",
    "more of the times the two both have a measurement. Two separate sensors almost never do that. We",
    "suspect that, in each pair, one sensor was entered twice, under two Raw_data_identifiers whose",
    "Metadata rows are the same apart from the Raw_data_identifier and meta_id:"))
  # Beside a copy: "in some pairs ...; in others ... apart from the Raw_data_identifier and meta_id".
  md3 <- cx_md(c("A", "B", "C", "D"), logger = c("L1", "L2", "L1", "L4"))
  f3 <- cx_find(list(A = a, B = b, C = a, D = b), md = md3)
  expect_match(cx_lines(f3, "TS_DUPLICATE_SERIES")[1],
               "in others one sensor was entered twice, under two Raw_data_identifiers whose Metadata rows are the same apart from the Raw_data_identifier and meta_id:$",
               fixed = FALSE)
})

test_that("two columns of one identifier: its own label, the columns named above, in both findings", {
  n <- 700L
  w <- cx_ts(list(Plot1 = cx_wave(n, 1)))
  names(w)[names(w) == "clim_ts_values"] <- "T1"
  w$T2 <- w$T1; w$T3 <- cx_wave(n, 3); w$T4 <- cx_wave(n, 5); w$T4[301:560] <- w$T3[301:560]
  md <- data.frame(meta_id = 1:4, Raw_data_identifier = "Plot1", Logger_code = "Plot1",
                   Sensor_code = c("T1", "T2", "T3", "T4"), Microclimate_measurement = "TEMPERATURE",
                   Sensor_height = c(-6, 2, 15, 40), stringsAsFactors = FALSE)
  f <- .dup_series_findings(list(Metadata = md, Timeseries = w), timeframe = TRUE)
  expect_identical(f$flags$flag, c("TS_DUPLICATE_SERIES", "TS_DUPLICATE_TIMEFRAME"))
  where <- paste("These measurements are on the time series sheet, in the columns named above; each",
                 "sensor is described on its Metadata row.")
  for (code in f$flags$flag) {
    l <- cx_lines(f, code)
    expect_identical(l[length(l)], where)
  }
  # The copied series' advice keeps its label when it is the only kind.
  expect_identical(strsplit(f$flags$suggestion[1], "\n", fixed = TRUE)[[1]][1], paste(
    "Two columns of one identifier: please find out which of the two columns holds its own sensor's",
    "measurements, for example by comparing them with the original data file of the logger. In the",
    "other column, replace the copied measurements with that column's own measurements for those",
    "times. If that column's own measurements are unavailable, remove only the copied measurements",
    "from that column; if the column then has no measurements left at all, remove its Metadata row",
    "as well."))
  # The copied timeframe's: the sentence for columns.
  expect_match(cx_lines(f, "TS_DUPLICATE_TIMEFRAME")[1],
               paste("We suspect that part of the measurements of one column was copied into another",
                     "column of the same Raw_data_identifier, but we cannot be certain."), fixed = TRUE)
  expect_identical(f$flags$suggestion[2], .TIMEFRAME_FIX_COLS)
  # The glossary says where, for both codes.
  for (code in c("TS_DUPLICATE_SERIES", "TS_DUPLICATE_TIMEFRAME"))
    expect_match(unname(.FLAG_LOCATIONS[[code]]), "the measurements of two Raw_data_identifiers, or of two columns of one;",
                 fixed = TRUE)
})

test_that("the checklist line of the Review tab asks what the card asks", {
  expect_identical(.app_q_title_dup_series(1L),
                   "Tell us whether both sensors with the same measurements really recorded them")
  expect_identical(.app_q_title_dup_series(2L),
                   "Tell us, for each pair of sensors with the same measurements, whether both sensors really recorded them")
  expect_identical(.app_q_title_dup_series(380L), .app_q_title_dup_series(2L))
  # Like the other checklist lines, it does not start with "Please".
  expect_false(startsWith(.app_q_title_dup_series(1L), "Please"))
})

test_that("a pair answered 'both recorded it' carries the answer in its mark, 995 of 1,000 too", {
  a <- cx_wave(1000); b <- a; b[c(100, 400, 700, 800, 900)] <- b[c(100, 400, 700, 800, 900)] + 1
  f <- cx_find(list(A = a, B = b), not_copies = "A|B")
  expect_identical(f$marks$severity, c("MAJOR", "MAJOR"))
  expect_identical(f$marks$text[1], paste(
    "On the time series sheet, 'A' has the same value as 'B' at 995 of the 1,000 times they both have a",
    "measurement, from 4 November 2021 at 00:00 to 14 November 2021 at 09:45; you confirmed on the Review",
    "tab that both sensors really recorded these values."))
  # The Critical pair has no answer in its mark.
  g <- cx_find(list(A = a, B = b))
  expect_false(grepl("you confirmed", g$marks$text[1], fixed = TRUE))
  # The Major finding says please correct.
  expect_match(f$flags$suggestion, "please correct your file and upload it again.$")
})

test_that("a pair with more than three timeframes leaves 'between' out when no day is known", {
  q <- data.frame(first = as.Date(rep(NA, 5)), first_sec = NA_real_, last = as.Date(rep(NA, 5)),
                  last_sec = NA_real_, run = rep(200L, 5), n_a = 2000L, n_b = 2000L)
  b <- .timeframe_pair_bullets(q, rep(1L, 5), rep("A (x)", 5), rep("B (y)", 5), rep("A", 5), rep("B", 5))
  expect_identical(b, paste(
    "A (x) and B (y): 5 timeframes, each of 200 or more consecutive measurements that are the same in",
    "both sensors; together 50% of the measurements of each sensor. Each timeframe is listed on the",
    "Identical measurements sheet of the review workbook."))
  m <- .dup_timeframe_marks(rep("A", 5), rep("B", 5), rep("A", 5), rep("B", 5), rep(FALSE, 5), rep(200L, 5),
                            q$first, q$first_sec, q$last, q$last_sec, pid = rep(1L, 5))
  expect_identical(m$text[1], paste(
    "On the time series sheet, 'A' has the same value as 'B' in 5 timeframes (1,000",
    "measurements in all); at their other shared times, their values differ. Each timeframe is listed on",
    "the Identical measurements sheet."))
  expect_identical(m$rdi, c("A", "B"))
  # Two pairs in one table, only the second with more than three: its marks keep their place.
  q2 <- data.frame(first = as.Date("2023-06-01"), first_sec = 0, last = as.Date("2023-06-03"), last_sec = 0,
                   run = 250L, n_a = 1000L, n_b = 1000L)
  q2 <- q2[c(1, rep(1, 4)), ]; q2$first <- q2$first + c(0, 10, 20, 30, 40); q2$last <- q2$last + c(0, 10, 20, 30, 40)
  m2 <- .dup_timeframe_marks(c("A", rep("C", 4)), c("B", rep("D", 4)), c("A", rep("C", 4)), c("B", rep("D", 4)),
                             rep(FALSE, 5), q2$run, q2$first, q2$first_sec, q2$last, q2$last_sec,
                             pid = c(1L, 2L, 2L, 2L, 2L))
  expect_identical(m2$rdi, c("A", "B", "C", "D"))
  expect_match(m2$text[1], "'A' has the same value as 'B' at every time they both have a measurement from 1 June 2023 at 00:00",
               fixed = TRUE)
  expect_match(m2$text[3], "'C' has the same value as 'D' in 4 timeframes between 11 June 2023 and 13 July 2023 (1,000 measurements in all)",
               fixed = TRUE)
})

test_that("every new text keeps the app's voice: no dashes, no 'readings' or 'fires', 'submission template', separators", {
  n <- 6000L; a <- cx_wave(n); b <- cx_wave(n, 9); c3 <- cx_wave(n, 25); big <- 40000L
  b[1001:1300] <- a[1001:1300]; b[3001:3300] <- a[3001:3300]; c3[2001:2300] <- a[2001:2300]
  b5 <- cx_wave(n, 9); for (s in c(501L, 1501L, 2501L, 3501L, 4501L)) b5[s + 0:209] <- a[s + 0:209]
  findings <- list(
    cx_find(list(A = a, B = b, C = c3), md = cx_md(c("A", "B", "C"), height = c(100, 15, -6))),
    cx_find(list(A = a, B = b5)),
    cx_find(list(A = a, B = a)),
    cx_find(list(A = a, B = a), not_copies = "A|B"),
    cx_find(list(A = a, B = a), md = cx_md(c("A", "B"), logger = c("L1", "L1"))),
    cx_find(list(A = cx_wave(400), B = cx_wave(400)), step = 86400, time = FALSE))
  txt <- unlist(lapply(findings, function(f)
    c(f$flags$description, f$flags$suggestion, f$marks$text, f$table$Finding, f$table$Timeframe,
      f$table$From, f$table$To, names(f$table))))
  g <- .FLAG_GLOSSARY[c("TS_DUPLICATE_SERIES", "TS_DUPLICATE_TIMEFRAME", "TS_DUPLICATE_TIMEFRAME_NOT_RUN")]
  txt <- c(txt, unlist(g), unlist(.FLAG_EXAMPLES[c("TS_DUPLICATE_SERIES", "TS_DUPLICATE_TIMEFRAME",
                                                   "TS_DUPLICATE_TIMEFRAME_NOT_RUN")]),
           unlist(.FLAG_LOCATIONS[c("TS_DUPLICATE_SERIES", "TS_DUPLICATE_TIMEFRAME",
                                    "TS_DUPLICATE_TIMEFRAME_NOT_RUN")]),
           .dup_timeframe_not_run_flag(41250L, 30000L)$description,
           .dup_timeframe_not_run_flag(41250L, 30000L)$suggestion,
           .check_not_run_flag("copied_series")$description, .check_not_run_flag("copied_series")$suggestion,
           .app_q_title_dup_series(1L), .app_q_title_dup_series(2L),
           .TIMEFRAME_FIX, .TIMEFRAME_FIX_COLS, .DUP_FIX_TWICE, .DUP_FIX_COLS, .dup_fix_contact(),
           .DUP_WHERE_COLS_ONLY,
           .timeframe_opening(1L, 1L, "all"), .timeframe_opening(1L, 4L), .timeframe_opening(3L, 5L, "some"),
           .timeframe_opening(120L, 1500L, "none"))
  # The workbook's intro, in its source (it is written into a cell, not returned).
  src <- readLines(testthat::test_path("..", "..", "R", "review_workbook.R"), warn = FALSE, encoding = "UTF-8")
  at <- grep("Each pair of sensors with identical measurements takes two rows", src, fixed = TRUE)
  skip_if(length(at) != 1L, "package source not at hand")
  txt <- c(txt, paste(src[at:(at + 8L)], collapse = " "))
  txt <- txt[!is.na(txt) & nzchar(txt)]
  expect_gt(length(txt), 60L)
  months <- paste(month.name, collapse = "|")
  for (t in txt) {
    expect_false(grepl(paste(intToUtf8(c(0x2014L, 0x2013L), multiple = TRUE), collapse = "|"), t), info = t)
    expect_false(grepl("reading|\\bfire[sd]?\\b", t, ignore.case = TRUE), info = t)
    expect_false(grepl("(?<!submission )\\btemplate", t, perl = TRUE), info = t)
    # A number of four digits or more has its separator (dates and years are not numbers here).
    plain <- gsub(paste0("(", months, ") [0-9]{4}"), "\\1", t)
    plain <- gsub("[0-9]{4}-[0-9]{2}-[0-9]{2}", "", plain)
    expect_false(grepl("(?<![0-9,.])[0-9]{4,}(?![0-9,])", plain, perl = TRUE), info = t)
  }
  # The openings for a large file keep their separators.
  expect_match(.timeframe_opening(1200L, 1500L), "1,200 pairs of sensors have exactly the same measurements, in 1,500 timeframes",
               fixed = TRUE)
})
