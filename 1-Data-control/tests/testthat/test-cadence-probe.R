# The cadence probe's findings on how often a sensor records.

test_that("without the kinds behind it, the finding leaves the advice to the glossary", {
  # The finding writes its own advice from the sensors it found. With none known
  # it writes none, and every place that shows it falls back to the glossary's.
  rs <- data.table::data.table(rdi = "S1", n_rows = 96L, n_artifact_rows = 96L,
                               is_time_artifact = TRUE,
                               artifact_type = "A2_blank_time")
  f <- mebr:::.cad_flag_time_not_distinct(rs, NULL)
  expect_identical(f$flag, "TS_TIME_NOT_DISTINCT")
  expect_true(is.na(f$suggestion))
  expect_null(mebr:::.own_fix("TS_TIME_NOT_DISTINCT", f$suggestion))
})

test_that("the advice no longer suggests cutting a series down to one reading a day", {
  # The advice is one sentence: add the real time of day. This prevents a second
  # sentence from coming back, such as "keep a single reading per day", which
  # could be read as an invitation to delete measurements until one per day is
  # left, or one saying that once-a-day data is refused, which this check never
  # sees.
  s <- mebr:::.FLAG_GLOSSARY$TS_TIME_NOT_DISTINCT$suggestion
  expect_false(grepl("keep a single reading", s, fixed = TRUE))
  expect_false(grepl("once per day", s, fixed = TRUE))
})

test_that("the probe's own advice for sparse and short series matches the glossary's", {
  # The probe writes its own advice for sparse and short series, and the
  # glossary holds a second copy. Both must be the same text, written to the
  # submitter; otherwise which one the submitter saw would depend on which copy
  # was read.
  rs <- data.table::data.table(rdi = "S1", interval_too_long = TRUE,
                               median_gap_secs = 6 * 3600,
                               series_too_short = TRUE, series_days = 12)
  f <- mebr:::.cad_flag_interval_too_long(rs)
  expect_identical(f$flag, "TS_INTERVAL_TOO_LONG")
  expect_identical(f$suggestion,
                   mebr:::.FLAG_GLOSSARY$TS_INTERVAL_TOO_LONG$suggestion)
  f <- mebr:::.cad_flag_series_too_short(rs)
  expect_identical(f$flag, "TS_SERIES_TOO_SHORT")
  expect_identical(f$suggestion,
                   mebr:::.FLAG_GLOSSARY$TS_SERIES_TOO_SHORT$suggestion)
})

test_that("measurements that cannot be put in order say how many, and why Critical or Major", {
  # The finding should say when it is Critical and when Major, and how much of
  # this dataset it touches. "measurements", not "readings".
  rs <- data.table::data.table(rdi = c("S1", "S2"), n_rows = c(1000L, 1000L),
                               n_artifact_rows = c(96L, 0L), is_time_artifact = c(TRUE, FALSE),
                               artifact_type = "A2_blank_time")
  f <- mebr:::.cad_flag_time_not_distinct(rs, NULL)
  expect_identical(f$severity, "CRITICAL")
  expect_match(f$description, "About 96 of the dataset's 2,000 measurements are affected (4.8%), and up to 9.6% of one sensor's, which is more than 1% of the dataset or 5% of a sensor, so this finding is Critical.",
               fixed = TRUE)
  rs$n_artifact_rows <- c(4L, 0L)
  f <- mebr:::.cad_flag_time_not_distinct(rs, NULL)
  expect_identical(f$severity, "MAJOR")
  expect_match(f$description, "(0.2%), and up to 0.4% of one sensor's, which is no more than 1% of the dataset and no more than 5% of any one sensor's measurements, so this finding is Major.",
               fixed = TRUE)
  expect_false(grepl("reading", f$description, fixed = TRUE))
  # Rounded toward the verdict: 99 of 10,000 is not "1.0%" beside "no more than
  # 1%", and 101 is not "1.0%" beside "more than 1%".
  rs <- data.table::data.table(rdi = paste0("S", 1:5), n_rows = 2000L,
                               n_artifact_rows = c(99L, 0L, 0L, 0L, 0L),
                               is_time_artifact = c(TRUE, FALSE, FALSE, FALSE, FALSE),
                               artifact_type = "A2_blank_time")
  f <- mebr:::.cad_flag_time_not_distinct(rs, NULL)
  expect_identical(f$severity, "MAJOR")
  expect_match(f$description, "(0.9%), and up to 4.9% of one sensor's", fixed = TRUE)
  rs$n_artifact_rows[1] <- 101L
  f <- mebr:::.cad_flag_time_not_distinct(rs, NULL)
  expect_identical(f$severity, "CRITICAL")
  expect_match(f$description, "(1.1%), and up to 5.1% of one sensor's", fixed = TRUE)
  rs$n_artifact_rows[1] <- 1L
  expect_match(mebr:::.cad_flag_time_not_distinct(rs, NULL)$description,
               "About 1 of the dataset's 10,000 measurements is affected (under 0.1%), and under 0.1% of one",
               fixed = TRUE)
  # Critical because of one sensor: the dataset share, under its own gate, is
  # not rounded up (95 of 10,000 is 0.95%, not "1.0%").
  rs$n_rows <- c(1000L, 2250L, 2250L, 2250L, 2250L); rs$n_artifact_rows[1] <- 95L
  f <- mebr:::.cad_flag_time_not_distinct(rs, NULL)
  expect_identical(f$severity, "CRITICAL")
  expect_match(f$description, "(0.9%), and up to 9.5% of one sensor's", fixed = TRUE)
  # "measurements" for "readings", and "within that day".
  expect_identical(mebr:::.FLAG_GLOSSARY$TS_TIME_NOT_DISTINCT$description, paste(
    "A sensor recorded more than one measurement on the same day, but those measurements cannot be",
    "placed in order within that day because the time of day is missing, always shown as 00:00, or",
    "unreadable. The measurements then collide on one moment. It is Critical when it affects more",
    "than 1% of the dataset's measurements, or more than 5% of one sensor's measurements, and Major",
    "below that."))
  expect_identical(mebr:::.app_finding_detail("TS_TIME_NOT_DISTINCT", f$description),
                   f$description)
})

# ---- TS_TIME_NOT_DISTINCT as the submitter reads it --------------------------
# the sensors grouped by kind in the description, one advice line per kind found
# with an example from the file, and every sensor in the app's list under the
# finding.

# Rows of a Raw time series sheet: one per measurement, the date as "Y-M-D"
# (NA for a row without Year, Month and Day).
tnd_rows <- function(rdi, date, time) {
  dd <- as.Date(date)
  data.frame(Raw_data_identifier = rdi,
             Year = as.integer(format(dd, "%Y")), Month = as.integer(format(dd, "%m")),
             Day = as.integer(format(dd, "%d")), Time = time, T1 = 1.5,
             stringsAsFactors = FALSE)
}
# A sensor recording every hour, which the finding leaves alone: 45 rows.
tnd_ok <- function() tnd_rows("OK", rep(c("2020-01-01", "2020-01-02"), c(24, 21)),
                              sprintf("%02d:00:00", c(0:23, 0:20)))
tnd_probe <- function(...)
  mebr:::cadence_probe_dataset(list(`Raw time series data` = rbind(tnd_ok(), ...)), id = "D")
tnd_flag <- function(res) res$flags[res$flags$flag == "TS_TIME_NOT_DISTINCT", , drop = FALSE]
tnd_lines <- function(x) strsplit(x, "\n", fixed = TRUE)[[1]]

test_that("one kind: its heading, the sensors as bullets, and its advice alone", {
  f <- tnd_flag(tnd_probe(tnd_rows("S1", rep(c("2020-01-01", "2020-01-02"), c(3, 2)), NA)))
  expect_identical(f$severity, "CRITICAL")
  # "within that day" and "no more than, ideally, 4 hours apart".
  expect_identical(f$description, paste(
    paste("1 sensor has more than one measurement on the same day that cannot be put in order",
          "within that day. About 5 of the dataset's 50 measurements are affected (10.0%), and up",
          "to 100.0% of one sensor's, which is more than 1% of the dataset or 5% of a sensor, so",
          "this finding is Critical. The submission template expects each measurement to have its",
          "own time of day, no more than, ideally, 4 hours apart."),
    # The heading shows for a lone kind too: the opening does not say what is wrong.
    "Time of day missing (1):",
    "• S1", sep = "\n"))
  # No opening line, no number, no prefix; the example is the day with the most.
  expect_identical(f$suggestion, paste("Add the time of day to these rows. For example, S1 has",
                                       "3 measurements on 2020-01-01 without a time of day."))
  expect_false(grepl(" Fix: ", f$description, fixed = TRUE))
})

test_that("each kind found gets its heading and a numbered advice line, in a fixed order", {
  res <- tnd_probe(
    tnd_rows("S1", rep(c("2020-01-01", "2020-01-02"), c(3, 2)), NA),
    tnd_rows("S2", rep(c("2020-02-01", "2020-02-02"), c(2, 4)), "00:00:00"),
    tnd_rows("S3", rep(NA, 4), sprintf("%02d:00:00", 1:4)),
    tnd_rows("S4", rep("2020-03-01", 2), NA))
  f <- tnd_flag(res)
  l <- tnd_lines(f$description)
  expect_match(l[1], "^4 sensors have more than one measurement on the same day")
  expect_identical(l[-1], c("Time of day missing (2):", "• S1", "• S4",
                            "Time of day always 00:00 (1):", "• S2",
                            "No date (1):", "• S3"))
  expect_identical(tnd_lines(f$suggestion), c(
    "We found three kinds of problem in your measurements:",
    paste("1. Time of day missing: add the time of day to these rows. For example, S1 has",
          "3 measurements on 2020-01-01 without a time of day."),
    paste("2. Time of day always 00:00: the times were probably lost when the file was put",
          "together; add the real times. For example, S2 has 4 measurements on 2020-02-02,",
          "all at 00:00."),
    paste("3. No date: add the date to these rows. For example, S3 has 4 measurements without",
          "a Year, Month or Day.")))
  # The app's list under the finding: every sensor, its kind, how many and when,
  # one without dates says so.
  expect_identical(mebr:::.cad_time_kind_lines(res$time_kinds), c(
    "S1: time of day missing, 5 measurements, 2020-01-01 to 2020-01-02",
    "S4: time of day missing, 2 measurements, on 2020-03-01",
    "S2: time of day always 00:00, 6 measurements, 2020-02-01 to 2020-02-02",
    "S3: no date, 4 measurements, dates unknown"))
  expect_false(any(grepl("reading", c(f$description, f$suggestion), fixed = TRUE)))
})

test_that("the example is the day with the most such measurements, the earliest of equals", {
  f <- tnd_flag(tnd_probe(
    tnd_rows("S5", c("2020-04-02", "2020-04-02", "2020-04-01", "2020-04-01"), NA)))
  expect_match(f$suggestion, "S5 has 2 measurements on 2020-04-01 without", fixed = TRUE)
  # One measurement without a time among timed ones still cannot be put in order.
  res <- tnd_probe(tnd_rows("S7", rep("2020-06-01", 3), c("01:00:00", "02:00:00", NA)))
  expect_match(tnd_flag(res)$suggestion,
               "S7 has 1 measurement on 2020-06-01 without a time of day.", fixed = TRUE)
  expect_identical(mebr:::.cad_time_kind_lines(res$time_kinds),
                   "S7: time of day missing, 1 measurement, on 2020-06-01")
})

test_that("the No date example says which parts are missing, or what is there instead", {
  # Rows can hold part of a date, or a Year, Month and Day that make no date
  # (e.g., Month 13, Day 320), where "without a Year, Month or Day" would not be
  # true.
  nd_rows <- function(rdi, y, m, d)
    data.frame(Raw_data_identifier = rdi, Year = y, Month = m, Day = d,
               Time = sprintf("%02d:00:00", seq_along(y)), T1 = 1.5, stringsAsFactors = FALSE)
  ex <- function(...) sub("^.*For example, ", "", tnd_flag(tnd_probe(...))$suggestion)
  expect_identical(ex(nd_rows("P1", rep(2020L, 3), rep(5L, 3), NA_integer_)),
                   "P1 has 3 measurements without a Day.")
  expect_identical(ex(nd_rows("P2", rep(2020L, 3), NA_integer_, NA_integer_)),
                   "P2 has 3 measurements without a Month or Day.")
  expect_identical(ex(nd_rows("F1", rep(2017L, 4), c(16L, 16L, 16L, 17L), rep(2L, 4))),
                   "F1 has 3 measurements with Year 2017, Month 16 and Day 2, which is not a date.")
  # The example follows what most of the No date rows show; on a tie, it is the
  # rows without a Year, Month or Day.
  empty <- function(rdi, n) nd_rows(rdi, rep(NA_integer_, n), NA_integer_, NA_integer_)
  expect_identical(ex(empty("E1", 2), nd_rows("F1", rep(2017L, 4), rep(16L, 4), rep(2L, 4))),
                   "F1 has 4 measurements with Year 2017, Month 16 and Day 2, which is not a date.")
  expect_identical(ex(nd_rows("F1", rep(2017L, 4), rep(16L, 4), rep(2L, 4)), empty("E1", 4)),
                   "E1 has 4 measurements without a Year, Month or Day.")
})

test_that("No date asks to correct a date that is not one, and to add one that is missing", {
  # A Year, Month and Day that make no date (e.g., Month 17) are corrected, not
  # added; an empty Year, Month or Day keeps "add the date to these rows".
  nd_rows <- function(rdi, y, m, d)
    data.frame(Raw_data_identifier = rdi, Year = y, Month = m, Day = d,
               Time = sprintf("%02d:00:00", seq_along(y)), T1 = 1.5, stringsAsFactors = FALSE)
  fix <- function(...) tnd_flag(tnd_probe(...))$suggestion
  empty <- function(rdi, n) nd_rows(rdi, rep(NA_integer_, n), NA_integer_, NA_integer_)
  expect_identical(fix(nd_rows("F1", rep(2011L, 3), rep(17L, 3), rep(2L, 3))), paste(
    "Correct the date in these rows. For example, F1 has 3 measurements with Year 2011, Month 17",
    "and Day 2, which is not a date."))
  expect_identical(fix(nd_rows("P1", rep(2020L, 3), rep(5L, 3), NA_integer_)),
                   "Add the date to these rows. For example, P1 has 3 measurements without a Day.")
  expect_identical(fix(empty("E1", 3)), paste(
    "Add the date to these rows. For example, E1 has 3 measurements without a Year, Month or Day."))
  # Both in one file: the verb goes with the example the line quotes, what most
  # of the kind's rows show.
  expect_match(fix(empty("E1", 2), nd_rows("F1", rep(2017L, 4), rep(16L, 4), rep(2L, 4))),
               "^Correct the date in these rows. For example, F1 has 4 measurements with Year 2017")
  expect_match(fix(nd_rows("F1", rep(2017L, 4), rep(16L, 4), rep(2L, 4)), empty("E1", 4)),
               "^Add the date to these rows. For example, E1 has 4 measurements without")
  # Numbered among other kinds, with its prefix.
  f <- tnd_flag(tnd_probe(tnd_rows("S1", rep(c("2020-01-01", "2020-01-02"), c(3, 2)), NA),
                          nd_rows("F1", rep(2011L, 3), rep(17L, 3), rep(2L, 3))))
  expect_identical(tnd_lines(f$suggestion)[3], paste(
    "2. No date: correct the date in these rows. For example, F1 has 3 measurements with Year",
    "2011, Month 17 and Day 2, which is not a date."))
  expect_match(tnd_lines(f$description)[1], paste(
    "^2 sensors have more than one measurement on the same day that cannot be put in order",
    "within that day[.]"))
})

test_that("past 10 sensors the description counts the rest, and the app lists them all", {
  ids <- sprintf("N%02d", 1:12)
  res <- do.call(tnd_probe, lapply(ids, function(x) tnd_rows(x, rep(NA, 2), c("01:00:00", "02:00:00"))))
  l <- tnd_lines(tnd_flag(res)$description)
  expect_identical(l[2], "No date (12):")
  expect_identical(l[3:12], paste0("• ", ids[1:10]))
  expect_identical(l[13], "and 2 more, all listed under this finding.")
  expect_identical(length(l), 13L)
  # The context row the app's Findings tab reads, on the finding's own sheet.
  st <- list(cadence_results = list(D = res))
  expect_true("TS_TIME_NOT_DISTINCT" %in% mebr:::.APP_CONTEXT_CODES)
  fc <- mebr:::.flag_context_for(st, "D", codes = "TS_TIME_NOT_DISTINCT")
  expect_identical(fc$code, "TS_TIME_NOT_DISTINCT")
  ctx <- mebr:::.app_flag_context(fc, "TIMESERIES", "TS_TIME_NOT_DISTINCT")
  expect_identical(ctx$n, 12L)
  expect_identical(ctx$examples, sprintf("%s: no date, 2 measurements, dates unknown", ids))
  # Nothing to list without the finding.
  expect_null(mebr:::.cad_time_kind_context(list(cadence_results = list(D = tnd_probe())), "D"))
})

test_that("the Findings tab shows the list under the finding", {
  skip_if_not_installed("shiny")
  res <- tnd_probe(tnd_rows("S1", rep(c("2020-01-01", "2020-01-02"), c(3, 2)), NA),
                   tnd_rows("S3", rep(NA, 4), sprintf("%02d:00:00", 1:4)))
  f <- tnd_flag(res)
  fl <- data.frame(sheet = "TIMESERIES", column = "TIME", severity = "Critical",
                   flag_code = "TS_TIME_NOT_DISTINCT",
                   detail = paste0(f$description, " Fix: ", f$suggestion),
                   stringsAsFactors = FALSE)
  fc <- mebr:::.flag_context_for(list(cadence_results = list(D = res)), "D")
  h <- paste(as.character(mebr:::.render_flags_accordion(fl, flag_context = fc)), collapse = " ")
  expect_match(h, "What we found (2)", fixed = TRUE)
  expect_match(h, "<li>S1: time of day missing, 5 measurements, 2020-01-01 to 2020-01-02</li>",
               fixed = TRUE)
  expect_match(h, "<li>S3: no date, 4 measurements, dates unknown</li>", fixed = TRUE)
  expect_match(h, "1. Time of day missing: add the time of day to these rows.", fixed = TRUE)
})

# ---- the time of day is read once per distinct string ------------------------------
# `.cad_time_secs` reads each distinct time string once and maps the result
# back; `.cad_time_secs_raw` is the reading itself. This prevents the pattern
# and the split from running on every row, which took 15 GiB of extra memory on
# a file with 83.9M rows of one repeated time.

test_that("reading the distinct times once gives the same seconds as reading every row", {
  odd <- c("00:00:00", "08:15", "8:5:3", "23:59:59", "24:00:00", "12:60:00", "12:00:60",
           "", NA, "NA", "ab:cd", "08:15:00", " 08:15:00", "1:2:3:4", "00:00", "7")
  for (tm in list(odd, rep(odd, 40), rev(odd), c(odd, odd[1:5]))) {
    expect_identical(mebr:::.cad_time_secs(tm), mebr:::.cad_time_secs_raw(tm))
  }
  expect_identical(mebr:::.cad_time_secs(character(0)), numeric(0))
  expect_identical(mebr:::.cad_time_secs(NA_character_), NA_real_)
  expect_identical(mebr:::.cad_time_secs(c(NA_character_, NA_character_)), c(NA_real_, NA_real_))
  # And the values themselves: the order of the input is kept, repeats included.
  expect_identical(mebr:::.cad_time_secs(c("08:15:30", "00:00:00", "08:15:30", NA, "25:00:00", "08:15")),
                   c(29730, 0, 29730, NA, NA, 29700))
})

test_that("the cadence probe finds the same things when the times are read once per distinct value", {
  rows <- rbind(
    tnd_rows("S1", rep(c("2020-01-01", "2020-01-02"), c(3, 2)), NA),                  # time missing
    tnd_rows("S2", rep("2020-03-01", 4), "00:00:00"),                                 # always 00:00
    tnd_rows("S3", rep(NA, 4), sprintf("%02d:00:00", 1:4)),                           # no date
    tnd_rows("S4", rep(c("2020-04-01", "2020-04-02"), each = 12),
             rep(c("00:00:00", "08:15", "26:00:00", "noon"), 6)))                     # odd strings
  one <- function() mebr:::cadence_probe_dataset(list(`Raw time series data` = rbind(tnd_ok(), rows)), id = "D")
  new <- one()
  testthat::local_mocked_bindings(.cad_time_secs = mebr:::.cad_time_secs_raw, .package = "mebr")
  old <- one()
  expect_identical(new, old)
  expect_true(nrow(tnd_flag(new)) == 1L)
})
