# Two sensors with the same measurements for part of the time
# (TS_DUPLICATE_TIMEFRAME, validate_duplicate_timeframe.R). A copied timeframe
# is a run of at least 200 consecutive shared timestamps with the same value, at
# least 20 different values in it, no value on more than half of it, and not a
# dew point against another measurement. Only a pair that is not already a
# copied series (TS_DUPLICATE_SERIES) is checked. Every run of a pair is judged,
# a group of sensors with one timeframe is listed against the first, and only
# measurements with a valid date and a readable time count.

# A long timeseries: one row per identifier and time, measurements in one column.
ds_ts <- function(series, start = as.POSIXct("2021-11-04", tz = "UTC"), step = 900) {
  do.call(rbind, lapply(names(series), function(id) {
    v <- series[[id]]; t <- start + (seq_along(v) - 1L) * step
    data.frame(Raw_data_identifier = id, Year = as.integer(format(t, "%Y")),
               Month = as.integer(format(t, "%m")), Day = as.integer(format(t, "%d")),
               `Time (24H)` = format(t, "%H:%M:%S"), clim_ts_values = v,
               check.names = FALSE, stringsAsFactors = FALSE)
  }))
}
ds_wave <- function(n, shift = 0) round(10 + 5 * sin((seq_len(n) + shift) / 20), 4)
ds_md <- function(ids, meas = "TEMPERATURE", height = 100)
  data.frame(meta_id = seq_along(ids), Raw_data_identifier = ids, Logger_code = ids,
             Microclimate_measurement = meas, Sensor_height = height,
             stringsAsFactors = FALSE)
# Two sensors with a wave of their own that agree on `run` from place `at` on.
ds_pair <- function(run, at = 1001L, n = 3000L) {
  a <- ds_wave(n); b <- ds_wave(n, 9)
  i <- at + seq_along(run) - 1L
  a[i] <- run; b[i] <- run
  list(A = a, B = b)
}
ds_find <- function(series, md = ds_md(names(series), height = seq(100, by = -85, length.out = length(series))),
                    ..., timeframe = TRUE) {
  .dup_series_findings(list(Metadata = md, Timeseries = ds_ts(series, ...)), timeframe = timeframe)
}
ds_n <- function(r) if (is.null(r$flags)) 0L else sum(r$flags$flag == "TS_DUPLICATE_TIMEFRAME")
# `k` different values in a run of `len`, each about as often as the others.
ds_k_values <- function(k, len = 300L) rep(round(11 + seq_len(k) * 0.37, 2), length.out = len)
# A run of `len` with 20 different values, one of them on `top_n` places spread
# over the run (so no timeframe of it is one value).
ds_mode_run <- function(top_n, len = 300L, k = 20L) {
  v <- numeric(len)
  top <- unique(round(seq(1, len, length.out = top_n)))
  stopifnot(length(top) == top_n)
  v[top] <- 12.5
  v[-top] <- rep(round(20 + seq_len(k - 1L) * 0.4, 2), length.out = len - top_n)
  v
}
ds_lines <- function(r) strsplit(r$flags$description[r$flags$flag == "TS_DUPLICATE_TIMEFRAME"],
                                 "\n", fixed = TRUE)[[1]]

# The expected texts, verbatim.
ds_open1 <- paste(
  "For part of the time only, two sensors have exactly the same measurements; at their other",
  "shared times, their values differ. We suspect that part of one sensor's measurements was copied",
  "under the Raw_data_identifier of the other, but we cannot be certain. Please check the following",
  "timeframe:")
# Several pairs: "at the other shared times of each pair, the two sensors'
# values differ". `m` timeframes in all, when a pair has more than one: ", in
# {m} timeframes".
ds_open_n <- function(n, m = NULL) paste0(
  "For part of the time only, ", n, " pairs of sensors have exactly the same measurements",
  if (!is.null(m)) paste0(", in ", m, " timeframes"), "; at the other shared times of each pair, the two ",
  "sensors' values differ. We suspect that, in each pair, part of one sensor's measurements was copied ",
  "under the Raw_data_identifier of the other, but we cannot be certain. Please check the following ",
  "timeframes:")
# Two columns of one identifier: every pair, and pairs of both kinds.
ds_open1_cols <- paste(
  "For part of the time only, two sensors have exactly the same measurements; at their other",
  "shared times, their values differ. We suspect that part of the measurements of one column was",
  "copied into another column of the same Raw_data_identifier, but we cannot be certain. Please",
  "check the following timeframe:")
ds_open_cols_n <- function(n) paste0(
  "For part of the time only, ", n, " pairs of sensors have exactly the same measurements; at ",
  "the other shared times of each pair, the two sensors' values differ. We suspect that, in each ",
  "pair, part of the measurements of one column was copied into another column of the same ",
  "Raw_data_identifier, but we cannot be certain. Please check the following timeframes:")
ds_open_mixed <- function(n) paste0(
  "For part of the time only, ", n, " pairs of sensors have exactly the same measurements; at ",
  "the other shared times of each pair, the two sensors' values differ. We suspect that, in each ",
  "pair, part of one sensor's measurements was copied under the Raw_data_identifier, or into the ",
  "column, of the other, but we cannot be certain. Please check the following timeframes:")
ds_where_cols_only <- paste("These measurements are on the time series sheet, in the columns named",
                            "above; each sensor is described on its Metadata row.")
ds_fix_cols <- paste(
  "Please find out whether one of the two columns holds a copy of the other's measurements, for",
  "example by comparing them with the original data file of the logger. If so, replace the copied",
  "measurements in that column with its own measurements for those times. If its own measurements",
  "are unavailable, remove only the copied ones, and keep the rest of the column and its Metadata",
  "row. If both sensors really recorded these values, you can leave them as they are: this finding",
  "does not block the submission, and there is nothing to answer for it.")
ds_where <- paste("These measurements are on the time series sheet, under the Raw_data_identifiers",
                  "listed above; each sensor is described on its Metadata row.")
# The advice of TS_DUPLICATE_TIMEFRAME_NOT_RUN, the finding for a file with more
# candidate pairs than the check compares in one run
# (.TIMEFRAME_MAX_CANDIDATES). It is the same sentence as CHECK_NOT_RUN's, with
# the default contact address and no run reference, because a test is not an app
# run.
ds_nr_fix <- "Please contact the MDB team (meb-network@outlook.com), so we can look into it."
ds_where_cols <- paste("These measurements are on the time series sheet, under the",
                       "Raw_data_identifiers and columns listed above; each sensor is described on",
                       "its Metadata row.")
ds_fix <- paste(
  "Please find out whether one of the two sensors recorded these measurements and the other holds",
  "a copy of them, for example by comparing them with the original data file of each logger. If",
  "so, keep the measurements under the sensor that recorded them, and replace the copied",
  "measurements of the other sensor with its own measurements for those times. If its own",
  "measurements are unavailable, remove only the copied measurements, and keep the rest of its",
  "measurements and its Metadata row. If both sensors really recorded these values, you can leave",
  "them as they are: this finding does not block the submission, and there is nothing to answer for",
  "it.")
ds_means <- paste(
  "For part of the time only, two sensors have exactly the same measurements: at 200 or more",
  "consecutive times they have the same value, while at their other shared times their values",
  "differ. We flag such a timeframe only when it holds 20 or more different values, and no single",
  "value makes up more than half of it, so that two sensors that both stay near one value, for",
  "example near 0 °C under snow, are not flagged. Part of one sensor's measurements may have been copied under",
  "the Raw_data_identifier of the other. This finding does not block the submission. If the two",
  "sensors have the same value at all their shared times, the finding is TS_DUPLICATE_SERIES",
  "instead.")
# 300 measurements from 14 November 2021 at 10:00 to 17 November 2021 at 12:45, in 3,000.
ds_bullet <- paste(
  "• A (Temperature, +100 cm) and B (Temperature, +15 cm): 300 consecutive measurements, all of",
  "them the same in both sensors, from 14 November 2021 at 10:00 to 17 November 2021 at 12:45.",
  "These are 10% of the 3,000 measurements of each sensor.")

test_that("a timeframe of 300 equal measurements inside two different series is found", {
  r <- ds_find(ds_pair(ds_wave(300)), md = ds_md(c("A", "B"), height = c(100, 15)))
  expect_identical(r$flags$flag, "TS_DUPLICATE_TIMEFRAME")
  expect_identical(r$flags$severity, "MAJOR")
  expect_identical(r$flags$column, "RAW_DATA_IDENTIFIER")
  # The expected finding for one pair, with the closing line.
  expect_identical(r$flags$description, paste(ds_open1, ds_bullet, ds_where, sep = "\n"))
  expect_identical(r$flags$suggestion, ds_fix)
  expect_identical(.TIMEFRAME_FIX, ds_fix)
  # Not a copied series: the two differ outside the timeframe.
  expect_false("TS_DUPLICATE_SERIES" %in% r$flags$flag)
  # No question for the submitter.
  expect_length(r$question, 0L)
  # Without the timeframe search, the copied-series check alone finds nothing.
  expect_null(ds_find(ds_pair(ds_wave(300)), timeframe = FALSE)$flags)
})

test_that("every date carries its time: one day, seconds only when not zero, no time in the file", {
  # All on one day: "on 7 November 2021 from 00:00 to 16:35".
  r <- ds_find(ds_pair(ds_wave(200), at = 865L), md = ds_md(c("A", "B"), height = c(100, 15)),
               step = 300)
  expect_identical(ds_n(r), 1L)
  expect_identical(r$flags$description, paste(ds_open1, paste(
    "• A (Temperature, +100 cm) and B (Temperature, +15 cm): 200 consecutive measurements, all of",
    "them the same in both sensors, on 7 November 2021 from 00:00 to 16:35. These are 7% of the",
    "3,000 measurements of each sensor."), ds_where, sep = "\n"))
  # Seconds are shown when they are not zero.
  rs <- ds_find(ds_pair(ds_wave(300)), md = ds_md(c("A", "B"), height = c(100, 15)),
                start = as.POSIXct("2021-11-04 00:00:30", tz = "UTC"))
  expect_match(rs$flags$description,
               "from 14 November 2021 at 10:00:30 to 17 November 2021 at 12:45:30.", fixed = TRUE)
  # Under 1% is "less than 1%", and the share is never 100%.
  big <- ds_pair(ds_wave(200), n = 30000L)
  r2 <- ds_find(big, md = ds_md(c("A", "B"), height = c(100, 15)))
  expect_match(r2$flags$description, paste(
    "These are less than 1% of the 30,000 measurements of each sensor."), fixed = TRUE)
  # Daily data that gives a time (00:00) shows it like any other.
  d <- ds_find(ds_pair(ds_wave(300)), md = ds_md(c("A", "B"), height = c(100, 15)), step = 86400)
  expect_match(d$flags$description, paste(
    "from 31 July 2024 at 00:00 to 26 May 2025 at 00:00."), fixed = TRUE)
  # A file that gives no time at all: ordered by day, and the phrase says so once.
  sh <- ds_pair(ds_wave(300))
  tsx <- ds_ts(sh, step = 86400); tsx[["Time (24H)"]] <- NULL
  nt <- .dup_series_findings(list(Metadata = ds_md(c("A", "B"), height = c(100, 15)),
                                  Timeseries = tsx), timeframe = TRUE)
  expect_identical(ds_n(nt), 1L)
  expect_match(nt$flags$description, paste(
    "all of them the same in both sensors, from 31 July 2024 to 26 May 2025 (your file gives dates",
    "only, no time of day). These are 10% of"), fixed = TRUE)
  # The mark says days for a file without times: "on every day they both have a measurement
  # from ... to ... (...; your file gives dates only, no time of day); ...".
  expect_match(nt$marks$text[1], paste(
    "has the same value as 'B' on every day they both have a measurement from 31 July 2024 to 26",
    "May 2025 (300 consecutive measurements; your file gives dates only, no time of day); at their",
    "other shared times, their values differ."), fixed = TRUE)
  expect_false(grepl("at every time", nt$marks$text[1], fixed = TRUE))
  expect_identical(nt$table$From, rep("2024-07-31 (date only)", 2L))
  expect_identical(nt$table$To, rep("2025-05-26 (date only)", 2L))
})

test_that("only measurements with a valid date and a readable time count", {
  sh <- ds_pair(ds_wave(300))
  # A date that does not exist (30 February) inside the timeframe, in both sensors:
  # that moment is left out, and the timeframe is not broken by it.
  tsx <- ds_ts(sh)
  bad <- which(tsx$Raw_data_identifier %in% c("A", "B"))[c(1100L, 4100L)]
  tsx$Month[bad] <- 2L; tsx$Day[bad] <- 30L
  r <- .dup_series_findings(list(Metadata = ds_md(c("A", "B"), height = c(100, 15)),
                                 Timeseries = tsx), timeframe = TRUE)
  expect_identical(ds_n(r), 1L)
  expect_match(r$flags$description, paste(
    ": 299 consecutive measurements, all of them the same in both sensors, from 14 November 2021 at",
    "10:00 to 17 November 2021 at 12:45. These are 10% of the 2,999 measurements of each sensor."), fixed = TRUE)
  # A time that cannot be read is left out the same way.
  tsy <- ds_ts(sh)
  bad <- which(tsy$Raw_data_identifier %in% c("A", "B"))[c(1100L, 4100L)]
  tsy[["Time (24H)"]][bad] <- "25:99:00"
  r2 <- .dup_series_findings(list(Metadata = ds_md(c("A", "B"), height = c(100, 15)),
                                  Timeseries = tsy), timeframe = TRUE)
  expect_identical(ds_n(r2), 1L)
  expect_match(r2$flags$description, ": 299 consecutive measurements, all of them", fixed = TRUE)
  # The first moment of the timeframe unreadable: it begins one measurement later.
  tsz <- ds_ts(sh)
  bad <- which(tsz$Raw_data_identifier %in% c("A", "B"))[c(1001L, 4001L)]
  tsz$Day[bad] <- 31L; tsz$Month[bad] <- 4L
  r3 <- .dup_series_findings(list(Metadata = ds_md(c("A", "B"), height = c(100, 15)),
                                  Timeseries = tsz), timeframe = TRUE)
  expect_match(r3$flags$description, ": 299 consecutive measurements, all of them", fixed = TRUE)
  expect_match(r3$flags$description, "from 14 November 2021 at 10:15 to", fixed = TRUE)

  # The reading: the date check's gate plus a day that exists, the time reader the
  # time check uses, and daily data ordered by day.
  st <- data.table::data.table(
    sid = 1:8, y = c(2021L, 2021L, 2020L, 2021L, 2021L, 1900L, 2021L, 2021L),
    m = c(11L, 2L, 2L, 4L, 13L, 1L, 11L, 11L), d = c(4L, 29L, 29L, 31L, 1L, 1L, 4L, 4L),
    tm = c("12:00:00", "12:00:00", "12:00:00", "12:00:00", "12:00:00", "12:00:00", "2:00 PM", "n/a"))
  k <- .dup_stamp_keys(st)
  expect_true(k$has_time)
  expect_identical(k$key[1], 20211104 * 1e5 + 12 * 3600)
  expect_true(all(is.na(k$key[c(2, 4, 5, 6)])))          # 29 Feb 2021, 31 April, month 13, year 1900
  expect_identical(k$key[3], 20200229 * 1e5 + 12 * 3600)  # 29 Feb 2020 exists
  expect_identical(k$key[7], 20211104 * 1e5 + 14 * 3600)  # "2:00 PM" is 14:00, not 02:00
  expect_true(is.na(k$key[8]))                            # "n/a" cannot be read
  # No written time anywhere: ordered by day, nothing else to read.
  st2 <- st[c(1, 3)]; st2$tm <- c("", NA)
  k2 <- .dup_stamp_keys(st2)
  expect_false(k2$has_time)
  expect_identical(k2$key[c(1, 3)], c(20211104, 20200229) * 1e5)
  expect_true(is.na(k2$key[2]))
  # But in a file with times, a row without one cannot be put in time order.
  st3 <- st[c(1, 3)]; st3$tm <- c("12:00:00", "")
  expect_true(is.na(.dup_stamp_keys(st3)$key[2]))
})

test_that("several pairs and groups: one bullet for each member against the first sensor", {
  # A, B and C agree on 300 measurements with D, each sensor with a wave of its
  # own outside them, all in one value column (A=B is not a copy: only the
  # timeframe is shared).
  n <- 3000L; run <- ds_wave(300)
  mk <- function(shift) { v <- ds_wave(n, shift); v[1001:1300] <- run; v }
  sh <- list(A = mk(3), B = mk(9), C = mk(15), D = ds_wave(n, 40))
  sh$D[1001:1300] <- run
  r <- ds_find(sh, md = ds_md(names(sh), height = c(100, 15, -6, 30)))
  # All four share the timeframe: three pairs, each member against the first (A), not six.
  expect_identical(ds_n(r), 1L)
  l <- ds_lines(r)
  expect_identical(l[1], ds_open_n(3))
  expect_true(all(startsWith(l[2:4], "• ")))
  expect_identical(l[5], ds_where)
  expect_length(l, 5L)
  expect_identical(sub("^• ([A-D]) .* and ([A-D]) .*$", "\\1\\2", l[2:4]), c("AB", "AC", "AD"))
  expect_true(all(grepl(paste(": 300 consecutive measurements, all of them the same in both sensors,",
                              "from 14 November 2021 at 10:00 to 17 November 2021 at 12:45. These are",
                              "10% of the 3,000 measurements of "), l[2:4], fixed = TRUE)))
  expect_match(l[2], "^• A \\(Temperature, \\+100 cm\\) and B \\(Temperature, \\+15 cm\\): ")
  expect_match(l[4], "^• A \\(Temperature, \\+100 cm\\) and D \\(Temperature, \\+30 cm\\): ")
  # The advice is the same line for one pair or several.
  expect_identical(r$flags$suggestion, ds_fix)
  # Three sensors: two pairs.
  r2 <- ds_find(sh[c("A", "B", "D")])
  expect_identical(ds_lines(r2)[1], ds_open_n(2))
  # Two rows on the tab for each listed pair, a mark on each sensor's row for each pair.
  expect_identical(nrow(r$table), 6L)
  expect_identical(r$marks$rdi, c("A", "B", "A", "C", "A", "D"))
})

test_that("a group of any size is listed against the first, as a copied series lists its groups", {
  # 5 sensors with one timeframe: 4 bullets, each member against the first, not
  # one for each of the 10 pairs.
  n <- 1500L; run <- ds_wave(300, 100)
  five <- lapply(seq_len(5), function(i) { v <- ds_wave(n, 3 * i); v[601:900] <- run; v })
  names(five) <- LETTERS[1:5]
  p5 <- ds_find(five, md = ds_md(names(five)))
  expect_identical(ds_n(p5), 1L)
  expect_identical(ds_lines(p5)[1], ds_open_n(4))
  expect_identical(sub("^• ([A-E]) .* and ([A-E]) .*$", "\\1\\2", ds_lines(p5)[2:5]),
                   c("AB", "AC", "AD", "AE"))
  # 30 sensors: the search links a window held by more than 25 series as a star, and the
  # list is the same shape as at 5: one bullet for each member after the first.
  many <- lapply(seq_len(30), function(i) { v <- ds_wave(n, 3 * i); v[601:900] <- run; v })
  names(many) <- sprintf("S%02d", seq_len(30))
  p <- ds_find(many, md = ds_md(names(many)))
  expect_identical(ds_n(p), 1L)
  expect_identical(ds_lines(p)[1], ds_open_n(29))
  expect_identical(nrow(p$table), 58L)
})

test_that("every run of a pair is judged by the rule and each that passes is reported", {
  n <- 4000L
  a <- ds_wave(n); b <- ds_wave(n, 9)
  b[1001:1300] <- a[1001:1300]; b[2501:2860] <- a[2501:2860]
  r <- ds_find(list(A = a, B = b), md = ds_md(c("A", "B"), height = c(100, 15)))
  # One pair, two timeframes: the opening says how many ("in 2 timeframes"), the
  # pair is one bullet with a line for each timeframe.
  l <- ds_lines(r)
  expect_identical(l[1], paste(
    "For part of the time only, two sensors have exactly the same measurements, in 2 timeframes;",
    "at their other shared times, their values differ. We suspect that part of one sensor's",
    "measurements was copied under the Raw_data_identifier of the other, but we cannot be certain.",
    "Please check the following timeframes:"))
  expect_length(l, 5L)
  expect_identical(l[2], "• A (Temperature, +100 cm) and B (Temperature, +15 cm), 2 timeframes:")
  expect_identical(l[3], paste(
    "First timeframe: 300 consecutive measurements, all of them the same in both sensors, from 14",
    "November 2021 at 10:00 to 17 November 2021 at 12:45. These are 8% of the 4,000 measurements of",
    "each sensor."))
  expect_match(l[4], paste("^Second timeframe: 360 consecutive measurements, all of them the same in",
                           "both sensors, from 30 November 2021 at 01:00 to 3 December 2021 at 18:45\\. These are",
                           "9% of the 4,000 measurements of each sensor\\.$"))
  expect_identical(l[5], ds_where)
  # Each timeframe has its own rows on the tab ("Pair" counts pairs: both are pair 1), its
  # own marks.
  expect_identical(r$table$Pair, c(1L, 1L, 1L, 1L))
  expect_identical(r$table$Timeframe, c("1 of 2", "1 of 2", "2 of 2", "2 of 2"))
  expect_identical(r$table$`Same value as the other sensor`, c(300L, 300L, 360L, 360L))
  expect_identical(r$marks$rdi, c("A", "B", "A", "B"))
  expect_match(r$marks$text[3], "(360 consecutive measurements)", fixed = TRUE)
  # A long flat run (snow) next to a copy: the longest run fails the rule, the copy is found.
  a2 <- ds_wave(n); b2 <- ds_wave(n, 9)
  a2[501:1000] <- 0; b2[501:1000] <- 0
  a2[2001:2300] <- ds_wave(300, 50); b2[2001:2300] <- ds_wave(300, 50)
  r2 <- ds_find(list(A = a2, B = b2))
  expect_identical(ds_n(r2), 1L)
  expect_match(ds_lines(r2)[2], ": 300 consecutive measurements,", fixed = TRUE)
  expect_length(ds_lines(r2), 3L)
})

test_that("the edges of the rule: 199 and 200 measurements, 19 and 20 different values, half", {
  # 199 measurements in a row are not enough, 200 are.
  expect_identical(ds_n(ds_find(ds_pair(ds_wave(199)))), 0L)
  expect_identical(ds_n(ds_find(ds_pair(ds_wave(200)))), 1L)
  # 19 different values in the run are not enough, 20 are.
  expect_identical(ds_n(ds_find(ds_pair(ds_k_values(19)))), 0L)
  expect_identical(ds_n(ds_find(ds_pair(ds_k_values(20)))), 1L)
  # One value on 150 of 300 places (half) is still a timeframe, on 151 it is not.
  # (At least 100 measurements away from the most common value follows from the
  # run being 200 or more and no value on more than half of it.)
  expect_identical(ds_n(ds_find(ds_pair(ds_mode_run(150L)))), 1L)
  expect_identical(ds_n(ds_find(ds_pair(ds_mode_run(151L)))), 0L)
  # The run's own values are counted, not the sensors': two waves with many
  # values but a run on one value are not a timeframe (a stuck sensor or snow).
  expect_identical(ds_n(ds_find(ds_pair(rep(0, 300L)))), 0L)
  expect_identical(ds_n(ds_find(ds_pair(c(rep(0, 280L), ds_wave(20))))), 0L)
  # The run must be unbroken: 300 equal measurements with one difference in the
  # middle are two runs of 150 and 149.
  p <- ds_pair(ds_wave(300)); p$B[1151L] <- p$B[1151L] + 1
  expect_identical(ds_n(ds_find(p)), 0L)
  # And it is the shared timestamps that count in a row: B lacking one
  # timestamp inside the timeframe does not break it.
  sh <- ds_pair(ds_wave(300))
  tsx <- ds_ts(sh)
  gone <- which(tsx$Raw_data_identifier == "B")[1151L]
  r <- .dup_series_findings(list(Metadata = ds_md(c("A", "B")), Timeseries = tsx[-gone, ]),
                            timeframe = TRUE)
  expect_identical(ds_n(r), 1L)
  expect_match(r$flags$description, ": 299 consecutive measurements, all of them", fixed = TRUE)
})

# ---- a run ends at a gap of either sensor ----------------------------------------------
# The findings for the pair `sh` with rows taken out of A or of B (by their places in
# the sensor's own series), and the time of a place in the series as the table gives it.
ds_find_without <- function(sh, a = integer(0), b = integer(0), step = 900) {
  tsx <- ds_ts(sh, step = step)
  gone <- c(which(tsx$Raw_data_identifier == "A")[a], which(tsx$Raw_data_identifier == "B")[b])
  if (length(gone)) tsx <- tsx[-gone, ]
  .dup_series_findings(list(Metadata = ds_md(c("A", "B"), height = c(100, 15)), Timeseries = tsx),
                       timeframe = TRUE)
}
ds_at <- function(i, step = 900)
  format(as.POSIXct("2021-11-04", tz = "UTC") + (i - 1L) * step, "%Y-%m-%d %H:%M")
ds_runs <- function(r) r$table$`Same value as the other sensor`[c(TRUE, FALSE)]

test_that("a run across a gap of either sensor is split, and a run without a gap is not", {
  sh <- ds_pair(ds_wave(500))                 # copied at places 1001 to 1500
  # No gap: one timeframe of 500.
  r0 <- ds_find_without(sh)
  expect_identical(ds_runs(r0), 500L)
  expect_identical(r0$table$From[1], ds_at(1001L)); expect_identical(r0$table$To[1], ds_at(1500L))
  # B has no measurements at places 1251 to 1300: the run ends at 1250 and a new one
  # starts at 1301 (250 and 200 measurements, both long enough).
  rb <- ds_find_without(sh, b = 1251:1300)
  expect_identical(ds_n(rb), 1L)
  expect_identical(ds_runs(rb), c(250L, 200L))
  expect_identical(rb$table$From[c(1, 3)], ds_at(c(1001L, 1301L)))
  expect_identical(rb$table$To[c(1, 3)], ds_at(c(1250L, 1500L)))
  expect_identical(rb$table$Timeframe[c(1, 3)], c("1 of 2", "2 of 2"))
  expect_match(rb$flags$description, "in 2 timeframes", fixed = TRUE)
  # The same gap in A: the same timeframes.
  ra <- ds_find_without(sh, a = 1251:1300)
  expect_identical(ds_runs(ra), c(250L, 200L))
  expect_identical(ra$table$From[c(1, 3)], ds_at(c(1001L, 1301L)))
  expect_identical(ra$table$To[c(1, 3)], ds_at(c(1250L, 1500L)))
  # A gap of each sensor, in two places: three timeframes.
  r3 <- ds_find_without(ds_pair(ds_wave(840)), a = 1301:1340, b = 1601:1640)
  expect_identical(ds_runs(r3), c(300L, 260L, 200L))
  # A timeframe lies in one stretch of each sensor at the check's limit, and the two
  # timeframes in different ones (the plots break a line at 3 steps, the check at 24:
  # see test-copied-plots.R for a timeframe that the plot shades in several blocks).
  t <- as.numeric(as.POSIXct("2021-11-04", tz = "UTC") + (setdiff(1:3000, 1251:1300) - 1L) * 900)
  seg <- .copied_segments(t, .COPIED_RUN_GAP_STEPS)
  stretch <- function(txt) seg[match(as.numeric(as.POSIXct(txt, tz = "UTC")), t)]
  expect_identical(stretch(rb$table$From[1]), stretch(rb$table$To[1]))
  expect_identical(stretch(rb$table$From[3]), stretch(rb$table$To[3]))
  expect_false(stretch(rb$table$To[1]) == stretch(rb$table$From[3]))
})

test_that("the gap is longer than 24 median steps: 23 missing measurements do not end a run, 24 do", {
  expect_identical(.COPIED_RUN_GAP_STEPS, 24)
  # The plots keep their own limit.
  expect_identical(.COPIED_GAP_STEPS, 3)
  sh <- ds_pair(ds_wave(500))
  # 23 missing: the step is 24 steps, exactly the limit, which is no gap.
  r23 <- ds_find_without(sh, b = 1251:1273)
  expect_identical(ds_runs(r23), 477L)
  # 24 missing: 25 steps, a gap (250 and 226 measurements).
  r24 <- ds_find_without(sh, b = 1251:1274)
  expect_identical(ds_runs(r24), c(250L, 226L))
  expect_identical(r24$table$From[3], ds_at(1275L))
  # The same in A.
  expect_identical(ds_runs(ds_find_without(sh, a = 1251:1273)), 477L)
  expect_identical(ds_runs(ds_find_without(sh, a = 1251:1274)), c(250L, 226L))
  # A few missing, the 3-step limit of the plots (2 missing is 3 steps, 3 missing is 4): the
  # run goes on in both.
  expect_identical(ds_runs(ds_find_without(sh, b = 1251:1252)), 498L)
  expect_identical(ds_runs(ds_find_without(sh, b = 1251:1253)), 497L)
})

test_that("a copied timeframe stays one timeframe across gaps of up to 24 times the usual time between measurements (here every 4 hours, with 3 to 5 measurements missing in a row)", {
  # Sensors every 4 hours, copied at places 1001 to 1700. B has five holes of 3, 4, 5, 3 and 4
  # missing measurements (16, 20, 24, 16 and 20 hours between its measurements), A one of 3:
  # more than the plots' 3 steps, far less than 24. 700 less 22 shared places are left.
  sh <- ds_pair(ds_wave(700))
  holes_b <- c(1101:1103, 1201:1204, 1301:1305, 1401:1403, 1501:1504)
  r <- ds_find_without(sh, a = 1601:1603, b = holes_b, step = 14400)
  expect_identical(ds_n(r), 1L)
  expect_identical(ds_runs(r), 678L)
  expect_identical(r$table$From[1], ds_at(1001L, 14400)); expect_identical(r$table$To[1], ds_at(1700L, 14400))
  # A hole of 4 days (23 missing, 24 steps) keeps the run, one of 4 days and 4 hours (24
  # missing, 25 steps) ends it.
  r4 <- ds_find_without(sh, b = 1301:1323, step = 14400)
  expect_identical(ds_runs(r4), 677L)
  r5 <- ds_find_without(sh, b = 1301:1324, step = 14400)
  expect_identical(ds_runs(r5), c(300L, 376L))
  # The limit is in the sensor's own steps: the same holes in a series of 15 minutes are
  # 4 to 6 steps, under 24, and do not end the run either.
  expect_identical(ds_runs(ds_find_without(sh, b = holes_b)), 681L)
})

test_that("a piece of a run that a gap leaves too short is dropped, the others stay", {
  # 400 copied, B lacks 50 measurements after 200 of them: 200 are left of the first
  # piece (enough) and 150 of the second (not).
  r1 <- ds_find_without(ds_pair(ds_wave(400)), b = 1201:1250)
  expect_identical(ds_n(r1), 1L)
  expect_identical(ds_runs(r1), 200L)
  expect_identical(r1$table$To[1], ds_at(1200L))
  expect_match(r1$flags$description, "from 14 November 2021 at 10:00 to 16 November 2021 at 11:45", fixed = TRUE)
  # The second piece (200) is the long one, the first (150) is dropped.
  r2 <- ds_find_without(ds_pair(ds_wave(400)), b = 1151:1200)
  expect_identical(ds_runs(r2), 200L)
  expect_identical(r2$table$From[1], ds_at(1201L))
  # 300 copied and a gap in the middle (150 and 100 left): no finding, where without the
  # gap there is one.
  p <- ds_pair(ds_wave(300))
  expect_identical(ds_n(ds_find_without(p)), 1L)
  r3 <- ds_find_without(p, a = 1151:1200)
  expect_identical(ds_n(r3), 0L)
  expect_null(r3$flags)
})

test_that("a run of 926 times with the same measurement in both sensors ends at a long gap in the second sensor, not at one equal measurement after the gap", {
  # A against B: equal at 926 times, then B has no measurements for a long time
  # and, where it starts again, one value equal to A's. The run is 926, not 927
  # to that value.
  p <- ds_pair(ds_wave(926))
  p$A[2100L] <- p$B[2100L] <- 9.8765
  r <- ds_find_without(p, b = 1927:2099)
  expect_identical(ds_n(r), 1L)
  expect_identical(ds_runs(r), 926L)
  expect_identical(r$table$To[1], ds_at(1926L))
  expect_match(r$flags$description, paste(
    ": 926 consecutive measurements, all of them the same in both sensors, from 14 November 2021",
    "at 10:00 to 24 November 2021 at 01:15."), fixed = TRUE)
})

test_that(".timeframe_pair_runs ends a run at the places where either series starts a new stretch", {
  # Two series of 600 places, equal at 101 to 500; `stretch` gives the stretch of each
  # place of a series.
  n <- 600L
  a <- ds_wave(n); b <- ds_wave(n, 9); b[101:500] <- a[101:500]
  s <- data.table::data.table(sr = rep(1:2, each = n), ch = rep(seq_len(n), 2L), val = c(a, b))
  data.table::setkeyv(s, c("sr", "ch"))
  runs <- function(seg_a, seg_b) {
    r <- .timeframe_pair_runs(s, 1L, 2L, function(sr) if (sr == 1L) seg_a else seg_b)
    if (is.null(r)) NULL else unname(r$runs)
  }
  one <- rep(1L, n)
  # One stretch each: the run of 400 as before.
  expect_equal(runs(one, one), matrix(c(400, 101, 500), nrow = 1))
  # A new stretch of B at 301: two runs of 200, each long enough.
  expect_equal(runs(one, 1L + (seq_len(n) >= 301L)), matrix(c(200, 101, 300, 200, 301, 500), nrow = 2, byrow = TRUE))
  # The same for A, and for a gap in each at different places (pieces of 50, 200 and
  # 150: only the 200 is long enough).
  expect_equal(runs(1L + (seq_len(n) >= 301L), one), matrix(c(200, 101, 300, 200, 301, 500), nrow = 2, byrow = TRUE))
  expect_equal(runs(1L + (seq_len(n) >= 151L), 1L + (seq_len(n) >= 351L)),
               matrix(c(200, 151, 350), nrow = 1))
  # A gap that leaves only pieces under 200: nothing.
  expect_null(runs(one, 1L + (seq_len(n) >= 251L) + (seq_len(n) >= 401L)))
  # A new stretch that starts after the equal run ends changes nothing.
  expect_equal(runs(1L + (seq_len(n) >= 501L), one), matrix(c(400, 101, 500), nrow = 1))
  # Series b lacks places 301 to 399 (a place is a measurement position in time
  # order, the `ch` column), so 300 and 400 are next to each other among the
  # shared places. As one stretch, b gives one run across the hole (301 places).
  #
  # Split at its gaps (.copied_segments; a gap is a step over 24 times the
  # series median step, the usual time between measurements), the run ends at
  # 300, and 400 to 500 (101 places) is under the minimum of 200.
  present <- setdiff(seq_len(n), 301:399)
  hole <- function(seg_b) {
    s <- data.table::data.table(sr = c(rep(1L, n), rep(2L, length(present))),
                                ch = c(seq_len(n), present), val = c(a, b[present]))
    data.table::setkeyv(s, c("sr", "ch"))
    unname(.timeframe_pair_runs(s, 1L, 2L, function(sr) if (sr == 1L) one else seg_b)$runs)
  }
  expect_equal(hole(rep(1L, length(present))), matrix(c(301, 101, 500), nrow = 1))
  expect_equal(hole(.copied_segments(present * 900, .COPIED_RUN_GAP_STEPS)), matrix(c(200, 101, 300), nrow = 1))
  # With no run of 200 equal measurements there is nothing to cut: the stretches are not asked for.
  b2 <- ds_wave(n, 9); b2[101:250] <- a[101:250]; b2[301:450] <- a[301:450]
  s2 <- data.table::data.table(sr = rep(1:2, each = n), ch = rep(seq_len(n), 2L), val = c(a, b2))
  data.table::setkeyv(s2, c("sr", "ch"))
  expect_null(.timeframe_pair_runs(s2, 1L, 2L, function(sr) stop("the stretches were asked for")))
})

test_that("a dew point against another measurement is not a copied timeframe", {
  run <- ds_wave(300)
  mk <- function(meas) ds_find(ds_pair(run), md = ds_md(c("A", "B"), meas = meas))
  # Equal whenever the air is saturated: temperature and dew point.
  expect_identical(ds_n(mk(c("TEMPERATURE", "DEW_POINT"))), 0L)
  expect_identical(ds_n(mk(c("DEW_POINT", "RELATIVE_HUMIDITY"))), 0L)
  # Two dew points, or two temperatures, are two sensors.
  expect_identical(ds_n(mk(c("DEW_POINT", "DEW_POINT"))), 1L)
  expect_identical(ds_n(mk(c("TEMPERATURE", "TEMPERATURE"))), 1L)
  # A sensor Metadata does not describe is not a dew point.
  expect_identical(ds_n(ds_find(ds_pair(run), md = ds_md("A"))), 1L)
})

test_that("a copied series is only TS_DUPLICATE_SERIES, whole or in part, alone or in a group", {
  a <- ds_wave(3000)
  # A whole copy.
  r <- ds_find(list(A = a, B = a))
  expect_identical(r$flags$flag, "TS_DUPLICATE_SERIES")
  expect_identical(ds_n(r), 0L)
  # A copy of part of a series: here B holds the first 600 of A's 3000
  # measurements. At every time the two sensors share, their measurements are
  # the same, so it is a copied series (TS_DUPLICATE_SERIES) and not a copied
  # timeframe (TS_DUPLICATE_TIMEFRAME).
  r <- ds_find(list(A = a, B = a[1:600]))
  expect_identical(r$flags$flag, "TS_DUPLICATE_SERIES")
  # Equal at 99.9% of the shared times (3 differences in 3,000): a copied series
  # with a few differences, not a timeframe of it as well.
  b <- a; b[c(500, 1500, 2500)] <- b[c(500, 1500, 2500)] + 1
  r <- ds_find(list(A = a, B = b))
  expect_identical(r$flags$flag, "TS_DUPLICATE_SERIES")
  # A group of identical series: its pairs are all copied series, listed or not.
  r <- ds_find(list(A = a, B = a, C = a))
  expect_identical(unique(r$flags$flag), "TS_DUPLICATE_SERIES")
  # A fourth sensor that shares a timeframe with the group is a pair with each
  # member, and no pair inside the group is one.
  d <- ds_wave(3000, 40); d[1001:1300] <- a[1001:1300]
  r <- ds_find(list(A = a, B = a, C = a, D = d))
  expect_identical(r$flags$flag, c("TS_DUPLICATE_SERIES", "TS_DUPLICATE_TIMEFRAME"))
  l <- strsplit(r$flags$description[2], "\n", fixed = TRUE)[[1]]
  expect_identical(l[1], ds_open_n(3))
  expect_identical(sub("^• ([A-D]) .* and ([A-D]) .*$", "\\1\\2", l[2:4]), c("AD", "BD", "CD"))
  # The pairs that are copied series are not in the timeframe finding, and the
  # other way round: the workbook marks are of two findings, each on its own.
  expect_true(all(r$marks$flag_code[r$marks$rdi %in% c("D")] == "TS_DUPLICATE_TIMEFRAME"))
})

test_that("a stuck or idle sensor pair is not a candidate however long they agree", {
  # Humidity on 100 for all but a few hours, where the two differ (the same
  # fixture as the copied-series check's).
  n <- 8000L; i <- seq(50L, by = 100L, length.out = 60L)
  a <- rep(100, n); a[i] <- round(60 + 30 * sin(i), 1)
  b <- a; b[i] <- a[i] - 5
  expect_identical(ds_n(ds_find(list(A = a, B = b))), 0L)
  # Two dead channels on -999 after 60 measurements of their own.
  a <- c(ds_wave(60), rep(-999, n - 60L)); b <- c(ds_wave(60, 9), rep(-999, n - 60L))
  expect_identical(ds_n(ds_find(list(A = a, B = b))), 0L)
  # Snow: both at about 0 for 400 measurements with a step of 0.0625 now and then.
  s <- rep(0, 400); s[seq(10, 400, by = 40)] <- 0.0625
  expect_identical(ds_n(ds_find(ds_pair(s))), 0L)
})

test_that("the order of the rows in the file does not matter", {
  sh <- ds_pair(ds_wave(300))
  tsx <- ds_ts(sh)
  set.seed(7)
  shuffled <- tsx[sample(nrow(tsx)), ]
  r <- .dup_series_findings(list(Metadata = ds_md(c("A", "B"), height = c(100, 15)),
                                 Timeseries = shuffled), timeframe = TRUE)
  # The same pair and run (the sensor that comes first in the file is named first).
  expect_identical(ds_n(r), 1L)
  expect_identical(sort(r$table$Raw_data_identifier), c("A", "B"))
  expect_match(r$flags$description, paste(
    ": 300 consecutive measurements, all of them the same in both sensors, from 14 November 2021 at",
    "10:00 to 17 November 2021 at 12:45. These are 10% of the 3,000 measurements of "), fixed = TRUE)
})

test_that("on a sheet with a column per sensor the finding names the columns", {
  n <- 3000L; run <- ds_wave(300)
  w <- ds_ts(list(L1 = ds_wave(n)))
  names(w)[names(w) == "clim_ts_values"] <- "T1"
  w$T2 <- ds_wave(n, 4); w$T3 <- ds_wave(n, 11)
  w$T3[1001:1300] <- run; w$T1[1001:1300] <- run
  md <- data.frame(meta_id = 1:3, Raw_data_identifier = "L1", Logger_code = "L1",
                   Sensor_code = c("T1", "T2", "T3"), Microclimate_measurement = "TEMPERATURE",
                   Sensor_height = c(-6, 2, 15), stringsAsFactors = FALSE)
  r <- .dup_series_findings(list(Metadata = md, Timeseries = w), timeframe = TRUE)
  expect_identical(r$flags$flag, "TS_DUPLICATE_TIMEFRAME")
  l <- strsplit(r$flags$description, "\n", fixed = TRUE)[[1]]
  # Every pair is two columns of one identifier: the suspicion names the columns, the
  # bullet is as for any pair, the closing line names the columns, and the advice is
  # the one for two columns.
  expect_identical(l[1], ds_open1_cols)
  expect_identical(l[2], paste(
    "• L1, column T1 (Temperature, -6 cm) and L1, column T3 (Temperature, +15 cm): 300 consecutive",
    "measurements, all of them the same in both sensors, from 14 November 2021 at 10:00 to 17",
    "November 2021 at 12:45. These are 10% of the 3,000 measurements of each sensor."))
  expect_identical(l[3], ds_where_cols_only)
  expect_length(l, 3L)
  expect_identical(r$flags$suggestion, ds_fix_cols)
  expect_identical(.TIMEFRAME_FIX_COLS, ds_fix_cols)
  # Each mark goes on the Metadata row of its own sensor.
  expect_identical(r$marks$col, c("T1", "T3"))
  expect_identical(r$marks$twin, c(FALSE, TRUE))
  # Pairs of both kinds: "under the Raw_data_identifier, or into the column, of the other",
  # the "and columns" closing line, and the advice for any pair.
  w2 <- ds_ts(list(L2 = ds_wave(n, 30)))
  names(w2)[names(w2) == "clim_ts_values"] <- "T1"
  w2$T2 <- ds_wave(n, 50); w2$T3 <- ds_wave(n, 70)
  w2$T1[1001:1300] <- run
  md2 <- transform(md, meta_id = 4:6, Raw_data_identifier = "L2", Logger_code = "L2")
  mixed <- .dup_series_findings(list(Metadata = rbind(md, md2), Timeseries = rbind(w, w2)),
                                timeframe = TRUE)
  lm <- strsplit(mixed$flags$description, "\n", fixed = TRUE)[[1]]
  expect_identical(lm[1], ds_open_mixed(2))
  expect_identical(lm[length(lm)], ds_where_cols)
  expect_identical(mixed$flags$suggestion, ds_fix)
  # Several pairs, every one two columns of one identifier: "in each pair".
  wb <- ds_ts(list(L1 = ds_wave(n)))
  names(wb)[names(wb) == "clim_ts_values"] <- "T1"
  wb$T2 <- ds_wave(n, 4); wb$T3 <- ds_wave(n, 11)
  wb$T3[1001:1300] <- run; wb$T1[1001:1300] <- run; wb$T2[1001:1300] <- run
  allc <- .dup_series_findings(list(Metadata = md, Timeseries = wb), timeframe = TRUE)
  la <- strsplit(allc$flags$description, "\n", fixed = TRUE)[[1]]
  expect_identical(la[1], ds_open_cols_n(2))
  expect_identical(la[length(la)], ds_where_cols_only)
  expect_identical(allc$flags$suggestion, ds_fix_cols)
})

# ---- what the review workbook marks and lists --------------------------------

test_that("each sensor's Metadata row is marked with the times, one mark for each timeframe", {
  r <- ds_find(ds_pair(ds_wave(300)))
  expect_identical(r$marks$rdi, c("A", "B"))
  expect_identical(r$marks$text, c(
    paste("On the time series sheet, 'A' has the same value as 'B' at every time they both have a",
          "measurement from 14 November 2021 at 10:00 to 17 November 2021 at 12:45 (300 consecutive",
          "measurements); at their other shared times, their values differ."),
    paste("On the time series sheet, 'B' has the same value as 'A' at every time they both have a",
          "measurement from 14 November 2021 at 10:00 to 17 November 2021 at 12:45 (300 consecutive",
          "measurements); at their other shared times, their values differ.")))
  expect_identical(r$marks$severity, c("MAJOR", "MAJOR"))
  expect_identical(r$marks$flag_code, rep("TS_DUPLICATE_TIMEFRAME", 2L))
  # On one day: "on 7 November 2021 from 00:00 to 16:35".
  r1 <- ds_find(ds_pair(ds_wave(200), at = 865L), step = 300)
  expect_identical(r1$marks$text[1], paste(
    "On the time series sheet, 'A' has the same value as 'B' at every time they both have a",
    "measurement on 7 November 2021 from 00:00 to 16:35 (200 consecutive measurements); at their",
    "other shared times, their values differ."))
  # A sensor in two timeframes has two marks, the times of each in its own.
  n <- 3000L
  a <- ds_wave(n); b <- ds_wave(n, 9); c3 <- ds_wave(n, 25)
  b[1001:1300] <- a[1001:1300]; c3[2001:2300] <- a[2001:2300]
  r2 <- ds_find(list(A = a, B = b, C = c3))
  expect_identical(r2$marks$rdi, c("A", "B", "A", "C"))
  expect_match(r2$marks$text[1], "'B' at every time they both have a measurement from 14 November 2021 at 10:00 to 17",
               fixed = TRUE)
  expect_match(r2$marks$text[3], "'C' at every time they both have a measurement from 24 November 2021 at 20:00 to 27",
               fixed = TRUE)
  # The copied-series marks alone keep their shape (no flag_code column).
  rs <- ds_find(list(A = ds_wave(500), B = ds_wave(500)), timeframe = FALSE)
  expect_false("flag_code" %in% names(rs$marks))
})

test_that("the Identical measurements tab gets two rows for each timeframe, with its Finding label", {
  r <- ds_find(ds_pair(ds_wave(300)), md = ds_md(c("A", "B"), height = c(100, 15)))
  tab <- r$table
  # "Timeframe" after "Finding": "1 of 1" for a pair with one.
  expect_identical(names(tab), c("Pair", "Finding", "Timeframe", "Raw_data_identifier",
                                 "Measurement and height (Metadata)", "Its measurements",
                                 "Same value as the other sensor", "Share of its measurements",
                                 "From", "To"))
  expect_identical(tab$Pair, c(1L, 1L))
  expect_identical(tab$Timeframe, c("1 of 1", "1 of 1"))
  expect_identical(tab$Finding, rep("TS_DUPLICATE_TIMEFRAME, Major: the same value for part of the time only", 2L))
  expect_identical(tab$Raw_data_identifier, c("A", "B"))
  expect_identical(tab[["Measurement and height (Metadata)"]], c("Temperature, +100 cm", "Temperature, +15 cm"))
  expect_identical(tab[["Its measurements"]], c(3000L, 3000L))
  expect_identical(tab[["Same value as the other sensor"]], c(300L, 300L))
  expect_identical(tab[["Share of its measurements"]], c("10%", "10%"))
  expect_identical(tab$From, rep("2021-11-14 10:00", 2L))
  expect_identical(tab$To, rep("2021-11-17 12:45", 2L))
  # Beside a copied series: the pairs numbered on, the copied series first, its
  # Timeframe cell empty and its share "100%".
  a <- ds_wave(3000); b <- ds_wave(3000, 9); d <- ds_wave(3000, 40)
  b[1001:1300] <- d[1001:1300]
  r2 <- ds_find(list(A = a, C = a, B = b, D = d))
  expect_identical(r2$table$Pair, c(1L, 1L, 2L, 2L))
  expect_identical(r2$table$Timeframe, c("", "", "1 of 1", "1 of 1"))
  expect_identical(r2$table$`Share of its measurements`, c("100%", "100%", "10%", "10%"))
  expect_identical(r2$table$Finding, c(rep("TS_DUPLICATE_SERIES, Critical: the same value at 99% or more of the shared times", 2L),
                                       rep("TS_DUPLICATE_TIMEFRAME, Major: the same value for part of the time only", 2L)))
  expect_identical(r2$table$Raw_data_identifier, c("A", "C", "B", "D"))
  expect_identical(r2$flags$flag, c("TS_DUPLICATE_SERIES", "TS_DUPLICATE_TIMEFRAME"))
  expect_identical(r2$marks$flag_code, c("TS_DUPLICATE_SERIES", "TS_DUPLICATE_SERIES",
                                         "TS_DUPLICATE_TIMEFRAME", "TS_DUPLICATE_TIMEFRAME"))
})

# ---- several timeframes of one pair, several pairs -----------------------------------

# Two sensors with a wave each that agree on the timeframes starting at the places in `at`,
# each `len` long, in `n` measurements.
ds_multi <- function(at, len = 260L, n = 6000L) {
  a <- ds_wave(n); b <- ds_wave(n, 9)
  for (s in at) { i <- s + seq_len(len) - 1L; b[i] <- a[i] }
  list(A = a, B = b)
}

test_that("a pair with two or three timeframes is a bullet with a line for each", {
  md <- ds_md(c("A", "B"), height = c(100, 15))
  three <- ds_find(ds_multi(c(1001L, 2501L, 4001L)), md = md)
  l <- ds_lines(three)
  expect_identical(l[1], paste(
    "For part of the time only, two sensors have exactly the same measurements, in 3 timeframes;",
    "at their other shared times, their values differ. We suspect that part of one sensor's",
    "measurements was copied under the Raw_data_identifier of the other, but we cannot be certain.",
    "Please check the following timeframes:"))
  expect_length(l, 6L)
  expect_identical(l[2], "• A (Temperature, +100 cm) and B (Temperature, +15 cm), 3 timeframes:")
  expect_identical(l[3], paste(
    "First timeframe: 260 consecutive measurements, all of them the same in both sensors, from 14",
    "November 2021 at 10:00 to 17 November 2021 at 02:45. These are 4% of the 6,000 measurements of",
    "each sensor."))
  expect_match(l[4], "^Second timeframe: 260 consecutive measurements, ")
  expect_match(l[5], "^Third timeframe: 260 consecutive measurements, ")
  expect_identical(l[6], ds_where)
  # The advice is the one line, however many timeframes.
  expect_identical(three$flags$suggestion, ds_fix)
  # One mark for each timeframe and sensor, the times of each in its own.
  expect_identical(three$marks$rdi, c("A", "B", "A", "B", "A", "B"))
  expect_match(three$marks$text[5], "(260 consecutive measurements); at their other shared times",
               fixed = TRUE)
  expect_false(any(grepl("Each timeframe is listed", three$marks$text, fixed = TRUE)))
  # The tab: "1 of 3" to "3 of 3", two rows each, all pair 1.
  expect_identical(three$table$Pair, rep(1L, 6L))
  expect_identical(three$table$Timeframe, rep(c("1 of 3", "2 of 3", "3 of 3"), each = 2L))
  # Two timeframes: the same shape with one line fewer.
  two <- ds_find(ds_multi(c(1001L, 2501L)), md = md)
  expect_length(ds_lines(two), 5L)
  expect_identical(ds_lines(two)[2], "• A (Temperature, +100 cm) and B (Temperature, +15 cm), 2 timeframes:")
  # Sensors with different numbers of measurements: the share is given for each.
  sh <- ds_multi(c(1001L, 2501L)); sh$B <- sh$B[1:5000]
  expect_match(ds_lines(ds_find(sh, md = md))[3],
               "These are 4% of the 6,000 measurements of A and 5% of the 5,000 measurements of B\\.$")
})

test_that("a pair with more than three timeframes is one line and one mark for each sensor", {
  md <- ds_md(c("A", "B"), height = c(100, 15))
  five <- ds_find(ds_multi(c(501L, 1501L, 2501L, 3501L, 4501L), len = 210L), md = md)
  l <- ds_lines(five)
  expect_identical(l[1], paste(
    "For part of the time only, two sensors have exactly the same measurements, in 5 timeframes;",
    "at their other shared times, their values differ. We suspect that part of one sensor's",
    "measurements was copied under the Raw_data_identifier of the other, but we cannot be certain.",
    "Please check the following timeframes:"))
  expect_length(l, 3L)
  expect_identical(l[2], paste(
    "• A (Temperature, +100 cm) and B (Temperature, +15 cm): 5 timeframes, each of 200 or more",
    "consecutive measurements that are the same in both sensors, between 9 November 2021 and 23",
    "December 2021; together 18% of the measurements of each sensor. Each timeframe is listed on the",
    "Identical measurements sheet of the review workbook."))
  expect_identical(l[3], ds_where)
  # One mark for each sensor, the spread of the days, the total.
  expect_identical(five$marks$rdi, c("A", "B"))
  expect_identical(five$marks$text[1], paste(
    "On the time series sheet, 'A' has the same value as 'B' in 5 timeframes between 9 November 2021",
    "and 23 December 2021 (1,050 measurements in all); at their other shared times,",
    "their values differ. Each timeframe is listed on the Identical measurements sheet."))
  expect_match(five$marks$text[2], "^On the time series sheet, 'B' has the same value as 'A' in 5 timeframes ")
  expect_identical(five$marks$flag_code, rep("TS_DUPLICATE_TIMEFRAME", 2L))
  # The tab still has two rows for each of the five: "1 of 5" to "5 of 5".
  expect_identical(five$table$Pair, rep(1L, 10L))
  expect_identical(five$table$Timeframe, rep(sprintf("%d of 5", 1:5), each = 2L))
  expect_identical(five$table$`Same value as the other sensor`, rep(210L, 10L))
  # Three is the most listed line by line; four is already one line.
  four <- ds_find(ds_multi(c(501L, 1501L, 2501L, 3501L), len = 210L), md = md)
  expect_length(ds_lines(four), 3L)
  expect_match(ds_lines(four)[2], ": 4 timeframes, each of 200 or more consecutive", fixed = TRUE)
  # With different numbers of measurements, the total is given for each sensor.
  sh <- ds_multi(c(501L, 1501L, 2501L, 3501L, 4501L), len = 210L); sh$B <- sh$B[1:5000]
  expect_match(ds_lines(ds_find(sh, md = md))[2],
               "; together 18% of the measurements of A and 21% of the measurements of B. Each timeframe",
               fixed = TRUE)
})

test_that("several pairs: 'in {m} timeframes' when a pair has more than one, else as for one timeframe each", {
  n <- 6000L; a <- ds_wave(n); b <- ds_wave(n, 9); c3 <- ds_wave(n, 25)
  b[1001:1300] <- a[1001:1300]; b[3001:3300] <- a[3001:3300]
  c3[2001:2300] <- a[2001:2300]
  r <- ds_find(list(A = a, B = b, C = c3), md = ds_md(c("A", "B", "C"), height = c(100, 15, -6)))
  l <- ds_lines(r)
  # Two pairs, three timeframes in all.
  expect_identical(l[1], ds_open_n(2, 3))
  # A with B: two timeframes, a line each; A with C: one timeframe, on the bullet line.
  expect_identical(l[2], "• A (Temperature, +100 cm) and B (Temperature, +15 cm), 2 timeframes:")
  expect_match(l[3], "^First timeframe: 300 consecutive measurements,")
  expect_match(l[4], "^Second timeframe: 300 consecutive measurements,")
  expect_match(l[5], "^• A \\(Temperature, \\+100 cm\\) and C \\(Temperature, -6 cm\\): 300 consecutive measurements, ")
  expect_identical(l[6], ds_where)
  # "Pair" counts pairs of sensors: two timeframes of pair 1, one of pair 2.
  expect_identical(r$table$Pair, c(1L, 1L, 1L, 1L, 2L, 2L))
  expect_identical(r$table$Timeframe, c("1 of 2", "1 of 2", "2 of 2", "2 of 2", "1 of 1", "1 of 1"))
  # One timeframe each: no "in {m} timeframes".
  b1 <- ds_wave(n, 9); b1[1001:1300] <- a[1001:1300]
  r1 <- ds_find(list(A = a, B = b1, C = c3), md = ds_md(c("A", "B", "C")))
  expect_identical(ds_lines(r1)[1], ds_open_n(2))
  # More than three timeframes in one pair beside a pair with one: the first pair is one line,
  # and the opening counts every timeframe.
  b5 <- ds_wave(n, 9)
  for (s in c(501L, 1501L, 2501L, 3501L)) b5[s + 0:209] <- a[s + 0:209]
  c5 <- ds_wave(n, 25); c5[4501:4800] <- a[4501:4800]
  r5 <- ds_find(list(A = a, B = b5, C = c5))
  expect_identical(ds_lines(r5)[1], ds_open_n(2, 5))
  expect_match(ds_lines(r5)[2], ": 4 timeframes, each of 200 or more consecutive", fixed = TRUE)
  expect_match(ds_lines(r5)[3], "^• A .* and C .*: 300 consecutive measurements, ")
  # The workbook cell of such a finding is cut between pairs, never between a pair and its lines.
  txt <- paste(c("opening:", "• P1, 2 timeframes:", "First timeframe: aa", "Second timeframe: bb",
                 "• P2, 2 timeframes:", "First timeframe: cc", "Second timeframe: dd", "the last line"),
               collapse = "\n")
  cut <- strsplit(.xlsx_cut_cell(txt, 149L), "\n", fixed = TRUE)[[1]]
  expect_identical(cut, c("opening:", "• P1, 2 timeframes:", "First timeframe: aa",
                          "Second timeframe: bb", "and 1 more, all listed under this finding.",
                          "the last line"))
})

test_that("a mark stays on the Metadata rows and the finding stays on the time series sheet", {
  a <- ds_wave(3000); b <- ds_wave(3000, 9); d <- ds_wave(3000, 40)
  b[1001:1300] <- d[1001:1300]
  sh <- list(Metadata = ds_md(c("A", "B", "C", "D")), Timeseries = ds_ts(list(A = a, C = a, B = b, D = d)))
  r <- .dup_series_findings(sh, timeframe = TRUE)
  part <- .flag_rows_to_per_row("Demo", r$flags, "TIMESERIES")
  expect_identical(part$flag_code, c("TS_DUPLICATE_SERIES", "TS_DUPLICATE_TIMEFRAME"))
  out <- .dup_series_locate_rows("Demo", part, r$marks, sh)
  # The two sheet-level records stay where they were; the marks are added on the rows.
  lead <- out[is.na(out$row), ]
  expect_identical(lead$sheet, part$sheet)
  expect_false(any(lead$sheet == "Metadata"))
  rows <- out[!is.na(out$row), ]
  expect_identical(rows$sheet, rep("Metadata", 4L))
  expect_identical(rows$flag_code, c("TS_DUPLICATE_SERIES", "TS_DUPLICATE_SERIES",
                                     "TS_DUPLICATE_TIMEFRAME", "TS_DUPLICATE_TIMEFRAME"))
  expect_identical(rows$row, c(1L, 3L, 2L, 4L))
  expect_identical(rows$severity, c("CRITICAL", "CRITICAL", "MAJOR", "MAJOR"))
  expect_match(rows$detail[3], "On the time series sheet, 'B' has the same value as 'D' at every time they both have a measurement from ",
               fixed = TRUE)
  # The Summary files each finding once, on the time series sheet, like every other
  # time series finding: the marks make no row of their own.
  sm <- .build_summary_df(out)
  expect_identical(sm[["Flag code"]], c("TS_DUPLICATE_SERIES", "TS_DUPLICATE_TIMEFRAME"))
  expect_identical(sm$Sheet, c("TIMESERIES", "TIMESERIES"))
  expect_identical(sm$Column, c("RAW_DATA_IDENTIFIER", "RAW_DATA_IDENTIFIER"))
  expect_identical(sm[["Rows affected"]], c("Sheet-level", "Sheet-level"))
  expect_identical(sm[["Sample rows"]], c("(see Description)", "(see Description)"))
  # The finding's own text and advice are in its Summary row.
  expect_identical(sm$Description[2], r$flags$description[2])
})

test_that("a file above the candidate cap says so, and a failed check is CHECK_NOT_RUN", {
  ns <- asNamespace("mebr")
  old <- .TIMEFRAME_MAX_CANDIDATES
  unlockBinding(".TIMEFRAME_MAX_CANDIDATES", ns)
  on.exit({ assign(".TIMEFRAME_MAX_CANDIDATES", old, envir = ns)
            lockBinding(".TIMEFRAME_MAX_CANDIDATES", ns) }, add = TRUE)
  # Four sensors with one timeframe have six candidate pairs; a cap of 2 compares two.
  n <- 3000L; run <- ds_wave(300)
  mk <- function(shift) { v <- ds_wave(n, shift); v[1001:1300] <- run; v }
  sh <- list(A = mk(3), B = mk(9), C = mk(15), D = mk(21))
  assign(".TIMEFRAME_MAX_CANDIDATES", 2L, envir = ns)
  r <- ds_find(sh)
  expect_identical(r$flags$flag, c("TS_DUPLICATE_TIMEFRAME", "TS_DUPLICATE_TIMEFRAME_NOT_RUN"))
  nr <- r$flags[r$flags$flag == "TS_DUPLICATE_TIMEFRAME_NOT_RUN", ]
  # Critical, since a file is only checked when every check has run, in the words "above
  # the cap"; its last sentence is checked below.
  expect_identical(nr$severity, "CRITICAL")
  expect_identical(nr$description, paste(
    "Your file has more pairs of sensors that look alike (6) than the check for two sensors that",
    "have exactly the same measurements for part of the time compares in one run (2), so 4 pairs",
    "have not been checked. Until they have, your file has not been fully checked, so the",
    "submission is blocked. The check for two sensors with the same value at 99% or more of their",
    "shared times was run on every pair."))
  expect_identical(nr$suggestion, ds_nr_fix)
  expect_identical(.timeframe_not_run_partial(41250L, 30000L), paste(
    "Your file has more pairs of sensors that look alike (41,250) than the check for two sensors",
    "that have exactly the same measurements for part of the time compares in one run (30,000), so",
    "11,250 pairs have not been checked. Until they have, your file has not been fully checked, so",
    "the submission is blocked. The check for two sensors with the same value at 99% or more of",
    "their shared times was run on every pair."))
  # The run's reference is in the advice when there is one, and left out when there is none.
  withr::with_options(list(mebr.run_reference = "MDB-20261025-101530-a3f1"), {
    expect_identical(.timeframe_not_run_fix(), paste(
      "Please contact the MDB team (meb-network@outlook.com) and mention reference",
      "MDB-20261025-101530-a3f1, so we can look into it."))
  })
  expect_identical(.timeframe_not_run_fix(), ds_nr_fix)
  # No cap reached: no note.
  assign(".TIMEFRAME_MAX_CANDIDATES", old, envir = ns)
  expect_false("TS_DUPLICATE_TIMEFRAME_NOT_RUN" %in% ds_find(sh)$flags$flag)
  # The last sentence is true where the note is shown: the copied-series check has no cap and
  # runs first, whatever the cap of the timeframe check. A whole copy (X = Y) among them is
  # found with the cap at 2 as without it, with the same pairs and the same finding.
  x <- ds_wave(3000, 70)
  sh2 <- c(sh, list(X = x, Y = x))
  full <- ds_find(sh2)
  assign(".TIMEFRAME_MAX_CANDIDATES", 2L, envir = ns)
  capped <- ds_find(sh2)
  expect_true("TS_DUPLICATE_TIMEFRAME_NOT_RUN" %in% capped$flags$flag)
  expect_identical(capped$flags[capped$flags$flag == "TS_DUPLICATE_SERIES", ],
                   full$flags[full$flags$flag == "TS_DUPLICATE_SERIES", ])
  expect_identical(capped$question, full$question)
  p_capped <- .dup_series_pairs(list(Timeseries = ds_ts(sh2)))
  assign(".TIMEFRAME_MAX_CANDIDATES", old, envir = ns)
  expect_identical(p_capped, .dup_series_pairs(list(Timeseries = ds_ts(sh2))))
  expect_identical(paste(p_capped$rdi_a, p_capped$rdi_b), "X Y")
  # A failure of the check is CHECK_NOT_RUN (Critical, naming the check), not the cap note,
  # and the copied-series findings stay, as they were made before the check ran.
  testthat::local_mocked_bindings(.dup_timeframe_pairs = function(...) stop("boom"))
  a <- ds_wave(3000)
  rf <- suppressMessages(ds_find(list(A = a, B = a)))
  expect_identical(rf$flags$flag, c("TS_DUPLICATE_SERIES", "CHECK_NOT_RUN"))
  expect_identical(rf$flags$description[2], paste(
    "We could not run the check of two sensors with the same measurements for part of the time on",
    "your file: the check stopped with an error. Until it has run, your file has not been fully",
    "checked, so the submission is blocked."))
  expect_identical(rf$flags$severity[2], "CRITICAL")
  expect_identical(rf$flags$suggestion[2],
                   "Please contact the MDB team (meb-network@outlook.com), so we can look into it.")
  # Only the timeframe check failed: the copied series is the finding it always is.
  expect_identical(rf$flags[1, ], ds_find(list(A = a, B = a), timeframe = FALSE)$flags[1, ])
  # Where the series table itself cannot be made, no note is made at all (nothing was run).
  testthat::local_mocked_bindings(.dup_series_table = function(...) stop("boom"))
  expect_error(suppressMessages(ds_find(list(A = a, B = a))), "boom")
})

test_that("the note carries the contact address in force when the finding is made", {
  withr::local_options(mebr.contact = "beta_desk@example.org")
  expect_match(.dup_timeframe_not_run_flag(10L, 4L)$suggestion, "Please contact the MDB team (beta_desk@example.org), so we can look into it.",
               fixed = TRUE)
  expect_match(.check_not_run_flag("copied_timeframe")$suggestion, "Please contact the MDB team (beta_desk@example.org), so we can look into it.",
               fixed = TRUE)
  withr::local_options(mebr.contact = NULL)
  expect_identical(.dup_timeframe_not_run_flag(10L, 4L)$suggestion, ds_nr_fix)
  # The Critical copied-series advice names no team and no address: the loggers'
  # original files or whoever collected the data settle it.
  a <- ds_wave(3000)
  withr::local_options(mebr.contact = "beta_desk@example.org")
  f <- .dup_series_findings(list(Timeseries = ds_ts(list(A = a, B = a))))$flags
  expect_match(f$suggestion, paste0("If you cannot tell the measurements of the two sensors apart, you may ",
                                    "need to consult the original files of the two loggers, or whoever was ",
                                    "responsible for the data's collection.\nIf both sensors really recorded"),
               fixed = TRUE)
  expect_false(grepl("beta_desk@example.org", f$suggestion, fixed = TRUE))
})

# ---- the registries and the texts ---------------------------------------------

test_that("TS_DUPLICATE_TIMEFRAME is in the glossary, the locations and the examples, as decided", {
  g <- .FLAG_GLOSSARY$TS_DUPLICATE_TIMEFRAME
  expect_identical(g$severity, "MAJOR")
  expect_identical(g$source, "validate_duplicate_timeframe")
  expect_identical(g$description, ds_means)
  expect_identical(g$suggestion, ds_fix)
  # Where it appears: the same line as for TS_DUPLICATE_SERIES.
  loc <- paste("Timeseries sheet: the measurements of two Raw_data_identifiers, or of two columns of",
               "one; the review workbook marks their rows on the Metadata tab and lists them on the",
               "Identical measurements tab")
  expect_identical(unname(.FLAG_LOCATIONS[["TS_DUPLICATE_TIMEFRAME"]]), loc)
  expect_identical(unname(.FLAG_LOCATIONS[["TS_DUPLICATE_SERIES"]]), loc)
  # The numbers in the text are the check's own.
  expect_identical(c(.TIMEFRAME_MIN_RUN, .TIMEFRAME_MIN_DISTINCT, .TIMEFRAME_MAX_MODE), c(200L, 20L, 0.5))
  expect_true(grepl("at 200 or more consecutive times", g$description, fixed = TRUE))
  expect_true(grepl("20 or more different values", g$description, fixed = TRUE))
  # The example uses different names from the copied series' example.
  ex <- .FLAG_EXAMPLES[["TS_DUPLICATE_TIMEFRAME"]]
  expect_identical(ex, paste("Plot2_T1 and Plot7_T1 have the same value at 480 consecutive times,",
                             "but different values at their other shared times; part of one of the",
                             "two may be a copy."))
  # Its tables and what an explanation says.
  x <- mdb_flag_glossary()
  row <- x[x[["Flag code"]] == "TS_DUPLICATE_TIMEFRAME", , drop = FALSE]
  expect_identical(nrow(row), 1L)
  expect_identical(row$Severity, "MAJOR")
  expect_identical(row[["What it means"]], ds_means)
  expect_identical(row[["How to fix"]], ds_fix)
  expect_identical(row$Example, ex)
  f <- mdb_explain_flag("TS_DUPLICATE_TIMEFRAME")
  expect_false(isTRUE(f$blocks))
  expect_false(isTRUE(f$blocks_when_critical))
  expect_true(isTRUE(f$timeseries))
  # Its own text and advice are shown wherever the finding is.
  expect_true(.is_own_fix("TS_DUPLICATE_TIMEFRAME"))
  expect_true("TS_DUPLICATE_TIMEFRAME" %in% .APP_DETAIL_CODES)
  r <- ds_find(ds_pair(ds_wave(300)), md = ds_md(c("A", "B"), height = c(100, 15)))
  tail <- paste(r$flags$description, "Fix:", r$flags$suggestion)
  expect_identical(.app_finding_detail("TS_DUPLICATE_TIMEFRAME", tail), r$flags$description)
  expect_identical(.app_finding_fix("TS_DUPLICATE_TIMEFRAME", tail), ds_fix)
  # The card shows the finding's own text alone: no general line above it, no
  # example under the advice.
  e <- .flag_glossary_entry("TS_DUPLICATE_TIMEFRAME", "RAW_DATA_IDENTIFIER", "Major")
  expect_identical(e$description, "")
  expect_null(e$example)
  expect_identical(e$suggestion, ds_fix)
})

test_that("TS_DUPLICATE_TIMEFRAME_NOT_RUN is a registered Critical finding, in the approved words", {
  g <- .FLAG_GLOSSARY$TS_DUPLICATE_TIMEFRAME_NOT_RUN
  # Critical, since a file is only checked when every check has run, it blocks.
  expect_identical(g$severity, "CRITICAL")
  expect_identical(g$source, "validate_duplicate_timeframe")
  # The glossary's texts. The description does not mention an error, because a
  # check that stops with an error is CHECK_NOT_RUN, not this finding, and it
  # does not promise that the MDB team will run the check.
  expect_identical(g$description, paste(
    "The check for two sensors that have exactly the same measurements for part of the time",
    "(TS_DUPLICATE_TIMEFRAME) could not be run on the whole file: the file has more than 30,000",
    "pairs of sensors that look alike, and only the 30,000 that look most alike were compared. A",
    "file is only fully checked when every check has run, so this blocks the submission until the",
    "check has run."))
  expect_false(grepl("error in the app|MDB team has run", g$description))
  expect_true(grepl(format(.TIMEFRAME_MAX_CANDIDATES, big.mark = ","), g$description, fixed = TRUE))
  expect_identical(.FLAG_EXAMPLES[["TS_DUPLICATE_TIMEFRAME_NOT_RUN"]], paste(
    "A file with several hundred sensors has 41,250 pairs that look alike; the check compares the",
    "30,000 that look most alike and says how many it left out."))
  expect_identical(unname(.FLAG_LOCATIONS[["TS_DUPLICATE_TIMEFRAME_NOT_RUN"]]),
                   "Timeseries sheet: the measurements of all Raw_data_identifiers")
  # The glossary's How to fix is the general line; the address and the reference are in the
  # finding's own (the glossary's fixed text cannot carry them).
  expect_identical(g$suggestion, "Please contact the MDB team, so we can look into it.")
  x <- mdb_flag_glossary()
  expect_identical(x$Severity[x[["Flag code"]] == "TS_DUPLICATE_TIMEFRAME_NOT_RUN"], "CRITICAL")
  expect_true("TS_DUPLICATE_TIMEFRAME_NOT_RUN" %in% .APP_DETAIL_CODES)
  f <- mdb_explain_flag("TS_DUPLICATE_TIMEFRAME_NOT_RUN")
  expect_true(isTRUE(f$blocks))
  # Its own advice (with the address) is shown wherever the finding is.
  expect_true(.is_own_fix("TS_DUPLICATE_TIMEFRAME_NOT_RUN"))
  # The card shows the finding's own text alone, then the advice: no general line above it.
  fl <- .dup_timeframe_not_run_flag(41250L, 30000L)
  tail <- paste(fl$description, "Fix:", fl$suggestion)
  expect_identical(.app_finding_detail("TS_DUPLICATE_TIMEFRAME_NOT_RUN", tail), fl$description)
  expect_identical(.app_finding_fix("TS_DUPLICATE_TIMEFRAME_NOT_RUN", tail), ds_nr_fix)
  expect_identical(.flag_glossary_entry("TS_DUPLICATE_TIMEFRAME_NOT_RUN", "RAW_DATA_IDENTIFIER", "Critical")$description, "")
  card <- .flag_row("TIMESERIES", "RAW_DATA_IDENTIFIER", "Critical", "TS_DUPLICATE_TIMEFRAME_NOT_RUN",
                    detail = .app_finding_detail("TS_DUPLICATE_TIMEFRAME_NOT_RUN", tail),
                    fix = .app_finding_fix("TS_DUPLICATE_TIMEFRAME_NOT_RUN", tail))
  txt <- gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", paste(as.character(card), collapse = " ")))
  expect_false(grepl(g$description, txt, fixed = TRUE))
  expect_match(txt, "Your file has more pairs of sensors that look alike (41,250) than the check for two sensors that have exactly the same measurements for part of the time compares in one run (30,000)",
               fixed = TRUE)
  expect_match(txt, "Please contact the MDB team (meb-network@outlook.com), so we can look into it.", fixed = TRUE)
  expect_match(txt, "Critical", fixed = TRUE)
  # Through the error table, the PDF and _FLAGS.csv show the same advice.
  rep <- list(TIMESERIES = list(Critical = list(MISSING = character(0), ERRORS = list(
    TS_DUPLICATE_TIMEFRAME_NOT_RUN__1 = list(
      errors = data.frame(row = NA_integer_, column = "RAW_DATA_IDENTIFIER", value = NA_character_,
                          description = fl$description, suggestion = fl$suggestion,
                          stringsAsFactors = FALSE), reference = "critical"))),
    Major = list(MISSING = character(0), ERRORS = list()),
    Minor = list(MISSING = character(0), ERRORS = list())))
  et <- build_error_table(rep)
  expect_identical(et$Severity, "Critical")
  expect_identical(et$Issue, paste0(fl$description, " Fix: ", fl$suggestion))
  # A Critical finding blocks: the verdict is FAIL.
  expect_true(bexis_eval(rep))
})

test_that("no text of the findings has a dash, 'readings', 'fires' or a bare 'template'", {
  r <- ds_find(ds_pair(ds_wave(300)), md = ds_md(c("A", "B"), height = c(100, 15)))
  g <- c(.FLAG_GLOSSARY$TS_DUPLICATE_TIMEFRAME, .FLAG_GLOSSARY$TS_DUPLICATE_TIMEFRAME_NOT_RUN)
  txt <- c(r$flags$description, r$flags$suggestion, r$marks$text, unlist(r$table$Finding),
           names(r$table), unlist(g), .FLAG_EXAMPLES[["TS_DUPLICATE_TIMEFRAME"]],
           .FLAG_EXAMPLES[["TS_DUPLICATE_TIMEFRAME_NOT_RUN"]],
           .FLAG_LOCATIONS[["TS_DUPLICATE_TIMEFRAME"]],
           .dup_timeframe_not_run_flag(40000L, 30000L)$description,
           .dup_timeframe_not_run_flag(40000L, 30000L)$suggestion,
           .check_not_run_flag("copied_timeframe")$description,
           .check_not_run_flag("copied_timeframe")$suggestion,
           .dup_when_phrase(as.Date("2024-07-31"), NA_real_, as.Date("2024-07-31"), NA_real_))
  for (t in txt) {
    expect_false(grepl(paste(intToUtf8(c(0x2014L, 0x2013L), multiple = TRUE), collapse = "|"), t))
    expect_false(grepl("reading|\\bfire[sd]?\\b", t, ignore.case = TRUE))
    expect_false(grepl("(?<!submission )\\btemplate", t, perl = TRUE))
  }
})

# ---- the check from a file to the review workbook ------------------------------

test_that("a copied timeframe is a Major finding, in the report and the review workbook", {
  skip_on_cran()
  skip_if_not_installed("openxlsx")
  skip_if_not(isTRUE(rmarkdown::pandoc_available()), "pandoc unavailable")
  skip_if(!nzchar(Sys.which("xelatex")) && !nzchar(Sys.which("tectonic")),
          "no LaTeX engine available")
  dir <- withr::local_tempdir()
  md <- .ex_sheet("Metadata")
  row2 <- md[1, , drop = FALSE]
  row2$meta_id <- 2; row2$Raw_data_identifier <- "DemoPlot2_Temperature"
  row2$Logger_code <- "DemoPlot2"
  n <- 1000L; t <- as.POSIXct("2023-06-01", tz = "UTC") + (seq_len(n) - 1L) * 3600
  mk <- function(id, v) data.frame(Raw_data_identifier = id,
    Year = as.integer(format(t, "%Y")), Month = as.integer(format(t, "%m")),
    Day = as.integer(format(t, "%d")), `Time (24H)` = format(t, "%H:%M:%S"),
    clim_ts_values = v, check.names = FALSE)
  first <- md$Raw_data_identifier[1]
  v1 <- round(15 + 5 * sin(seq_len(n) / 6), 2)
  v2 <- round(15 + 5 * sin(seq_len(n) / 6 + 1), 2)
  v2[301:620] <- v1[301:620]
  .wb(dir, set = list(Metadata = rbind(md, row2),
                      `Raw time series data` = rbind(mk(first, v1), mk("DemoPlot2_Temperature", v2))))
  cfg <- function(out, ...) mdb_config(dir, out, validate_only = TRUE, reference_year = 2026L, ...)
  out <- c(withr::local_tempdir(), withr::local_tempdir())
  st <- suppressWarnings(suppressMessages(run_pipeline(cfg(out[1]))))
  # A Major finding never fails a file.
  expect_identical(unname(st$verdicts), "PASS")
  et <- build_error_table(st$batch_tr$report[["Demo"]])
  expect_identical(sum(et$Flag == "TS_DUPLICATE_TIMEFRAME"), 1L)
  expect_false(any(et$Flag == "TS_DUPLICATE_SERIES"))
  expect_identical(et$Severity[et$Flag == "TS_DUPLICATE_TIMEFRAME"], "Major")
  iss <- et$Issue[et$Flag == "TS_DUPLICATE_TIMEFRAME"]
  expect_true(startsWith(iss, ds_open1))
  expect_match(iss, paste0("\n• ", first, " ("), fixed = TRUE)
  expect_match(iss, paste(": 320 consecutive measurements, all of them the same in both sensors, from",
                          "13 June 2023 at 12:00 to 26 June 2023 at 19:00. These are 32% of the 1,000",
                          "measurements of each sensor."), fixed = TRUE)
  expect_match(iss, paste0("\n", ds_where, "\nFix: ", ds_fix), fixed = TRUE)
  # A re-check with run_revalidate (the re-check the app runs after an answer),
  # here with no answer given, keeps the finding.
  st2 <- suppressWarnings(suppressMessages(run_revalidate(st$state_after_clean, cfg(out[2]))))
  expect_identical(unname(st2$verdicts), "PASS")
  expect_identical(sum(build_error_table(st2$batch_tr$report[["Demo"]])$Flag == "TS_DUPLICATE_TIMEFRAME"), 1L)
  # The review workbook: the Summary row, the marks and the tab.
  cells <- function(path, sheet) as.data.frame(suppressMessages(readxl::read_excel(
    path, sheet = sheet, col_names = FALSE, col_types = "text",
    range = readxl::cell_limits(c(1L, 1L), c(NA, NA)), .name_repair = "minimal")))
  o3 <- withr::local_tempdir()
  utils::capture.output(suppressWarnings(suppressMessages(
    run_pipeline(mdb_config(dir, o3, reference_year = 2026L, review_only = TRUE)))))
  wbk <- list.files(o3, "_for_review[.]xlsx$", recursive = TRUE, full.names = TRUE)[1]
  s <- cells(wbk, "Summary")
  h <- which(s[[1]] == "Code")[1]
  sm <- s[(h + 1L):nrow(s), , drop = FALSE]
  names(sm) <- unlist(s[h, ], use.names = FALSE)
  sm <- sm[!is.na(sm$Code) & sm$Code == "TS_DUPLICATE_TIMEFRAME", , drop = FALSE]
  # One Summary row, filed like every other time series finding.
  expect_identical(nrow(sm), 1L)
  expect_identical(sm$Severity, "MAJOR")
  expect_identical(sm$Sheet, "TIMESERIES")
  expect_identical(sm$Column, "RAW_DATA_IDENTIFIER")
  expect_identical(sm[["Rows affected"]], "Sheet-level")
  expect_identical(sm[["Sample rows"]], "(see Description)")
  expect_match(sm$Description, "These measurements are on the time series sheet, under the", fixed = TRUE)
  tab <- cells(wbk, "METADATA")
  hdr <- unlist(tab[1, ], use.names = FALSE)
  fl <- tab[[which(hdr == "_FLAGS_")]]
  mark <- function(a, b) sprintf(paste(
    "TS_DUPLICATE_TIMEFRAME [Raw_data_identifier]: On the time series sheet, '%s' has the same value as",
    "'%s' at every time they both have a measurement from 13 June 2023 at 12:00 to 26 June 2023 at",
    "19:00 (320 consecutive measurements); at their other shared times, their values differ."), a, b)
  expect_match(fl[2], mark(first, "DemoPlot2_Temperature"), fixed = TRUE)
  expect_match(fl[3], mark("DemoPlot2_Temperature", first), fixed = TRUE)
  cm <- cells(wbk, "Identical measurements")
  hr <- which(cm[[1]] == "Pair")[1]
  expect_identical(unlist(cm[hr, ], use.names = FALSE),
                   c("Pair", "Finding", "Timeframe", "Raw_data_identifier", "Measurement and height (Metadata)",
                     "Its measurements", "Same value as the other sensor", "Share of its measurements",
                     "From", "To"))
  expect_identical(unlist(cm[hr + 1L, c(1:4, 6:10)], use.names = FALSE),
                   c("1", "TS_DUPLICATE_TIMEFRAME, Major: the same value for part of the time only", "1 of 1", first,
                     "1000", "320", "32%", "2023-06-13 12:00", "2023-06-26 19:00"))
  expect_identical(unlist(cm[hr + 2L, c(1:4, 6:10)], use.names = FALSE),
                   c("1", "TS_DUPLICATE_TIMEFRAME, Major: the same value for part of the time only", "1 of 1",
                     "DemoPlot2_Temperature", "1000", "320", "32%", "2023-06-13 12:00", "2023-06-26 19:00"))
  expect_true(all(is.na(cm[[1]][-(1:(hr + 2L))])))
  # A file with measurements of its own for the second logger has none of it.
  v3 <- round(v1 + 1.3, 2)
  .wb(dir, set = list(Metadata = rbind(md, row2),
                      `Raw time series data` = rbind(mk(first, v1), mk("DemoPlot2_Temperature", v3))))
  st3 <- suppressWarnings(suppressMessages(run_pipeline(cfg(withr::local_tempdir()))))
  expect_false(any(build_error_table(st3$batch_tr$report[["Demo"]])$Flag %in%
                     c("TS_DUPLICATE_TIMEFRAME", "TS_DUPLICATE_SERIES")))
})
