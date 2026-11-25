# Two sensors with the same readings (TS_DUPLICATE_SERIES,
# validate_duplicate_series.R).

# A long timeseries: one row per identifier and time, readings in one column.
dup_ts <- function(series, start = as.POSIXct("2021-11-04", tz = "UTC"), step = 900) {
  do.call(rbind, lapply(names(series), function(id) {
    v <- series[[id]]; t <- start + (seq_along(v) - 1L) * step
    data.frame(Raw_data_identifier = id, Year = as.integer(format(t, "%Y")),
               Month = as.integer(format(t, "%m")), Day = as.integer(format(t, "%d")),
               `Time (24H)` = format(t, "%H:%M:%S"), clim_ts_values = v,
               check.names = FALSE, stringsAsFactors = FALSE)
  }))
}
wave <- function(n, shift = 0) round(10 + 5 * sin((seq_len(n) + shift) / 20), 4)

test_that("a copied series is found, in full or in part", {
  a <- wave(500); b <- wave(500, shift = 7)
  p <- .dup_series_pairs(list(Timeseries = dup_ts(list(A = a, B = b, C = a))))
  expect_identical(nrow(p), 1L)
  expect_identical(sort(c(p$rdi_a, p$rdi_b)), c("A", "C"))
  expect_identical(c(p$overlap, p$equal), c(500L, 500L))
  # A copy of only part of a series is found too: here C holds the first 200 of
  # A's 500 measurements, so the pair's overlap is those 200 times.
  q <- .dup_series_pairs(list(Timeseries = dup_ts(list(A = a, C = a[1:200]))))
  expect_identical(nrow(q), 1L)
  expect_identical(q$overlap, 200L)
})

test_that("flat sensors, short overlaps and chance agreement are not copies", {
  flat <- rep(0, 500)
  expect_identical(nrow(.dup_series_pairs(list(Timeseries = dup_ts(list(A = flat, B = flat))))), 0L)
  a <- wave(500)
  expect_identical(nrow(.dup_series_pairs(list(Timeseries = dup_ts(list(A = a[1:80], B = a[1:80]))))), 0L)
  # Two different sensors that agree now and then.
  b <- a; b[seq(1, 500, by = 2)] <- b[seq(1, 500, by = 2)] + 0.5
  expect_identical(nrow(.dup_series_pairs(list(Timeseries = dup_ts(list(A = a, B = b))))), 0L)
  expect_identical(nrow(.dup_series_pairs(list(Metadata = data.frame(x = 1)))), 0L)
})

test_that("a copy is found among many sensors that often share a value", {
  # 30 sensors on 0 at every other timestamp (too common to count) and their own
  # wave in between; C is a copy of S01. The sampled timestamps on 0 must not
  # count against the pair.
  n <- 600; odd <- seq(1, n, by = 2)
  many <- lapply(seq_len(30), function(i) { v <- wave(n, shift = 3 * i); v[odd] <- 0; v })
  names(many) <- sprintf("S%02d", seq_len(30))
  many$C <- many$S01
  p <- .dup_series_pairs(list(Timeseries = dup_ts(many)))
  expect_identical(nrow(p), 1L)
  expect_identical(sort(c(p$rdi_a, p$rdi_b)), c("C", "S01"))
})

test_that("the series table keeps one value per timestamp and matches sheets", {
  a <- wave(300)
  t <- dup_ts(list(A = a, B = wave(300, 5)))
  # A repeated row with the same value is kept once; two different values at
  # one timestamp leave that timestamp out.
  t <- rbind(t, t[1, ], transform(t[2, ], clim_ts_values = 99))
  tb <- .dup_series_table(list(Timeseries = t))
  sa <- tb$series$sr[tb$series$rdi == "A"]
  expect_identical(nrow(tb$s[tb$s$sr == sa]), 299L)
  expect_identical(data.table::key(tb$s), c("sr", "sid"))
  # A Year that is a number on one sheet and text on another is the same year.
  t1 <- dup_ts(list(A = a)); t2 <- dup_ts(list(C = a)); t2$Year <- as.character(t2$Year)
  p <- .dup_series_pairs(list(Timeseries = t1, Timeseries2 = t2))
  expect_identical(nrow(p), 1L)
  expect_identical(p$overlap, 300L)
  # A Month "06" as text on one sheet is month 6 on the other.
  t2 <- dup_ts(list(C = a))
  t2$Month <- sprintf("%02d", t2$Month); t2$Day <- sprintf("%02d", t2$Day)
  expect_identical(nrow(.dup_series_pairs(list(Timeseries = t1, Timeseries2 = t2))), 1L)
})

test_that("in a wide timeseries each sensor column is compared", {
  t <- dup_ts(list(L1 = wave(300)))
  names(t)[names(t) == "clim_ts_values"] <- "T1"
  t$T2 <- wave(300, 3); t$T3 <- t$T1
  p <- .dup_series_pairs(list(Timeseries = t))
  expect_identical(nrow(p), 1L)
  expect_identical(sort(c(p$col_a, p$col_b)), c("T1", "T3"))
})

test_that("columns that depend on the time alone are not readings", {
  # Two loggers with their own measurements, plus an extra column equal for both
  # at each moment (row counter, day of year, date, hour, Excel date number). It
  # depends on time alone, so it must not make them look like copies.
  #
  # Only clim_ts_values is compared, so the extra column is ignored. The second
  # loop renames clim_ts_values to T1, so the sensor columns are compared
  # instead.
  n <- 1200L
  t <- dup_ts(list(A = wave(n), B = wave(n, 9)))
  tt <- as.POSIXct("2021-11-04", tz = "UTC") + (rep(seq_len(n), 2) - 1L) * 900
  extra <- list(no = rep(seq_len(n), 2), DOY = as.integer(format(tt, "%j")),
                Date = tt, Hour = as.integer(format(tt, "%H")),
                Excel = as.numeric(tt) / 86400 + 25569)
  for (nm in names(extra)) {
    x <- t; x[[nm]] <- extra[[nm]]
    expect_identical(nrow(.dup_series_pairs(list(Timeseries = x))), 0L, info = nm)
  }
  # The same on a sheet with a column per sensor: there a counter or a date
  # number is left out because it rises at every reading.
  names(t)[names(t) == "clim_ts_values"] <- "T1"
  for (nm in names(extra)) {
    x <- t; x[[nm]] <- extra[[nm]]
    expect_identical(nrow(.dup_series_pairs(list(Timeseries = x))), 0L, info = nm)
  }
})

test_that("a large group of copies of one series is found", {
  # 30 copies share every sampled value, which the too-common filter alone would
  # leave out.
  g <- stats::setNames(rep(list(wave(400)), 30), sprintf("C%02d", 1:30))
  g$X <- wave(400, 11)
  p <- .dup_series_pairs(list(Timeseries = dup_ts(g)))
  expect_identical(nrow(p), 29L)
  expect_false("X" %in% c(p$rdi_a, p$rdi_b))
})

test_that("two sensors parked on one value are not copies", {
  # Humidity on 100 except 60 readings, where the two differ; two dead channels
  # on -999 after 60 readings of their own.
  n <- 8000L; i <- seq(50L, by = 100L, length.out = 60L)
  a <- rep(100, n); a[i] <- round(60 + 30 * sin(i), 1)
  b <- a; b[i] <- a[i] - 5
  expect_identical(nrow(.dup_series_pairs(list(Timeseries = dup_ts(list(A = a, B = b))))), 0L)
  a <- c(wave(60), rep(-999, n - 60L)); b <- c(wave(60, 9), rep(-999, n - 60L))
  expect_identical(nrow(.dup_series_pairs(list(Timeseries = dup_ts(list(A = a, B = b))))), 0L)
})

test_that("an hourly copy is found beside a sensor read every quarter hour", {
  # Evenly spaced samples could all fall on the same quarter of the hour and
  # never meet an hourly sensor: here 11,997 timestamps and 3,000 samples, a
  # stride of exactly four.
  n <- 11997L; v <- wave(2999L, 5)
  t <- rbind(dup_ts(list(Q = wave(n))),
             dup_ts(list(H1 = v, H2 = v), step = 3600,
                    start = as.POSIXct("2021-11-04 00:30", tz = "UTC")))
  p <- .dup_series_pairs(list(Timeseries = t))
  expect_identical(nrow(p), 1L)
  expect_identical(sort(c(p$rdi_a, p$rdi_b)), c("H1", "H2"))
})

# The expected texts of the finding, verbatim. The Critical for one copied pair,
# whole:
dup_crit_copy1 <- paste(
  "Two sensors have the same measurements: exactly the same value at 99% or more of the times",
  "they both have a measurement. Two separate sensors almost never do that. We",
  "suspect that the measurements of one sensor were copied under the Raw_data_identifier of the",
  "other, for example when the data were put together in a spreadsheet, so that one sensor's own",
  "measurements for the times they share are missing:")
# Several copied pairs ("{N} pairs of sensors ...: in each pair, ... We suspect
# that, in each pair, ...").
dup_crit_copy_n <- function(n) paste(
  n, "pairs of sensors have the same measurements: in each pair, exactly the same value at",
  "99% or more of the times the two both have a measurement. Two separate sensors almost never do",
  "that. We suspect that, in each pair, the measurements of one sensor were copied",
  "under the Raw_data_identifier of the other, for example when the data were put together in a",
  "spreadsheet, so that one sensor's own measurements for the times they share are missing:")
dup_crit_twice1 <- paste(
  "Two sensors have the same measurements: exactly the same value at 99% or more of the times",
  "they both have a measurement. Two separate sensors almost never do that. We",
  "suspect that one sensor was entered twice, under two Raw_data_identifiers whose Metadata rows",
  "are the same apart from the Raw_data_identifier and meta_id:")
dup_crit_cols1 <- paste(
  "Two sensors have the same measurements: exactly the same value at 99% or more of the times",
  "they both have a measurement. Two separate sensors almost never do that. We",
  "suspect that one column of measurements of a Raw_data_identifier was copied into another of",
  "its columns:")
# Copied and entered twice.
dup_crit_both_n <- function(n) paste(
  n, "pairs of sensors have the same measurements: in each pair, exactly the same value at",
  "99% or more of the times the two both have a measurement. Two separate sensors almost never do",
  "that. We suspect two things, listed separately below: in some pairs the",
  "measurements of one sensor were copied under the Raw_data_identifier of the other, for example",
  "when the data were put together in a spreadsheet; in others one sensor was entered twice, under",
  "two Raw_data_identifiers whose Metadata rows are the same apart from the Raw_data_identifier and",
  "meta_id:")
# The Major, after a No: one list, nothing to change.
dup_major1 <- paste(
  "Two sensors have the same measurements: exactly the same value at 99% or more of the times",
  "they both have a measurement. Such a match usually means one sensor's measurements were",
  "copied under the other sensor's Raw_data_identifier, but you confirmed that the sensors really",
  "recorded these values:")
dup_major_n <- function(n) paste(
  n, "pairs of sensors have the same measurements: in each pair, exactly the same value at",
  "99% or more of the times the two both have a measurement. Such a match usually means one",
  "sensor's measurements were copied under the other sensor's Raw_data_identifier, but you",
  "confirmed that the sensors really recorded these values:")
# The Major's How to fix: nothing to change in the file.
dup_fix_major <- paste("Nothing to change in your file: your answer is recorded in the report. If",
                       "a pair turns out to be a copy after all, please correct your file and",
                       "upload it again.")
# The copy line, which sensor each line means, how to tell the real one, and what
# to do with the other one's rows.
dup_fix_copy <- paste("For each pair, please find out which of the two sensors actually recorded",
                      "these measurements, for example by comparing them with the original data",
                      "file of each logger. Keep the measurements under that sensor's",
                      "Raw_data_identifier. For the other sensor, replace the copied measurements",
                      "with its own measurements for those times, under the Raw_data_identifier on",
                      "its Metadata row. If its own measurements are unavailable: when the copied",
                      "measurements are all it has, remove them and its Metadata row, as a Metadata",
                      "row without measurements also blocks the submission; otherwise remove only",
                      "the copied ones, and keep the rest of its measurements and its Metadata row.")
# The advice lines for a sensor entered twice and for two columns of one
# identifier. The two-columns line starts with its own label ("Two columns of
# one identifier:"), which the glossary adds to the other lines instead.
dup_fix_twice <- paste("The same sensor appears to have been entered twice: the two Metadata rows are",
                       "the same apart from the Raw_data_identifier and meta_id, and so are the",
                       "measurements. Please keep one of the two Raw_data_identifiers, for example the",
                       "one your original data file uses, and remove the measurements and the Metadata",
                       "row of the other.")
dup_fix_cols <- paste("Two columns of one identifier: please find out which of the two columns holds its",
                      "own sensor's measurements, for example by comparing them with the original data",
                      "file of the logger. In the other column, replace the copied measurements with",
                      "that column's own measurements for those times. If that column's own",
                      "measurements are unavailable, remove only the copied measurements from that",
                      "column; if the column then has no measurements left at all, remove its",
                      "Metadata row as well.")
# The contact line names no team and no address, because only the loggers'
# original files or the people who collected the data can settle it.
dup_fix_contact <- paste("If you cannot tell the measurements of the two sensors apart, you may need to",
                         "consult the original files of the two loggers, or whoever was responsible for",
                         "the data's collection.")
# The last line of the Critical's advice, never numbered.
dup_fix_review <- paste("If both sensors really recorded these values, please say so for that pair",
                        "on the Review tab: the finding then becomes Major and no longer blocks the",
                        "submission.")
# The Critical's advice ends with both, after the line(s) per kind of pair.
dup_fix_close <- paste(dup_fix_contact, dup_fix_review, sep = "\n")
# The line both findings end with, under the list of pairs, the "and columns"
# form when a pair is two columns of one identifier. When the shared
# measurements were taken and how much of each sensor they are, for the 300-row
# fixture of the pipeline tests below.
dup_when300 <- paste(", from 1 June 2023 at 00:00 to 13 June 2023 at 11:00. These are all the measurements",
                     "of both sensors.")
dup_where <- paste("These measurements are on the time series sheet, under the Raw_data_identifiers",
                   "listed above; each sensor is described on its Metadata row.")
dup_where_cols <- paste("These measurements are on the time series sheet, under the",
                        "Raw_data_identifiers and columns listed above; each sensor is described on",
                        "its Metadata row.")
# Every pair two columns of one identifier.
dup_where_cols_only <- paste("These measurements are on the time series sheet, in the columns named",
                             "above; each sensor is described on its Metadata row.")
dup_md <- function(ids, logger = ids, meas = "TEMPERATURE", height = 100)
  data.frame(meta_id = seq_along(ids), Raw_data_identifier = ids, Logger_code = logger,
             Microclimate_measurement = meas, Sensor_height = height,
             stringsAsFactors = FALSE)

test_that("one copied pair: the approved description and advice, with measurement and height", {
  a <- wave(500)
  sh <- list(Metadata = dup_md(c("A", "B", "C"), height = c(100, 15, -6)),
             Timeseries = dup_ts(list(A = a, B = wave(500, 9), C = a)))
  f <- .dup_series_flag(sh)
  expect_identical(f$severity, "CRITICAL")
  expect_identical(f$flag, "TS_DUPLICATE_SERIES")
  expect_identical(f$description, paste0(dup_crit_copy1, "\n",
    "• A (Temperature, +100 cm) and C (Temperature, -6 cm): 500 measurements at the same times, all of them the same in both sensors, from 4 November 2021 at 00:00 to 9 November 2021 at 04:45. These are all the measurements of both sensors.\n",
    dup_where))
  # One kind: its line alone, no opening line and no number.
  expect_identical(f$suggestion, paste(dup_fix_copy, dup_fix_close, sep = "\n"))
  # The report, the review workbook and the app split the description from the
  # advice on the first " Fix: " (.split_own_fix in flags.R), so the description
  # must not contain it.
  expect_false(grepl(" Fix: ", f$description, fixed = TRUE))
  for (txt in c(f$description, f$suggestion)) {
    expect_false(grepl("reading", txt, ignore.case = TRUE))
    expect_false(grepl("—", txt, fixed = TRUE))
  }
  expect_identical(.dup_meta_same(sh$Metadata, "A", "C"), FALSE)
  expect_true(is.na(.dup_meta_same(sh$Metadata, "A", "Z")))
  expect_null(.dup_series_flag(list(Metadata = sh$Metadata, Timeseries = dup_ts(list(A = a)))))
  # Not equal on every shared timestamp: the bullet counts the equal ones.
  b <- a; b[c(10, 20)] <- b[c(10, 20)] + 1
  expect_match(.dup_series_flag(list(Metadata = dup_md(c("A", "B")),
                                     Timeseries = dup_ts(list(A = a, B = b))))$description,
               paste0(": 500 measurements at the same times, 498 of them the same in both sensors, from 4 November 2021 at 00:00 to 9 November 2021 at 04:45. These are all the measurements of both sensors.\n", dup_where, "$"), fixed = FALSE)
})

test_that("every pair is listed, the count in the opening", {
  # Five copies of one series: ten pairs, all of them listed.
  many <- stats::setNames(rep(list(wave(500)), 5), LETTERS[1:5])
  d <- .dup_series_flag(list(Metadata = dup_md(LETTERS[1:5], height = 1:5 * 10),
                             Timeseries = dup_ts(many)))$description
  l <- strsplit(d, "\n", fixed = TRUE)[[1]]
  expect_identical(l[1], dup_crit_copy_n(10))
  # The opening, the ten pairs, and the line saying where the measurements are.
  expect_length(l, 12L)
  expect_true(all(startsWith(l[2:11], "• ")))
  expect_identical(l[12], dup_where)
  expect_false(grepl("more, all listed", d, fixed = TRUE))
  expect_true("• D (Temperature, +40 cm) and E (Temperature, +50 cm): 500 measurements at the same times, all of them the same in both sensors, from 4 November 2021 at 00:00 to 9 November 2021 at 04:45. These are all the measurements of both sensors." %in% l)
})

test_that("the pairs come in the order the sensors come in the file", {
  a <- wave(500); b <- wave(500, 9)
  p <- .dup_series_pairs(list(Timeseries = dup_ts(list(X = a, P = b, Y = a, Q = b, Z = a))))
  expect_identical(paste(p$rdi_a, p$rdi_b), c("X Y", "X Z", "P Q", "Y Z"))
})

test_that("a sensor entered twice gets its own advice, numbered beside a copy", {
  a <- wave(500)
  # A and C: Metadata the same apart from the identifier and meta_id.
  md <- dup_md(c("A", "B", "C"), logger = c("L1", "L2", "L1"))
  sh <- list(Metadata = md, Timeseries = dup_ts(list(A = a, B = wave(500, 9), C = a)))
  expect_true(.dup_meta_same(md, "A", "C"))
  f <- .dup_series_flag(sh)
  expect_identical(f$description, paste0(dup_crit_twice1, "\n",
    "• A (Temperature, +100 cm) and C (Temperature, +100 cm): 500 measurements at the same times, all of them the same in both sensors, from 4 November 2021 at 00:00 to 9 November 2021 at 04:45. These are all the measurements of both sensors.\n",
    dup_where))
  # The only kind found: its line alone, without a number, then the Review tab
  # line. A finding with only this kind has no contact line.
  expect_identical(f$suggestion, paste(dup_fix_twice, dup_fix_review, sep = "\n"))
  # With a copy as well (D, another logger): an opening line and numbered lines.
  sh$Metadata <- rbind(md, dup_md("D", logger = "L4"))
  sh$Timeseries <- dup_ts(list(A = a, B = wave(500, 9), C = a, D = wave(500, 9)))
  f <- .dup_series_flag(sh)
  expect_match(f$description, "^2 pairs of sensors have the same measurements")
  expect_identical(f$suggestion, paste(
    "We found two kinds of problem in your measurements:",
    paste("1.", dup_fix_copy), paste("2.", dup_fix_twice), dup_fix_close, sep = "\n"))
  # The pairs under a heading per kind, copied first.
  expect_identical(f$description, paste(
    dup_crit_both_n(2),
    "Copied (1):",
    "• B (Temperature, +100 cm) and D (Temperature, +100 cm): 500 measurements at the same times, all of them the same in both sensors, from 4 November 2021 at 00:00 to 9 November 2021 at 04:45. These are all the measurements of both sensors.",
    "Entered twice (1):",
    "• A (Temperature, +100 cm) and C (Temperature, +100 cm): 500 measurements at the same times, all of them the same in both sensors, from 4 November 2021 at 00:00 to 9 November 2021 at 04:45. These are all the measurements of both sensors.",
    dup_where, sep = "\n"))
})

test_that("on a sheet with a column per sensor the finding names the columns", {
  a <- wave(500)
  w <- dup_ts(list(L1 = a)); names(w)[names(w) == "clim_ts_values"] <- "T1"
  w$T2 <- wave(500, 4); w$T3 <- w$T1
  # One Metadata row per sensor, told apart by Sensor_code (a TMS-4).
  md <- data.frame(meta_id = 1:3, Raw_data_identifier = "L1", Logger_code = "L1",
                   Sensor_code = c("T1", "T2", "T3"), Microclimate_measurement = "TEMPERATURE",
                   Sensor_height = c(-6, 2, 15), stringsAsFactors = FALSE)
  f <- .dup_series_flag(list(Metadata = md, Timeseries = w))
  # Two columns of one identifier: two sensors, never one entered twice.
  expect_identical(f$description, paste0(dup_crit_cols1, "\n",
    "• L1, column T1 (Temperature, -6 cm) and L1, column T3 (Temperature, +15 cm): ",
    "500 measurements at the same times, all of them the same in both sensors, from 4 November 2021 at 00:00 to 9 November 2021 at 04:45. These are all the measurements of both sensors.\n", dup_where_cols_only))
  # The only kind found: its line keeps its label, the contact line and the
  # Review tab line close it, never numbered.
  expect_identical(f$suggestion, paste(dup_fix_cols, dup_fix_close, sep = "\n"))
  # Beside a copy: numbered, with its name.
  w2 <- dup_ts(list(L2 = a)); names(w2)[names(w2) == "clim_ts_values"] <- "T1"
  w2$T2 <- wave(500, 8); w2$T3 <- wave(500, 12)
  md2 <- transform(md, meta_id = 4:6, Raw_data_identifier = "L2", Logger_code = "L2")
  f <- .dup_series_flag(list(Metadata = rbind(md, md2), Timeseries = rbind(w, w2)))
  expect_match(f$description,
               "• L1, column T1 (Temperature, -6 cm) and L2, column T1 (Temperature, -6 cm): ",
               fixed = TRUE)
  # Under their headings, the column pairs last.
  l <- strsplit(f$description, "\n", fixed = TRUE)[[1]]
  # The two kinds joined as the sentence for copies and sensors entered twice
  # joins them.
  expect_identical(l[1], paste(
    "3 pairs of sensors have the same measurements: in each pair, exactly the same value at",
    "99% or more of the times the two both have a measurement. Two separate sensors almost never do",
    "that. We suspect two things, listed separately below: in some pairs the",
    "measurements of one sensor were copied under the Raw_data_identifier of the other, for example",
    "when the data were put together in a spreadsheet; in others one column of measurements of a",
    "Raw_data_identifier was copied into another of its columns:"))
  expect_identical(l[!startsWith(l, "• ")][-1],
                   c("Copied (2):", "Two columns of one identifier (1):", dup_where_cols))
  expect_identical(l[length(l) - 2L], "Two columns of one identifier (1):")
  expect_identical(l[length(l) - 1L], paste("• L1, column T1 (Temperature, -6 cm) and L1, column T3",
                                            "(Temperature, +15 cm): 500 measurements at the same times, all of them the same in both sensors, from 4 November 2021 at 00:00 to 9 November 2021 at 04:45. These are all the measurements of both sensors."))
  # A pair of two columns of one identifier is among them: the "and columns" form.
  expect_identical(l[length(l)], dup_where_cols)
  expect_identical(f$suggestion, paste(
    "We found two kinds of problem in your measurements:", paste("1.", dup_fix_copy),
    paste("2.", dup_fix_cols), dup_fix_close, sep = "\n"))
  # The Metadata matched by an identifier with the column's name added.
  md3 <- data.frame(Raw_data_identifier = c("L1_T1", "L1_T3"), Microclimate_measurement =
                      "SOIL_MOISTURE", Sensor_height = c(-6, -14), stringsAsFactors = FALSE)
  expect_identical(.dup_sensor_words(md3, c("L1", "L1"), c("T1", "T3")),
                   c("Soil moisture, -6 cm", "Soil moisture, -14 cm"))
})

test_that("what the bullet says when Metadata lacks a sensor, a measurement or a height", {
  md <- data.frame(Raw_data_identifier = c("A", "B", "C", "C", "D", "E"),
                   Microclimate_measurement = c(NA, "TEMPERATURE", "TEMPERATURE",
                                                "RELATIVE_HUMIDITY", "Temp.", "TEMPERATURE"),
                   Sensor_height = c("10", NA, "0", "0.5", "-2.50", "10cm"),
                   stringsAsFactors = FALSE)
  # A missing height is "sensor height unknown".
  expect_identical(.dup_sensor_words(md, c("A", "B", "C", "D", "E", "Z"), "clim_ts_values"),
                   c("measurement unknown, +10 cm", "Temperature, sensor height unknown",
                     "Temperature or Relative humidity, 0 cm or +0.5 cm",
                     "Temp., -2.5 cm", "Temperature, 10cm", "not in Metadata"))
  # As the bullet shows it.
  f <- .dup_series_flag(list(Metadata = md[md$Raw_data_identifier %in% c("A", "B"), ],
                             Timeseries = dup_ts(list(A = wave(500), B = wave(500)))))
  expect_match(f$description, paste("• A (measurement unknown, +10 cm) and B (Temperature,",
                                    "sensor height unknown): 500 measurements at the same times, all of them the same in both sensors, from 4 November 2021 at 00:00 to 9 November 2021 at 04:45. These are all the measurements of both sensors."),
               fixed = TRUE)
  expect_false(grepl("(Temperature, height unknown)", f$description, fixed = TRUE))
  expect_identical(.dup_sensor_words(NULL, "A", "clim_ts_values"), "not in Metadata")
  expect_identical(.dup_sensor_words(md["Sensor_height"], "A", "clim_ts_values"),
                   "not in Metadata")
  # Without a Metadata sheet the pair is still named.
  f <- .dup_series_flag(list(Timeseries = dup_ts(list(A = wave(500), C = wave(500)))))
  expect_match(f$description,
               "• A (not in Metadata) and C (not in Metadata): 500 measurements at the same times, all of them the same in both sensors, from 4 November 2021 at 00:00 to 9 November 2021 at 04:45. These are all the measurements of both sensors.",
               fixed = TRUE)
})

test_that("the Findings tab shows which sensors the finding is about", {
  f <- .dup_series_flag(list(Timeseries = dup_ts(list(A = wave(500), C = wave(500)))))
  expect_identical(.app_finding_detail("TS_DUPLICATE_SERIES",
                                       paste(f$description, "Fix:", f$suggestion)),
                   f$description)
  expect_identical(.app_finding_fix("TS_DUPLICATE_SERIES",
                                    paste(f$description, "Fix:", f$suggestion)),
                   c(dup_fix_copy, dup_fix_contact, dup_fix_review))
})

test_that("a copied series fails the check, and the re-check too", {
  skip_on_cran()
  dir <- withr::local_tempdir()
  md <- .ex_sheet("Metadata")
  row2 <- md[1, , drop = FALSE]
  row2$meta_id <- 2; row2$Raw_data_identifier <- "DemoPlot2_Temperature"
  row2$Logger_code <- "DemoPlot2"
  n <- 300L; t <- as.POSIXct("2023-06-01", tz = "UTC") + (seq_len(n) - 1L) * 3600
  mk <- function(id, v) data.frame(Raw_data_identifier = id,
    Year = as.integer(format(t, "%Y")), Month = as.integer(format(t, "%m")),
    Day = as.integer(format(t, "%d")), `Time (24H)` = format(t, "%H:%M:%S"),
    clim_ts_values = v, check.names = FALSE)
  v <- round(15 + 5 * sin(seq_len(n) / 6), 2)
  ts <- rbind(mk(md$Raw_data_identifier[1], v), mk("DemoPlot2_Temperature", v))
  # The sheet also gets a row counter: a column "no" that runs from 1 to 300 for
  # each of the two identifiers. Only clim_ts_values is compared, so the counter
  # is never taken for a sensor's measurements. The report still has one
  # copied-series finding (TS_DUPLICATE_SERIES), and the lines below check that
  # it names the pair whose measurements are the same.
  ts$no <- rep(seq_len(n), 2)
  .wb(dir, set = list(Metadata = rbind(md, row2), `Raw time series data` = ts))
  cfg <- function(out) mdb_config(dir, out, validate_only = TRUE, reference_year = 2026L)
  out <- c(withr::local_tempdir(), withr::local_tempdir(), withr::local_tempdir())
  st <- suppressWarnings(suppressMessages(run_pipeline(cfg(out[1]))))
  expect_identical(unname(st$verdicts), "FAIL")
  et <- build_error_table(st$batch_tr$report[["Demo"]])
  expect_identical(sum(et$Flag == "TS_DUPLICATE_SERIES"), 1L)
  expect_identical(et$Severity[et$Flag == "TS_DUPLICATE_SERIES"], "Critical")
  # The file's own pair and advice reach the report.
  iss <- et$Issue[et$Flag == "TS_DUPLICATE_SERIES"]
  expect_match(iss, paste0("\n• ", md$Raw_data_identifier[1], " ("), fixed = TRUE)
  expect_match(iss, "and DemoPlot2_Temperature (", fixed = TRUE)
  # The advice from a line of its own, after the last pair (.join_fix).
  expect_match(iss, paste0(": 300 measurements at the same times, all of them the same in both sensors", dup_when300, "\n", dup_where,
                           "\nFix: For each pair, please find out"), fixed = TRUE)
  st2 <- suppressWarnings(suppressMessages(run_revalidate(st$state_after_clean, cfg(out[2]))))
  expect_identical(unname(st2$verdicts), "FAIL")
  # With readings of its own, the second logger passes this check.
  ts$clim_ts_values[ts$Raw_data_identifier == "DemoPlot2_Temperature"] <- round(v + 1.3, 2)
  .wb(dir, set = list(Metadata = rbind(md, row2), `Raw time series data` = ts))
  st3 <- suppressWarnings(suppressMessages(run_pipeline(cfg(out[3]))))
  et3 <- build_error_table(st3$batch_tr$report[["Demo"]])
  expect_false(any(et3$Flag == "TS_DUPLICATE_SERIES"))
})

test_that("the finding is in the glossary, the examples and the locations", {
  # Critical, and Major for a pair answered "not a copy".
  expect_identical(.FLAG_GLOSSARY$TS_DUPLICATE_SERIES$severity, "CRITICAL/MAJOR")
  expect_true(nzchar(.FLAG_EXAMPLES[["TS_DUPLICATE_SERIES"]]))
  expect_true(nzchar(.FLAG_LOCATIONS[["TS_DUPLICATE_SERIES"]]))
  for (txt in c(.FLAG_GLOSSARY$TS_DUPLICATE_SERIES$description,
                .FLAG_GLOSSARY$TS_DUPLICATE_SERIES$suggestion))
    expect_false(grepl("—", txt, fixed = TRUE))
  # The general advice never leaves a Metadata row without its series either,
  # the file's own advice says so too (above). Only the shared times are
  # removed; the row goes only with the last of the sensor's own measurements.
  expect_match(.glossary_suggestion("TS_DUPLICATE_SERIES", "CRITICAL"),
               "keep the rest of its measurements and its Metadata row", fixed = TRUE)
  expect_match(.glossary_suggestion("TS_DUPLICATE_SERIES", "CRITICAL"),
               "a Metadata row without measurements also blocks the submission", fixed = TRUE)
  # "measurements", not "readings", in "Where it appears" and the example too.
  expect_identical(.FLAG_LOCATIONS[["TS_DUPLICATE_SERIES"]],
                   paste("Timeseries sheet: the measurements of two Raw_data_identifiers, or of two",
                         "columns of one; the review workbook marks their rows on the Metadata tab and",
                         "lists them on the Identical measurements tab"))
  expect_identical(.FLAG_EXAMPLES[["TS_DUPLICATE_SERIES"]], paste(
    "Site3_T1 and Site4_T1 have the same value at all 20,904 times they both have a measurement;",
    "one of the two is most likely a copy."))
  expect_identical(.FLAG_EXAMPLES[["TS_TIME_NOT_DISTINCT"]], paste(
    "Four measurements all dated 2020-03-15 with TIME blank or 00:00 collapse onto one moment;",
    "add the real time of day."))
})

# The general advice follows the card's lines: one labelled paragraph per case,
# made of the card's own lines, then the contact line without the address and the
# Review tab line, verbatim.
dup_gl_fix <- paste(
  paste("Two Raw_data_identifiers:", dup_fix_copy),
  paste("One sensor entered twice:", dup_fix_twice),
  dup_fix_cols,
  dup_fix_contact,
  dup_fix_review, sep = "\n")

test_that("the glossary's How to fix: the copy advice when Critical, the Major's own when Major", {
  expect_identical(.glossary_suggestion("TS_DUPLICATE_SERIES", "CRITICAL"), dup_gl_fix)
  # The Major row: the Major finding's own How to fix, the same words as the
  # finding gives.
  expect_identical(.glossary_suggestion("TS_DUPLICATE_SERIES", "Major"), dup_fix_major)
  expect_identical(.DUP_MAJOR_FIX, dup_fix_major)
  expect_identical(.flag_glossary_lookup("TS_DUPLICATE_SERIES", "MAJOR")$suggestion, dup_fix_major)
  expect_false(grepl("reading|replace the copy", dup_gl_fix, ignore.case = TRUE))
  # The tables: one row per tier, each with its own advice. The Major row does
  # not repeat the Critical's example, which states the copy suspicion.
  x <- mdb_flag_glossary()
  row <- x[x[["Flag code"]] == "TS_DUPLICATE_SERIES", , drop = FALSE]
  expect_identical(row$Severity, c("CRITICAL", "MAJOR"))
  expect_identical(row[["How to fix"]], c(dup_gl_fix, dup_fix_major))
  # The Major row has an example of its own.
  dup_major_example <- paste(
    "Site3_T1 and Site4_T1 have the same value at all 20,904 times they both have a measurement;",
    "the submitter answered that both sensors really recorded these values.")
  expect_identical(row$Example, c(.FLAG_EXAMPLES[["TS_DUPLICATE_SERIES"]], dup_major_example))
  expect_identical(.glossary_example("TS_DUPLICATE_SERIES", "CRITICAL"),
                   .FLAG_EXAMPLES[["TS_DUPLICATE_SERIES"]])
  expect_identical(.glossary_example("TS_DUPLICATE_SERIES", "MAJOR"), dup_major_example)
  expect_identical(.glossary_example("TS_DUPLICATE_SERIES", "CRITICAL/MAJOR"),
                   .FLAG_EXAMPLES[["TS_DUPLICATE_SERIES"]])
  expect_identical(.glossary_example("TS_DUPLICATE_SERIES"), .FLAG_EXAMPLES[["TS_DUPLICATE_SERIES"]])
  expect_identical(.glossary_example("NO_SUCH_FLAG", "MAJOR"), "")
  # Every other flag's example on every one of its rows.
  other <- x[x[["Flag code"]] != "TS_DUPLICATE_SERIES", , drop = FALSE]
  expect_identical(other$Example, vapply(other[["Flag code"]], function(c)
    if (c %in% names(.FLAG_EXAMPLES)) .FLAG_EXAMPLES[[c]] else "", character(1), USE.NAMES = FALSE))
  # The master glossary and the review workbook's Glossary tab: the same rows.
  m <- flag_glossary_df("TS_DUPLICATE_SERIES")
  expect_identical(m$suggestion, c(dup_gl_fix, dup_fix_major))
  gl <- .glossary_descriptions_fired(.build_glossary_for_codes("TS_DUPLICATE_SERIES"),
                                     "TS_DUPLICATE_SERIES", "MAJOR")
  expect_identical(gl$suggestion, dup_fix_major)
  # mdb_explain_flag() gives each under its tier.
  expect_identical(mdb_explain_flag("TS_DUPLICATE_SERIES")$suggestion,
                   c(CRITICAL = dup_gl_fix, MAJOR = dup_fix_major))
})

# ---- "not a copy", per pair --------------------------------------------------
# Two sensors under one snow cover can record the same values; the submitter
# says so per pair, and those pairs are a Major finding with the same code and a
# text of its own. The app half is in test-app-dup-series.R.

test_that("a pair answered not a copy is a Major finding in its own words; the others stay Critical", {
  a <- wave(500); b <- wave(500, 9)
  sh <- list(Metadata = dup_md(c("A", "B", "C", "D"), logger = c("L1", "L2", "L3", "L4"),
                               height = c(100, 15, -6, 30)),
             Timeseries = dup_ts(list(A = a, B = b, C = a, D = b)))
  ac <- "• A (Temperature, +100 cm) and C (Temperature, -6 cm): 500 measurements at the same times, all of them the same in both sensors, from 4 November 2021 at 00:00 to 9 November 2021 at 04:45. These are all the measurements of both sensors."
  bd <- "• B (Temperature, +15 cm) and D (Temperature, +30 cm): 500 measurements at the same times, all of them the same in both sensors, from 4 November 2021 at 00:00 to 9 November 2021 at 04:45. These are all the measurements of both sensors."
  # No answer: one Critical with both pairs, and both asked about.
  f0 <- .dup_series_findings(sh)
  expect_identical(f0$flags$severity, "CRITICAL")
  expect_identical(f0$flags$description, paste(dup_crit_copy_n(2), ac, bd, dup_where, sep = "\n"))
  expect_length(f0$question, 2L)
  expect_identical(f0$question[[1]]$key, "A|clim_ts_values|C|clim_ts_values")
  expect_identical(c(f0$question[[1]]$a, f0$question[[1]]$b), c("A", "C"))
  # The pair as the finding's bullet gives it.
  expect_identical(paste0("• ", f0$question[[1]]$pair), ac)
  expect_identical(paste0("• ", f0$question[[2]]$pair), bd)
  # A and C not a copy: they leave the Critical for a Major one; B and D stay.
  f1 <- .dup_series_findings(sh, not_copies = "A|clim_ts_values|C|clim_ts_values")
  expect_identical(f1$flags$severity, c("CRITICAL", "MAJOR"))
  expect_identical(f1$flags$flag, rep("TS_DUPLICATE_SERIES", 2L))
  expect_identical(f1$flags$description[1], paste(dup_crit_copy1, bd, dup_where, sep = "\n"))
  # The Major after a No: the confirmation, not the suspicion, and nothing to
  # change in the file. It ends with the same line.
  expect_identical(f1$flags$description[2], paste(dup_major1, ac, dup_where, sep = "\n"))
  expect_identical(f1$flags$suggestion, c(paste(dup_fix_copy, dup_fix_close, sep = "\n"), dup_fix_major))
  expect_length(f1$question, 1L)
  expect_identical(f1$question[[1]]$key, "B|clim_ts_values|D|clim_ts_values")
  # Every pair not a copy: the Major alone, nothing left to ask.
  f2 <- .dup_series_findings(sh, c("A|clim_ts_values|C|clim_ts_values",
                                   "B|clim_ts_values|D|clim_ts_values"))
  expect_identical(f2$flags$severity, "MAJOR")
  expect_identical(f2$flags$description, paste(dup_major_n(2), ac, bd, dup_where, sep = "\n"))
  expect_identical(f2$flags$suggestion, dup_fix_major)
  for (txt in c(f2$flags$description, f2$flags$suggestion)) {
    expect_false(grepl("suspect", txt, fixed = TRUE))
    expect_false(grepl("—", txt, fixed = TRUE))
  }
  expect_length(f2$question, 0L)
  # Either side first, or the two identifiers alone, name the pair too.
  expect_identical(.dup_series_flag(sh, "C|clim_ts_values|A|clim_ts_values")$severity,
                   c("CRITICAL", "MAJOR"))
  expect_identical(.dup_series_flag(sh, "C|A")$severity, c("CRITICAL", "MAJOR"))
  # A key that names no pair changes nothing.
  expect_identical(.dup_series_flag(sh, c("A|B", "Z|clim_ts_values|C|clim_ts_values", NA, ""))$severity,
                   "CRITICAL")
})

test_that("each of the two findings gives the advice for its own pairs", {
  a <- wave(500); b <- wave(500, 9)
  # A and C: the same sensor entered twice; B and D: a copy.
  md <- dup_md(c("A", "B", "C", "D"), logger = c("L1", "L2", "L1", "L4"))
  sh <- list(Metadata = md, Timeseries = dup_ts(list(A = a, B = b, C = a, D = b)))
  expect_identical(.dup_series_flag(sh)$suggestion, paste(
    "We found two kinds of problem in your measurements:",
    paste("1.", dup_fix_copy), paste("2.", dup_fix_twice), dup_fix_close, sep = "\n"))
  f <- .dup_series_flag(sh, "B|D")
  expect_identical(f$severity, c("CRITICAL", "MAJOR"))
  # The Critical's advice for its own kind; the Major's line alone.
  expect_identical(f$suggestion, c(paste(dup_fix_twice, dup_fix_review, sep = "\n"), dup_fix_major))
  # Each Critical splits its own pairs: the one with both kinds under headings,
  # a one-kind finding without.
  ac <- "• A (Temperature, +100 cm) and C (Temperature, +100 cm): 500 measurements at the same times, all of them the same in both sensors, from 4 November 2021 at 00:00 to 9 November 2021 at 04:45. These are all the measurements of both sensors."
  bd <- "• B (Temperature, +100 cm) and D (Temperature, +100 cm): 500 measurements at the same times, all of them the same in both sensors, from 4 November 2021 at 00:00 to 9 November 2021 at 04:45. These are all the measurements of both sensors."
  both <- .dup_series_findings(sh)
  expect_identical(both$flags$description, paste(dup_crit_both_n(2),
                                                 "Copied (1):", bd, "Entered twice (1):", ac,
                                                 dup_where, sep = "\n"))
  expect_identical(f$description, c(paste(dup_crit_twice1, ac, dup_where, sep = "\n"),
                                    paste(dup_major1, bd, dup_where, sep = "\n")))
  # The Major keeps one list whatever the kinds, without headings.
  all_no <- .dup_series_findings(sh, c("A|C", "B|D"))$flags
  expect_identical(all_no$severity, "MAJOR")
  expect_identical(all_no$description, paste(dup_major_n(2), ac, bd, dup_where, sep = "\n"))
  expect_identical(all_no$suggestion, dup_fix_major)
  # The question keeps one list, in pair order.
  expect_identical(vapply(both$question, `[[`, "", "key"),
                   c("A|clim_ts_values|C|clim_ts_values", "B|clim_ts_values|D|clim_ts_values"))
})

# A wide timeseries sheet: one row per identifier and time, a column per
# sensor (`cols`, each a list of identifier = values).
dup_wide <- function(cols) {
  ids <- names(cols[[1]])
  do.call(rbind, lapply(ids, function(id) {
    w <- dup_ts(stats::setNames(list(cols[[1]][[id]]), id))
    w$clim_ts_values <- NULL
    for (cn in names(cols)) w[[cn]] <- cols[[cn]][[id]]
    w
  }))
}

test_that("the Critical says what we suspect for every kind it holds, one or several pairs", {
  a <- wave(500); b <- wave(500, 9); c3 <- wave(500, 4)
  # Several pairs of one kind: "in each pair", as in the copy sentence for
  # several pairs.
  twice <- .dup_series_flag(list(Metadata = dup_md(c("A", "B", "C", "D"), logger = c("L1", "L2", "L1", "L2")),
                                 Timeseries = dup_ts(list(A = a, B = b, C = a, D = b))))
  expect_identical(strsplit(twice$description, "\n", fixed = TRUE)[[1]][1], paste(
    "2 pairs of sensors have the same measurements: in each pair, exactly the same value at",
    "99% or more of the times the two both have a measurement. Two separate sensors almost never do",
    "that. We suspect that, in each pair, one sensor was entered twice, under two",
    "Raw_data_identifiers whose Metadata rows are the same apart from the Raw_data_identifier and",
    "meta_id:"))
  expect_false(grepl("Entered twice (", twice$description, fixed = TRUE))
  expect_identical(twice$suggestion, paste(dup_fix_twice, dup_fix_review, sep = "\n"))
  cols <- .dup_series_flag(list(Metadata = dup_md(c("X", "Y")),
                                Timeseries = dup_wide(list(T1 = list(X = a, Y = b), T2 = list(X = a, Y = b)))))
  expect_identical(cols$description, paste(paste(
    "2 pairs of sensors have the same measurements: in each pair, exactly the same value at",
    "99% or more of the times the two both have a measurement. Two separate sensors almost never do",
    "that. We suspect that, in each pair, one column of measurements of a",
    "Raw_data_identifier was copied into another of its columns:"),
    "• X, column T1 (Temperature, +100 cm) and X, column T2 (Temperature, +100 cm): 500 measurements at the same times, all of them the same in both sensors, from 4 November 2021 at 00:00 to 9 November 2021 at 04:45. These are all the measurements of both sensors.",
    "• Y, column T1 (Temperature, +100 cm) and Y, column T2 (Temperature, +100 cm): 500 measurements at the same times, all of them the same in both sensors, from 4 November 2021 at 00:00 to 9 November 2021 at 04:45. These are all the measurements of both sensors.",
    dup_where_cols_only, sep = "\n"))
  # Entered twice beside two columns of one identifier: the opening sentence
  # joins the two suspicions the same way as the sentence for copies and sensors
  # entered twice (dup_crit_both_n). Y and Z have the same Metadata apart from
  # the identifier and meta_id.
  md <- dup_md(c("X", "Y", "Z"), logger = c("L1", "L2", "L2"))
  tc <- .dup_series_flag(list(Metadata = md, Timeseries = dup_wide(list(
    T1 = list(X = a, Y = b, Z = b), T2 = list(X = a, Y = c3, Z = wave(500, 13))))))
  expect_identical(tc$description, paste(paste(
    "2 pairs of sensors have the same measurements: in each pair, exactly the same value at",
    "99% or more of the times the two both have a measurement. Two separate sensors almost never do",
    "that. We suspect two things, listed separately below: in some pairs one sensor",
    "was entered twice, under two Raw_data_identifiers whose Metadata rows are the same apart from",
    "the Raw_data_identifier and meta_id; in others one column of measurements of a",
    "Raw_data_identifier was copied into another of its columns:"),
    "Entered twice (1):",
    "• Y, column T1 (Temperature, +100 cm) and Z, column T1 (Temperature, +100 cm): 500 measurements at the same times, all of them the same in both sensors, from 4 November 2021 at 00:00 to 9 November 2021 at 04:45. These are all the measurements of both sensors.",
    "Two columns of one identifier (1):",
    "• X, column T1 (Temperature, +100 cm) and X, column T2 (Temperature, +100 cm): 500 measurements at the same times, all of them the same in both sensors, from 4 November 2021 at 00:00 to 9 November 2021 at 04:45. These are all the measurements of both sensors.",
    dup_where_cols, sep = "\n"))
  expect_identical(tc$suggestion, paste(
    "We found two kinds of problem in your measurements:", paste("1.", dup_fix_twice),
    paste("2.", dup_fix_cols), dup_fix_close, sep = "\n"))
  # All three kinds: three clauses, the second joined with "in others" and the
  # third with "in still others", the pairs under three headings.
  md4 <- dup_md(c("X", "Y", "Z", "W"), logger = c("L1", "L2", "L2", "L4"))
  sh4 <- list(Metadata = md4, Timeseries = dup_wide(list(
    T1 = list(X = a, Y = b, Z = b, W = wave(500, 17)),
    T2 = list(X = a, Y = c3, Z = wave(500, 13), W = c3))))
  three <- .dup_series_flag(sh4)
  xx <- "• X, column T1 (Temperature, +100 cm) and X, column T2 (Temperature, +100 cm): 500 measurements at the same times, all of them the same in both sensors, from 4 November 2021 at 00:00 to 9 November 2021 at 04:45. These are all the measurements of both sensors."
  yz <- "• Y, column T1 (Temperature, +100 cm) and Z, column T1 (Temperature, +100 cm): 500 measurements at the same times, all of them the same in both sensors, from 4 November 2021 at 00:00 to 9 November 2021 at 04:45. These are all the measurements of both sensors."
  yw <- "• Y, column T2 (Temperature, +100 cm) and W, column T2 (Temperature, +100 cm): 500 measurements at the same times, all of them the same in both sensors, from 4 November 2021 at 00:00 to 9 November 2021 at 04:45. These are all the measurements of both sensors."
  expect_identical(three$description, paste(paste(
    "3 pairs of sensors have the same measurements: in each pair, exactly the same value at",
    "99% or more of the times the two both have a measurement. Two separate sensors almost never do",
    "that. We suspect three things, listed separately below: in some pairs the",
    "measurements of one sensor were copied under the Raw_data_identifier of the other, for example",
    "when the data were put together in a spreadsheet; in others one sensor was entered twice, under",
    "two Raw_data_identifiers whose Metadata rows are the same apart from the Raw_data_identifier and",
    "meta_id; in still others one column of measurements of a Raw_data_identifier was copied into",
    "another of its columns:"),
    "Copied (1):", yw, "Entered twice (1):", yz, "Two columns of one identifier (1):", xx,
    dup_where_cols, sep = "\n"))
  expect_identical(three$suggestion, paste(
    "We found three kinds of problem in your measurements:", paste("1.", dup_fix_copy),
    paste("2.", dup_fix_twice), paste("3.", dup_fix_cols),
    dup_fix_close, sep = "\n"))
  # Every pair answered No: one Major, one list in pair order, no headings.
  keys <- vapply(.dup_series_findings(sh4)$question, `[[`, "", "key")
  maj <- .dup_series_findings(sh4, keys)$flags
  expect_identical(maj$severity, "MAJOR")
  expect_identical(maj$description, paste(dup_major_n(3), xx, yz, yw, dup_where_cols, sep = "\n"))
  expect_identical(maj$suggestion, dup_fix_major)
  for (txt in c(three$description, maj$description, tc$description, cols$description))
    expect_false(grepl("—", txt, fixed = TRUE))
})

test_that("the general line follows the finding's severity, in the approved words", {
  g <- .FLAG_GLOSSARY$TS_DUPLICATE_SERIES
  expect_identical(g$severity, "CRITICAL/MAJOR")
  # What it means.
  crit <- paste(
    "Two sensors have the same measurements: at 99% or more of the times they both have a",
    "measurement, they have exactly the same value. We flag a pair when the two sensors have a",
    "measurement at 100 or more of the same times, and their values vary (10 or more different",
    "values, so that two sensors stuck on one value are not counted). The two sensors can have two",
    "Raw_data_identifiers, or be two columns of one Raw_data_identifier on a sheet with a column",
    "per sensor. Two separate sensors almost never do that, so one sensor's measurements are most",
    "likely a copy of the other's, and one of the two Metadata rows then describes a sensor whose",
    "own measurements for those times are not in the file. If the two sensors have the same value",
    "for one timeframe only, and different values at their other shared times, the finding is",
    "TS_DUPLICATE_TIMEFRAME instead.")
  major <- paste(
    "Two sensors have the same measurements: at 99% or more of the times they both have a",
    "measurement, they have exactly the same value. The submitter answered on the Review tab that",
    "both sensors really recorded these values, for example both under the same snow cover. This",
    "does not block the submission; the answer is recorded in the report.")
  expect_identical(.glossary_description("TS_DUPLICATE_SERIES", "CRITICAL"), crit)
  expect_identical(.glossary_description("TS_DUPLICATE_SERIES", "Major"), major)
  # The numbers in it are the check's own.
  expect_identical(.DUP_MIN_OVERLAP, 100L)
  expect_identical(.DUP_MIN_EQUAL, 0.99)
  expect_identical(.DUP_MIN_DISTINCT, 10L)
  # The exported glossary and mdb_explain_flag() give each its own row, under
  # its severity, each with its own advice (above).
  x <- mdb_flag_glossary()
  row <- x[x[["Flag code"]] == "TS_DUPLICATE_SERIES", , drop = FALSE]
  expect_identical(row$Severity, c("CRITICAL", "MAJOR"))
  expect_identical(row[["What it means"]], c(crit, major))
  expect_identical(length(unique(row[["How to fix"]])), 2L)
  expect_identical(mdb_explain_flag("TS_DUPLICATE_SERIES")$description,
                   c(CRITICAL = crit, MAJOR = major))
  # The review workbook's Glossary tab keeps the row of the tier that fired.
  gl <- .glossary_descriptions_fired(.build_glossary_for_codes("TS_DUPLICATE_SERIES"),
                                     "TS_DUPLICATE_SERIES", "MAJOR")
  expect_identical(gl$description, major)
  expect_identical(gl$severity, "MAJOR")
})

test_that("the answer reaches the check through mdb_config, run_pipeline and run_revalidate", {
  skip_on_cran()
  dir <- withr::local_tempdir()
  md <- .ex_sheet("Metadata")
  row2 <- md[1, , drop = FALSE]
  row2$meta_id <- 2; row2$Raw_data_identifier <- "DemoPlot2_Temperature"
  row2$Logger_code <- "DemoPlot2"
  n <- 300L; t <- as.POSIXct("2023-06-01", tz = "UTC") + (seq_len(n) - 1L) * 3600
  mk <- function(id, v) data.frame(Raw_data_identifier = id,
    Year = as.integer(format(t, "%Y")), Month = as.integer(format(t, "%m")),
    Day = as.integer(format(t, "%d")), `Time (24H)` = format(t, "%H:%M:%S"),
    clim_ts_values = v, check.names = FALSE)
  v <- round(15 + 5 * sin(seq_len(n) / 6), 2)
  .wb(dir, set = list(Metadata = rbind(md, row2),
                      `Raw time series data` = rbind(mk(md$Raw_data_identifier[1], v),
                                                     mk("DemoPlot2_Temperature", v))))
  cfg <- function(out, no = NULL) mdb_config(dir, out, validate_only = TRUE, reference_year = 2026L,
                                             dup_series_not_copies = no)
  out <- c(withr::local_tempdir(), withr::local_tempdir(), withr::local_tempdir())
  st <- suppressWarnings(suppressMessages(run_pipeline(cfg(out[1]))))
  expect_identical(unname(st$verdicts), "FAIL")
  q <- st$dup_series_detections[["Demo"]]
  expect_length(q, 1L)
  key <- q[[1]]$key
  expect_identical(key, paste(md$Raw_data_identifier[1], "clim_ts_values", "DemoPlot2_Temperature",
                              "clim_ts_values", sep = "|"))
  # Not a copy: the re-check passes, the pair reported as Major, nothing asked.
  st2 <- suppressWarnings(suppressMessages(run_revalidate(st$state_after_clean, cfg(out[2], key))))
  expect_identical(unname(st2$verdicts), "PASS")
  et2 <- build_error_table(st2$batch_tr$report[["Demo"]])
  expect_identical(et2$Severity[et2$Flag == "TS_DUPLICATE_SERIES"], "Major")
  expect_match(et2$Issue[et2$Flag == "TS_DUPLICATE_SERIES"],
               "^Two sensors have the same measurements: exactly the same value at 99% or more")
  # Its own description and advice, as _FLAGS.csv and the PDF give them.
  expect_true(startsWith(et2$Issue[et2$Flag == "TS_DUPLICATE_SERIES"], paste0(dup_major1, "\n• ")))
  expect_true(endsWith(et2$Issue[et2$Flag == "TS_DUPLICATE_SERIES"],
                       paste0(": 300 measurements at the same times, all of them the same in both sensors", dup_when300, "\n", dup_where,
                              "\nFix: ", dup_fix_major)))
  expect_length(st2$dup_series_detections[["Demo"]] %||% list(), 0L)
  # A full run under the answer says the same.
  st3 <- suppressWarnings(suppressMessages(run_pipeline(cfg(out[3], key))))
  expect_identical(unname(st3$verdicts), "PASS")
  # The answer is read by validation: a re-check resumes across it, a build
  # does not (it re-runs no validation).
  expect_silent(.mdb_check_clean_inputs(st$state_after_clean$clean_inputs, cfg(out[1], key)))
  expect_error(.mdb_check_run_inputs(st$run_inputs, cfg(out[1], key)),
               class = "mebr_cannot_resume")
  expect_error(.mdb_check_run_inputs(st$run_inputs, cfg(out[1], key)),
               "the sensors you confirmed are not copies", fixed = TRUE)
  expect_silent(.mdb_check_run_inputs(st2$run_inputs, cfg(out[1], key)))
  # mdb_config keeps the keys as given, without empties or repeats.
  expect_identical(cfg(out[1], c(key, key, "", NA))$dup_series_not_copies, key)
  expect_null(cfg(out[1])$dup_series_not_copies)
})
