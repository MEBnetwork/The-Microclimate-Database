# When the shared measurements of a copied pair were taken, and how much of each
# sensor's measurements they are: "X% of the Y measurements of A" when a sensor
# also has measurements of its own at other times, "all the measurements" when
# it has none, and the review workbook's Identical measurements tab. Every date
# carries its time of day when the file gives one, and each bullet is compared
# word for word.

ts_rows <- function(id, v, start, step = 900) {
  t <- start + (seq_along(v) - 1L) * step
  data.frame(Raw_data_identifier = id, Year = as.integer(format(t, "%Y")),
             Month = as.integer(format(t, "%m")), Day = as.integer(format(t, "%d")),
             `Time (24H)` = format(t, "%H:%M:%S"), clim_ts_values = v,
             check.names = FALSE, stringsAsFactors = FALSE)
}
sine <- function(n, shift = 0) round(10 + 5 * sin((seq_len(n) + shift) / 20), 4)
md_of <- function(ids) data.frame(meta_id = seq_along(ids), Raw_data_identifier = ids,
                                  Logger_code = ids, Microclimate_measurement = "TEMPERATURE",
                                  Sensor_height = 100, stringsAsFactors = FALSE)
t0 <- as.POSIXct("2021-11-04", tz = "UTC")
bullet <- function(f) sub("^.*\n• ", "", strsplit(f$flags$description, "\nThese measurements")[[1]][1])
tab_names <- c("Pair", "Finding", "Timeframe", "Raw_data_identifier", "Measurement and height (Metadata)",
               "Its measurements", "Same value as the other sensor", "Share of its measurements",
               "From", "To")
# The Finding labels of the tab, which state the check's own threshold
# (.DUP_MIN_EQUAL).
lab_crit  <- "TS_DUPLICATE_SERIES, Critical: the same value at 99% or more of the shared times"
lab_major <- paste("TS_DUPLICATE_SERIES, Major: the same value at 99% or more of the shared times;",
                   "you confirmed both sensors recorded it")

test_that("a copy in part of both series gives X% of the Y measurements for each sensor", {
  a <- sine(600)
  # B's first 300 measurements are A's last 300; then 300 of its own.
  b <- c(a[301:600], sine(300, shift = 7) + 0.3)
  sh <- list(Metadata = md_of(c("A", "B")),
             Data = rbind(ts_rows("A", a, t0), ts_rows("B", b, t0 + 300 * 900)))
  f <- .dup_series_findings(sh)
  expect_identical(bullet(f), paste(
    "A (Temperature, +100 cm) and B (Temperature, +100 cm): 300 measurements at the same times,",
    "all of them the same in both sensors, from 7 November 2021 at 03:00 to 10 November 2021 at",
    "05:45. These are 50% of the 600 measurements of A and 50% of the 600 measurements of B."))
  # The question on the Review tab gives the same line.
  expect_identical(f$question[[1]]$pair, bullet(f))
  # The Identical measurements tab: two rows for the pair, one for each sensor.
  expect_identical(names(f$table), tab_names)
  expect_identical(nrow(f$table), 2L)
  expect_identical(f$table$Pair, c(1L, 1L))
  expect_identical(f$table$Finding, c(lab_crit, lab_crit))
  expect_identical(f$table$Raw_data_identifier, c("A", "B"))
  expect_identical(f$table$`Measurement and height (Metadata)`, rep("Temperature, +100 cm", 2))
  expect_identical(as.integer(f$table$`Its measurements`), c(600L, 600L))
  expect_identical(as.integer(f$table$`Same value as the other sensor`), c(300L, 300L))
  expect_identical(f$table$`Share of its measurements`, c("50%", "50%"))
  expect_identical(f$table$From, rep("2021-11-07 03:00", 2))
  expect_identical(f$table$To, rep("2021-11-10 05:45", 2))
})

test_that("a series inside the other is all of one and a share of the other, under 1% said so", {
  a <- sine(20000)
  sh <- list(Metadata = md_of(c("A", "B")),
             Data = rbind(ts_rows("A", a, t0), ts_rows("B", a[1:150], t0)))
  f <- .dup_series_findings(sh)
  expect_match(bullet(f), paste(
    "150 measurements at the same times, all of them the same in both sensors, from 4 November",
    "2021 at 00:00 to 5 November 2021 at 13:15. These are all the measurements of B, and less than",
    "1% of the 20,000 measurements of A."), fixed = TRUE)
  # One row for each sensor: A has 20,000 measurements, B has 150, all with the same value.
  expect_identical(f$table$Raw_data_identifier, c("A", "B"))
  expect_identical(as.integer(f$table$`Its measurements`), c(20000L, 150L))
  expect_identical(as.integer(f$table$`Same value as the other sensor`), c(150L, 150L))
  expect_identical(f$table$`Share of its measurements`, c("less than 1%", "100%"))
})

test_that("measurements on one day are said to be on that day; a part is never 100%", {
  a <- sine(1000)
  # B shares 995 of A's 1,000 measurements, 1 minute apart, all on 4 November.
  sh <- list(Metadata = md_of(c("A", "B")),
             Data = rbind(ts_rows("A", a, t0, step = 60), ts_rows("B", a[1:995], t0, step = 60)))
  f <- .dup_series_findings(sh)
  expect_match(bullet(f), paste(
    "995 measurements at the same times, all of them the same in both sensors, on 4 November 2021",
    "from 00:00 to 16:34. These are all the measurements of B, and 99% of the 1,000 measurements",
    "of A."), fixed = TRUE)
  # A part is never rounded to 100% in the tab either.
  expect_identical(f$table$`Share of its measurements`, c("99%", "100%"))
  expect_identical(f$table$From, rep("2021-11-04 00:00", 2))
  expect_identical(f$table$To, rep("2021-11-04 16:34", 2))
})

test_that("not all the same: '995 of them', and the count of the tab is of the same value", {
  a <- sine(1000); b <- a; b[c(100, 400, 700, 800, 900)] <- b[c(100, 400, 700, 800, 900)] + 1
  sh <- list(Metadata = md_of(c("A", "B")),
             Data = rbind(ts_rows("A", a, t0, step = 3600), ts_rows("B", b, t0, step = 3600)))
  f <- .dup_series_findings(sh)
  expect_match(bullet(f), paste(
    ": 1,000 measurements at the same times, 995 of them the same in both sensors, from 4 November",
    "2021 at 00:00 to 15 December 2021 at 15:00. These are all the measurements of both sensors."),
    fixed = TRUE)
  # The tab counts the measurements with the same value, not the times both
  # sensors have a measurement, so it matches the mark; the share never reads
  # 100% below 100%.
  expect_identical(as.integer(f$table$`Same value as the other sensor`), c(995L, 995L))
  expect_identical(f$table$`Share of its measurements`, c("99%", "99%"))
  expect_identical(f$marks$text[1], paste(
    "On the time series sheet, 'A' has the same value as 'B' at 995 of the 1,000 times they both",
    "have a measurement, from 4 November 2021 at 00:00 to 15 December 2021 at 15:00."))
})

test_that("two whole series are all the measurements of both sensors", {
  a <- sine(500)
  sh <- list(Metadata = md_of(c("A", "B")), Data = rbind(ts_rows("A", a, t0), ts_rows("B", a, t0)))
  f <- .dup_series_findings(sh)
  expect_match(bullet(f), ". These are all the measurements of both sensors.", fixed = TRUE)
  expect_identical(f$table$Finding, c(lab_crit, lab_crit))
  expect_identical(f$table$`Share of its measurements`, c("100%", "100%"))
  # The mark says all of the times, with the period.
  expect_identical(f$marks$text, c(
    paste("On the time series sheet, 'A' has the same value as 'B' at all 500 times they both have",
          "a measurement, from 4 November 2021 at 00:00 to 9 November 2021 at 04:45."),
    paste("On the time series sheet, 'B' has the same value as 'A' at all 500 times they both have",
          "a measurement, from 4 November 2021 at 00:00 to 9 November 2021 at 04:45.")))
  # A pair answered not a copy is Major in the table too, on both rows.
  g <- .dup_series_findings(sh, not_copies = "A|B")
  expect_identical(g$table$Finding, c(lab_major, lab_major))
})

test_that("a file with no time gives the days and says so once; one day without a time is a draft form", {
  a <- sine(500)
  d <- ts_rows("A", a, t0, step = 86400); e <- ts_rows("B", a, t0, step = 86400)
  d[["Time (24H)"]] <- NULL; e[["Time (24H)"]] <- NULL
  f <- .dup_series_findings(list(Metadata = md_of(c("A", "B")), Data = rbind(d, e)))
  # A file with dates only: the bullet says "on the same days" and "dates only,
  # no time of day", and the tab says "(date only)".
  expect_match(bullet(f), paste(
    ": 500 measurements on the same days, all of them the same in both sensors, from 4 November",
    "2021 to 18 March 2023 (your file gives dates only, no time of day). These are all the",
    "measurements of both sensors."), fixed = TRUE)
  expect_identical(f$table$From, rep("2021-11-04 (date only)", 2))
  expect_identical(f$table$To, rep("2023-03-18 (date only)", 2))
  expect_match(f$marks$text[1], paste(
    "on all 500 days they both have a measurement, from 4 November 2021 to 18 March 2023 (your",
    "file gives dates only, no time of day)."), fixed = TRUE)
  # A date that does not exist as the last day: the phrase saying when is left
  # out (.dup_span gives no first or last day).
  g <- ts_rows("A", a, t0); h <- ts_rows("B", a, t0)
  last <- nrow(g)
  g$Month[last] <- 2L; g$Day[last] <- 30L; h$Month[last] <- 2L; h$Day[last] <- 30L
  nf <- .dup_series_findings(list(Metadata = md_of(c("A", "B")), Data = rbind(g, h)))
  expect_match(bullet(nf), "[0-9] measurements at the same times, all of them the same in both sensors\\. These are all",
               fixed = FALSE)
  expect_false(grepl("from ", bullet(nf), fixed = TRUE))
  expect_identical(nf$table$From, c("", ""))
  expect_identical(nf$marks$text[1], paste(
    "On the time series sheet, 'A' has the same value as 'B' at all 500 times they both have a",
    "measurement."))
})

test_that("two pairs are four rows, numbered 1 and 2, the sensors named as the finding names them", {
  a <- sine(400); b <- sine(400, shift = 9)
  sh <- list(Metadata = md_of(c("A", "B", "C", "D")),
             Data = rbind(ts_rows("A", a, t0), ts_rows("B", a, t0),
                          ts_rows("C", b, t0), ts_rows("D", b, t0)))
  f <- .dup_series_findings(sh, not_copies = "C|D")
  expect_identical(nrow(f$table), 4L)
  expect_identical(f$table$Pair, c(1L, 1L, 2L, 2L))
  expect_identical(f$table$Raw_data_identifier, c("A", "B", "C", "D"))
  expect_identical(f$table$Finding, c(lab_crit, lab_crit, lab_major, lab_major))
})

test_that("on a sheet with a column per sensor the Raw_data_identifier carries its column", {
  n <- 400
  v <- sine(n)
  w <- ts_rows("X", v, t0)
  names(w)[names(w) == "clim_ts_values"] <- "Temp_a"
  w$Temp_b <- v
  w$Temp_c <- sine(n, shift = 13)
  sh <- list(Metadata = md_of("X"), Data = w)
  f <- .dup_series_findings(sh)
  expect_identical(f$table$Pair, c(1L, 1L))
  expect_identical(f$table$Raw_data_identifier, c("X, column Temp_a", "X, column Temp_b"))
})
