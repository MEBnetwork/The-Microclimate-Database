# validate_timeseries's two Time checks, TS_TIME_MISSING and
# TS_TIME_UNPARSEABLE, run on every file, also when every date is valid.
# Otherwise, a submission with a second timeseries sheet that has no Time column
# would pass with no timeseries finding, and the build would leave that sheet's
# sensors out in silence: the assembler reads a sheet as a timeseries only when
# it has a Time column, the cadence probe skips a sheet without one, and
# UNPROCESSABLE_SHEETS ignores any sheet with a Raw_data_identifier column.

.tt_ts   <- "Raw time series data"
.tt_ts2  <- "Raw time series data B"
.tt_tcol <- "Time (24H)"

.tt_fixture <- function() testthat::test_path("fixtures", "ExamplePass.xlsx")

# ExamplePass with its timeseries rows replaced by `ts_a` and the declared end
# date moved to `end` (month, day; 24 June by default, so a daily series of 24
# days sits inside it). With `ts_b`, a second sensor goes into Metadata (and
# People), and its readings go on a second timeseries sheet. With `species`,
# those rows fill the Species details sheet and Metadata declares trait data.
.tt_workbook <- function(ts_a, ts_b = NULL, end = c(6L, 24L), species = NULL) {
  fx  <- .tt_fixture()
  md  <- as.data.frame(readxl::read_excel(fx, sheet = "Metadata"))
  dir <- tempfile("tt_in_"); dir.create(dir)
  wb  <- openxlsx::loadWorkbook(fx)
  openxlsx::deleteData(wb, .tt_ts, cols = 1:10, rows = 1:60, gridExpand = TRUE)
  openxlsx::writeData(wb, .tt_ts, ts_a)
  openxlsx::writeData(wb, "Metadata", t(end),
                      startCol = which(names(md) == "End_date_month"),
                      startRow = 2L, colNames = FALSE)
  if (!is.null(ts_b)) {
    row2 <- md[1, , drop = FALSE]
    row2$meta_id <- 2
    row2$Raw_data_identifier <- "DemoPlot1_TemperatureB"
    row2$Sensor_code <- "TemperatureB"
    row2$End_date_month <- end[1]
    row2$End_date_day <- end[2]
    openxlsx::writeData(wb, "Metadata", row2, startRow = 3L, colNames = FALSE)
    phdr <- names(openxlsx::read.xlsx(wb, "People", rows = 1:2))
    openxlsx::writeData(wb, "People", "1-2", startCol = which(phdr == "meta_id"),
                        startRow = 2L, colNames = FALSE)
    openxlsx::addWorksheet(wb, .tt_ts2)
    openxlsx::writeData(wb, .tt_ts2, ts_b)
  }
  if (!is.null(species)) {
    openxlsx::writeData(wb, "Species details", species)
    openxlsx::writeData(wb, "Metadata", "YES",
                        startCol = which(names(md) == "Species_trait"),
                        startRow = 2L, colNames = FALSE)
  }
  openxlsx::saveWorkbook(wb, file.path(dir, "ExamplePass.xlsx"), overwrite = TRUE)
  dir
}

# A validate-only check, as the app's Check button runs it: the verdict and the
# rows of _FLAGS.csv, which is what the app's Findings tab and chips read.
.tt_check <- function(dir) {
  out <- tempfile("tt_out_"); dir.create(out)
  on.exit(unlink(c(dir, out), recursive = TRUE), add = TRUE)
  utils::capture.output(st <- suppressWarnings(suppressMessages(
    run_pipeline(mdb_config(dir, out, validate_only = TRUE)))))
  f <- list.files(out, "_FLAGS[.]csv$", recursive = TRUE, full.names = TRUE)
  fl <- if (length(f)) utils::read.csv(f[[1]], stringsAsFactors = FALSE) else
    data.frame(flag_code = character(0), severity = character(0),
               detail = character(0))
  list(verdict = unname(st$verdicts[1]), flags = fl)
}

.tt_base <- function() as.data.frame(readxl::read_excel(.tt_fixture(), sheet = .tt_ts))
.tt_no_time <- function(x) x[, names(x) != .tt_tcol, drop = FALSE]
.tt_sensor_b <- function(x) { x$Raw_data_identifier <- "DemoPlot1_TemperatureB"; x }
.tt_daily <- function(x) { x$Day <- seq_len(nrow(x)); x }

.tt_skip <- function() {
  skip_on_cran()
  skip_if_not_installed("openxlsx")
  skip_if_not_installed("readxl")
  skip_if_not(file.exists(.tt_fixture()))
}


# ---- the validator on its own ------------------------------------------------

test_that("a second timeseries sheet without Time is reported when every date is valid", {
  a <- data.frame(Raw_data_identifier = "R1", Year = 2020L, Month = 6L,
                  Day = 1:3, Time = "12:00", T1 = c(5, 6, 7),
                  stringsAsFactors = FALSE)
  b <- data.frame(Raw_data_identifier = "R2", Year = 2020L, Month = 6L,
                  Day = 1:3, T1 = c(5, 6, 7), stringsAsFactors = FALSE)
  sheets <- list(A = a, B = b)
  # Why this has to be Critical: the assembler does not read B as a timeseries
  # at all, so a build would package R1 and leave R2 out without a word.
  expect_identical(mebr:::classify_sheets(sheets)$timeseries, "A")

  res <- suppressMessages(mebr:::validate_timeseries(sheets, "D"))
  f <- res$flags[res$flags$flag == "TS_TIME_MISSING", , drop = FALSE]
  expect_identical(nrow(f), 1L)
  expect_identical(f$severity, "CRITICAL")
  expect_match(f$description, "without a Time column: B[.]")
  # In plain words: the PDF and _FLAGS.csv show this text as written.
  expect_match(f$description, "cannot be told apart", fixed = TRUE)
  expect_false(grepl("RAW_DATA_IDENTIFIER|collide|aggregation|downstream|joins",
                     f$description))
  # Nothing about the dates, which are all valid.
  expect_false(any(c("TS_DATE_USABILITY", "TS_YEAR_UNUSUAL") %in% res$flags$flag))
})

test_that("unreadable times are reported when every date is valid", {
  ts <- data.frame(Raw_data_identifier = "R1", Year = 2020L, Month = 6L,
                   Day = 1:4, Time = c("8h30", "25:99", "noon", "12:00"),
                   T1 = c(5, 6, 7, 8), stringsAsFactors = FALSE)
  res <- suppressMessages(mebr:::validate_timeseries(list(A = ts), "D"))
  f <- res$flags[res$flags$flag == "TS_TIME_UNPARSEABLE", , drop = FALSE]
  expect_identical(nrow(f), 1L)
  expect_identical(f$severity, "CRITICAL")
})

test_that("clean dates and clean times still give no timeseries finding", {
  ts <- data.frame(Raw_data_identifier = "R1", Year = 2020L, Month = 6L,
                   Day = 1:3, Time = c("00:00", "08:00", "16:00"),
                   T1 = c(5, 6, 7), stringsAsFactors = FALSE)
  res <- suppressMessages(mebr:::validate_timeseries(list(A = ts), "D"))
  expect_identical(nrow(res$flags), 0L)
})


# ---- end to end: what the check reports --------------------------------------

test_that("a sub-daily second sheet without Time fails the check, not passes it", {
  .tt_skip()
  base <- .tt_base()
  r <- .tt_check(.tt_workbook(base, .tt_no_time(.tt_sensor_b(base))))
  f <- r$flags[r$flags$flag_code == "TS_TIME_MISSING", , drop = FALSE]
  expect_identical(nrow(f), 1L)
  expect_identical(f$severity, "Critical")
  expect_match(f$detail, .tt_ts2, fixed = TRUE)
  expect_identical(r$verdict, "FAIL")
})

test_that("a daily second sheet without Time fails the check, not passes it", {
  .tt_skip()
  daily <- .tt_daily(.tt_base())
  r <- .tt_check(.tt_workbook(daily, .tt_no_time(.tt_sensor_b(daily))))
  f <- r$flags[r$flags$flag_code == "TS_TIME_MISSING", , drop = FALSE]
  expect_identical(nrow(f), 1L)
  expect_identical(f$severity, "Critical")
  expect_match(f$detail, .tt_ts2, fixed = TRUE)
  expect_identical(r$verdict, "FAIL")
})

test_that("a single timeseries sheet without Time is still rejected, and now says why", {
  .tt_skip()
  r <- .tt_check(.tt_workbook(.tt_no_time(.tt_base())))
  expect_identical(r$verdict, "REJECTED")
  f <- r$flags[r$flags$flag_code == "TS_TIME_MISSING", , drop = FALSE]
  expect_identical(nrow(f), 1L)
  expect_identical(f$severity, "Critical")
})

test_that("ExamplePass still passes with no Time finding", {
  .tt_skip()
  dir <- tempfile("tt_in_"); dir.create(dir)
  file.copy(.tt_fixture(), file.path(dir, "ExamplePass.xlsx"))
  r <- .tt_check(dir)
  expect_identical(r$verdict, "PASS")
  expect_false(any(grepl("^TS_TIME_", r$flags$flag_code)))
})

test_that("a daily file with every Time at 12:00 still passes with one Minor note", {
  .tt_skip()
  # 35 days from 1 June, so the series is not also too short for a month.
  b <- .tt_base()
  d <- seq(as.Date(sprintf("%d-06-01", as.integer(b$Year[1]))), by = "day",
           length.out = 35L)
  daily <- data.frame(Raw_data_identifier = b$Raw_data_identifier[1],
                      Year = as.integer(format(d, "%Y")),
                      Month = as.integer(format(d, "%m")),
                      Day = as.integer(format(d, "%d")),
                      Time = "12:00:00",
                      clim_ts_values = round(seq(5, 15, length.out = 35L), 1),
                      stringsAsFactors = FALSE)
  names(daily)[names(daily) == "Time"] <- .tt_tcol
  r <- .tt_check(.tt_workbook(daily, end = c(7L, 5L)))
  expect_identical(r$verdict, "PASS")
  ts <- r$flags[grepl("^TS_", r$flags$flag_code), , drop = FALSE]
  expect_identical(ts$flag_code, "TS_INTERVAL_TOO_LONG")
  expect_identical(ts$severity, "Minor")
})


# ---- sheets that are not timeseries ------------------------------------------
# find_ts_sheets() takes any sheet with a Raw_data_identifier column, and a
# Species details, Vegetation data, Vegetation metadata or DOI sheet can carry
# one. The tests below check that validate_timeseries does not check such a
# sheet as a timeseries. Otherwise, each such sheet would get a false Critical
# TS_TIME_MISSING, with a TS_DATE_USABILITY on top for the dates such a sheet
# does not have.

.tt_good <- function() {
  data.frame(Raw_data_identifier = "R1", Year = 2020L, Month = 6L, Day = 1:3,
             Time = c("00:00", "08:00", "16:00"), T1 = c(5, 6, 7),
             stringsAsFactors = FALSE)
}
.tt_meta <- function() {
  data.frame(Raw_data_identifier = c("R1", "R2", "R3"), Latitude = 50,
             Longitude = 4, stringsAsFactors = FALSE)
}

test_that("a sheet the assembler gives another role is not checked as a timeseries", {
  others <- list(
    # An identifier and a date of measurement, on a Species details sheet.
    `Species details` = data.frame(
      Site_id = "S1", Species_name = "Carex nigra", Species_trait = "height",
      Species_trait_value = 12, Raw_data_identifier = "R1", Year = 2020L,
      Month = 6L, Day = 2L, stringsAsFactors = FALSE),
    # An identifier and no date at all.
    `Species details` = data.frame(
      Raw_data_identifier = "R1", Species_name = "Carex nigra",
      Species_trait_value = 12, stringsAsFactors = FALSE),
    `Vegetation data` = data.frame(
      Survey_id = 1L, Species_name = "Carex nigra", Cover = 5,
      Raw_data_identifier = "R1", stringsAsFactors = FALSE),
    `Vegetation metadata` = data.frame(
      survey_id = 1L, Observation_date_year = 2020L, Plot_size = 4,
      Raw_data_identifier = "R1", stringsAsFactors = FALSE))
  for (i in seq_along(others)) {
    sheets <- c(list(Metadata = .tt_meta(), `Raw time series data` = .tt_good()),
                others[i])
    res <- suppressMessages(mebr:::validate_timeseries(sheets, "D"))
    expect_identical(res$flags$flag, character(0),
                     info = paste(names(others)[i], "#", i))
  }
})

test_that("a sheet with an identifier, no date and no readings is not a timeseries", {
  doi <- data.frame(Raw_data_identifier = "R1", DOI = "10.5281/zenodo.1",
                    stringsAsFactors = FALSE)
  sheets <- list(Metadata = .tt_meta(), `Raw time series data` = .tt_good(),
                 DOI = doi)
  res <- suppressMessages(mebr:::validate_timeseries(sheets, "D"))
  expect_identical(res$flags$flag, character(0))

  # A timeseries sheet that lost its Time column keeps its dates, so it is
  # still checked, and so is one that keeps its dates in a single Date column.
  b <- .tt_good()[, names(.tt_good()) != "Time"]
  b$Raw_data_identifier <- "R2"
  d <- data.frame(Raw_data_identifier = "R3", Date = "2020-06-01", T1 = 5,
                  stringsAsFactors = FALSE)
  sheets <- c(sheets, list(B = b, D = d))
  res <- suppressMessages(mebr:::validate_timeseries(sheets, "D"))
  f <- res$flags[res$flags$flag == "TS_TIME_MISSING", , drop = FALSE]
  expect_identical(nrow(f), 1L)
  expect_match(f$description, "without a Time column: B, D[.]")
  expect_true("TS_DATE_USABILITY" %in% res$flags$flag)   # D's dates
})

test_that("a sheet with readings is checked even when no date column is recognised", {
  # Readings with their dates in a column the checks do not know ('Datum'),
  # readings whose date and time columns were left blank (LOAD drops those), and
  # readings typed as text with a decimal comma. The build leaves all three
  # sheets out, so all three must be reported. A check that left out every sheet
  # without a date or time column would hide them and let the file pass.
  e <- data.frame(Raw_data_identifier = "R4",
                  Datum = c("2020-06-01 10:00", "2020-06-01 11:00"),
                  T1 = c(5, 6), stringsAsFactors = FALSE)
  f <- data.frame(Raw_data_identifier = "R5", T1 = c(5, 6),
                  stringsAsFactors = FALSE)
  g <- data.frame(Raw_data_identifier = "R6", T1 = c("5,5", "6,1"),
                  stringsAsFactors = FALSE)
  sheets <- list(Metadata = .tt_meta(), `Raw time series data` = .tt_good(),
                 E = e, F = f, G = g)
  res <- suppressMessages(mebr:::validate_timeseries(sheets, "D"))
  tm <- res$flags[res$flags$flag == "TS_TIME_MISSING", , drop = FALSE]
  expect_identical(nrow(tm), 1L)
  expect_identical(tm$severity, "CRITICAL")
  expect_match(tm$description, "without a Time column: E, F, G[.]")
})

test_that("a Species details sheet with an identifier gets no timeseries finding", {
  .tt_skip()
  md <- as.data.frame(readxl::read_excel(.tt_fixture(), sheet = "Metadata"))
  base <- .tt_base()
  sp <- data.frame(Site_id = md$Site_id[1], Species_name = "Carex nigra",
                   Species_trait = "Plant height", Species_trait_unit = "cm",
                   Species_trait_value = 12.5,
                   Raw_data_identifier = md$Raw_data_identifier[1],
                   stringsAsFactors = FALSE)
  shapes <- list(
    with_dates = cbind(sp, Year = as.integer(base$Year[1]), Month = 6L, Day = 1L),
    no_dates   = sp)
  for (nm in names(shapes)) {
    r <- .tt_check(.tt_workbook(base, species = shapes[[nm]]))
    ts <- r$flags[grepl("^TS_(TIME|DATE|YEAR)_", r$flags$flag_code), , drop = FALSE]
    expect_identical(ts$flag_code, character(0), info = nm)
    expect_identical(r$verdict, "PASS", info = nm)
  }
})

test_that("a second sheet of readings without a recognised date still fails the check", {
  .tt_skip()
  base <- .tt_base()
  b <- .tt_sensor_b(base)
  # Its dates in one 'Datum' column, which the checks do not read as a date.
  datum <- data.frame(
    Raw_data_identifier = b$Raw_data_identifier,
    Datum = sprintf("%04d-%02d-%02d %s", as.integer(b$Year), as.integer(b$Month),
                    as.integer(b$Day), substr(b[[.tt_tcol]], 1L, 5L)),
    clim_ts_values = b$clim_ts_values, stringsAsFactors = FALSE)
  # Its Year, Month, Day and Time left blank, so LOAD drops those columns.
  blank <- b
  blank$Year <- NA; blank$Month <- NA; blank$Day <- NA; blank[[.tt_tcol]] <- NA
  for (nm in c("datum", "blank")) {
    r <- .tt_check(.tt_workbook(base, get(nm)))
    f <- r$flags[r$flags$flag_code == "TS_TIME_MISSING", , drop = FALSE]
    expect_identical(nrow(f), 1L, info = nm)
    expect_identical(f$severity, "Critical", info = nm)
    expect_match(f$detail, .tt_ts2, fixed = TRUE, info = nm)
    expect_identical(r$verdict, "FAIL", info = nm)
  }
})

test_that("a single sheet of readings without a recognised date is rejected and says why", {
  .tt_skip()
  b <- .tt_base()
  datum <- data.frame(
    Raw_data_identifier = b$Raw_data_identifier,
    Datum = sprintf("%04d-%02d-%02d %s", as.integer(b$Year), as.integer(b$Month),
                    as.integer(b$Day), substr(b[[.tt_tcol]], 1L, 5L)),
    clim_ts_values = b$clim_ts_values, stringsAsFactors = FALSE)
  r <- .tt_check(.tt_workbook(datum))
  expect_identical(r$verdict, "REJECTED")
  f <- r$flags[r$flags$flag_code == "TS_TIME_MISSING", , drop = FALSE]
  expect_identical(nrow(f), 1L)
  expect_identical(f$severity, "Critical")
})


# ---- what the Time check costs -----------------------------------------------
# The Time checks run on every file, so .ts_time_status_one_sheet reads every
# Time column, which can have tens of millions of rows. To keep this fast, it
# parses each distinct value once and weights it by its count, which must give
# exactly what a row-by-row count gives.

.tt_status_by_row <- function(vals) {
  orig <- as.character(vals)
  ne   <- !is.na(vals) & !is.na(orig) & nzchar(trimws(orig))
  ok   <- !is.na(mebr:::canonicalise_time(vals)$values) & ne
  list(n_total_nonempty   = sum(ne),
       n_parseable        = sum(ok),
       sample_unparseable = utils::head(unique(orig[ne & !ok]), 5L))
}
.tt_status_keys <- c("n_total_nonempty", "n_parseable", "sample_unparseable")

test_that("the Time status parses each distinct value once and counts every row", {
  set.seed(1)
  vals <- sample(c(rep(c("08:00:00", "8:30", " ", NA, "noon", "25:99", "12:00"),
                       times = c(500, 300, 40, 60, 7, 3, 90)),
                   "8h", "x1", "x2", "x3", "x4", "x5"))
  ref <- .tt_status_by_row(vals)
  seen <- integer(0)
  real <- mebr:::canonicalise_time
  testthat::local_mocked_bindings(
    canonicalise_time = function(x, identifier = "unknown") {
      seen <<- c(seen, length(x))
      real(x, identifier)
    },
    .package = "mebr")
  s <- mebr:::.ts_time_status_one_sheet(
    data.frame(Raw_data_identifier = "R1", Time = vals, stringsAsFactors = FALSE))
  expect_identical(seen, length(unique(vals)))
  expect_identical(s[.tt_status_keys], ref)
})

test_that("the Time status counts the same for numeric and date-time columns", {
  hours <- c(rep(c(8, 8.5, 30, NA), times = c(20, 10, 3, 2)), -1)
  stamp <- as.POSIXct("2020-06-01 08:00:00", tz = "UTC") +
    rep(c(0, 1800, NA), times = c(15, 5, 4))
  for (vals in list(hours, stamp)) {
    df <- data.frame(Raw_data_identifier = rep("R1", length(vals)))
    df$Time <- vals
    s <- mebr:::.ts_time_status_one_sheet(df)
    expect_identical(s[.tt_status_keys], .tt_status_by_row(vals),
                     info = class(vals)[1])
  }
})
