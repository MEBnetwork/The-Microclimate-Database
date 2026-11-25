# Regression tests for bugs in reading and checking a file, one test each:
#   - an xlsx column whose first 1,000 cells are blank lost its values (readxl's guess_max)
#   - a parquet written from an R data.table stopped the copied-series check (df[value_cols])
#   - the regime check stopped on a time series without value columns
#   - "RH" followed by a no-break space was not aliased to RELATIVE_HUMIDITY
#   - a People META_ID written 1<en dash>3 was clean for the cleaner and invalid for the cross-check


test_that("a parquet written from an R data.table is read as a plain data frame, and the copied-series check runs", {
  skip_if_not_installed("arrow")
  skip_if_not_installed("data.table")
  n <- 500L
  t <- as.POSIXct("2021-11-04", tz = "UTC") + (seq_len(n) - 1L) * 900
  mk <- function(id, v) data.frame(Raw_data_identifier = id, Year = as.integer(format(t, "%Y")),
    Month = as.integer(format(t, "%m")), Day = as.integer(format(t, "%d")),
    `Time (24H)` = format(t, "%H:%M:%S"), T1 = v, check.names = FALSE, stringsAsFactors = FALSE)
  wave <- function(shift = 0) round(10 + 5 * sin((seq_len(n) + shift) / 20), 4)
  ts <- rbind(mk("A", wave()), mk("B", wave(9)), mk("C", wave()))
  # The value column is called T1 and not clim_ts_values (the template's single
  # value column). For a sheet with a clim_ts_values column, .dup_reading_cols
  # (validate_duplicate_series.R) returns at once. Only other sheets go through
  # the value columns, where the copied-series check used to stop with an error
  # on a data.table. With that column name the test would not reach that step.
  md <- data.frame(meta_id = 1:3, Raw_data_identifier = c("A", "B", "C"), Logger_code = c("L1", "L2", "L3"),
                   Sensor_code = "T1", Microclimate_measurement = "TEMPERATURE", Sensor_height = 100,
                   stringsAsFactors = FALSE)
  # What R's data.table writes: Arrow keeps the class in the file's metadata and restores it on read.
  f <- tempfile(fileext = ".parquet")
  arrow::write_parquet(data.table::as.data.table(ts), f)
  expect_true(inherits(arrow::read_parquet(f), "data.table"))
  for (reader in c(TRUE, FALSE)) {
    withr::local_options(mebr.parquet_projected = reader)
    x <- suppressMessages(mebr:::load_one(f))
    expect_false(inherits(x, "data.table"), info = reader)
    expect_identical(class(x), "data.frame", info = reader)
    expect_identical(nrow(x), 3L * n)
    # Read as a plain data frame, the timeseries goes through the copied-series
    # check, which finds the copy. This prevents the check from stopping with an
    # error on a data.table, which would give CHECK_NOT_RUN.
    r <- mebr:::.dup_series_findings(list(Metadata = md, Timeseries = x))
    expect_true("TS_DUPLICATE_SERIES" %in% r$flags$flag, info = reader)
  }
  # A stacked file (a SheetName column) too.
  st <- data.table::rbindlist(list(
    cbind(data.table::data.table(SheetName = "Raw time series data"), data.table::as.data.table(ts)),
    cbind(data.table::data.table(SheetName = "Metadata"), data.table::as.data.table(md)[, c("meta_id", "Raw_data_identifier")]) ),
    fill = TRUE)
  f2 <- tempfile(fileext = ".parquet")
  arrow::write_parquet(st, f2)
  for (reader in c(TRUE, FALSE)) {
    withr::local_options(mebr.parquet_projected = reader)
    y <- suppressMessages(mebr:::load_one(f2))
    expect_true(all(vapply(y, function(s) identical(class(s), "data.frame"), logical(1))), info = reader)
  }
  # And the column test itself, whatever the class it is handed (df[value_cols] is a join on a
  # data.table and stopped here).
  dd <- data.table::data.table(when = t, v2 = seq_along(t))
  expect_identical(unname(mebr:::.dup_reading_cols(dd, c("when", "v2"))), "v2")
  expect_identical(unname(mebr:::.dup_reading_cols(as.data.frame(dd), c("when", "v2"))), "v2")
})

test_that("an xlsx column whose first 1,000 or more cells are blank keeps its values", {
  skip_if_not_installed("openxlsx")
  n <- 2600L; lead <- 1500L
  d <- data.frame(Raw_data_identifier = rep("S1", n), Year = 2020L, Month = 1L, Day = 1L,
                  early = seq_len(n) / 10,
                  late = c(rep(NA_real_, lead), seq_len(n - lead) / 10), stringsAsFactors = FALSE)
  f <- tempfile(fileext = ".xlsx")
  openxlsx::write.xlsx(list(Data = d), f)
  x <- suppressMessages(mebr:::read_all_sheets(f, format = "xlsx"))[[1]]
  expect_identical(nrow(x), n)
  # The column was read as logical (the 1,100 numbers became TRUE) and kept no value.
  expect_true(is.numeric(x$late))
  expect_identical(sum(!is.na(x$late)), n - lead)
  expect_equal(x$late[n], (n - lead) / 10)
  expect_equal(x$late[lead + 1L], 0.1)
  # Through the loader as the pipeline calls it.
  y <- suppressMessages(mebr:::load_one(f))[[1]]
  expect_true(is.numeric(y$late))
  expect_equal(y$late[n], (n - lead) / 10)
  # A caller's own guess_max still passes (the default is the formal's, not a second argument).
  z <- suppressMessages(mebr:::read_all_sheets(f, format = "xlsx", guess_max = 10))[[1]]
  expect_false(is.numeric(z$late))
  # 999 blank cells never lost them: the same answer either way.
  d$late <- c(rep(NA_real_, 999L), seq_len(n - 999L) / 10)
  f2 <- tempfile(fileext = ".xlsx"); openxlsx::write.xlsx(list(Data = d), f2)
  w <- suppressMessages(mebr:::read_all_sheets(f2, "xlsx"))[[1]]
  expect_true(is.numeric(w$late))
  expect_equal(w$late[n], (n - 999L) / 10)
  # And the value column of a time series that starts with them blank is still a value column.
  expect_identical(sum(!is.na(w$late)), n - 999L)
})

test_that("the regime check runs on a time series without value columns", {
  n <- 40L
  ts <- data.frame(Raw_data_identifier = rep(c("T1", "T2"), each = n), Year = 2021L, Month = 1L,
                   Day = rep(seq_len(n) %% 28L + 1L, 2), Time = "12:00", stringsAsFactors = FALSE)
  md <- data.frame(Raw_data_identifier = c("T1", "T2"), Microclimate_measurement = "TEMPERATURE",
                   Sensor_height = c(2, 2), stringsAsFactors = FALSE)
  r <- validate_ts_regime(list(Metadata = md, Timeseries = ts), md, "X")
  expect_identical(nrow(r$flags), 0L)
  expect_identical(nrow(r$shifts), 0L)
  # The daily table of a sheet with no value column has its two keys and nothing else.
  dt <- mebr:::.regime_daily_amplitude_dt(ts$Raw_data_identifier, 20210101L + seq_len(nrow(ts)), ts,
                                          character(0), rep(TRUE, nrow(ts)))
  expect_identical(names(dt), c("rdi", "daykey"))
  expect_identical(nrow(dt), 0L)
  # With a value column it is as before.
  ts$clim_ts_values <- 10 + sin(seq_len(2 * n))
  dt2 <- mebr:::.regime_daily_amplitude_dt(ts$Raw_data_identifier, 20210101L + ts$Day, ts,
                                           "clim_ts_values", rep(TRUE, nrow(ts)))
  expect_identical(names(dt2), c("rdi", "daykey", "mx1", "mn1"))
  r2 <- validate_ts_regime(list(Metadata = md, Timeseries = ts), md, "X")
  expect_true(is.data.frame(r2$flags))
})

test_that("a no-break space at the end of a value does not stop its alias", {
  nb <- "\u00a0"
  expect_identical(normalise_val(c("RH", paste0("RH", nb), paste0(nb, "RH"), "RH ", "rh",
                                   paste0("Rel.", nb, "Humidity"), NA)),
                   c("RH", "RH", "RH", "RH", "RH", "REL._HUMIDITY", NA))
  # The other Unicode spaces are trimmed too: normalise_val() uses
  # .trim_unicode_space() in validate_schema.R, the same trim as the DOI check.
  expect_identical(normalise_val(paste0("RH", intToUtf8(c(0x2009, 0x202f, 0x3000)))), "RH")
  # Ordinary values are as before.
  expect_identical(normalise_val(c("Incident radiation", " yes ", "m3/m3")),
                   c("INCIDENT_RADIATION", "YES", "M3/M3"))
  # The alias lookup in CLEAN: "RH" with the space reads as RELATIVE_HUMIDITY, like plain "RH".
  canon <- c("TEMPERATURE", "RELATIVE_HUMIDITY", "SOIL_MOISTURE")
  vals <- c("RH", paste0("RH", nb), "Temperature", paste0("Temperature", nb), "Rain")
  mebr:::flush_transformations("defect 5")
  got <- mebr:::.canonicalise_one_column(vals, canon, "Metadata", "MICROCLIMATE_MEASUREMENT", "defect 5",
                                         mebr:::.LEVEL_ALIASES)
  expect_identical(got, c("RELATIVE_HUMIDITY", "RELATIVE_HUMIDITY", "TEMPERATURE", "TEMPERATURE", "Rain"))
  mebr:::flush_transformations("defect 5")
})

test_that("a People META_ID or SURVEY_ID range written with an en dash is read like one with a hyphen", {
  en <- "\u2013"
  mk <- function(mid, sid) {
    meta <- data.frame(meta_id = 1:3, Raw_data_identifier = c("A", "B", "C"),
                       Sensor_code = c("T1", "T1", "T1"),
                       Microclimate_measurement = "TEMPERATURE", stringsAsFactors = FALSE)
    ts <- do.call(rbind, lapply(c("A", "B", "C"), function(i) data.frame(
      Raw_data_identifier = i, Year = 2020L, Month = 1L, Day = 1:3, Time = "12:00:00",
      x1 = c(1, 2, 3), stringsAsFactors = FALSE)))
    list(Metadata = meta, `Raw time series data` = ts,
         People = data.frame(Name = "p1", META_ID = mid, SURVEY_ID = sid, stringsAsFactors = FALSE),
         `Vegetation metadata` = data.frame(SURVEY_ID = as.character(1:3), stringsAsFactors = FALSE))
  }
  blocking <- c("people_meta_id_invalid", "people_linkage_incomplete", "survey_id_people_not_in_meta")
  codes <- function(res) intersect(res$flags$flag, blocking)
  # With a hyphen: nothing to report (as before).
  expect_identical(codes(mebr:::validate_crossref(mk("1-3", "1-3"), "D")), character(0))
  # With an en dash: the same (it raised the two Criticals, and the Major for the SURVEY_ID).
  expect_identical(codes(mebr:::validate_crossref(mk(paste0("1", en, "3"), paste0("1", en, "3")), "D")),
                   character(0))
  expect_identical(codes(mebr:::validate_crossref(mk(paste0("1 ", en, " 2, 3"), "2"), "D")), character(0))
  # The reader of the cleaner agrees: the same ids from the same cell.
  expect_identical(mebr:::.pmi_parse_clean_refs(paste0("1", en, "3")), 1:3)
  # A dash the cleaner does not read as a range is not one here either (the two keep the same set).
  minus <- "\u2212"
  expect_null(mebr:::.pmi_parse_clean_refs(paste0("1", minus, "3")))
  expect_true("people_meta_id_invalid" %in%
                codes(mebr:::validate_crossref(mk(paste0("1", minus, "3"), "1"), "D")))
  # A range written backwards is still not a range.
  expect_true("people_meta_id_invalid" %in%
                codes(mebr:::validate_crossref(mk(paste0("3", en, "1"), "1"), "D")))
})
