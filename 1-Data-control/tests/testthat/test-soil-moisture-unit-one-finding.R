# A soil-moisture unit the microclimate check already reports is one finding.
#
# A soil-moisture sensor whose UNIT is empty, or a unit that cannot measure soil
# moisture (degrees), is a Critical MC_UNIT_MISSING or
# MC_UNIT_MEASUREMENT_MISMATCH from validate_microclimate. The soil-moisture
# unit check leaves those rows alone (.mc_unit_reported_rows), so it does not
# add a Major SOIL_MOISTURE_UNIT_SUSPICIOUS about the same cells. It still
# reports the rows only it can see: a valid unit that does not fit the values,
# such as "%" on raw counts.

sm_sheets <- function(meas, unit, ts_values) {
  n <- length(meas)
  rdi <- paste0("L1_", seq_len(n))
  md <- data.frame(META_ID = seq_len(n), RAW_DATA_IDENTIFIER = rdi,
                   MICROCLIMATE_MEASUREMENT = meas, UNIT = unit,
                   SENSOR_HEIGHT = -5, stringsAsFactors = FALSE)
  ts <- do.call(rbind, lapply(seq_len(n), function(i) data.frame(
    RAW_DATA_IDENTIFIER = rdi[i], YEAR = 2024L, MONTH = 6L,
    DAY = seq_along(ts_values[[i]]), TIME = "12:00", VALUE = ts_values[[i]],
    stringsAsFactors = FALSE)))
  list(Metadata = md, "Raw time series data" = ts)
}
sm_rows <- function(s) validate_soil_moisture_unit(s)$per_row$row
mc_codes <- function(s) validate_microclimate(s$Metadata)$per_row

test_that("degrees on soil-moisture rows: the Critical alone", {
  s <- sm_sheets(c("SOIL_MOISTURE", "SOIL_MOISTURE"), c("°C", "°C"),
                 list(c(20, 21, 22), c(30, 31, 32)))
  mc <- mc_codes(s)
  expect_identical(mc$flag_code, rep("MC_UNIT_MEASUREMENT_MISMATCH", 2))
  expect_identical(mebr:::.mc_unit_reported_rows(s$Metadata), c(TRUE, TRUE))
  res <- validate_soil_moisture_unit(s)
  expect_identical(nrow(res$flags), 0L)
  expect_identical(nrow(res$per_row), 0L)
})

test_that("an empty unit on soil-moisture rows: the Critical alone", {
  # A temperature row keeps the UNIT column filled somewhere, as in a real file
  # (a column empty on every row is dropped in LOAD, and the schema check
  # reports it as SCHEMA_EMPTY_COLUMN).
  s <- sm_sheets(c("SOIL_MOISTURE", "SOIL_MOISTURE", "TEMPERATURE"),
                 c(NA, NA, "°C"), list(c(20, 21), c(30, 31), c(10, 11)))
  expect_identical(mc_codes(s)$flag_code, rep("MC_UNIT_MISSING", 2))
  expect_identical(mebr:::.mc_unit_reported_rows(s$Metadata), c(TRUE, TRUE, FALSE))
  expect_identical(nrow(validate_soil_moisture_unit(s)$flags), 0L)
})

test_that("a valid unit that does not fit the values is still this check's", {
  # "%" on raw counts: the microclimate check accepts "%" for soil moisture, so
  # only this check can say the values are counts.
  s <- sm_sheets(c("SOIL_MOISTURE", "SOIL_MOISTURE"), c("%", "%"),
                 list(c(2000, 2500, 3000), c(25, 30, 35)))
  expect_identical(nrow(mc_codes(s)), 0L)
  expect_identical(sm_rows(s), 1L)
  res <- validate_soil_moisture_unit(s)
  expect_match(res$flags$description, "^1 of 2 Soil moisture sensor", perl = TRUE)
  expect_false(grepl("MC_UNIT", res$flags$description, fixed = TRUE))
})

test_that("mixed rows: each finding names its own rows, and says so", {
  s <- sm_sheets(c("SOIL_MOISTURE", "SOIL_MOISTURE", "SOIL_MOISTURE"),
                 c("°C", "%", NA), list(c(20, 21), c(2000, 3000), c(5, 6)))
  expect_setequal(mc_codes(s)$row, c(1L, 3L))
  res <- validate_soil_moisture_unit(s)
  expect_identical(res$per_row$row, 2L)
  expect_match(res$flags$description, "1 of 3 Soil moisture sensor", fixed = TRUE)
  expect_match(res$flags$description,
               "The UNIT of 2 more is empty or cannot measure soil moisture",
               fixed = TRUE)
})

test_that("a unit the microclimate check leaves to the schema stays this check's", {
  # Not a schema unit at all: the schema's LEVELS check reports it, the
  # microclimate check skips it, and so nothing is handed over here.
  s <- sm_sheets("SOIL_MOISTURE", "vwc percent", list(c(20, 21)))
  expect_identical(nrow(mc_codes(s)), 0L)
  expect_false(mebr:::.mc_unit_reported_rows(s$Metadata))
  expect_identical(sm_rows(s), 1L)
})

test_that("the pipeline reports degrees on soil moisture once", {
  skip_if_not_installed("openxlsx")
  fx <- test_path("fixtures", "ExamplePass.xlsx")
  dir <- withr::local_tempdir()
  wb <- openxlsx::loadWorkbook(fx)
  meta <- as.data.frame(readxl::read_excel(fx, sheet = "Metadata"))
  ts   <- as.data.frame(readxl::read_excel(fx, sheet = "Raw time series data"))
  # A second sensor on the same logger: soil moisture at -5 cm in degrees.
  sm <- meta[1, , drop = FALSE]
  sm$Raw_data_identifier <- "DemoPlot1_SoilMoisture"
  sm$Microclimate_measurement <- "Soil moisture"
  sm$Unit <- "°C"
  sm$Sensor_height <- -5
  sm$Sensor_shielding <- "NO"
  sm$meta_id <- max(suppressWarnings(as.numeric(meta$meta_id)), na.rm = TRUE) + 1
  openxlsx::writeData(wb, "Metadata", sm, startRow = nrow(meta) + 2L, colNames = FALSE)
  rdi_col <- names(ts)[toupper(names(ts)) == "RAW_DATA_IDENTIFIER"]
  ts_sm <- ts
  ts_sm[[rdi_col]] <- "DemoPlot1_SoilMoisture"
  openxlsx::writeData(wb, "Raw time series data", ts_sm, startRow = nrow(ts) + 2L,
                      colNames = FALSE)
  openxlsx::saveWorkbook(wb, file.path(dir, "ExamplePass.xlsx"), overwrite = TRUE)
  st <- suppressWarnings(suppressMessages(run_pipeline(mdb_config(
    dir, withr::local_tempdir(), validate_only = TRUE, reference_year = 2026L))))
  et <- build_error_table(st$batch_tr$report$ExamplePass)
  unit <- et[toupper(et$Column) == "UNIT", , drop = FALSE]
  expect_identical(unit$Flag, "MC_UNIT_MEASUREMENT_MISMATCH")
  expect_identical(unit$Severity, "Critical")
  expect_false("SOIL_MOISTURE_UNIT_SUSPICIOUS" %in% et$Flag)
})
