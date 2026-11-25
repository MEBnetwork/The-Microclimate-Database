# A blank shield answer is one finding.
#
# An above-ground temperature or humidity sensor with no SENSOR_SHIELDING is a
# Critical SENSOR_SHIELDING_MISSING. When every sensor in a file is one, the
# column is empty on every row. To keep the schema from adding a second
# Critical, SCHEMA_EMPTY_COLUMN, for the same cells, the schema hands those rows
# to the shield check (`rows_checked_by`), and its empty- or missing-column
# finding stands aside only when every row is handed over, so a column the
# default did not fill (a soil sensor left blank) is still reported.

md <- function(meas, height, shield = NA_character_) {
  n <- length(meas)
  data.frame(META_ID = seq_len(n), RAW_DATA_IDENTIFIER = paste0("R", seq_len(n)),
             MICROCLIMATE_MEASUREMENT = meas, SENSOR_HEIGHT = height,
             SENSOR_SHIELDING = rep_len(shield, n), stringsAsFactors = FALSE)
}
schema <- function() mebr:::.apply_schema_overrides(
  mebr:::parse_schema(system.file("extdata", "columns_v3.xlsx", package = "mebr")))
one <- function(df) validate_schema(df, "Metadata", schema())
on_shield <- function(res) toupper(res$flags$column) %in% "SENSOR_SHIELDING"

test_that("the schema hands the rows the shield check names to it", {
  sch <- schema()
  expect_identical(sch$rules$METADATA$SENSOR_SHIELDING$rows_checked_by,
                   "validate_sensor_shielding")
  raw <- mebr:::parse_schema(system.file("extdata", "columns_v3.xlsx", package = "mebr"))
  expect_null(raw$rules$METADATA$SENSOR_SHIELDING$rows_checked_by)
  df <- md(c("TEMPERATURE", "RELATIVE_HUMIDITY", "TEMPERATURE"), c(15, 150, -5),
           c(NA, NA, "NO"))
  expect_identical(mebr:::.ss_missing_rows(df), c(TRUE, TRUE, FALSE))
  expect_identical(validate_sensor_shielding(df)$per_row$row, 1:2)
})

test_that("every sensor above ground with no answer: one finding, not two", {
  # Empty on every row.
  empty <- one(md(c("TEMPERATURE", "RELATIVE_HUMIDITY"), c(15, 150)))
  expect_false("SENSOR_SHIELDING" %in% empty$all_na_cols)
  expect_false(any(on_shield(empty)))
  # No column at all.
  absent <- one(md(c("TEMPERATURE", "TEMPERATURE"), c(15, 150))[,
    c("META_ID", "RAW_DATA_IDENTIFIER", "MICROCLIMATE_MEASUREMENT", "SENSOR_HEIGHT")])
  expect_false("SENSOR_SHIELDING" %in% absent$unmatched_schema)
  expect_false(any(on_shield(absent)))
})

test_that("a blank the shield check does not name keeps the schema's finding", {
  # A buried sensor left blank: only when the default did not run (CLEAN fills
  # it with NO). The shield check names row 1 only, so the column stays reported.
  mixed <- one(md(c("TEMPERATURE", "TEMPERATURE"), c(15, -5)))
  expect_true("SENSOR_SHIELDING" %in% mixed$all_na_cols)
  absent <- one(md(c("TEMPERATURE", "TEMPERATURE"), c(15, -5))[,
    c("META_ID", "RAW_DATA_IDENTIFIER", "MICROCLIMATE_MEASUREMENT", "SENSOR_HEIGHT")])
  expect_true("SENSOR_SHIELDING" %in% absent$unmatched_schema)
  # The shield check cannot classify without a measurement column, so nothing
  # is handed over and the empty column is the schema's.
  nomeas <- one(md(c("TEMPERATURE", "TEMPERATURE"), c(15, 150))[,
    c("META_ID", "RAW_DATA_IDENTIFIER", "SENSOR_HEIGHT", "SENSOR_SHIELDING")])
  expect_true("SENSOR_SHIELDING" %in% nomeas$all_na_cols)
  # A sheet the shield check does not read ("Metadata " with a trailing space)
  # is still the schema's: nothing is handed over there.
  odd <- validate_schema(md(c("TEMPERATURE", "TEMPERATURE"), c(15, 150)), "Metadata ", schema())
  expect_true("SENSOR_SHIELDING" %in% odd$all_na_cols)
})

test_that("an empty string on a handed row is not also a levels finding", {
  # A parquet can carry "" where xlsx gives NA; the shield check already counts
  # it as no answer.
  res <- one(md(c("TEMPERATURE", "TEMPERATURE"), c(15, -5), c("", "NO")))
  expect_false("SENSOR_SHIELDING" %in% names(res$details))
  # A real wrong value on any row is still the schema's.
  bad <- one(md(c("TEMPERATURE", "TEMPERATURE"), c(15, -5), c("UNDER SHRUB", "NO")))
  expect_true("SENSOR_SHIELDING" %in% names(bad$details))
})

test_that("a whole file with no shield answers gets one Critical about it", {
  skip_if_not_installed("openxlsx")
  fx <- test_path("fixtures", "ExamplePass.xlsx")
  dir <- withr::local_tempdir()
  wb <- openxlsx::loadWorkbook(fx)
  meta <- as.data.frame(readxl::read_excel(fx, sheet = "Metadata"))
  openxlsx::writeData(wb, "Metadata", data.frame(x = NA_character_),
                      startCol = which(names(meta) == "Sensor_shielding"), startRow = 2L,
                      colNames = FALSE)
  openxlsx::saveWorkbook(wb, file.path(dir, "ExamplePass.xlsx"), overwrite = TRUE)
  st <- suppressWarnings(suppressMessages(run_pipeline(mdb_config(
    dir, withr::local_tempdir(), validate_only = TRUE, reference_year = 2026L))))
  et <- build_error_table(st$batch_tr$report$ExamplePass)
  sh <- et[toupper(et$Column) == "SENSOR_SHIELDING", , drop = FALSE]
  expect_identical(sh$Flag, "SENSOR_SHIELDING_MISSING")
  expect_identical(sh$Severity, "Critical")
  expect_identical(unname(st$verdicts["ExamplePass"]), "FAIL")
})

test_that("mdb_explain names the hand-off", {
  e <- mdb_explain("Metadata", "SENSOR_SHIELDING", NA)
  expect_true("rows" %in% e$steps$stage)
  expect_match(e$steps$detail[e$steps$stage == "rows"], "SENSOR_SHIELDING_MISSING",
               fixed = TRUE)
})
