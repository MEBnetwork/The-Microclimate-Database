# A column the submission template asks to be NA is not reported as empty or
# missing. This prevents a file with no shields and only point sensors, with
# "NA" in every row as the template says, from getting two Major
# SCHEMA_EMPTY_COLUMN findings. SENSOR_SHIELDING_TYPE reads "No shield: NA" in
# the template; SENSOR_LENGTH is for sensors measuring across a range of depths,
# which the checks treat as soil-moisture sensors (.sl_measurement_class).
#
# The column is left alone only when every row is accounted for. A row is
# accounted for when NA is the right answer there (no shield, or a point
# sensor), or when another check reports its empty cell by itself: a sensor with
# a shield, a soil-moisture sensor, or a sensor whose measurement cannot be
# read, but only on a sheet that check reads. The finding stays when any row is
# not accounted for, e.g., a shield answer the check cannot read
# (.SCHEMA_NA_EXPECTED in validate_schema.R).

na_sch <- function() {
  mebr:::.apply_schema_overrides(mebr:::parse_schema(
    system.file("extdata", "columns_v3.xlsx", package = "mebr")))
}
na_meta <- function(meas = c("TEMPERATURE", "TEMPERATURE", "RELATIVE_HUMIDITY"),
                    shield = "NO", type = NA_character_, len = NA_real_) {
  n <- length(meas)
  data.frame(meta_id = seq_len(n), Microclimate_measurement = meas,
             Sensor_shielding = rep_len(shield, n),
             Sensor_shielding_type = rep_len(type, n),
             Sensor_height = rep_len(c(-3, 10, 100), n),
             Sensor_length = rep_len(len, n), stringsAsFactors = FALSE)
}
na_empty <- function(res) toupper(res$all_na_cols)

test_that("no shields and only point sensors: neither column is reported as empty", {
  res <- mebr:::validate_schema(na_meta(), "Metadata", na_sch())
  expect_false("SENSOR_SHIELDING_TYPE" %in% na_empty(res))
  expect_false("SENSOR_LENGTH" %in% na_empty(res))
  # The words as submitters write them read the same.
  res2 <- mebr:::validate_schema(
    na_meta(meas = c("Temperature", "relative humidity", "Dew point"),
            shield = c("No", "no shield", "")),
    "Metadata", na_sch())
  expect_false("SENSOR_SHIELDING_TYPE" %in% na_empty(res2))
  expect_false("SENSOR_LENGTH" %in% na_empty(res2))
})

test_that("a column left out altogether is not reported as missing either", {
  df <- na_meta()
  df$Sensor_shielding_type <- NULL
  df$Sensor_length <- NULL
  res <- mebr:::validate_schema(df, "Metadata", na_sch())
  expect_false("SENSOR_SHIELDING_TYPE" %in% toupper(res$unmatched_schema))
  expect_false("SENSOR_LENGTH" %in% toupper(res$unmatched_schema))
  # (The check still reports a column that is missing for other reasons.)
  expect_true("COUNTRY_CODE" %in% toupper(res$unmatched_schema))
})

test_that("a shielded sensor is reported row by row (0.9.100), so the empty shield type is not reported too", {
  # The shield check names the rows (SENSOR_SHIELDING_TYPE_MISSING), so the
  # column-wide finding stands aside for them (test-length-and-shielding-rows.R).
  res <- mebr:::validate_schema(na_meta(shield = c("NO", "YES", "NO")), "Metadata", na_sch())
  expect_false("SENSOR_SHIELDING_TYPE" %in% na_empty(res))
  # ...and the template's own word for a shield too.
  res2 <- mebr:::validate_schema(na_meta(shield = c("No", "Yes", "No")), "Metadata", na_sch())
  expect_false("SENSOR_SHIELDING_TYPE" %in% na_empty(res2))
  # A column missing altogether is not reported either.
  df <- na_meta(shield = c("NO", "YES", "NO")); df$Sensor_shielding_type <- NULL
  expect_false("SENSOR_SHIELDING_TYPE" %in%
               toupper(mebr:::validate_schema(df, "Metadata", na_sch())$unmatched_schema))
  # A shield answer the check cannot read is nobody's row, so the finding stays.
  res3 <- mebr:::validate_schema(na_meta(shield = c("NO", "Under shrub", "NO")), "Metadata", na_sch())
  expect_true("SENSOR_SHIELDING_TYPE" %in% na_empty(res3))
})

test_that("a soil-moisture sensor, or a measurement the check cannot read, is reported row by row (0.9.100), so the empty length is not reported too", {
  # SENSOR_LENGTH_MISSING and SENSOR_LENGTH_UNDETERMINED name the rows
  # (test-length-and-shielding-rows.R); on a sheet the length check does not read the
  # finding stays.
  for (meas in list(c("TEMPERATURE", "SOIL_MOISTURE", "TEMPERATURE"),
                    c("TEMPERATURE", "Foo", "TEMPERATURE"),
                    c("TEMPERATURE", NA, "TEMPERATURE"))) {
    res <- mebr:::validate_schema(na_meta(meas = meas), "Metadata", na_sch())
    expect_false("SENSOR_LENGTH" %in% na_empty(res), info = paste(meas, collapse = ","))
    res2 <- mebr:::validate_schema(na_meta(meas = meas), "Metadata_", na_sch())
    expect_true("SENSOR_LENGTH" %in% na_empty(res2), info = paste(meas, collapse = ","))
  }
})

test_that("only the two columns, and only on the Metadata sheet, are covered", {
  sch <- na_sch()
  df <- na_meta()
  expect_identical(mebr:::.schema_na_expected_rows("METADATA", "SENSOR_ACCURACY", df,
                                                   sch$rules$METADATA), rep(FALSE, 3L))
  expect_identical(mebr:::.schema_na_expected_rows("PEOPLE", "SENSOR_LENGTH", df,
                                                   sch$rules$METADATA), rep(FALSE, 3L))
  expect_false(mebr:::.schema_empty_as_template_asks("METADATA", "SENSOR_LENGTH",
                                                     df[0, ], sch$rules$METADATA))
  expect_identical(names(mebr:::.SCHEMA_NA_EXPECTED), "METADATA")
  expect_setequal(names(mebr:::.SCHEMA_NA_EXPECTED$METADATA),
                  c("SENSOR_SHIELDING_TYPE", "SENSOR_LENGTH"))
})

test_that("end to end: a file with no shield and 'NA' as the template says gets no empty-column finding", {
  na_file <- function(shield, env = parent.frame()) {
    dir <- withr::local_tempdir(.local_envir = env)
    wb <- openxlsx::loadWorkbook(test_path("fixtures", "ExamplePass.xlsx"))
    hdr <- names(openxlsx::read.xlsx(wb, "Metadata", rows = 1:2))
    for (cv in list(c("Sensor_shielding", shield), c("Sensor_shielding_type", "NA"),
                    c("Sensor_length", "NA")))
      openxlsx::writeData(wb, "Metadata", cv[2], startCol = which(hdr == cv[1]),
                          startRow = 2L, colNames = FALSE)
    openxlsx::saveWorkbook(wb, file.path(dir, "ExamplePass.xlsx"))
    out <- withr::local_tempdir(.local_envir = env)
    utils::capture.output(suppressWarnings(suppressMessages(
      run_pipeline(mdb_config(dir, out, validate_only = TRUE)))))
    f <- list.files(out, "_FLAGS[.]csv$", recursive = TRUE, full.names = TRUE)
    fl <- utils::read.csv(f[[1]], stringsAsFactors = FALSE)
    toupper(fl$column[fl$flag_code == "SCHEMA_EMPTY_COLUMN"])
  }
  empty_no <- na_file("No")
  expect_false("SENSOR_SHIELDING_TYPE" %in% empty_no)
  expect_false("SENSOR_LENGTH" %in% empty_no)
  # With a shield, the empty shield type is the shield check's finding for that
  # sensor (SENSOR_SHIELDING_TYPE_MISSING, 0.9.100), not a second one for the
  # column; the temperature sensor's length is still not reported.
  empty_yes <- na_file("Yes")
  expect_false("SENSOR_SHIELDING_TYPE" %in% empty_yes)
  expect_false("SENSOR_LENGTH" %in% empty_yes)
})
