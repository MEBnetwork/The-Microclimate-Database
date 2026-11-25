# The line a schema violation gets in the PDF's findings table and _FLAGS.csv
# (build_error_table): the flagged values are named, a full stop closes the
# reason, and the advice follows as its own sentence. The message for a value
# that is not a number is "Should be a number.", not "Should be numerical!".

iv_report <- function(col, errors, level = "Critical") {
  none <- list(MISSING = character(0), ERRORS = list())
  e <- stats::setNames(list(list(errors = errors)), col)
  r <- list(METADATA = list(Critical = none, Major = none, Minor = none))
  r$METADATA[[level]] <- list(MISSING = character(0), ERRORS = e)
  r
}

test_that("the flagged values are shown, though the column's capitals differ from the sheet's", {
  # The schema's name is upper case and the detail frame's column is named as
  # submitted, so the two are matched the way normalise_colname() does;
  # otherwise the values would never be shown.
  err <- data.frame(Raw_data_identifier = c("P1", "P2"),
                    Microclimate_measurement = c("Incident radiation", "Incident radiation"),
                    error = "Values should be in the list", stringsAsFactors = FALSE)
  et <- build_error_table(iv_report("MICROCLIMATE_MEASUREMENT", err))
  expect_identical(et$Flag, "SCHEMA_LEVELS_VIOLATION")
  expect_identical(et$Issue, paste0(
    "2 invalid values (e.g. 'Incident radiation'): Values should be in the list. Fix: ",
    "Replace the value with one from the standard list shown with the finding in the review ",
    "workbook, using the exact spelling from that list (for example 'YES', not 'Y'). Please ",
    "check spaces, capitals and dashes too. If your value is something the list does not have ",
    "yet, please get in touch with the MDB team so it can be added."))
  # The key column is not mistaken for the value column, and spaces and
  # punctuation in the submitted name do not matter.
  err2 <- data.frame(`Microclimate measurement` = c("Rain", "Snow", "Rain"), row = 1:3,
                     error = "Values should be in the list", check.names = FALSE,
                     stringsAsFactors = FALSE)
  names(err2)[2] <- "Raw_data_identifier"
  et2 <- build_error_table(iv_report("MICROCLIMATE_MEASUREMENT", err2))
  expect_match(et2$Issue, "^3 invalid values [(]e[.]g[.] 'Rain', 'Snow'[)]: Values should be in the list[.] Fix: ")
  # One value, and more than five distinct ones.
  one <- data.frame(row = 1L, Elevation = "abc", error = "Should be a number.", stringsAsFactors = FALSE)
  expect_match(build_error_table(iv_report("ELEVATION", one, "Major"))$Issue,
               "^1 invalid value [(]e[.]g[.] 'abc'[)]: Should be a number[.] Fix: ")
  many <- data.frame(row = 1:7, Elevation = letters[1:7], error = "Should be a number.",
                     stringsAsFactors = FALSE)
  expect_match(build_error_table(iv_report("ELEVATION", many, "Major"))$Issue,
               "^7 invalid values [(]e[.]g[.] 'a', 'b', 'c', 'd', 'e' [(][+]2 more, see the review workbook[)][)]: Should be a number[.] ")
})

test_that("the People sheet's values are not printed: no contact detail in the PDF or _FLAGS.csv", {
  # The Metadata findings name their values; the People sheet holds names,
  # e-mail addresses and ORCIDs, so it shows none. It keeps the count and the
  # reason.
  err <- data.frame(row = 1:2, Email = c("not-an-address", "also bad"),
                    error = "The email isn't valid", stringsAsFactors = FALSE)
  r <- iv_report("EMAIL", err)
  names(r) <- "PEOPLE"
  et <- build_error_table(r)
  expect_identical(et$Flag, "SCHEMA_EMAIL_INVALID")
  expect_match(et$Issue, "^2 invalid values: The email isn't valid[.]")
  expect_false(grepl("not-an-address|also bad|e[.]g[.]", et$Issue))
  orc <- data.frame(row = 1L, Orcid = "1234", error = "This ORCID structure should be XXXX-XXXX-XXXX-XXXX",
                    stringsAsFactors = FALSE)
  r2 <- iv_report("ORCID", orc)
  names(r2) <- "PEOPLE"
  expect_false(grepl("1234", build_error_table(r2)$Issue, fixed = TRUE))
  # The same finding on the Metadata sheet still names its value.
  expect_match(build_error_table(iv_report("ORCID", orc))$Issue, "(e.g. '1234')", fixed = TRUE)
})

test_that("a full stop closes the reason unless it ends in punctuation", {
  mk <- function(col, msg, val = "x", level = "Major") {
    d <- data.frame(row = 1L, v = val, error = msg, stringsAsFactors = FALSE)
    names(d)[2] <- col
    build_error_table(iv_report(toupper(col), d, level))$Issue
  }
  expect_match(mk("Elevation", "Should be a number."), "Should be a number[.] Fix:")
  expect_false(grepl("[.][.]", mk("Elevation", "Should be a number.")))
  expect_match(mk("Elevation", "Values out of range (must be between 1 and 12)"),
               "Values out of range [(]must be between 1 and 12[)][.] Fix:")
  expect_match(mk("Email", "The email isn't valid"), "The email isn't valid[.]( Fix:|$)")
  expect_match(mk("Doi", "Invalid DOI format"), "Invalid DOI format[.]( Fix:|$)")
})

test_that("the validator says 'Should be a number.' and the report still maps it to its code", {
  expect_identical(unname(.SCHEMA_ERR_MSG_TO_CODE["Should be a number."]), "SCHEMA_NUMERIC_INVALID")
  expect_false("Should be numerical!" %in% names(.SCHEMA_ERR_MSG_TO_CODE))
  # The workbook's mark reads the same message, without a full stop before the value.
  sr <- list(`D/Metadata` = list(
    flags = data.frame(flag = "schema_numeric", column = "Elevation", severity = "MAJOR",
                       stringsAsFactors = FALSE),
    details = list(Elevation = data.frame(row = 1L, Elevation = "abc", error = "Should be a number.",
                                          stringsAsFactors = FALSE))))
  pr <- .schema_to_per_row("D", sr, list(Metadata = data.frame()))
  expect_identical(pr$flag_code, "SCHEMA_NUMERIC_INVALID")
  expect_identical(pr$detail, "Should be a number: 'abc'")
  # ... and the validator writes it.
  src <- paste(readLines(testthat::test_path("..", "..", "R", "validate_schema.R"), warn = FALSE),
               collapse = "\n")
  skip_if(!nzchar(src))
  expect_true(grepl("NUMERIC  = \"Should be a number.\"", src, fixed = TRUE))
  expect_false(grepl("NUMERIC  = \"Should be numerical", src, fixed = TRUE))
})

test_that("SCHEMA_LEVELS_VIOLATION: the glossary text and its advice, as approved", {
  g <- .FLAG_GLOSSARY$SCHEMA_LEVELS_VIOLATION
  expect_identical(g$description, paste(
    "The value in this cell is not one of the accepted options for this column. The accepted",
    "options are shown with the finding in the review workbook, which comes with your report.",
    "Differences in capitalisation, spacing, and a few known alternative spellings have already",
    "been allowed for."))
  expect_false(grepl("depends on the column", g$description, fixed = TRUE))
  expect_identical(g$suggestion, paste(
    "Replace the value with one from the standard list shown with the finding in the review",
    "workbook, using the exact spelling from that list (for example 'YES', not 'Y'). Please",
    "check spaces, capitals and dashes too. If your value is something the list does not have",
    "yet, please get in touch with the MDB team so it can be added."))
  expect_false(grepl("believe your value is correct", g$suggestion, fixed = TRUE))
  # Only there: not for numbers, ranges, DOIs, e-mail addresses or ORCIDs.
  for (code in c("SCHEMA_NUMERIC_INVALID", "SCHEMA_RANGE_VIOLATION", "SCHEMA_DOI_INVALID",
                 "SCHEMA_EMAIL_INVALID", "SCHEMA_ORCID_INVALID"))
    expect_false(grepl("get in touch", .FLAG_GLOSSARY[[code]]$suggestion, fixed = TRUE), info = code)
})

test_that("the Summary's temperature status cells say Flagged, not Fired", {
  b <- list(per_row = data.frame(flag_code = "TEMP_RANGE_UNUSUAL", value = c(122, 130),
                                 stringsAsFactors = FALSE),
            summary = list(n_scanned = 10007458L, by_flag = list(
              TEMP_RANGE_UNUSUAL = list(n_rows = 2L, n_sensors = 1L),
              TEMP_FLATLINE_SUSPECTED = list(n_runs = 9L, n_sensors = 5L, longest_run = 60L),
              TEMP_SPIKE_SUSPECTED = list(n_rows = 128L, n_sensors = 1L))))
  df <- .build_checks_performed_df(b)
  st <- stats::setNames(df$Status, df$Flag)
  expect_identical(st[["TEMP_FLATLINE_SUSPECTED"]], "Flagged - 9 run(s) across 5 sensor(s)")
  expect_identical(st[["TEMP_SPIKE_SUSPECTED"]],
                   "Flagged - 128 of 10007458 row(s) = <0.01%, across 1 sensor(s)")
  expect_match(st[["TEMP_RANGE_UNUSUAL"]], "^Flagged - 2 of 10007458 row[(]s[)] = ")
  expect_false(any(grepl("Fired", df$Status, fixed = TRUE)))
  # A check with no finding keeps its word.
  expect_identical(st[["TEMP_FAILURE_SENTINEL"]], "No findings")
})

test_that("the five reworded advice and example sentences, as the findings give them", {
  # TS_VALUE_OUT_OF_RANGE's advice for the file (validate_value_range.R).
  f <- validate_value_range(list(
    Metadata = data.frame(RAW_DATA_IDENTIFIER = "R1", MICROCLIMATE_MEASUREMENT = "RELATIVE_HUMIDITY",
                          UNIT = "%", stringsAsFactors = FALSE),
    `Raw time series data` = data.frame(RAW_DATA_IDENTIFIER = rep("R1", 3), VALUE = c(45, 400, -20),
                                        stringsAsFactors = FALSE)))$flags
  expect_match(f$suggestion[1],
               "or the logger wrote a code for a failed measurement rather than a value.",
               fixed = TRUE)
  expect_false(grepl("reading", f$suggestion[1], fixed = TRUE))
  # The glossary's four.
  g <- .FLAG_GLOSSARY
  expect_match(g$TS_VALUE_OUT_OF_RANGE$suggestion, "whether the out-of-range values are real measurements",
               fixed = TRUE)
  expect_match(.FLAG_EXAMPLES[["TS_VALUE_OUT_OF_RANGE"]], "^A humidity sensor giving 400 when relative humidity")
  expect_identical(.FLAG_EXAMPLES[["TEMP_RANGE_UNUSUAL"]], paste(
    "A value of 122 from an air-temperature sensor is likely 122 F (about 50 C) entered as Celsius,",
    "or a stray extra digit."))
  expect_match(g$MC_UNIT_MEASUREMENT_MISMATCH$suggestion, "If the values are what the measurement says, correct the UNIT; ",
               fixed = TRUE)
})

