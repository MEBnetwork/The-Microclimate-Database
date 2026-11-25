# Column definitions, and the guard that keeps them tied to the submission
# template.
#
# The gap this closes: columns_v3.xlsx has no place for a description, and the
# only definition a submitter ever gets is the template's instruction row, which
# the pipeline strips on upload. So the meaning of a column could drift between
# the template, the schema and the app with nothing to notice. The test that
# matters here is the template-drift one.

test_that("the bundled table loads and covers the two columns we defined", {
  tbl <- mebr:::.load_column_descriptions()
  expect_true(nrow(tbl) >= 2L)
  expect_true(all(c("sheet", "column", "description") %in% names(tbl)))
  for (col in c("SENSOR_HEIGHT", "SENSOR_LENGTH")) {
    d <- mdb_column_description(col)
    expect_false(is.na(d), info = col)
    expect_true(nzchar(d), info = col)
  }
})

test_that("every described column is a real schema column", {
  # A description naming a column that does not exist is a typo that would
  # otherwise sit there silently, describing nothing.
  tbl <- mebr:::.load_column_descriptions()
  sc  <- mebr:::parse_schema(system.file("extdata", "columns_v3.xlsx",
                                         package = "mebr"))
  for (i in seq_len(nrow(tbl))) {
    cols <- sc$all_cols[[tbl$sheet[i]]]
    expect_false(is.null(cols),
                 info = paste("unknown sheet:", tbl$sheet[i]))
    expect_true(tbl$column[i] %in% cols,
                info = paste(tbl$sheet[i], tbl$column[i]))
  }
})

test_that("the recorded template text still matches what ingest.R strips", {
  # THE POINT OF THIS FILE. The template's instruction row is the only place the
  # meaning was ever written down, and ingest.R carries those strings in order
  # to delete them on upload. If the template is reworded and ingest.R follows,
  # this fails and the description gets revisited instead of quietly drifting.
  tbl   <- mebr:::.load_column_descriptions()
  strip <- mebr:::.instruction_strings
  has_template <- !is.na(tbl$template_text) & nzchar(tbl$template_text)
  expect_true(any(has_template))
  for (i in which(has_template)) {
    expect_true(tbl$template_text[i] %in% strip,
                info = paste(tbl$column[i],
                             "template text is not in .instruction_strings;",
                             "the template wording changed, so revisit the",
                             "description before updating this row"))
  }
})

test_that("an unknown column returns NA rather than erroring", {
  # Most columns have no entry and that is expected while the table grows, so
  # callers must be able to treat "no description" as "say nothing".
  expect_true(is.na(mdb_column_description("NO_SUCH_COLUMN")))
  expect_true(is.na(mdb_column_description("SENSOR_LENGTH", sheet = "PEOPLE")))
  expect_true(is.na(mdb_column_description(NA_character_)))
})

test_that("lookup is case and whitespace insensitive", {
  a <- mdb_column_description("SENSOR_LENGTH")
  expect_identical(mdb_column_description("sensor_length"), a)
  expect_identical(mdb_column_description("  Sensor_Length  "), a)
  expect_identical(mdb_column_description("SENSOR_LENGTH", sheet = "metadata"), a)
})

test_that("the SENSOR_LENGTH definition names the reference point", {
  # SENSOR_LENGTH can be read in two defensible ways (the length over which the
  # sensor measures, or the length of its visible housing), and nothing said
  # which one is meant. The definition has to settle it explicitly.
  d <- mdb_column_description("SENSOR_LENGTH")
  expect_match(d, "not the length of the visible housing", fixed = TRUE)
  expect_match(d, "single point", fixed = TRUE)
})

test_that("the loader rejects a malformed table", {
  wr <- function(lines) { p <- tempfile(fileext = ".csv"); writeLines(lines, p); p }
  bad <- wr(c("sheet,column", "METADATA,SENSOR_LENGTH"))
  expect_error(mebr:::.load_column_descriptions(bad), "missing required columns")
  dup <- wr(c("sheet,column,description",
              "METADATA,SENSOR_LENGTH,one",
              "metadata, sensor_length ,two"))
  expect_error(mebr:::.load_column_descriptions(dup), "duplicate")
  blank <- wr(c("sheet,column,description", "METADATA,SENSOR_LENGTH,"))
  expect_error(mebr:::.load_column_descriptions(blank), "needs a description")
  on.exit(unlink(c(bad, dup, blank)), add = TRUE)
})

test_that("an explicit path bypasses the session cache", {
  invisible(mebr:::.load_column_descriptions())
  p <- tempfile(fileext = ".csv")
  writeLines(c("sheet,column,description", "METADATA,ELEVATION,a test entry"), p)
  on.exit(unlink(p), add = TRUE)
  t2 <- mebr:::.load_column_descriptions(p)
  expect_identical(nrow(t2), 1L)
  # ... and the bundled table is still intact behind it.
  expect_false(is.na(mdb_column_description("SENSOR_LENGTH")))
})

test_that("the flag suggestion is the glossary's How to fix, which names no device's length", {
  # The suggestion is the glossary's How to fix, not the column's definition,
  # and it names no device's length, because the app does not state a length it
  # cannot vouch for.
  df <- data.frame(
    RAW_DATA_IDENTIFIER = "R1", LOGGER_BRAND = "TOMST", LOGGER_TYPE = "TMS4",
    MICROCLIMATE_MEASUREMENT = "SOIL_MOISTURE", SENSOR_LENGTH = NA_real_,
    stringsAsFactors = FALSE)
  f <- validate_sensor_length(df)$flags
  expect_identical(f$flag[1], "SENSOR_LENGTH_MISSING")
  expect_identical(f$suggestion[1], paste(
    "Please fill in SENSOR_LENGTH (in cm, a positive number) for the affected rows. It is the length",
    "over which the sensor takes its measurement, not the length of the visible housing. Please take",
    "it from the manufacturer's specifications for your logger model, or measure it on the logger",
    "itself."))
  expect_identical(f$suggestion[1], .FLAG_GLOSSARY[["SENSOR_LENGTH_MISSING"]]$suggestion)
  expect_false(grepl("[0-9] cm", f$suggestion[1]))
})
