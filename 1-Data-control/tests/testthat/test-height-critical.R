# A missing sensor height is Critical.
# For the 11 measurement types that need a height
# (.HEIGHT_REQUIRED_MEASUREMENTS, the single list that every height check
# reads), a height that is empty, not a number, or absent with its whole column
# is one Critical MC_HEIGHT_MISSING; the schema does not raise its own Major for
# the same cells. The app's height question writes one number into the missing
# heights only (empty, or not a single number, which counts as missing) through
# mdb_config(height_answer =), after the height conversions, so it is never
# converted. The SENSOR_SHIELDING rule then applies as for any other sensor: a
# blank shield answer is filled with NO, except for an above-ground temperature
# or humidity sensor, which must give one. This file holds the pipeline; the
# app's question is in test-app-height-answer.R.

md <- function(meas, height, shield = NA_character_, rdi = NULL) {
  n <- length(meas)
  data.frame(META_ID = seq_len(n),
             RAW_DATA_IDENTIFIER = rdi %||% paste0("R", seq_len(n)),
             MICROCLIMATE_MEASUREMENT = meas, SENSOR_HEIGHT = height,
             SENSOR_SHIELDING = shield, stringsAsFactors = FALSE)
}
reset_log <- function() {
  if (is.environment(.transform_env)) .transform_env$records <- list()
}
the_11 <- c("TEMPERATURE", "SOIL_MOISTURE", "SOIL_WATER_POTENTIAL",
            "RELATIVE_HUMIDITY", "DEW_POINT", "ATMOSPHERIC_PRESSURE",
            "VAPOUR_PRESSURE", "VAPOUR_PRESSURE_DEFICIT", "WIND_SPEED",
            "GUST_SPEED", "SOLAR_RADIATION")
the_4 <- c("SNOW_DEPTH", "PRECIPITATION", "MAXIMUM_RAINFALL_RATE",
           "OXYGEN_CONCENTRATION")
schema <- function() mebr:::.apply_schema_overrides(
  mebr:::parse_schema(system.file("extdata", "columns_v3.xlsx", package = "mebr")))

# ExamplePass (one TEMPERATURE sensor at 15 cm, shield YES), with its heights
# and shield answers set per sensor; extra sensors copy the first, on the same
# timeseries sheet. NA leaves the cell empty.
example_with <- function(heights, shields = rep("YES", length(heights)),
                         dir = withr::local_tempdir(.local_envir = parent.frame())) {
  skip_if_not_installed("openxlsx")
  fx <- test_path("fixtures", "ExamplePass.xlsx")
  ts_sheet <- "Raw time series data"
  meta <- as.data.frame(readxl::read_excel(fx, sheet = "Metadata"))
  ts <- as.data.frame(readxl::read_excel(fx, sheet = ts_sheet))
  wb <- openxlsx::loadWorkbook(fx)
  n <- length(heights)
  rows <- meta[rep(1L, n), , drop = FALSE]
  rows$meta_id <- seq_len(n)
  rows$Raw_data_identifier <- c(meta$Raw_data_identifier[1],
                                sprintf("DemoPlot1_Temperature%d", seq_len(n)[-1]))
  rows$Sensor_code <- paste0(rows$Sensor_code, c("", seq_len(n)[-1]))
  rows$Sensor_height <- heights
  rows$Sensor_shielding <- shields
  openxlsx::deleteData(wb, "Metadata", cols = seq_len(ncol(meta)), rows = 2:10,
                       gridExpand = TRUE)
  openxlsx::writeData(wb, "Metadata", rows, startRow = 2L, colNames = FALSE)
  all_ts <- do.call(rbind, lapply(rows$Raw_data_identifier, function(r) {
    t <- ts; t$Raw_data_identifier <- r; t }))
  openxlsx::deleteData(wb, ts_sheet, cols = 1:10, rows = 1:60, gridExpand = TRUE)
  openxlsx::writeData(wb, ts_sheet, all_ts)
  if (n > 1L) {
    phdr <- names(openxlsx::read.xlsx(wb, "People", rows = 1:2))
    openxlsx::writeData(wb, "People", sprintf("1-%d", n),
                        startCol = which(phdr == "meta_id"), startRow = 2L,
                        colNames = FALSE)
  }
  openxlsx::saveWorkbook(wb, file.path(dir, "ExamplePass.xlsx"), overwrite = TRUE)
  dir
}
check <- function(dir, ...) suppressWarnings(suppressMessages(run_pipeline(
  mdb_config(dir, withr::local_tempdir(.local_envir = parent.frame()),
             validate_only = TRUE, reference_year = 2026L, ...))))
recheck <- function(st, dir, ...) suppressWarnings(suppressMessages(run_revalidate(
  st$state_after_clean,
  mdb_config(dir, withr::local_tempdir(.local_envir = parent.frame()),
             validate_only = TRUE, reference_year = 2026L, ...))))
flag_table <- function(st) build_error_table(st$batch_tr$report[["ExamplePass"]])
meta_of <- function(st) st$norm$data$ExamplePass$Metadata
heights_of <- function(st) {
  m <- meta_of(st)
  suppressWarnings(as.numeric(m[[find_col(m, "SENSOR_HEIGHT")]]))
}


# ---- the list, and the check ------------------------------------------------

test_that("the types that need a height are one list: 11 of the template's 15", {
  expect_setequal(mebr:::.HEIGHT_REQUIRED_MEASUREMENTS, the_11)
  vocab <- schema()$rules$METADATA$MICROCLIMATE_MEASUREMENT$values
  expect_setequal(c(the_11, the_4), vocab)
  expect_identical(mebr:::.mc_height_required(c(" temperature", "SNOW_DEPTH", NA)),
                   c(TRUE, FALSE, FALSE))
})

test_that("a missing height is Critical for each of the 11 types, and for none of the 4", {
  for (m in the_11) {
    res <- validate_microclimate(md(m, NA_real_))
    hit <- res$flags[res$flags$flag == "MC_HEIGHT_MISSING", , drop = FALSE]
    expect_identical(nrow(hit), 1L, info = m)
    expect_identical(hit$severity, "CRITICAL", info = m)
    expect_identical(res$per_row$severity[res$per_row$flag_code == "MC_HEIGHT_MISSING"],
                     "CRITICAL", info = m)
  }
  for (m in the_4) {
    res <- validate_microclimate(md(m, NA_real_))
    expect_false("MC_HEIGHT_MISSING" %in% res$flags$flag, info = m)
  }
  # A legacy name keeps its sign check but is not on the list.
  expect_false("MC_HEIGHT_MISSING" %in% validate_microclimate(md("LIGHT", NA_real_))$flags$flag)
  # The glossary says so too, and it blocks.
  expect_identical(mebr:::.FLAG_GLOSSARY$MC_HEIGHT_MISSING$severity, "CRITICAL")
  expect_true(mdb_explain_flag("MC_HEIGHT_MISSING")$blocks)
  expect_match(mebr:::.FLAG_GLOSSARY$MC_HEIGHT_MISSING$suggestion,
               "on the Review tab in the app", fixed = TRUE)
  # Its description (shown on the Findings tab, the PDF glossary and the
  # workbook) covers a height that is not a single number, and no longer names
  # light, the legacy type that does not raise it.
  desc <- mebr:::.FLAG_GLOSSARY$MC_HEIGHT_MISSING$description
  expect_match(desc, "SENSOR_HEIGHT is empty, or not a single number,", fixed = TRUE)
  expect_false(grepl("light", desc, ignore.case = TRUE))
  for (w in c("humidity", "dew point", "pressure", "wind or gust speed", "solar radiation"))
    expect_match(desc, w, fixed = TRUE, info = w)
})

test_that("an empty cell, a word, and a missing column are each the one finding, worded as such", {
  blank <- validate_microclimate(md(c("TEMPERATURE", "TEMPERATURE"), c(NA, NA)))
  expect_identical(nrow(blank$flags), 1L)
  expect_match(blank$flags$description, "2 rows where MICROCLIMATE_MEASUREMENT is 'TEMPERATURE' but SENSOR_HEIGHT is missing", fixed = TRUE)
  text <- validate_microclimate(md("SOIL_MOISTURE", "from -10 to -20"))
  expect_match(text$flags$description,
               "SENSOR_HEIGHT is not a single number ('from -10 to -20')", fixed = TRUE)
  expect_match(text$per_row$detail, "got 'from -10 to -20'", fixed = TRUE)
  nocol <- validate_microclimate(md(c("TEMPERATURE", "SOIL_MOISTURE"), c(1, 1))[,
    c("META_ID", "RAW_DATA_IDENTIFIER", "MICROCLIMATE_MEASUREMENT")])
  expect_identical(sort(nocol$flags$flag), c("MC_HEIGHT_MISSING", "MC_HEIGHT_MISSING"))
  expect_true(all(grepl("the sheet has no SENSOR_HEIGHT column", nocol$flags$description,
                        fixed = TRUE)))
  # A height that is there is not missing.
  expect_identical(nrow(validate_microclimate(md("TEMPERATURE", 15))$flags), 0L)
})

test_that("the schema stands aside on those rows, and keeps the others", {
  sch <- schema()
  expect_identical(sch$rules$METADATA$SENSOR_HEIGHT$rows_checked_by, "validate_microclimate")
  # The template itself is unchanged; only the code-side override hands rows over.
  raw <- mebr:::parse_schema(system.file("extdata", "columns_v3.xlsx", package = "mebr"))
  expect_null(raw$rules$METADATA$SENSOR_HEIGHT$rows_checked_by)
  one <- function(df) validate_schema(df, "Metadata", sch)
  is_height <- function(res) toupper(res$flags$column) %in% "SENSOR_HEIGHT"
  # No column at all, with sensors that need one: no missing-column finding.
  absent <- one(md(c("TEMPERATURE", "PRECIPITATION"), c(1, 1))[,
    c("META_ID", "RAW_DATA_IDENTIFIER", "MICROCLIMATE_MEASUREMENT")])
  expect_false("SENSOR_HEIGHT" %in% absent$unmatched_schema)
  expect_false(any(is_height(absent)))
  # Empty on every row: no empty-column finding.
  empty <- one(md(c("TEMPERATURE", "PRECIPITATION"), c(NA_real_, NA_real_)))
  expect_false("SENSOR_HEIGHT" %in% empty$all_na_cols)
  # A word where a temperature height should be: not the schema's numeric finding.
  word <- one(md(c("TEMPERATURE", "PRECIPITATION"), c("aboveground", "5")))
  expect_false(any(is_height(word)))
  expect_false("SENSOR_HEIGHT" %in% names(word$details))
  # ... but a precipitation sensor's height is still the schema's to check,
  word2 <- one(md(c("TEMPERATURE", "PRECIPITATION"), c("5", "aboveground")))
  expect_true(any(is_height(word2)))
  expect_identical(word2$details$SENSOR_HEIGHT$SENSOR_HEIGHT, "aboveground")
  # and a sheet with no sensor that needs a height keeps the missing-column finding.
  rain <- one(md("PRECIPITATION", 1)[, c("META_ID", "RAW_DATA_IDENTIFIER",
                                          "MICROCLIMATE_MEASUREMENT")])
  expect_true("SENSOR_HEIGHT" %in% rain$unmatched_schema)
})

test_that("mdb_explain names the hand-off, which depends on the measurement", {
  e <- mdb_explain("Metadata", "SENSOR_HEIGHT", "aboveground")
  expect_true("rows" %in% e$steps$stage)
  expect_match(e$steps$detail[e$steps$stage == "rows"], "MC_HEIGHT_MISSING", fixed = TRUE)
  expect_match(e$steps$detail[e$steps$stage == "rows"], "SOLAR_RADIATION", fixed = TRUE)
  # It points at the schema's result for the other measurements, which is the
  # step printed before it.
  expect_lt(which(e$steps$stage == "validate"), which(e$steps$stage == "rows"))
  expect_match(e$steps$detail[e$steps$stage == "rows"],
               "The result above is for the other measurements", fixed = TRUE)
})


# ---- the answer ---------------------------------------------------------------

test_that("an answer fills only the missing heights of the sensors that need one, and logs it", {
  reset_log()
  df <- md(c("TEMPERATURE", "SOIL_MOISTURE", "TEMPERATURE", "PRECIPITATION", "TEMPERATURE"),
           c(NA, NA, "10", NA, "aboveground"))
  st <- list(norm = list(DS = list(Metadata = df)))
  # Below the surface: one of them measures soil moisture.
  out <- mebr:::.apply_height_answer(st, -15)
  # A height that is not a single number counts as missing and is replaced; a
  # number the file gives and a precipitation sensor's height are left alone.
  expect_identical(out$norm$DS$Metadata$SENSOR_HEIGHT,
                   c("-15", "-15", "10", NA, "-15"))
  expect_identical(out$height_answered$DS$rows, c(1L, 2L, 5L))
  recs <- .transform_env$records[["DS"]]
  expect_identical(length(recs), 1L)
  expect_identical(recs[[1]]$stage, "height_answer")
  expect_identical(recs[[1]]$n_affected, 3L)
  expect_identical(recs[[1]]$canonical, "-15")
  expect_identical(recs[[1]]$original, "(empty), 'aboveground'")
  expect_match(recs[[1]]$note, "Set SENSOR_HEIGHT to -15 cm for 3 sensor(s)", fixed = TRUE)
  expect_match(recs[[1]]$note, "(2 TEMPERATURE, 1 SOIL_MOISTURE)", fixed = TRUE)
  expect_match(recs[[1]]$note, "entered by the submitter in the app", fixed = TRUE)
  expect_match(recs[[1]]$note,
               "1 of them gave a height that is not a single number ('aboveground'); it was replaced.",
               fixed = TRUE)
  # A numeric column stays numeric; a missing column is created.
  num <- mebr:::.apply_height_answer(list(norm = list(DS = list(
    Metadata = md(c("TEMPERATURE", "TEMPERATURE"), c(NA, 5))))), -2.5)
  expect_identical(num$norm$DS$Metadata$SENSOR_HEIGHT, c(-2.5, 5))
  nocol <- mebr:::.apply_height_answer(list(norm = list(DS = list(
    Metadata = md("WIND_SPEED", 1)[, c("META_ID", "MICROCLIMATE_MEASUREMENT")]))), 200)
  expect_identical(nocol$norm$DS$Metadata$SENSOR_HEIGHT, 200)
  # Nothing to fill, or no number: nothing changes.
  full <- list(norm = list(DS = list(Metadata = md("TEMPERATURE", 3))))
  expect_identical(mebr:::.apply_height_answer(full, 9)$norm, full$norm)
  expect_identical(mebr:::.apply_height_answer(full, NA)$norm, full$norm)
})

test_that("the question covers exactly the cells the answer fills", {
  df <- md(c("TEMPERATURE", "SOIL_MOISTURE", "TEMPERATURE", "PRECIPITATION",
             "TEMPERATURE", "TEMPERATURE"),
           c(NA, NA, "10", NA, "aboveground", NA),
           shield = c(NA, NA, NA, NA, NA, "YES"))
  q <- mebr:::detect_missing_heights(list(Metadata = df))
  expect_length(q, 1L)
  q <- q[[1]]
  expect_identical(q$rows, c(1L, 2L, 5L, 6L))
  expect_identical(q$types, c(TEMPERATURE = 3L, SOIL_MOISTURE = 1L))
  expect_identical(q$side, "below")
  expect_identical(q$n_text, 1L)
  expect_identical(q$text_values, "aboveground")
  # The two temperature sensors with no shield answer; the third gives YES.
  expect_identical(q$n_shield_open, 2L)
  expect_identical(q$n_own, 1L)
  expect_identical(mebr:::.dh_types_label(c(TEMPERATURE = 8L, SOIL_MOISTURE = 4L)),
                   "8 TEMPERATURE, 4 SOIL_MOISTURE")
  out <- mebr:::.apply_height_answer(list(norm = list(DS = list(Metadata = df))), -7)
  expect_identical(out$height_answered$DS$rows, q$rows)
  # Only words: still the question, naming them.
  w <- mebr:::detect_missing_heights(list(Metadata = md(c("TEMPERATURE", "TEMPERATURE"),
                                                        c("-35/-40", "n/a cm"))))[[1]]
  expect_identical(c(w$n, w$n_text), c(2L, 2L))
  expect_identical(w$text_values, c("-35/-40", "n/a cm"))
})

test_that("one height has to fit: soil and air sensors together are not asked, and a height on the wrong side is not written", {
  # Soil moisture together with air humidity: here SOIL_MOISTURE,
  # RELATIVE_HUMIDITY and TEMPERATURE sensors, none with a height. Soil sensors
  # belong at or below the surface and air sensors at or above it. When the
  # sensors without a height include both a soil type and an air type, the app
  # asks no height question (.dh_height_side returns "none") and the submitter
  # has to write the heights in the file. An answer passed in anyway, even 0, is
  # refused with a "not applied" warning and no height is written.
  both <- md(c("SOIL_MOISTURE", "RELATIVE_HUMIDITY", "TEMPERATURE"), c(NA, NA, NA))
  expect_identical(mebr:::.dh_height_side(c("SOIL_MOISTURE", "RELATIVE_HUMIDITY")), "none")
  expect_length(mebr:::detect_missing_heights(list(Metadata = both)), 0L)
  expect_warning(b <- mebr:::.apply_height_answer(list(norm = list(DS = list(
    Metadata = both))), 0), "not applied")
  expect_true(all(is.na(b$norm$DS$Metadata$SENSOR_HEIGHT)))
  expect_length(b$height_answered, 0L)

  # Soil moisture with temperature: asked, on the soil side.
  soil <- md(c("SOIL_MOISTURE", "TEMPERATURE"), c(NA, NA))
  q <- mebr:::detect_missing_heights(list(Metadata = soil))[[1]]
  expect_identical(q$side, "below")
  expect_identical(mebr:::.dh_height_clash(q$types, 150), c(SOIL_MOISTURE = 1L))
  expect_length(mebr:::.dh_height_clash(q$types, 0), 0L)
  expect_length(mebr:::.dh_height_clash(q$types, -6), 0L)
  expect_warning(up <- mebr:::.apply_height_answer(list(norm = list(DS = list(
    Metadata = soil))), 150), "does not fit every sensor with no height")
  expect_true(all(is.na(up$norm$DS$Metadata$SENSOR_HEIGHT)))
  down <- mebr:::.apply_height_answer(list(norm = list(DS = list(Metadata = soil))), -6)
  expect_identical(down$norm$DS$Metadata$SENSOR_HEIGHT, c(-6, -6))

  # Air sensors: 0 or more. Temperature alone: anywhere.
  air <- md(c("RELATIVE_HUMIDITY", "WIND_SPEED"), c(NA, NA))
  expect_identical(mebr:::detect_missing_heights(list(Metadata = air))[[1]]$side, "above")
  expect_warning(mebr:::.apply_height_answer(list(norm = list(DS = list(Metadata = air))), -5),
                 "not applied")
  temp <- md(c("TEMPERATURE", "TEMPERATURE"), c(NA, NA))
  expect_identical(mebr:::detect_missing_heights(list(Metadata = temp))[[1]]$side, "any")
  expect_length(mebr:::.dh_height_clash(c(TEMPERATURE = 2L), -500), 0L)
})

test_that("mdb_config takes one height in centimetres, refuses anything else, and a re-check resumes across it", {
  dir <- withr::local_tempdir(); out <- withr::local_tempdir()
  file.copy(test_path("fixtures", "ExamplePass.xlsx"), file.path(dir, "ExamplePass.xlsx"))
  expect_identical(mdb_config(dir, out, height_answer = "-7.5")$height_answer, -7.5)
  expect_identical(mdb_config(dir, out, height_answer = 150)$height_answer, 150)
  expect_null(mdb_config(dir, out)$height_answer)
  for (bad in list("abc", c(1, 2), Inf, NA_real_))
    expect_error(mdb_config(dir, out, height_answer = bad), "single number")
  base <- mdb_config(dir, out, validate_only = TRUE)
  before <- mebr:::.mdb_resume_inputs(base)
  changed <- mdb_config(dir, out, validate_only = TRUE, height_answer = 15)
  expect_true(mebr:::.mdb_check_clean_inputs(before, changed))
  expect_error(mebr:::.mdb_check_run_inputs(before, changed),
               class = "mebr_cannot_resume")
  expect_error(mebr:::.mdb_check_run_inputs(before, changed),
               "the sensor height you entered")
})


# ---- through the pipeline ---------------------------------------------------

test_that("a missing height fails with one finding, and the answer clears it", {
  skip_on_cran()
  dir <- example_with(NA_real_)
  st <- check(dir)
  expect_equal(unname(st$verdicts), "FAIL")
  et <- flag_table(st)
  expect_identical(et$Flag[et$Severity == "Critical"], "MC_HEIGHT_MISSING")
  # One finding on the height, not a Major empty column beside the Critical.
  expect_identical(et$Flag[toupper(et$Column) == "SENSOR_HEIGHT"], "MC_HEIGHT_MISSING")
  q <- st$missing_height_detections$ExamplePass
  expect_length(q, 1L)
  expect_identical(q[[1]]$n, 1L)
  expect_true(q[[1]]$no_column)

  st2 <- check(dir, height_answer = 15)
  expect_equal(unname(st2$verdicts), "PASS")
  expect_length(st2$missing_height_detections, 0L)
  expect_equal(heights_of(st2), 15)
  tr <- get_transformations("ExamplePass")
  expect_true(any(tr$stage == "height_answer" & tr$canonical == "15"))
  # The re-check resumes from the end-of-clean state, as the app's does.
  st3 <- recheck(st, dir, height_answer = 15)
  expect_equal(unname(st3$verdicts), "PASS")
  expect_equal(heights_of(st3), 15)
  # Not on a check with no answer: the resumed state carries no stale height.
  st4 <- recheck(st3, dir)
  expect_equal(unname(st4$verdicts), "FAIL")
})

test_that("a height that is not a single number is one finding, and the question covers it", {
  skip_on_cran()
  dir <- example_with("from -10 to -20")
  st <- check(dir)
  expect_equal(unname(st$verdicts), "FAIL")
  et <- flag_table(st)
  expect_identical(et$Flag[toupper(et$Column) == "SENSOR_HEIGHT"], "MC_HEIGHT_MISSING")
  expect_false("SCHEMA_NUMERIC_INVALID" %in% et$Flag)
  q <- st$missing_height_detections$ExamplePass[[1]]
  expect_identical(c(q$n, q$n_text), c(1L, 1L))
  expect_identical(q$text_values, "from -10 to -20")
  # One number from the submitter replaces it; nothing is guessed from the range.
  st2 <- check(dir, height_answer = -15)
  expect_equal(unname(st2$verdicts), "PASS")
  expect_equal(heights_of(st2), -15)
  tr <- get_transformations("ExamplePass")
  expect_true(any(tr$stage == "height_answer" & tr$original == "'from -10 to -20'"))
})

test_that("the shield rule then applies to the entered height as to any other", {
  skip_on_cran()
  dir <- example_with(NA_real_, shields = NA_character_)
  # No answer: the shield answer is filled in as it always was, so the height is
  # the one finding.
  st <- check(dir)
  expect_identical(flag_table(st)$Flag[flag_table(st)$Severity == "Critical"],
                   "MC_HEIGHT_MISSING")
  expect_identical(st$missing_height_detections$ExamplePass[[1]]$n_shield_open, 1L)
  m <- meta_of(st)
  expect_identical(m[[find_col(m, "SENSOR_SHIELDING")]], "NO")
  # Above ground: the shield answer is now needed, and asked for.
  up <- check(dir, height_answer = 15)
  expect_equal(unname(up$verdicts), "FAIL")
  expect_true("SENSOR_SHIELDING_MISSING" %in%
                flag_table(up)$Flag[flag_table(up)$Severity == "Critical"])
  expect_false("MC_HEIGHT_MISSING" %in% flag_table(up)$Flag)
  # Below ground: no shield needed, recorded as NO as for any buried sensor.
  down <- check(dir, height_answer = -5)
  expect_equal(unname(down$verdicts), "PASS")
  m <- meta_of(down)
  expect_identical(m[[find_col(m, "SENSOR_SHIELDING")]], "NO")
})

test_that("an entered height is never converted, whichever is answered first", {
  skip_on_cran()
  # Sensor 1 gives 0.5 (metres, by the look of it); sensor 2 gives nothing.
  dir <- example_with(c(0.5, NA))
  # Height first, then the heights are in metres.
  a1 <- check(dir, height_answer = 15)
  expect_equal(unname(a1$verdicts), "PASS")
  # The unit question and the cards are about the file's own heights only.
  expect_true(isTRUE(a1$has_sensor_heights$ExamplePass))
  cases <- vapply(a1$height_detections$ExamplePass, `[[`, "", "case")
  expect_identical(cases, "unit_m")
  expect_identical(a1$height_detections$ExamplePass[[1]]$rows, 1L)
  a2 <- recheck(a1, dir, height_answer = 15, sensor_height_convert = "all_m")
  expect_equal(heights_of(a2), c(50, 15))
  # The metres first, then the height.
  b1 <- check(dir, sensor_height_convert = "all_m")
  expect_equal(unname(b1$verdicts), "FAIL")
  expect_equal(heights_of(b1)[1], 50)
  b2 <- recheck(b1, dir, sensor_height_convert = "all_m", height_answer = 15)
  expect_equal(heights_of(b2), c(50, 15))
  # Both at once, and the card's own metres fix on an entered height that looks
  # like metres: still as entered.
  expect_equal(heights_of(check(dir, sensor_height_convert = "all_m", height_answer = 15)),
               c(50, 15))
  c1 <- check(dir, sensor_height_convert = "unit_m", height_answer = 0.5)
  expect_equal(heights_of(c1), c(50, 0.5))
  expect_length(c1$height_detections$ExamplePass, 0L)
})

test_that("a file whose heights are all missing is not asked their unit", {
  skip_on_cran()
  dir <- example_with(c(NA, NA))
  st <- check(dir)
  expect_false(isTRUE(st$has_sensor_heights$ExamplePass))
  # With the height entered, there is still no height of the file's own to ask
  # the unit of, and no card about the entered one.
  st2 <- check(dir, height_answer = 0.5)
  expect_equal(heights_of(st2), c(0.5, 0.5))
  expect_false(isTRUE(st2$has_sensor_heights$ExamplePass))
  expect_length(st2$height_detections$ExamplePass, 0L)
})
