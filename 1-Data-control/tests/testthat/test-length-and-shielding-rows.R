# The row-by-row checks of SENSOR_LENGTH and SENSOR_SHIELDING_TYPE:
#   1. SENSOR_LENGTH is checked row by row: every soil-moisture sensor needs one, whatever its logger brand; a sensor with no length whose MICROCLIMATE_MEASUREMENT cannot be read gets a Minor SENSOR_LENGTH_UNDETERMINED; the column-wide empty finding is left out when every row is accounted for.
#   2. SENSOR_SHIELDING_TYPE is checked row by row, shield first: Missing, Unexpected (Major), Invalid value (Minor), and the Adjusted finding for a value the package carries in the submission template's form (YES / NO / NA).
# These tests pin both the behaviour and the exact words of every text.

skip_if_not_installed("shiny")

# The per-sensor line of SENSOR_LENGTH_MISSING, for every brand.
missing_line <- "This soil-moisture sensor measures over a length, but SENSOR_LENGTH is empty or NA."
n0100_dash <- paste0("[", intToUtf8(c(0x2013, 0x2014)), "]")
n0100_gl <- function(code) mebr:::.FLAG_GLOSSARY[[code]]

# One METADATA sheet: a row per sensor. NULL columns are left out.
n0100_meta <- function(meas = "TEMPERATURE", len = NA, shield = NULL, type = NULL,
                       brand = NULL, ltype = NULL) {
  n <- max(length(meas), length(len), length(shield), length(type),
           length(brand), length(ltype))
  df <- data.frame(Raw_data_identifier = paste0("R", seq_len(n)),
                   Microclimate_measurement = rep_len(meas, n),
                   stringsAsFactors = FALSE)
  if (!is.null(brand))  df$Logger_brand <- rep_len(brand, n)
  if (!is.null(ltype))  df$Logger_type <- rep_len(ltype, n)
  if (!is.null(len))    df$Sensor_length <- rep_len(len, n)
  if (!is.null(shield)) df$Sensor_shielding <- rep_len(shield, n)
  if (!is.null(type))   df$Sensor_shielding_type <- rep_len(type, n)
  df
}
n0100_sch <- function() {
  mebr:::.apply_schema_overrides(mebr:::parse_schema(
    system.file("extdata", "columns_v3.xlsx", package = "mebr")))
}
n0100_reset_log <- function(env = parent.frame()) {
  tenv <- mebr:::.transform_env
  old <- tenv$records
  tenv$records <- list()
  withr::defer(tenv$records <- old, envir = env)
}
n0100_empty_report <- function() {
  empty <- list(MISSING = character(0), ERRORS = list())
  list(METADATA = list(Critical = empty, Major = empty, Minor = empty))
}
n0100_html <- function(x) paste(as.character(shiny::tagList(x)), collapse = " ")
# ExamplePass with some Metadata cells replaced (row 2), checked or built as the
# other end-to-end tests do.
n0100_example <- function(put, env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  wb <- openxlsx::loadWorkbook(test_path("fixtures", "ExamplePass.xlsx"))
  hdr <- names(openxlsx::read.xlsx(wb, "Metadata", rows = 1:2))
  for (col in names(put))
    openxlsx::writeData(wb, "Metadata", put[[col]], startCol = which(hdr == col),
                        startRow = 2L, colNames = FALSE)
  openxlsx::saveWorkbook(wb, file.path(dir, "ExamplePass.xlsx"))
  dir
}
n0100_check <- function(dir, env = parent.frame()) {
  out <- withr::local_tempdir(.local_envir = env)
  utils::capture.output(st <- suppressWarnings(suppressMessages(
    run_pipeline(mdb_config(dir, out, validate_only = TRUE)))))
  attr(st, "out") <- out
  st
}
n0100_flags_csv <- function(st) {
  f <- list.files(attr(st, "out"), "_FLAGS[.]csv$", recursive = TRUE, full.names = TRUE)
  utils::read.csv(f[[1]], stringsAsFactors = FALSE)
}

# =============================================================================
# 1. The five codes: registered, with their words
# =============================================================================

test_that("the glossary has the approved words for the new codes, with place and example", {
  want <- list(
    SENSOR_LENGTH_UNDETERMINED = list(
      severity = "MINOR",
      description = paste0("SENSOR_LENGTH is empty or NA for this sensor, and its MICROCLIMATE_MEASUREMENT ",
                           "is empty or not one of the submission template's measurements, so we cannot tell ",
                           "whether it needs a length. A sensor that measures soil moisture needs one; other ",
                           "sensors measure at a single point and do not."),
      suggestion = paste0("Please fix the MICROCLIMATE_MEASUREMENT of this sensor first (see its own ",
                          "finding). If it measures soil moisture, please also fill in SENSOR_LENGTH (in ",
                          "cm); otherwise, NA is right."),
      where = "Metadata sheet: SENSOR_LENGTH (sensors whose MICROCLIMATE_MEASUREMENT we cannot read)",
      example = "A sensor with MICROCLIMATE_MEASUREMENT 'Soil VWC' and SENSOR_LENGTH 'NA'."),
    SENSOR_SHIELDING_TYPE_MISSING = list(
      severity = "MAJOR",
      description = paste0("A sensor has a radiation shield (SENSOR_SHIELDING is 'Yes'), but its ",
                           "SENSOR_SHIELDING_TYPE is NA or empty. In the submission template, NA means the ",
                           "sensor has no shield, so the two disagree: either the shield type is missing, ",
                           "or the sensor has no shield."),
      suggestion = paste0("Please check whether this sensor is shielded (e.g., radiation shield). If it is, ",
                          "please fill in SENSOR_SHIELDING_TYPE: 'Yes' for a homemade shield, 'No' for a ",
                          "company-provided one. If it is not, please set SENSOR_SHIELDING to 'No' and ",
                          "leave SENSOR_SHIELDING_TYPE as NA."),
      where = "Metadata sheet: SENSOR_SHIELDING_TYPE (sensors with a radiation shield)",
      example = "An iButton with SENSOR_SHIELDING 'Yes' and SENSOR_SHIELDING_TYPE 'NA'."),
    SENSOR_SHIELDING_TYPE_UNEXPECTED = list(
      severity = "MAJOR",
      description = paste0("A sensor has no radiation shield (SENSOR_SHIELDING is 'No'), but its ",
                           "SENSOR_SHIELDING_TYPE is 'Yes', which in the submission template means a homemade ",
                           "shield. The two disagree."),
      suggestion = paste0("Please check whether this sensor is shielded (e.g., radiation shield). If it is, ",
                          "please set SENSOR_SHIELDING to 'Yes'. If it is not, please set ",
                          "SENSOR_SHIELDING_TYPE to NA."),
      where = paste0("Metadata sheet: SENSOR_SHIELDING and SENSOR_SHIELDING_TYPE (sensors without a ",
                     "radiation shield)"),
      example = "A temperature sensor with SENSOR_SHIELDING 'No' and SENSOR_SHIELDING_TYPE 'Yes'."),
    SENSOR_SHIELDING_TYPE_INVALID_VALUE = list(
      severity = "MINOR",
      description = paste0("SENSOR_SHIELDING_TYPE holds a value we cannot read. The submission template ",
                           "asks 'Yes' for a homemade shield, 'No' for a company-provided one, and NA for a ",
                           "sensor without a shield. A description of the shield, such as a product name or ",
                           "a material, we do not guess."),
      suggestion = paste0("Please replace the value with 'Yes' (homemade) or 'No' (company-provided). You ",
                          "can describe the shield itself in SENSOR_COMMENTS."),
      where = "Metadata sheet: SENSOR_SHIELDING_TYPE",
      example = "A SENSOR_SHIELDING_TYPE of 'White plastic'."),
    SENSOR_SHIELDING_TYPE_ADJUSTED = list(
      severity = "ADJUSTED",
      description = paste0("We wrote SENSOR_SHIELDING_TYPE in the submission template's form in your ",
                           "submission package. The review workbook's sheets keep your values as you sent them."),
      suggestion = paste0("Please check that each value was read as you meant it. If one was not, ",
                          "please correct it in your file and upload it again."),
      where = "Metadata sheet: SENSOR_SHIELDING_TYPE",
      example = paste0("A SENSOR_SHIELDING_TYPE of 'No' on a sensor without a shield becomes NA in ",
                       "your submission package.")))
  d <- mebr::mdb_flag_glossary()
  for (code in names(want)) {
    w <- want[[code]]; g <- n0100_gl(code)
    expect_identical(g$severity, w$severity, info = code)
    expect_identical(g$description, w$description, info = code)
    expect_identical(g$suggestion, w$suggestion, info = code)
    expect_identical(mebr:::.FLAG_LOCATIONS[[code]], w$where, info = code)
    expect_identical(mebr:::.FLAG_EXAMPLES[[code]], w$example, info = code)
    # The tiers the app and the exported glossary read back.
    expect_identical(mebr:::.glossary_description(code), w$description, info = code)
    expect_identical(mebr:::.glossary_example(code), w$example, info = code)
    row <- d[d[["Flag code"]] == code, , drop = FALSE]
    expect_identical(nrow(row), 1L, info = code)
    expect_identical(row[["Severity"]], w$severity, info = code)
    expect_identical(row[["What it means"]], w$description, info = code)
    expect_identical(row[["How to fix"]], w$suggestion, info = code)
    expect_identical(row[["Where it appears"]], w$where, info = code)
    expect_identical(row[["Example"]], w$example, info = code)
    # No dash of either kind, none of the words kept out of the submitter texts.
    txt <- c(g$description, g$suggestion, w$where, w$example)
    expect_false(any(grepl(n0100_dash, txt)), info = code)
    expect_false(any(grepl("\\bfire[sd]?\\b|\\breadings?\\b", txt, ignore.case = TRUE)), info = code)
  }
  # The sources are the validators that raise them.
  expect_identical(n0100_gl("SENSOR_LENGTH_UNDETERMINED")$source, "validate_sensor_length")
  for (code in grep("^SENSOR_SHIELDING_TYPE_", names(want), value = TRUE))
    expect_identical(n0100_gl(code)$source, "validate_sensor_shielding", info = code)
})

test_that("only the Adjusted code is a correction, and every glossary code is still registered", {
  expect_true("SENSOR_SHIELDING_TYPE_ADJUSTED" %in% mebr:::.FLAG_ADVISORY_KINDS)
  expect_identical(mebr:::flag_kind(c("SENSOR_SHIELDING_TYPE_ADJUSTED", "SENSOR_SHIELDING_TYPE_MISSING",
                                      "SENSOR_LENGTH_UNDETERMINED")),
                   c("advisory", "issue", "issue"))
  for (code in mebr:::.FLAG_ADVISORY_KINDS)
    expect_identical(mebr:::.FLAG_GLOSSARY[[code]]$severity, "ADJUSTED", info = code)
  codes <- names(mebr:::.FLAG_GLOSSARY)
  expect_length(setdiff(codes, names(mebr:::.FLAG_LOCATIONS)), 0L)
  expect_length(setdiff(codes, names(mebr:::.FLAG_EXAMPLES)), 0L)
  # Both stages of the shield type rewrite are known to the log.
  expect_true(all(c("sensor_shield_type_standardised", "sensor_shield_type_adjusted") %in%
                    mebr:::.STAGE_VOCABULARY))
})

# =============================================================================
# 2. SENSOR_LENGTH, row by row
# =============================================================================

test_that("every soil-moisture sensor with no length is SENSOR_LENGTH_MISSING (Major), whatever the brand", {
  md <- n0100_meta(meas = "SOIL_MOISTURE", len = NA, brand = c("TOMST", "Acme", NA, "HOBO"),
                   ltype = c("TMS4", "Widget", NA, "MX2203"))
  r <- mebr:::validate_sensor_length(md)
  expect_identical(r$per_row$flag_code, rep("SENSOR_LENGTH_MISSING", 4L))
  expect_identical(r$per_row$severity, rep("MAJOR", 4L))
  expect_identical(r$per_row$row, 1:4)
  # One finding, with all four rows.
  expect_identical(r$flags$flag, "SENSOR_LENGTH_MISSING")
  expect_identical(r$flags$severity, "MAJOR")
  expect_match(r$flags$description, "^4 rows where SENSOR_LENGTH is missing")
  # The TMS-4 row is not reported twice, and keeps the lookup's detail.
  expect_identical(sum(r$per_row$row == 1L), 1L)
  expect_identical(r$per_row$detail, rep(missing_line, 4L))
  expect_false(grepl("NA", r$flags$description, fixed = TRUE))
  # The measurement is read case-insensitively, with spaces as underscores.
  for (m in c("Soil moisture", "soil_moisture", " SOIL MOISTURE "))
    expect_identical(mebr:::validate_sensor_length(
      n0100_meta(meas = m, len = NA, brand = "Acme", ltype = "Widget"))$per_row$flag_code,
      "SENSOR_LENGTH_MISSING", info = m)
  # A typed "NA" is empty too, as clean reads it.
  expect_identical(mebr:::validate_sensor_length(
    n0100_meta(meas = "SOIL_MOISTURE", len = "NA"))$per_row$flag_code, "SENSOR_LENGTH_MISSING")
})

test_that("a length that is given, and the lookup's other findings, are as they were", {
  # A soil-moisture sensor with a length: nothing, on any brand.
  expect_identical(nrow(mebr:::validate_sensor_length(
    n0100_meta(meas = "SOIL_MOISTURE", len = 15, brand = "Acme", ltype = "Widget"))$per_row), 0L)
  # TMS-4: in range nothing, out of range OUT_OF_RANGE, zero INVALID_VALUE, a point channel UNEXPECTED.
  tms <- function(meas, len) mebr:::validate_sensor_length(
    n0100_meta(meas = meas, len = len, brand = "TOMST", ltype = "TMS4"))$per_row$flag_code
  expect_identical(tms("SOIL_MOISTURE", 15), character(0))
  expect_identical(tms("SOIL_MOISTURE", 30), "SENSOR_LENGTH_OUT_OF_RANGE")
  expect_identical(tms("SOIL_MOISTURE", 0), "SENSOR_LENGTH_INVALID_VALUE")
  expect_identical(tms("SOIL_MOISTURE", NA), "SENSOR_LENGTH_MISSING")
  expect_identical(tms("TEMPERATURE", 15), "SENSOR_LENGTH_UNEXPECTED")
  # A non-TMS sensor with a given length is not judged against the lookup.
  expect_identical(mebr:::validate_sensor_length(
    n0100_meta(meas = "SOIL_MOISTURE", len = 300, brand = "Acme", ltype = "Widget"))$per_row$flag_code,
    character(0))
  # A length of zero or below is INVALID_VALUE on any brand, once.
  expect_identical(mebr:::validate_sensor_length(
    n0100_meta(meas = "SOIL_MOISTURE", len = -4, brand = "Acme", ltype = "Widget"))$per_row$flag_code,
    "SENSOR_LENGTH_INVALID_VALUE")
})

test_that("a point sensor with no length is right, and says nothing", {
  r <- mebr:::validate_sensor_length(
    n0100_meta(meas = c("TEMPERATURE", "Relative humidity", "RELATIVE_HUMIDITY", "DEW_POINT",
                        "PRECIPITATION", "WIND_SPEED"), len = NA))
  expect_identical(nrow(r$per_row), 0L)
  expect_identical(nrow(r$flags), 0L)
})

test_that("SENSOR_LENGTH_UNDETERMINED (Minor), one finding with its rows, for a measurement we cannot read", {
  md <- n0100_meta(meas = c("TEMPERATURE", "Soil VWC", NA, "", "SOIL_MOISTURE", "Foo"),
                   len = c(NA, NA, NA, NA, 12, NA))
  r <- mebr:::validate_sensor_length(md)
  und <- r$per_row[r$per_row$flag_code == "SENSOR_LENGTH_UNDETERMINED", , drop = FALSE]
  expect_identical(und$row, c(2L, 3L, 4L, 6L))
  expect_identical(unique(und$severity), "MINOR")
  expect_identical(und$column, rep("SENSOR_LENGTH", 4L))
  f <- r$flags[r$flags$flag == "SENSOR_LENGTH_UNDETERMINED", , drop = FALSE]
  expect_identical(nrow(f), 1L)
  expect_identical(f$severity, "MINOR")
  expect_identical(f$column, "SENSOR_LENGTH")
  # The card line, with the rows of the review workbook's Metadata tab (the column
  # names are row 1).
  expect_identical(f$description, paste0("We cannot tell whether 4 sensors need a SENSOR_LENGTH until ",
                                         "their MICROCLIMATE_MEASUREMENT is one we can read: rows 3, 4, 5, 7."))
  expect_identical(f$suggestion, n0100_gl("SENSOR_LENGTH_UNDETERMINED")$suggestion)
  # One sensor: its own line.
  one <- mebr:::validate_sensor_length(n0100_meta(meas = "Foo", len = NA))
  expect_identical(one$flags$description, paste0("We cannot tell whether this sensor needs a SENSOR_LENGTH ",
                                                 "until its MICROCLIMATE_MEASUREMENT is one we can read: row 2."))
  expect_identical(one$per_row$detail, one$flags$description)
  # A long list is cut after five, as the other sensor-length findings cut theirs.
  many <- mebr:::validate_sensor_length(n0100_meta(meas = rep("Foo", 8), len = NA))
  expect_match(many$flags$description, "rows 2, 3, 4, 5, 6 (+3 more).", fixed = TRUE)
  # A length that is given needs no note, whatever the measurement.
  expect_identical(nrow(mebr:::validate_sensor_length(n0100_meta(meas = "Foo", len = 10))$per_row), 0L)
  # Nor does a TMS-4 whose measurement is a real one.
  expect_identical(nrow(mebr:::validate_sensor_length(
    n0100_meta(meas = "TEMPERATURE", len = NA, brand = "TOMST", ltype = "TMS4"))$per_row), 0L)
})

test_that("with no SENSOR_LENGTH column the sensors are read as having none", {
  md <- n0100_meta(meas = c("SOIL_MOISTURE", "TEMPERATURE", "Foo"), len = NULL)
  expect_false("Sensor_length" %in% names(md))
  r <- mebr:::validate_sensor_length(md)
  expect_identical(r$per_row$flag_code, c("SENSOR_LENGTH_MISSING", "SENSOR_LENGTH_UNDETERMINED"))
  expect_identical(r$per_row$row, c(1L, 3L))
})

test_that("the measurement levels come from the schema, and a run's own schema is used", {
  lv <- mebr:::.sl_measurement_levels()
  expect_true(all(c("TEMPERATURE", "SOIL_MOISTURE", "RELATIVE_HUMIDITY") %in% lv))
  expect_identical(mebr:::.sl_measurement_levels(n0100_sch()), lv)
  expect_identical(mebr:::.sl_measurement_class(c("Soil moisture", "temperature", "Soil VWC", NA, ""), lv),
                   c("soil_moisture", "point", "undetermined", "undetermined", "undetermined"))
  # With a schema that lists only soil moisture, a temperature sensor cannot be read.
  small <- list(rules = list(METADATA = list(MICROCLIMATE_MEASUREMENT = list(values = "SOIL_MOISTURE"))))
  r <- mebr:::validate_sensor_length(n0100_meta(meas = "TEMPERATURE", len = NA), schema = small)
  expect_identical(r$per_row$flag_code, "SENSOR_LENGTH_UNDETERMINED")
  # The batch hands the schema on, per dataset.
  b <- mebr:::validate_sensor_length_batch(list(A = list(Metadata = n0100_meta(meas = "Foo", len = NA))),
                                           schema = n0100_sch())
  expect_identical(b$results$A$per_row$flag_code, "SENSOR_LENGTH_UNDETERMINED")
  expect_identical(b$results$A$per_row$sheet, "Metadata")
})

# =============================================================================
# 2b. The column-wide finding on SENSOR_LENGTH stands aside when every row is accounted for
# =============================================================================

n0100_empty_cols <- function(df, sheet = "Metadata") {
  res <- mebr:::validate_schema(df, sheet, n0100_sch())
  list(empty = toupper(res$all_na_cols), missing = toupper(res$unmatched_schema))
}

test_that("a point sensor, a soil-moisture sensor and an unreadable one are all accounted for", {
  for (meas in list("TEMPERATURE", "SOIL_MOISTURE", "Foo", NA, c("TEMPERATURE", "SOIL_MOISTURE", "Soil VWC"))) {
    md <- n0100_meta(meas = meas, len = NA, brand = "Acme", ltype = "Widget")
    e <- n0100_empty_cols(md)
    expect_false("SENSOR_LENGTH" %in% e$empty, info = paste(meas, collapse = ","))
    # ... and the column left out altogether is not reported as missing either.
    md$Sensor_length <- NULL
    expect_false("SENSOR_LENGTH" %in% n0100_empty_cols(md)$missing, info = paste(meas, collapse = ","))
  }
})

test_that("on a sheet the length check does not read, the column-wide finding stays", {
  md <- n0100_meta(meas = c("TEMPERATURE", "SOIL_MOISTURE", "Foo"), len = NA)
  expect_true("SENSOR_LENGTH" %in% n0100_empty_cols(md, "Metadata_")$empty)
  expect_false("SENSOR_LENGTH" %in% n0100_empty_cols(md, "Metadata")$empty)
  # Point sensors alone need no reader, so the sheet's name does not matter for them.
  expect_false("SENSOR_LENGTH" %in%
                 n0100_empty_cols(n0100_meta(meas = "TEMPERATURE", len = NA), "Metadata_")$empty)
})

test_that("a sheet with no rows is not 'accounted for'", {
  sch <- n0100_sch()
  df <- n0100_meta(meas = "TEMPERATURE", len = NA)[0, ]
  expect_false(mebr:::.schema_empty_as_template_asks("METADATA", "SENSOR_LENGTH", df, sch$rules$METADATA))
  expect_identical(mebr:::.schema_na_expected_rows("METADATA", "SENSOR_LENGTH", df, sch$rules$METADATA),
                   logical(0))
})

# =============================================================================
# 3. SENSOR_SHIELDING_TYPE, row by row, shield first: the plan
# =============================================================================

# A sheet of one sensor per (shield, type) pair.
n0100_pairs <- function(shield, type) n0100_meta(shield = shield, type = type, len = NA)

n0100_plan <- function(shield, type) {
  p <- mebr:::.ss_type_plan(n0100_pairs(shield, type))
  p[, c("write", "adjusted", "finding")]
}

test_that("the table, row by row", {
  # SENSOR_SHIELDING No
  expect_identical(n0100_plan("NO", NA)$finding, NA_character_)             # none
  expect_identical(n0100_plan("NO", NA)$write, NA_character_)
  expect_identical(n0100_plan("NO", "")$finding, NA_character_)
  p <- n0100_plan("NO", c("No", "no", "NO", "N", " n "))                     # package gets NA, Adjusted
  expect_identical(p$write, rep("NA", 5L)); expect_true(all(p$adjusted)); expect_true(all(is.na(p$finding)))
  p <- n0100_plan("NO", c("Yes", "yes", "Y", "Homemade", "DIY"))             # nothing changed, Unexpected
  expect_true(all(is.na(p$write))); expect_true(all(p$finding == "SENSOR_SHIELDING_TYPE_UNEXPECTED"))
  # SENSOR_SHIELDING Yes
  p <- n0100_plan("YES", c("Yes", "YES", "yes", " yes "))                  # YES, standardised
  expect_identical(p$write, c("YES", NA, "YES", "YES"))                      # "YES" itself needs no rewrite
  expect_true(!any(p$adjusted)); expect_true(all(is.na(p$finding)))
  p <- n0100_plan("YES", c("No", "NO", "no", " no "))
  expect_identical(p$write, c("NO", NA, "NO", "NO"))
  expect_true(!any(p$adjusted)); expect_true(all(is.na(p$finding)))
  # Y and N are another word, not capitals only: Adjusted like the plain words.
  p <- n0100_plan("YES", c("Y", "y", " Y "))
  expect_identical(p$write, rep("YES", 3L)); expect_true(all(p$adjusted)); expect_true(all(is.na(p$finding)))
  p <- n0100_plan("YES", c("N", "n"))
  expect_identical(p$write, rep("NO", 2L)); expect_true(all(p$adjusted)); expect_true(all(is.na(p$finding)))
  p <- n0100_plan("YES", c("Homemade", "home-made", "HOME MADE", "Self-made", "selfmade", "diy"))
  expect_identical(p$write, rep("YES", 6L)); expect_true(all(p$adjusted)); expect_true(all(is.na(p$finding)))
  p <- n0100_plan("YES", c("Company-provided", "company provided", "Commercial", "MANUFACTURER"))
  expect_identical(p$write, rep("NO", 4L)); expect_true(all(p$adjusted)); expect_true(all(is.na(p$finding)))
  p <- n0100_plan("YES", c(NA, "", "  ", "NA"))                              # Missing
  expect_true(all(is.na(p$write))); expect_true(all(p$finding == "SENSOR_SHIELDING_TYPE_MISSING"))
  p <- n0100_plan("YES", c("White plastic", "Stevenson screen", "radiation shield", "Under shrub"))
  expect_true(all(is.na(p$write))); expect_true(all(p$finding == "SENSOR_SHIELDING_TYPE_INVALID_VALUE"))
  # No answer about the shield: whatever the type, nothing.
  p <- n0100_plan(NA, c(NA, "Yes", "No", "Homemade", "White plastic"))
  expect_true(all(is.na(p$write))); expect_true(all(is.na(p$finding)))
  p <- n0100_plan("", c("Yes", "No"))
  expect_true(all(is.na(p$write))); expect_true(all(is.na(p$finding)))
})

test_that("what the decision leaves open is left as it is, with no finding", {
  # No shield with a No word or other text in the type: nothing written, nothing said.
  p <- n0100_plan("NO", c("Company-provided", "Commercial", "White plastic"))
  expect_true(all(is.na(p$write))); expect_true(all(is.na(p$finding)))
})

test_that("the dictionary is the approved one, read case-insensitively and trimmed", {
  expect_setequal(mebr:::.SS_TYPE_YES_WORDS,
                  c("HOMEMADE", "HOME-MADE", "HOME MADE", "SELF-MADE", "SELFMADE", "DIY"))
  expect_setequal(mebr:::.SS_TYPE_NO_WORDS,
                  c("COMPANY-PROVIDED", "COMPANY PROVIDED", "COMMERCIAL", "MANUFACTURER"))
  k <- mebr:::.ss_type_kind(c("  homemade ", "Home   Made", "y", "N", "Company-Provided", "x", NA, ""))
  expect_identical(k, c("yes_word", "yes_word", "yes", "no", "no_word", "other", "empty", "empty"))
})

# =============================================================================
# 3b. The package value and the records
# =============================================================================

test_that("the package gets YES / NO / NA, and every rewrite is recorded", {
  n0100_reset_log()
  md <- n0100_meta(meas = "TEMPERATURE", len = NA,
                   shield = c("NO", "NO", "NO", "YES", "YES", "YES", "YES", "YES", "YES", NA),
                   type = c("No", "N", "Yes", "yes", "Y", "Homemade", "Company-provided", "White plastic",
                            NA, "No"))
  nd <- list(A = list(Metadata = md))
  out <- suppressMessages(mebr:::normalise_sensor_shielding_type_batch(nd))
  expect_identical(out$A$Metadata$Sensor_shielding_type,
                   c(NA, NA, "Yes", "YES", "YES", "YES", "NO", "White plastic", NA, "No"))
  # The input is untouched (the workbook's sheets are written from the submitted copy).
  expect_identical(nd$A$Metadata$Sensor_shielding_type[1], "No")
  tx <- mebr:::get_transformations("A")
  adj <- tx[tx$stage == "sensor_shield_type_adjusted", , drop = FALSE]
  std <- tx[tx$stage == "sensor_shield_type_standardised", , drop = FALSE]
  # Adjusted: "No" and "N" as NA, Y and Homemade as YES, Company-provided as NO.
  expect_setequal(paste(adj$original, adj$canonical),
                  c("No NA", "N NA", "Y YES", "Homemade YES", "Company-provided NO"))
  expect_true(all(adj$kind == "coerce_value"))
  expect_true(all(adj$sheet == "Metadata" & adj$column == "Sensor_shielding_type"))
  # Standardised: capitals or spaces only. Nothing else is recorded.
  expect_setequal(paste(std$original, std$canonical), "yes YES")
  expect_true(all(std$kind == "canonicalise"))
  expect_identical(nrow(tx), nrow(adj) + nrow(std))
  # Samples are the sheet's row positions.
  expect_identical(adj$sample[adj$original == "Homemade"], "6")
  expect_identical(std$sample[std$original == "yes"], "4")
  # A plain note on each, no dash, no jargon.
  expect_true(all(nzchar(tx$note)))
  expect_false(any(grepl(n0100_dash, tx$note)))
  expect_identical(adj$note[adj$original == "Homemade"],
                   paste0("The submission template answers 'Yes' for a homemade shield and 'No' for a ",
                          "company-provided one. For database upload, 'Homemade' was changed to 'YES' ",
                          "on 1 sensor with a shield."))
  expect_identical(adj$note[adj$original == "Y"],
                   paste0("The submission template answers 'Yes' for a homemade shield and 'No' for a ",
                          "company-provided one. For database upload, 'Y' was changed to 'YES' ",
                          "on 1 sensor with a shield."))
  expect_identical(adj$note[adj$original == "No"],
                   paste0("The submission template writes NA for a sensor without a shield. For ",
                          "database upload, 'No' was changed to NA on 1 sensor whose SENSOR_SHIELDING ",
                          "is 'No'."))
  expect_identical(std$note[std$original == "yes"],
                   paste0("The submission template answers 'Yes' or 'No' here. For database upload, ",
                          "'yes' was standardized to 'YES' on 1 sensor with a shield."))
})

test_that("a change of capitals only is standardised, with no finding and nothing for the Adjusted card", {
  n0100_reset_log()
  md <- n0100_meta(meas = "TEMPERATURE", len = NA, shield = "YES", type = c("Yes", "yes", "NO", "no"))
  out <- suppressMessages(mebr:::normalise_sensor_shielding_type_batch(list(A = list(Metadata = md))))
  expect_identical(out$A$Metadata$Sensor_shielding_type, c("YES", "YES", "NO", "NO"))
  tx <- mebr:::get_transformations("A")
  expect_identical(unique(tx$stage), "sensor_shield_type_standardised")
  expect_setequal(paste(tx$original, tx$canonical), c("Yes YES", "no NO", "yes YES"))
  # No finding from the check on the rewritten sheet ...
  expect_identical(nrow(mebr:::validate_sensor_shielding(out$A$Metadata)$per_row), 0L)
  # ... and nothing routed as Adjusted.
  expect_identical(mebr:::.route_shield_type_adjustments(n0100_empty_report(), "A"), n0100_empty_report())
})

test_that("the note has a real singular and plural", {
  n0100_reset_log()
  md <- n0100_meta(meas = "TEMPERATURE", len = NA, shield = c("YES", "YES", "YES", "NO", "NO"),
                   type = c("yes", "yes", "yes", "No", "no"))
  invisible(suppressMessages(mebr:::normalise_sensor_shielding_type_batch(list(A = list(Metadata = md)))))
  tx <- mebr:::get_transformations("A")
  expect_identical(tx$note[tx$original == "yes"],
                   paste0("The submission template answers 'Yes' or 'No' here. For database upload, ",
                          "'yes' was standardized to 'YES' on 3 sensors with a shield."))
  expect_identical(tx$note[tx$original == "No"],
                   paste0("The submission template writes NA for a sensor without a shield. For database ",
                          "upload, 'No' was changed to NA on 1 sensor whose SENSOR_SHIELDING is 'No'."))
  expect_false(any(grepl("sensor(s)", tx$note, fixed = TRUE)))
})

test_that("a second pass writes nothing and records nothing", {
  n0100_reset_log()
  md <- n0100_meta(meas = "TEMPERATURE", len = NA, shield = c("NO", "YES"), type = c("No", "Homemade"))
  once <- suppressMessages(mebr:::normalise_sensor_shielding_type_batch(list(A = list(Metadata = md))))
  n1 <- nrow(mebr:::get_transformations("A"))
  twice <- suppressMessages(mebr:::normalise_sensor_shielding_type_batch(once))
  expect_identical(twice, once)
  expect_identical(nrow(mebr:::get_transformations("A")), n1)
})

test_that("a sheet without the two columns, or without rows, is left alone", {
  n0100_reset_log()
  a <- n0100_meta(meas = "TEMPERATURE", len = NA, shield = "NO")              # no type column
  b <- n0100_meta(meas = "TEMPERATURE", len = NA, type = "No")                # no shield column
  e <- n0100_meta(meas = "TEMPERATURE", len = NA, shield = "NO", type = "No")[0, ]
  nd <- list(A = list(Metadata = a), B = list(Metadata = b), E = list(Metadata = e), Q = list())
  expect_identical(suppressMessages(mebr:::normalise_sensor_shielding_type_batch(nd)), nd)
  expect_identical(nrow(mebr:::get_transformations("B")), 0L)
  # Another sheet name is not the Metadata sheet, so it is not read either.
  other <- list(Z = list(`Metadata notes` = n0100_pairs("NO", "No")))
  expect_identical(suppressMessages(mebr:::normalise_sensor_shielding_type_batch(other)), other)
})

# =============================================================================
# 3c. The findings
# =============================================================================

test_that("Missing and Unexpected are Major, Invalid value is Minor, each one finding with its rows", {
  md <- n0100_meta(meas = "TEMPERATURE", len = NA,
                   shield = c("YES", "YES", "NO", "NO", "YES", "YES", "NO"),
                   type = c(NA, "", "Yes", "Homemade", "White plastic", "Stevenson", NA))
  r <- mebr:::validate_sensor_shielding(md)
  by <- split(r$per_row$row, r$per_row$flag_code)
  expect_identical(by$SENSOR_SHIELDING_TYPE_MISSING, 1:2)
  expect_identical(by$SENSOR_SHIELDING_TYPE_UNEXPECTED, 3:4)
  expect_identical(by$SENSOR_SHIELDING_TYPE_INVALID_VALUE, 5:6)
  expect_identical(nrow(r$flags), 3L)
  sev <- setNames(r$flags$severity, r$flags$flag)
  expect_identical(sev[["SENSOR_SHIELDING_TYPE_MISSING"]], "MAJOR")
  expect_identical(sev[["SENSOR_SHIELDING_TYPE_UNEXPECTED"]], "MAJOR")
  expect_identical(sev[["SENSOR_SHIELDING_TYPE_INVALID_VALUE"]], "MINOR")
  expect_identical(unique(r$flags$column), "SENSOR_SHIELDING_TYPE")
  expect_identical(unique(r$per_row$column), "SENSOR_SHIELDING_TYPE")
  expect_identical(unique(r$per_row$sheet), "METADATA")
  # The finding's words are the glossary's.
  for (code in names(sev)) {
    f <- r$flags[r$flags$flag == code, ]
    expect_identical(f$description, n0100_gl(code)$description, info = code)
    expect_identical(f$suggestion, n0100_gl(code)$suggestion, info = code)
  }
  # The row-level detail carries the RDI.
  expect_identical(r$per_row$rdi[r$per_row$row == 3L], "R3")
})

test_that("the rows that are right, and the open ones, carry no finding", {
  md <- n0100_meta(meas = "TEMPERATURE", len = NA,
                   shield = c("NO", "NO", "YES", "YES", NA, "NO"),
                   type = c(NA, "", "YES", "NO", "Yes", "Company-provided"))
  expect_identical(nrow(mebr:::validate_sensor_shielding(md)$per_row), 0L)
  expect_identical(nrow(mebr:::validate_sensor_shielding(md[0, ])$per_row), 0L)
})

test_that("SENSOR_SHIELDING_MISSING is as it was, and the type findings sit beside it", {
  md <- n0100_meta(meas = c("TEMPERATURE", "TEMPERATURE"), len = NA, shield = c(NA, "YES"), type = c(NA, NA))
  md$Sensor_height <- c(100, -5)
  r <- mebr:::validate_sensor_shielding(md)
  expect_setequal(r$flags$flag, c("SENSOR_SHIELDING_MISSING", "SENSOR_SHIELDING_TYPE_MISSING"))
  expect_identical(r$flags$severity[r$flags$flag == "SENSOR_SHIELDING_MISSING"], "CRITICAL")
  expect_identical(r$per_row$row[r$per_row$flag_code == "SENSOR_SHIELDING_MISSING"], 1L)
  expect_identical(r$per_row$row[r$per_row$flag_code == "SENSOR_SHIELDING_TYPE_MISSING"], 2L)
})

test_that("the batch reads the Metadata sheet only", {
  nd <- list(A = list(Metadata = n0100_pairs("YES", NA), Other = n0100_pairs("YES", NA)))
  res <- mebr:::validate_sensor_shielding_batch(nd)$results$A
  expect_identical(res$per_row$flag_code, "SENSOR_SHIELDING_TYPE_MISSING")
  expect_identical(res$per_row$sheet, "Metadata")
})

# =============================================================================
# 3d. The column-wide finding on SENSOR_SHIELDING_TYPE stands aside when every row is accounted for
# =============================================================================

test_that("shielded sensors with no type are reported row by row, not as an empty column too", {
  md <- n0100_meta(meas = "TEMPERATURE", len = NA, shield = c("NO", "YES", "YES"), type = NA)
  e <- n0100_empty_cols(md)
  expect_false("SENSOR_SHIELDING_TYPE" %in% e$empty)
  # ... and the rows are reported by the shield check.
  expect_identical(mebr:::validate_sensor_shielding(md)$per_row$row, 2:3)
  # Every sensor shielded: the same.
  md2 <- n0100_meta(meas = "TEMPERATURE", len = NA, shield = "YES", type = NA)
  expect_false("SENSOR_SHIELDING_TYPE" %in% n0100_empty_cols(md2)$empty)
  # The column left out altogether is not reported as missing either.
  md3 <- md2; md3$Sensor_shielding_type <- NULL
  expect_false("SENSOR_SHIELDING_TYPE" %in% n0100_empty_cols(md3)$missing)
  expect_identical(mebr:::validate_sensor_shielding(md3)$per_row$flag_code, "SENSOR_SHIELDING_TYPE_MISSING")
})

test_that("a shield answer the check cannot read, or a sheet it does not read, keeps the column-wide finding", {
  md <- n0100_meta(meas = "TEMPERATURE", len = NA, shield = c("NO", "UNDER SHRUB"), type = NA)
  expect_true("SENSOR_SHIELDING_TYPE" %in% n0100_empty_cols(md)$empty)
  md2 <- n0100_meta(meas = "TEMPERATURE", len = NA, shield = c("NO", "YES"), type = NA)
  expect_true("SENSOR_SHIELDING_TYPE" %in% n0100_empty_cols(md2, "Metadata_")$empty)
  expect_false("SENSOR_SHIELDING_TYPE" %in% n0100_empty_cols(md2, "Metadata")$empty)
})

test_that("the two columns of .SCHEMA_NA_EXPECTED are still the only ones", {
  expect_identical(names(mebr:::.SCHEMA_NA_EXPECTED), "METADATA")
  expect_setequal(names(mebr:::.SCHEMA_NA_EXPECTED$METADATA), c("SENSOR_SHIELDING_TYPE", "SENSOR_LENGTH"))
})

# =============================================================================
# 4. The Adjusted finding: lines, routing, error table, card
# =============================================================================

n0100_rewritten <- function(shield, type, id = "A") {
  n0100_reset_log(parent.frame())
  invisible(suppressMessages(mebr:::normalise_sensor_shielding_type_batch(
    setNames(list(list(Metadata = n0100_pairs(shield, type))), id))))
  mebr:::.route_shield_type_adjustments(n0100_empty_report(), id)
}

test_that("one Adjusted finding per dataset, the general line then one line per kind of rewrite", {
  rep <- n0100_rewritten(c("NO", "NO", "NO", "YES", "YES", "YES", "YES"),
                         c("No", "N", "no", "Homemade", "homemade", "Homemade", "Company-provided"))
  expect_identical(names(rep$METADATA$Adjusted$ERRORS), "SENSOR_SHIELDING_TYPE_ADJUSTED")
  e <- rep$METADATA$Adjusted$ERRORS[["SENSOR_SHIELDING_TYPE_ADJUSTED"]]
  expect_identical(e$reference, "adjusted")
  d <- e$errors$description[1]
  expect_identical(strsplit(d, "\n", fixed = TRUE)[[1]], c(
    n0100_gl("SENSOR_SHIELDING_TYPE_ADJUSTED")$description,
    "We wrote 'No' as NA on 3 rows: these sensors have no shield (SENSOR_SHIELDING 'No'), and the submission template writes NA for them.",
    "We wrote 'Homemade' as 'YES' on 2 rows: YES is the answer for a homemade shield.",
    "We wrote 'homemade' as 'YES' on 1 row: YES is the answer for a homemade shield.",
    "We wrote 'Company-provided' as 'NO' on 1 row: NO is the answer for a company-provided shield."))
  expect_identical(unique(e$errors$suggestion), n0100_gl("SENSOR_SHIELDING_TYPE_ADJUSTED")$suggestion)
  expect_identical(e$errors$row, c(1L, 2L, 3L, 4L, 6L, 5L, 7L))
  expect_identical(e$errors$value, c("No", "N", "no", "Homemade", "Homemade", "homemade", "Company-provided"))
  expect_identical(unique(e$errors$column), "Sensor_shielding_type")
})

test_that("'row' for one, no line for a kind that is not there, and no finding where nothing was changed", {
  one <- n0100_rewritten("NO", "No")
  d <- one$METADATA$Adjusted$ERRORS[[1]]$errors$description[1]
  expect_identical(strsplit(d, "\n", fixed = TRUE)[[1]][-1],
                   "We wrote 'No' as NA on 1 row: these sensors have no shield (SENSOR_SHIELDING 'No'), and the submission template writes NA for them.")
  w <- n0100_rewritten("YES", "DIY")
  d <- w$METADATA$Adjusted$ERRORS[[1]]$errors$description[1]
  expect_identical(strsplit(d, "\n", fixed = TRUE)[[1]][-1],
                   "We wrote 'DIY' as 'YES' on 1 row: YES is the answer for a homemade shield.")
  # Nothing changed, or only capitals: no finding, and the report is untouched.
  for (pair in list(c("NO", NA), c("YES", "Yes"), c("YES", NA), c("NO", "Yes"), c("YES", "White plastic")))
    expect_identical(n0100_rewritten(pair[1], pair[2]), n0100_empty_report(), info = paste(pair, collapse = "/"))
  # A dataset with no records is untouched.
  expect_identical(mebr:::.route_shield_type_adjustments(n0100_empty_report(), "NOT_THERE"), n0100_empty_report())
})

test_that("Y and N on a shielded sensor are Adjusted, with the dictionary card line", {
  rep <- n0100_rewritten(c("YES", "YES", "YES"), c("Y", "N", "y"))
  d <- rep$METADATA$Adjusted$ERRORS[[1]]$errors$description[1]
  expect_identical(strsplit(d, "\n", fixed = TRUE)[[1]][-1], c(
    "We wrote 'Y' as 'YES' on 1 row: YES is the answer for a homemade shield.",
    "We wrote 'N' as 'NO' on 1 row: NO is the answer for a company-provided shield.",
    "We wrote 'y' as 'YES' on 1 row: YES is the answer for a homemade shield."))
  tx <- mebr:::get_transformations("A")
  expect_identical(unique(tx$stage), "sensor_shield_type_adjusted")
  expect_identical(tx$note[tx$original == "N"],
                   paste0("The submission template answers 'Yes' for a homemade shield and 'No' for a ",
                          "company-provided one. For database upload, 'N' was changed to 'NO' on 1 sensor ",
                          "with a shield."))
})

test_that("in the error table it is an automatic correction, with the lines and the approved advice", {
  rep <- n0100_rewritten(c("NO", "YES"), c("No", "Homemade"))
  for (after in c(FALSE, TRUE)) {
    et <- mebr:::build_error_table(rep, after_build = after)
    expect_identical(nrow(et), 1L)
    expect_identical(c(et$Sheet, et$Severity, et$Kind, et$Flag, et$Column),
                     c("METADATA", "Adjusted", "advisory", "SENSOR_SHIELDING_TYPE_ADJUSTED",
                       "Sensor_shielding_type"))
    expect_identical(et$Issue, paste0(
      n0100_gl("SENSOR_SHIELDING_TYPE_ADJUSTED")$description, "\n",
      "We wrote 'No' as NA on 1 row: these sensors have no shield (SENSOR_SHIELDING 'No'), and the submission template writes NA for them.\n",
      "We wrote 'Homemade' as 'YES' on 1 row: YES is the answer for a homemade shield.\n",
      "Fix: ", n0100_gl("SENSOR_SHIELDING_TYPE_ADJUSTED")$suggestion))
  }
})

test_that("the finding changes no verdict", {
  clean <- n0100_empty_report()
  with <- n0100_rewritten("NO", "No")
  expect_false(mebr:::bexis_eval(clean))
  expect_identical(mebr:::bexis_eval(with), mebr:::bexis_eval(clean))
  crit <- clean
  crit$METADATA$Critical$ERRORS[["LICENCE_NOT_ACCEPTED"]] <-
    list(errors = data.frame(row = 1L, stringsAsFactors = FALSE), reference = "x")
  n0100_rewritten("NO", "No")   # leaves the log as it was
  expect_true(mebr:::bexis_eval(mebr:::.route_shield_type_adjustments(crit, "A")))
})

test_that("the Findings tab shows the general line, then the lines for the file; the other card shows its own line", {
  rep <- n0100_rewritten(c("NO", "YES"), c("No", "Homemade"))
  et <- mebr:::build_error_table(rep, after_build = FALSE)
  fl <- data.frame(sheet = "METADATA", column = et$Column, severity = et$Severity,
                   flag_code = et$Flag, detail = et$Issue, stringsAsFactors = FALSE)
  # The words shown, without the markup ("submission template" is a link on the card).
  shown <- function(x) gsub("\\s+", " ", gsub("<[^>]+>", "", n0100_html(x)))
  h <- shown(mebr:::.render_flags_accordion(fl))
  g <- n0100_gl("SENSOR_SHIELDING_TYPE_ADJUSTED")
  # The general line once, not repeated in the detail under it.
  expect_identical(lengths(regmatches(h, gregexpr(g$description, h, fixed = TRUE))), 1L)
  expect_match(h, "We wrote 'No' as NA on 1 row:", fixed = TRUE)
  expect_match(h, "We wrote 'Homemade' as 'YES' on 1 row:", fixed = TRUE)
  expect_match(h, g$suggestion, fixed = TRUE)
  expect_match(h, "A SENSOR_SHIELDING_TYPE of 'No' on a sensor without a shield", fixed = TRUE)
  # SENSOR_LENGTH_UNDETERMINED: its card gives its own line under the general one.
  und <- mebr:::validate_sensor_length(n0100_meta(meas = c("Foo", "Bar"), len = NA))$flags
  fl2 <- data.frame(sheet = "METADATA", column = "SENSOR_LENGTH", severity = "Minor",
                    flag_code = "SENSOR_LENGTH_UNDETERMINED",
                    detail = paste(und$description, "Fix:", und$suggestion), stringsAsFactors = FALSE)
  h2 <- shown(mebr:::.render_flags_accordion(fl2))
  expect_match(h2, n0100_gl("SENSOR_LENGTH_UNDETERMINED")$description, fixed = TRUE)
  expect_match(h2, "We cannot tell whether 2 sensors need a SENSOR_LENGTH until their", fixed = TRUE)
  expect_match(h2, "rows 2, 3.", fixed = TRUE)
  expect_false(grepl("Fix: Please fix", h2, fixed = TRUE))
})

# =============================================================================
# 5. End to end
# =============================================================================

test_that("end to end: a shield with no type is Missing, row by row, and not an empty column too", {
  skip_on_cran()
  skip_if_not_installed("openxlsx")
  skip_if_not(file.exists(test_path("fixtures", "ExamplePass.xlsx")))
  st <- n0100_check(n0100_example(list(Sensor_shielding = "Yes", Sensor_shielding_type = "NA",
                                       Sensor_length = "NA")))
  f <- n0100_flags_csv(st)
  hit <- f[f$flag_code == "SENSOR_SHIELDING_TYPE_MISSING", , drop = FALSE]
  expect_identical(nrow(hit), 1L)
  expect_identical(c(hit$severity, hit$kind), c("Major", "issue"))
  expect_identical(hit$detail, paste0(n0100_gl("SENSOR_SHIELDING_TYPE_MISSING")$description, " Fix: ",
                                      n0100_gl("SENSOR_SHIELDING_TYPE_MISSING")$suggestion))
  empty <- toupper(f$column[f$flag_code == "SCHEMA_EMPTY_COLUMN"])
  expect_false("SENSOR_SHIELDING_TYPE" %in% empty)
  expect_false("SENSOR_LENGTH" %in% empty)
})

test_that("end to end: 'No' on a sensor without a shield is NA in the package, Adjusted once, and the verdict is the control's", {
  skip_on_cran()
  skip_if_not_installed("openxlsx")
  skip_if_not(file.exists(test_path("fixtures", "ExamplePass.xlsx")))
  st  <- n0100_check(n0100_example(list(Sensor_shielding = "No", Sensor_shielding_type = "No")))
  ctl <- n0100_check(n0100_example(list(Sensor_shielding = "No", Sensor_shielding_type = "NA")))
  id <- names(st$verdicts)[1]
  # The package carries NA; the sheet as sent says No.
  expect_true(is.na(st$norm$data[[id]]$Metadata$Sensor_shielding_type[1]))
  expect_identical(st$norm_orig[[id]]$Metadata$Sensor_shielding_type[1], "No")
  f <- n0100_flags_csv(st); fc <- n0100_flags_csv(ctl)
  hit <- f[f$flag_code == "SENSOR_SHIELDING_TYPE_ADJUSTED", , drop = FALSE]
  expect_identical(nrow(hit), 1L)
  expect_identical(c(hit$severity, hit$kind), c("Adjusted", "advisory"))
  expect_match(hit$detail, "We wrote 'No' as NA on 1 row: these sensors have no shield", fixed = TRUE)
  expect_false("SENSOR_SHIELDING_TYPE_ADJUSTED" %in% fc$flag_code)
  expect_identical(unname(st$verdicts), unname(ctl$verdicts))
  # Nothing else moves: the findings are the same bar the Adjusted one.
  expect_identical(sort(paste(f$flag_code, f$column)[f$flag_code != "SENSOR_SHIELDING_TYPE_ADJUSTED"]),
                   sort(paste(fc$flag_code, fc$column)))
})

test_that("end to end: after a build the package carries NA, the workbook's METADATA sheet still says No, and the correction is listed", {
  skip_on_cran()
  skip_if_not_installed("openxlsx")
  skip_if_not(isTRUE(rmarkdown::pandoc_available()), "pandoc unavailable")
  skip_if(!nzchar(Sys.which("xelatex")) && !nzchar(Sys.which("tectonic")),
          "no LaTeX engine available")
  skip_if_not(file.exists(test_path("fixtures", "ExamplePass.xlsx")))
  dir <- n0100_example(list(Sensor_shielding = "No", Sensor_shielding_type = "No"))
  out <- withr::local_tempdir()
  # Keep the .tex next to the PDF so the rendered text can be read back.
  pdf_doc <- rmarkdown::pdf_document
  testthat::local_mocked_bindings(
    pdf_document = function(...) { a <- list(...); a$keep_tex <- TRUE; do.call(pdf_doc, a) },
    .package = "rmarkdown")
  utils::capture.output(st <- suppressWarnings(suppressMessages(
    run_pipeline(mdb_config(dir, out, reference_year = 2026L)))))
  expect_identical(unname(st$verdicts), "PASS")
  g <- n0100_gl("SENSOR_SHIELDING_TYPE_ADJUSTED")
  wbk <- list.files(out, "_for_review[.]xlsx$", recursive = TRUE, full.names = TRUE)
  expect_true(length(wbk) >= 1L)
  # The Automatic corrections tab lists it, with the lines and the advice.
  ac <- openxlsx::read.xlsx(wbk[[1]], "Automatic corrections", sep.names = " ")
  hit <- ac[ac[["Code"]] == "SENSOR_SHIELDING_TYPE_ADJUSTED", , drop = FALSE]
  expect_identical(nrow(hit), 1L)
  expect_identical(hit[["Severity"]], "Adjusted")
  expect_match(hit[["What changed and what to do"]], g$description, fixed = TRUE)
  expect_match(hit[["What changed and what to do"]], "We wrote 'No' as NA on 1 row:", fixed = TRUE)
  expect_match(hit[["What changed and what to do"]], g$suggestion, fixed = TRUE)
  # The Transformations tab has the record and its note.
  tx <- openxlsx::read.xlsx(wbk[[1]], "Transformations")
  tx <- tx[grepl("shield type", tx$Stage, ignore.case = TRUE), , drop = FALSE]
  expect_identical(nrow(tx), 1L)
  expect_identical(tx$Note, paste0("The submission template writes NA for a sensor without a shield. For ",
                                   "database upload, 'No' was changed to NA on 1 sensor whose ",
                                   "SENSOR_SHIELDING is 'No'."))
  # The workbook's METADATA sheet keeps the value as sent.
  md <- openxlsx::read.xlsx(wbk[[1]], "METADATA")
  col <- md[[grep("shielding_type", names(md), ignore.case = TRUE)[1]]]
  expect_identical(unique(col), "No")
  # The PDF's corrections table lists it too, with the general line.
  tex <- list.files(out, "-report[.]tex$", recursive = TRUE, full.names = TRUE)
  expect_length(tex, 1L)
  lines <- readLines(tex[[1]], warn = FALSE)
  head <- grep("subsection{Automatic corrections (please", lines, fixed = TRUE)
  expect_length(head, 1L)
  at <- grep("SENSOR\\_\\allowbreak{}SHIELDING\\_\\allowbreak{}TYPE\\_\\allowbreak{}ADJUSTED",
             lines, fixed = TRUE)
  expect_true(length(at) >= 1L && all(at > head))
  # The code names are broken at their underscores in the .tex; the words are not.
  expect_true(any(grepl("in the submission template's form in your submission package. The review workbook's sheets keep",
                        lines, fixed = TRUE)))
  expect_true(any(grepl("We wrote 'No' as NA on 1 row: these sensors have no shield", lines, fixed = TRUE)))
  expect_true(any(grepl(paste0("Fix: ", sub(" If one was not.*$", "", g$suggestion)), lines, fixed = TRUE)))
})

test_that("end to end: a shield with Yes is written YES with no finding; 'Homemade' is Adjusted; Yes on a sensor without a shield is Major", {
  skip_on_cran()
  skip_if_not_installed("openxlsx")
  skip_if_not(file.exists(test_path("fixtures", "ExamplePass.xlsx")))
  y <- n0100_check(n0100_example(list(Sensor_shielding = "Yes", Sensor_shielding_type = "yes")))
  id <- names(y$verdicts)[1]
  expect_identical(y$norm$data[[id]]$Metadata$Sensor_shielding_type[1], "YES")
  fy <- n0100_flags_csv(y)
  expect_false(any(grepl("^SENSOR_SHIELDING_TYPE_", fy$flag_code)))
  h <- n0100_check(n0100_example(list(Sensor_shielding = "Yes", Sensor_shielding_type = "Homemade")))
  expect_identical(h$norm$data[[id]]$Metadata$Sensor_shielding_type[1], "YES")
  fh <- n0100_flags_csv(h)
  expect_identical(sum(fh$flag_code == "SENSOR_SHIELDING_TYPE_ADJUSTED"), 1L)
  u <- n0100_check(n0100_example(list(Sensor_shielding = "No", Sensor_shielding_type = "Yes")))
  fu <- n0100_flags_csv(u)
  expect_identical(fu$severity[fu$flag_code == "SENSOR_SHIELDING_TYPE_UNEXPECTED"], "Major")
  expect_identical(u$norm$data[[id]]$Metadata$Sensor_shielding_type[1], "Yes")   # nothing changed
  v <- n0100_check(n0100_example(list(Sensor_shielding = "Yes", Sensor_shielding_type = "White plastic")))
  fv <- n0100_flags_csv(v)
  expect_identical(fv$severity[fv$flag_code == "SENSOR_SHIELDING_TYPE_INVALID_VALUE"], "Minor")
})

test_that("end to end: soil moisture with no length is Missing, an unreadable measurement is Undetermined", {
  skip_on_cran()
  skip_if_not_installed("openxlsx")
  skip_if_not(file.exists(test_path("fixtures", "ExamplePass.xlsx")))
  sm <- n0100_check(n0100_example(list(Microclimate_measurement = "Soil moisture", Logger_brand = "Acme",
                                       Logger_type = "Widget", Sensor_length = "NA")))
  f <- n0100_flags_csv(sm)
  expect_identical(f$severity[f$flag_code == "SENSOR_LENGTH_MISSING"], "Major")
  expect_false("SENSOR_LENGTH" %in% toupper(f$column[f$flag_code == "SCHEMA_EMPTY_COLUMN"]))
  un <- n0100_check(n0100_example(list(Microclimate_measurement = "Soil VWC", Sensor_length = "NA")))
  fu <- n0100_flags_csv(un)
  hit <- fu[fu$flag_code == "SENSOR_LENGTH_UNDETERMINED", , drop = FALSE]
  expect_identical(nrow(hit), 1L)
  expect_identical(c(hit$severity, hit$kind), c("Minor", "issue"))
  expect_match(hit$detail, paste0("^We cannot tell whether this sensor needs a SENSOR_LENGTH until its ",
                                  "MICROCLIMATE_MEASUREMENT is one we can read: row 2[.] Fix: Please fix"))
  expect_false("SENSOR_LENGTH" %in% toupper(fu$column[fu$flag_code == "SCHEMA_EMPTY_COLUMN"]))
  # A temperature sensor with no length: nothing about the length at all.
  tp <- n0100_check(n0100_example(list(Microclimate_measurement = "Temperature", Sensor_length = "NA")))
  ft <- n0100_flags_csv(tp)
  expect_false(any(grepl("^SENSOR_LENGTH", ft$flag_code)))
  expect_false("SENSOR_LENGTH" %in% toupper(ft$column[ft$flag_code == "SCHEMA_EMPTY_COLUMN"]))
})
