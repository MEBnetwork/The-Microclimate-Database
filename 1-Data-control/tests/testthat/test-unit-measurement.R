# UNIT vs MICROCLIMATE_MEASUREMENT compatibility (validate_microclimate.R).
#
# The schema checks each of the two against its own vocabulary and never against
# the other, so a row could declare RELATIVE_HUMIDITY in CELSIUS and pass
# everything. That is worse than a single bad metadata cell: the unit is how a
# reader interprets every value in the series, so a wrong one rescales the whole
# published record.

mk <- function(meas, unit, height = 200) data.frame(
  RAW_DATA_IDENTIFIER = paste0("R", seq_along(meas)),
  MICROCLIMATE_MEASUREMENT = meas, UNIT = unit,
  SENSOR_HEIGHT = height, stringsAsFactors = FALSE)

unit_flags <- function(df) {
  f <- validate_microclimate(df, "DS")$flags
  if (is.null(f) || !nrow(f)) return(f[0, , drop = FALSE])
  f[f$flag == "MC_UNIT_MEASUREMENT_MISMATCH", , drop = FALSE]
}

schema_or_skip <- function() {
  skip_if_not_installed("readxl")
  p <- system.file("extdata", "columns_v3.xlsx", package = "mebr")
  skip_if(!nzchar(p) || !file.exists(p), "schema not installed")
  parse_schema(p)
}

test_that("the raw-count unit is accepted however it is spelled", {
  # The TMS-4 style raw count is also written Count_Count, CountTDTunits or raw.
  # Without the alias, each would be a CRITICAL levels violation and block
  # sensors over the spelling of a unit whose values are fine. Checked through
  # the real clean and validate steps rather than against the alias table, so
  # this fails if the alias stops being applied for any reason.
  s <- schema_or_skip()
  for (spelling in c("Count_Count", "CountTDTunits", "raw")) {
    x <- mdb_explain("Metadata", "UNIT", spelling, s)
    expect_match(x$steps$what[x$steps$stage == "alias"], "Count")
    expect_identical(x$steps$what[x$steps$stage == "validate"], "accepted")
    expect_false(x$blocks)
  }
  # And once canonical it pairs legitimately with soil moisture.
  expect_identical(nrow(unit_flags(mk("SOIL_MOISTURE", "Count", height = -8))), 0L)
})

test_that("a dash is not read as a unit", {
  # A "-" for the soil-moisture unit says there is no unit rather than naming
  # one, so mapping it to Count would invent a claim about the data. It stays a
  # levels violation, which is the answer that asks the submitter to say what
  # the values actually are.
  x <- mdb_explain("Metadata", "UNIT", "-", schema_or_skip())
  expect_identical(x$code, "SCHEMA_LEVELS_VIOLATION")
  expect_true(x$blocks)
})

test_that("an impossible pairing is flagged, and names both sides", {
  u <- unit_flags(mk("RELATIVE_HUMIDITY", "CELSIUS"))
  expect_identical(nrow(u), 1L)
  expect_identical(u$severity[1], "CRITICAL")
  expect_identical(u$column[1], "UNIT")
  expect_match(u$description[1], "RELATIVE_HUMIDITY")
  expect_match(u$description[1], "CELSIUS")   # what they wrote
  expect_match(u$description[1], "%")         # what was expected
  # It must not guess which of the two is wrong.
  expect_match(u$suggestion[1], "not changed either value")
})

test_that("every legitimate pairing stays silent", {
  ok <- list(
    c("TEMPERATURE", "CELSIUS"), c("TEMPERATURE", "\u00b0C"),
    c("TEMPERATURE", "C"), c("TEMPERATURE", "K"), c("TEMPERATURE", "FAHRENHEIT"),
    c("DEW_POINT", "CELSIUS"),
    c("SOIL_MOISTURE", "m3/m3"), c("SOIL_MOISTURE", "%"),
    c("SOIL_MOISTURE", "Count"),          # TMS-4 raw counts are legitimate
    c("RELATIVE_HUMIDITY", "%"), c("OXYGEN_CONCENTRATION", "%"),
    c("SNOW_DEPTH", "cm"), c("SNOW_DEPTH", "mm"),
    c("ATMOSPHERIC_PRESSURE", "hPa"), c("ATMOSPHERIC_PRESSURE", "kPa"),
    c("SOIL_WATER_POTENTIAL", "kPa"), c("VAPOUR_PRESSURE", "kPa"),
    c("VAPOUR_PRESSURE_DEFICIT", "kPa"),
    c("WIND_SPEED", "m/s"), c("GUST_SPEED", "m/s"),
    c("PRECIPITATION", "mm"), c("MAXIMUM_RAINFALL_RATE", "mm/h"),
    c("SOLAR_RADIATION", "W/m2"))
  for (p in ok) {
    # Height is chosen to satisfy the separate sign-domain rule, so this test
    # isolates the unit check.
    h <- if (p[1] %in% c("SOIL_MOISTURE", "SOIL_WATER_POTENTIAL")) -10 else 200
    expect_identical(nrow(unit_flags(mk(p[1], p[2], h))), 0L,
                     info = paste(p[1], "in", p[2]))
  }
})

test_that("unit matching tolerates case and stray whitespace", {
  expect_identical(nrow(unit_flags(mk("RELATIVE_HUMIDITY", " % "))), 0L)
  expect_identical(nrow(unit_flags(mk("TEMPERATURE", "celsius"))), 0L)
})

test_that("a measurement with no rule, or a blank unit, is left alone", {
  # Not in .MEASUREMENT_UNITS: fail open rather than flag every submission that
  # uses a newly added vocabulary entry.
  expect_identical(nrow(unit_flags(mk("SOMETHING_NEW", "bananas"))), 0L)
  # A blank unit is not a mismatch: validate_microclimate reports it as
  # MC_UNIT_MISSING instead (tested in "a blank unit blocks, and says so as its
  # own finding" below), not with this flag.
  expect_identical(nrow(unit_flags(mk("RELATIVE_HUMIDITY", NA_character_))), 0L)
  expect_identical(nrow(unit_flags(mk("RELATIVE_HUMIDITY", ""))), 0L)
})

test_that("two different wrong units on one measurement stay separate flags", {
  # They share (code, measurement, height), so without the observed unit in the
  # grouping key they would collapse into one flag naming only the first.
  u <- unit_flags(mk(c("RELATIVE_HUMIDITY", "RELATIVE_HUMIDITY"), c("CELSIUS", "K")))
  expect_identical(nrow(u), 2L)
  expect_true(any(grepl("CELSIUS", u$description)))
  expect_true(any(grepl("'K'", u$description)))
})

test_that("both unit flags are in all three glossary maps, and both block", {
  # mdb_flag_glossary() returns curator-facing column names, not internal ones.
  g <- mdb_flag_glossary()
  for (code in c("MC_UNIT_MEASUREMENT_MISMATCH", "MC_UNIT_MISSING")) {
    row <- g[g[["Flag code"]] == code, ]
    expect_identical(nrow(row), 1L)
    # CRITICAL. A reading whose unit is unknown or impossible cannot be
    # interpreted at all, so it blocks rather than advises. The app's unit card
    # on the Review tab is the route out.
    expect_identical(row[["Severity"]][1], "CRITICAL")
    expect_true(nzchar(row[["Where it appears"]][1]))   # locations map
    expect_true(nzchar(row[["Example"]][1]))            # examples map
    expect_true(nzchar(row[["What it means"]][1]))      # definitions map
  }
  # The emitter is what actually decides the verdict; the glossary only
  # describes it. The two can drift apart, so check them against each other.
  for (code in names(mebr:::.MC_FLAG_SEVERITY))
    expect_identical(mebr:::.mc_flag_severity(code),
                     mebr:::.FLAG_GLOSSARY[[code]]$severity)
})

test_that("a blank unit blocks, and says so as its own finding", {
  # This prevents sensors from being published with no unit at all. The schema
  # check only reports a UNIT column that is blank on every row, so without
  # MC_UNIT_MISSING a column filled for some sensors and empty for others would
  # fall between the two checks, while a submitter who typed "-" is blocked
  # outright.
  f <- validate_microclimate(mk(c("SOIL_MOISTURE", "SOIL_MOISTURE"),
                                c("%", NA_character_), height = -5), "DS")$flags
  u <- f[f$flag == "MC_UNIT_MISSING", , drop = FALSE]
  expect_identical(nrow(u), 1L)
  expect_identical(u$severity[1], "CRITICAL")
  expect_match(u$description[1], "1 row")          # only the blank one
  expect_match(u$description[1], "UNIT is empty")
  # The route out is the app's card, so the suggestion has to point at it.
  expect_match(u$suggestion[1], "Review tab")

  # Every row giving a unit: nothing to ask about.
  ok <- validate_microclimate(mk(c("SOIL_MOISTURE", "SOIL_MOISTURE"),
                                 c("%", "Count"), height = -5), "DS")$flags
  expect_identical(sum(ok$flag == "MC_UNIT_MISSING"), 0L)
})

test_that("an invalid unit is left to the schema, not double-flagged here", {
  # The schema rejects a unit outside its vocabulary as CRITICAL. Repeating it
  # here would be a second, weaker complaint about the same cell. A degree sign
  # damaged by a wrong text encoding (e.g., "øC") is such a unit.
  expect_identical(nrow(unit_flags(mk("TEMPERATURE", "\u00f8C"))), 0L)
  expect_identical(nrow(unit_flags(mk("TEMPERATURE", "bananas"))), 0L)
  # ... but a unit that IS in the vocabulary and wrong for the measurement fires.
  expect_identical(nrow(unit_flags(mk("TEMPERATURE", "%"))), 1L)
})

test_that(".KNOWN_UNITS still matches the schema's UNIT vocabulary", {
  # The list is mirrored, not read at call time, so it can drift. If this fails,
  # the schema's UNIT levels changed and .KNOWN_UNITS needs the same edit.
  sc <- mebr:::parse_schema(system.file("extdata", "columns_v3.xlsx",
                                        package = "mebr"))
  schema_units <- sc$rules$METADATA$UNIT$values
  expect_setequal(mebr:::.KNOWN_UNITS, schema_units)
})

test_that("every unit we allow per measurement is a real schema unit", {
  # Guards against a typo in .MEASUREMENT_UNITS silently making a legitimate
  # pairing unreachable.
  expect_true(all(unlist(mebr:::.MEASUREMENT_UNITS) %in% mebr:::.KNOWN_UNITS))
})

test_that("twin findings on one column show their own detail; lone ones do not", {
  # The Findings panel renders the GLOSSARY description, which is identical for
  # every flag of a code. When a code fires twice on the same column, each of
  # the two rows carries its own detail line. Otherwise, the two rows would look
  # the same.
  fl <- data.frame(
    sheet = rep("METADATA", 3L),
    column = c("UNIT", "UNIT", "ELEVATION"),
    severity = c("Major", "Major", "Minor"),
    flag_code = c("MC_UNIT_MEASUREMENT_MISMATCH", "MC_UNIT_MEASUREMENT_MISMATCH",
                  "SCHEMA_RANGE"),
    detail = c("1 row RELATIVE_HUMIDITY but UNIT is degC. Fix: correct one of them",
               "1 row TEMPERATURE but UNIT is pct. Fix: correct one of them",
               "value out of range. Fix: check it"),
    stringsAsFactors = FALSE)
  h <- as.character(mebr:::.render_flags_accordion(fl))
  expect_true(grepl("RELATIVE_HUMIDITY but UNIT is degC", h, fixed = TRUE))
  expect_true(grepl("TEMPERATURE but UNIT is pct", h, fixed = TRUE))
  # A code appearing once keeps its short row, with no detail line.
  expect_false(grepl("value out of range", h, fixed = TRUE))
  # The "Fix:" tail is dropped - the How-to-fix block already carries it.
  expect_false(grepl("correct one of them", h, fixed = TRUE))
})

test_that(".flag_detail_issue keeps the finding and drops the fix", {
  expect_identical(
    mebr:::.flag_detail_issue("3 rows where A. RDIs: x Fix: do the thing."),
    "3 rows where A. RDIs: x")
  expect_identical(mebr:::.flag_detail_issue(NA_character_), "")
  expect_identical(mebr:::.flag_detail_issue(""), "")
  expect_identical(mebr:::.flag_detail_issue("no fix tail here"), "no fix tail here")
})
