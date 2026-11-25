# Physical value bounds for the measurements temperature does not cover
# (validate_value_range.R).
#
# The rule is deliberately narrow: only what a measurement CANNOT be. Humidity
# runs 0 to 100 by definition, so a reading of 400 is a mistake rather than
# unusual weather. What the tests mostly pin is the abstaining: a bound is
# meaningless without a unit, and checking a humidity bound against a
# temperature column would be nonsense.

md <- function(meas = "RELATIVE_HUMIDITY", unit = "%", rdi = "R1", code = NULL) {
  d <- data.frame(RAW_DATA_IDENTIFIER = rdi, MICROCLIMATE_MEASUREMENT = meas,
                  UNIT = unit, stringsAsFactors = FALSE)
  if (!is.null(code)) d$SENSOR_CODE <- code
  d
}
ts <- function(values, rdi = "R1", col = "VALUE") {
  d <- data.frame(RAW_DATA_IDENTIFIER = rep(rdi, length(values)),
                  stringsAsFactors = FALSE)
  d[[col]] <- values
  d
}
run <- function(metadata, timeseries)
  validate_value_range(list(Metadata = metadata, `Raw time series data` = timeseries))


test_that("a humidity reading outside 0 to 100 is flagged, and quoted back", {
  f <- run(md(), ts(c(45, 60, 400, -20)))$flags
  expect_identical(nrow(f), 1L)
  expect_identical(f$severity[1], "MAJOR")
  expect_identical(f$flag[1], "TS_VALUE_OUT_OF_RANGE")
  expect_match(f$description[1], "2 of 4")
  expect_match(f$description[1], "400")      # the submitter sees their own value
  expect_match(f$description[1], "-20")
})

test_that("ordinary humidity is silent, saturation included", {
  # Field sensors report a little over 100 in fog and at condensation, and
  # manufacturers specify a few percent of accuracy, so the bound has headroom.
  # 100.8 is a wet sensor; 400 is a mistake.
  expect_identical(nrow(run(md(), ts(c(0, 50, 99.9, 100)))$flags), 0L)
  expect_identical(nrow(run(md(), ts(c(100.8, 103)))$flags), 0L)
  expect_identical(nrow(run(md(), ts(c(-2, 101)))$flags), 0L)
})

test_that("a sensor with no usable unit is skipped rather than guessed at", {
  # Many soil-moisture sensors declare no unit. A bound means nothing until you
  # know what the numbers are in, so these produce nothing at all.
  for (u in list(NA_character_, "", "   ", "CELSIUS", "Count")) {
    f <- run(md(unit = u), ts(c(400, -20)))$flags
    expect_identical(nrow(f), 0L)
  }
})

test_that("the flag says how much it could not look at", {
  # Two humidity sensors, one of which declares Celsius. The one that can be
  # checked is checked; the flag admits the other was not.
  m <- rbind(md(rdi = "R1", unit = "%"), md(rdi = "R2", unit = "CELSIUS"))
  f <- run(m, ts(c(400, 50), rdi = "R1"))$flags
  expect_identical(nrow(f), 1L)
  expect_match(f$description[1], "A further 1 sensor could not be checked")
})

test_that("a measurement with no entry in the table is untouched", {
  # The table (.VALUE_BOUNDS) is humidity only for now. Temperature has its own
  # validator with bands that depend on where the sensor is placed, and the
  # other measurements either occur rarely (e.g., wind speed) or need bounds
  # that are not settled yet.
  expect_identical(nrow(run(md(meas = "TEMPERATURE", unit = "CELSIUS"),
                            ts(c(5000, -5000)))$flags), 0L)
  expect_identical(nrow(run(md(meas = "WIND_SPEED", unit = "m/s"),
                            ts(c(-40)))$flags), 0L)
})

test_that("on a wide sheet, only the humidity column is checked", {
  # The trap this exists for: a TMS-4 style sheet where one identifier covers
  # several sensors in separate columns. Checking a humidity bound against a
  # temperature column would flag every winter reading as impossible.
  m <- rbind(md(rdi = "R1", unit = "%",       code = "RH"),
             md(rdi = "R1", unit = "CELSIUS", code = "T1"))
  m$MICROCLIMATE_MEASUREMENT <- c("RELATIVE_HUMIDITY", "TEMPERATURE")
  d <- data.frame(RAW_DATA_IDENTIFIER = rep("R1", 3),
                  RH = c(50, 60, 400), T1 = c(-30, -25, -20),
                  stringsAsFactors = FALSE)
  f <- run(m, d)$flags
  expect_identical(nrow(f), 1L)
  expect_match(f$description[1], "1 of 3")    # the 400, not the -30
  expect_false(grepl("-30", f$description[1], fixed = TRUE))
})

test_that("an unmappable column on a multi-column sheet is left alone", {
  # Without SENSOR_CODE there is no way to say which column is the humidity, so
  # with more than one candidate the check abstains. This is the opposite
  # default to validate_temperature, which keeps an unmapped column - safe there
  # because temperature is what most columns are, not safe here.
  d <- data.frame(RAW_DATA_IDENTIFIER = rep("R1", 2),
                  A = c(400, 50), B = c(30, 20), stringsAsFactors = FALSE)
  expect_identical(nrow(run(md(), d)$flags), 0L)
  # One column and no sensor code is the long format, where the identifier
  # already names the sensor, so that IS checked.
  expect_identical(nrow(run(md(), ts(c(400, 50)))$flags), 1L)
})

test_that("the flag is registered in all three maps", {
  expect_true("TS_VALUE_OUT_OF_RANGE" %in% names(mebr:::.FLAG_GLOSSARY))
  expect_true("TS_VALUE_OUT_OF_RANGE" %in% names(mebr:::.FLAG_LOCATIONS))
  expect_true("TS_VALUE_OUT_OF_RANGE" %in% names(mebr:::.FLAG_EXAMPLES))
  expect_identical(mebr:::.FLAG_GLOSSARY$TS_VALUE_OUT_OF_RANGE$severity, "MAJOR")
})
