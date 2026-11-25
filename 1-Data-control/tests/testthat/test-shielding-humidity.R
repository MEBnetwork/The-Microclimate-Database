# Humidity belongs with temperature in the shielding question.
#
# A radiation shield materially affects humidity as well as temperature, and the
# submitted data agree: of the above-ground humidity rows that carry an answer,
# 90% say YES (783 of 868 across 30 datasets), against 74% for temperature. A
# rule that matched only "temp" would record every above-ground humidity sensor
# left blank as unshielded, which is the wrong answer nine times out of ten.
#
# The other half of the evidence is why nothing else joins them: above ground,
# radiation answers YES 13% of the time, and wind, precipitation and pressure
# never do. Defaulting those to NO answers them correctly.

asks <- function(meas, height = 200) mebr:::.ss_needs_shielding(meas, height)


test_that("humidity above ground is now asked", {
  for (m in c("RELATIVE_HUMIDITY", "Relative humidity", "relative_humidity",
              "RH", "rh", "ABSOLUTE_RH", "Absolute humidity"))
    expect_true(asks(m), info = m)
})

test_that("temperature above ground is still asked", {
  for (m in c("TEMPERATURE", "Air temperature", "Soil temperature", "temp"))
    expect_true(asks(m), info = m)
})

test_that("measurements a shield does not affect are still answered for them", {
  # Each of these is 13% YES or less among above-ground rows that answered.
  for (m in c("SOLAR_RADIATION", "NET RADIATION", "INCOMING SHORTWAVE RADIATION",
              "MEAN WIND SPEED", "MAXIMUM WIND GUSTS", "PRECIPITATION",
              "RAINFALL", "ATMOSPHERIC_PRESSURE", "SOIL_MOISTURE",
              "LIGHT INTENSITY"))
    expect_false(asks(m), info = m)
})

test_that("the RH abbreviation does not match a word that merely contains it", {
  # The boundaries are non-letters, not \b, so ABSOLUTE_RH matches while a
  # longer word carrying the pair does not.
  expect_true(asks("ABSOLUTE_RH"))
  expect_false(asks("MARSH WATER LEVEL"))
  expect_false(asks("THROUGHFALL"))
  expect_false(asks("RHIZOSPHERE OXYGEN"))
})

test_that("position still decides: only above ground is asked", {
  for (h in c(-10, -0.5, 0)) {
    expect_false(asks("RELATIVE_HUMIDITY", h), info = paste("h =", h))
    expect_false(asks("TEMPERATURE", h), info = paste("h =", h))
  }
  expect_false(asks("RELATIVE_HUMIDITY", NA))
})

test_that("a blank above-ground humidity row is left for the flag, not defaulted", {
  # End to end through the two steps phase_clean runs in this order.
  meta <- data.frame(
    RAW_DATA_IDENTIFIER      = c("R1", "R2", "R3"),
    SENSOR_SHIELDING         = NA_character_,
    MICROCLIMATE_MEASUREMENT = c("RELATIVE_HUMIDITY", "RELATIVE_HUMIDITY",
                                 "MEAN WIND SPEED"),
    SENSOR_HEIGHT            = c(200, -10, 282),
    stringsAsFactors = FALSE)
  out <- suppressMessages(mebr:::default_sensor_shielding_batch(
    list(DS = list(Metadata = meta))))
  got <- out$DS$Metadata$SENSOR_SHIELDING
  expect_true(is.na(got[1]))          # above-ground humidity: ask
  expect_identical(got[2], "NO")      # buried humidity: no shield to declare
  expect_identical(got[3], "NO")      # wind, whatever the height

  res <- mebr:::validate_sensor_shielding(out$DS$Metadata, "DS")
  expect_identical(nrow(res$per_row), 1L)
  expect_identical(res$per_row$row, 1L)
  expect_identical(res$per_row$flag_code, "SENSOR_SHIELDING_MISSING")
  expect_identical(res$per_row$severity, "CRITICAL")
})

test_that("an answered humidity row is left exactly as it is", {
  meta <- data.frame(
    RAW_DATA_IDENTIFIER = "R1", SENSOR_SHIELDING = "YES",
    MICROCLIMATE_MEASUREMENT = "RELATIVE_HUMIDITY", SENSOR_HEIGHT = 200,
    stringsAsFactors = FALSE)
  out <- suppressMessages(mebr:::default_sensor_shielding_batch(
    list(DS = list(Metadata = meta))))
  expect_identical(out$DS$Metadata$SENSOR_SHIELDING, "YES")
  # Nothing for the shield answer itself. (A shield with no SENSOR_SHIELDING_TYPE
  # is the row's own finding since 0.9.100, SENSOR_SHIELDING_TYPE_MISSING.)
  pr <- mebr:::validate_sensor_shielding(out$DS$Metadata, "DS")$per_row
  expect_identical(sum(pr$flag_code == "SENSOR_SHIELDING_MISSING"), 0L)
})

test_that("the glossary no longer describes this as temperature-only", {
  g <- mebr:::.FLAG_GLOSSARY$SENSOR_SHIELDING_MISSING
  expect_identical(g$severity, "CRITICAL")
  expect_match(g$description, "humidity")
  expect_match(mebr:::.FLAG_LOCATIONS[["SENSOR_SHIELDING_MISSING"]], "humidity")
})
