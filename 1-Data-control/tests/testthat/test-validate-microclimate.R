# Measurement-first sensor-height sign check (validate_microclimate.R).
# What a sensor measures implies where it sits: soil measurements below ground,
# air-mounted instruments above it. A sign mismatch is a MAJOR advisory. This is
# the primary height signal (it works from the measurement, not the logger model,
# which varies and is often mislabelled).

mc_codes <- function(measure, height) {
  res <- validate_microclimate(data.frame(
    RAW_DATA_IDENTIFIER = paste0("R", seq_along(measure)),
    MICROCLIMATE_MEASUREMENT = measure,
    SENSOR_HEIGHT = height,
    stringsAsFactors = FALSE))
  res$per_row$flag_code
}

test_that("a soil measurement above ground is flagged; below ground is fine", {
  expect_true("MC_HEIGHT_DOMAIN_MISMATCH" %in% mc_codes("SOIL_MOISTURE", 50))
  expect_true("MC_HEIGHT_DOMAIN_MISMATCH" %in% mc_codes("SOIL_WATER_POTENTIAL", 30))
  expect_false("MC_HEIGHT_DOMAIN_MISMATCH" %in% mc_codes("SOIL_MOISTURE", -10))
})

test_that("the extended air-measurement vocabulary now gets the sign check", {
  above <- c("SOLAR_RADIATION", "RELATIVE_HUMIDITY", "WIND_SPEED", "GUST_SPEED",
             "ATMOSPHERIC_PRESSURE", "VAPOUR_PRESSURE", "VAPOUR_PRESSURE_DEFICIT",
             "DEW_POINT")
  for (m in above)
    expect_true("MC_HEIGHT_DOMAIN_MISMATCH" %in% mc_codes(m, -20), info = m)  # negative -> mismatch
  for (m in c("SOLAR_RADIATION", "RELATIVE_HUMIDITY", "WIND_SPEED"))
    expect_false("MC_HEIGHT_DOMAIN_MISMATCH" %in% mc_codes(m, 200), info = m) # positive -> ok
})

test_that("temperature carries no sign, and rain/snow/oxygen are not sign-checked", {
  for (h in c(-50, 0, 200))
    expect_false("MC_HEIGHT_DOMAIN_MISMATCH" %in% mc_codes("TEMPERATURE", h))
  for (m in c("SNOW_DEPTH", "PRECIPITATION", "MAXIMUM_RAINFALL_RATE", "OXYGEN_CONCENTRATION"))
    expect_false("MC_HEIGHT_DOMAIN_MISMATCH" %in% mc_codes(m, -300), info = m)
})

test_that("a missing height on a checked measurement is flagged", {
  expect_true("MC_HEIGHT_MISSING" %in% mc_codes("SOLAR_RADIATION", NA_real_))
  expect_true("MC_HEIGHT_MISSING" %in% mc_codes("SOIL_MOISTURE", NA_real_))
})

test_that("a surface-level 0 is not a sign mismatch for either domain", {
  # Exactly 0 (the surface) is a legitimate placement for an air OR a soil
  # measurement, so it must not trip the sign check.
  expect_false("MC_HEIGHT_DOMAIN_MISMATCH" %in% mc_codes("SOIL_MOISTURE", 0))
  expect_false("MC_HEIGHT_DOMAIN_MISMATCH" %in% mc_codes("SOLAR_RADIATION", 0))
  # A genuinely opposite sign is still flagged.
  expect_true("MC_HEIGHT_DOMAIN_MISMATCH" %in% mc_codes("SOIL_MOISTURE", 5))
})
