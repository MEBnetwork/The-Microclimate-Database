# Sensor-height confirmation detection (detect_height.R). One detection object
# per case (unit_mm, unit_m, sign or range), however many distinct values it
# holds, carrying the device recognition for context. Detection only: it changes
# no data, raises no flag and blocks nothing.

meta <- function(height, meas = NA, brand = NA, type = NA, rdi = NULL) {
  n <- length(height)
  data.frame(
    RAW_DATA_IDENTIFIER      = if (is.null(rdi)) paste0("R", seq_len(n)) else rdi,
    MICROCLIMATE_MEASUREMENT = rep_len(meas, n),
    SENSOR_HEIGHT            = height,
    LOGGER_BRAND             = rep_len(brand, n),
    LOGGER_TYPE              = rep_len(type, n),
    stringsAsFactors = FALSE)
}
dh <- function(...) mebr:::detect_height_confirmations(meta(...))
cases <- function(dets) vapply(dets, `[[`, character(1), "case")

test_that("nothing suspicious and a missing height column yield no detections", {
  expect_length(dh(c(15, -6, 0, 30), meas = "TEMPERATURE"), 0L)
  # No SENSOR_HEIGHT column at all.
  df <- data.frame(RAW_DATA_IDENTIFIER = "R1", MICROCLIMATE_MEASUREMENT = "TEMPERATURE")
  expect_length(mebr:::detect_height_confirmations(df), 0L)
  # NA heights are left to MC_HEIGHT_MISSING (validate_microclimate), which
  # reports a missing height where the measurement needs one.
  expect_length(dh(c(NA, NA), meas = "TEMPERATURE"), 0L)
})

test_that("a millimetre slip is detected with the converted value and device context", {
  d <- dh(2980, meas = "TEMPERATURE", type = "TMS4")
  expect_length(d, 1L)
  expect_identical(d[[1]]$case, "unit_mm")
  expect_identical(d[[1]]$n_values, 1L)
  expect_equal(d[[1]]$suggested_values, 298)
  expect_identical(d[[1]]$suggested_unit, "mm")
  expect_identical(d[[1]]$severity, "MINOR")
  expect_match(d[[1]]$message, "millimetres")
  expect_match(d[[1]]$device$family_label, "TOMST")
  expect_match(d[[1]]$context, "TOMST")             # recogniser note as context
})

test_that("a metre slip converts by x100", {
  d <- dh(0.15, meas = "TEMPERATURE")
  expect_identical(d[[1]]$case, "unit_m")
  expect_equal(d[[1]]$suggested_values, 15)
  expect_match(d[[1]]$message, "metres")
})

test_that("a measurement-sign conflict is detected from the measurement, not the device", {
  d <- dh(50, meas = "SOIL_MOISTURE")
  expect_identical(d[[1]]$case, "sign")
  expect_identical(d[[1]]$severity, "MAJOR")
  expect_match(d[[1]]$message, "below ground")     # expected placement
  # An air measurement below ground is the mirror case.
  expect_identical(dh(-20, meas = "SOLAR_RADIATION")[[1]]$case, "sign")
  # Temperature carries no sign, so a normal-magnitude temperature is accepted.
  expect_length(dh(50, meas = "TEMPERATURE"), 0L)
})

test_that("a plain out-of-range magnitude is a range confirmation", {
  d <- dh(700, meas = "TEMPERATURE", type = "CR1000")
  expect_identical(d[[1]]$case, "range")
  expect_identical(d[[1]]$severity, "MAJOR")
})

test_that("an unknown device asks for a plain value-and-unit confirmation", {
  d <- dh(700, meas = "TEMPERATURE", type = "some homemade thing")
  expect_false(d[[1]]$device$recognised)
  expect_match(d[[1]]$context, "not in our device list")
})

test_that("rows of the same case collapse to one card, even with many depths", {
  d <- dh(rep(50, 6), meas = "SOIL_MOISTURE", type = "5TM")
  expect_length(d, 1L)
  expect_identical(d[[1]]$n, 6L)
  expect_identical(d[[1]]$n_values, 1L)
  expect_length(d[[1]]$rdis, 6L)
  # A deep borehole with 20 distinct depths: the 6 between 5 and 10 m deep still
  # make one range card, and the deeper ones are offered as millimetres
  # (unit_mm).
  deep <- dh(seq(-600, -2075, by = -75), meas = "TEMPERATURE", type = "GeoPrecision M-Log5W")
  rng  <- Filter(function(x) x$case == "range", deep)
  expect_length(rng, 1L)
  expect_gt(rng[[1]]$n_values, 5L)
})

test_that("MAJOR findings sort before MINOR ones", {
  # One sign (MAJOR) + one unit_mm (MINOR) in the same sheet.
  df <- meta(height = c(50, 2980), meas = c("SOIL_MOISTURE", "TEMPERATURE"))
  d <- mebr:::detect_height_confirmations(df)
  expect_identical(cases(d), c("sign", "unit_mm"))
})

test_that("an already-applied unit convert falls through to range, not a re-suggestion", {
  # 1500 cm is still over 10 m, so with no context it re-fires as unit_mm and
  # would wrongly offer "1500 mm = 150 cm" for what is a real 15 m install.
  expect_identical(dh(1500, meas = "TEMPERATURE")[[1]]$case, "unit_mm")
  d <- mebr:::detect_height_confirmations(meta(1500, meas = "TEMPERATURE"),
                                          applied = "unit_mm")
  expect_identical(d[[1]]$case, "range")
  expect_false(grepl("millimetres", d[[1]]$message))
})

test_that("a file in centimetres is not offered millimetres for its deep sensors", {
  # A file with a soil profile from -5 cm and a borehole down to -1830 cm. The
  # check compares the size of each height, sign aside: -5 would be under 1 cm
  # if read as millimetres, which the check treats as a slip, so the file is in
  # centimetres. The 6 borehole heights deeper than 500 cm (.HEIGHT_RANGE_CM;
  # the schema itself sets no range for SENSOR_HEIGHT) are an unusual depth for
  # the submitter to confirm, not a slip to divide by 10.
  h <- c(-5, -10, -20, -50, -100, -600, -800, -1000, -1200, -1400, -1830)
  rdi <- sprintf("BHX_Temperature_%d_cm", as.integer(abs(h)))
  d <- dh(h, meas = "TEMPERATURE", type = "Thermistor string", rdi = rdi)
  expect_identical(cases(d), "range")
  expect_identical(d[[1]]$n, 6L)
  expect_identical(d[[1]]$value_min, -1830)
  expect_no_match(d[[1]]$message, "millimetres")
  expect_true(all(is.na(d[[1]]$suggested_values)))
  # Three of the same deep values with nothing shallower (only a 0) are still
  # offered as millimetres: nothing in the file says otherwise.
  deep <- dh(c(0, -1200, -1400, -1830), meas = "TEMPERATURE")
  expect_true("unit_mm" %in% cases(deep))
})

test_that("only a height from 1 to under 10 rules millimetres out", {
  expect_true(.dh_mm_possible(c(0, 10, 50, 1800)))      # 10 mm is 1 cm: possible
  expect_true(.dh_mm_possible(c(NA, 0, 2980)))
  expect_false(.dh_mm_possible(c(-5, 2980)))
  expect_false(.dh_mm_possible(c(-2, -1150)))
  expect_false(.dh_mm_possible(c(1, 2980)))
  # A height under 1 cm is a suspected metre value, not evidence for centimetres.
  expect_true(.dh_mm_possible(c(0.15, 2980)))
  expect_identical(sort(cases(dh(c(0.15, 2980), meas = "TEMPERATURE"))),
                   c("unit_m", "unit_mm"))
})

test_that("the height that rules millimetres out is the file's first from 1 to under 10", {
  # Heights in the order a file may give them: the borehole first, then the soil
  # profile. .dh_not_mm_height returns the first height in file order whose
  # size, sign aside, is from 1 to under 10, so -5 and not the later -3. The app
  # names it next to the "Millimetres: convert for me" answer.
  expect_identical(.dh_not_mm_height(c(-1830, -1000, 0, -5, -10, -3)), -5)
  expect_identical(.dh_not_mm_height(c(NA, 2980, 1, -7)), 1)
  expect_identical(.dh_not_mm_height(c("12", "9.5", "x")), 9.5)
  # Whenever millimetres are possible there is none, and only then.
  for (h in list(c(0, 10, 50, 1800), c(NA, 0, 2980), c(0.15, 2980), numeric(0),
                 c(-5, 2980), c(-2, -1150), c(1, 2980)))
    expect_identical(is.na(.dh_not_mm_height(h)), .dh_mm_possible(h), info = toString(h))
})

test_that("a surface-level 0 is not a sign conflict for either domain", {
  expect_length(dh(0, meas = "RELATIVE_HUMIDITY"), 0L)  # above-domain at surface: ok
  expect_length(dh(0, meas = "SOIL_MOISTURE"), 0L)      # below-domain at surface: ok
})

test_that("the range card states the real threshold, not 'a metre'", {
  d <- dh(700, meas = "TEMPERATURE")
  expect_identical(d[[1]]$case, "range")
  expect_false(grepl("a metre", d[[1]]$message))
  expect_match(d[[1]]$message, "5 m")                  # +/-500 cm -> 5 m
})
