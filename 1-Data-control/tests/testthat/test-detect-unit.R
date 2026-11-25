# The unit questions a submitter has to answer (detect_unit.R).
#
# The thing these tests mostly protect is the boundary between suggesting and
# deciding. The suggestion exists so a submitter recognises their own numbers;
# it must never become the answer, because checking values against a unit
# inferred from those same values would be circular.

md <- function(meas, unit, rdi = paste0("R", seq_along(meas))) {
  data.frame(RAW_DATA_IDENTIFIER = rdi, MICROCLIMATE_MEASUREMENT = meas,
             UNIT = unit, stringsAsFactors = FALSE)
}
ts <- function(values, rdi = "R1") {
  data.frame(RAW_DATA_IDENTIFIER = rep(rdi, length(values)),
             VALUE = values, stringsAsFactors = FALSE)
}
ask <- function(metadata, timeseries = NULL) {
  s <- list(Metadata = metadata)
  if (!is.null(timeseries)) s[["Raw time series data"]] <- timeseries
  detect_unit_confirmations(s)
}


test_that("a blank unit raises a question, and a good one does not", {
  q <- ask(md("SOIL_MOISTURE", NA_character_), ts(c(20, 30, 40)))
  expect_identical(length(q), 1L)
  expect_identical(q[[1]]$state, "blank")
  expect_identical(q[[1]]$measurement, "SOIL_MOISTURE")
  expect_identical(q[[1]]$n_sensors, 1L)

  expect_identical(length(ask(md("SOIL_MOISTURE", "%"), ts(c(20, 30)))), 0L)
  expect_identical(length(ask(md("SOIL_MOISTURE", "Count"), ts(c(2000)))), 0L)
})

test_that("a unit that cannot measure the quantity raises a question", {
  q <- ask(md("SOIL_MOISTURE", "CELSIUS"), ts(c(20, 30)))
  expect_identical(length(q), 1L)
  expect_identical(q[[1]]$state, "contradiction")
  expect_identical(q[[1]]$declared, "CELSIUS")
})

test_that("a unit the schema itself rejects is left to the schema", {
  # "bar" is not in the UNIT vocabulary at all, so it is already a blocking
  # levels violation with its own message. Asking again would send the submitter
  # to the same cell twice.
  expect_identical(length(ask(md("SOIL_WATER_POTENTIAL", "bar"), ts(c(-30)))), 0L)
})

test_that("a raw sheet is handled, not silently passed", {
  # The unit check (detect_unit_confirmations) looks up the units a measurement
  # accepts by its name as the schema spells it (e.g., SOIL_MOISTURE). The
  # lookup key is built by .du_key, which upper-cases the name, turns spaces and
  # punctuation into "_" and maps aliases such as RH. The sheet is not changed.
  #
  # Without it, a raw "Soil moisture" would find no accepted units and the check
  # would ask nothing, like for a clean submission. In the pipeline, the
  # cleaning step has already rewritten these names, but a caller can hand over
  # a raw sheet, as this test does. Here soil moisture and relative humidity
  # declared in °C get a question, dew point none.
  q <- ask(md(c("Soil moisture", "RH", "Dew point"), rep("°C", 3)),
           ts(c(414, 1353, 2847), rdi = "R1"))
  # Two of the three are contradictions once the names are canonical. Dew point
  # in Celsius is legitimate, so it is absent rather than answered - which also
  # shows the canonicalisation is not simply flagging everything it touches.
  expect_identical(length(q), 2L)
  expect_setequal(vapply(q, function(x) x$measurement, character(1)),
                  c("SOIL_MOISTURE", "RELATIVE_HUMIDITY"))
  sm <- q[[which(vapply(q, function(x) x$measurement, character(1)) == "SOIL_MOISTURE")]]
  expect_identical(sm$suggestion$unit, "Count")
})

test_that("a measurement with no unit rule is not questioned", {
  # Failing open here is what stops a new vocabulary entry from questioning
  # every submission that uses it.
  expect_identical(length(ask(md("WATER_TABLE_DEPTH", NA_character_), ts(c(1)))), 0L)
})


# ---- the suggestion ---------------------------------------------------------

test_that("soil moisture is read from the magnitude of its own values", {
  raw  <- ask(md("SOIL_MOISTURE", NA_character_), ts(c(800, 2400, 3100)))
  frac <- ask(md("SOIL_MOISTURE", NA_character_), ts(c(0.12, 0.34, 0.41)))
  pct  <- ask(md("SOIL_MOISTURE", NA_character_), ts(c(12, 34, 41)))
  expect_identical(raw[[1]]$suggestion$unit,  "Count")
  expect_identical(frac[[1]]$suggestion$unit, "m3/m3")
  expect_identical(pct[[1]]$suggestion$unit,  "%")
  # The reason quotes their own numbers back, because that is what a submitter
  # can check. A unit name on its own is not checkable.
  expect_match(raw[[1]]$suggestion$why, "3,100")
  expect_match(frac[[1]]$suggestion$why, "0.41")
})

test_that("one legal unit means confirm, not infer", {
  q <- ask(md("RELATIVE_HUMIDITY", NA_character_), ts(c(40, 90)))
  expect_identical(q[[1]]$suggestion$unit, "%")
  expect_match(q[[1]]$suggestion$why, "only ever reported in %", fixed = TRUE)
  # And it still suggests when there are no values to look at, because the
  # suggestion does not depend on them.
  expect_identical(ask(md("RELATIVE_HUMIDITY", NA_character_))[[1]]$suggestion$unit, "%")
})

test_that("temperature is almost never guessed at, because it cannot be", {
  # Celsius and Fahrenheit overlap across the whole range a field sensor
  # reports. 12 to 28 is a mild Celsius site or a cold Fahrenheit one (-11 to
  # -2 C); -35 to 25 is a cold Celsius site or a very cold Fahrenheit one.
  # Magnitude cannot settle either, and the cost of a confident wrong answer is
  # a whole series published at the wrong scale.
  expect_null(ask(md("TEMPERATURE", NA_character_), ts(c(12, 20, 28)))[[1]]$suggestion)
  expect_null(ask(md("TEMPERATURE", NA_character_), ts(c(-35, 0, 25)))[[1]]$suggestion)
  expect_null(ask(md("DEW_POINT", NA_character_), ts(c(-5, 5, 15)))[[1]]$suggestion)

  # The one case Celsius cannot explain is worth offering.
  hot <- ask(md("TEMPERATURE", NA_character_), ts(c(35, 80, 110)))
  expect_identical(hot[[1]]$suggestion$unit, "FAHRENHEIT")
  expect_match(hot[[1]]$suggestion$why, "110")
  # But not when it is so hot it is not a temperature at all; that is a value
  # problem, not a unit one.
  expect_null(ask(md("TEMPERATURE", NA_character_), ts(c(35, 900)))[[1]]$suggestion)
})

test_that("no values means no guess, except where there is only one unit", {
  q <- ask(md("SOIL_MOISTURE", NA_character_))
  expect_identical(length(q), 1L)
  expect_null(q[[1]]$suggestion)
  expect_identical(q[[1]]$values$n, 0L)
})

test_that("a wide sheet is not guessed from", {
  # Several value columns under one identifier and no way to say which belongs
  # to which sensor. Reading a magnitude off the wrong column would suggest the
  # wrong unit with total confidence.
  d <- data.frame(RAW_DATA_IDENTIFIER = c("R1", "R1"),
                  A = c(2000, 2100), B = c(12, 14), stringsAsFactors = FALSE)
  q <- ask(md("SOIL_MOISTURE", NA_character_), d)
  expect_identical(q[[1]]$values$n, 0L)
  expect_null(q[[1]]$suggestion)
})


# ---- how questions are grouped ---------------------------------------------

test_that("each measurement gets its own question", {
  # A file can have a blank unit for more than one measurement, and each
  # measurement then gets its own question.
  m <- md(c("TEMPERATURE", "SOIL_MOISTURE"), c(NA_character_, NA_character_))
  q <- ask(m, ts(c(10, 20), rdi = "R1"))
  expect_identical(length(q), 2L)
  expect_setequal(vapply(q, function(x) x$measurement, character(1)),
                  c("TEMPERATURE", "SOIL_MOISTURE"))
})

test_that("one measurement splits when its sensors fail differently", {
  # Some soil-moisture sensors have a blank unit and others declare Celsius.
  # They need different questions, so the one measurement gets two: one for the
  # sensors with a blank unit and one for the sensors whose unit cannot measure
  # soil moisture.
  m <- md(rep("SOIL_MOISTURE", 3), c(NA_character_, "CELSIUS", "CELSIUS"))
  q <- ask(m, ts(c(20, 30), rdi = "R1"))
  expect_identical(length(q), 2L)
  st <- vapply(q, function(x) x$state, character(1))
  expect_setequal(st, c("blank", "contradiction"))
  expect_identical(q[[which(st == "contradiction")]]$n_sensors, 2L)
})

test_that("the affected sensors are listed, with the empty cell shown as empty", {
  q <- ask(md(rep("SOIL_MOISTURE", 2), c(NA_character_, NA_character_)),
           ts(c(20, 30), rdi = "R1"))
  tb <- q[[1]]$table
  expect_identical(nrow(tb), 2L)
  expect_true(all(tb$Unit == "(empty)"))
  expect_true(all(c("Sensor", "Measurement", "Unit") %in% names(tb)))
})
