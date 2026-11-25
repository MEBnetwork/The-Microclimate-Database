# Logger-device recognition (device_db.R). recognise_device() maps a messy
# free-text LOGGER_BRAND / LOGGER_TYPE to a manufacturer family, a normalised
# model, a placement sign-class, a lenient envelope (TMS only), whether the
# string names a real product, and a card note. Recognition only: it raises no
# flag. These tests lock in the patterns, including the devices that had been
# attributed to the wrong manufacturer (listed in the header of device_db.R,
# e.g., HygroVUE is Campbell, not Vaisala).

rd <- function(type, brand = NA_character_) mebr:::recognise_device(brand = brand, type = type)

test_that("the result carries the documented fields", {
  d <- rd("TMS4")
  expect_named(d, c("family", "family_label", "model", "sign_class",
                    "envelope", "is_real", "recognised", "note"))
  expect_true(d$recognised)
  expect_length(d$envelope, 2L)
})

test_that("empty or unrecognised input returns the confirm-with-submitter profile", {
  for (x in list(rd(NA_character_), rd(""), rd("   "), rd("Data logger"),
                 rd("unknown"), rd("902830"))) {
    expect_false(x$recognised)
    expect_true(is.na(x$family))
    expect_true(all(is.na(x$envelope)))
    expect_match(x$note, "centimetres")
  }
})

test_that("core families are recognised", {
  expect_identical(rd("TMS4")$family, "TMS")
  expect_identical(rd("DS1922L")$family, "IBUTTON")
  expect_identical(rd("EL-USB-2")$family, "LASCAR")
  expect_identical(rd("EM50")$family, "METER")
  expect_identical(rd("CR1000")$family, "CAMPBELL")
  expect_identical(rd("TGP-4020")$family, "GEMINI")
  expect_identical(rd("MX2201")$family, "HOBO")
  expect_identical(rd("M-Log5W")$family, "GEOPRECISION")
  expect_identical(rd("HMP155A")$family, "VAISALA")
})

test_that("TMS model normalisation: TMS5..32 are not real and fold to TMS-4", {
  expect_identical(rd("TMS4")$model, "TMS-4")
  expect_true(rd("TMS4")$is_real)
  expect_identical(rd("TMS3")$model, "TMS-3")
  expect_true(rd("TMS3")$is_real)
  expect_identical(rd("TMS4-Extreme")$model, "TMS-4-Extreme")
  expect_identical(rd("TMS-NB")$model, "TMS-NB")
  for (m in c("TMS5", "TMS12", "TMS32")) {
    expect_identical(rd(m)$model, "TMS-4", info = m)
    expect_false(rd(m)$is_real, info = m)          # self-assigned id, not a product
  }
  # A bare "NB" token must NOT trigger the TMS-NB branch.
  expect_identical(rd("TMS4 (site NB)")$model, "TMS-4")
})

test_that("Thermologger is its own family and beats the TMS/TOMST pattern", {
  expect_identical(rd("Thermologger", brand = "TOMST")$family, "THERMOLOGGER")
  expect_identical(rd("Thermologger")$sign_class, "above")
  # A real TMS with the TOMST brand still resolves to TMS.
  expect_identical(rd("TMS4", brand = "TOMST")$family, "TMS")
})

test_that("mis-attributions the review found are routed to the real manufacturer", {
  expect_identical(rd("HygroVUE10")$family, "CAMPBELL")   # not Vaisala
  expect_identical(rd("HC2-S3")$family, "ROTRONIC")       # not Vaisala
  expect_identical(rd("HydraProbeII")$family, "STEVENS")  # not METER
  expect_identical(rd("Drill & Drop")$family, "SENTEK")   # not METER
  expect_identical(rd("RC-4HC")$family, "ELITECH")        # not Lascar
  expect_identical(rd("Elitech_RC51H")$family, "ELITECH")
})

test_that("pattern-mechanic fixes: letter suffix, underscore, spacing, missing prefix", {
  expect_identical(rd("MX2301A")$family, "HOBO")          # trailing-letter suffix
  expect_identical(rd("Logger_H21-USB")$family, "HOBO")   # underscore as separator
  expect_identical(rd("UA 002-64")$family, "HOBO")        # space instead of hyphen
  expect_identical(rd("CS 616")$family, "CAMPBELL")       # spaced CS token
  expect_identical(rd("1922L")$family, "IBUTTON")         # DS-prefix omitted
})

test_that("is_real distinguishes bare 1-Wire chips and home-made builds from products", {
  expect_false(rd("Custom made/Maxim integrated DS18B24")$is_real)
  expect_false(rd("Virrib and Maxim Integrated_DS18B20")$is_real)  # bare chip, no 'custom' word
  expect_true(rd("DS2422")$is_real)     # a real 1-Wire datalogger, not a bare chip
  expect_true(rd("DS1922L")$is_real)
})

test_that("generic bare sensors are intentionally left unrecognised", {
  for (x in c("Pt100", "Pt 100", "Thermocouple", "Type T", "Copper_Constantan",
              "100K-Thermistor", "thermistor strings")) {
    expect_false(rd(x)$recognised, info = x)
  }
})

test_that("placement sign-class matches the device physics", {
  expect_identical(rd("TMS4")$sign_class, "any")          # spans soil to air
  expect_identical(rd("M-Log5W")$sign_class, "below")     # buried soil logger
  expect_identical(rd("HMP155A")$sign_class, "above")     # air probe
  expect_identical(rd("TRIME-PICO32")$sign_class, "below")# soil-moisture probe
  expect_identical(rd("Vantage Pro2")$sign_class, "above")# weather station
})

test_that("only TMS carries a calibrated envelope; everyone else defers", {
  expect_equal(rd("TMS4")$envelope, c(-100, 100))
  expect_true(all(is.na(rd("DS1922L")$envelope)))
  expect_true(all(is.na(rd("CR1000")$envelope)))
})

test_that("brand alone is enough to recognise a family", {
  expect_identical(rd(NA_character_, brand = "Onset")$family, "HOBO")
  expect_identical(rd(NA_character_, brand = "Decagon")$family, "METER")
})
