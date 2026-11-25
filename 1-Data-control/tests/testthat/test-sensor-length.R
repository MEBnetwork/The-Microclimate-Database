# SENSOR_LENGTH validation, and the device-recognition lookup behind it.
#
# LOGGER_BRAND and LOGGER_TYPE are free text, and the same TMS-4 is written many
# ways (e.g., "TMS4", "TMS-4", "Standard TMS unit", a bare "4"). So the lookup
# resolves the device through recognise_device() rather than an exact
# (LOGGER_BRAND, LOGGER_TYPE, measurement) string match, which would let every
# row with another spelling skip the check. Most of these tests pin that down
# with spellings that submitters use.

mk <- function(brand = "TOMST", type = "TMS4", meas = "SOIL_MOISTURE",
               len = 15) {
  n <- max(length(brand), length(type), length(meas), length(len))
  data.frame(
    RAW_DATA_IDENTIFIER      = paste0("R", seq_len(n)),
    LOGGER_BRAND             = rep_len(brand, n),
    LOGGER_TYPE              = rep_len(type, n),
    MICROCLIMATE_MEASUREMENT = rep_len(meas, n),
    SENSOR_LENGTH            = rep_len(len, n),
    stringsAsFactors = FALSE)
}

codes <- function(df) validate_sensor_length(df)$per_row$flag_code

write_lookup <- function(lines) {
  p <- tempfile(fileext = ".csv")
  writeLines(lines, p)
  p
}


test_that("every real-corpus spelling of a TMS-4 now reaches the lookup", {
  # These are spellings of the TMS-4 that submitters use. With an exact
  # TOMST/TMS4 key, every one of these but the first would skip the range check,
  # so a 30 cm moisture probe would go unflagged.
  spellings <- c("TMS4", "TMS-4", "TMS-4 Standard", "Standard TMS unit",
                 "4", "TMS12", "TMS25", " TMS4 ")
  for (s in spellings) {
    expect_identical(codes(mk(type = s, len = 30)),
                     "SENSOR_LENGTH_OUT_OF_RANGE", info = s)
  }
})

test_that("other TMS models do NOT inherit the TMS-4 probe range", {
  # Keying on model rather than family is what keeps this true. A TMS-1 / TMS-2
  # / TMS-3 / TMS-4-Extreme probe geometry has never been confirmed, so these
  # models get no finding from the lookup, like any device it does not know.
  # TMS4 Long and Buriable TMS are here too: they are physically different
  # arrangements, and their probe is unconfirmed.
  for (s in c("TMS1", "TMS2", "TMS3", "TMS4-Extreme",
              "TMS4 Long", "TMS4 Large", "Buriable TMS")) {
    expect_identical(codes(mk(type = s, len = 30)), character(0), info = s)
  }
  expect_identical(mebr:::recognise_device("TOMST", "TMS4 Long")$model,
                   "TMS-4-Long")
  expect_identical(mebr:::recognise_device("TOMST", "Buriable TMS")$model,
                   "TMS-4-Buriable")
  # ... but a plain unqualified TMS still reads as the current product.
  expect_identical(mebr:::recognise_device("TOMST", "Standard TMS unit")$model,
                   "TMS-4")
  # TMS-2 in particular must not fold onto TMS-4: this validator keys on the
  # model, so a TMS-2 would otherwise be judged against the TMS-4's probe range.
  expect_identical(mebr:::recognise_device("TOMST", "TMS2")$model, "TMS-2")
  # ... while a serial dumped into LOGGER_TYPE still folds, on purpose.
  expect_identical(mebr:::recognise_device("TOMST", "TMS12")$model, "TMS-4")
})

test_that("the TMS-NB is checked, as its own entry rather than by inheritance", {
  # The NB is dimensionally identical to the TMS-4, but it gets its own CSV
  # rows, so this must not start passing merely because someone widened the
  # TMS-4 entry to the whole family.
  for (s in c("TMS-NB", "TMSNB", "TOMST TMS-NB")) {
    expect_identical(codes(mk(type = s, len = 30)),
                     "SENSOR_LENGTH_OUT_OF_RANGE", info = s)
  }
  expect_identical(codes(mk(type = "TMS-NB", len = 15)), character(0))
  expect_identical(codes(mk(type = "TMS-NB", meas = "TEMPERATURE", len = 15)),
                   "SENSOR_LENGTH_UNEXPECTED")
  # It is a distinct key, not the TMS-4 one.
  d <- mebr:::recognise_device("TOMST", "TMS-NB")
  expect_identical(d$model, "TMS-NB")
  f <- validate_sensor_length(mk(type = "TMS-NB", len = 30))$flags
  expect_true(grepl("TOMST TMS-NB", f$description[1], fixed = TRUE))
})

test_that("an unrecognised device is skipped, exactly as before", {
  expect_identical(codes(mk(brand = "Acme", type = "Widget", len = 30)),
                   character(0))
  expect_identical(codes(mk(brand = NA_character_, type = NA_character_,
                            len = 30)), character(0))
})

test_that("a row with only ONE of brand / type still resolves", {
  # An exact (brand, type, measurement) key would need both to be non-empty, so
  # these rows would never reach the check.
  expect_identical(codes(mk(brand = NA_character_, type = "TMS4", len = 30)),
                   "SENSOR_LENGTH_OUT_OF_RANGE")
  expect_identical(codes(mk(brand = "TOMST", type = "", len = 30)),
                   "SENSOR_LENGTH_OUT_OF_RANGE")
})

test_that("zero or negative length is caught on ANY device, recognised or not", {
  expect_identical(codes(mk(len = -30)), "SENSOR_LENGTH_INVALID_VALUE")
  expect_identical(codes(mk(len = 0)),   "SENSOR_LENGTH_INVALID_VALUE")
  expect_identical(codes(mk(brand = "Acme", type = "Widget", len = -30)),
                   "SENSOR_LENGTH_INVALID_VALUE")
})

test_that("an invalid value pre-empts the lookup checks on that row", {
  # -30 on a point sensor would otherwise ALSO be UNEXPECTED; one complaint
  # about an unusable value is enough.
  expect_identical(codes(mk(meas = "TEMPERATURE", len = -30)),
                   "SENSOR_LENGTH_INVALID_VALUE")
})

test_that("spanning and point classes behave as the CSV declares", {
  expect_identical(codes(mk(len = 15)), character(0))
  expect_identical(codes(mk(len = NA_real_)), "SENSOR_LENGTH_MISSING")
  expect_identical(codes(mk(meas = "TEMPERATURE", len = NA_real_)),
                   character(0))
  expect_identical(codes(mk(meas = "TEMPERATURE", len = 15)),
                   "SENSOR_LENGTH_UNEXPECTED")
})

test_that("the flag text names the RECOGNISED device, not the raw string", {
  f <- validate_sensor_length(mk(type = "Standard TMS unit", len = 30))$flags
  expect_identical(nrow(f), 1L)
  expect_true(grepl("TOMST TMS-4", f$description[1], fixed = TRUE))
  expect_identical(f$severity[1], "MAJOR")
})

test_that("a model-specific key is tried before the family-wide one", {
  d <- mebr:::recognise_device("TOMST", "TMS4")
  keys <- mebr:::.sl_row_keys(d, "SOIL_MOISTURE")
  expect_identical(length(keys), 2L)
  expect_true(grepl("TMS-4", keys[1], fixed = TRUE))   # model-specific
  expect_false(grepl("TMS-4", keys[2], fixed = TRUE))  # family-wide
})

test_that("a blank device_model makes an entry apply to the whole family", {
  p <- write_lookup(c(
    paste0("device_family,device_model,measurement,sensor_class,",
           "expected_length_cm_min,expected_length_cm_max,device_label"),
    "TMS,,SOIL_MOISTURE,spanning,1,2,Any TOMST TMS"))
  on.exit(unlink(p), add = TRUE)
  lk <- mebr:::.load_sensor_length_lookup(p)
  expect_identical(length(lk), 1L)
  # Every TMS model reaches it, including the ones the bundled table excludes.
  for (t in c("TMS1", "TMS3", "TMS4", "TMS4-Extreme")) {
    d <- mebr:::recognise_device("TOMST", t)
    expect_true(any(mebr:::.sl_row_keys(d, "SOIL_MOISTURE") %in% names(lk)),
                info = t)
  }
})

test_that("an explicit path bypasses the session cache", {
  # The cache is keyed on nothing, so it is used only for the bundled table, and
  # an explicit path is always read from disk. Otherwise a warm cache would
  # serve the bundled table in response to a request for a different file.
  invisible(mebr:::.load_sensor_length_lookup())        # warm the cache
  p <- write_lookup(c("device_family,device_model,measurement,sensor_class",
                      "TMS,TMS-4,SNOW_DEPTH,point"))
  on.exit(unlink(p), add = TRUE)
  lk <- mebr:::.load_sensor_length_lookup(p)
  expect_identical(length(lk), 1L)
  # ... and it must not have clobbered the cached bundled table.
  expect_gte(length(mebr:::.load_sensor_length_lookup()), 2L)
})

test_that("the loader rejects a malformed or pre-conversion CSV", {
  old <- write_lookup(c("logger_brand,logger_type,measurement,sensor_class",
                        "TOMST,TMS4,SOIL_MOISTURE,spanning"))
  expect_error(mebr:::.load_sensor_length_lookup(old), "old format")

  dup <- write_lookup(c("device_family,device_model,measurement,sensor_class",
                        "TMS,TMS-4,SOIL_MOISTURE,spanning",
                        "TMS,TMS-4,SOIL_MOISTURE,point"))
  expect_error(mebr:::.load_sensor_length_lookup(dup), "duplicate lookup key")

  bad <- write_lookup(c("device_family,device_model,measurement,sensor_class",
                        "TMS,TMS-4,SOIL_MOISTURE,banana"))
  expect_error(mebr:::.load_sensor_length_lookup(bad), "spanning")

  blank <- write_lookup(c("device_family,device_model,measurement,sensor_class",
                          ",TMS-4,SOIL_MOISTURE,spanning"))
  expect_error(mebr:::.load_sensor_length_lookup(blank), "non-empty")

  on.exit(unlink(c(old, dup, bad, blank)), add = TRUE)
})

test_that(".sl_resolve_devices returns one profile per row and reuses pairs", {
  b <- c("TOMST", "TOMST", "Acme")
  t <- c("TMS4",  "TMS4",  "Widget")
  # Count the real calls: identical return values alone would not prove the
  # deduplication is there, and it is the whole point of the helper on a sheet
  # that repeats one logger across thousands of rows.
  n <- 0L
  real <- mebr:::recognise_device
  testthat::local_mocked_bindings(
    recognise_device = function(brand = NA_character_, type = NA_character_) {
      n <<- n + 1L
      real(brand, type)
    },
    .package = "mebr")
  p <- mebr:::.sl_resolve_devices(b, t)
  expect_identical(n, 2L)                 # two distinct pairs, two calls
  expect_identical(length(p), 3L)
  expect_identical(p[[1]]$model, "TMS-4")
  expect_identical(p[[1]], p[[2]])
  expect_false(isTRUE(p[[3]]$recognised))
})

test_that("a model entry wins, and a family-wide entry still applies", {
  # Exercises the precedence loop and the family-wide fallback THROUGH
  # validate_sensor_length. Checking the key vector alone leaves both
  # deletable with the suite green.
  cache <- mebr:::.validate_sensor_length_env
  old   <- cache$lookup
  p <- write_lookup(c(
    paste0("device_family,device_model,measurement,sensor_class,",
           "expected_length_cm_min,expected_length_cm_max,device_label"),
    "TMS,,SOIL_MOISTURE,spanning,1,2,Any TOMST TMS",
    "TMS,TMS-4,SOIL_MOISTURE,spanning,12,16,TOMST TMS-4"))
  on.exit({ cache$lookup <- old; unlink(p) }, add = TRUE)
  cache$lookup <- mebr:::.load_sensor_length_lookup(p)

  # A TMS-4 takes the MODEL row [12,16], not the family row [1,2].
  expect_identical(codes(mk(type = "TMS4", len = 15)), character(0))
  expect_identical(codes(mk(type = "TMS4", len = 1.5)),
                   "SENSOR_LENGTH_OUT_OF_RANGE")
  # A TMS-3 has no model row, so it falls back to the family row [1,2].
  expect_identical(codes(mk(type = "TMS3", len = 1.5)), character(0))
  expect_identical(codes(mk(type = "TMS3", len = 15)),
                   "SENSOR_LENGTH_OUT_OF_RANGE")
  f <- validate_sensor_length(mk(type = "TMS3", len = 15))$flags
  expect_true(grepl("Any TOMST TMS", f$description[1], fixed = TRUE))
})

test_that("an aggregated flag names every device in the group", {
  # Flags aggregate per CODE, so one group can span models now that the table
  # has more than one. Attributing them all to the first row's device would
  # name hardware the other rows never claimed.
  df <- mk(type = c("TMS4", "TMS-NB"), meas = "SOIL_MOISTURE", len = c(30, 30))
  f  <- validate_sensor_length(df)$flags
  expect_identical(nrow(f), 1L)
  expect_true(grepl("TOMST TMS-4",  f$description[1], fixed = TRUE))
  expect_true(grepl("TOMST TMS-NB", f$description[1], fixed = TRUE))
  # A single-device group reads exactly as it did before.
  f1 <- validate_sensor_length(mk(type = "TMS4", len = 30))$flags
  expect_true(grepl("TOMST TMS-4 + SOIL_MOISTURE.", f1$description[1],
                    fixed = TRUE))
})

test_that("the bundled lookup still keys on the recognised TMS-4 device", {
  # Guard: if someone edits the CSV back to brand/type spellings, or renames
  # a family, this catches it before a whole run silently stops checking.
  lk <- mebr:::.load_sensor_length_lookup()
  d  <- mebr:::recognise_device("TOMST", "TMS4")
  for (m in c("SOIL_MOISTURE", "TEMPERATURE")) {
    expect_true(any(mebr:::.sl_row_keys(d, m) %in% names(lk)), info = m)
  }
})

test_that("mixed rows are each judged on their own device", {
  df <- mk(brand = c("TOMST", "TOMST", "Acme"),
           type  = c("TMS-4", "TMS1",  "Widget"),
           meas  = "SOIL_MOISTURE",
           len   = c(30, 30, 30))
  pr <- validate_sensor_length(df)$per_row
  expect_identical(nrow(pr), 1L)          # only the TMS-4 row is checkable
  expect_identical(pr$row, 1L)
  expect_identical(pr$flag_code, "SENSOR_LENGTH_OUT_OF_RANGE")
})

test_that("the PDF's advice for an invalid length matches the glossary's", {
  # Two copies of this sentence exist: the glossary entry (the app's Findings
  # tab and the glossary export) and the suggestion the validator writes
  # into the PDF report and review workbook. This keeps them identical, and
  # keeps the runtime copy from saying "the physical length of the sensor" - not
  # what this column holds, which is the vertical span the measurement covers.
  grp <- list(list(severity = "MAJOR", rdi = "R1", device_label = "TMS4",
                   measurement = "SOIL_MOISTURE", value = 0))
  runtime <- mebr:::.sl_build_summary_flag("SENSOR_LENGTH_INVALID_VALUE", grp)$suggestion
  expect_identical(runtime,
                   mebr:::.FLAG_GLOSSARY[["SENSOR_LENGTH_INVALID_VALUE"]]$suggestion)
  expect_false(grepl("physical length", runtime, fixed = TRUE))
})
