# SENSOR_SHIELDING answers that are present but say nothing.
#
# The column is YES/NO and CRITICAL. An empty cell already defaults to NO for
# anything but an above-ground temperature or humidity sensor, because a buried
# sensor, or one a shield does not affect, has no radiation shield to declare.
# Some submitters write the same thing in words instead of leaving it blank
# ("NA, sensor underground", "PLACED IN A SOIL"), or paste the measurement name
# in by mistake. On the same rows, such a value is set to NO as well
# (.ss_makes_no_claim). Otherwise, it would read as a vocabulary violation and
# block the submission over a question the sensor's own depth already settles.
#
# The risk this carries is the opposite mistake: sweeping up an answer that DOES
# describe a shield. Most of what follows is about that.

sch <- function() {
  skip_if_not_installed("readxl")
  p <- system.file("extdata", "columns_v3.xlsx", package = "mebr")
  skip_if(!nzchar(p) || !file.exists(p), "schema not installed")
  parse_schema(p)
}

# One METADATA sheet, run through the sentinel pass then the defaulter, exactly
# as phase_clean orders them.
shield <- function(vals, meas = "TEMPERATURE", height = -10, schema = NULL) {
  n <- max(length(vals), length(meas), length(height))
  meta <- data.frame(
    RAW_DATA_IDENTIFIER      = paste0("R", seq_len(n)),
    SENSOR_SHIELDING         = rep_len(vals, n),
    MICROCLIMATE_MEASUREMENT = rep_len(meas, n),
    SENSOR_HEIGHT            = rep_len(height, n),
    stringsAsFactors = FALSE)
  meta <- mebr:::normalise_na_sentinels_one(meta, "DS", "Metadata")
  out <- suppressMessages(mebr:::default_sensor_shielding_batch(
    list(DS = list(Metadata = meta)), schema))
  out$DS$Metadata$SENSOR_SHIELDING
}


test_that("wording that only says the sensor is buried becomes NO", {
  expect_identical(shield("NA, sensor underground"), "NO")
  expect_identical(shield("PLACED IN A SOIL"), "NO")
  expect_identical(shield("placed in a soil"), "NO")
  expect_identical(shield("buried"), "NO")
})

test_that("a value copied from the measurement column becomes NO", {
  # A value that is one of the MICROCLIMATE_MEASUREMENT values in the schema
  # (e.g., SOIL_MOISTURE) is taken as copied from the measurement column by
  # mistake. Like an empty cell, it becomes NO, but only for a sensor a shield
  # does not apply to. The values are read from the schema, so the code keeps no
  # list of measurement names of its own.
  s <- sch()
  expect_identical(shield("SOIL_MOISTURE", meas = "SOIL MOISTURE", schema = s), "NO")
  expect_identical(shield("TEMPERATURE", schema = s), "NO")
  # ... and without the schema that half of the test simply does not fire.
  expect_identical(shield("SOIL_MOISTURE", meas = "SOIL MOISTURE"), "SOIL_MOISTURE")
})

test_that("an answer that DOES describe a shield is never swept up", {
  # THE RISK THIS GUARDS. Both of these are real shielding and belong in
  # SENSOR_SHIELDING_TYPE; recording them as NO would be a false statement about
  # the deployment.
  s <- sch()
  expect_identical(shield("UNDER SHRUB", schema = s), "UNDER SHRUB")
  expect_identical(shield("WRAPPED_IN_PARAFILM", height = -3, schema = s),
                   "WRAPPED_IN_PARAFILM")
  # An ambiguous fragment is left alone too: "NOT" is probably "not shielded"
  # but the file carries no height to corroborate it.
  expect_identical(shield("NOT", height = NA, schema = s), "NOT")
})

test_that("YES and NO are untouched, whatever the depth", {
  expect_identical(shield("YES"), "YES")
  expect_identical(shield("NO"), "NO")
  expect_identical(shield("YES", height = 200), "YES")
})

test_that("an above-ground temperature sensor is still asked the question", {
  # The default leaves these sensors' cells empty because shielding matters
  # there, so a value in words must not be set to NO for them either.
  expect_identical(shield("NA, sensor underground", meas = "TEMPERATURE",
                          height = 200), "NA, sensor underground")
  expect_identical(shield("PLACED IN A SOIL", meas = "Air temperature",
                          height = 150), "PLACED IN A SOIL")
  # A sensor above ground that measures neither temperature nor humidity is not
  # asked, so it does default.
  expect_identical(shield("NA, sensor underground", meas = "MEAN WIND SPEED",
                          height = 282), "NO")
})

test_that("only the contradicting rows move", {
  vals <- c("PLACED IN A SOIL", "YES", "UNDER SHRUB", "NO")
  expect_identical(shield(vals, height = -10), c("NO", "YES", "UNDER SHRUB", "NO"))
})

test_that("the rewrite is idempotent", {
  # Re-running a cleaned submission must not produce a second record. After the
  # first pass the value is "NO", which is neither empty nor no-claim.
  once  <- shield("PLACED IN A SOIL")
  twice <- shield(once)
  expect_identical(once, twice)
})

test_that("the log names the wording that was replaced", {
  mebr:::start_transformations("DS")
  invisible(shield(c("PLACED IN A SOIL", NA), height = -10))
  tx <- mebr:::get_transformations("DS")
  skip_if(is.null(tx) || !nrow(tx), "transformation log not active")
  sub <- tx[tx$column == "SENSOR_SHIELDING", ]
  # The blank row and the worded row are recorded separately, so a curator can
  # see which cells held something and what it said.
  expect_true("(empty)" %in% sub$original)
  expect_true("PLACED IN A SOIL" %in% sub$original)
  expect_true(all(sub$canonical == "NO"))
})
