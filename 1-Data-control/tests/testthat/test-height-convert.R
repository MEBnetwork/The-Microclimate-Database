# The submitter-confirmed sensor-height unit conversion (.apply_sensor_height_convert,
# run_pipeline.R). Applied after clean, before validate, so the corrected value
# flows through detection, validation, assembly and export. The bands match
# detect_height_confirmations exactly.

mk_state <- function(md) list(norm = list(DS = list(Metadata = md)))

test_that("mm and m bands convert to cm; in-range values are left alone", {
  md <- data.frame(RAW_DATA_IDENTIFIER = paste0("R", 1:4),
    SENSOR_HEIGHT = c("2980", "0.15", "15", "-1200"), stringsAsFactors = FALSE)
  out <- mebr:::.apply_sensor_height_convert(mk_state(md), c("unit_mm", "unit_m"))
  h <- suppressWarnings(as.numeric(out$norm$DS$Metadata$SENSOR_HEIGHT))
  expect_equal(h, c(298, 15, 15, -120))   # /10, x100, unchanged, /10
})

test_that("only the requested band converts", {
  md <- data.frame(RAW_DATA_IDENTIFIER = c("R1", "R2"),
    SENSOR_HEIGHT = c("2980", "0.15"), stringsAsFactors = FALSE)
  h <- suppressWarnings(as.numeric(
    mebr:::.apply_sensor_height_convert(mk_state(md), "unit_mm")$norm$DS$Metadata$SENSOR_HEIGHT))
  expect_equal(h[1], 298)     # mm converted
  expect_equal(h[2], 0.15)    # metre-band value untouched
})

test_that("the blanket all_m / all_mm cases convert EVERY height", {
  # The unit question's "metres"/"millimetres" answer: a value like 2 (meaning 2 m)
  # is not out of band, so only the blanket case catches it.
  md <- data.frame(RAW_DATA_IDENTIFIER = paste0("R", 1:3),
    SENSOR_HEIGHT = c("2", "15", "30"), stringsAsFactors = FALSE)
  m <- suppressWarnings(as.numeric(
    mebr:::.apply_sensor_height_convert(mk_state(md), "all_m")$norm$DS$Metadata$SENSOR_HEIGHT))
  expect_equal(m, c(200, 1500, 3000))    # every value x100
  mm <- suppressWarnings(as.numeric(
    mebr:::.apply_sensor_height_convert(mk_state(md), "all_mm")$norm$DS$Metadata$SENSOR_HEIGHT))
  expect_equal(mm, c(0.2, 1.5, 3))       # every value /10
})

test_that("empty or unknown cases are a no-op", {
  md <- data.frame(RAW_DATA_IDENTIFIER = "R1", SENSOR_HEIGHT = "2980",
                   stringsAsFactors = FALSE)
  expect_identical(
    mebr:::.apply_sensor_height_convert(mk_state(md), character(0))$norm$DS$Metadata$SENSOR_HEIGHT,
    "2980")
  expect_identical(
    mebr:::.apply_sensor_height_convert(mk_state(md), "bogus")$norm$DS$Metadata$SENSOR_HEIGHT,
    "2980")
})

test_that("converting clears the very finding that prompted it", {
  md <- data.frame(RAW_DATA_IDENTIFIER = c("R1", "R2"),
    MICROCLIMATE_MEASUREMENT = "TEMPERATURE",
    SENSOR_HEIGHT = c("2980", "1500"), LOGGER_TYPE = "TMS4",
    LOGGER_BRAND = NA_character_, stringsAsFactors = FALSE)
  before <- mebr:::detect_height_confirmations(md)
  expect_true("unit_mm" %in% vapply(before, `[[`, "", "case"))
  out <- mebr:::.apply_sensor_height_convert(mk_state(md), "unit_mm")
  after <- mebr:::detect_height_confirmations(out$norm$DS$Metadata)
  expect_length(after, 0L)   # 2980->298, 1500->150, both now in range
})

test_that("mdb_config carries sensor_height_convert", {
  cfg <- mebr::mdb_config(data_dir = tempdir(), output_dir = tempdir(),
                          sensor_height_convert = "unit_mm")
  expect_identical(cfg$sensor_height_convert, "unit_mm")
  expect_null(mebr::mdb_config(data_dir = tempdir(), output_dir = tempdir())$sensor_height_convert)
})
