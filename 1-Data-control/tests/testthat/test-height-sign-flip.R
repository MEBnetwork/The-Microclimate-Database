# The in-app sign fix for a sensor recorded on the wrong side of the surface.
#
# A soil moisture sensor is often recorded above ground, e.g., +7.5, which is
# exactly SENSOR_LENGTH/2 with the minus sign lost. The card offers to move such
# a height to the other side of the surface in the app. This changes submitted
# data, so most of what follows is about what it must not do.

mk <- function(meas = "SOIL_MOISTURE", h = 7.5, extra = NULL) {
  d <- data.frame(
    RAW_DATA_IDENTIFIER      = paste0("R", seq_along(h)),
    MICROCLIMATE_MEASUREMENT = rep_len(meas, length(h)),
    SENSOR_HEIGHT            = h,
    stringsAsFactors = FALSE)
  if (!is.null(extra)) for (nm in names(extra)) d[[nm]] <- extra[[nm]]
  d
}
st <- function(md) list(norm = list(DS = list(Metadata = md)))
heights <- function(s) suppressWarnings(as.numeric(s$norm$DS$Metadata$SENSOR_HEIGHT))


test_that("a wrong-sign height is flipped, magnitude untouched", {
  out <- mebr:::.apply_sensor_height_convert(st(mk(h = c(7.5, 12, 6))), "sign_flip")
  expect_identical(heights(out), c(-7.5, -12, -6))
})

test_that("only the contradicting rows move", {
  # A soil moisture sensor at -8 is already right, and an air measurement at +200
  # is right too. Neither may be touched by a fix aimed at someone else's row.
  md <- mk(meas = c("SOIL_MOISTURE", "SOIL_MOISTURE", "RELATIVE_HUMIDITY"),
           h    = c(7.5,             -8,              200))
  out <- mebr:::.apply_sensor_height_convert(st(md), "sign_flip")
  expect_identical(heights(out), c(-7.5, -8, 200))
})

test_that("a sensor at the surface is never moved", {
  # 0 is valid on either side, so it is not part of the flagged set and a fix
  # must not invent a side for it.
  out <- mebr:::.apply_sensor_height_convert(st(mk(h = c(0, 7.5))), "sign_flip")
  expect_identical(heights(out), c(0, -7.5))
})

test_that("a measurement with no expected side is left alone", {
  # TEMPERATURE is domain "any": it is measured on both sides of the surface, so
  # nothing about its height contradicts it.
  out <- mebr:::.apply_sensor_height_convert(st(mk(meas = "TEMPERATURE", h = 15)),
                                             "sign_flip")
  expect_identical(heights(out), 15)
})

test_that("the flip is a no-op without the token, and without the measurement column", {
  expect_identical(heights(mebr:::.apply_sensor_height_convert(st(mk()), character(0))),
                   7.5)
  # unit_m converts only values under 1 cm, so 7.5 is outside its band and
  # nothing happens; 0.075 is inside it and converts without moving the sign.
  expect_identical(heights(mebr:::.apply_sensor_height_convert(st(mk()), "unit_m")),
                   7.5)
  expect_equal(heights(mebr:::.apply_sensor_height_convert(st(mk(h = 0.075)),
                                                           "unit_m")), 7.5)
  md <- mk(); md$MICROCLIMATE_MEASUREMENT <- NULL
  expect_identical(heights(mebr:::.apply_sensor_height_convert(st(md), "sign_flip")),
                   7.5)
})

test_that("a unit convert and a sign flip in one Apply compose correctly", {
  # THE BUG THIS GUARDS: the flip must read the value the unit convert just
  # wrote, not the one captured before it. Negating the pre-conversion number
  # would silently undo the conversion.
  # 15000 mm -> 1500 cm, then the sign moves: -1500, NOT -15000.
  md <- mk(h = 15000)
  out <- mebr:::.apply_sensor_height_convert(st(md), c("unit_mm", "sign_flip"))
  expect_identical(heights(out), -1500)
})

test_that("a blanket unit answer composes with a flip the same way", {
  # 0.075 m -> 7.5 cm, then -7.5.
  out <- mebr:::.apply_sensor_height_convert(st(mk(h = 0.075)),
                                             c("all_m", "sign_flip"))
  expect_equal(heights(out), -7.5)
})

test_that("the transformation log records it as a flip, not a unit conversion", {
  expect_true("sensor_height_sign_flip" %in% mebr:::.STAGE_VOCABULARY)
  expect_true("flip_sign" %in% mebr:::.KIND_VOCABULARY)
  # The stage needs a plain label, or the report and the review workbook show a
  # raw token to the submitter.
  expect_true(nzchar(mebr:::plain_stage_label("sensor_height_sign_flip")))
  expect_false(identical(mebr:::plain_stage_label("sensor_height_sign_flip"),
                         "sensor_height_sign_flip"))
})


# ---- the app side ------------------------------------------------------------

test_that("a ticked sign card contributes the sign_flip token", {
  hd <- list(list(case = "sign"), list(case = "unit_mm"), list(case = "range"))
  expect_identical(mebr:::.app_height_convert_cases(hd, c(TRUE, FALSE, FALSE)),
                   "sign_flip")
  # The heights that look like millimetres have no card, so a tick at their
  # position adds nothing: only the unit question converts.
  expect_identical(mebr:::.app_height_convert_cases(hd, c(TRUE, TRUE, FALSE)),
                   "sign_flip")
  # A range card offers no fix, so a tick on it stages nothing.
  expect_identical(mebr:::.app_height_convert_cases(hd, c(FALSE, FALSE, TRUE)),
                   character(0))
})

test_that("the fix label shows the submitter's own value making the move", {
  expect_match(mebr:::.app_sign_flip_label(list(values = c(7.5, 12))),
               "+7.5 becomes -7.5", fixed = TRUE)
  expect_match(mebr:::.app_sign_flip_label(list(values = c(7.5, 12))),
               "below the surface", fixed = TRUE)
  # An above-ground measurement recorded below reads the other way round.
  expect_match(mebr:::.app_sign_flip_label(list(values = -30)),
               "above the surface", fixed = TRUE)
  # No values is still a sensible sentence rather than an error.
  expect_true(nzchar(mebr:::.app_sign_flip_label(list())))
})

test_that("a blanket unit answer does not swallow a ticked sign flip", {
  # The blanket answer supersedes per-card UNIT converts, because they cover the
  # same values. A flip is orthogonal: it moves a value across the surface
  # without rescaling it, so it has to survive.
  hd <- list(list(case = "sign"), list(case = "unit_mm"))
  picked <- mebr:::.app_height_convert_cases(hd, c(TRUE, TRUE))
  blanket <- mebr:::.app_height_unit_convert("metres")
  conv <- if (length(blanket)) c(blanket, intersect(picked, "sign_flip")) else picked
  expect_true("sign_flip" %in% conv)
  expect_true("all_m" %in% conv)
  expect_false("unit_mm" %in% conv)     # superseded, as before
})

test_that("the provenance record calls it a move, not a conversion", {
  # Section 6 of the PDF report records what the submitter confirmed in the app,
  # and can be used to settle a dispute. A flip filed under "convert to
  # centimetres" would misdescribe what the submitter agreed to, and its stage
  # token has to match the transformation log or the report cannot resolve it as
  # Applied.
  rv <- list(sheet_detections = list(), height_detections = list(),
             verdicts = list(DS = "PASS"), flags = NULL, meta_preview = NULL,
             sensor_height_convert = "sign_flip", sheet_reclassify = NULL,
             sheet_drop = NULL, decimal_restore = FALSE)
  out <- mebr:::.app_submitter_confirmations(
    rv, get = function(id) NULL, geo_case = NULL, apply_swap = FALSE,
    sensor_height_convert = "sign_flip")
  rec <- Filter(function(x) identical(x$stage, "sensor_height_sign_flip"), out)
  expect_identical(length(rec), 1L)
  expect_identical(rec[[1]]$class, "changed_on_request")
  expect_match(rec[[1]]$asked, "magnitude unchanged", fixed = TRUE)
  expect_match(rec[[1]]$answer, "Yes, move them", fixed = TRUE)
  # ... and nothing in the record calls it a unit conversion.
  expect_false(any(grepl("centimetres",
                         vapply(out, function(x) x$asked, character(1)),
                         fixed = TRUE)))
})
