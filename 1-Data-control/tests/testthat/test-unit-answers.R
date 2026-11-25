# Writing a submitter's confirmed unit into METADATA (.apply_unit_answers).
#
# The answer is keyed by the same grouping the question was asked in, and the
# group is re-derived at apply time rather than carried over, so the rows written
# are the rows still in that state. A submitter who fixed half of them in the
# workbook between question and answer should not have the other half overwritten
# on a stale list.

mk <- function(meas, unit) {
  md <- data.frame(RAW_DATA_IDENTIFIER = paste0("R", seq_along(meas)),
                   MICROCLIMATE_MEASUREMENT = meas, UNIT = unit,
                   stringsAsFactors = FALSE)
  list(norm = list(DS = list(Metadata = md)))
}
units_of <- function(st) st$norm$DS$Metadata$UNIT
apply_answers <- function(st, answers) mebr:::.apply_unit_answers(st, answers)

reset_log <- function() {
  if (is.environment(.transform_env)) .transform_env$records <- list()
}
log_rows <- function() sum(vapply(.transform_env$records, length, integer(1)))


test_that("a blank unit is filled in, and only where it was blank", {
  reset_log()
  st <- mk(rep("SOIL_MOISTURE", 3), c(NA_character_, "%", ""))
  out <- apply_answers(st, c("SOIL_MOISTURE|blank" = "Count"))
  expect_identical(units_of(out), c("Count", "%", "Count"))
  expect_identical(log_rows(), 1L)
})

test_that("a contradicting unit is replaced, and a good one is left alone", {
  st <- mk(rep("SOIL_MOISTURE", 3), c("CELSIUS", "%", "CELSIUS"))
  out <- apply_answers(st, c("SOIL_MOISTURE|contradiction" = "Count"))
  expect_identical(units_of(out), c("Count", "%", "Count"))
})

test_that("two measurements are answered independently", {
  # A submission can need more than one unit question, so the answers must not
  # spill across measurements.
  st <- mk(c("SOIL_MOISTURE", "TEMPERATURE"), c(NA_character_, NA_character_))
  out <- apply_answers(st, c("SOIL_MOISTURE|blank" = "Count",
                             "TEMPERATURE|blank"   = "CELSIUS"))
  expect_identical(units_of(out), c("Count", "CELSIUS"))
})

test_that("one measurement answered in both states writes each group separately", {
  # Some soil-moisture sensors have a blank unit and others are in Celsius, so
  # the same measurement gets two unit questions (one for the blank units, one
  # for the unit that contradicts the measurement). Answering one must not touch
  # the other.
  st <- mk(rep("SOIL_MOISTURE", 3), c(NA_character_, "CELSIUS", "%"))
  out <- apply_answers(st, c("SOIL_MOISTURE|blank" = "m3/m3"))
  expect_identical(units_of(out), c("m3/m3", "CELSIUS", "%"))
  out2 <- apply_answers(out, c("SOIL_MOISTURE|contradiction" = "Count"))
  expect_identical(units_of(out2), c("m3/m3", "Count", "%"))
})

test_that("\"I don't know\" writes nothing", {
  # It is a real answer in the app, and it means the submission cannot be
  # published rather than that some default should be invented.
  st <- mk("SOIL_MOISTURE", NA_character_)
  for (a in list("unknown", "UNKNOWN", "", NA_character_)) {
    out <- apply_answers(st, stats::setNames(a, "SOIL_MOISTURE|blank"))
    expect_true(is.na(units_of(out)) || !nzchar(units_of(out)))
  }
})

test_that("an answer for a group that no longer exists is a no-op", {
  # The submitter fixed it in the workbook between the question and the answer.
  st <- mk("SOIL_MOISTURE", "%")
  out <- apply_answers(st, c("SOIL_MOISTURE|blank" = "Count"))
  expect_identical(units_of(out), "%")
})

test_that("a missing UNIT column is created rather than skipped", {
  md <- data.frame(RAW_DATA_IDENTIFIER = "R1",
                   MICROCLIMATE_MEASUREMENT = "SOIL_MOISTURE",
                   stringsAsFactors = FALSE)
  st <- list(norm = list(DS = list(Metadata = md)))
  out <- apply_answers(st, c("SOIL_MOISTURE|blank" = "Count"))
  expect_identical(out$norm$DS$Metadata$UNIT, "Count")
})

test_that("the change is recorded, with what it was and what it became", {
  reset_log()
  st <- mk(rep("SOIL_MOISTURE", 2), c("CELSIUS", "CELSIUS"))
  apply_answers(st, c("SOIL_MOISTURE|contradiction" = "Count"))
  recs <- .transform_env$records[["DS"]]
  expect_identical(length(recs), 1L)
  r <- recs[[1]]
  expect_identical(r$stage, "unit_answer")
  expect_identical(r$column, "UNIT")
  expect_identical(r$canonical, "Count")
  expect_match(r$original, "CELSIUS")
  expect_identical(r$n_affected, 2L)
  expect_match(r$note, "confirmed by the submitter")
})

test_that("the raw measurement spelling is handled here too", {
  # Same reason as in detect_unit: the app can hand over sheets CLEAN has not
  # canonicalised, and keying on the raw spelling would write nothing at all.
  st <- mk("Soil moisture", NA_character_)
  out <- apply_answers(st, c("SOIL_MOISTURE|blank" = "Count"))
  expect_identical(units_of(out), "Count")
})

test_that("a unit answer does not force a re-clean but does bind a build", {
  # It is applied after clean, so a re-check can resume across a change in it;
  # a build cannot, because the build re-runs nothing.
  dir <- withr::local_tempdir()
  file.copy(test_path("fixtures", "ExamplePass.xlsx"), file.path(dir, "ExamplePass.xlsx"))
  out <- withr::local_tempdir()
  base <- mdb_config(dir, out, validate_only = TRUE)
  before <- mebr:::.mdb_resume_inputs(base)
  changed <- mdb_config(dir, out, validate_only = TRUE,
                        unit_answers = c("SOIL_MOISTURE|blank" = "Count"))
  expect_true(mebr:::.mdb_check_clean_inputs(before, changed))
  expect_error(mebr:::.mdb_check_run_inputs(before, changed),
               class = "mebr_cannot_resume")
})
