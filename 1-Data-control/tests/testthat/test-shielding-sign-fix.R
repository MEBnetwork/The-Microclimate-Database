# When the app's sign fix moves a sensor above ground, the shield check flags
# its missing shield answer (SENSOR_SHIELDING_MISSING). The sign fix is the
# app's offer to move a height on the wrong side of the surface for its
# measurement to the other side (e.g., a humidity sensor written at -15 cm,
# below ground as the file stands, moved to +15 cm). The submitter answers it
# after the cleaning step (CLEAN) has run.
#
# CLEAN's shielding default fills a blank SENSOR_SHIELDING with NO for a sensor
# a shield does not apply to. A temperature or humidity sensor whose height is
# missing or on the wrong side is left blank, because its height can still
# change. The default runs again in phase_validate (step 0b), once the height
# answers are in. A sensor moved above ground stays blank, so the shield check
# flags it. Otherwise, CLEAN would fill the blank with NO, and a sensor moved to
# +15 cm would sit above ground with a NO that nobody gave.

reset_log <- function() {
  if (is.environment(.transform_env)) .transform_env$records <- list()
}
shield_of <- function(nd) nd$X$Metadata$SENSOR_SHIELDING

test_that("clean leaves open the shield of a sensor the sign fix can move", {
  reset_log()
  md <- data.frame(
    RAW_DATA_IDENTIFIER = paste0("R", 1:6),
    MICROCLIMATE_MEASUREMENT = c("RELATIVE_HUMIDITY", "RELATIVE_HUMIDITY",
                                 "TEMPERATURE", "SOIL_MOISTURE", "TEMPERATURE",
                                 "RELATIVE_HUMIDITY"),
    SENSOR_HEIGHT = c(-15, 15, -5, 7.5, NA, -15),
    SENSOR_SHIELDING = c(NA, NA, NA, NA, NA, "YES"),
    stringsAsFactors = FALSE)
  expect_identical(mebr:::.mc_wrong_sign_rows(md$MICROCLIMATE_MEASUREMENT,
                                              md$SENSOR_HEIGHT),
                   c(TRUE, FALSE, FALSE, TRUE, FALSE, TRUE))
  nd <- list(X = list(Metadata = md))
  # CLEAN: the humidity sensor at -15 stays open (row 1), as does the
  # temperature sensor with no height (row 5); the one above ground is the
  # check's (row 2); a buried temperature sensor and a soil-moisture probe at
  # +7.5 (wrong side, but a shield never matters for it) get NO; an answer the
  # file gives is kept.
  cl <- default_sensor_shielding_batch(nd, defer_open_height = TRUE)
  expect_identical(shield_of(cl), c(NA, NA, "NO", "NO", NA, "YES"))
  # VALIDATE 0b with the sign left as it is: still below ground, so NO.
  expect_identical(shield_of(default_sensor_shielding_batch(cl)),
                   c("NO", NA, "NO", "NO", "NO", "YES"))
  # VALIDATE 0b after the sign fix moved it to +15: above ground, left blank
  # for the shield check, which names it.
  flipped <- cl
  flipped$X$Metadata$SENSOR_HEIGHT[c(1, 4)] <- c(15, -7.5)
  v <- default_sensor_shielding_batch(flipped)
  expect_identical(shield_of(v), c(NA, NA, "NO", "NO", "NO", "YES"))
  # (Row 6 answers YES and gives no SENSOR_SHIELDING_TYPE: its own finding since
  # 0.9.100, not this one.)
  pr <- validate_sensor_shielding(v$X$Metadata)$per_row
  expect_identical(pr$row[pr$flag_code == "SENSOR_SHIELDING_MISSING"], 1:2)
})

test_that("a shield answer that says 'underground' waits for the sign too", {
  # A file may write "NA, sensor underground" as the shield answer for a
  # humidity sensor below ground (e.g., at -5 or -10 cm). Like a blank, this
  # text waits for the submitter's answer on the sign card: CLEAN leaves it as
  # it is, and the second run of the shielding default in phase_validate (step
  # 0b) decides once that answer is in. If the sensor stays below ground, the
  # text makes no claim about a shield and is recorded as NO. If the sign fix
  # moves the sensor above ground, the text is no answer for an above-ground
  # sensor, so it is kept, and the schema check flags it as a value outside YES
  # and NO (SCHEMA_LEVELS_VIOLATION, a Critical), as it would for a file that
  # put the sensor above ground itself.
  md <- data.frame(RAW_DATA_IDENTIFIER = "R1", MICROCLIMATE_MEASUREMENT = "RELATIVE_HUMIDITY",
                   SENSOR_HEIGHT = -10, SENSOR_SHIELDING = "NA, sensor underground",
                   stringsAsFactors = FALSE)
  cl <- default_sensor_shielding_batch(list(X = list(Metadata = md)),
                                       defer_open_height = TRUE)
  expect_identical(shield_of(cl), "NA, sensor underground")
  expect_identical(shield_of(default_sensor_shielding_batch(cl)), "NO")
  flipped <- cl
  flipped$X$Metadata$SENSOR_HEIGHT <- 10
  expect_identical(shield_of(default_sensor_shielding_batch(flipped)),
                   "NA, sensor underground")
})

# ExamplePass (one TEMPERATURE sensor at 15 cm, shield YES) plus a humidity
# sensor on the same logger written at -15 cm, its shield left empty.
example_rh_below <- function(shield = NA_character_,
                             dir = withr::local_tempdir(.local_envir = parent.frame())) {
  skip_if_not_installed("openxlsx")
  fx <- test_path("fixtures", "ExamplePass.xlsx")
  ts_sheet <- "Raw time series data"
  meta <- as.data.frame(readxl::read_excel(fx, sheet = "Metadata"))
  ts <- as.data.frame(readxl::read_excel(fx, sheet = ts_sheet))
  wb <- openxlsx::loadWorkbook(fx)
  rows <- meta[c(1L, 1L), , drop = FALSE]
  rows$meta_id <- 1:2
  rows$Raw_data_identifier <- c(meta$Raw_data_identifier[1], "DemoPlot1_Humidity")
  rows$Sensor_code <- paste0(rows$Sensor_code, c("", "_RH"))
  rows$Microclimate_measurement <- c(meta$Microclimate_measurement[1], "RELATIVE_HUMIDITY")
  rows$Unit <- c(meta$Unit[1], "%")
  rows$Sensor_height <- c(15, -15)
  rows$Sensor_shielding <- c("YES", shield)
  openxlsx::deleteData(wb, "Metadata", cols = seq_len(ncol(meta)), rows = 2:10,
                       gridExpand = TRUE)
  openxlsx::writeData(wb, "Metadata", rows, startRow = 2L, colNames = FALSE)
  rh <- ts; rh$Raw_data_identifier <- "DemoPlot1_Humidity"
  vc <- setdiff(names(rh)[vapply(rh, is.numeric, logical(1))],
                c("Year", "Month", "Day", "Time"))
  for (v in vc) rh[[v]] <- 80
  openxlsx::deleteData(wb, ts_sheet, cols = 1:10, rows = 1:60, gridExpand = TRUE)
  openxlsx::writeData(wb, ts_sheet, rbind(ts, rh))
  phdr <- names(openxlsx::read.xlsx(wb, "People", rows = 1:2))
  openxlsx::writeData(wb, "People", "1-2", startCol = which(phdr == "meta_id"),
                      startRow = 2L, colNames = FALSE)
  openxlsx::saveWorkbook(wb, file.path(dir, "ExamplePass.xlsx"), overwrite = TRUE)
  dir
}
check <- function(dir, ...) suppressWarnings(suppressMessages(run_pipeline(
  mdb_config(dir, withr::local_tempdir(.local_envir = parent.frame()),
             validate_only = TRUE, reference_year = 2026L, ...))))
recheck <- function(st, dir, ...) suppressWarnings(suppressMessages(run_revalidate(
  st$state_after_clean,
  mdb_config(dir, withr::local_tempdir(.local_envir = parent.frame()),
             validate_only = TRUE, reference_year = 2026L, ...))))
rh_row <- function(st) {
  m <- st$norm$data$ExamplePass$Metadata
  r <- which(m[[find_col(m, "RAW_DATA_IDENTIFIER")]] == "DemoPlot1_Humidity")
  list(height = suppressWarnings(as.numeric(m[[find_col(m, "SENSOR_HEIGHT")]][r])),
       shield = as.character(m[[find_col(m, "SENSOR_SHIELDING")]][r]))
}
shield_flags <- function(st) {
  et <- build_error_table(st$batch_tr$report[["ExamplePass"]])
  et[toupper(et$Column) == "SENSOR_SHIELDING", , drop = FALSE]
}

test_that("the sign fix in the app: the moved sensor's shield is asked for", {
  dir <- example_rh_below()
  st <- check(dir)
  # As the file stands: the sign card is offered, the sensor is below ground,
  # and its shield is recorded as NO (at step 0b now, not in clean).
  expect_true("sign" %in% vapply(st$height_detections$ExamplePass, `[[`, "", "case"))
  expect_identical(rh_row(st), list(height = -15, shield = "NO"))
  expect_identical(nrow(shield_flags(st)), 0L)
  m_clean <- st$state_after_clean$norm$data$ExamplePass$Metadata
  r <- which(m_clean[[find_col(m_clean, "RAW_DATA_IDENTIFIER")]] == "DemoPlot1_Humidity")
  expect_true(is.na(m_clean[[find_col(m_clean, "SENSOR_SHIELDING")]][r]))
  # The app's re-check after the submitter accepts the sign card's fix
  # (sensor_height_convert = "sign_flip"): the sensor is now at +15 cm with no
  # shield answer, so the shield check flags it (one Critical) and the verdict
  # is FAIL.
  st2 <- recheck(st, dir, sensor_height_convert = "sign_flip")
  expect_identical(rh_row(st2), list(height = 15, shield = NA_character_))
  sh <- shield_flags(st2)
  expect_identical(sh$Flag, "SENSOR_SHIELDING_MISSING")
  expect_identical(sh$Severity, "Critical")
  expect_identical(unname(st2$verdicts["ExamplePass"]), "FAIL")
  # A whole run with the same answer agrees.
  st3 <- check(dir, sensor_height_convert = "sign_flip")
  expect_identical(rh_row(st3), list(height = 15, shield = NA_character_))
  expect_identical(shield_flags(st3)$Flag, "SENSOR_SHIELDING_MISSING")
})

test_that("a shield the file gives is kept when the sign fix moves the sensor", {
  dir <- example_rh_below(shield = "YES")
  st <- check(dir)
  st2 <- recheck(st, dir, sensor_height_convert = "sign_flip")
  expect_identical(rh_row(st2), list(height = 15, shield = "YES"))
  expect_identical(nrow(shield_flags(st2)), 0L)
})
