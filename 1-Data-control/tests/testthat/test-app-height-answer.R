# The missing-height question in the app (app_server.R). A missing height is a
# Critical, and where one height fits all the sensors that have none, the app
# asks for it like the unit question. These tests cover the card, the answer,
# the gate, the record, and one trap: a file whose heights were all missing is
# not asked their unit, even after a height is entered. The pipeline half (the
# Critical, .apply_height_answer, and the shielding check that a temperature or
# humidity sensor placed above 0 then goes through, SENSOR_SHIELDING_MISSING) is
# in test-height-critical.R.

skip_if_not_installed("shiny")

md <- function(meas, height, shield = NA_character_) {
  n <- length(meas)
  data.frame(META_ID = seq_len(n), RAW_DATA_IDENTIFIER = paste0("R", seq_len(n)),
             MICROCLIMATE_MEASUREMENT = meas, SENSOR_HEIGHT = height,
             SENSOR_SHIELDING = shield, stringsAsFactors = FALSE)
}
q_of <- function(...) mebr:::detect_missing_heights(list(Metadata = md(...)))
html_of <- function(x) paste(as.character(x), collapse = " ")
gets <- function(...) {
  v <- list(...)
  function(id) if (id %in% names(v)) v[[id]] else NULL
}
# Eight temperature and four soil moisture sensors with no height, two of the
# temperature ones without a shield answer.
twelve <- function() q_of(c(rep("TEMPERATURE", 8), rep("SOIL_MOISTURE", 4)),
                          rep(NA_real_, 12),
                          shield = c(NA, NA, rep("YES", 6), rep(NA, 4)))

# ExamplePass (one TEMPERATURE sensor, shield YES) with its heights set per
# sensor, extra sensors copying the first on the same timeseries sheet; NA
# leaves the cell empty. Returns the file's path.
example_heights <- function(heights) {
  skip_if_not_installed("openxlsx")
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  ts_sheet <- "Raw time series data"
  meta <- as.data.frame(readxl::read_excel(fx, sheet = "Metadata"))
  ts <- as.data.frame(readxl::read_excel(fx, sheet = ts_sheet))
  wb <- openxlsx::loadWorkbook(fx)
  n <- length(heights)
  rows <- meta[rep(1L, n), , drop = FALSE]
  rows$meta_id <- seq_len(n)
  rows$Raw_data_identifier <- c(meta$Raw_data_identifier[1],
                                sprintf("DemoPlot1_Temperature%d", seq_len(n)[-1]))
  rows$Sensor_code <- paste0(rows$Sensor_code, c("", seq_len(n)[-1]))
  rows$Sensor_height <- heights
  openxlsx::deleteData(wb, "Metadata", cols = seq_len(ncol(meta)), rows = 2:10,
                       gridExpand = TRUE)
  openxlsx::writeData(wb, "Metadata", rows, startRow = 2L, colNames = FALSE)
  all_ts <- do.call(rbind, lapply(rows$Raw_data_identifier, function(r) {
    t <- ts; t$Raw_data_identifier <- r; t }))
  openxlsx::deleteData(wb, ts_sheet, cols = 1:10, rows = 1:60, gridExpand = TRUE)
  openxlsx::writeData(wb, ts_sheet, all_ts)
  if (n > 1L) {
    phdr <- names(openxlsx::read.xlsx(wb, "People", rows = 1:2))
    openxlsx::writeData(wb, "People", sprintf("1-%d", n),
                        startCol = which(phdr == "meta_id"), startRow = 2L,
                        colNames = FALSE)
  }
  p <- file.path(withr::local_tempdir(.local_envir = parent.frame()), "ExamplePass.xlsx")
  openxlsx::saveWorkbook(wb, p, overwrite = TRUE)
  p
}
upload <- function(session, p)
  session$setInputs(file = data.frame(name = "ExamplePass.xlsx", size = file.size(p),
                                      type = "", datapath = p, stringsAsFactors = FALSE))


# ---- the answer ---------------------------------------------------------------

test_that("the box takes one number in centimetres and nothing else", {
  ok <- c("15" = 15, "-5" = -5, "2.5" = 2.5, "+3" = 3, ".5" = 0.5, " 150 " = 150,
          "0" = 0)
  for (x in names(ok)) expect_identical(mebr:::.app_parse_height(x), ok[[x]], info = x)
  for (x in c("", "abc", "5 cm", "10-20", "1e3", "Inf", "NA", "-", "15.5.2", NA))
    expect_true(is.na(mebr:::.app_parse_height(x)), info = x)
  # A comma is refused: "1,000" is a thousand to some and one to others, and the
  # check reads the file's own "15,5" as a height that is not a single number,
  # so the box does not read it either. The submitter is told what to write.
  for (x in c("15,5", "1,000", "2,5", ",5")) {
    expect_true(is.na(mebr:::.app_parse_height(x)), info = x)
    rd <- mebr:::.app_height_reading(x)
    expect_true(is.na(rd$value), info = x)
    expect_identical(rd$problem, paste("Write the number without a comma, with a point",
                                       "for decimals, such as 15.5 or 1000."), info = x)
  }
  expect_identical(mebr:::.mc_height_state("15,5"), "text")
  expect_match(mebr:::.app_height_reading("15 cm")$problem, "That is not a number.",
               fixed = TRUE)
  # No question open: a stale value in the box is not an answer to anything.
  fill <- function(txt) gets(verify_height_value = txt, verify_height_choice = "fill")
  expect_identical(mebr:::.app_height_text(list(), fill("15")), "")
  expect_identical(mebr:::.app_height_text(twelve(), fill(" 15 ")), "15")
  # The box is an answer only while the radio is on "fill it in here"
  # (test-missing-height-card.R holds the rest).
  expect_identical(mebr:::.app_height_text(twelve(), gets(verify_height_value = "15")), "")
})

test_that("the card asks the question, names the types, and says what follows", {
  q <- twelve()[[1]]
  h <- html_of(mebr:::.app_verify_card_missing_height(q))
  # The lead names the matter only; the two ways to answer are the radio's.
  expect_match(h, "12 sensors have no height.", fixed = TRUE)
  expect_false(grepl("If they all sit at the same height", h, fixed = TRUE))
  expect_match(h, "If all sensors have the same sensor height, fill it in here:", fixed = TRUE)
  expect_match(h, paste("I don't know the height, or these sensors have varying heights:",
                        "I'll add the heights to my file"), fixed = TRUE)
  expect_match(h, "8 TEMPERATURE, 4 SOIL_MOISTURE", fixed = TRUE)
  expect_match(h, "verify_height_value", fixed = TRUE)
  expect_match(h, "Height in centimetres", fixed = TRUE)
  expect_match(h, "negative below the soil surface, 0 at the surface, positive above it",
               fixed = TRUE)
  # Two of the temperature sensors have no SENSOR_SHIELDING answer. On a
  # question that accepts a height above 0, the card adds a note that such a
  # height makes the re-check after "Apply and re-check" ask for
  # SENSOR_SHIELDING. This question also covers soil-moisture sensors, so the
  # single height the submitter types for all its sensors must be 0 or less
  # (q$side is "below") and the app refuses a height above 0. The card therefore
  # leaves the note out (added in v0.9.95).
  expect_identical(q$side, "below")
  expect_false(grepl("SENSOR_SHIELDING", h, fixed = TRUE))
  expect_false(grepl("If you enter a height above 0", h, fixed = TRUE))
  # Where a height above 0 can be entered, the card says what it then asks for,
  # before they answer.
  temp <- q_of(rep("TEMPERATURE", 8), rep(NA_real_, 8),
               shield = c(NA, NA, rep("YES", 6)))[[1]]
  ht <- html_of(mebr:::.app_verify_card_missing_height(temp))
  expect_match(ht, "2 of them are temperature or humidity sensors with no SENSOR_SHIELDING",
               fixed = TRUE)
  expect_match(ht, "the next check asks whether they have one", fixed = TRUE)
  # The box starts empty, and the two routes out every question carries.
  expect_match(h, 'id="verify_height_value"[^>]*value=""')
  expect_match(h, "mebr-review-build", fixed = TRUE)
  # No line about words when every height is simply empty.
  expect_false(grepl("not a single number", h, fixed = TRUE))
  # One sensor, no shield problem.
  one <- q_of("TEMPERATURE", NA_real_, shield = "NO")[[1]]
  h1 <- html_of(mebr:::.app_verify_card_missing_height(one))
  expect_match(h1, "One sensor has no height.", fixed = TRUE)
  expect_false(grepl("Enter it here", h1, fixed = TRUE))
  expect_match(h1, "Fill in its height here:", fixed = TRUE)
  expect_match(h1, "I don't know the height: I'll add it to my file", fixed = TRUE)
  expect_false(grepl("SENSOR_SHIELDING", h1, fixed = TRUE))
  expect_match(mebr:::.app_height_shield_note(1L, 1L),
               "^It is a temperature or humidity sensor with no SENSOR_SHIELDING. If you enter a height above 0, it is above ground")
  # A height that is not a single number counts as missing, and the question
  # names what the file gives.
  mix <- q_of(c("TEMPERATURE", "SOIL_MOISTURE", "SOIL_MOISTURE"),
              c(NA, "from -10 to -20", "-35/-40"), shield = "NO")[[1]]
  h2 <- html_of(mebr:::.app_verify_card_missing_height(mix))
  expect_match(h2, "3 sensors have no height.", fixed = TRUE)
  expect_match(h2, paste("2 of them give a height that is not a single number:",
                         "'from -10 to -20', '-35/-40'."), fixed = TRUE)
  all_words <- q_of("TEMPERATURE", "aboveground", shield = "NO")[[1]]
  expect_identical(mebr:::.app_height_text_note(all_words),
                   "It gives a height that is not a single number: 'aboveground'.")
  expect_null(mebr:::.app_height_text_note(one))
})

# ---- several sensors of one type on one logger --------------------------------
# T1, T2 and T3 on a TMS-4, or a depth profile, usually sit at different heights,
# so one number rarely fits them. The question stays, and the card warns.

several_line <- paste("Some loggers have several sensors with no height (such as T1,",
                      "T2 and T3 on a TMS-4), which usually sit at different heights;",
                      "if so, add the heights to your file instead.")
# Sensors on loggers: `code` and `serial` per sensor (NA leaves the cell empty).
logged <- function(meas, code, serial = NA_character_, rdi = NULL, height = NA_real_) {
  d <- md(meas, rep_len(height, length(meas)))
  d$LOGGER_CODE <- code
  d$LOGGER_SERIAL_NUMBER <- serial
  if (!is.null(rdi)) d$RAW_DATA_IDENTIFIER <- rdi
  d
}
several_of <- function(d) mebr:::detect_missing_heights(list(Metadata = d))[[1]]$n_loggers_several
# Two TMS-4s with no heights: soil moisture, T1, T2 and T3 on each.
tms4_pair <- function() logged(
  rep(c("SOIL_MOISTURE", "TEMPERATURE", "TEMPERATURE", "TEMPERATURE"), 2),
  code = rep(c("94100001", "94100002"), each = 4),
  rdi = paste0(rep(c("94100001", "94100002"), each = 4), c("_SM", "_T1", "_T2", "_T3")))

test_that("the card warns when one logger carries several sensors of one type", {
  q <- mebr:::detect_missing_heights(list(Metadata = tms4_pair()))[[1]]
  expect_identical(q$n_loggers_several, 2L)
  h <- html_of(mebr:::.app_verify_card_missing_height(q))
  expect_match(h, several_line, fixed = TRUE)
  # The question stays, with its box.
  expect_match(h, "8 sensors have no height.", fixed = TRUE)
  expect_match(h, "verify_height_value", fixed = TRUE)
  expect_identical(mebr:::.app_height_several_note(q), several_line)
  # Only the sensors the question covers count: T1 has a height, T2 and T3 do
  # not, and they are two of one type on one logger.
  part <- logged(c("TEMPERATURE", "TEMPERATURE", "TEMPERATURE"), code = "A2",
                 rdi = c("A2_T1", "A2_T2", "A2_T3"), height = c(5, NA, NA))
  expect_identical(several_of(part), 1L)
  one_left <- logged(c("TEMPERATURE", "TEMPERATURE"), code = "A2",
                     rdi = c("A2_T1", "A2_T2"), height = c(5, NA))
  expect_identical(several_of(one_left), 0L)
  # Two soil-moisture sensors on one logger (a depth profile) count too.
  expect_identical(several_of(logged(c("SOIL_MOISTURE", "SOIL_MOISTURE"), code = "P1",
                                     rdi = c("P1_10cm", "P1_30cm"))), 1L)
})

# When only one logger has several sensors of one type with no height, the
# warning says "One logger has" instead of "Some loggers have".
one_logger_line <- paste("One logger has several sensors with no height (such as T1,",
                         "T2 and T3 on a TMS-4), which usually sit at different heights;",
                         "if so, add the heights to your file instead.")

test_that("the warning says one logger when only one qualifies", {
  # One TMS-4 with T1, T2 and T3 missing, beside a logger with one sensor.
  one <- logged(c("TEMPERATURE", "TEMPERATURE", "TEMPERATURE", "TEMPERATURE"),
                code = c("94100001", "94100001", "94100001", "94100002"),
                rdi = c("94100001_T1", "94100001_T2", "94100001_T3", "94100002_T1"))
  q <- mebr:::detect_missing_heights(list(Metadata = one))[[1]]
  expect_identical(q$n_loggers_several, 1L)
  expect_identical(mebr:::.app_height_several_note(q), one_logger_line)
  h <- html_of(mebr:::.app_verify_card_missing_height(q))
  expect_match(h, one_logger_line, fixed = TRUE)
  expect_false(grepl("Some loggers have", h, fixed = TRUE))
  expect_match(h, "4 sensors have no height.", fixed = TRUE)
  # Two or more loggers keep the plural.
  expect_identical(mebr:::.app_height_several_note(
    mebr:::detect_missing_heights(list(Metadata = tms4_pair()))[[1]]), several_line)
  # None: no line.
  expect_null(mebr:::.app_height_several_note(list(n_loggers_several = 0L)))
})

test_that("no warning for one temperature and one humidity sensor on one logger", {
  q <- mebr:::detect_missing_heights(list(Metadata = logged(
    c("TEMPERATURE", "RELATIVE_HUMIDITY"), code = "ABC_XY", serial = "ABC_XY",
    rdi = c("ABC_XY_Air Temperature", "ABC_XY_Moisture"))))[[1]]
  expect_identical(q$n_loggers_several, 0L)
  h <- html_of(mebr:::.app_verify_card_missing_height(q))
  expect_false(grepl("Some loggers have several sensors", h, fixed = TRUE))
  expect_match(h, "2 sensors have no height.", fixed = TRUE)
  expect_null(mebr:::.app_height_several_note(q))
})

test_that("no warning for sensors of one type on separate loggers", {
  sep <- logged(rep("TEMPERATURE", 3), code = c("L1", "L2", "L3"),
                rdi = c("L1_T", "L2_T", "L3_T"))
  expect_identical(several_of(sep), 0L)
  expect_false(grepl("Some loggers have several sensors",
                     html_of(mebr:::.app_verify_card_missing_height(
                       mebr:::detect_missing_heights(list(Metadata = sep))[[1]])),
                     fixed = TRUE))
  # Here all three sensors have the same LOGGER_CODE (the model name "Hobo
  # U30-NRC") but different serial numbers. A LOGGER_CODE shared by several
  # serial numbers names something other than one logger, so .dh_logger_key
  # tells the loggers apart by serial number instead. Each serial then carries
  # one sensor, so the card shows no warning.
  model <- logged(rep("TEMPERATURE", 3), code = "Hobo U30-NRC",
                  serial = c("20010001", "20020003", "20020001"),
                  rdi = c("air", "soil10", "soil30"))
  expect_identical(several_of(model), 0L)
  expect_identical(mebr:::.dh_logger_key(model),
                   paste0("serial:", c("20010001", "20020003", "20020001")))
  # No code: the serial says which logger. Same serial, two of one type.
  by_serial <- logged(c("TEMPERATURE", "TEMPERATURE"), code = NA_character_,
                      serial = c("S9", "S9"), rdi = c("a", "b"))
  expect_identical(several_of(by_serial), 1L)
  # A file that gives every sensor its own LOGGER_CODE, with codes that share a
  # start and differ only in the ending (_T1, _T2, _T3), gets no warning. The
  # check does not guess from the names that these sensors share a logger. It
  # takes the logger only from LOGGER_CODE and LOGGER_SERIAL_NUMBER as written
  # (.dh_logger_key).
  own <- logged(rep("TEMPERATURE", 3), code = c("XY12A_T1", "XY12A_T2", "XY12A_T3"),
                serial = c("XY12A_T1", "XY12A_T2", "XY12A_T3"),
                rdi = c("XY12A_T1", "XY12A_T2", "XY12A_T3"))
  expect_identical(several_of(own), 0L)
  # One sensor listed twice (two deployments, one identifier) is one sensor.
  twice <- logged(c("TEMPERATURE", "TEMPERATURE"), code = "XY01", rdi = c("XY01_T1", "XY01_T1"))
  expect_identical(several_of(twice), 0L)
  # No logger columns at all: nothing to go on, no warning.
  expect_identical(several_of(md(c("TEMPERATURE", "TEMPERATURE"), c(NA, NA))), 0L)
})

test_that("the Review tab shows the warning on the height question", {
  for (p in c("shiny", "bslib", "DT")) skip_if_not_installed(p)
  withr::local_options(mebr.temp_root = withr::local_tempdir())
  tms4 <- mebr:::detect_missing_heights(list(Metadata = tms4_pair()))
  pair <- mebr:::detect_missing_heights(list(Metadata = logged(
    c("TEMPERATURE", "RELATIVE_HUMIDITY"), code = "ABC_XY", rdi = c("t", "rh"))))
  got <- new.env()
  shiny::testServer(app_server, {
    rv$verdicts <- c(X = "FAIL")
    rv$missing_height_detections <- tms4
    session$flushReact()
    got$tms4 <- paste(unlist(output$verify_cards), collapse = " ")
    rv$missing_height_detections <- pair
    session$flushReact()
    got$pair <- paste(unlist(output$verify_cards), collapse = " ")
    session$close()
  })
  expect_match(got$tms4, several_line, fixed = TRUE)
  expect_match(got$tms4, "verify_height_value", fixed = TRUE)
  expect_match(got$pair, "2 sensors have no height.", fixed = TRUE)
  expect_false(grepl("Some loggers have several sensors", got$pair, fixed = TRUE))
})

test_that("the checklist, the footer and the badge follow the box", {
  q <- twelve()
  row <- function(txt) html_of(mebr:::.app_verify_checklist(
    list(), all_pass = FALSE, missing_height_detections = q, height_text = txt))
  expect_match(row(""), "Enter the height of the 12 sensors with no height", fixed = TRUE)
  expect_match(row("abc"), "That is not a number. Enter one number in centimetres", fixed = TRUE)
  expect_match(row("-5"), "Height entered for the 12 sensors with no height", fixed = TRUE)
  expect_match(row("-5"), "We'll record it as -5 cm when you apply below.", fixed = TRUE)

  foot <- function(txt, ...) html_of(mebr:::.app_verify_footer(list(), n_heights = 1L,
                                                               height_text = txt, ...))
  expect_true(grepl("disabled", foot(""), fixed = TRUE))
  expect_match(foot(""), "Answer the question above to apply your answer.", fixed = TRUE)
  expect_match(foot("abc"), "Enter the height as one number in centimetres to apply it.",
               fixed = TRUE)
  expect_match(foot("15"), "verify_apply")
  expect_false(grepl("disabled", foot("15"), fixed = TRUE))
  # All three kinds of question at once.
  expect_match(foot("", n_units = 1L, n_licences = 1L),
               "Answer the questions above to apply your answers.", fixed = TRUE)

  rv <- list(verdicts = c(X = "FAIL"), dl_kind = NULL, sheet_detections = list(),
             missing_height_detections = q, flags = data.frame())
  expect_identical(mebr:::.app_review_badge_count(rv, gets()), 1L)
  expect_identical(mebr:::.app_review_badge_count(
    rv, gets(verify_height_choice = "fill", verify_height_value = "x")), 1L)
  # A number typed: the Apply is the one thing left, counted once.
  expect_identical(mebr:::.app_review_badge_count(
    rv, gets(verify_height_choice = "fill", verify_height_value = "-5")), 1L)
})

test_that("a height on the wrong side of the surface for some of the sensors is refused", {
  # Eight temperature and four soil-moisture sensors: one height for all of
  # them has to be at or below the surface.
  q <- twelve()[[1]]
  rd <- mebr:::.app_height_reading("15", q)
  expect_true(is.na(rd$value))
  expect_identical(rd$kind, "side")
  expect_identical(rd$problem, paste(
    "A height above 0 cannot be right for your 4 SOIL_MOISTURE sensors: soil sensors",
    "sit at or below the soil surface. Enter 0 or less, or add the heights to your",
    "file and upload it again."))
  expect_identical(mebr:::.app_height_reading("-5", q)$value, -5)
  expect_identical(mebr:::.app_height_reading("0", q)$value, 0)
  expect_null(mebr:::.app_height_reading("", q)$problem)
  expect_identical(mebr:::.app_height_reading("abc", q)$kind, "number")
  # Air sensors: 0 or more; one sensor is named as one.
  air <- q_of(c("RELATIVE_HUMIDITY", "WIND_SPEED", "WIND_SPEED"), rep(NA_real_, 3))[[1]]
  expect_match(mebr:::.app_height_reading("-10", air)$problem,
               paste("A height below 0 cannot be right for your 2 WIND_SPEED and 1",
                     "RELATIVE_HUMIDITY sensors: air sensors sit at or above the soil",
                     "surface. Enter 0 or more"), fixed = TRUE)
  one <- q_of("RELATIVE_HUMIDITY", NA_real_)[[1]]
  expect_match(mebr:::.app_height_reading("-1", one)$problem,
               "cannot be right for your RELATIVE_HUMIDITY sensor:", fixed = TRUE)

  # The checklist says so, and the footer keeps Apply disabled.
  row <- html_of(mebr:::.app_verify_checklist(list(), all_pass = FALSE,
    missing_height_detections = list(q), height_text = "15"))
  expect_match(row, "A height above 0 cannot be right for your 4 SOIL_MOISTURE sensors",
               fixed = TRUE)
  expect_false(grepl("Height entered", row, fixed = TRUE))
  foot <- function(txt) html_of(mebr:::.app_verify_footer(list(), n_heights = 1L,
    height_text = txt, height_detection = q))
  expect_true(grepl("disabled", foot("15"), fixed = TRUE))
  expect_match(foot("15"), "Enter a height that fits all of those sensors to apply it.",
               fixed = TRUE)
  expect_false(grepl("disabled", foot("-5"), fixed = TRUE))
})

test_that("a height that cannot be applied holds Apply even when other answers are ready", {
  # A licence is chosen, and the height box holds text that cannot be applied.
  # Apply waits for the box, which prevents it from applying the licence and
  # silently dropping the height.
  foot <- function(txt, ...) html_of(mebr:::.app_verify_footer(list(),
    n_licences = 1L, licence_answered = TRUE, n_heights = 1L, height_text = txt, ...))
  for (txt in c("15 cm", "1,5")) {
    expect_true(grepl("disabled", foot(txt), fixed = TRUE), info = txt)
    expect_false(grepl("verify_apply", foot(txt), fixed = TRUE), info = txt)
    expect_match(foot(txt), "Correct the height above, or clear the box, to apply your answers.",
                 fixed = TRUE)
  }
  expect_true(grepl("disabled", foot("15", height_detection = twelve()[[1]]), fixed = TRUE))
  # An empty box, or a height that fits: the licence goes on its own, or both do.
  expect_match(foot(""), "verify_apply")
  expect_false(grepl("disabled", foot(""), fixed = TRUE))
  expect_match(foot("-5", height_detection = twelve()[[1]]), "verify_apply")
})

banner_rv <- function() list(
  dl_kind = NULL, proc = NULL, mode = NULL, build_note = NULL,
  verdicts = c(X = "FAIL"), sheet_detections = list(), has_heights = FALSE,
  height_detections = list(), unit_detections = list(), licence_detections = list(),
  missing_height_detections = list(),
  geo_transforms = NULL, meta_preview = NULL, decimal_restore = FALSE,
  flags = data.frame(severity = character(0), flag_code = character(0),
                     sheet = character(0), column = character(0),
                     stringsAsFactors = FALSE))
crit <- function(codes, cols = "SENSOR_HEIGHT") data.frame(
  severity = "Critical", flag_code = codes, sheet = "METADATA", column = cols,
  stringsAsFactors = FALSE)

test_that("a FAIL whose only Critical is the missing height sends them to answer it", {
  rv <- banner_rv()
  rv$missing_height_detections <- twelve()
  rv$flags <- crit(c("MC_HEIGHT_MISSING", "MC_HEIGHT_MISSING"))
  expect_identical(mebr:::.app_answerable_topics(rv), "height")
  a <- mebr:::.banner_action(rv, uncertain_acked = TRUE)
  expect_identical(attr(a, "gate"), "answerable")
  h <- html_of(mebr:::.render_verdict_banner(rv, uncertain_acked = TRUE))
  expect_match(h, "Your answer is needed")
  how <- html_of(mebr:::.app_findings_howto(rv$flags, rv$verdicts,
                                            answerable = mebr:::.app_answerable_topics(rv)))
  expect_match(how, "Enter the sensor height on the")
  expect_match(how, "about the height of some of your sensors")

  # The unit, the licence and the height together: one gate, all three named.
  rv$unit_detections <- list(list(measurement = "SOIL_MOISTURE", state = "blank"))
  rv$licence_detections <- list(list(key = "No", value = "No"))
  rv$flags <- rbind(crit("MC_HEIGHT_MISSING"), crit("MC_UNIT_MISSING", "UNIT"),
                    crit("LICENCE_NOT_ACCEPTED", "LICENCE"))
  expect_identical(mebr:::.app_answerable_topics(rv), c("unit", "licence", "height"))
  expect_identical(mebr:::.app_n_answerable_questions(rv), 3L)
  expect_match(html_of(mebr:::.render_verdict_banner(rv, uncertain_acked = TRUE)),
               "Your answers are needed")
  how3 <- html_of(mebr:::.app_findings_howto(rv$flags, rv$verdicts,
                                             answerable = c("unit", "licence", "height")))
  expect_match(how3, "Answer the questions on the")
  expect_match(how3, paste("the unit of some of your values, the licence of your data",
                           "and the height of some of your sensors"))
  # One height fits only where the sensors all sit at one height, so the file is
  # not said to need no change for the heights; it is for the unit and licence.
  expect_false(grepl("nothing in your file needs to change for them", how3, fixed = TRUE))
  expect_match(how3, "Nothing in your file needs to change for the unit and the licence.",
               fixed = TRUE)
  expect_match(how3, paste("If the sensors with no height all sit at one height, you can",
                           "enter it there; if not, add the heights to your file and",
                           "upload it again."), fixed = TRUE)
  how1 <- html_of(mebr:::.app_findings_howto(rv$flags, rv$verdicts, answerable = "height"))
  expect_false(grepl("Nothing in your file needs to change", how1, ignore.case = TRUE))
  expect_match(how1, "if not, add the heights to your file", fixed = TRUE)
  # The banner's subtitle says the same.
  expect_match(html_of(mebr:::.render_verdict_banner(rv, uncertain_acked = TRUE)),
               paste("If your sensors with no height do not all sit at one height, add",
                     "the heights to your file instead."), fixed = TRUE)
  # Without the height question, the unit and licence wording says that nothing
  # in the file needs to change for them.
  how2 <- html_of(mebr:::.app_findings_howto(rv$flags, rv$verdicts,
                                             answerable = c("unit", "licence")))
  expect_match(how2, "so nothing in your file needs to change for them.", fixed = TRUE)

  # A height given in words counts as missing, so it is answerable too.
  rv <- banner_rv()
  rv$missing_height_detections <- q_of(c("TEMPERATURE", "TEMPERATURE"),
                                       c(NA, "aboveground"))
  rv$flags <- crit(c("MC_HEIGHT_MISSING", "MC_HEIGHT_MISSING"))
  expect_identical(mebr:::.app_answerable_topics(rv), "height")
  # A Critical the answer cannot touch keeps the report as the action, with the
  # height named in the nudge.
  rv$flags <- rbind(crit("MC_HEIGHT_MISSING"), crit("TS_VALUE_CONFLICT", NA))
  expect_length(mebr:::.app_answerable_topics(rv), 0L)
  mixed_act <- mebr:::.banner_action(rv, uncertain_acked = TRUE)
  expect_match(html_of(mixed_act), "Build report and workbook")
  # The nudge is in the banner text.
  expect_match(html_of(attr(mixed_act, "body_note")), "Enter the sensor height on the Review tab")
  # No open question: nowhere to answer it.
  rv$missing_height_detections <- list()
  expect_false(mebr:::.app_criticals_all_answerable(rv))
})

test_that("the record lists the height entered, the same way however often it is logged", {
  rec <- mebr:::.app_submitter_confirmations(banner_rv(), gets(), height_answer = -5)
  e <- Filter(function(x) identical(x$topic, "Sensor heights"), rec)
  expect_identical(length(e), 1L)
  expect_identical(e[[1]]$class, "changed_on_request")
  expect_identical(e[[1]]$answer, "-5 cm")
  expect_identical(e[[1]]$stage, "height_answer")
  expect_match(e[[1]]$asked, "Record -5 cm as the height of every sensor whose height was missing.",
               fixed = TRUE)
  # One sensor: "the sensor whose height was missing"; several keep "every
  # sensor". The count is held from the Apply, so the build says the same.
  one <- mebr:::.app_submitter_confirmations(banner_rv(), gets(), height_answer = 15,
                                             height_answer_n = 1L)
  expect_identical(one[[1]]$asked,
                   "Record 15 cm as the height of the sensor whose height was missing.")
  # Its subject and question in the singular too.
  expect_identical(one[[1]]$subject, "the sensor with no height")
  expect_identical(one[[1]]$question,
                   "One sensor has no height. What is its height, in centimetres?")
  many <- mebr:::.app_submitter_confirmations(banner_rv(), gets(), height_answer = 15,
                                              height_answer_n = 12L)
  expect_identical(many[[1]]$asked,
                   "Record 15 cm as the height of every sensor whose height was missing.")
  expect_identical(many[[1]]$subject, "the sensors with no height")
  expect_identical(many[[1]]$question, paste("Some sensors have no height. If they all sit",
                                             "at the same height, what is it, in centimetres?"))
  # Logged at the Apply and again at the build: one entry.
  merged <- mebr:::.app_merge_confirmations(rec, rec, build = TRUE)
  expect_identical(length(Filter(function(x) identical(x$topic, "Sensor heights"), merged)), 1L)
  merged1 <- mebr:::.app_merge_confirmations(one, one, build = TRUE)
  expect_identical(length(Filter(function(x) identical(x$topic, "Sensor heights"), merged1)), 1L)
  expect_identical(merged1[[1]]$asked,
                   "Record 15 cm as the height of the sensor whose height was missing.")
  expect_identical(length(mebr:::.app_submitter_confirmations(banner_rv(), gets())), 0L)

  # The heights then confirmed as centimetres: the record must not also say that
  # every height was packaged as submitted, next to the height it lists as
  # applied. Given in this step, or in an earlier one and so held on rv.
  cm_entry <- function(rec) Filter(function(x) identical(x$answer, "Centimetres"), rec)
  now <- cm_entry(mebr:::.app_submitter_confirmations(banner_rv(), gets(heights_unit = "cm"),
                                                      height_answer = -5))
  rv_h <- banner_rv(); rv_h$height_answer <- -5
  earlier <- cm_entry(mebr:::.app_submitter_confirmations(rv_h, gets(heights_unit = "cm")))
  for (e in list(now, earlier)) {
    expect_length(e, 1L)
    expect_identical(e[[1]]$asked, paste(
      "No change to the unit. Apart from the heights you entered for the sensors",
      "that had none, your sensor heights are kept as you submitted them."))
  }
  # With a card's own fix as well, both are named.
  both <- cm_entry(mebr:::.app_submitter_confirmations(rv_h, gets(heights_unit = "cm"),
                                                       sensor_height_convert = "sign_flip"))
  expect_match(both[[1]]$asked, paste("Apart from the flagged heights you chose to change",
                                      "and the heights you entered"), fixed = TRUE)
  # Nothing entered and nothing changed: the plain "No change" line.
  plain <- cm_entry(mebr:::.app_submitter_confirmations(banner_rv(), gets(heights_unit = "cm")))
  expect_identical(plain[[1]]$asked,
                   "No change. Your sensor heights are kept as you submitted them.")
})

test_that("the answer is a decision held on rv, and rolls back with the rest", {
  expect_true("height_answer" %in% mebr:::.APP_DECISION_FIELDS)
  expect_true("height_answer_n" %in% mebr:::.APP_DECISION_FIELDS)
  expect_true("missing_height_detections" %in% mebr:::.APP_STATE_SNAPSHOT_FIELDS)
  rv <- banner_rv(); rv$height_answer <- 15
  expect_true(mebr:::.app_answers_applied(rv))
})


# ---- the app, end to end ----------------------------------------------------

test_that("the height question is asked, answered, applied, recorded and undone (end to end)", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr")) skip_if_not_installed(p)
  local_app_worker()
  fx <- example_heights(NA_real_)
  got <- new.env()
  shiny::testServer(app_server, {
    upload(session, fx)
    session$setInputs(check = 1)
    got$checked <- pump_until(session, function() run_finished(rv))
    got$v1 <- unname(rv$verdicts)
    got$q <- rv$missing_height_detections
    got$cards <- paste(unlist(output$verify_cards), collapse = " ")
    got$gate <- attr(.banner_action(rv, uncertain_acked = TRUE), "gate")
    got$badge0 <- .app_review_badge_count(rv, function(id) input[[id]])

    # Not a number: nothing is staged, and Apply does nothing.
    session$setInputs(verify_height_choice = "fill", verify_height_value = "fifteen")
    got$foot_bad <- paste(unlist(output$verify_footer), collapse = " ")
    session$setInputs(verify_apply = 1)
    got$noop <- is.null(rv$proc) && !length(rv$history)

    session$setInputs(verify_height_choice = "fill", verify_height_value = "15")
    got$check_ok <- paste(unlist(output$verify_checklist), collapse = " ")
    session$setInputs(verify_apply = 2)
    pump_until(session, function() !is.null(rv$proc), max_real_secs = 30)
    got$rechecked <- pump_until(session, function() run_finished(rv))
    got$v2 <- unname(rv$verdicts)
    got$codes2 <- rv$flags$flag_code
    got$answer <- rv$height_answer
    got$answer_n <- rv$height_answer_n
    got$q2 <- rv$missing_height_detections
    got$has_heights2 <- rv$has_heights
    got$cards2 <- paste(unlist(output$verify_cards), collapse = " ")
    got$conf <- Filter(function(x) identical(x$stage, "height_answer"), rv$confirmations)

    # Back rolls the answer back with everything else.
    session$setInputs(verify_step_back = 1)
    session$setInputs(confirm_step_back = 1)
    got$v3 <- unname(rv$verdicts)
    got$answer3 <- rv$height_answer
    got$answer_n3 <- rv$height_answer_n
    got$q3 <- rv$missing_height_detections
    got$conf3 <- Filter(function(x) identical(x$stage, "height_answer"), rv$confirmations)
  })
  expect_true(got$checked)
  expect_identical(got$v1, "FAIL")
  expect_length(got$q, 1L)
  expect_identical(got$q[[1]]$n, 1L)
  expect_identical(got$q[[1]]$types, c(TEMPERATURE = 1L))
  expect_match(got$cards, "verify_height_value", fixed = TRUE)
  expect_match(got$cards, "One sensor has no height.", fixed = TRUE)
  expect_match(got$cards, "1 TEMPERATURE", fixed = TRUE)
  expect_identical(got$gate, "answerable")
  expect_identical(got$badge0, 1L)
  expect_match(got$foot_bad, "Enter the height as one number in centimetres", fixed = TRUE)
  expect_true(got$noop)
  expect_match(got$check_ok, "record it as 15 cm", fixed = TRUE)

  expect_true(got$rechecked)
  expect_identical(got$v2, "PASS")
  expect_false("MC_HEIGHT_MISSING" %in% got$codes2)
  expect_identical(got$answer, 15)
  expect_length(got$q2, 0L)
  # The trap: a file whose heights were all missing is not asked their unit,
  # not even after a height was entered for them.
  expect_false(isTRUE(got$has_heights2))
  expect_false(grepl("What unit are your sensor heights in?", got$cards2, fixed = TRUE))
  expect_length(got$conf, 1L)
  expect_identical(got$conf[[1]]$answer, "15 cm")
  # One sensor had no height, and the record says the sensor.
  expect_identical(got$answer_n, 1L)
  expect_identical(got$conf[[1]]$asked,
                   "Record 15 cm as the height of the sensor whose height was missing.")

  expect_identical(got$v3, "FAIL")
  expect_null(got$answer3)
  expect_null(got$answer_n3)
  expect_length(got$q3, 1L)
  expect_length(got$conf3, 0L)
})

test_that("height first, then metres: the unit question covers the file's own heights, never the entered one (end to end)", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr")) skip_if_not_installed(p)
  local_app_worker()
  # Sensor 1 gives 0.5 (metres); sensor 2 gives nothing.
  fx <- example_heights(c(0.5, NA))
  got <- new.env()
  shiny::testServer(app_server, {
    upload(session, fx)
    session$setInputs(check = 1)
    got$checked <- pump_until(session, function() run_finished(rv))
    got$v1 <- unname(rv$verdicts)
    # On a FAIL the height-unit question is not on screen yet.
    got$cards1 <- paste(unlist(output$verify_cards), collapse = " ")
    session$setInputs(verify_height_choice = "fill", verify_height_value = "15")
    session$setInputs(verify_apply = 1)
    pump_until(session, function() !is.null(rv$proc), max_real_secs = 30)
    got$r1 <- pump_until(session, function() run_finished(rv))
    got$v2 <- unname(rv$verdicts)
    got$has_heights2 <- rv$has_heights
    got$sample2 <- rv$height_sample
    got$cards2 <- paste(unlist(output$verify_cards), collapse = " ")
    # Now the heights unit: metres.
    session$setInputs(heights_unit = "metres")
    session$setInputs(verify_apply = 2)
    pump_until(session, function() !is.null(rv$proc), max_real_secs = 30)
    got$r2 <- pump_until(session, function() run_finished(rv))
    got$v3 <- unname(rv$verdicts)
    got$convert <- rv$sensor_height_convert
    got$answer <- rv$height_answer
    got$sample3 <- rv$height_sample
    got$conf <- vapply(rv$confirmations, function(x) x$stage %||% NA_character_, "")
  })
  expect_true(got$checked)
  expect_identical(got$v1, "FAIL")
  expect_false(grepl("What unit are your sensor heights in?", got$cards1, fixed = TRUE))
  expect_true(got$r1)
  expect_identical(got$v2, "PASS")
  # The question is about the file's own height, and shows only that one.
  expect_true(isTRUE(got$has_heights2))
  expect_match(got$cards2, "What unit are your sensor heights in?", fixed = TRUE)
  expect_equal(got$sample2$Height, 0.5)
  expect_true(got$r2)
  expect_identical(got$v3, "PASS")
  expect_identical(got$convert, "all_m")
  expect_identical(got$answer, 15)
  # Converted: the file's own 0.5 m is 50 cm; the entered 15 cm is not in the
  # table at all, and was not multiplied (test-height-critical.R reads the
  # values themselves).
  expect_equal(got$sample3$Height, 50)
  expect_true(all(c("height_answer", "sensor_height_convert") %in% got$conf))
})
