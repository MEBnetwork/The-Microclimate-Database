# There is no card for heights that look like metres or millimetres ("Some
# sensor heights look like metres" and "... millimetres"), so the general
# question "What unit are your sensor heights in?" is the only question about
# the unit. The question carries what the check found (the detection's own
# sentence and the device note), marks the flagged heights, and converts every
# height from the heights as submitted. The placement (sign) and range cards are
# separate cards.

skip_if_not_installed("shiny")

html_of <- function(x) paste(as.character(x), collapse = " ")
text <- function(x) trimws(gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", html_of(x))))
cases_of <- function(x) vapply(x %||% list(), `[[`, "", "case")

# A small Metadata sheet for these tests: two soil moisture sensors and one soil
# temperature sensor at -0.2, -0.2 and -0.1, and two air sensors at 2. Read as
# centimetres, the soil heights are under 1 cm from the surface, so the check
# takes them for metres. All five sensors are on a Campbell Scientific logger,
# so the unit question adds its device note.
fixture_meta <- function()
  data.frame(
    RAW_DATA_IDENTIFIER = c("SWC_20cm_P1", "SWC_20cm_P2", "TS_10cm", "Tair_2m", "RH_2m"),
    MICROCLIMATE_MEASUREMENT = c("SOIL_MOISTURE", "SOIL_MOISTURE", "TEMPERATURE",
                                 "TEMPERATURE", "RELATIVE_HUMIDITY"),
    SENSOR_HEIGHT = c(-0.2, -0.2, -0.1, 2, 2),
    LOGGER_BRAND = "CAMPBELL SCIENTIFIC", LOGGER_TYPE = "Data logger",
    stringsAsFactors = FALSE)

# ---- 1. No card for the heights that look like metres or millimetres ------------

test_that("the heights that look like metres or millimetres are no card, anywhere", {
  hd <- mebr:::detect_height_confirmations(fixture_meta())
  expect_identical(cases_of(hd), "unit_m")                 # still found
  # ... but never a card: not before a conversion, not after one.
  expect_length(mebr:::.app_active_height_detections(hd), 0L)
  expect_length(mebr:::.app_active_height_detections(hd, NULL), 0L)
  expect_length(mebr:::.app_active_height_detections(hd, "all_m"), 0L)
  expect_identical(cases_of(mebr:::.app_height_unit_hints(hd)), "unit_m")
  # The cards that stay offer what they offered.
  expect_identical(mebr:::.APP_HEIGHT_FIX_CASES, "sign")
  mixed <- c(hd, list(list(case = "sign", values = 50, n = 1L, rdis = "R1"),
                      list(case = "unit_mm", values = 2000, n = 1L, rdis = "R2"),
                      list(case = "range", values = 700, n = 1L, rdis = "R3")))
  expect_identical(cases_of(mebr:::.app_active_height_detections(mixed)), c("sign", "range"))
  # No title for a card that does not exist.
  expect_false(grepl("look like", mebr:::.app_height_card_title(list(case = "unit_m", n = 3L))))
  expect_false(grepl("look like", mebr:::.app_q_title_height_card(list(case = "unit_mm"))))
})

test_that("no row, review item, gate topic, badge count or record line for them", {
  hd <- mebr:::detect_height_confirmations(fixture_meta())
  rv <- list(verdicts = c(DS = "PASS"), has_heights = TRUE, height_detections = hd,
             sheet_detections = list())
  none <- function(id) NULL
  # The checklist: the unit question's one row, which no longer waits for a card.
  cl <- text(mebr:::.app_verify_checklist(list(), height_detections = hd,
                                          has_heights = TRUE, height_on = FALSE))
  expect_match(cl, "Confirm the sensor height unit", fixed = TRUE)
  expect_match(cl, "Choose the unit below.", fixed = TRUE)
  expect_false(grepl("look like", cl, fixed = TRUE))
  expect_false(grepl("First answer", cl, fixed = TRUE))
  # The review items and the badge: the unit question and nothing else.
  items <- mebr:::.app_review_items(rv, none)
  expect_identical(vapply(items, `[[`, "", "title"), "Confirm the sensor height unit")
  expect_identical(mebr:::.app_review_badge_count(rv, none), 1L)
  # The gate: the unit question only, no card to answer.
  expect_identical(mebr:::.app_heights_open(rv, none), c(cards = 0L, unit = 1L))
  expect_false(mebr:::.app_heights_gate_open(rv, function(id) if (id == "heights_unit") "cm"))
  # The record, whatever stands at the card's old position and whatever an old
  # caller passes: one line for the unit, none for a card.
  rec <- mebr:::.app_submitter_confirmations(rv,
    function(id) switch(id, heights_unit = "cm", verify_hpick_1 = "keep", NULL),
    record_geo = FALSE, sensor_height_convert = "unit_m")
  sh <- Filter(function(e) identical(e$topic, "Sensor heights"), rec)
  expect_length(sh, 1L)
  expect_identical(sh[[1]]$answer, "Centimetres")
  expect_identical(sh[[1]]$asked, "No change. Your sensor heights are kept as you submitted them.")
  # An Apply with no other card answer applies nothing from the old position.
  expect_identical(mebr:::.app_height_convert_cases(hd, TRUE), character(0))
  expect_false(any(mebr:::.app_verify_height_convert_flags(
    mebr:::.app_active_height_detections(hd), function(id) "fix")))
})

# ---- 2. The question carries what the card said ---------------------------------

test_that("the question gives the detection's message and device note under its introduction, and marks the heights", {
  hd <- mebr:::detect_height_confirmations(fixture_meta())
  d <- hd[[1]]
  expect_identical(d$message, paste("3 sensor heights (from -0.2 to -0.1 cm) are under 1 cm.",
    "They look like metres; multiplying by 100 gives -20 to -10 cm."))
  expect_match(d$context, "^This looks like a Campbell Scientific device")
  md <- fixture_meta()
  st <- list(norm = list(data = list(DS = list(Metadata = md))), height_detections = list(DS = hd))
  smp <- mebr:::.app_metadata_height_sample(st, "DS")
  expect_identical(smp$Flagged, c(TRUE, TRUE, TRUE, FALSE, FALSE))
  q <- mebr:::.app_verify_cm_confirm_card(smp, hints = mebr:::.app_height_unit_hints(hd))
  h <- html_of(q)
  t <- text(q)
  # The order: the title, the introduction, the message, the device note, the table.
  pos <- function(s) regexpr(s, t, fixed = TRUE)[1]
  expect_true(pos("What unit are your sensor heights in?") <
              pos("Here is what each unit would do to your heights. Pick the one that is right."))
  expect_true(pos("Pick the one that is right.") < pos(d$message))
  expect_true(pos(d$message) < pos("This looks like a Campbell Scientific device"))
  expect_true(pos("This looks like a Campbell Scientific device") < pos("Centimetres (as submitted)"))
  # Exactly the three flagged heights are red, the two air sensors are not.
  expect_identical(lengths(regmatches(h, gregexpr("color:var(--bs-danger)", h, fixed = TRUE))), 3L)
  red <- regmatches(h, gregexpr("color:var\\(--bs-danger\\);font-weight:600;\">[^<]*<", h))[[1]]
  expect_identical(gsub(".*\">|<", "", red), c("-0.2", "-0.2", "-0.1"))
  # The preview is still the three readings of the heights as submitted.
  expect_match(t, "-0.2 -20 -0.02", fixed = TRUE)
  expect_match(t, "2 200 0.2", fixed = TRUE)
  # Without a hint and a mark, the question is as it was: no message, no red.
  smp0 <- smp; smp0$Flagged <- FALSE
  plain <- html_of(mebr:::.app_verify_cm_confirm_card(smp0))
  expect_false(grepl("They look like metres", plain, fixed = TRUE))
  expect_false(grepl("color:var(--bs-danger)", plain, fixed = TRUE))
  expect_false(grepl("mebr-unit-hint", plain, fixed = TRUE))
})

test_that("a millimetre slip says its own sentence, and marks only the flagged heights", {
  md <- data.frame(RAW_DATA_IDENTIFIER = c("R1", "R2", "R3"),
                   MICROCLIMATE_MEASUREMENT = "TEMPERATURE", SENSOR_HEIGHT = c(2000, 150, 2500),
                   LOGGER_BRAND = NA_character_, LOGGER_TYPE = NA_character_,
                   stringsAsFactors = FALSE)
  hd <- mebr:::detect_height_confirmations(md)
  expect_identical(cases_of(hd), "unit_mm")
  st <- list(norm = list(data = list(DS = list(Metadata = md))), height_detections = list(DS = hd))
  smp <- mebr:::.app_metadata_height_sample(st, "DS")
  expect_identical(smp$Flagged, c(TRUE, FALSE, TRUE))
  q <- mebr:::.app_verify_cm_confirm_card(smp, hints = hd)
  expect_match(text(q), hd[[1]]$message, fixed = TRUE)
  expect_match(text(q), "They look like millimetres; dividing by 10 gives 200 to 250 cm.", fixed = TRUE)
  h <- html_of(q)
  expect_identical(lengths(regmatches(h, gregexpr("color:var(--bs-danger)", h, fixed = TRUE))), 2L)
})

test_that("the sample marks the flagged sensors by their row, and keeps them in view over its cap", {
  md <- data.frame(RAW_DATA_IDENTIFIER = paste0("R", 1:6),
                   MICROCLIMATE_MEASUREMENT = "TEMPERATURE",
                   SENSOR_HEIGHT = c(-0.2, 2, -0.1, 2, NA, 150), stringsAsFactors = FALSE)
  hd <- mebr:::detect_height_confirmations(md)
  st <- list(norm = list(data = list(DS = list(Metadata = md))), height_detections = list(DS = hd))
  s <- mebr:::.app_metadata_height_sample(st, "DS")
  expect_identical(s$Sensor, c("R1", "R2", "R3", "R4", "R6"))      # the NA height is dropped
  expect_identical(s$Flagged, c(TRUE, FALSE, TRUE, FALSE, FALSE))
  # Over the cap the flagged sensors come first, so none is cut off.
  s3 <- mebr:::.app_metadata_height_sample(st, "DS", n = 3L)
  expect_identical(s3$Sensor, c("R1", "R3", "R2"))
  expect_identical(s3$Flagged, c(TRUE, TRUE, FALSE))
  expect_identical(attr(s3, "n_total"), 5L)
  # A check with no unit slip marks nothing.
  st0 <- list(norm = st$norm, height_detections = list())
  expect_false(any(mebr:::.app_metadata_height_sample(st0, "DS")$Flagged))
  # Only the unit slips are marked: a placement card's sensors are not.
  sg <- data.frame(RAW_DATA_IDENTIFIER = c("A", "B"),
                   MICROCLIMATE_MEASUREMENT = c("SOIL_MOISTURE", "TEMPERATURE"),
                   SENSOR_HEIGHT = c(50, 0.5), stringsAsFactors = FALSE)
  hds <- mebr:::detect_height_confirmations(sg)
  expect_setequal(cases_of(hds), c("sign", "unit_m"))
  sts <- list(norm = list(data = list(DS = list(Metadata = sg))), height_detections = list(DS = hds))
  expect_identical(mebr:::.app_metadata_height_sample(sts, "DS")$Flagged, c(FALSE, TRUE))
})

test_that("two kinds of slip in one file are both said, and a device note once", {
  md <- data.frame(RAW_DATA_IDENTIFIER = c("R1", "R2"), MICROCLIMATE_MEASUREMENT = "TEMPERATURE",
                   SENSOR_HEIGHT = c(0.5, 2000), LOGGER_BRAND = "CAMPBELL SCIENTIFIC",
                   LOGGER_TYPE = "Data logger", stringsAsFactors = FALSE)
  hd <- mebr:::detect_height_confirmations(md)
  expect_setequal(cases_of(hd), c("unit_m", "unit_mm"))
  t <- text(mebr:::.app_height_unit_hint_lines(mebr:::.app_height_unit_hints(hd)))
  expect_match(t, "It looks like the value is in metres", fixed = TRUE)
  expect_match(t, "It looks like the value is in millimetres", fixed = TRUE)
  expect_identical(lengths(regmatches(t, gregexpr("This looks like a Campbell Scientific device",
                                                  t, fixed = TRUE))), 1L)
  expect_null(mebr:::.app_height_unit_hint_lines(list()))
})

# ---- 3. The question is asked wherever a slip is found --------------------------

test_that("a slip is never found without the question that carries it", {
  slip <- list(case = "unit_m", n = 1L, values = 0.5, rdis = "R1",
               message = "A sensor height of 0.5 cm is under 1 cm.", context = NA_character_)
  # The worker's own flag is FALSE (it says no height), a slip is found all the same.
  rv <- list(verdicts = c(DS = "PASS"), has_heights = FALSE, height_detections = list(slip))
  expect_true(mebr:::.app_has_heights(rv))
  rv_none <- rv; rv_none$height_detections <- list()
  expect_false(mebr:::.app_has_heights(rv_none))
  expect_false(mebr:::.app_has_heights(list(verdicts = c(DS = "PASS"))))
  # A sign or range card alone does not make the unit question appear.
  rv$height_detections <- list(list(case = "sign"), list(case = "range"))
  expect_false(mebr:::.app_has_heights(rv))
  # Every reader that decides whether to ask goes through it.
  rv$height_detections <- list(slip)
  none <- function(id) NULL
  expect_identical(mebr:::.app_heights_open(rv, none), c(cards = 0L, unit = 1L))
  expect_identical(vapply(mebr:::.app_review_items(rv, none), `[[`, "", "title"),
                   "Confirm the sensor height unit")
  cards <- html_of(mebr:::.app_verify_cards(list(), height_detections = rv$height_detections,
                                            has_heights = mebr:::.app_has_heights(rv)))
  expect_match(cards, "What unit are your sensor heights in?", fixed = TRUE)
  expect_match(cards, "A sensor height of 0.5 cm is under 1 cm.", fixed = TRUE)
})

# A file of temperature sensors with the heights given, one per sensor (the copies
# of ExamplePass's first sensor on its time series sheet).
slip_file <- function(heights, env = parent.frame()) {
  skip_if_not_installed("openxlsx"); skip_if_not_installed("readxl")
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
                        startCol = which(phdr == "meta_id"), startRow = 2L, colNames = FALSE)
  }
  p <- file.path(withr::local_tempdir(.local_envir = env), "Slip.xlsx")
  openxlsx::saveWorkbook(wb, p, overwrite = TRUE)
  p
}

check_slip_file <- function(session, rv, p) {
  session$setInputs(file = data.frame(name = "Slip.xlsx", size = file.size(p),
                                      type = "", datapath = p, stringsAsFactors = FALSE))
  session$setInputs(check = 1)
  expect_true(pump_until(session, function() run_finished(rv)), info = "the check did not finish")
}

test_that("a file of heights that are all 0 gets no unit question; one slip among them gets it (end to end)", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr", "openxlsx", "withr", "readxl"))
    skip_if_not_installed(p)
  skip_if_not(file.exists(testthat::test_path("fixtures", "ExamplePass.xlsx")))
  local_app_worker()
  zero <- slip_file(c(0, 0)); some <- slip_file(c(0, 0.5))
  got <- new.env()
  shiny::testServer(app_server, {
    check_slip_file(session, rv, zero)
    got$zero_has <- rv$has_heights; got$zero_all <- rv$heights_all_zero
    got$zero_cases <- cases_of(rv$height_detections)
    got$zero_cards <- paste(unlist(output$verify_cards), collapse = " ")
    session$close()
  })
  shiny::testServer(app_server, {
    check_slip_file(session, rv, some)
    got$some_has <- rv$has_heights
    got$some_cases <- cases_of(rv$height_detections)
    got$some_sample <- rv$height_sample
    got$some_cards <- paste(unlist(output$verify_cards), collapse = " ")
    session$close()
  })
  expect_false(got$zero_has)
  expect_true(got$zero_all)
  expect_identical(got$zero_cases, character(0))
  expect_false(grepl("heights_unit", got$zero_cards, fixed = TRUE))
  expect_true(got$some_has)
  expect_identical(got$some_cases, "unit_m")
  expect_match(got$some_cards, "heights_unit", fixed = TRUE)
  expect_match(got$some_cards, "It looks like the value is in metres (0.5 m = 50 cm)", fixed = TRUE)
  expect_identical(got$some_sample$Flagged, c(FALSE, TRUE))      # the 0 is no slip
  expect_false(grepl("verify_hpick", got$some_cards, fixed = TRUE))
})

# ---- 4. One conversion route, always from the heights as submitted --------------

test_that("the unit answers never stack, in the merge or in the pipeline", {
  merge <- mebr:::.app_merge_height_convert
  expect_identical(merge(NULL, "all_m"), "all_m")
  expect_identical(merge("all_m", "all_m"), "all_m")                    # the same answer twice
  expect_identical(merge("all_m", "all_mm"), "all_mm")                  # the later answer stands
  expect_identical(merge(c("all_mm", "sign_flip"), "all_m"), c("sign_flip", "all_m"))
  expect_identical(merge("all_m", "sign_flip"), c("all_m", "sign_flip"))
  # Once a unit answer is applied, the old answer left on the radio buttons adds
  # no conversion.
  expect_identical(mebr:::.app_staged_unit_convert("all_m", "mm"), character(0))
  expect_identical(mebr:::.app_staged_unit_convert(NULL, "metres"), "all_m")
  # The pipeline converts from the heights it is given, once: a band conversion or
  # a second answer beside the unit answer does not stack on it.
  md <- data.frame(RAW_DATA_IDENTIFIER = paste0("R", 1:5),
                   SENSOR_HEIGHT = c("-0.2", "-0.2", "-0.1", "2", "2"), stringsAsFactors = FALSE)
  st <- list(norm = list(DS = list(Metadata = md)))
  conv <- function(cases)
    suppressWarnings(as.numeric(mebr:::.apply_sensor_height_convert(st, cases)$norm$DS$Metadata$SENSOR_HEIGHT))
  expect_equal(conv("all_m"), c(-20, -20, -10, 200, 200))
  expect_equal(conv(c("unit_m", "all_m")), c(-20, -20, -10, 200, 200))
  expect_equal(conv(c("all_m", "unit_m")), c(-20, -20, -10, 200, 200))
  expect_equal(conv(c("all_m", "all_mm")), c(-0.02, -0.02, -0.01, 0.2, 0.2))   # the last stands
  expect_equal(conv(c("all_mm", "all_m")), c(-20, -20, -10, 200, 200))
  expect_equal(conv("all_mm"), c(-0.02, -0.02, -0.01, 0.2, 0.2))
  # And the same input gives the same output however often it is asked.
  expect_equal(conv("all_m"), conv("all_m"))
})

test_that("Metres, undo, Metres again and Centimetres, from the heights as submitted (end to end)", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr", "openxlsx", "withr", "readxl"))
    skip_if_not_installed(p)
  skip_if_not(file.exists(testthat::test_path("fixtures", "ExamplePass.xlsx")))
  local_app_worker()
  p <- slip_file(c(0.5, 2))
  got <- new.env()
  unit_lines <- function(rv) {
    sh <- Filter(function(e) identical(e$topic, "Sensor heights"), rv$confirmations %||% list())
    vapply(sh, function(e) as.character(e$answer), "")
  }
  shiny::testServer(app_server, {
    check_slip_file(session, rv, p)
    got$cases_1 <- cases_of(rv$height_detections)
    got$flags_1 <- rv$flags
    got$cards_1 <- paste(unlist(output$verify_cards), collapse = " ")
    got$checklist_1 <- paste(unlist(output$verify_checklist), collapse = " ")
    got$badge_1 <- mebr:::.app_review_badge_count(rv, function(id) mebr:::.app_answer(rv, id, function(i) input[[i]]))
    bind_like_browser(session, input, got$cards_1)
    # Metres, then Apply.
    session$setInputs(heights_unit = "metres")
    session$setInputs(verify_apply = 1)
    got$set_1 <- rv$sensor_height_convert
    expect_true(pump_until(session, function() run_finished(rv)), info = "the 1st re-check did not finish")
    got$h_1 <- rv$height_sample$Height; got$sub_1 <- rv$height_sample$Submitted
    got$flags_2 <- rv$flags
    got$lines_1 <- unit_lines(rv)
    got$cards_2 <- paste(unlist(output$verify_cards), collapse = " ")
    # Undo my last decision.
    session$setInputs(verify_step_back = 1)
    session$setInputs(confirm_step_back = 1)
    got$set_u <- rv$sensor_height_convert; got$cases_u <- cases_of(rv$height_detections)
    got$lines_u <- unit_lines(rv)
    got$cards_u <- paste(unlist(output$verify_cards), collapse = " ")
    bind_like_browser(session, input, got$cards_u)
    # Metres again.
    session$setInputs(heights_unit = "metres")
    session$setInputs(verify_apply = 2)
    got$set_2 <- rv$sensor_height_convert
    expect_true(pump_until(session, function() run_finished(rv)), info = "the 2nd re-check did not finish")
    got$h_2 <- rv$height_sample$Height; got$lines_2 <- unit_lines(rv)
    # Undo again, and answer Centimetres.
    session$setInputs(verify_step_back = 2)
    session$setInputs(confirm_step_back = 2)
    bind_like_browser(session, input, paste(unlist(output$verify_cards), collapse = " "))
    session$setInputs(heights_unit = "cm")
    got$h_cm <- rv$height_sample$Height; got$set_cm <- rv$sensor_height_convert
    got$flags_cm <- rv$flags
    got$cards_cm <- paste(unlist(output$verify_cards), collapse = " ")
    got$checklist_cm <- paste(unlist(output$verify_checklist), collapse = " ")
    session$close()
  })
  # The check: the question only, with the message and the mark; no card.
  expect_identical(got$cases_1, "unit_m")
  expect_match(got$cards_1, "What unit are your sensor heights in?", fixed = TRUE)
  expect_false(grepl("verify_hpick", got$cards_1, fixed = TRUE))
  expect_false(grepl("look like metres", got$cards_1, fixed = TRUE))
  expect_match(got$cards_1, "They look like metres|looks like the value is in metres")
  expect_identical(lengths(regmatches(got$cards_1, gregexpr("color:var(--bs-danger)", got$cards_1, fixed = TRUE))), 1L)
  expect_false(grepl("First answer", got$checklist_1, fixed = TRUE))
  expect_identical(got$badge_1, 1L)
  expect_true("SENSOR_HEIGHT_SUSPICIOUS_UNIT" %in% got$flags_1$flag_code)
  # Metres: every height x 100, from the heights as submitted, in one line of the
  # record; the finding that prompted it is gone.
  expect_identical(got$set_1, "all_m")
  expect_equal(got$h_1, c(50, 200)); expect_equal(got$sub_1, c(0.5, 2))
  expect_identical(got$lines_1, "Metres")
  expect_false("SENSOR_HEIGHT_SUSPICIOUS_UNIT" %in% got$flags_2$flag_code)
  expect_match(got$cards_2, "Converted from metres to centimetres", fixed = TRUE)
  # Undo: back to the question, nothing converted, nothing in the record.
  expect_null(got$set_u)
  expect_identical(got$cases_u, "unit_m")
  expect_identical(got$lines_u, character(0))
  expect_match(got$cards_u, "They look like metres|looks like the value is in metres")
  # Metres again: the same heights, not stacked, and again one line.
  expect_identical(got$set_2, "all_m")
  expect_equal(got$h_2, c(50, 200))
  expect_identical(got$lines_2, "Metres")
  # Centimetres: the heights as submitted, the finding as it was.
  expect_null(got$set_cm)
  expect_equal(got$h_cm, c(0.5, 2))
  expect_true("SENSOR_HEIGHT_SUSPICIOUS_UNIT" %in% got$flags_cm$flag_code)
  expect_identical(got$flags_cm$severity[got$flags_cm$flag_code == "SENSOR_HEIGHT_SUSPICIOUS_UNIT"][1],
                   got$flags_1$severity[got$flags_1$flag_code == "SENSOR_HEIGHT_SUSPICIOUS_UNIT"][1])
  expect_match(got$cards_cm, "What unit are your sensor heights in?", fixed = TRUE)
  expect_match(got$checklist_cm, "Sensor height unit confirmed", fixed = TRUE)
})

test_that("Millimetres on a file with heights over 10 m converts all of them, from the heights as submitted (end to end)", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr", "openxlsx", "withr", "readxl"))
    skip_if_not_installed(p)
  skip_if_not(file.exists(testthat::test_path("fixtures", "ExamplePass.xlsx")))
  local_app_worker()
  p <- slip_file(c(2000, 150))
  got <- new.env()
  shiny::testServer(app_server, {
    check_slip_file(session, rv, p)
    got$cases <- cases_of(rv$height_detections)
    got$cards_1 <- paste(unlist(output$verify_cards), collapse = " ")
    got$sample_1 <- rv$height_sample
    got$flags_1 <- rv$flags
    bind_like_browser(session, input, got$cards_1)
    session$setInputs(heights_unit = "mm")
    session$setInputs(verify_apply = 1)
    got$set <- rv$sensor_height_convert
    expect_true(pump_until(session, function() run_finished(rv)), info = "the re-check did not finish")
    got$h <- rv$height_sample$Height
    got$flags_2 <- rv$flags
    session$setInputs(verify_step_back = 1)
    session$setInputs(confirm_step_back = 1)
    got$h_u <- rv$height_sample$Height
    session$close()
  })
  expect_identical(got$cases, "unit_mm")
  expect_match(got$cards_1, "It looks like the value is in millimetres (2000 mm = 200 cm)", fixed = TRUE)
  expect_identical(got$sample_1$Flagged, c(TRUE, FALSE))
  expect_false(grepl("verify_hpick", got$cards_1, fixed = TRUE))
  expect_identical(got$set, "all_mm")
  expect_equal(got$h, c(200, 15))                       # every height / 10
  expect_false("SENSOR_HEIGHT_SUSPICIOUS_UNIT" %in% got$flags_2$flag_code)
  expect_equal(got$h_u, c(2000, 150))
})
