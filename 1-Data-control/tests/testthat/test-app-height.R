# App-side height confirmation UI (app_server.R): the Verify cards, the checklist
# rows, the blanket cm-confirmation, and the pending-count that drives the badge
# and the build gate. These render htmltools tags, so we render to HTML and
# assert the expected inputs and copy are present.

skip_if_not_installed("shiny")

hd_fixture <- function() {
  meta <- data.frame(
    RAW_DATA_IDENTIFIER      = c("R1", "R2"),
    MICROCLIMATE_MEASUREMENT = c("TEMPERATURE", "SOIL_MOISTURE"),
    SENSOR_HEIGHT            = c(2980, 50),
    LOGGER_TYPE              = c("TMS4", "5TM"),
    LOGGER_BRAND             = NA_character_,
    stringsAsFactors = FALSE)
  mebr:::detect_height_confirmations(meta)
}

test_that("the fixture yields the two expected cases", {
  hd <- hd_fixture()
  expect_identical(vapply(hd, `[[`, "", "case"), c("sign", "unit_mm"))
})

test_that("the cards render an answer per card plus the unit question, with the hint under it", {
  # The heights that look like millimetres (or metres) are no card; the unit
  # question carries what the check found about them.
  hd <- hd_fixture()   # [1] sign, [2] unit_mm
  samp <- data.frame(Sensor = c("R1", "R2"),
                     Measurement = c("TEMPERATURE", "SOIL_MOISTURE"),
                     Height = c(2, 15), stringsAsFactors = FALSE)
  html <- as.character(mebr:::.app_verify_cards(list(), hd, has_heights = TRUE,
                                                height_table = samp))
  # The placement card offers a fix, so it answers in one fix-or-keep radio; the
  # unit slip has no radio of its own.
  expect_true(grepl("verify_hpick_1", html))
  expect_false(grepl("verify_hpick_2", html))
  expect_false(grepl("look like millimetres", html, fixed = TRUE))   # no card title
  expect_true(grepl("heights_unit", html))      # the blanket unit question
  expect_true(grepl("keep as entered", html))   # cm radio option copy
  expect_true(grepl("It looks like the value is in millimetres", html, fixed = TRUE))
  expect_true(grepl("placement", html))         # sign card title
  expect_true(grepl("TOMST", html))             # device note, under the unit question
  # The unit-question sample table renders the sampled heights (unsigned + signed).
  expect_true(grepl("Measurement", html))
})

test_that("a clean height-bearing submission shows only the unit question", {
  html <- as.character(mebr:::.app_verify_cards(list(), list(), has_heights = TRUE))
  expect_true(grepl("heights_unit", html))
  expect_false(grepl("verify_hconf_1", html))
  expect_false(grepl("verify_hpick_1", html))
})

test_that("the unit card offers a report-and-workbook build under 'not sure'", {
  html <- as.character(mebr:::.app_verify_cm_confirm_card(NULL, converted = NULL))
  expect_true(grepl("heights_review_only", html))   # the review-only build button
  expect_true(grepl("Build report and workbook", html))
})

test_that("a 'not sure' unit answer makes the banner offer a review-files build", {
  rv <- list(dl_kind = NULL, proc = NULL, mode = NULL, build_note = NULL,
    verdicts = c(X = "PASS"), sheet_detections = list(), has_heights = TRUE,
    height_detections = list(), geo_transforms = NULL, meta_preview = NULL,
    decimal_restore = FALSE,
    flags = data.frame(severity = character(0), flag_code = character(0),
                       sheet = character(0), column = character(0),
                       stringsAsFactors = FALSE))
  a <- mebr:::.banner_action(rv, uncertain_acked = TRUE, heights_confirmed = FALSE,
                             heights_unsure = TRUE)
  expect_identical(attr(a, "gate"), "height_unsure")
  h <- paste(as.character(a), collapse = " ")
  # What the submitter told us, not a statement about them.
  expect_match(h, "You indicated that you're not sure of the sensor height unit.",
               fixed = TRUE)
  expect_match(h, "Build report and workbook")
  expect_match(h, "review_as_submitted")             # a LIVE review build button
  expect_false(grepl("Build submission package", h)) # not the locked package button
  # Without the unsure answer, the gate points at the Review tab instead. The
  # banner has no control for this question, so it draws no Build button it
  # cannot enable.
  locked <- paste(as.character(mebr:::.banner_action(rv, uncertain_acked = TRUE,
    heights_confirmed = FALSE, heights_unsure = FALSE)), collapse = " ")
  expect_match(locked, "Confirm the unit of your sensor heights")
  expect_match(locked, "Go to the Review tab")
  expect_false(grepl("Build report and workbook", locked))
  expect_false(grepl("btn-locked", locked, fixed = TRUE))
})

test_that("the unit card drops 'as entered' once a convert has been applied", {
  samp <- data.frame(Sensor = "R1", Measurement = "TEMPERATURE", Height = 200,
                     stringsAsFactors = FALSE)
  pre  <- as.character(mebr:::.app_verify_cm_confirm_card(samp, converted = NULL))
  post <- as.character(mebr:::.app_verify_cm_confirm_card(samp, converted = "metres"))
  expect_true(grepl("keep as entered", pre))
  # After a convert the card is a summary, not a question: no radio, no "as entered".
  expect_false(grepl("keep as entered", post))
  expect_false(grepl("heights_unit", post))            # the interactive radio is gone
  expect_true(grepl("Undo the conversion", post))
  expect_true(grepl("Converted from metres", post))
  expect_true(grepl("value . 100", post))              # shows the arithmetic (x 100)
})

test_that("the flagged table header names the unit the values are read as", {
  hd <- hd_fixture()   # [1] sign, [2] unit_mm
  plain <- as.character(mebr:::.app_verify_card_height(hd[[1]], 1))
  expect_true(grepl("Centimetres \\(as submitted\\)", plain))
  expect_false(grepl("mebr-undo-convert", plain))     # no undo when nothing converted
  conv <- as.character(mebr:::.app_verify_card_height(hd[[1]], 1, converted = "metres"))
  expect_true(grepl(">Centimetres<", conv))           # converted values: plain "Centimetres"
  expect_false(grepl("as submitted", conv))
  expect_true(grepl("mebr-undo-convert", conv))        # undo offered on the triggered card
})

test_that("the unit summary drops its table when another card already shows one", {
  samp <- data.frame(Sensor = "R1", Location = "S", Measurement = "TEMPERATURE",
                     Height = 200, stringsAsFactors = FALSE)
  with_tbl <- as.character(mebr:::.app_verify_cm_confirm_card(samp, converted = "metres",
                                                              show_table = TRUE))
  no_tbl   <- as.character(mebr:::.app_verify_cm_confirm_card(samp, converted = "metres",
                                                              show_table = FALSE))
  expect_true(grepl("These are the heights now", with_tbl))
  expect_false(grepl("These are the heights now", no_tbl))   # no duplicate table
  expect_true(grepl("mebr-undo-convert", no_tbl))            # undo still offered
})

test_that(".app_active_height_detections never has the unit slips as cards", {
  # No card for heights that look like millimetres or metres, whether or not a
  # blanket convert is applied; they are the unit question's hint.
  hd <- hd_fixture()   # [1] sign, [2] unit_mm
  cases_of <- function(x) vapply(x, `[[`, "", "case")
  expect_identical(cases_of(mebr:::.app_active_height_detections(hd, NULL)), "sign")
  expect_identical(cases_of(mebr:::.app_active_height_detections(hd, "all_m")), "sign")
  expect_identical(cases_of(mebr:::.app_height_unit_hints(hd)), "unit_mm")
  expect_length(mebr:::.app_height_unit_hints(list()), 0L)
})

test_that("the gate does not deadlock on a unit slip that has no card", {
  hd <- hd_fixture()   # sign (idx 1) + unit_mm, which has no card
  rv <- list(verdicts = c(DS = "PASS"), has_heights = TRUE, height_detections = hd,
             sensor_height_convert = "all_m")
  # The sign card (index 1) is acked; the applied convert answers the unit
  # question -> gate satisfied. The unit_mm detection is no card, so it could
  # never be acknowledged and must not hold the gate.
  expect_false(mebr:::.app_heights_gate_open(rv, function(id)
    if (identical(id, "verify_hpick_1")) "keep"
    else if (identical(id, "heights_unit")) "" else FALSE))
  # The same with nothing applied: the unit question answered is all that is left.
  rv$sensor_height_convert <- NULL
  expect_false(mebr:::.app_heights_gate_open(rv, function(id)
    if (identical(id, "verify_hpick_1")) "keep"
    else if (identical(id, "heights_unit")) "cm" else FALSE))
})

test_that("the checklist shows a converted row after a blanket convert", {
  html <- as.character(mebr:::.app_verify_checklist(list(), has_heights = TRUE,
    converted = "metres"))
  expect_true(grepl("Sensor heights converted to centimetres", html))
  expect_true(grepl("Converted from metres", html))
  # ... and NOT the stale "choose the unit below" prompt.
  expect_false(grepl("Choose the unit below", html))
})

test_that("an applied convert satisfies the unit part of the height gate", {
  hd <- hd_fixture()
  # PASS + heights, unit unanswered, but a blanket convert applied -> the unit
  # question is answered; only the (still un-acked) cards keep the gate open.
  expect_identical(
    mebr:::.app_height_pending(hd, TRUE, c(TRUE, TRUE), NULL, converted = TRUE), 0L)
  expect_identical(
    mebr:::.app_height_pending(list(), TRUE, logical(0), NULL, converted = TRUE), 0L)
  # Without the applied convert, an unanswered unit still counts.
  expect_identical(
    mebr:::.app_height_pending(list(), TRUE, logical(0), NULL, converted = FALSE), 1L)
})

test_that("with no heights and no detections the cards output is NULL", {
  expect_null(mebr:::.app_verify_cards(list(), list(), has_heights = FALSE))
})

test_that("the checklist shows a row per card and the unit row, none for a unit slip", {
  hd <- hd_fixture()   # [1] sign, [2] unit_mm (no card)
  html <- as.character(mebr:::.app_verify_checklist(
    list(), height_detections = hd, has_heights = TRUE,
    height_on = FALSE, unit = NULL))
  expect_true(grepl("Confirm the sensor height unit", html))
  expect_true(grepl("Confirm a sensor&#39;s placement", html, fixed = TRUE) ||
                grepl("Confirm a sensor's placement", html, fixed = TRUE))
  # The heights that look like millimetres have no row, and the unit row does
  # not wait for a card about them.
  expect_false(grepl("millimetres", html))
  expect_false(grepl("First answer", html))
  expect_true(grepl("Choose the unit below.", html, fixed = TRUE))
  # Answering the unit question with "cm" flips its row to the confirmed state.
  html2 <- as.character(mebr:::.app_verify_checklist(
    list(), height_detections = hd, has_heights = TRUE,
    height_on = TRUE, unit = "cm"))
  expect_true(grepl("Sensor height unit confirmed", html2))
})

test_that("the checklist row says what a card's chosen fix will do", {
  # A placement card's fix moves the sensors to the other side of the surface
  # and converts nothing, so its row must not say "Will convert to centimetres".
  hd <- hd_fixture()   # [1] sign (soil moisture at +50), [2] unit_mm (no card)
  html <- as.character(mebr:::.app_verify_checklist(
    list(), height_detections = hd, has_heights = TRUE,
    height_on = FALSE, height_conv = TRUE, unit = "cm"))
  expect_match(html, "Will record these sensors below the surface", fixed = TRUE)
  # No card converts the unit: the unit question's answer does, and its row says
  # so ("Sensor heights will be converted").
  expect_false(grepl("Will convert to centimetres", html, fixed = TRUE))
  # Heights flagged below ground go the other way.
  hd[[1]]$values <- -50
  html2 <- as.character(mebr:::.app_verify_checklist(
    list(), height_detections = hd[1], has_heights = TRUE,
    height_on = FALSE, height_conv = TRUE, unit = "cm"))
  expect_match(html2, "Will record these sensors above the surface", fixed = TRUE)
  expect_false(grepl("Will convert to centimetres", html2, fixed = TRUE))
})

test_that("a placement card with sensors on both sides names no single side", {
  # A file that counts depth as positive puts its soil probe above ground and
  # its humidity sensor below, and both land on one placement card. The fix
  # moves each to its own other side, so naming one side would be wrong for the
  # other.
  meta <- data.frame(
    RAW_DATA_IDENTIFIER      = c("SM1", "RH1"),
    MICROCLIMATE_MEASUREMENT = c("SOIL_MOISTURE", "RELATIVE_HUMIDITY"),
    SENSOR_HEIGHT            = c(6, -15),
    LOGGER_TYPE              = c("TMS4", "HOBO"),
    LOGGER_BRAND             = NA_character_,
    stringsAsFactors = FALSE)
  hd <- mebr:::detect_height_confirmations(meta)
  expect_identical(vapply(hd, `[[`, "", "case"), "sign")
  html <- as.character(mebr:::.app_verify_checklist(
    list(), height_detections = hd, has_heights = TRUE,
    height_on = FALSE, height_conv = TRUE, unit = "cm"))
  expect_match(html, "Will move these sensors to the other side of the surface",
               fixed = TRUE)
  expect_false(grepl("(above|below) the surface", html))
  lbl <- mebr:::.app_sign_flip_label(hd[[1]])
  expect_false(grepl("(above|below) the surface", lbl))
  # One of each, so the example shows both moves.
  expect_match(lbl, "-15 becomes +15", fixed = TRUE)
  expect_match(lbl, "+6 becomes -6", fixed = TRUE)
})

test_that("the empty checklist message is honest about the verdict", {
  # PASS with nothing to confirm: the reassuring message is correct.
  pass <- as.character(mebr:::.app_verify_checklist(list(), all_pass = TRUE))
  expect_match(pass, "looks good")
  # FAIL with nothing to confirm HERE (the criticals are fix-in-file): must NOT
  # claim the submission looks good; must point to Findings instead.
  fail <- as.character(mebr:::.app_verify_checklist(list(), all_pass = FALSE))
  expect_false(grepl("looks good", fail))
  expect_match(fail, "Findings")
  expect_match(fail, "correct your file and upload it again")
})

test_that("the pending count sums un-ticked cards plus the unit question", {
  hd <- hd_fixture()
  # unit unanswered (NULL) -> +1; "cm" -> +0; both cards un-acked -> +2.
  expect_identical(mebr:::.app_height_pending(hd, TRUE, c(FALSE, FALSE), NULL), 3L)
  expect_identical(mebr:::.app_height_pending(hd, TRUE, c(TRUE, TRUE), "cm"), 0L)
  expect_identical(mebr:::.app_height_pending(hd, TRUE, c(TRUE, FALSE), NULL), 2L)
  # metres/mm stay pending until applied; unsure stays pending.
  expect_identical(mebr:::.app_height_pending(list(), TRUE, logical(0), "metres"), 1L)
  expect_identical(mebr:::.app_height_pending(list(), TRUE, logical(0), "cm"), 0L)
  # No heights at all -> nothing pending, whatever the unit reads.
  expect_identical(mebr:::.app_height_pending(list(), FALSE, logical(0), NULL), 0L)
})

test_that("the ack-flag reader maps each card to its answer", {
  hd <- hd_fixture()   # [1] sign, [2] unit_mm: only the sign card has radio buttons (unit_mm has no card)
  af <- mebr:::.app_verify_height_ack_flags(hd, function(id)
    if (identical(id, "verify_hpick_1")) "keep" else NULL)
  expect_identical(af, c(TRUE, FALSE))
  expect_identical(mebr:::.app_verify_height_ack_flags(list(), function(id) TRUE),
                   logical(0))
  # A card with nothing to fix still confirms with its one checkbox.
  rng <- hd[1]; rng[[1]]$case <- "range"
  expect_identical(mebr:::.app_verify_height_ack_flags(rng,
                     function(id) id == "verify_hconf_1"), TRUE)
})

test_that("a height card's fix and its confirmation cannot both be given", {
  # One radio button group per card makes the fix and the confirmation
  # exclusive. Otherwise, with two independent checkboxes, ticking both would
  # close the height gate (the confirmation counts as an answer) while a
  # conversion stayed staged: a Build would then drop the conversion the
  # submitter asked for, and an Apply would convert the values while the record
  # said the same heights were kept as submitted. Only the placement card offers
  # a fix (the heights that look like millimetres or metres are the unit
  # question's, with no card).
  hd <- hd_fixture()[1]   # the placement card
  html <- as.character(mebr:::.app_verify_card_height(hd[[1]], 1))
  expect_true(grepl("type=\"radio\" name=\"verify_hpick_1\"", html, fixed = TRUE))
  expect_true(grepl("value=\"fix\"", html, fixed = TRUE))
  expect_true(grepl("value=\"keep\"", html, fixed = TRUE))
  # No checkbox on a card that offers a fix, so there is nothing to tick twice.
  expect_false(grepl("type=\"checkbox\"", html, fixed = TRUE))
  expect_false(grepl("checked=", html, fixed = TRUE))  # nothing pre-selected
  # Each answer keeps its meaning: "fix" stages the fix and confirms nothing,
  # "keep" confirms and stages nothing.
  fix  <- function(id) if (identical(id, "verify_hpick_1")) "fix" else NULL
  keep <- function(id) if (identical(id, "verify_hpick_1")) "keep" else NULL
  expect_identical(mebr:::.app_verify_height_convert_flags(hd, fix), TRUE)
  expect_identical(mebr:::.app_verify_height_ack_flags(hd, fix), FALSE)
  expect_identical(mebr:::.app_verify_height_convert_flags(hd, keep), FALSE)
  expect_identical(mebr:::.app_verify_height_ack_flags(hd, keep), TRUE)
  # So the record of an Apply that moves the sensors cannot also claim they were kept.
  rv <- list(verdicts = c(DS = "PASS"), has_heights = TRUE, height_detections = hd)
  rec <- mebr:::.app_submitter_confirmations(rv, fix, sensor_height_convert = "sign_flip")
  answers <- vapply(rec, `[[`, "", "answer")
  expect_true("Yes, move them" %in% answers)
  expect_false(any(grepl("as entered$", answers)))
})

test_that("'Centimetres' after a card's own fix does not say nothing was changed", {
  # A card's fix (the move across the surface) applied in one step, then
  # "Centimetres" on the unit question before the build. Otherwise, the record
  # would say both "Flip the sign of the flagged sensor heights" and "No change.
  # Your sensor heights are kept as you submitted them.", each true when given
  # but odd together. (The heights that look like millimetres or metres have no
  # card and no fix of their own; only the unit question rescales them.)
  cm <- function(id) if (identical(id, "heights_unit")) "cm" else NULL
  rv <- list(verdicts = c(DS = "PASS"), has_heights = TRUE, height_detections = list())
  asked <- function(rec) {
    e <- Filter(function(e) identical(e$answer, "Centimetres"), rec)
    expect_length(e, 1L)
    e[[1]]$asked
  }
  # Nothing converted before: the plain confirmation stands.
  expect_identical(asked(mebr:::.app_submitter_confirmations(rv, cm)),
    "No change. Your sensor heights are kept as you submitted them.")
  for (done in list("sign_flip")) {
    rv$sensor_height_convert <- done
    a <- asked(mebr:::.app_submitter_confirmations(rv, cm,
                                                   sensor_height_convert = done))
    expect_false(grepl("No change. Your sensor heights", a, fixed = TRUE),
                 info = paste(done, collapse = "+"))
    expect_match(a, "flagged heights you chose to change", info = paste(done, collapse = "+"))
  }
  # The same at an Apply, where the argument holds only that step's answers and
  # the earlier conversion is on rv.
  rv$sensor_height_convert <- "sign_flip"
  a <- asked(mebr:::.app_submitter_confirmations(rv, cm))
  expect_match(a, "flagged heights you chose to change")
  # A unit token that no card gives (e.g., "unit_mm" passed by a caller) is not
  # a change "you chose" on a card.
  rv$sensor_height_convert <- "unit_mm"
  expect_identical(asked(mebr:::.app_submitter_confirmations(rv, cm)),
    "No change. Your sensor heights are kept as you submitted them.")
})

test_that("'Centimetres' given before a card's fix is reworded once the fix is in", {
  # The other order: "Centimetres" recorded at an earlier Apply, a card's fix at
  # a later one, then the build with "Centimetres" answered again. The answer is
  # held on rv (the session's state) over an Apply (rv$heights_unit_answer), so
  # the Apply of the fix reads it too. The question has one entry in the record
  # (one_answer = TRUE), and .app_merge_confirmations puts the newer words in
  # that entry, where it stood. Otherwise, the later entry, with the same answer
  # as the first, would be dropped as a duplicate, and the record would keep "No
  # change" next to the change.
  cm   <- function(id) if (identical(id, "heights_unit")) "cm" else NULL
  rv <- list(verdicts = c(DS = "PASS"), has_heights = TRUE, height_detections = list())
  merge <- mebr:::.app_merge_confirmations
  rec <- merge(NULL, mebr:::.app_submitter_confirmations(rv, cm))
  rv$sensor_height_convert <- "sign_flip"
  rec <- merge(rec, mebr:::.app_submitter_confirmations(rv, cm,
                                                        sensor_height_convert = "sign_flip"))
  rec <- merge(rec, mebr:::.app_submitter_confirmations(rv, cm,
                                                        sensor_height_convert = "sign_flip"),
               build = TRUE)
  answers <- vapply(rec, `[[`, "", "answer")
  expect_identical(sum(answers == "Centimetres"), 1L)
  # Still where it was first recorded, in its newer words.
  expect_identical(answers[1], "Centimetres")
  expect_match(rec[[1]]$asked, "flagged heights you chose to change")
  expect_false(any(grepl("No change. Your sensor heights",
                         vapply(rec, `[[`, "", "asked"), fixed = TRUE)))
  expect_true("Yes, move them" %in% answers)
  # With no answer held while the question is on screen (a step back from a
  # conversion clears metres or millimetres), the earlier "Centimetres" goes.
  rv$sensor_height_convert <- NULL
  gone <- merge(rec, mebr:::.app_submitter_confirmations(rv, function(id) NULL))
  expect_false("Centimetres" %in% vapply(gone, `[[`, "", "answer"))
  expect_true("Yes, move them" %in% vapply(gone, `[[`, "", "answer"))
})

test_that(".app_metadata_height_sample pulls a capped, NA-dropped sample", {
  md <- data.frame(RAW_DATA_IDENTIFIER = paste0("R", 1:10),
    MICROCLIMATE_MEASUREMENT = "TEMPERATURE",
    SENSOR_HEIGHT = c(1:9, NA), stringsAsFactors = FALSE)
  st <- list(norm = list(data = list(DS = list(Metadata = md))))
  s <- mebr:::.app_metadata_height_sample(st, "DS", n = 8L)
  expect_s3_class(s, "data.frame")
  expect_identical(nrow(s), 8L)                    # capped at n
  expect_identical(attr(s, "n_total"), 9L)         # the NA-height row is dropped
  # `Submitted` is the height as submitted (as clean left it, before any
  # conversion an Apply made), for the unit preview. With no state kept from
  # clean, as here, it is the height itself. `Flagged` marks the sensors the
  # check took for metres or millimetres, for the red heights in the unit
  # question's table.
  expect_identical(names(s), c("Sensor", "Logger", "Location", "Measurement", "Height",
                               "Submitted", "Flagged"))
  expect_identical(s$Submitted, s$Height)
  expect_false(any(s$Flagged))
  # No metadata sheet, or no height column -> NULL (card falls back to plain copy).
  expect_null(mebr:::.app_metadata_height_sample(
    list(norm = list(data = list(DS = list(People = md[1])))), "DS"))
})

test_that(".app_height_signed marks above-ground with + and below with -", {
  expect_identical(mebr:::.app_height_signed(c(15, -120, 0, NA)),
                   c("+15", "-120", "0", "NA"))
})

test_that("the sign card bolds above/below ground in its confirm label", {
  hd <- hd_fixture()   # [1] = sign: soil moisture at +50 -> above ground
  html <- as.character(mebr:::.app_verify_card_height(hd[[1]], 1))
  expect_true(grepl("<b>above ground</b>", html))
  expect_true(grepl("[+]50", html))    # the flagged height carries an explicit +
})

test_that(".app_height_unit_preview shows the before/after for each unit", {
  tbl <- data.frame(Sensor = "R1", Location = "SITE_A",
                    Measurement = "TEMPERATURE", Height = 2, stringsAsFactors = FALSE)
  html <- as.character(mebr:::.app_height_unit_preview(tbl))
  expect_true(grepl("Centimetres \\(as submitted\\)", html))   # names the as-is unit
  expect_true(grepl("Metres", html) && grepl("Millimetres", html))
  expect_true(grepl("SITE_A", html))        # the location shows when present
  expect_true(grepl(">200<", html))         # 2 x 100 (metres)
  expect_true(grepl(">0.2<", html))         # 2 / 10 (millimetres)
})

test_that("the flagged card leads with a count of the whole set and shows location", {
  md <- data.frame(RAW_DATA_IDENTIFIER = paste0("R", 1:12),
    MICROCLIMATE_MEASUREMENT = "SOIL_MOISTURE", SENSOR_HEIGHT = 15,
    LOGGER_TYPE = "5TM", LOGGER_BRAND = NA_character_, SITE_ID = "PLOT_1",
    stringsAsFactors = FALSE)
  hd   <- mebr:::detect_height_confirmations(md)
  sign <- Filter(function(d) d$case == "sign", hd)[[1]]
  expect_identical(nrow(sign$table), 12L)                 # the full set, NOT capped at 8
  expect_true("Location" %in% names(sign$table))
  html <- as.character(mebr:::.app_verify_card_height(sign, 1))
  expect_true(grepl("12 soil moisture sensors are recorded above ground", html))
  expect_true(grepl("PLOT_1", html))                      # location column in the table
  expect_true(grepl("mebr-htsearch", html))               # searchable (over 8 rows)
  expect_true(grepl("mebr-htwrap", html))
})

test_that("a sign card with heights on both sides names no side in its count line", {
  # Two humidity sensors below ground and two soil probes above it make one sign
  # card. Its count line names no side, which prevents it from reading "4
  # sensors are recorded where recorded.".
  md <- data.frame(RAW_DATA_IDENTIFIER = paste0("R", 1:4),
    MICROCLIMATE_MEASUREMENT = c("RELATIVE_HUMIDITY", "RELATIVE_HUMIDITY",
                                 "SOIL_MOISTURE", "SOIL_MOISTURE"),
    SENSOR_HEIGHT = c(-15, -15, 6, 6), LOGGER_TYPE = NA_character_,
    LOGGER_BRAND = NA_character_, stringsAsFactors = FALSE)
  hd   <- mebr:::detect_height_confirmations(md)
  sign <- Filter(function(d) d$case == "sign", hd)
  expect_length(sign, 1L)
  sign <- sign[[1]]
  expect_identical(sign$n, 4L)
  html <- as.character(mebr:::.app_verify_card_height(sign, 1))
  expect_true(grepl(">4 sensors are recorded on the unexpected side of the surface.<",
                    html, fixed = TRUE))
  expect_false(grepl("recorded where recorded", html, fixed = TRUE))
  # One sensor on each side.
  html1 <- as.character(mebr:::.app_verify_card_height(
    Filter(function(d) d$case == "sign",
           mebr:::detect_height_confirmations(md[c(1, 3), ]))[[1]], 1))
  expect_true(grepl(">2 sensors are recorded on the unexpected side of the surface.<",
                    html1, fixed = TRUE))
  # One side keeps naming it, with the measurement when there is one.
  one <- Filter(function(d) d$case == "sign",
                mebr:::detect_height_confirmations(md[1:2, ]))[[1]]
  expect_true(grepl(">2 relative humidity sensors are recorded below ground.<",
                    as.character(mebr:::.app_verify_card_height(one, 1)), fixed = TRUE))
})

test_that("a short flagged set is not wrapped in a search/scroll box", {
  md <- data.frame(RAW_DATA_IDENTIFIER = paste0("R", 1:3),
    MICROCLIMATE_MEASUREMENT = "SOIL_MOISTURE", SENSOR_HEIGHT = 15,
    LOGGER_TYPE = "5TM", LOGGER_BRAND = NA_character_, stringsAsFactors = FALSE)
  hd   <- mebr:::detect_height_confirmations(md)
  sign <- Filter(function(d) d$case == "sign", hd)[[1]]
  html <- as.character(mebr:::.app_verify_card_height(sign, 1))
  expect_false(grepl("mebr-htsearch", html))    # 3 rows -> no search box
})

test_that("the sign card offers a fix; the range card and a unit slip do not", {
  # The sign card offers the flip, because a lost minus sign is a fix the app
  # can make exactly. A range card offers nothing: there is no correction to
  # propose. The heights that look like millimetres or metres offer none either:
  # the unit question converts, from the heights as submitted.
  hd <- hd_fixture()   # [1]=sign, [2]=unit_mm
  sign_html <- as.character(mebr:::.app_verify_card_height(hd[[1]], 1))
  expect_true(grepl("verify_hpick_1", sign_html))
  expect_true(grepl("the surface instead", sign_html, fixed = TRUE))
  unit_html <- as.character(mebr:::.app_verify_card_height(hd[[2]], 2))
  expect_false(grepl("verify_hpick_2", unit_html))
  expect_false(grepl("divide by 10", unit_html))
  rng <- hd[[1]]; rng$case <- "range"
  rng_html <- as.character(mebr:::.app_verify_card_height(rng, 1))
  expect_false(grepl("verify_hpick_1", rng_html))
  expect_true(grepl("verify_hconf_1", rng_html))     # its one confirm box
})

test_that("the convert-case set is derived from the ticked convert boxes", {
  hd <- hd_fixture()   # [1]=sign, [2]=unit_mm
  expect_identical(mebr:::.app_height_convert_cases(hd, c(FALSE, FALSE)), character(0))
  # A ticked sign card contributes its own token, distinct from the unit
  # ones because the pipeline applies it differently.
  expect_identical(mebr:::.app_height_convert_cases(hd, c(TRUE, FALSE)), "sign_flip")
  # A unit slip is no card: a stray tick at its position stages nothing.
  expect_identical(mebr:::.app_height_convert_cases(hd, c(FALSE, TRUE)), character(0))
})

test_that("the convert-flag reader maps each card to its fix answer", {
  hd <- hd_fixture()[1]   # the placement card is the one card with a fix
  cf <- mebr:::.app_verify_height_convert_flags(hd, function(id)
    if (identical(id, "verify_hpick_1")) "fix" else NULL)
  expect_identical(cf, TRUE)
  expect_identical(mebr:::.app_verify_height_convert_flags(hd, function(id) NULL), FALSE)
})

test_that("a ticked convert enables the Apply-and-re-check footer on its own", {
  # No sheet items at all: the footer appears only because a convert is staged.
  live <- as.character(mebr:::.app_verify_footer(list(), height_convert = TRUE))
  expect_true(grepl("verify_apply", live))
  expect_null(mebr:::.app_verify_footer(list(), height_convert = FALSE))
})

test_that("a re-check in flight locks the footer button", {
  run <- as.character(mebr:::.app_verify_footer(list(), height_convert = TRUE,
                                                running = TRUE))
  expect_false(grepl("verify_apply", run))   # the clickable actionButton is gone
  expect_true(grepl("re-checking", run))     # ... replaced by the running state
  expect_true(grepl("spinner-border", run))
  expect_true(grepl("disabled", run))
})

test_that("the height confirm layer is active only on a PASS verdict", {
  expect_true(mebr:::.app_all_pass(c(DS = "PASS")))
  expect_false(mebr:::.app_all_pass(c(DS = "FAIL")))
  expect_false(mebr:::.app_all_pass(c(DS = "REJECTED")))
  expect_false(mebr:::.app_all_pass(c(A = "PASS", B = "FAIL")))
  expect_false(mebr:::.app_all_pass(NULL))
  expect_false(mebr:::.app_all_pass(character(0)))
})

test_that("the single height-gate predicate holds until confirmed, PASS-only", {
  hd <- hd_fixture()   # [1] sign, [2] unit_mm
  # PASS + heights + nothing ticked -> gate OPEN (build must be blocked).
  rvp <- list(verdicts = c(DS = "PASS"), has_heights = TRUE, height_detections = hd)
  expect_true(mebr:::.app_heights_gate_open(rvp, function(id) FALSE))
  # All cards acked AND the unit answered "cm" -> gate closed.
  expect_false(mebr:::.app_heights_gate_open(
    rvp, function(id) if (identical(id, "heights_unit")) "cm" else "keep"))
  # A card answered "fix" is staged, not confirmed: the gate holds until the
  # Apply and re-check has converted it.
  expect_true(mebr:::.app_heights_gate_open(
    rvp, function(id) if (identical(id, "heights_unit")) "cm" else "fix"))
  # A FAIL verdict deactivates the layer, so the gate is never open on a FAIL
  # (the build is blocked by the criticals instead).
  rvf <- list(verdicts = c(DS = "FAIL"), has_heights = TRUE, height_detections = hd)
  expect_false(mebr:::.app_heights_gate_open(rvf, function(id) FALSE))
  # A clean PASS with heights but no cards is still gated by the blanket unit question.
  rvc <- list(verdicts = c(DS = "PASS"), has_heights = TRUE, height_detections = list())
  expect_true(mebr:::.app_heights_gate_open(rvc, function(id) FALSE))
  expect_false(mebr:::.app_heights_gate_open(
    rvc, function(id) if (identical(id, "heights_unit")) "cm" else FALSE))
})

# ---------------------------------------------------------------------------
# The Review flow's step-back stack. Every applied decision is snapshotted so it
# can be reversed instantly instead of re-running the pipeline; the snapshot is
# display state + the decisions, never the timeseries.
# ---------------------------------------------------------------------------

test_that("a state snapshot captures the display fields AND the decisions", {
  rv <- list(verdicts = c(DS = "PASS"), flags = data.frame(a = 1),
             sheet_detections = list("x"), height_detections = list(),
             has_heights = TRUE, sheet_reclassify = c(Sheet1 = "METADATA"),
             sheet_drop = "Dup", decimal_restore = TRUE,
             sensor_height_convert = "all_m")
  s <- mebr:::.app_snapshot_state(rv, "sensor heights")
  expect_identical(s$label, "sensor heights")
  # Display fields ...
  expect_true(all(mebr:::.APP_STATE_SNAPSHOT_FIELDS %in% names(s$fields)))
  expect_identical(s$fields$verdicts, c(DS = "PASS"))
  # ... and the decisions that produced them, so a restore cannot leave the
  # screen and the config a build would use disagreeing.
  expect_identical(s$decisions$sheet_reclassify, c(Sheet1 = "METADATA"))
  expect_identical(s$decisions$sheet_drop, "Dup")
  expect_true(s$decisions$decimal_restore)
  expect_identical(s$decisions$sensor_height_convert, "all_m")
  # The timeseries is never in a snapshot - that is what makes this cheap.
  expect_false(any(grepl("norm|timeseries|data$", names(s$fields))))
})

test_that("the settled panel lists the decisions and offers a way back", {
  confs <- list(
    list(class = "changed_on_request", topic = "Sheet types", subject = "Veg",
         question = "q", answer = "Yes", asked = "Package Veg as Vegetation metadata.",
         stage = "reclassify_sheet"),
    list(class = "confirmed_as_is", topic = "Sensor heights", subject = "",
         question = "q", answer = "Correct as recorded", asked = "No change.",
         stage = NA_character_))
  html <- as.character(mebr:::.app_verify_settled_panel(confs, n_back = 2L))
  expect_true(grepl("What you confirmed", html))
  expect_true(grepl("You chose", html))
  expect_true(grepl("You confirmed as correct", html))
  expect_true(grepl("verify_step_back", html))     # the back control
  # With nothing on the stack there is nothing to go back to.
  expect_false(grepl("verify_step_back",
                     as.character(mebr:::.app_verify_settled_panel(confs, n_back = 0L))))
})

test_that("a snapshot carries the confirmation record, so stepping back rolls it back", {
  # Without `confirmations` in the snapshot, stepping back would re-open a
  # decision at the top of the Review tab while the same decision still showed
  # below it as already confirmed.
  expect_true("confirmations" %in% mebr:::.APP_STATE_SNAPSHOT_FIELDS)
  rv <- list(verdicts = c(DS = "PASS"), confirmations = list(
    list(class = "changed_on_request", topic = "Sheet types", subject = "Veg",
         question = "q", answer = "Yes", asked = "Package it.",
         stage = "reclassify_sheet")))
  s <- mebr:::.app_snapshot_state(rv, "sheet types")
  expect_length(s$fields$confirmations, 1L)
  # A snapshot taken with an empty record restores to empty, which is what makes
  # the "confirmed in an earlier step" block disappear on the way back.
  s0 <- mebr:::.app_snapshot_state(list(verdicts = c(DS = "PASS")), "x")
  expect_null(s0$fields$confirmations)
})

test_that("history entries read as history, the final record reads as settled", {
  cs <- list(list(class = "changed_on_request", topic = "Sheet types",
                  subject = "Veg", question = "q", answer = "Yes",
                  asked = "Package it.", stage = "reclassify_sheet"))
  live <- as.character(mebr:::.app_verify_checklist(list(), all_pass = TRUE,
                                                    n_back = 1L, confirmed = cs))
  expect_true(any(grepl("Confirmed in an earlier step", live)))
  expect_true(any(grepl("clock-rotate-left", live)))   # neutral, not a green tick
  expect_false(any(grepl("bs-success", live)))
  # The post-build record is settled, so it keeps the green ticks.
  expect_true(any(grepl("bs-success",
                        as.character(mebr:::.app_verify_settled_panel(cs, 1L)))))
})
