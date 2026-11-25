# The missing-height card has two answers: "{n} sensors have no height." then
# the table, then two radio buttons with "If all sensors have the same sensor
# height, fill it in here:" (the Height in centimetres box under it) or "I don't
# know the height, or these sensors have varying heights: I'll add the heights
# to my file". The second changes nothing and the Critical stays, but the
# question counts as answered, as the copied-series question's "Yes, or not
# sure: I'll correct my file" does. The number's validation, the record of a
# height entered and the pipeline half are in test-app-height-answer.R and
# test-height-critical.R.

skip_if_not_installed("shiny")
skip_if_not_installed("xml2")

mh_md <- function(meas, height = NA_real_, shield = NA_character_) {
  n <- length(meas)
  data.frame(META_ID = seq_len(n), RAW_DATA_IDENTIFIER = paste0("R", seq_len(n)),
             MICROCLIMATE_MEASUREMENT = meas, SENSOR_HEIGHT = rep_len(height, n),
             SENSOR_SHIELDING = shield, stringsAsFactors = FALSE)
}
mh_q <- function(...) mebr:::detect_missing_heights(list(Metadata = mh_md(...)))[[1]]
mh_html <- function(x) paste(as.character(x), collapse = " ")
mh_plain <- function(x) trimws(gsub("[[:space:]]+", " ", gsub("&#39;", "'",
  gsub("<[^>]+>", " ", mh_html(x), perl = TRUE), fixed = TRUE)))
mh_gets <- function(...) {
  v <- list(...)
  function(id) if (id %in% names(v)) v[[id]] else NULL
}
# Twelve temperature sensors, two of them without a shield answer (a height above
# 0 can be entered); the same with four soil-moisture sensors (it cannot).
mh_air <- function() mh_q(rep("TEMPERATURE", 12), shield = c(NA, NA, rep("YES", 10)))
mh_soil <- function() mh_q(c(rep("TEMPERATURE", 8), rep("SOIL_MOISTURE", 4)))
mh_one <- function() mh_q("TEMPERATURE", shield = "NO")

# The card's words, word for word.
LAB_FILL_MANY <- "If all sensors have the same sensor height, fill it in here:"
LAB_FILE_MANY <- paste("I don't know the height, or these sensors have varying heights:",
                       "I'll add the heights to my file")
LAB_FILL_ONE <- "Fill in its height here:"
LAB_FILE_ONE <- "I don't know the height: I'll add it to my file"
RESULT_FILE <- "Nothing in your file changed; the heights are still missing."
RESULT_ONE <- "Nothing in your file changed; the height is still missing."

# ---- the card ---------------------------------------------------------------------

test_that("the card leads with the matter only, then the table, then the two answers", {
  q <- mh_air()
  md <- mh_md(rep("TEMPERATURE", 12), shield = c(NA, NA, rep("YES", 10)))
  expect_identical(mebr:::.app_height_question(q), "12 sensors have no height.")
  expect_identical(mebr:::.app_height_question(mh_one()), "One sensor has no height.")
  expect_identical(mebr:::.app_height_question(list(n = 1234L)), "1,234 sensors have no height.")
  h <- mh_html(mebr:::.app_verify_card_missing_height(q, md))
  expect_match(h, "12 sensors have no height.", fixed = TRUE)
  # The old sentence is gone, from the lead and from the card.
  expect_false(grepl("If they all sit at the same height", h, fixed = TRUE))
  expect_false(grepl("enter it here; if not", h, fixed = TRUE))
  # The order: lead, the types, the table, the answers, the routes out.
  at <- function(x) regexpr(x, h, fixed = TRUE)[[1]]
  expect_lt(at("12 sensors have no height."), at("By measurement type"))
  expect_lt(at("By measurement type"), at("<table"))
  expect_lt(at("<table"), at(LAB_FILL_MANY))
  expect_lt(at(LAB_FILL_MANY), at("verify_height_value"))
  expect_lt(at("verify_height_value"), at("I don't know the height, or these"))
  expect_lt(at("I don't know the height, or these"), at("mebr-review-build"))
  # One radio, nothing picked, the two answers in this order, with these values.
  radios <- regmatches(h, gregexpr('<input type="radio"[^>]*>', h))[[1]]
  expect_length(radios, 2L)
  expect_true(all(grepl('name="verify_height_choice"', radios, fixed = TRUE)))
  expect_match(radios[1], 'value="fill"', fixed = TRUE)
  expect_match(radios[2], 'value="file"', fixed = TRUE)
  expect_false(any(grepl("checked", radios, fixed = TRUE)))
  expect_identical(unname(mebr:::.app_height_choice_labels(12L)),
                   c(LAB_FILL_MANY, LAB_FILE_MANY))
  expect_match(h, paste0("<span>", LAB_FILL_MANY, "</span>"), fixed = TRUE)
  expect_match(gsub("&#39;", "'", h, fixed = TRUE),
               paste0("<span>", LAB_FILE_MANY, "</span>"), fixed = TRUE)
})

test_that("one sensor gets the singular answers", {
  expect_identical(unname(mebr:::.app_height_choice_labels(1L)), c(LAB_FILL_ONE, LAB_FILE_ONE))
  h <- mh_html(mebr:::.app_verify_card_missing_height(mh_one()))
  expect_match(h, "One sensor has no height.", fixed = TRUE)
  expect_match(h, paste0("<span>", LAB_FILL_ONE, "</span>"), fixed = TRUE)
  expect_match(gsub("&#39;", "'", h, fixed = TRUE), paste0("<span>", LAB_FILE_ONE, "</span>"),
               fixed = TRUE)
  expect_false(grepl("If all sensors have the same sensor height", h, fixed = TRUE))
  expect_false(grepl("varying heights", h, fixed = TRUE))
  expect_false(grepl("Enter it here", h, fixed = TRUE))
})

test_that("the box and what goes with entering a height sit between the answers, shown once the first is picked", {
  q <- mh_air()
  h <- mh_html(mebr:::.app_verify_card_missing_height(q))
  doc <- xml2::read_html(paste0("<html><body>", h, "</body></html>"))
  # In the radio buttons' own group the box's panel sits between the two
  # answers: after the first option, before the second. Not inside an option:
  # the theme's rule for radio buttons (`.radio input`, bslib) reaches every
  # input inside one and would make the box a blank the size of a radio button.
  grp <- xml2::xml_find_all(doc, "//div[@class='shiny-options-group']/*")
  expect_identical(xml2::xml_attr(grp, "class"), c("radio", "shiny-panel-conditional", "radio"))
  expect_length(xml2::xml_find_all(doc, "//div[@class='radio']//input[@type='text']"), 0L)
  expect_length(xml2::xml_find_all(grp[[2]], ".//input[@id='verify_height_value']"), 1L)
  expect_match(xml2::xml_text(grp[[1]]), LAB_FILL_MANY, fixed = TRUE)
  expect_match(gsub("&#39;", "'", xml2::xml_text(grp[[3]]), fixed = TRUE), LAB_FILE_MANY, fixed = TRUE)
  # In a panel that shows only while the radio is on "fill" (the app's own way to
  # show what belongs to an answer: heights_unit == 'unsure').
  panel <- grp[[2]]
  expect_identical(xml2::xml_attr(panel, "data-display-if"),
                   "input.verify_height_choice == 'fill'")
  inside <- mh_plain(as.character(panel))
  expect_match(inside, "Height in centimetres", fixed = TRUE)
  # The help line, unchanged.
  expect_match(inside, paste("One number, in centimetres, as in the submission template: negative",
                             "below the soil surface, 0 at the surface, positive above it. We",
                             "record it only for the sensors that have no height; nothing else in",
                             "your file changes."), fixed = TRUE)
  # The box starts empty.
  expect_match(h, 'id="verify_height_value"[^>]*value=""')
  # The shield note, where a height above 0 can be entered, is under it too.
  expect_match(inside, "2 of them are temperature or humidity sensors with no SENSOR_SHIELDING",
               fixed = TRUE)
  # And where a soil sensor rules one out, it is nowhere on the card.
  hs <- mh_html(mebr:::.app_verify_card_missing_height(mh_soil()))
  expect_false(grepl("SENSOR_SHIELDING", hs, fixed = TRUE))
})

test_that("the TMS-4 warning is under the first answer, not above the table", {
  logged <- mh_md(rep(c("SOIL_MOISTURE", "TEMPERATURE", "TEMPERATURE", "TEMPERATURE"), 2))
  logged$LOGGER_CODE <- rep(c("94100001", "94100002"), each = 4)
  logged$RAW_DATA_IDENTIFIER <- paste0(rep(c("94100001", "94100002"), each = 4),
                                       c("_SM", "_T1", "_T2", "_T3"))
  q <- mebr:::detect_missing_heights(list(Metadata = logged))[[1]]
  expect_identical(q$n_loggers_several, 2L)
  h <- mh_html(mebr:::.app_verify_card_missing_height(q, logged))
  note <- mebr:::.app_height_several_note(q)
  at <- function(x) regexpr(x, h, fixed = TRUE)[[1]]
  expect_gt(at(note), at(LAB_FILL_MANY))
  expect_gt(at(note), at("verify_height_value"))
  expect_lt(at(note), at("I don't know the height, or these"))
  doc <- xml2::read_html(paste0("<html><body>", h, "</body></html>"))
  panel <- xml2::xml_find_first(doc, "//div[@data-display-if]")
  expect_match(mh_plain(as.character(panel)), note, fixed = TRUE)
})

# ---- reading the answer -----------------------------------------------------------

test_that("the radio is read as fill, file or none; the box counts only on fill", {
  q <- list(mh_air())
  choice <- function(...) mebr:::.app_height_choice(q, mh_gets(...))
  expect_identical(choice(), "")
  expect_identical(choice(verify_height_choice = "fill"), "fill")
  expect_identical(choice(verify_height_choice = "file"), "file")
  expect_identical(choice(verify_height_choice = "other"), "")
  expect_identical(choice(verify_height_choice = c("fill", "file")), "")
  expect_identical(choice(verify_height_choice = NA_character_), "")
  # No question open: a stale pick is nothing.
  expect_identical(mebr:::.app_height_choice(list(), mh_gets(verify_height_choice = "file")), "")
  text <- function(...) mebr:::.app_height_text(q, mh_gets(...))
  expect_identical(text(verify_height_choice = "fill", verify_height_value = " -6 "), "-6")
  # Text left in the box after the other answer was picked, or with nothing
  # picked, is not something the submitter gave.
  expect_identical(text(verify_height_choice = "file", verify_height_value = "-6"), "")
  expect_identical(text(verify_height_value = "-6"), "")
  expect_identical(text(verify_height_choice = "fill"), "")
  # So the number's own checks (test-app-height-answer.R) see nothing to refuse.
  expect_true(is.na(mebr:::.app_height_reading(text(verify_height_value = "abc"), q[[1]])$value))
  expect_null(mebr:::.app_height_reading(text(verify_height_value = "abc"), q[[1]])$problem)
  # The validation of the number is as it was once "fill" is picked.
  rd <- mebr:::.app_height_reading(text(verify_height_choice = "fill",
                                        verify_height_value = "15"), mh_soil())
  expect_true(is.na(rd$value))
  expect_identical(rd$kind, "side")
  expect_identical(mebr:::.app_height_reading("-6", mh_soil())$value, -6)
})

# ---- the checklist row, the badge, the footer ----------------------------------------

test_that("the open row says 'Choose an answer below.' for one and for several sensors", {
  row <- function(q, ...) mh_plain(mebr:::.app_verify_checklist(
    list(), all_pass = FALSE, missing_height_detections = list(q), ...))
  many <- row(mh_air(), height_text = "")
  expect_match(many, "Enter the height of the 12 sensors with no height Choose an answer below.",
               fixed = TRUE)
  one <- row(mh_one(), height_text = "")
  expect_match(one, "Enter the height of the sensor with no height Choose an answer below.",
               fixed = TRUE)
  for (r in c(many, one)) {
    expect_false(grepl("Enter it below", r, fixed = TRUE))
    expect_false(grepl("enter it below", r, fixed = TRUE))
    expect_false(grepl("add the heights to your file and upload it again", r, fixed = TRUE))
  }
  # "fill" picked and the box still empty: still open, the same line.
  expect_match(row(mh_air(), height_text = "", height_choice = "fill"), "Choose an answer below.",
               fixed = TRUE)
})

test_that("the file answer is an answered row that says nothing changed", {
  row <- function(q, choice) mh_html(mebr:::.app_verify_checklist(
    list(), all_pass = FALSE, missing_height_detections = list(q), height_text = "",
    height_choice = choice))
  many <- row(mh_air(), "file")
  expect_match(mh_plain(many), paste(LAB_FILE_MANY, RESULT_FILE), fixed = TRUE)
  expect_false(grepl("Choose an answer below.", many, fixed = TRUE))
  expect_false(grepl("fa-circle-check|Height entered", many))      # no tick: nothing is applied
  expect_match(many, "circle-dot", fixed = TRUE)                    # the warning marker of the other "leave it to the file" rows
  one <- row(mh_one(), "file")
  expect_match(mh_plain(one), paste(LAB_FILE_ONE, RESULT_ONE), fixed = TRUE)
  # A number with "fill" is the row it was.
  fill <- mh_plain(mebr:::.app_verify_checklist(
    list(), all_pass = FALSE, missing_height_detections = list(mh_air()),
    height_text = "-5", height_choice = "fill"))
  expect_match(fill, "Height entered for the 12 sensors with no height", fixed = TRUE)
  expect_match(fill, "We'll record it as -5 cm when you apply below.", fixed = TRUE)
})

test_that("the file answer takes the question off the badge and stages nothing", {
  q <- list(mh_air())
  rv <- list(verdicts = c(X = "FAIL"), dl_kind = NULL, sheet_detections = list(),
             missing_height_detections = q, flags = data.frame())
  count <- function(...) mebr:::.app_review_badge_count(rv, mh_gets(...))
  expect_identical(count(), 1L)
  expect_identical(count(verify_height_choice = "file"), 0L)
  # "fill" with nothing in the box is still open; a number is the Apply that is left.
  expect_identical(count(verify_height_choice = "fill"), 1L)
  expect_identical(count(verify_height_choice = "fill", verify_height_value = "-5"), 1L)
  # A number left in the box under the other answer is not an Apply waiting.
  expect_identical(count(verify_height_choice = "file", verify_height_value = "-5"), 0L)
  # Not open, so not among the questions a "build anyway" record says were open,
  # and not among the answers waiting on Apply.
  g <- mh_gets(verify_height_choice = "file")
  expect_identical(mebr:::.app_review_open_titles(rv, g), character(0))
  expect_identical(mebr:::.app_review_unapplied_titles(rv, g), character(0))
  expect_identical(mebr:::.app_review_open_titles(rv, mh_gets()),
                   "Enter the height of the 12 sensors with no height")
  # The other questions on the tab still count.
  rv$licence_detections <- list(list(key = "No", value = "No"))
  expect_identical(mebr:::.app_review_badge_count(rv, g), 1L)
})

test_that("the footer offers the report build, not a disabled Apply, after the file answer", {
  foot <- function(...) mh_html(mebr:::.app_verify_footer(list(), n_heights = 1L, ...))
  # Before an answer is picked, the hint is the one the other questions use.
  open <- foot(height_text = "")
  expect_match(open, "Answer the question above to apply your answer.", fixed = TRUE)
  expect_false(grepl("Enter the height above", open, fixed = TRUE))
  done <- foot(height_text = "", height_declined = TRUE, height_detection = mh_air())
  expect_false(grepl("Enter the height above|Answer the question above", done))
  expect_false(grepl("verify_apply", done, fixed = TRUE))
  expect_false(grepl("disabled", done, fixed = TRUE))
  expect_match(done, 'id="unit_review_only"', fixed = TRUE)
  expect_match(done, "Build report and workbook", fixed = TRUE)
  expect_match(done, "No submission package.", fixed = TRUE)
  # The line under the answer, with no other question open.
  nothing_many <- paste("You chose to add the heights to your file, so there is nothing to apply",
                        "here. You can build the report and workbook now, and upload your file",
                        "again once the heights are in it.")
  nothing_one <- paste("You chose to add the height to your file, so there is nothing to apply",
                       "here. You can build the report and workbook now, and upload your file",
                       "again once the height is in it.")
  expect_identical(mebr:::.app_height_footer_line(12L), nothing_many)
  expect_identical(mebr:::.app_height_footer_line(1L), nothing_one)
  expect_match(mh_plain(done), nothing_many, fixed = TRUE)
  expect_match(mh_plain(foot(height_text = "", height_declined = TRUE,
                             height_detection = mh_one())), nothing_one, fixed = TRUE)
  # With another question still open, they can still be answered and applied.
  more_many <- paste("You chose to add the heights to your file. You can still answer the other",
                     "questions above and apply them, or build the report and workbook now.")
  more_one <- paste("You chose to add the height to your file. You can still answer the other",
                    "questions above and apply them, or build the report and workbook now.")
  expect_identical(mebr:::.app_height_footer_line(12L, others = TRUE), more_many)
  expect_identical(mebr:::.app_height_footer_line(1L, others = TRUE), more_one)
  more <- foot(height_text = "", height_declined = TRUE, n_licences = 1L,
               height_detection = mh_air())
  expect_match(mh_plain(more), more_many, fixed = TRUE)
  expect_false(grepl("nothing to apply here", more, fixed = TRUE))
  expect_false(grepl("verify_apply", more, fixed = TRUE))
  expect_match(more, 'id="unit_review_only"', fixed = TRUE)
  expect_match(mh_plain(foot(height_text = "", height_declined = TRUE, n_licences = 1L,
                             height_detection = mh_one())), more_one, fixed = TRUE)
  # With another answer ready, Apply is live and applies it.
  ready <- foot(height_text = "", height_declined = TRUE, n_licences = 1L, licence_answered = TRUE)
  expect_match(ready, "verify_apply", fixed = TRUE)
  expect_false(grepl("disabled", ready, fixed = TRUE))
  # A height that fits is the Apply it was.
  fit <- foot(height_text = "-5")
  expect_match(fit, "verify_apply", fixed = TRUE)
  # The other answers that apply nothing do not call the height one still to answer.
  unk <- foot(height_text = "", height_declined = TRUE, n_units = 1L, unit_unknown = TRUE)
  expect_match(unk, "We can't package a submission without the unit. You can still build the report",
               fixed = TRUE)
  unk_open <- foot(height_text = "", n_units = 1L, unit_unknown = TRUE)
  expect_match(unk_open, "You can still answer the other questions above and apply them",
               fixed = TRUE)
})

# ---- the record ---------------------------------------------------------------------

mh_rec <- function(q, get = mh_gets(), ...) {
  rv <- list(verdicts = c(X = "FAIL"), missing_height_detections = list(q))
  mebr:::.app_submitter_confirmations(rv, get, record_geo = FALSE, ...)
}
mh_file <- mh_gets(verify_height_choice = "file")
mh_entries <- function(rec) Filter(function(e) identical(e$topic, "Sensor heights"), rec)

test_that("the file answer is recorded with the card's question, its label and the decided result", {
  e <- mh_entries(mh_rec(mh_air(), mh_file))
  expect_length(e, 1L)
  expect_identical(e[[1]]$class, "settle_in_file")
  expect_identical(e[[1]]$question, "12 sensors have no height.")
  expect_identical(e[[1]]$answer, LAB_FILE_MANY)
  expect_identical(e[[1]]$asked, RESULT_FILE)
  expect_identical(e[[1]]$subject, "the sensors with no height")
  expect_true(is.na(e[[1]]$stage))
  expect_true(e[[1]]$one_answer)
  expect_true(is.null(e[[1]]$lead) || isTRUE(e[[1]]$lead))
  one <- mh_entries(mh_rec(mh_one(), mh_file))
  expect_identical(one[[1]]$question, "One sensor has no height.")
  expect_identical(one[[1]]$answer, LAB_FILE_ONE)
  expect_identical(one[[1]]$subject, "the sensor with no height")
  expect_identical(one[[1]]$asked, RESULT_ONE)
  # The Review tab's line: "You chose: {the label}", then what happened.
  lines <- mh_plain(mebr:::.app_confirmation_lines(e))
  expect_match(lines, paste0("You chose: ", LAB_FILE_MANY), fixed = TRUE)
  expect_match(lines, paste("Sensor heights (the sensors with no height) ·", RESULT_FILE),
               fixed = TRUE)
  # In the PDF's block of the questions left to the file, which knows the class.
  expect_length(mebr:::.record_unknown_classes(e), 0L)
  # Not picked, or the other answer: no entry.
  expect_length(mh_entries(mh_rec(mh_air(), mh_gets())), 0L)
  expect_length(mh_entries(mh_rec(mh_air(), mh_gets(verify_height_choice = "fill"))), 0L)
  # No question on the page: a stale pick records nothing.
  expect_length(mh_entries(mebr:::.app_submitter_confirmations(
    list(verdicts = c(X = "FAIL")), mh_file, record_geo = FALSE)), 0L)
})

test_that("a height entered later, or the other pick, takes the file answer's place in the record", {
  first <- mh_rec(mh_air(), mh_file)
  # Given again in the same words (an Apply, then the build): one entry.
  again <- mebr:::.app_merge_confirmations(first, mh_rec(mh_air(), mh_file), build = TRUE)
  expect_length(mh_entries(again), 1L)
  # The question is back with its radio cleared after a re-check: the record
  # keeps the answer, the list of earlier answers on the page leaves it out.
  rv <- list(verdicts = c(X = "FAIL"), missing_height_detections = list(mh_air()))
  expect_length(mh_entries(mebr:::.app_earlier_still_settled(first, rv, mh_gets())), 0L)
  expect_length(mh_entries(mebr:::.app_earlier_still_settled(first, rv, mh_file)), 1L)
  expect_length(mh_entries(first), 1L)
  # Answered with a height afterwards, the "file" entry is withdrawn, so the
  # record never says both.
  fill <- mh_rec(mh_air(), mh_gets(verify_height_choice = "fill"), height_answer = -6,
                 height_answer_n = 12L)
  expect_identical(attr(fill, "withdrawn"), "one|Sensor heights|missing_height")
  merged <- mebr:::.app_merge_confirmations(first, fill)
  e <- mh_entries(merged)
  expect_length(e, 1L)
  expect_identical(e[[1]]$answer, "-6 cm")
  expect_identical(e[[1]]$asked,
                   "Record -6 cm as the height of every sensor whose height was missing.")
  # The same when "fill" is picked on the page and nothing is applied yet.
  pick <- mh_rec(mh_air(), mh_gets(verify_height_choice = "fill"))
  expect_length(mh_entries(mebr:::.app_merge_confirmations(first, pick)), 0L)
  # And at the build, with the height held on rv and the question gone: the
  # height is the one entry.
  built <- mebr:::.app_submitter_confirmations(
    list(verdicts = c(X = "PASS"), height_answer = -6, height_answer_n = 12L), mh_gets(),
    height_answer = -6, height_answer_n = 12L, record_geo = FALSE)
  b <- mh_entries(mebr:::.app_merge_confirmations(first, built, build = TRUE))
  expect_length(b, 1L)
  expect_identical(b[[1]]$answer, "-6 cm")
  # A build with the height held on rv but not passed (the question is gone, and
  # a file answer given earlier is not in `new`) still withdraws the file answer.
  held <- mebr:::.app_submitter_confirmations(
    list(verdicts = c(X = "PASS"), height_answer = -6), mh_gets(), record_geo = FALSE)
  expect_identical(attr(held, "withdrawn"), "one|Sensor heights|missing_height")
})

test_that("a height entered is recorded as it was, and the build still says so", {
  e <- mh_entries(mh_rec(mh_air(), mh_gets(verify_height_choice = "fill"), height_answer = 15,
                         height_answer_n = 12L))
  expect_length(e, 1L)
  expect_identical(e[[1]]$class, "changed_on_request")
  expect_identical(e[[1]]$answer, "15 cm")
  expect_identical(e[[1]]$question, paste("Some sensors have no height. If they all sit at the",
                                          "same height, what is it, in centimetres?"))
  expect_identical(e[[1]]$asked,
                   "Record 15 cm as the height of every sensor whose height was missing.")
  one <- mh_entries(mh_rec(mh_one(), mh_gets(verify_height_choice = "fill"), height_answer = 15,
                           height_answer_n = 1L))
  expect_identical(one[[1]]$asked,
                   "Record 15 cm as the height of the sensor whose height was missing.")
})

test_that("section 6 of the PDF lists the file answer among the questions settled in the file", {
  skip_if_not_installed("kableExtra")
  rmd <- testthat::test_path("..", "..", "inst", "report", "pipeline_report.Rmd")
  skip_if_not(file.exists(rmd), "package sources not available")
  src <- readLines(rmd, warn = FALSE)
  from <- grep("^```[{]r submitter-confirmations", src)
  to <- from + grep("^```$", src[(from + 1L):length(src)])[1]
  env <- new.env(parent = asNamespace("mebr"))
  env$params <- list(submitter_confirmations = mh_entries(mh_rec(mh_air(), mh_file)),
                     package_built = FALSE, in_app = TRUE, transformations = data.frame())
  out <- utils::capture.output(eval(parse(text = src[(from + 1L):(to - 1L)]), envir = env))
  txt <- gsub("[[:space:]]+", " ", paste(out, collapse = " "))
  expect_match(txt, "Questions you chose to settle in your file", fixed = TRUE)
  expect_match(txt, "12 sensors have no height.", fixed = TRUE)
  expect_match(txt, LAB_FILE_MANY, fixed = TRUE)
  expect_match(txt, RESULT_FILE, fixed = TRUE)
})

# ---- in the app ---------------------------------------------------------------------

test_that("in the app the file answer drops the badge, changes nothing and offers the report", {
  for (p in c("shiny", "bslib", "DT")) skip_if_not_installed(p)
  withr::local_options(mebr.temp_root = withr::local_tempdir())
  q <- list(mh_air())
  got <- new.env()
  shiny::testServer(app_server, {
    rv$verdicts <- c(X = "FAIL")
    rv$missing_height_detections <- q
    session$flushReact()
    got$cards <- paste(unlist(output$verify_cards), collapse = " ")
    got$check0 <- paste(unlist(output$verify_checklist), collapse = " ")
    got$foot0 <- paste(unlist(output$verify_footer), collapse = " ")
    got$badge0 <- paste(unlist(output$verify_tab_badge), collapse = " ")
    session$setInputs(verify_height_choice = "file")
    got$check1 <- paste(unlist(output$verify_checklist), collapse = " ")
    got$foot1 <- paste(unlist(output$verify_footer), collapse = " ")
    got$badge1 <- paste(unlist(output$verify_tab_badge), collapse = " ")
    # A number typed under the other answer does not make an Apply.
    session$setInputs(verify_height_value = "-6")
    got$foot2 <- paste(unlist(output$verify_footer), collapse = " ")
    # Nothing to apply: pressing the old Apply does nothing, nothing is recorded as applied.
    session$setInputs(verify_apply = 1)
    got$idle <- is.null(rv$proc) && !length(rv$history) && is.null(rv$height_answer)
    # Back to the first answer, with the number: it is the answer now.
    session$setInputs(verify_height_choice = "fill")
    got$check3 <- paste(unlist(output$verify_checklist), collapse = " ")
    got$foot3 <- paste(unlist(output$verify_footer), collapse = " ")
    got$badge3 <- paste(unlist(output$verify_tab_badge), collapse = " ")
    session$close()
  })
  expect_match(got$cards, LAB_FILL_MANY, fixed = TRUE)
  expect_match(got$check0, "Choose an answer below.", fixed = TRUE)
  expect_match(got$foot0, "Answer the question above to apply your answer.", fixed = TRUE)
  expect_match(got$badge0, ">1<", fixed = TRUE)
  expect_match(gsub("&#39;", "'", got$check1, fixed = TRUE), RESULT_FILE, fixed = TRUE)
  expect_match(got$foot1, "unit_review_only", fixed = TRUE)
  expect_match(got$foot1, "You chose to add the heights to your file, so there is nothing to apply here.",
               fixed = TRUE)
  expect_false(grepl("verify_apply", got$foot1, fixed = TRUE))
  expect_identical(got$badge1, "")
  expect_match(got$foot2, "unit_review_only", fixed = TRUE)
  expect_true(got$idle)
  expect_match(got$check3, "Height entered for the 12 sensors with no height", fixed = TRUE)
  expect_match(got$foot3, "verify_apply", fixed = TRUE)
  expect_match(got$badge3, ">1<", fixed = TRUE)
})
