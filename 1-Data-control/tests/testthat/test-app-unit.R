# The in-app unit resolution (app_server.R): the card, the answer, the gate.
#
# Two halves of this feature were written apart from each other - detect_unit.R
# asks the question, .apply_unit_answers writes the answer - and they agree only
# because they derive the group key the same way. The first test here is the one
# that matters most: it takes a real detection, builds the answer exactly as the
# app does, and checks the pipeline writes it. If those two ever drift, every
# answer a submitter gives becomes a silent no-op, and the app will keep asking
# a question it has already been told the answer to.

skip_if_not_installed("shiny")

md <- function(meas, unit, rdi = paste0("R", seq_along(meas))) {
  data.frame(RAW_DATA_IDENTIFIER = rdi, MICROCLIMATE_MEASUREMENT = meas,
             UNIT = unit, stringsAsFactors = FALSE)
}
ts <- function(values, rdi = "R1") {
  data.frame(RAW_DATA_IDENTIFIER = rep(rdi, length(values)),
             VALUE = values, stringsAsFactors = FALSE)
}
sheets_of <- function(metadata, timeseries = NULL) {
  s <- list(Metadata = metadata)
  if (!is.null(timeseries)) s[["Raw time series data"]] <- timeseries
  s
}
ask <- function(metadata, timeseries = NULL)
  detect_unit_confirmations(sheets_of(metadata, timeseries))
# A stand-in for Shiny's input: `gets("verify_unit_1" = "Count")`.
gets <- function(...) {
  v <- list(...)
  function(id) if (id %in% names(v)) v[[id]] else NULL
}
html_of <- function(x) paste(as.character(x), collapse = " ")


test_that("the key the app answers with is the key the pipeline writes against", {
  # The contract between detect_unit.R and .apply_unit_answers, end to end and
  # without a pipeline run: detect the question, build the answer the way the
  # Apply observer does, and confirm the unit lands in METADATA.
  sheets <- sheets_of(md(rep("SOIL_MOISTURE", 2), c(NA_character_, "%")),
                      ts(c(2000, 2400)))
  d <- detect_unit_confirmations(sheets)
  expect_identical(length(d), 1L)

  picks <- mebr:::.app_unit_picks(d, gets("verify_unit_1" = "Count"))
  answers <- mebr:::.app_unit_answers_vec(d, picks)
  expect_identical(names(answers), "SOIL_MOISTURE|blank")

  out <- mebr:::.apply_unit_answers(list(norm = list(DS = sheets)), answers)
  expect_identical(out$norm$DS$Metadata$UNIT, c("Count", "%"))
})

test_that("two questions on one submission are answered independently", {
  # A submission can raise more than one question, and the positional card ids
  # (verify_unit_1, verify_unit_2) are the only thing tying an answer to its
  # group.
  d <- ask(md(rep("SOIL_MOISTURE", 2), c(NA_character_, "CELSIUS")), ts(c(30, 40)))
  expect_identical(length(d), 2L)
  picks <- mebr:::.app_unit_picks(
    d, gets("verify_unit_1" = "m3/m3", "verify_unit_2" = "%"))
  answers <- mebr:::.app_unit_answers_vec(d, picks)
  expect_identical(answers[["SOIL_MOISTURE|blank"]], "m3/m3")
  expect_identical(answers[["SOIL_MOISTURE|contradiction"]], "%")
})

test_that("\"I don't know\" is an answer, but not one that is sent on", {
  d <- ask(md("SOIL_MOISTURE", NA_character_), ts(c(30, 40)))
  picks <- mebr:::.app_unit_picks(d, gets("verify_unit_1" = "unknown"))
  # Nothing to write: the pipeline would ignore it, and passing it through would
  # put an answer in the record that changed nothing.
  expect_length(mebr:::.app_unit_answers_vec(d, picks), 0L)
  # ... but the question is not resolved either, so it still blocks.
  expect_true(mebr:::.app_units_gate_open(
    list(verdicts = c(X = "PASS"), unit_detections = d),
    gets("verify_unit_1" = "unknown")))
  expect_true(mebr:::.app_units_unknown(picks))
})

test_that("an unanswered question counts, an answered one does not", {
  d <- ask(md(rep("SOIL_MOISTURE", 2), c(NA_character_, "CELSIUS")), ts(c(30, 40)))
  expect_identical(mebr:::.app_unit_unanswered(
    mebr:::.app_unit_picks(d, gets())), 2L)
  expect_identical(mebr:::.app_unit_unanswered(
    mebr:::.app_unit_picks(d, gets("verify_unit_1" = "%"))), 1L)
  expect_identical(mebr:::.app_unit_unanswered(
    mebr:::.app_unit_picks(d, gets("verify_unit_1" = "%", "verify_unit_2" = "%"))), 0L)
  expect_identical(mebr:::.app_unit_unanswered(character(0)), 0L)
})


# ---- the card ---------------------------------------------------------------

test_that("the card asks the question, shows their own values, and offers a way out", {
  d <- ask(md("SOIL_MOISTURE", NA_character_), ts(c(2000, 2400, 2800)))
  h <- html_of(mebr:::.app_verify_card_unit(d[[1]], 1L))
  expect_match(h, "verify_unit_1")
  expect_match(h, "What unit are your soil moisture values in")
  expect_match(h, "2,800|2800")                  # the values they submitted
  expect_match(h, "I don&#39;t know|I don't know")
  expect_match(h, "R1")                          # which sensors it covers
  # The suggestion is present WITH its reasoning, not on its own.
  expect_match(h, "raw counts")
  expect_match(h, "this is what your values look like")
  # The card can only change the unit, so it must not let a submitter "fix" a
  # sensor whose MEASUREMENT is the wrong half of the pair.
  expect_match(h, "only changes the unit")
  expect_match(h, "correct that in your file instead")
  # What "I don't know" means is said in the footer and the checklist row. Said
  # here as well, it would make three copies of one explanation on one screen.
  expect_false(grepl("cannot package a submission", h))
})

test_that("a measurement with one allowed unit gets the plain option, no marker", {
  # When a measurement has only one allowed unit (e.g., % for relative
  # humidity), the unit card shows that unit as a plain option, without the
  # marker "- this is what your values look like". There the marker would only
  # repeat the one unit the measurement is reported in and say nothing about the
  # measurements. The card still gives the reason for the suggestion ("only ever
  # reported in %"). Otherwise, the card for soil probes recorded as relative
  # humidity would show "Percent - this is what your values look like", as if
  # the measurements confirmed it. With several allowed units the marker stays,
  # because the suggestion then comes from the measurements.
  d <- ask(md("RELATIVE_HUMIDITY", "CELSIUS"), ts(c(40, 55, 70)))
  h <- html_of(mebr:::.app_verify_card_unit(d[[1]], 1L))
  expect_match(h, "Percent")
  expect_false(grepl("this is what your values look like", h))
  expect_match(h, "only ever reported in %", fixed = TRUE)
  expect_match(h, "only changes the unit")
})

test_that("the values line names measurements, not \"values\", and shows some", {
  # This prevents a vague line such as "24 values ... with 15 in the middle"
  # (values of what, and middle in what sense). The line names measurements and
  # gives real numbers.
  d <- ask(md("TEMPERATURE", NA_character_), ts(c(11, 12.5, 15, 17, 19)))
  h <- html_of(mebr:::.app_verify_card_unit(d[[1]], 1L))
  expect_match(h, "This sensor recorded 5 measurements, from 11 to 19")
  expect_match(h, "typically around 15")
  expect_match(h, "For example: 11, 12.5")
  expect_false(grepl("in the middle", h, fixed = TRUE))

  # Several sensors say so, and say how many.
  v <- list(n = 400L, min = 1, max = 9, median = 5, sample = c(1, 5, 9))
  many <- html_of(mebr:::.app_unit_values_line(v, n_sensors = 12L))
  expect_match(many, "These 12 sensors recorded 400 measurements")
  one <- html_of(mebr:::.app_unit_values_line(
    list(n = 1L, min = 3, max = 3, median = 3, sample = 3), n_sensors = 1L))
  expect_match(one, "1 measurement,")            # not "1 measurements"
})

test_that("nothing is pre-selected, so the gate cannot open by itself", {
  # A pre-selected radio would satisfy the gate before the submitter answered
  # anything, which is the one thing this card exists to prevent.
  d <- ask(md("SOIL_MOISTURE", NA_character_), ts(c(2000, 2400)))
  h <- html_of(mebr:::.app_verify_card_unit(d[[1]], 1L))
  expect_false(grepl("checked", h, fixed = TRUE))
})

test_that("a contradiction card says what the file claims and why it cannot be", {
  d <- ask(md("SOIL_MOISTURE", "CELSIUS"), ts(c(30, 40)))
  h <- html_of(mebr:::.app_verify_card_unit(d[[1]], 1L))
  expect_match(h, "CELSIUS")
  expect_match(h, "cannot measure soil moisture")
  # What the file records and why it cannot be is enough.
  expect_false(grepl("wrong scale", h, fixed = TRUE))
})

test_that("one unit spelled three ways is offered once", {
  # CELSIUS, the degree sign and a bare C are one unit in the schema vocabulary.
  # Listing all three would ask the submitter to pick a spelling.
  ch <- mebr:::.app_unit_choices(mebr:::.MEASUREMENT_UNITS$TEMPERATURE)
  expect_identical(unname(ch), c("CELSIUS", "FAHRENHEIT", "K"))
  expect_identical(names(ch)[1], "Degrees Celsius")
  # An unlisted token is offered under its own name rather than dropped.
  expect_identical(unname(mebr:::.app_unit_choices("furlongs")), "furlongs")
})

test_that("the cards render alongside the sheet and height ones", {
  d <- ask(md("SOIL_MOISTURE", NA_character_), ts(c(30, 40)))
  h <- html_of(mebr:::.app_verify_cards(list(), list(), unit_detections = d))
  expect_match(h, "verify_unit_1")
  # ... and a submission with nothing to resolve still renders nothing.
  expect_null(mebr:::.app_verify_cards(list(), list(), unit_detections = list()))
})


# ---- the checklist, the footer, the gate ------------------------------------

test_that("the checklist row tracks the answer", {
  d <- ask(md("SOIL_MOISTURE", NA_character_), ts(c(30, 40)))
  row <- function(pick) html_of(mebr:::.app_verify_checklist(
    list(), unit_detections = d, unit_picks = pick))
  expect_match(row(""), "Tell us the unit of your soil moisture values")
  expect_match(row(""), "leaves it empty")
  expect_match(row("%"), "Unit confirmed")
  expect_match(row("%"), "record it as %")
  expect_match(row("unknown"), "You don&#39;t know the unit|You don't know the unit")
  expect_match(row("unknown"), "not a submission package")
})

test_that("the footer waits for an answer, and \"I don't know\" is not one", {
  disabled <- function(h) grepl("disabled", h, fixed = TRUE)
  none <- html_of(mebr:::.app_verify_footer(list(), n_units = 1L,
                                            unit_answered = FALSE))
  expect_true(disabled(none))
  # The nudge must not tell a submitter to tick a box that is not on the page.
  expect_match(none, "Choose the unit above")
  expect_false(grepl("Tick the", none))

  live <- html_of(mebr:::.app_verify_footer(list(), n_units = 1L,
                                            unit_answered = TRUE))
  expect_false(disabled(live))
  expect_match(live, "verify_apply")
  expect_match(live, "Applies what you&#39;ve chosen|Applies what you've chosen")
})

test_that("\"I don't know\" gets a reason and a build, not a greyed-out button", {
  # This prevents a disabled Apply button saying "choose the unit above", which
  # tells a submitter who has chosen to choose again and offers no way on.
  h <- html_of(mebr:::.app_verify_footer(list(), n_units = 1L,
                                         unit_answered = FALSE,
                                         unit_unknown = TRUE))
  expect_match(h, "unit_review_only")
  expect_match(h, "Build report and workbook")
  expect_match(h, "can&#39;t package a submission without the unit|can't package a submission without the unit")
  expect_false(grepl("Choose the unit above", h, fixed = TRUE))

  # One question answered and another unknown still has something to apply, so
  # the normal Apply button stands.
  both <- html_of(mebr:::.app_verify_footer(list(), n_units = 2L,
                                            unit_answered = TRUE,
                                            unit_unknown = TRUE))
  expect_match(both, "verify_apply")
  expect_false(grepl("unit_review_only", both, fixed = TRUE))

  # The unit not known, with a licence or height question still open: those
  # can still be answered and applied first, and the footer says so rather than
  # offering only the report.
  expect_false(grepl("answer the other questions above", h, fixed = TRUE))
  for (open in list(list(n_licences = 1L), list(n_heights = 1L))) {
    o <- html_of(do.call(mebr:::.app_verify_footer,
                         c(list(list(), n_units = 1L, unit_unknown = TRUE), open)))
    expect_match(o, "You can still answer the other questions above and apply them",
                 fixed = TRUE, info = names(open))
    expect_match(o, "unit_review_only", info = names(open))
  }
})

test_that("an open question blocks a package build but never the review files", {
  d <- ask(md("SOIL_MOISTURE", NA_character_), ts(c(30, 40)))
  rv_pass <- list(verdicts = c(X = "PASS"), unit_detections = d)
  expect_true(mebr:::.app_units_gate_open(rv_pass, gets()))
  expect_true(mebr:::.app_units_gate_open(rv_pass, gets("verify_unit_1" = "unknown")))
  # A picked unit takes effect through Apply and the re-check, like every answer
  # that changes the data; until then the build would not carry it.
  expect_true(mebr:::.app_units_gate_open(rv_pass, gets("verify_unit_1" = "%")))
  rv_applied <- list(verdicts = c(X = "PASS"), unit_detections = list(),
                     unit_answers = c("SOIL_MOISTURE|blank" = "%"))
  expect_false(mebr:::.app_units_gate_open(rv_applied, gets("verify_unit_1" = "%")))

  # On a FAIL the build produces the review files rather than a package, and
  # blocking that would take away the one output that shows what to fix - which
  # is exactly the submission that is failing BECAUSE of the missing unit.
  rv_fail <- list(verdicts = c(X = "FAIL"), unit_detections = d)
  expect_false(mebr:::.app_units_gate_open(rv_fail, gets()))
})


# ---- the banner -------------------------------------------------------------

banner_rv <- function() list(
  dl_kind = NULL, proc = NULL, mode = NULL, build_note = NULL,
  verdicts = c(X = "PASS"), sheet_detections = list(), has_heights = FALSE,
  height_detections = list(), unit_detections = list(), geo_transforms = NULL,
  meta_preview = NULL, decimal_restore = FALSE,
  flags = data.frame(severity = character(0), flag_code = character(0),
                     sheet = character(0), column = character(0),
                     stringsAsFactors = FALSE))

test_that("the banner explains the unit question and points at the Review tab", {
  # The banner explains the question and points to the Review tab, which holds
  # the radio buttons. It shows no disabled "Build submission package" button,
  # because that button could not be pressed and the question cannot be answered
  # in the banner.
  a <- mebr:::.banner_action(banner_rv(), uncertain_acked = TRUE,
                             units_confirmed = FALSE)
  h <- html_of(a)
  expect_match(h, "Tell us the unit")
  expect_match(h, "cannot be published")
  expect_match(h, "Go to the Review tab")
  expect_false(grepl("btn-locked", h, fixed = TRUE))
  expect_false(grepl("encrypted archive", h, fixed = TRUE))
})

test_that("\"I don't know\" turns the banner into a review-files build", {
  a <- mebr:::.banner_action(banner_rv(), uncertain_acked = TRUE,
                             units_confirmed = FALSE, units_unknown = TRUE)
  expect_identical(attr(a, "gate"), "unit_unknown")
  h <- html_of(a)
  # What the submitter told us, not a statement about them.
  expect_match(h, "You indicated that you don't know what unit some of your values are in.",
               fixed = TRUE)
  expect_match(h, "Build report and workbook")
  expect_match(h, "review_as_submitted")
  expect_false(grepl("Build submission package", h))
})

test_that("each gate's banner subtitle names the question that is actually open", {
  # Each gate has its own subtitle. Otherwise, three gates would share one
  # "review" tag and one subtitle about a flagged sheet, and "I don't know" on a
  # unit would fall through to the coordinate wording although no coordinate
  # decision is open.
  sub_of <- function(rv, ...) {
    h <- html_of(mebr:::.render_verdict_banner(rv, ...))
    sub("^.*<p class=\"ab-p\">([^<]*)</p>.*$", "\\1", h)
  }
  rv <- banner_rv()

  unknown <- sub_of(rv, uncertain_acked = TRUE, units_confirmed = FALSE,
                    units_unknown = TRUE)
  expect_match(unknown, "correct the unit in your file")
  expect_false(grepl("coordinate", unknown, fixed = TRUE))
  expect_false(grepl("Geolocation", unknown, fixed = TRUE))

  unit <- sub_of(rv, uncertain_acked = TRUE, units_confirmed = FALSE)
  expect_match(unit, "Tell us the unit of some of your values on the Review tab")
  expect_false(grepl("sheet", unit, fixed = TRUE))

  # A height card answered with a fix, or metres or millimetres, is applied with
  # Apply and re-check, so the line names the questions rather than "confirm".
  heights <- sub_of(rv, uncertain_acked = TRUE, heights_confirmed = FALSE)
  expect_match(heights, "Answer the sensor height questions on the Review tab")
  expect_false(grepl("sheet", heights, fixed = TRUE))

  unc <- rv
  unc$sheet_detections <- list(list(case = "uncertain", sheet = "Species details",
    named = "SPECIES_DETAILS", detected = NA_character_, excerpt = NULL,
    evidence = list(chips = character(0), n_total = 6L, by_role = list())))
  unc_sub <- sub_of(unc, uncertain_acked = FALSE)
  expect_match(unc_sub, "Review the flagged sheet")
  # Confirming it unlocks the build with no re-check, and a new Check would
  # clear the confirmation, so it does not send them to check again.
  expect_false(grepl("check again", unc_sub, fixed = TRUE))

  geo <- sub_of(rv, uncertain_acked = TRUE, geo_open = TRUE)
  expect_match(geo, "location check needs your answer on the Locations tab")
})

test_that("when the unit is the only thing blocking, answering it IS the action", {
  # Offering "Build report and workbook" as the headline action puts the
  # consolation prize in front of a submitter whose real outcome is two clicks
  # away, and nothing on the screen tells them which situation they are in.
  rv <- banner_rv()
  rv$verdicts <- c(X = "FAIL")
  rv$unit_detections <- ask(md("SOIL_MOISTURE", NA_character_), ts(c(30, 40)))
  rv$flags <- data.frame(
    severity = c("Critical", "Major"),
    flag_code = c("MC_UNIT_MISSING", "SCHEMA_RANGE_VIOLATION"),
    sheet = "METADATA", column = c("UNIT", "ELEVATION"), stringsAsFactors = FALSE)
  a <- mebr:::.banner_action(rv, uncertain_acked = TRUE)
  # "answerable": the gate any question the app can ask shares (the unit, the
  # licence; test-licence.R holds the licence half).
  expect_identical(attr(a, "gate"), "answerable")
  h <- html_of(a)
  # The banner does not name the measurement: it points to the Review tab, where
  # the question and the submitter's own values are.
  expect_match(h, "Answer on the Review tab")
  expect_false(grepl("soil moisture", h, fixed = TRUE))
  # The report is still reachable, as an off-ramp rather than the headline.
  expect_match(h, "Build the report and workbook anyway")

  # A blank unit on every row arrives as an empty column, not as MC_UNIT_MISSING,
  # and the same answer clears it - so it counts as answerable too.
  rv$flags <- data.frame(severity = "Critical", flag_code = "SCHEMA_EMPTY_COLUMN",
                         sheet = "METADATA", column = "UNIT",
                         stringsAsFactors = FALSE)
  expect_true(mebr:::.app_criticals_all_answerable(rv))
  # ... but an empty column anywhere else is a real fix-your-file item.
  rv$flags$column <- "ELEVATION"
  expect_false(mebr:::.app_criticals_all_answerable(rv))

  # A critical the answer cannot touch keeps the report as the action, because
  # answering would not change the verdict.
  rv$flags <- data.frame(
    severity = c("Critical", "Critical"),
    flag_code = c("MC_UNIT_MISSING", "TS_VALUE_CONFLICT"),
    sheet = "METADATA", column = c("UNIT", NA), stringsAsFactors = FALSE)
  expect_false(mebr:::.app_criticals_all_answerable(rv))
  mixed_act <- mebr:::.banner_action(rv, uncertain_acked = TRUE)
  expect_match(html_of(mixed_act), "Build report and workbook")
  # The note "One of these you can answer here" is in the banner text
  # (body_note), not beside the button.
  expect_false(grepl("One of these you can answer here", html_of(mixed_act), fixed = TRUE))
  expect_match(html_of(attr(mixed_act, "body_note")), "One of these you can answer here")

  # And no open question means nowhere to send them, whatever the flags say.
  rv$unit_detections <- list()
  expect_false(mebr:::.app_criticals_all_answerable(rv))
})

test_that("the verdict copy stops telling them to fix their file", {
  rv <- banner_rv()
  rv$verdicts <- c(X = "FAIL")
  rv$unit_detections <- ask(md("SOIL_MOISTURE", NA_character_), ts(c(30, 40)))
  rv$flags <- data.frame(severity = "Critical", flag_code = "MC_UNIT_MISSING",
                         sheet = "METADATA", column = "UNIT",
                         stringsAsFactors = FALSE)
  h <- html_of(mebr:::.render_verdict_banner(rv, uncertain_acked = TRUE))
  expect_match(h, "Your answer is needed")
  expect_match(h, "You can resolve the Critical finding by answering a question on the Review tab",
               fixed = TRUE)
  expect_false(grepl("Fix the critical issues and run the check again", h,
                     fixed = TRUE))
  expect_false(grepl("Correct your file and upload it again", h, fixed = TRUE))
  # It must not deny the critical while the chip beside it counts one. The
  # subtitle's job is to say what KIND of critical it is, not that there is none.
  expect_match(h, "1 Critical")
  expect_false(grepl("Nothing else is blocking", h, fixed = TRUE))
  expect_false(grepl("No critical issues", h, fixed = TRUE))
  expect_false(grepl("No Critical findings", h, fixed = TRUE))

  # Two questions say two, in the plural throughout.
  rv$unit_detections <- ask(md(rep("SOIL_MOISTURE", 2),
                               c(NA_character_, "CELSIUS")), ts(c(30, 40)))
  h2 <- html_of(mebr:::.render_verdict_banner(rv, uncertain_acked = TRUE))
  expect_match(h2, "Your answers are needed")
  expect_match(h2, "by answering the questions on the Review tab", fixed = TRUE)
  # Plural, and only plural: two questions must not be announced as one.
  expect_false(grepl("a question", h2, fixed = TRUE))
  # The finding keeps its own number, the one the chip beside it shows.
  expect_match(h2, "the Critical finding by", fixed = TRUE)

  # Several findings on one question: the findings are plural, the question is
  # not, because one measurement at several heights asks once.
  rv$unit_detections <- ask(md("SOIL_MOISTURE", NA_character_), ts(c(30, 40)))
  rv$flags <- data.frame(severity = "Critical", flag_code = "MC_UNIT_MISSING",
                         sheet = "METADATA", column = "UNIT",
                         stringsAsFactors = FALSE)[c(1, 1), ]
  h3 <- html_of(mebr:::.render_verdict_banner(rv, uncertain_acked = TRUE))
  expect_match(h3, "the Critical findings by answering a question", fixed = TRUE)
})

test_that("a failing submission is told the unit can be answered in the app", {
  # The gate only applies on a PASS, so on a FAIL none of the unit branches above
  # fire - and the FAIL banner otherwise says "fix the critical issues and run the
  # check again", pointing only at Findings. That sends a submitter off to edit a
  # file over the one finding the app was about to ask them about.
  rv <- banner_rv()
  rv$verdicts <- c(X = "FAIL")
  rv$unit_detections <- ask(md("SOIL_MOISTURE", NA_character_), ts(c(30, 40)))
  a <- mebr:::.banner_action(rv, uncertain_acked = TRUE)
  expect_match(html_of(a), "Build report and workbook")
  h <- html_of(attr(a, "body_note"))
  expect_match(h, "One of these you can answer here")
  expect_match(h, "Tell us the unit on the Review tab")

  # Two questions say two.
  rv$unit_detections <- ask(md(rep("SOIL_MOISTURE", 2),
                               c(NA_character_, "CELSIUS")), ts(c(30, 40)))
  expect_match(html_of(attr(mebr:::.banner_action(rv, uncertain_acked = TRUE), "body_note")),
               "2 of these you can answer here")

  # Not on a REJECTED submission: the structure could not be read, so answering
  # the question changes nothing and the pointer would be a distraction.
  rv$verdicts <- c(X = "REJECTED")
  expect_false(grepl("answer here",
                     html_of(mebr:::.banner_action(rv, uncertain_acked = TRUE))))
  expect_null(attr(mebr:::.banner_action(rv, uncertain_acked = TRUE), "body_note"))

  # And nothing to point at when there is no question.
  rv$verdicts <- c(X = "FAIL"); rv$unit_detections <- list()
  expect_false(grepl("answer here",
                     html_of(mebr:::.banner_action(rv, uncertain_acked = TRUE))))
})

test_that("the unit question is asked before the sensor-height one", {
  # Both gate the same build. The unit decides whether the values can be read at
  # all, so it is the one the banner should be asking about.
  rv <- banner_rv(); rv$has_heights <- TRUE
  h <- html_of(mebr:::.banner_action(rv, uncertain_acked = TRUE,
    heights_confirmed = FALSE, units_confirmed = FALSE))
  expect_match(h, "Tell us the unit")
  expect_false(grepl("sensor height", h, ignore.case = TRUE))
})


# ---- the record -------------------------------------------------------------

test_that("the confirmed unit is recorded as the submitter's own statement", {
  rec <- mebr:::.app_submitter_confirmations(
    banner_rv(), gets(), unit_answers = c("SOIL_MOISTURE|blank" = "Count"))
  e <- Filter(function(x) identical(x$topic, "Measurement units"), rec)
  expect_identical(length(e), 1L)
  expect_identical(e[[1]]$answer, "Raw counts from the logger, with no calibration applied")
  expect_match(e[[1]]$question, "What unit are your soil moisture values in")
  # The word-like template values are named in words.
  expect_identical(e[[1]]$asked,
                   "Set the unit of these sensors to raw counts. Your file left it empty.")
  # The transformation-log stage, so the report can resolve applied-or-not.
  expect_identical(e[[1]]$stage, "unit_answer")
})

# This test checks how a unit answer appears in the record of the submitter's
# answers (built by .app_submitter_confirmations). The record must not show the
# app's internal key (e.g., "RELATIVE_HUMIDITY|contradiction"). It names the
# measurement in plain words and says in two short sentences what was done and
# why (e.g., "Set the unit of these sensors to %. Your file gave a unit that
# cannot measure relative humidity.").
#
# The test also covers .app_unit_in_words: word-like units are written in words
# (CELSIUS as "degrees Celsius"), while symbols such as % stay as written. The
# answer line uses the unit's label ("You chose: Percent").
test_that("a unit answer reads in the record without the internal key", {
  rec <- mebr:::.app_submitter_confirmations(banner_rv(), gets(),
    unit_answers = c("RELATIVE_HUMIDITY|contradiction" = "%",
                     "SOIL_MOISTURE|blank" = "m3/m3"))
  rh <- rec[[1]]
  expect_identical(rh$asked, paste("Set the unit of these sensors to %. Your file gave",
                                   "a unit that cannot measure relative humidity."))
  expect_identical(rec[[2]]$asked,
                   "Set the unit of these sensors to m3/m3. Your file left it empty.")
  # The four word-like template values in words; the symbols stay as written.
  expect_identical(mebr:::.app_unit_in_words(c("CELSIUS", "FAHRENHEIT", "K", "Count",
                                                "%", "cm", "m3/m3", "kPa")),
                   c("degrees Celsius", "degrees Fahrenheit", "kelvin", "raw counts",
                     "%", "cm", "m3/m3", "kPa"))
  words <- mebr:::.app_submitter_confirmations(banner_rv(), gets(),
    unit_answers = c("TEMPERATURE|blank" = "CELSIUS"))
  expect_identical(words[[1]]$asked,
                   "Set the unit of these sensors to degrees Celsius. Your file left it empty.")
  # Nothing a reader sees carries the key or the vocabulary token.
  shown <- unlist(lapply(rec, `[`, c("topic", "subject", "question", "answer", "asked")))
  expect_false(any(grepl("|", shown, fixed = TRUE)))
  expect_false(any(grepl("RELATIVE_HUMIDITY|SOIL_MOISTURE|contradiction", shown)))
  # The Review tab and the PDF both print the topic with the subject in brackets.
  line <- gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ",
               html_of(shiny::tagList(mebr:::.app_confirmation_lines(list(rh))))))
  expect_match(line, "Measurement units (relative humidity)", fixed = TRUE)
  expect_match(line, "You chose: Percent", fixed = TRUE)
})

test_that("an empty and a wrong unit of one measurement both stay in the record", {
  # The entry's subject (the measurement in plain words, e.g., "relative
  # humidity") is the same for an empty unit and a wrong unit, and the record
  # merges entries that say the same thing. Both entries must stay: otherwise,
  # with both answered in two steps with the same unit, the second would replace
  # the first.
  conf <- function(k) mebr:::.app_submitter_confirmations(
    banner_rv(), gets(), unit_answers = stats::setNames("%", k))
  rec <- mebr:::.app_merge_confirmations(NULL, conf("RELATIVE_HUMIDITY|blank"))
  rec <- mebr:::.app_merge_confirmations(rec, conf("RELATIVE_HUMIDITY|contradiction"))
  expect_length(rec, 2L)
  expect_match(rec[[1]]$asked, "Your file left it empty.", fixed = TRUE)
  expect_match(rec[[2]]$asked, "cannot measure relative humidity", fixed = TRUE)
  # The same answer logged again (an Apply, then the build) is still one entry.
  expect_length(mebr:::.app_merge_confirmations(rec, conf("RELATIVE_HUMIDITY|blank")), 2L)
})


# ---- the pipeline carries it ------------------------------------------------

test_that("a check computes the unit questions and hands them back", {
  skip_on_cran()
  dir <- withr::local_tempdir(); out <- withr::local_tempdir()
  file.copy(test_path("fixtures", "ExamplePass.xlsx"),
            file.path(dir, "ExamplePass.xlsx"))
  st <- suppressWarnings(suppressMessages(
    run_pipeline(mdb_config(dir, out, validate_only = TRUE))))
  # The field must exist even when there is nothing to ask: the app reads it
  # unconditionally, and a missing one would look exactly like a clean result.
  expect_true("unit_detections" %in% names(st))
  expect_length(st$unit_detections, 0L)
})

test_that("a blank unit raises a question through the pipeline, and answering it clears the verdict", {
  # The whole loop on real data: a submitter empties the unit cell, the check
  # asks about it, the answer comes back as mdb_config(unit_answers=), and the
  # next check neither asks again nor fails.
  skip_on_cran()
  skip_if_not_installed("openxlsx")
  src <- test_path("fixtures", "ExamplePass.xlsx")
  dir <- withr::local_tempdir()
  wb  <- openxlsx::loadWorkbook(src)
  j   <- which(names(readxl::read_excel(src, sheet = "Metadata",
                                        col_types = "text")) == "Unit")
  openxlsx::writeData(wb, "Metadata", x = "", startCol = j, startRow = 2,
                      colNames = FALSE)
  openxlsx::saveWorkbook(wb, file.path(dir, "ExamplePass.xlsx"), overwrite = TRUE)

  run <- function(answers = NULL) suppressWarnings(suppressMessages(run_pipeline(
    mdb_config(dir, withr::local_tempdir(.local_envir = parent.frame()),
               validate_only = TRUE, unit_answers = answers))))
  st <- run()
  q  <- st$unit_detections[["ExamplePass"]][[1]]
  expect_identical(q$state, "blank")
  # Canonicalised, not the "Temperature" the workbook spells it: the question is
  # keyed on the vocabulary value, and keying on the raw spelling would find no
  # rule and ask nothing at all.
  expect_identical(q$measurement, "TEMPERATURE")
  # No suggestion for a temperature in this range, and that is the honest answer:
  # Celsius and Fahrenheit overlap across everything a field sensor reports.
  expect_null(q$suggestion)

  st2 <- run(stats::setNames("CELSIUS", mebr:::.app_unit_key(q)))
  expect_length(st2$unit_detections, 0L)
  expect_equal(unname(st2$verdicts), "PASS")
})
