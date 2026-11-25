# The record of answers (app_server.R: .app_submitter_confirmations and
# .app_merge_confirmations; the PDF's section 6; the rejection PDF). Every
# answer a submitter gives is recorded, in the words of the question asked, with
# one slot per question (and its follow-ups). The copied-series and campaign
# lines are in test-app-dup-series.R and test-app-campaign.R, the coordinate
# lines in test-app-coordinates.R.

skip_if_not_installed("shiny")

html_of <- function(x) paste(as.character(x), collapse = " ")
strip <- function(h) trimws(gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", html_of(h))))
gets <- function(...) {
  v <- list(...)
  function(id) if (id %in% names(v)) v[[id]] else NULL
}
lines_of <- function(confs) strip(shiny::tagList(mebr:::.app_confirmation_lines(confs)))
conf <- function(rv, get = gets(), ...)
  mebr:::.app_submitter_confirmations(rv, get, record_geo = FALSE, ...)
merge <- mebr:::.app_merge_confirmations
asked_of <- function(rec) vapply(rec %||% list(), `[[`, "", "asked")
answers_of <- function(rec) vapply(rec %||% list(), `[[`, "", "answer")
pass_rv <- function(height_detections = list(), ...)
  list(verdicts = c(DS = "PASS"), has_heights = TRUE, height_detections = height_detections, ...)

# The record's lines for "I don't know" on a unit and "Not sure, or mixed" on
# the sensor height unit, word for word.
dont_know <- function(m) paste0("You indicated that you don't know what unit your ", m,
  " values are in: please find out and correct your file. Until then, no submission",
  " package can be built.")
not_sure <- paste("You indicated that you're not sure what unit your sensor heights are in,",
                  "or that your file mixes units: please correct the unit in your file. Until",
                  "then, no submission package can be built.")

# ---- unit question, "I don't know" ------------------------------------------

test_that("a unit question answered 'I don't know' is recorded, one entry per question", {
  ud <- list(list(measurement = "SOIL_MOISTURE", state = "blank"),
             list(measurement = "RELATIVE_HUMIDITY", state = "contradiction"),
             list(measurement = "TEMPERATURE", state = "blank"))
  g <- gets(verify_unit_1 = "unknown", verify_unit_2 = "unknown", verify_unit_3 = "CELSIUS")
  rec <- conf(list(unit_detections = ud), g)
  e <- Filter(function(x) identical(x$topic, "Measurement units"), rec)
  expect_length(e, 2L)
  expect_identical(e[[1]]$asked, paste("You indicated that you don't know what unit your soil",
    "moisture values are in: please find out and correct your file. Until then, no submission",
    "package can be built."))
  expect_identical(e[[2]]$asked, dont_know("relative humidity"))
  expect_identical(e[[1]]$class, "settle_in_file")
  expect_identical(e[[1]]$question, "What unit are your soil moisture values in?")
  expect_identical(e[[1]]$answer, "I don't know")
  expect_identical(e[[1]]$subject, "")
  expect_identical(e[[1]]$key, "SOIL_MOISTURE|blank")
  expect_true(e[[1]]$one_answer)
  expect_false(e[[1]]$lead)
  # The line alone, as the app shows it.
  expect_identical(lines_of(e[1]), paste("Measurement units ·", dont_know("soil moisture")))
  # Still left out of what the run is given: there is no unit to write.
  expect_identical(mebr:::.app_unit_answers_vec(ud, mebr:::.app_unit_picks(ud, g)),
                   c(`TEMPERATURE|blank` = "CELSIUS"))
  # Not answered, or answered with a unit: no such line.
  expect_length(Filter(function(x) identical(x$answer, "I don't know"),
                       conf(list(unit_detections = ud), gets())), 0L)
  # A unit given later for the question takes its slot, where it stood.
  r <- merge(NULL, rec)
  r2 <- merge(r, conf(list(), unit_answers = c(`SOIL_MOISTURE|blank` = "m3/m3")))
  expect_length(r2, 2L)
  expect_identical(r2[[1]]$asked, "Set the unit of these sensors to m3/m3. Your file left it empty.")
  expect_identical(r2[[2]]$asked, dont_know("relative humidity"))
  # A re-check asks it again with its radio cleared: no answer then is no
  # withdrawal, and the earlier "I don't know" stays.
  expect_identical(merge(r, conf(list(unit_detections = ud), gets()), build = TRUE), r)
})

# ---- the sensor height unit, "Not sure, or mixed", and its one slot ---------

test_that("'Not sure, or mixed' for the sensor height unit is recorded in the approved words", {
  rec <- conf(pass_rv(), gets(heights_unit = "unsure"))
  e <- Filter(function(x) identical(x$topic, "Sensor heights"), rec)
  expect_length(e, 1L)
  expect_identical(e[[1]]$asked, not_sure)
  expect_identical(e[[1]]$class, "settle_in_file")
  expect_identical(e[[1]]$question, "What unit are your sensor heights in?")
  expect_identical(e[[1]]$answer, "Not sure, or mixed")
  expect_identical(e[[1]]$key, "heights_unit")
  expect_false(e[[1]]$lead)
  expect_identical(lines_of(e), paste("Sensor heights ·", not_sure))
})

test_that("'Centimetres' given at an Apply gives way to Not sure, metres or millimetres", {
  # The record keeps one entry for the sensor height unit question, so the "No
  # change ..." line of an earlier "Centimetres" answer does not stay beside the
  # new answer.
  rv <- pass_rv()
  cm <- merge(NULL, conf(rv, gets(heights_unit = "cm")))
  expect_identical(answers_of(cm), "Centimetres")
  # Changed to Not sure, then the report build.
  r <- merge(cm, conf(rv, gets(heights_unit = "unsure"), review = TRUE, keep_answers = TRUE),
             build = TRUE)
  h <- Filter(function(x) identical(x$topic, "Sensor heights"), r)
  expect_length(h, 1L)
  expect_identical(h[[1]]$asked, not_sure)
  # Changed to metres or millimetres, applied at the next Apply.
  for (u in c("all_m", "all_mm")) {
    rv2 <- rv; rv2$sensor_height_convert <- u
    r <- merge(cm, conf(rv2, gets(heights_unit = NULL), sensor_height_convert = u))
    expect_length(r, 1L)
    expect_identical(r[[1]]$answer, if (u == "all_m") "Metres" else "Millimetres")
    expect_identical(r[[1]]$asked, if (u == "all_m")
      "Convert every sensor height from metres to centimetres (value x 100)."
      else "Convert every sensor height from millimetres to centimetres (value / 10).")
    expect_false(any(grepl("No change", asked_of(r), fixed = TRUE)))
    # The build records the conversion again: still the one entry.
    expect_length(merge(r, conf(rv2, gets(), sensor_height_convert = u), build = TRUE), 1L)
  }
})

# ---- the height cards ----------------------------------------------------------

test_that("a placement card's keep is recorded as the placement ticked", {
  above <- list(case = "sign", values = c(50, 30), n = 2L, rdis = c("R1", "R2"),
                measurements = "SOIL_MOISTURE")
  below <- list(case = "sign", values = c(-10, -20), n = 2L, rdis = c("R3", "R4"),
                measurements = c("RELATIVE_HUMIDITY", "TEMPERATURE"))
  rec <- conf(pass_rv(height_detections = list(above, below)),
              gets(verify_hpick_1 = "keep", verify_hpick_2 = "keep"))
  e <- Filter(function(x) identical(x$topic, "Sensor heights"), rec)
  expect_identical(answers_of(e),
                   c("I confirm these soil moisture sensors are above ground, as entered",
                     "I confirm these sensors are placed below ground, as entered"))
  # The question is the card's own title, word for word, with the card's
  # "doesn't" (not "does not").
  expect_identical(e[[1]]$question, "A sensor's placement doesn't match its measurement.")
  expect_identical(e[[1]]$question,
                   paste0(mebr:::.app_height_card_title(above), "."))
  expect_match(html_of(mebr:::.app_verify_card_height(above)),
               "A sensor's placement doesn't match its measurement", fixed = TRUE)
  # The rest of the entry as it was.
  expect_identical(e[[1]]$subject, "R1, R2")
  expect_identical(e[[1]]$asked, "No change. These sensor heights are kept as you submitted them.")
  expect_identical(e[[1]]$class, "confirmed_as_is")
  expect_false(any(grepl("<", answers_of(e), fixed = TRUE)))
  # The card itself keeps its bold.
  expect_match(html_of(mebr:::.app_sign_keep_label(above)),
               "I confirm these soil moisture sensors are <b>above ground</b>, as entered",
               fixed = TRUE)
  # Both sides of the surface: "where recorded", as the card has it.
  both <- above; both$values <- c(5, -5); both$measurements <- NULL
  expect_identical(mebr:::.app_sign_keep_label(both, html = FALSE),
                   "I confirm these sensors are placed where recorded, as entered")
  # The other cards keep their answer.
  rng <- list(case = "range", values = 700, n = 1L, rdis = "R9")
  r2 <- conf(pass_rv(height_detections = list(rng)), gets(verify_hconf_1 = TRUE))
  expect_identical(answers_of(r2), "These heights are correct as recorded")
  # In the card's words for one sensor, as for several.
  expect_identical(r2[[1]]$question, "A sensor height is outside the usual range.")
  rng2 <- list(case = "range", values = c(700, 800), n = 2L, rdis = c("R8", "R9"))
  # The heights that look like metres are no card: nothing of them is recorded as
  # a card's answer, whatever sits at their position.
  m1 <- list(case = "unit_m", values = 1.5, n = 1L, rdis = "R7")
  r3 <- conf(pass_rv(height_detections = list(rng2, m1)),
             gets(verify_hconf_1 = TRUE, verify_hpick_2 = "keep"))
  expect_identical(vapply(r3, `[[`, "", "question"),
                   "Some sensor heights are outside the usual range.")
  # The fix of a placement card: its question starts with the same title.
  r4 <- conf(pass_rv(), sensor_height_convert = "sign_flip")
  expect_identical(r4[[1]]$question, paste("A sensor's placement doesn't match its measurement.",
                                           "Move it to the other side of the soil surface?"))
})

test_that("the unit question has one line in the record: Centimetres, then Metres, in its one slot", {
  # The file has two heights that look like metres and one outside the usual
  # range (700). The heights that look like metres get no card of their own:
  # only the heights-unit question covers them. The submitter answers it
  # "Centimetres" at one Apply ("Apply and re-check") and "Metres" at the next.
  # The record of answers keeps one slot per question, so "Metres" takes the
  # place of "Centimetres" and the unit appears once. The only other height line
  # is the range card's "These heights are correct as recorded".
  m <- list(case = "unit_m", values = c(1.5, 2), n = 2L, rdis = c("R1", "R2"))
  rng <- list(case = "range", values = 700, n = 1L, rdis = "R9")
  rv <- pass_rv(height_detections = list(m, rng))
  # The range card is the first (and only) card; position 1 is its box.
  r <- merge(NULL, conf(rv, gets(heights_unit = "cm", verify_hconf_1 = TRUE,
                                 verify_hpick_2 = "keep")))
  expect_identical(answers_of(r), c("Centimetres", "These heights are correct as recorded"))
  # Apply 2: "Metres", in the place of "Centimetres".
  rv2 <- rv; rv2$sensor_height_convert <- "all_m"
  r <- merge(r, conf(rv2, gets(verify_hconf_1 = TRUE), sensor_height_convert = "all_m"))
  expect_identical(asked_of(Filter(function(x) identical(x$topic, "Sensor heights"), r)),
                   c("Convert every sensor height from metres to centimetres (value x 100).",
                     "No change. These sensor heights are kept as you submitted them."))
  # The one kept is the range card's, which the conversion does not answer.
  expect_identical(r[[2]]$subject, "R9")
  expect_false(any(grepl("flagged sensor heights", asked_of(r), fixed = TRUE)))
  # The package build after it: still one conversion.
  b <- merge(r, conf(rv2, gets(verify_hconf_1 = TRUE), sensor_height_convert = "all_m"),
             build = TRUE)
  expect_identical(answers_of(b), c("Metres", "These heights are correct as recorded"))
  expect_identical(sum(answers_of(b) %in% c("Metres", "Millimetres", "Centimetres")), 1L)
  # A unit token that only an old caller can pass ("unit_m") records no card line.
  k <- conf(rv, gets(), sensor_height_convert = "unit_m")
  expect_false("Yes, convert them" %in% answers_of(k))
})

test_that("a card kept at one Apply and fixed at the next, or a tick taken back, leaves no keep", {
  sgn <- list(case = "sign", values = 50, n = 1L, rdis = "R1",
              measurements = "SOIL_MOISTURE")
  rng <- list(case = "range", values = 700, n = 1L, rdis = "R9")
  rv <- pass_rv(height_detections = list(sgn, rng))
  r <- merge(NULL, conf(rv, gets(verify_hpick_1 = "keep", verify_hconf_2 = TRUE)))
  expect_identical(answers_of(r), c("I confirm these soil moisture sensors are above ground, as entered",
                                    "These heights are correct as recorded"))
  # The placement card answered with its fix at the next Apply: its keep goes,
  # the move is recorded.
  r <- merge(r, conf(rv, gets(verify_hpick_1 = "fix", verify_hconf_2 = TRUE),
                     sensor_height_convert = "sign_flip"))
  expect_identical(answers_of(r), c("These heights are correct as recorded", "Yes, move them"))
  expect_identical(r[[1]]$subject, "R9")
  # The range card's tick taken back before the build: its entry goes too.
  rv$sensor_height_convert <- "sign_flip"
  r <- merge(r, conf(rv, gets(verify_hpick_1 = "fix"), sensor_height_convert = "sign_flip"),
             build = TRUE)
  expect_identical(answers_of(r), "Yes, move them")
})

# ---- uncertain sheets and switched sheets -------------------------------------

test_that("an uncertain sheet's tick taken back after an Apply is no longer recorded", {
  rv <- list(verdicts = c(DS = "PASS"),
             sheet_detections = list(list(case = "uncertain", sheet = "Notes", named = "SPECIES_DETAILS")))
  r <- merge(NULL, conf(rv, gets(verify_ack_1 = TRUE)))
  expect_identical(asked_of(r), "No change. The 'Notes' sheet keeps the name you gave it.")
  expect_identical(r[[1]]$key, mebr:::.app_sheet_ack_key(rv$sheet_detections[[1]]))
  # The same tick again adds nothing; taken back, the entry goes.
  expect_identical(merge(r, conf(rv, gets(verify_ack_1 = TRUE)), build = TRUE), r)
  expect_null(merge(r, conf(rv, gets(verify_ack_1 = FALSE)), build = TRUE))
  # A sheet not on screen any more is not taken back.
  expect_identical(merge(r, conf(list(verdicts = c(DS = "PASS")), gets())), r)
})

test_that("two switched sheets are one entry in the card's words", {
  units <- list(c(`Vegetation data` = "VEGETATION_METADATA",
                  `Vegetation metadata` = "VEGETATION_DATA"),
                c(Notes = "PEOPLE"))
  mp <- mebr:::.app_reclassify_map(units)
  # What the run is given is the map alone.
  expect_identical(unclass(stats::setNames(as.character(mp), names(mp))),
                   c(`Vegetation data` = "VEGETATION_METADATA",
                     `Vegetation metadata` = "VEGETATION_DATA", Notes = "PEOPLE"))
  rec <- conf(list(verdicts = c(DS = "FAIL")), sheet_reclassify = mp)
  expect_length(rec, 2L)
  sw <- rec[[1]]
  expect_identical(sw$question, "These two sheets look switched")
  expect_identical(sw$answer, "Switch the two sheets")
  expect_identical(sw$asked, paste("Treat the 'Vegetation data' sheet as Vegetation metadata",
                                   "and the 'Vegetation metadata' sheet as Vegetation data."))
  expect_identical(sw$topic, "Sheet types")
  expect_identical(sw$class, "changed_on_request")
  expect_identical(sw$stage, "reclassify_sheet")
  # A sheet with a type of its own keeps the mislabelled-sheet card's words.
  expect_identical(rec[[2]]$asked, "Treat the 'Notes' sheet as People.")
  # The build records the same entries again: nothing added.
  r <- merge(NULL, rec)
  expect_identical(merge(r, conf(list(verdicts = c(DS = "FAIL")), sheet_reclassify = mp),
                         build = TRUE), r)
  expect_null(mebr:::.app_reclassify_map(list()))
})

# ---- the roles of an upload of several files -----------------------------------

test_that("each file of an upload of several files is recorded with its role", {
  info <- list(list(name = "Alps.xlsx", role = "workbook", multi = TRUE),
               list(name = "loggers.csv", role = "timeseries"),
               list(name = "who.csv", role = "metadata"),
               list(name = "x.csv", role = "unknown"),
               list(name = "people2.csv", role = "people"))
  roles <- c("workbook", "timeseries", "people", "species", "people")
  e <- mebr:::.app_role_record_entries(info, roles, vapply(info, `[[`, "", "name"),
                                       unstaged = 5L)
  expect_identical(asked_of(e), c(
    "You confirmed that loggers.csv is your Timeseries sheet.",
    "You chose who.csv as your People sheet (we had guessed Metadata).",
    "You chose x.csv as your Species details sheet."))
  expect_identical(lines_of(e[1:2]), paste(
    "Files · You confirmed that loggers.csv is your Timeseries sheet.",
    "Files · You chose who.csv as your People sheet (we had guessed Metadata)."))
  expect_identical(answers_of(e), c("Timeseries", "People", "Species details"))
  expect_identical(e[[1]]$class, "changed_on_request")
  expect_identical(e[[1]]$key, "loggers.csv")
  # One file: no dropdown, nothing to record.
  expect_length(mebr:::.app_role_record_entries(info[2], roles[2], "loggers.csv"), 0L)
  # Kept to the build, which does not record them again.
  r <- merge(NULL, e)
  expect_identical(merge(r, conf(list()), build = TRUE), r)
})

# ---- "Build the report and workbook anyway" ------------------------------------

# The titles of the Review tab's checklist, as the lines below name them.
t_unit <- "Tell us the unit of your temperature values"
t_lic <- "Choose a licence for the rows that give no licence"
t_height <- "Enter the height of the sensor with no height"

test_that("a report built past open questions names them, in the approved words", {
  one <- conf(list(), unanswered = t_unit)
  expect_length(one, 1L)
  expect_identical(one[[1]]$asked, paste(
    "You built the report and workbook with 1 question on the Review tab still unanswered:",
    "'Tell us the unit of your temperature values'."))
  expect_identical(one[[1]]$class, "scope")
  expect_identical(one[[1]]$question, "Not ready to build?")
  expect_identical(one[[1]]$answer, "Build the report and workbook anyway")
  expect_identical(lines_of(one), paste("What you asked us to build ·",
    "You built the report and workbook with 1 question on the Review tab still unanswered:",
    "'Tell us the unit of your temperature values'."))
  # Two, and three or more: "'A' and 'B'", "'A', 'B' and 'C'". The number is the
  # number of titles.
  expect_identical(asked_of(conf(list(), unanswered = c(t_unit, t_lic))), paste(
    "You built the report and workbook with 2 questions on the Review tab still unanswered:",
    "'Tell us the unit of your temperature values' and",
    "'Choose a licence for the rows that give no licence'."))
  expect_identical(asked_of(conf(list(), unanswered = c(t_unit, t_lic, t_height))), paste(
    "You built the report and workbook with 3 questions on the Review tab still unanswered:",
    "'Tell us the unit of your temperature values',",
    "'Choose a licence for the rows that give no licence' and",
    "'Enter the height of the sensor with no height'."))
  for (n in list(NULL, character(0))) expect_length(conf(list(), unanswered = n), 0L)
  # A title with quotes of its own (the licence value) is in double quotes, so
  # the list does not end in a pair of single quotes.
  t_val <- "Choose a licence for the rows that give 'CC-BY-NC'"
  expect_identical(asked_of(conf(list(), unanswered = c(t_val, t_height))), paste(
    "You built the report and workbook with 2 questions on the Review tab still unanswered:",
    "\"Choose a licence for the rows that give 'CC-BY-NC'\" and",
    "'Enter the height of the sensor with no height'."))
  # A build that follows replaces it, like any scope note.
  r <- merge(NULL, one, build = TRUE)
  expect_null(merge(r, conf(list()), build = TRUE))
})

test_that("a report built without the answers picked and not applied says which, in the approved words", {
  # Under what was built, on the data as sent: the report-only note's question
  # and answer; on the "anyway" click: its own.
  one <- conf(list(), review = TRUE, unapplied = t_unit)
  expect_length(one, 2L)
  expect_identical(one[[1]]$asked,
    "No package was built. The report and workbook describe your data as you sent it.")
  expect_identical(one[[2]]$asked, paste(
    "You built the report and workbook with 1 answer on the Review tab not yet applied,",
    "so it is not in this report: 'Tell us the unit of your temperature values'."))
  expect_identical(one[[2]]$class, "scope")
  expect_identical(one[[2]]$topic, "What you asked us to build")
  expect_identical(one[[2]]$question,
                   "Do you want a submission package, or the report and workbook only?")
  expect_identical(one[[2]]$answer, "The report and workbook only")
  expect_false(one[[2]]$lead)
  expect_identical(lines_of(one[2]), paste("What you asked us to build ·",
    "You built the report and workbook with 1 answer on the Review tab not yet applied,",
    "so it is not in this report: 'Tell us the unit of your temperature values'."))
  expect_identical(asked_of(conf(list(), review = TRUE, unapplied = c(t_unit, t_lic)))[2], paste(
    "You built the report and workbook with 2 answers on the Review tab not yet applied,",
    "so they are not in this report: 'Tell us the unit of your temperature values' and",
    "'Choose a licence for the rows that give no licence'."))
  expect_identical(asked_of(conf(list(), review = TRUE, unapplied = c(t_unit, t_lic, t_height)))[2],
    paste("You built the report and workbook with 3 answers on the Review tab not yet applied,",
          "so they are not in this report: 'Tell us the unit of your temperature values',",
          "'Choose a licence for the rows that give no licence' and",
          "'Enter the height of the sensor with no height'."))
  # The "anyway" click: its own question and answer, beside the "still
  # unanswered" line when questions are open too.
  both <- conf(list(), unanswered = t_lic, unapplied = t_unit, anyway = TRUE)
  expect_length(both, 2L)
  expect_identical(asked_of(both), c(
    "You built the report and workbook with 1 question on the Review tab still unanswered: 'Choose a licence for the rows that give no licence'.",
    "You built the report and workbook with 1 answer on the Review tab not yet applied, so it is not in this report: 'Tell us the unit of your temperature values'."))
  expect_identical(unique(vapply(both, `[[`, "", "question")), "Not ready to build?")
  expect_identical(unique(answers_of(both)), "Build the report and workbook anyway")
  # Only unapplied answers on the "anyway" click: the line alone.
  expect_length(conf(list(), unapplied = t_unit, anyway = TRUE), 1L)
  for (n in list(NULL, character(0)))
    expect_length(conf(list(), unapplied = n), 0L)
  # The next build replaces it, like any note on what was built.
  r <- merge(NULL, one, build = TRUE)
  expect_identical(asked_of(merge(r, conf(list(), review = TRUE), build = TRUE)),
    "No package was built. The report and workbook describe your data as you sent it.")
  # Neither is a decision: the settled panel claims none over them.
  p <- strip(mebr:::.app_verify_settled_panel(both, n_back = 1L, built = "report_and_workbook"))
  expect_false(grepl("These are the decisions|change a decision", p))
})

test_that("the Review tab after a report built anyway, with nothing answered, claims no decision", {
  # The submitter chose "Build the report and workbook anyway" with a Review
  # question unanswered, and nothing else answered. The record then holds one
  # line: the question was left unanswered. That line is a note on what was
  # built, not a decision, so .app_verify_settled_panel does not count it and
  # the "What you confirmed" panel says "No answers were recorded for this
  # submission".
  #
  # If the panel counted the note as a decision, it would say "These are the
  # decisions they were built from" above a line that is no decision. A real
  # answer beside it (a licence, in the test's second half) does make it say so.
  one <- conf(list(), unanswered = t_unit)
  p <- strip(mebr:::.app_verify_settled_panel(one, n_back = 1L, built = "report_and_workbook"))
  expect_match(p, paste("What you confirmed Your report and workbook have been built. No answers",
                        "were recorded for this submission. What you asked us to build · You built",
                        "the report and workbook with 1 question on the Review tab still",
                        "unanswered: 'Tell us the unit of your temperature values'.",
                        "Back to the result Discards the built files."), fixed = TRUE)
  expect_false(grepl("decisions they were built from|change a decision", p))
  # With an answer beside it, the decisions' words as before.
  lic <- conf(list(), licence_answers = c(No = "CC-BY"))
  p2 <- strip(mebr:::.app_verify_settled_panel(c(one, lic), n_back = 1L,
                                               built = "report_and_workbook"))
  expect_match(p2, "These are the decisions they were built from", fixed = TRUE)
  expect_match(p2, "Go back and change a decision", fixed = TRUE)
})

test_that("the count is of the questions the Review tab shows as still to answer", {
  fl <- data.frame(severity = "Critical", flag_code = "LICENCE_NOT_ACCEPTED", sheet = "METADATA",
                   column = "Licence", stringsAsFactors = FALSE)
  ld <- list(list(key = "No", value = "No", blank = FALSE))
  rv <- list(verdicts = c(DS = "FAIL"), flags = fl, licence_detections = ld,
             sheet_detections = list())
  expect_true(mebr:::.app_anyway_offered(rv))
  title <- "Choose a licence for the rows that give 'No'"
  expect_identical(mebr:::.app_review_open_titles(rv, gets()), title)
  expect_identical(mebr:::.app_review_unapplied_titles(rv, gets()), character(0))
  # Picked but not applied: answered on the tab, so not unanswered but unapplied
  # (the record names it as such); the badge counts the Apply still to press.
  g <- gets(verify_licence_1 = "CC-BY")
  expect_identical(mebr:::.app_review_open_titles(rv, g), character(0))
  expect_identical(mebr:::.app_review_unapplied_titles(rv, g), title)
  expect_identical(mebr:::.app_review_badge_count(rv, g), 1L)
  expect_identical(mebr:::.app_review_badge_count(rv, gets()), 1L)
  # Not offered on a pass, once built, or with a Critical no question clears.
  with <- function(nm, v) { x <- rv; x[[nm]] <- v; x }
  expect_false(mebr:::.app_anyway_offered(with("verdicts", c(DS = "PASS"))))
  expect_false(mebr:::.app_anyway_offered(with("dl_kind", "revision")))
  other <- rbind(fl, data.frame(severity = "Critical", flag_code = "SCHEMA_LEVELS_VIOLATION",
                                sheet = "METADATA", column = "X", stringsAsFactors = FALSE))
  expect_false(mebr:::.app_anyway_offered(with("flags", other)))
})

test_that("every kind of answer picked and not applied is named by its checklist title", {
  # The units, the licences, the height, the campaigns, the copied
  # pairs, the sheet ticks, the height cards and the height unit. The titles are
  # the checklist's own, and the count of the record is the number of titles it
  # names.
  md <- data.frame(META_ID = 1:2, RAW_DATA_IDENTIFIER = c("R1", "R2"),
                   MICROCLIMATE_MEASUREMENT = "TEMPERATURE", SENSOR_HEIGHT = NA_real_,
                   SENSOR_SHIELDING = "YES", stringsAsFactors = FALSE)
  hq <- mebr:::detect_missing_heights(list(Metadata = md))
  expect_identical(hq[[1]]$n, 2L)
  ud <- list(list(measurement = "TEMPERATURE", state = "blank"))
  ld <- list(list(key = "(empty)", value = NA, blank = TRUE))
  cd <- list(list(id = "L1"))
  dd <- list(list(key = "A|x|B|x", a = "A", b = "B", pair = "(...)"))
  hd <- list(list(case = "sign", values = 50, n = 1L, rdis = "R1",
                  measurements = "SOIL_MOISTURE"))
  sheets <- list(list(case = "mislabel", sheet = "Sheet1", named = "METADATA", detected = "PEOPLE"),
                 list(case = "duplicate", sheet = "Metadata (2)"),
                 list(case = "uncertain", sheet = "Species details", named = "SPECIES_DETAILS"))
  rv <- list(verdicts = c(DS = "PASS"), flags = data.frame(), sheet_detections = sheets,
             unit_detections = ud, licence_detections = ld, missing_height_detections = hq,
             campaign_detections = cd, dup_series_detections = dd, height_detections = hd,
             has_heights = TRUE)
  titles <- c("Tell us the unit of your temperature values",
              "Choose a licence for the rows that give no licence",
              "Enter the height of the 2 sensors with no height",
              "Confirm the campaigns of L1",
              "Tell us whether both sensors with the same measurements really recorded them",
              "Confirm your sheet types",
              "Resolve the ‘Metadata (2)’ sheet",
              "Confirm the ‘Species details’ sheet",
              "Confirm a sensor's placement",
              "Confirm the sensor height unit")
  # Nothing answered: every question is open, in the checklist's order.
  expect_identical(mebr:::.app_review_open_titles(rv, gets()), titles)
  expect_identical(mebr:::.app_review_unapplied_titles(rv, gets()), character(0))
  # And the checklist shows each of them, as its row title.
  plain <- function(h) gsub("&#39;", "'", strip(h), fixed = TRUE)
  checklist <- plain(mebr:::.app_verify_checklist(sheets, geo_case = "none", sheet_on = FALSE,
    unc_on = FALSE, dup_on = FALSE, height_detections = hd, has_heights = TRUE, height_on = FALSE,
    unit = NULL, height_conv = FALSE, all_pass = TRUE, unit_detections = ud, unit_picks = "",
    licence_detections = ld, licence_picks = "", missing_height_detections = hq, height_text = "",
    campaign_detections = cd, campaign_pick = "", dup_series_detections = dd,
    dup_series_picks = ""))
  for (t in titles) expect_match(checklist, t, fixed = TRUE, info = t)
  # Every answer picked and waiting on Apply: none is open, and each is named
  # but the tick that applies nothing (the uncertain sheet, built as named).
  picked <- gets(verify_unit_1 = "CELSIUS", verify_licence_1 = "CC0",
                 verify_height_choice = "fill", verify_height_value = "15",
                 verify_campaign = "yes", verify_dupser_1 = "no", verify_stage_1 = TRUE,
                 verify_drop_1 = TRUE, verify_ack_1 = TRUE, verify_hpick_1 = "fix",
                 heights_unit = "metres")
  expect_identical(mebr:::.app_review_open_titles(rv, picked), character(0))
  expect_identical(mebr:::.app_review_unapplied_titles(rv, picked), titles[-8])
  # The answers that apply nothing are recorded as they stand and are not
  # unapplied: "I don't know", a campaign "No", a pair "No, or I am not sure", a
  # card kept as recorded, "Not sure, or mixed" and "Centimetres" for the height
  # unit.
  left <- gets(verify_unit_1 = "unknown", verify_campaign = "no", verify_dupser_1 = "yes",
               verify_hpick_1 = "keep", heights_unit = "unsure")
  expect_identical(mebr:::.app_review_unapplied_titles(rv, left), character(0))
  expect_identical(mebr:::.app_review_open_titles(rv, left), titles[c(2, 3, 6, 7, 8)])
  expect_identical(mebr:::.app_review_unapplied_titles(rv, gets(heights_unit = "cm")), character(0))
  # A rejected file asks nothing, a built result no longer lists anything.
  expect_identical(mebr:::.app_review_open_titles(utils::modifyList(rv, list(
    verdicts = c(DS = "REJECTED"))), gets()), character(0))
  expect_identical(mebr:::.app_review_open_titles(utils::modifyList(rv, list(dl_kind = "package")),
                                                  gets()), character(0))
})

# ---- the Review tab's earlier answers -----------------------------------------

test_that("an earlier answer is not listed as settled while its question is open again", {
  # After an Apply ("Apply and re-check"), the Review tab's list "Confirmed in
  # an earlier step" leaves out an earlier answer whose question is back on the
  # page with a different answer, or none. This stops an earlier answer showing
  # right under the same question asked again (.app_earlier_still_settled).
  #
  # Cases: "No, or I am not sure" for a pair of sensors with the same
  # measurements (the copied-series question), "I don't know" for the unit of a
  # measurement's values, and a tick on an uncertain sheet (one the app could
  # not confidently identify) that was taken back. Only the on-screen list is
  # filtered; the saved record, printed in the PDF, keeps them.
  settled <- mebr:::.app_earlier_still_settled
  dd <- list(list(key = "DEEP_T2|TOP_T3", a = "DEEP_T2", b = "TOP_T3",
                  pair = "(...)"))
  ud <- list(list(measurement = "TEMPERATURE", state = "blank"))
  unc <- list(case = "uncertain", sheet = "Species details", named = "SPECIES_DETAILS")
  lic_lab <- mebr:::.app_licence_label("CC-BY")
  # The tick's own words.
  ack_words <- "I've checked the ‘Species details’ sheet and want to build the package as it is"
  rec <- merge(NULL, c(
    conf(list(dup_series_detections = dd), gets(verify_dupser_1 = "yes")),
    conf(list(unit_detections = ud), gets(verify_unit_1 = "unknown")),
    conf(list(sheet_detections = list(unc)), gets(verify_ack_1 = TRUE)),
    conf(list(), licence_answers = c(No = "CC-BY"))))
  expect_identical(answers_of(rec), c(mebr:::.APP_DUP_SERIES_CHOICES[["yes"]], "I don't know",
                                      ack_words, lic_lab))
  # The questions on the page again, their radios cleared and the tick taken
  # back: only the licence, whose question is gone, is listed.
  rv <- list(verdicts = c(DS = "FAIL"), dup_series_detections = dd, unit_detections = ud,
             sheet_detections = list(unc))
  expect_identical(answers_of(settled(rec, rv, gets())), lic_lab)
  # Answered the same way again on the page: listed.
  same <- gets(verify_dupser_1 = "yes", verify_unit_1 = "unknown", verify_ack_1 = TRUE)
  expect_identical(answers_of(settled(rec, rv, same)), answers_of(rec))
  # Answered otherwise there: not listed until the record takes the new answer.
  other <- gets(verify_dupser_1 = "no", verify_unit_1 = "CELSIUS", verify_ack_1 = TRUE)
  expect_identical(answers_of(settled(rec, rv, other)), c(ack_words, lic_lab))
  # Questions no longer asked: every answer listed.
  expect_identical(settled(rec, list(verdicts = c(DS = "PASS")), gets()), rec)
  # The record itself is untouched by all this.
  expect_length(rec, 4L)
})

# ---- the merge ----------------------------------------------------------------------

test_that("a build keeps all of its notes, where the earlier ones stood", {
  a <- list(class = "changed_on_request", topic = "Licence", subject = "x", question = "q",
            answer = "CC-BY", asked = "Record CC-BY.", stage = "licence_answer")
  n1 <- list(class = "scope", topic = "What you asked us to build", subject = "", question = "q",
             answer = "The report and workbook only", asked = "old note")
  n2 <- list(class = "scope", topic = "Coordinates", subject = "", question = "q2",
             answer = "Build with the swapped coordinates", asked = "new coordinate note")
  n3 <- n1; n3$asked <- "new note"
  r <- merge(list(n1, a), list(n3, n2), build = TRUE)
  expect_identical(asked_of(r), c("new note", "new coordinate note", "Record CC-BY."))
  # A build with none drops them.
  expect_identical(asked_of(merge(r, list(), build = TRUE)), "Record CC-BY.")
})

# ---- the PDF's section 6 -------------------------------------------------------------

sec6_code <- function() {
  rmd <- testthat::test_path("..", "..", "inst", "report", "pipeline_report.Rmd")
  skip_if_not(file.exists(rmd), "package sources not available")
  src <- readLines(rmd, warn = FALSE)
  from <- grep("^```[{]r submitter-confirmations", src)
  to <- from + grep("^```$", src[(from + 1L):length(src)])[1]
  src[(from + 1L):(to - 1L)]
}
sec6 <- function(confs, built = FALSE) {
  env <- new.env(parent = asNamespace("mebr"))
  env$params <- list(submitter_confirmations = confs, package_built = built, in_app = TRUE,
                     transformations = data.frame())
  out <- utils::capture.output(eval(parse(text = sec6_code()), envir = env))
  gsub("[[:space:]]+", " ", paste(out, collapse = " "))
}

test_that("section 6 has a block for the answers left to the file, and the intros say 'presented'", {
  skip_if_not_installed("kableExtra")
  ud <- list(list(measurement = "TEMPERATURE", state = "blank"))
  confs <- c(conf(list(unit_detections = ud), gets(verify_unit_1 = "unknown")),
             conf(pass_rv(), gets(heights_unit = "unsure")),
             conf(list(), unit_answers = c(`SOIL_MOISTURE|blank` = "m3/m3")))
  out <- sec6(confs)
  expect_match(out, paste("## 6.1 Changes you applied Each of these was presented to you as a",
                          "choice, and this is the option you picked."), fixed = TRUE)
  expect_match(out, paste("## 6.2 Questions you chose to settle in your file Each of these was",
                          "presented to you as a choice, and you chose to correct your file",
                          "yourself. Nothing was changed for them in this report."), fixed = TRUE)
  expect_match(out, dont_know("temperature"), fixed = TRUE)
  expect_match(out, not_sure, fixed = TRUE)
  expect_false(grepl("put to you", out, fixed = TRUE))
  expect_false(grepl("Findings you confirmed as correct", out, fixed = TRUE))
})

test_that("section 6 gives a bracket only where the log can hold the change, and opens quotes", {
  skip_if_not_installed("kableExtra")
  # In an upload of several files, the submitter's confirmation of a file's role
  # (e.g., that metadata.csv is the Metadata sheet) has no stage, i.e., it is
  # not a step of the transformation log, so section 6 of the PDF report gives
  # it no bracketed note. Every entry with a stage gets one, and the log decides
  # whether it reads "[Applied]" or "[No matching change was recorded]".
  #
  # The lead text of the block that lists the role entries says the bracketed
  # note tells whether a matching change is in the log. So an "[Applied]" beside
  # a role would claim a log entry that does not exist.
  roles <- mebr:::.app_role_record_entries(
    list(list(name = "metadata.csv", role = "metadata"), list(name = "t.csv", role = "timeseries")),
    c("metadata", "timeseries"), c("metadata.csv", "t.csv"))
  lic <- conf(list(), licence_answers = c(No = "CC-BY"))
  unc <- list(case = "uncertain", sheet = "Vegetation data", named = "VEGETATION_DATA")
  keep <- conf(list(sheet_detections = list(unc)), gets(verify_ack_1 = TRUE))
  out <- sec6(c(roles, lic, keep))
  expect_match(out, "You confirmed that metadata.csv is your Metadata sheet.", fixed = TRUE)
  expect_false(grepl("Metadata sheet. [Applied]", out, fixed = TRUE))
  expect_false(grepl("Timeseries sheet. [", out, fixed = TRUE))
  # A change the log can hold keeps its bracket: not found in this empty log.
  expect_match(out, paste("Record CC-BY as the licence on the rows that gave ‘No'.",
                          "[No matching change was recorded]"), fixed = TRUE)
  # An opening straight quote is set as an opening quote; the closing one stays.
  expect_match(out, "The ‘Vegetation data' sheet does not clearly match a type.", fixed = TRUE)
  expect_match(out, "No change. The ‘Vegetation data' sheet keeps the name you gave it.",
               fixed = TRUE)
})

test_that("no record class can be left out of section 6 without a word", {
  # Every class the app writes is one of the classes section 6 prints.
  root <- testthat::test_path("..", "..", "R")
  skip_if_not(dir.exists(root), "package sources not available")
  src <- unlist(lapply(file.path(root, c("app_server.R", "app_backend.R")), readLines, warn = FALSE))
  hits <- unlist(regmatches(src, gregexpr(
    "(add|entry)[(]\"[a-z_]+\"|class = \"[a-z_]+\", topic", src)))
  used <- unique(sub("^[^\"]*\"([a-z_]+)\".*$", "\\1", hits))
  expect_true(all(c("changed_on_request", "confirmed_our_change", "confirmed_as_is",
                    "settle_in_file", "scope", "not_needed") %in% used))
  expect_setequal(intersect(used, mebr:::.RECORD_CLASSES), used)
  # Section 6 prints a block for each, and no other.
  printed <- unique(sub("^.*cls == \"([a-z_]+)\".*$", "\\1",
                        grep("blk[(]which[(]cls == \"", sec6_code(), value = TRUE)))
  expect_setequal(printed, mebr:::.RECORD_CLASSES)
  # An entry of any other class stops the report rather than going missing.
  odd <- list(list(class = "mystery", topic = "T", subject = "", question = "Q", answer = "A",
                   asked = "x"))
  expect_error(sec6(odd), "Section 6 has no block for the record class 'mystery'", fixed = TRUE)
  expect_identical(mebr:::.record_unknown_classes(odd), "mystery")
  expect_length(mebr:::.record_unknown_classes(conf(pass_rv(), gets(heights_unit = "unsure"))), 0L)
})

# ---- end to end -------------------------------------------------------------------------

# ExamplePass with a licence MDB does not accept: one Critical, which the
# licence question can clear, so the banner offers "Build the report and
# workbook anyway".
.licence_fail_xlsx <- function(dir) {
  md <- .ex_sheet("Metadata")
  md$Licence <- "No"
  .wb(dir, id = "LicenceCase", set = list(Metadata = md))
}

test_that("a report built anyway records the questions left open; a step back takes it away (end to end)", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr")) skip_if_not_installed(p)
  local_app_worker()
  fx <- .licence_fail_xlsx(withr::local_tempdir())
  got <- new.env()
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(name = "LicenceCase.xlsx", size = file.size(fx), type = "",
                                        datapath = fx, stringsAsFactors = FALSE))
    session$setInputs(check = 1)
    got$checked <- pump_until(session, function() run_finished(rv))
    got$v <- unname(rv$verdicts)
    got$banner <- paste(unlist(output$verdict_banner), collapse = " ")
    got$open <- .app_review_open_titles(rv, ans)
    session$setInputs(generate = 1)
    got$built <- pump_until(session, function() run_finished(rv) && !is.null(rv$dl_kind),
                            max_real_secs = 600)
    got$conf <- rv$confirmations
    got$panel <- paste(unlist(output$verify_checklist), collapse = " ")
    # Back to the result: the record goes back with it.
    session$setInputs(build_back = 1)
    session$setInputs(confirm_step_back = 1)
    got$conf_back <- rv$confirmations
  })
  expect_true(got$checked)
  expect_identical(got$v, "FAIL")
  expect_match(got$banner, "Build the report and workbook anyway", fixed = TRUE)
  expect_identical(got$open, "Choose a licence for the rows that give 'No'")
  expect_true(got$built)
  # The title has quotes of its own, so it is in double quotes.
  anyway_line <- paste("You built the report and workbook with 1 question on the Review tab",
                       "still unanswered: \"Choose a licence for the rows that give 'No'\".")
  expect_identical(asked_of(got$conf), anyway_line)
  expect_match(strip(got$panel), paste("What you asked us to build ·", anyway_line), fixed = TRUE)
  # No decision is claimed over it.
  expect_match(strip(got$panel), "No answers were recorded for this submission.", fixed = TRUE)
  expect_false(grepl("change a decision", strip(got$panel), fixed = TRUE))
  expect_length(got$conf_back %||% list(), 0L)
})

test_that("a licence picked and not applied is named in the record of the report built without it (end to end)", {
  # The "anyway" click, and "Build the report and workbook first" (the route
  # every question carries).
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr")) skip_if_not_installed(p)
  local_app_worker()
  fx <- .licence_fail_xlsx(withr::local_tempdir())
  got <- new.env()
  line <- paste("You built the report and workbook with 1 answer on the Review tab not yet",
                "applied, so it is not in this report:",
                "\"Choose a licence for the rows that give 'No'\".")
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(name = "LicenceCase.xlsx", size = file.size(fx), type = "",
                                        datapath = fx, stringsAsFactors = FALSE))
    session$setInputs(check = 1)
    got$checked <- pump_until(session, function() run_finished(rv))
    session$setInputs(verify_licence_1 = "CC-BY")
    got$open <- .app_review_open_titles(rv, ans)
    got$unapplied <- .app_review_unapplied_titles(rv, ans)
    session$setInputs(generate = 1)
    got$built <- pump_until(session, function() run_finished(rv) && !is.null(rv$dl_kind),
                            max_real_secs = 600)
    got$anyway <- rv$confirmations
    got$panel <- paste(unlist(output$verify_checklist), collapse = " ")
    # Back to the result, then the "first" route.
    session$setInputs(build_back = 1)
    session$setInputs(confirm_step_back = 1)
    session$setInputs(route_review_build = 1)
    got$built2 <- pump_until(session, function() run_finished(rv) && !is.null(rv$dl_kind),
                             max_real_secs = 600)
    got$first <- rv$confirmations
  })
  expect_true(got$checked)
  expect_identical(got$open, character(0))
  expect_identical(got$unapplied, "Choose a licence for the rows that give 'No'")
  expect_true(got$built)
  # "anyway": no question was open, so only the line about the answer.
  expect_identical(asked_of(got$anyway), line)
  expect_identical(got$anyway[[1]]$question, "Not ready to build?")
  expect_match(strip(got$panel), paste("What you asked us to build ·", line), fixed = TRUE)
  expect_true(got$built2)
  expect_identical(asked_of(got$first), c(
    "No package was built. The report and workbook describe your data as you sent it.", line))
})

test_that("'I don't know' for a unit is in the record of the report build (end to end)", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr")) skip_if_not_installed(p)
  local_app_worker()
  md <- .ex_sheet("Metadata"); md$Unit <- NA
  fx <- .wb(withr::local_tempdir(), id = "UnitCase", set = list(Metadata = md))
  got <- new.env()
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(name = "UnitCase.xlsx", size = file.size(fx), type = "",
                                        datapath = fx, stringsAsFactors = FALSE))
    session$setInputs(check = 1)
    got$checked <- pump_until(session, function() run_finished(rv))
    got$q <- vapply(rv$unit_detections, mebr:::.app_unit_key, "")
    session$setInputs(verify_unit_1 = "unknown")
    session$setInputs(unit_review_only = 1)
    got$built <- pump_until(session, function() run_finished(rv) && !is.null(rv$dl_kind),
                            max_real_secs = 600)
    got$conf <- rv$confirmations
    got$panel <- paste(unlist(output$verify_checklist), collapse = " ")
  })
  expect_true(got$checked)
  expect_identical(got$q, "TEMPERATURE|blank")
  expect_true(got$built)
  e <- Filter(function(x) identical(x$topic, "Measurement units"), got$conf)
  expect_identical(asked_of(e), dont_know("temperature"))
  expect_identical(e[[1]]$class, "settle_in_file")
  expect_match(strip(got$panel), paste("Measurement units ·", dont_know("temperature")),
               fixed = TRUE)
})

test_that("the roles of a split upload are recorded at the check and kept (end to end)", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr")) skip_if_not_installed(p)
  local_app_worker()
  d <- withr::local_tempdir()
  fx <- c(.wb(d, id = "Demo", drop = "Raw time series data"),
          .csv(d, "TIMESERIES_Demo.csv", .ex_sheet("Raw time series data")))
  got <- new.env()
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(name = basename(fx), size = file.size(fx), type = "",
                                        datapath = unname(fx), stringsAsFactors = FALSE))
    got$roles <- vapply(detected()$info, function(i) i$role, character(1))
    session$setInputs(check = 1)
    got$checked <- pump_until(session, function() run_finished(rv))
    got$conf <- rv$confirmations
  })
  expect_true(got$checked)
  expect_identical(got$roles, c("workbook", "timeseries"))
  f <- Filter(function(x) identical(x$topic, "Files"), got$conf)
  expect_identical(asked_of(f), "You confirmed that TIMESERIES_Demo.csv is your Timeseries sheet.")
  expect_identical(lines_of(f),
                   "Files · You confirmed that TIMESERIES_Demo.csv is your Timeseries sheet.")
})
