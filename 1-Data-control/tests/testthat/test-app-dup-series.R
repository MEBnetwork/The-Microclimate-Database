# The copied-series question in the app (app_server.R): two sensors with the same
# measurements are taken for a copy, a Critical TS_DUPLICATE_SERIES, and the
# submitter can tell us, pair by pair, that the sensors really recorded these
# values (two sensors under one snow cover, say). Such a pair is then a Major
# finding, and the answer is recorded. The pipeline half is in
# test-duplicate-series.R.

skip_if_not_installed("shiny")

html_of <- function(x) paste(as.character(x), collapse = " ")
strip <- function(h) trimws(gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", html_of(h))))
gets <- function(...) {
  v <- list(...)
  function(id) if (id %in% names(v)) v[[id]] else NULL
}
# Pairs as phase_validate hands them to the app (.dup_series_findings).
dd_of <- function(n = 2L) {
  pr <- list(c("S1_T2", "S1_T3", "20,904"), c("S2_T2", "S2_T3", "29,407"), c("S3_T1", "S3_T2", "512"))
  lapply(pr[seq_len(n)], function(p) list(
    key = paste(p[1], "clim_ts_values", p[2], "clim_ts_values", sep = "|"), a = p[1], b = p[2],
    pair = sprintf("%s (Temperature, +100 cm) and %s (Temperature, +100 cm): %s measurements at the same times, all of them the same in both sensors",
                   p[1], p[2], p[3])))
}
# The question: the stored answer values are "no" for a pair that is not a copy
# (both sensors recorded it: Major) and "yes" for a copy or not sure (stays
# Critical), but the labels on the radio buttons read the other way round, and
# "Yes, both ..." comes first. The body ends with a sentence about the plots of
# the pairs, and the card shows that sentence only when it shows the plots.
body <- paste("Two separate sensors almost never have exactly the same value at 99% or more of the times",
              "they both have a measurement, so we treat each pair as a copy, and that blocks the",
              "submission. If both sensors of a pair really recorded these values, for example under the",
              "same snow cover, please say so below. That pair then becomes Major, which does not block,",
              "and your answer is recorded in the report and workbook. The plots under the pairs show",
              "where the values are the same.")
body_no_plots <- sub(" The plots under the pairs show where the values are the same[.]$", "", body)
yes <- "No, or I am not sure: I'll correct my file (the submission stays blocked)"
no  <- "Yes, both sensors really recorded these values"

test_that("the card asks per pair, in the approved words, and chooses nothing", {
  h <- mebr:::.app_verify_card_dup_series(dd_of())
  # The card shows the title and the body, then each pair's bullet in the
  # finding's own words, with its two answers. With no plots, the body is
  # without its last sentence.
  expect_match(strip(h), paste(
    "2 pairs of sensors have the same measurements. Did both sensors of each pair really record them?", body_no_plots,
    "• S1_T2 (Temperature, +100 cm) and S1_T3 (Temperature, +100 cm): 20,904 measurements at the same times, all of them the same in both sensors",
    strip(no), yes,
    "• S2_T2 (Temperature, +100 cm) and S2_T3 (Temperature, +100 cm): 29,407 measurements at the same times, all of them the same in both sensors",
    strip(no), yes), fixed = TRUE)
  expect_match(html_of(h), "verify_dupser_1", fixed = TRUE)
  expect_match(html_of(h), "verify_dupser_2", fixed = TRUE)
  expect_false(grepl("checked", html_of(h), fixed = TRUE))
  expect_false(grepl("reading", strip(h), ignore.case = TRUE))
  expect_false(grepl("—", strip(h), fixed = TRUE))
  # The ways out of any question.
  expect_match(strip(h), "Not ready to answer?", fixed = TRUE)
  # One pair: the title uses the finding's own "Two sensors".
  expect_match(strip(mebr:::.app_verify_card_dup_series(dd_of(1L))),
               "^Two sensors have the same measurements. Did both sensors really record them?")
  expect_identical(mebr:::.app_dup_series_title(1234L),
                   "1,234 pairs of sensors have the same measurements. Did both sensors of each pair really record them?")
  expect_identical(unname(mebr:::.APP_DUP_SERIES_CHOICES), c(no, yes))
  # The stored answer values keep their meaning: "no" is the pair both sensors recorded.
  expect_identical(names(mebr:::.APP_DUP_SERIES_CHOICES), c("no", "yes"))
  expect_identical(mebr:::.APP_DUP_SERIES_BODY, body)
  expect_identical(mebr:::.app_dup_series_body(0L), body_no_plots)
  expect_identical(mebr:::.app_dup_series_body(2L), body)
  # With the check's plots the card has the whole text, and the section they are in.
  hp <- mebr:::.app_verify_card_dup_series(dd_of(), plots = 2L)
  expect_match(strip(hp), body, fixed = TRUE)
  expect_match(html_of(hp), "Show the plots of these pairs", fixed = TRUE)
  # The 99% in the body is the check's own threshold.
  expect_true(grepl(paste0(100 * mebr:::.DUP_MIN_EQUAL, "% or more"), body, fixed = TRUE))
})

test_that("only a No sends a pair, with the words for the record", {
  dd <- dd_of()
  expect_identical(mebr:::.app_dup_series_picks(dd, gets()), c("", ""))
  p <- mebr:::.app_dup_series_picks(dd, gets(verify_dupser_1 = "no", verify_dupser_2 = "yes"))
  expect_identical(p, c("no", "yes"))
  expect_identical(mebr:::.app_dup_series_picks(dd, gets(verify_dupser_1 = "maybe")), c("", ""))
  expect_identical(mebr:::.app_dup_series_answers_vec(dd, p),
                   c(`S1_T2|clim_ts_values|S1_T3|clim_ts_values` = "S1_T2 and S1_T3"))
  expect_length(mebr:::.app_dup_series_answers_vec(dd, c("yes", "yes")), 0L)
  expect_length(mebr:::.app_dup_series_answers_vec(list(), "no"), 0L)
  expect_true(mebr:::.app_dup_series_declined(c("yes", "yes")))
  expect_false(mebr:::.app_dup_series_declined(c("yes", "")))
  expect_false(mebr:::.app_dup_series_declined(c("yes", "no")))
  expect_false(mebr:::.app_dup_series_declined(character(0)))
})

test_that("the checklist, the footer and the badge follow the answers", {
  dd <- dd_of()
  row <- function(picks, d = dd) strip(mebr:::.app_verify_checklist(
    list(), all_pass = FALSE, dup_series_detections = d, dup_series_picks = picks))
  # The checklist line, for several pairs.
  expect_match(row(c("", "")), paste("Tell us, for each pair of sensors with the same measurements, whether both sensors",
                                     "really recorded them Choose below for each pair."), fixed = TRUE)
  expect_match(row(c("", "")), "then re-check", fixed = TRUE)
  expect_match(row(c("yes", "")), "1 of 2 pairs answered. Choose below for each pair.", fixed = TRUE)
  both <- row(c("no", "yes"))
  expect_match(both, paste("S1_T2 and S1_T3 are not a copy The finding becomes Major for this pair when",
                           "you apply below."), fixed = TRUE)
  expect_match(both, paste("You'll correct S2_T2 and S2_T3 in your file This pair stays a Critical",
                           "finding until you correct your file."), fixed = TRUE)
  expect_false(grepl("Tell us whether", both, fixed = TRUE))
  expect_match(row(c("no", "no")), "2 pairs are not copies The finding becomes Major for these pairs",
               fixed = TRUE)
  expect_match(row(c("yes", "yes")), "You'll correct 2 pairs in your file These pairs stay a Critical",
               fixed = TRUE)
  expect_match(row("", dd_of(1L)), paste("Tell us whether both sensors with the same measurements really",
                                         "recorded them Choose below."), fixed = TRUE)

  none <- html_of(mebr:::.app_verify_footer(list(), n_dup_series = 2L))
  expect_true(grepl("disabled", none, fixed = TRUE))
  expect_match(none, "Answer the question above to apply your answer.", fixed = TRUE)
  live <- html_of(mebr:::.app_verify_footer(list(), n_dup_series = 2L, dup_series_answered = TRUE))
  expect_match(live, "verify_apply", fixed = TRUE)
  expect_false(grepl("disabled", live, fixed = TRUE))
  # "Yes, or not sure" for every pair: an answer that applies nothing, so the
  # footer offers the report, as after the campaign card's "No".
  dec <- html_of(mebr:::.app_verify_footer(list(), n_dup_series = 2L, dup_series_declined = TRUE))
  expect_match(strip(dec), paste("You chose to correct your file, so there is nothing to apply. You can",
                                 "build the report and workbook now, then correct the copied series in your",
                                 "file and upload it again."), fixed = TRUE)
  expect_match(dec, "unit_review_only", fixed = TRUE)
  expect_false(grepl("verify_apply", dec, fixed = TRUE))
  dec2 <- strip(mebr:::.app_verify_footer(list(), n_dup_series = 2L, dup_series_declined = TRUE,
                                          n_licences = 1L))
  expect_match(dec2, paste("You chose to correct your file. You can still answer the other questions",
                           "above and apply them"), fixed = TRUE)
  # A No beside another question's "I don't know" or a campaign "No" still applies.
  expect_match(html_of(mebr:::.app_verify_footer(list(), n_dup_series = 1L, dup_series_answered = TRUE,
                                                 n_campaigns = 1L, campaign_declined = TRUE)),
               "verify_apply", fixed = TRUE)
  expect_match(html_of(mebr:::.app_verify_footer(list(), n_dup_series = 1L, dup_series_answered = TRUE,
                                                 n_units = 1L, unit_unknown = TRUE)),
               "verify_apply", fixed = TRUE)
  # A campaign "No" with pairs still open says the others can still be answered.
  expect_match(strip(mebr:::.app_verify_footer(list(), n_dup_series = 1L, n_campaigns = 1L,
                                               campaign_declined = TRUE)),
               "You chose to leave the Raw_data_identifier as it is. You can still answer", fixed = TRUE)

  rv <- list(verdicts = c(X = "FAIL"), dl_kind = NULL, sheet_detections = list(),
             dup_series_detections = dd, flags = data.frame())
  expect_identical(mebr:::.app_review_badge_count(rv, gets()), 1L)
  # A No waits on Apply, so it counts as the one thing left.
  expect_identical(mebr:::.app_review_badge_count(rv, gets(verify_dupser_1 = "no", verify_dupser_2 = "yes")), 1L)
  expect_identical(mebr:::.app_review_badge_count(rv, gets(verify_dupser_1 = "no")), 2L)
  expect_identical(mebr:::.app_review_badge_count(rv, gets(verify_dupser_1 = "yes", verify_dupser_2 = "yes")), 0L)
})

test_that("the finding is answerable here, and the texts pointing here say a copy is corrected in the file", {
  crit <- function(...) data.frame(severity = "Critical", flag_code = c("TS_DUPLICATE_SERIES", ...),
                                   sheet = "TIMESERIES", column = "RAW_DATA_IDENTIFIER",
                                   stringsAsFactors = FALSE)
  rv <- list(verdicts = c(X = "FAIL"), unit_detections = list(), licence_detections = list(),
             missing_height_detections = list(), geo_transforms = NULL, meta_preview = NULL,
             decimal_restore = FALSE, campaign_detections = list(), dup_series_detections = dd_of(),
             flags = crit())
  expect_identical(mebr:::.app_answerable_topics(rv), "copies")
  expect_identical(mebr:::.app_n_answerable_questions(rv), 1L)
  # Another Critical beside it: not answerable here.
  rv2 <- rv; rv2$flags <- crit("TS_VALUE_CONFLICT")
  expect_length(mebr:::.app_answerable_topics(rv2), 0L)
  # No pair to ask about: nowhere to answer it.
  rv3 <- rv; rv3$dup_series_detections <- list()
  expect_length(mebr:::.app_answerable_topics(rv3), 0L)

  how <- strip(mebr:::.app_findings_howto(rv$flags, rv$verdicts, answerable = "copies", n_copies = 2L))
  # "have", not "recorded", in the first sentence.
  expect_match(how, paste("Answer the question on the Review tab . This Critical finding is about pairs of",
                          "sensors that have exactly the same measurements. If the sensors of a pair",
                          "really recorded these values, you can tell us there; if they are copies, correct",
                          "your file and upload it again."), fixed = TRUE)
  expect_false(grepl("nothing in your file needs to change", how, ignore.case = TRUE))
  how1 <- strip(mebr:::.app_findings_howto(rv$flags, rv$verdicts, answerable = "copies", n_copies = 1L))
  expect_match(how1, paste("about two sensors that have exactly the same measurements. If they really",
                           "recorded these values, you can tell us there; if they are copies, correct your",
                           "file and upload it again."), fixed = TRUE)
  # Beside the licence: nothing changes in the file for the licence alone.
  how2 <- strip(mebr:::.app_findings_howto(crit("LICENCE_NOT_ACCEPTED"), rv$verdicts,
                                           answerable = c("licence", "copies"), n_copies = 1L))
  expect_match(how2, "Nothing in your file needs to change for the licence. If they really", fixed = TRUE)
  # The how-to text for a missing height that the app can ask for
  # (MC_HEIGHT_MISSING) keeps its own wording.
  hf <- data.frame(severity = "Critical", flag_code = "MC_HEIGHT_MISSING", sheet = "METADATA",
                   column = "Sensor_height", stringsAsFactors = FALSE)
  expect_match(strip(mebr:::.app_findings_howto(hf, c(X = "FAIL"), answerable = "height", n_height = 1L)),
               "You can enter its height there, or add it to your file and upload it again.", fixed = TRUE)
})

# These are the record lines for a pair answered "no" (not a copy: the radio
# button reads "Yes, both sensors really recorded these values") and for a pair
# answered "yes" (a copy, or not sure). The "yes" line asks the submitter to
# correct the file.
rec_no <- function(ab) paste("You confirmed that", ab, "are not a copy: the sensors recorded these",
                             "values. The finding stays as a Major finding.")
rec_yes <- function(ab) paste("You indicated that", ab, "are a copy, or that you are not sure: please",
                              "correct your file. The finding stays as a Critical finding.")

test_that("each pair answered No is recorded in the approved words, and kept across steps", {
  ans <- c(`S1_T2|clim_ts_values|S1_T3|clim_ts_values` = "S1_T2 and S1_T3",
           `S2_T2|clim_ts_values|S2_T3|clim_ts_values` = "S2_T2 and S2_T3")
  rec <- mebr:::.app_submitter_confirmations(list(), function(id) NULL, dup_series_not_copies = ans,
                                             record_geo = FALSE)
  e <- Filter(function(x) identical(x$topic, "Copied series"), rec)
  expect_length(e, 2L)
  expect_identical(e[[1]]$asked, paste("You confirmed that S1_T2 and S1_T3 are not a copy: the sensors",
                                       "recorded these values. The finding stays as a Major finding."))
  expect_identical(e[[2]]$asked, rec_no("S2_T2 and S2_T3"))
  expect_false(grepl("told us", e[[1]]$asked, fixed = TRUE))
  expect_identical(e[[1]]$answer, no)
  expect_identical(e[[1]]$subject, "")
  expect_identical(e[[1]]$class, "confirmed_as_is")
  # The question as it was asked: without the card, the title for the pairs
  # recorded (both answered on one card of two).
  expect_identical(e[[1]]$question, "2 pairs of sensors have the same measurements. Did both sensors of each pair really record them?")
  expect_identical(e[[1]]$key, names(ans)[1])
  # The card on screen decides it: a pair answered on a card of three takes that
  # card's title, one answered on a card of its own "Two sensors ...". After the
  # title, the pair as the finding words it.
  q_on <- function(card, a) mebr:::.app_submitter_confirmations(list(dup_series_detections = card),
    function(id) NULL, dup_series_not_copies = a, record_geo = FALSE)[[1]]$question
  expect_identical(q_on(dd_of(3L), ans[1]),
                   paste("3 pairs of sensors have the same measurements. Did both sensors of each pair really record them?",
                         "S1_T2 (Temperature, +100 cm) and S1_T3 (Temperature, +100 cm): 20,904",
                         "measurements at the same times, all of them the same in both sensors"))
  expect_identical(q_on(dd_of(1L), ans[1]),
                   paste("Two sensors have the same measurements. Did both sensors really record them?",
                         "S1_T2 (Temperature, +100 cm) and S1_T3 (Temperature, +100 cm): 20,904",
                         "measurements at the same times, all of them the same in both sensors"))
  # As the record shows it: the line alone, "Copied series · You
  # confirmed that ...", with no "You confirmed as correct: No, ..." above it.
  lines <- strip(shiny::tagList(mebr:::.app_confirmation_lines(e)))
  expect_identical(lines, paste(
    "Copied series · You confirmed that S1_T2 and S1_T3 are not a copy: the sensors recorded these",
    "values. The finding stays as a Major finding. Copied series · You confirmed that S2_T2 and",
    "S2_T3 are not a copy: the sensors recorded these values. The finding stays as a Major finding."))
  expect_false(grepl("You confirmed as correct", lines, fixed = TRUE))
  expect_false(grepl("You confirmed as correct", strip(shiny::tagList(
    mebr:::.app_confirmation_lines(e, muted = TRUE))), fixed = TRUE))
  # Every other entry keeps its lead line.
  other <- list(list(class = "confirmed_as_is", topic = "Sensor heights", subject = "",
                     question = "Q", answer = "Centimetres", asked = "No change."))
  expect_identical(strip(shiny::tagList(mebr:::.app_confirmation_lines(other))),
                   "You confirmed as correct: Centimetres Sensor heights · No change.")
  # Two pairs read alike but for the sensors: both kept, and a build recording
  # them again adds nothing.
  m <- mebr:::.app_merge_confirmations(NULL, e[1])
  m <- mebr:::.app_merge_confirmations(m, e[2])
  expect_length(m, 2L)
  expect_length(mebr:::.app_merge_confirmations(m, rec, build = TRUE), 2L)
  # Nothing answered No: nothing recorded.
  expect_length(Filter(function(x) identical(x$topic, "Copied series"),
                       mebr:::.app_submitter_confirmations(list(), function(id) NULL, record_geo = FALSE)), 0L)
  expect_true("dup_series_answers" %in% mebr:::.APP_DECISION_FIELDS)
  expect_true("dup_series_detections" %in% mebr:::.APP_STATE_SNAPSHOT_FIELDS)
  expect_true(mebr:::.app_answers_applied(list(dup_series_answers = ans[1])))
  expect_false(mebr:::.app_answers_applied(list(dup_series_answers = NULL)))
})

test_that("each pair answered Yes, or not sure is recorded too, read from the card on screen", {
  # Every answer a submitter gives is recorded, at an Apply and at a build, from
  # the card's radios.
  dd <- dd_of(3L)
  rec <- mebr:::.app_submitter_confirmations(list(dup_series_detections = dd),
    gets(verify_dupser_1 = "yes", verify_dupser_2 = "no", verify_dupser_3 = "yes"),
    dup_series_not_copies = mebr:::.app_dup_series_answers_vec(dd, c("yes", "no", "yes")),
    record_geo = FALSE)
  e <- Filter(function(x) identical(x$topic, "Copied series"), rec)
  expect_identical(vapply(e, `[[`, "", "asked"),
                   c(rec_no("S2_T2 and S2_T3"),
                     paste("You indicated that S1_T2 and S1_T3 are a copy, or that you are not sure:",
                           "please correct your file. The finding stays as a Critical finding."),
                     rec_yes("S3_T1 and S3_T2")))
  y <- e[[2]]
  expect_identical(y$answer, yes)
  # An answer that leaves the fix to the file (class settle_in_file) gets a
  # block of its own in the PDF, while the No stays a finding confirmed as
  # correct (confirmed_as_is).
  expect_identical(y$class, "settle_in_file")
  expect_identical(e[[1]]$class, "confirmed_as_is")
  expect_identical(y$subject, "")
  expect_identical(y$key, dd[[1]]$key)
  expect_identical(y$question, paste(
    "3 pairs of sensors have the same measurements. Did both sensors of each pair really record them?",
    "S1_T2 (Temperature, +100 cm) and S1_T3 (Temperature, +100 cm): 20,904",
    "measurements at the same times, all of them the same in both sensors"))
  expect_identical(e[[1]]$question, paste(
    "3 pairs of sensors have the same measurements. Did both sensors of each pair really record them?",
    "S2_T2 (Temperature, +100 cm) and S2_T3 (Temperature, +100 cm): 29,407",
    "measurements at the same times, all of them the same in both sensors"))
  expect_false(y$lead)
  expect_true(y$one_answer)
  # Shown alone, like the No.
  expect_identical(strip(shiny::tagList(mebr:::.app_confirmation_lines(list(y)))),
                   paste("Copied series ·", rec_yes("S1_T2 and S1_T3")))
  # Nothing answered, or no card: nothing recorded.
  none <- mebr:::.app_submitter_confirmations(list(dup_series_detections = dd), gets(),
                                              record_geo = FALSE)
  expect_length(Filter(function(x) identical(x$topic, "Copied series"), none), 0L)
  expect_length(Filter(function(x) identical(x$topic, "Copied series"),
    mebr:::.app_submitter_confirmations(list(), gets(verify_dupser_1 = "yes"), record_geo = FALSE)), 0L)
  expect_identical(mebr:::.app_dup_series_answers_vec(dd, c("yes", "no", ""), "yes"),
                   c(`S1_T2|clim_ts_values|S1_T3|clim_ts_values` = "S1_T2 and S1_T3"))
})

test_that("one entry per pair: a later answer replaces it, the same answer adds nothing", {
  dd <- dd_of(2L)
  merge <- mebr:::.app_merge_confirmations
  at <- function(picks, no = character(0), card = dd)
    mebr:::.app_submitter_confirmations(list(dup_series_detections = card),
      do.call(gets, stats::setNames(as.list(picks), sprintf("verify_dupser_%d", seq_along(picks)))),
      dup_series_not_copies = no, record_geo = FALSE)
  # An Apply: pair 1 Yes, pair 2 No.
  r <- merge(NULL, at(c("yes", "no"), mebr:::.app_dup_series_answers_vec(dd, c("yes", "no"))))
  expect_identical(vapply(r, `[[`, "", "asked"),
                   c(rec_no("S2_T2 and S2_T3"), rec_yes("S1_T2 and S1_T3")))
  # The next Apply: pair 1, now on a card of its own, answered Yes again: no
  # second entry.
  r2 <- merge(r, at("yes", card = dd[1]))
  expect_identical(r2, r)
  # A build recording the same answers again adds nothing either.
  expect_identical(merge(r, at(c("yes", "no"), mebr:::.app_dup_series_answers_vec(dd, c("yes", "no"))),
                         build = TRUE), r)
  # Pair 1 answered No later: its Yes is replaced, where it stood.
  r3 <- merge(r, at("no", mebr:::.app_dup_series_answers_vec(dd[1], "no"), card = dd[1]))
  expect_identical(vapply(r3, `[[`, "", "asked"),
                   c(rec_no("S2_T2 and S2_T3"), rec_no("S1_T2 and S1_T3")))
  expect_identical(r3[[2]]$answer, no)
  expect_identical(r3[[2]]$class, "confirmed_as_is")
  expect_identical(r3[[2]]$question, paste(
    "Two sensors have the same measurements. Did both sensors really record them?",
    "S1_T2 (Temperature, +100 cm) and S1_T3 (Temperature, +100 cm): 20,904",
    "measurements at the same times, all of them the same in both sensors"))
  # An entry without one_answer (an answer that a later answer to the same
  # question does not replace) is matched on its class, topic, subject, answer
  # and key, so two answers that read differently both stay.
  u <- list(list(class = "changed_on_request", topic = "Measurement units", subject = "temperature",
                 question = "Q", answer = "A", asked = "x", stage = "unit_answer", key = "T|blank"))
  u2 <- u; u2[[1]]$answer <- "B"
  expect_length(merge(u, u2), 2L)
  # A unit question also has one entry per group (one_answer = TRUE), like a
  # pair: the unit given later replaces the earlier one where it stood.
  unit <- function(v) mebr:::.app_submitter_confirmations(list(), gets(),
    unit_answers = c(`TEMPERATURE|blank` = v), record_geo = FALSE)
  m <- merge(merge(NULL, unit("CELSIUS")), unit("FAHRENHEIT"))
  expect_length(m, 1L)
  expect_identical(m[[1]]$asked,
                   "Set the unit of these sensors to degrees Fahrenheit. Your file left it empty.")
})

test_that("the Critical and Major cards show their own text alone: no general line, no example", {
  maj_desc <- paste(
    "Two sensors have the same measurements: exactly the same value at 99% or more of the times",
    "they both have a measurement. Such a match usually means one sensor's measurements were",
    "copied under the other sensor's Raw_data_identifier, but you confirmed that the sensors really",
    "recorded these values:",
    "\n• S1_T2 (Temperature, +100 cm) and S1_T3 (Temperature, +100 cm): 20,904 measurements at the same times, all of them the same in both sensors")
  maj_fix <- paste("Nothing to change in your file: your answer is recorded in the report. If a pair",
                   "turns out to be a copy after all, please correct your file and upload it again.")
  detail <- paste0(maj_desc, "\nFix: ", maj_fix)
  card <- function(sev, d = detail) strip(mebr:::.flag_row("TIMESERIES", "RAW_DATA_IDENTIFIER", sev,
    "TS_DUPLICATE_SERIES", detail = mebr:::.app_finding_detail("TS_DUPLICATE_SERIES", d),
    fix = mebr:::.app_finding_fix("TS_DUPLICATE_SERIES", d)))
  m <- card("Major")
  # The finding's own text and fix, and nothing of the glossary's.
  expect_match(m, strip(maj_desc), fixed = TRUE)
  expect_match(m, paste("How to fix", maj_fix), fixed = TRUE)
  expect_false(grepl("Two sensors have the same measurements: at 99%", m, fixed = TRUE))
  expect_false(grepl("Example:", m, fixed = TRUE))
  expect_false(grepl(mebr:::.FLAG_EXAMPLES[["TS_DUPLICATE_SERIES"]], m, fixed = TRUE))
  expect_false(grepl("flagx-issue", paste(as.character(mebr:::.flag_row("TIMESERIES",
    "RAW_DATA_IDENTIFIER", "Major", "TS_DUPLICATE_SERIES", detail = "x")), collapse = " "), fixed = TRUE))
  g <- mebr:::.flag_glossary_entry("TS_DUPLICATE_SERIES", NULL, "Major")
  expect_identical(g$description, "")
  expect_null(g$example)
  # The Critical shows its own text alone too. Otherwise the general paragraph
  # and the finding's opening would say nearly the same thing one above the
  # other. The glossary tables keep the general line and the example.
  crit <- mebr:::.flag_glossary_entry("TS_DUPLICATE_SERIES", NULL, "Critical")
  expect_identical(crit$description, "")
  expect_null(crit$example)
  expect_identical(crit$suggestion, mebr:::.glossary_suggestion("TS_DUPLICATE_SERIES", "Critical"))
  cd <- paste0(maj_desc, "\nFix: ", "For each pair, please find out which of the two sensors")
  cc <- card("Critical", cd)
  expect_false(grepl("We flag a pair when the two sensors have a measurement at 100 or more", cc, fixed = TRUE))
  expect_false(grepl("Example:", cc, fixed = TRUE))
  expect_match(mebr:::.glossary_description("TS_DUPLICATE_SERIES", "CRITICAL"),
               "We flag a pair when the two sensors have a measurement at 100 or more", fixed = TRUE)
  # Any other finding keeps its line and example.
  expect_identical(mebr:::.flag_glossary_entry("TS_VALUE_CONFLICT", NULL, "Major")$example,
                   mebr:::.FLAG_EXAMPLES[["TS_VALUE_CONFLICT"]])
})

# ---- the app, end to end ----------------------------------------------------

# ExamplePass with four loggers in two copied pairs: DemoPlot1 and DemoPlot2 hold
# one series, DemoPlot3 and DemoPlot4 another, 300 hourly measurements each,
# within Metadata's dates. Nothing else in it blocks.
.two_copied_pairs_xlsx <- function(dir) {
  md <- .ex_sheet("Metadata")
  md$End_date_day <- 13
  rows <- lapply(1:4, function(k) {
    r <- md[1, , drop = FALSE]
    r$meta_id <- k; r$Raw_data_identifier <- sprintf("DemoPlot%d_Temperature", k)
    r$Logger_code <- sprintf("DemoPlot%d", k)
    r
  })
  n <- 300L; t <- as.POSIXct("2023-06-01", tz = "UTC") + (seq_len(n) - 1L) * 3600
  mk <- function(k, v) data.frame(Raw_data_identifier = sprintf("DemoPlot%d_Temperature", k),
    Year = as.integer(format(t, "%Y")), Month = as.integer(format(t, "%m")),
    Day = as.integer(format(t, "%d")), `Time (24H)` = format(t, "%H:%M:%S"),
    clim_ts_values = v, check.names = FALSE)
  v1 <- round(15 + 5 * sin(seq_len(n) / 6), 2)
  v2 <- round(12 + 3 * cos(seq_len(n) / 5), 2)
  .wb(dir, id = "Copies", set = list(Metadata = do.call(rbind, rows),
    `Raw time series data` = rbind(mk(1, v1), mk(2, v1), mk(3, v2), mk(4, v2))))
}

test_that("the copied-series question is asked, answered per pair, applied, recorded and undone (end to end)", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr")) skip_if_not_installed(p)
  local_app_worker()
  fx <- .two_copied_pairs_xlsx(withr::local_tempdir())
  got <- new.env()
  sev_of <- function(fl) sort(fl$severity[fl$flag_code == "TS_DUPLICATE_SERIES"])
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(name = "Copies.xlsx", size = file.size(fx), type = "",
                                        datapath = fx, stringsAsFactors = FALSE))
    session$setInputs(check = 1)
    got$checked <- pump_until(session, function() run_finished(rv))
    got$v1 <- unname(rv$verdicts)
    got$sev1 <- sev_of(rv$flags)
    got$q1 <- rv$dup_series_detections
    got$cards <- paste(unlist(output$verify_cards), collapse = " ")
    got$gate <- attr(.banner_action(rv, uncertain_acked = TRUE), "gate")
    got$banner <- paste(unlist(output$verdict_banner), collapse = " ")

    # The first pair is not a copy; the second is, or the submitter is not sure.
    session$setInputs(verify_dupser_1 = "no", verify_dupser_2 = "yes")
    session$setInputs(verify_apply = 1)
    pump_until(session, function() !is.null(rv$proc), max_real_secs = 30)
    got$rechecked <- pump_until(session, function() run_finished(rv))
    got$v2 <- unname(rv$verdicts)
    got$sev2 <- sev_of(rv$flags)
    got$det2 <- rv$flags$detail[rv$flags$flag_code == "TS_DUPLICATE_SERIES" &
                                rv$flags$severity == "Major"]
    got$answers2 <- rv$dup_series_answers
    got$q2 <- rv$dup_series_detections
    got$conf2 <- Filter(function(x) identical(x$topic, "Copied series"), rv$confirmations)

    # Then the second too: only the Major is left, and the file passes.
    session$setInputs(verify_dupser_1 = "no")
    session$setInputs(verify_apply = 2)
    pump_until(session, function() !is.null(rv$proc), max_real_secs = 30)
    got$rechecked3 <- pump_until(session, function() run_finished(rv))
    got$v3 <- unname(rv$verdicts)
    got$sev3 <- sev_of(rv$flags)
    got$q3 <- rv$dup_series_detections
    got$conf3 <- Filter(function(x) identical(x$topic, "Copied series"), rv$confirmations)

    # Back rolls the last answer back with everything else.
    session$setInputs(verify_step_back = 1)
    session$setInputs(confirm_step_back = 1)
    got$v4 <- unname(rv$verdicts)
    got$answers4 <- rv$dup_series_answers
    got$q4 <- rv$dup_series_detections
    got$conf4 <- Filter(function(x) identical(x$topic, "Copied series"), rv$confirmations)
  })
  k1 <- "DemoPlot1_Temperature|clim_ts_values|DemoPlot2_Temperature|clim_ts_values"
  expect_true(got$checked)
  expect_identical(got$v1, "FAIL")
  expect_identical(got$sev1, "Critical")
  expect_length(got$q1, 2L)
  expect_identical(got$q1[[1]]$key, k1)
  expect_match(got$cards, "verify_dupser_2", fixed = TRUE)
  expect_match(got$cards, "2 pairs of sensors have the same measurements. Did both sensors of each pair really record them?",
               fixed = TRUE)
  expect_identical(got$gate, "answerable")
  expect_match(got$banner, "Verdict: waiting for your answers", fixed = TRUE)

  expect_true(got$rechecked)
  expect_identical(got$v2, "FAIL")
  expect_identical(got$sev2, c("Critical", "Major"))
  # The Major finding lists the pair answered No, and only that one, in its
  # own words: the confirmation, then the pair.
  expect_match(got$det2, paste("^Two sensors have the same measurements: exactly the same value at 99%",
                               "or more of the times they both have a measurement. Such a match usually means one",
                               "sensor's measurements were copied under",
                               "the other sensor's Raw_data_identifier, but you confirmed that the",
                               "sensors really recorded these values:\n"))
  expect_match(got$det2, "DemoPlot1_Temperature (", fixed = TRUE)
  expect_false(grepl("DemoPlot3_Temperature", got$det2, fixed = TRUE))
  expect_match(got$det2, paste("Fix: Nothing to change in your file: your answer is recorded in the",
                               "report. If a pair turns out to be a copy after all, please correct",
                               "your file and upload it again.$"))
  expect_identical(names(got$answers2), k1)
  expect_identical(unname(got$answers2), "DemoPlot1_Temperature and DemoPlot2_Temperature")
  expect_length(got$q2, 1L)
  expect_identical(got$q2[[1]]$a, "DemoPlot3_Temperature")
  # Both answers of the Apply are recorded: the No and the "Yes, or not sure".
  expect_length(got$conf2, 2L)
  expect_identical(got$conf2[[1]]$asked, rec_no("DemoPlot1_Temperature and DemoPlot2_Temperature"))
  expect_identical(got$conf2[[2]]$asked, rec_yes("DemoPlot3_Temperature and DemoPlot4_Temperature"))
  # The question as the card asked it, two pairs, then the pair as the finding
  # words it.
  t2 <- "2 pairs of sensors have the same measurements. Did both sensors of each pair really record them?"
  expect_identical(vapply(got$conf2, function(x) x$question, character(1)),
                   paste(t2, vapply(got$q1, `[[`, "", "pair")))
  expect_match(got$q1[[1]]$pair, paste("^DemoPlot1_Temperature [(]Temperature, .*[)] and",
                                       "DemoPlot2_Temperature [(]Temperature, .*[)]: 300 measurements at the",
                                       "same times, all of them the same in both sensors, from 1 June 2023",
                                       "at 00:00 to 13 June 2023 at 11:00[.] These are all the measurements",
                                       "of both sensors[.]$"))
  expect_identical(vapply(got$conf2, function(x) x$class, character(1)),
                   c("confirmed_as_is", "settle_in_file"))

  expect_true(got$rechecked3)
  expect_identical(got$v3, "PASS")
  expect_identical(got$sev3, "Major")
  expect_length(got$q3, 0L)
  # The second pair's No replaced its Yes, where it stood: one entry per pair.
  expect_length(got$conf3, 2L)
  expect_identical(vapply(got$conf3, function(x) x$asked, character(1)),
                   c(rec_no("DemoPlot1_Temperature and DemoPlot2_Temperature"),
                     rec_no("DemoPlot3_Temperature and DemoPlot4_Temperature")))
  # The first entry as it was asked; the second pair was asked on a card of its own.
  expect_identical(vapply(got$conf3, function(x) x$question, character(1)),
                   c(paste("2 pairs of sensors have the same measurements. Did both sensors of each pair really record them?",
                           got$q1[[1]]$pair),
                     paste("Two sensors have the same measurements. Did both sensors really record them?",
                           got$q2[[1]]$pair)))

  # Back: the record as it was after the first Apply, the Yes included.
  expect_identical(got$v4, "FAIL")
  expect_identical(names(got$answers4), k1)
  expect_length(got$q4, 1L)
  expect_length(got$conf4, 2L)
  expect_identical(got$conf4[[2]]$asked, rec_yes("DemoPlot3_Temperature and DemoPlot4_Temperature"))
})

test_that("a Yes is recorded once at the report build, beside the No applied before (end to end)", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr")) skip_if_not_installed(p)
  local_app_worker()
  fx <- .two_copied_pairs_xlsx(withr::local_tempdir())
  got <- new.env()
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(name = "Copies.xlsx", size = file.size(fx), type = "",
                                        datapath = fx, stringsAsFactors = FALSE))
    session$setInputs(check = 1)
    got$checked <- pump_until(session, function() run_finished(rv))
    session$setInputs(verify_dupser_1 = "no", verify_dupser_2 = "yes")
    session$setInputs(verify_apply = 1)
    pump_until(session, function() !is.null(rv$proc), max_real_secs = 30)
    got$rechecked <- pump_until(session, function() run_finished(rv))
    # The pair left answered "Yes, or not sure" again, and the report built.
    session$setInputs(verify_dupser_1 = "yes")
    got$footer <- paste(unlist(output$verify_footer), collapse = " ")
    session$setInputs(unit_review_only = 1)
    got$built <- pump_until(session, function() run_finished(rv) && !is.null(rv$dl_kind),
                            max_real_secs = 600)
    got$kind <- rv$dl_kind
    got$conf <- Filter(function(x) identical(x$topic, "Copied series"), rv$confirmations)
    got$panel <- paste(unlist(output$verify_checklist), collapse = " ")
  })
  expect_true(got$checked)
  expect_true(got$rechecked)
  expect_match(got$footer, "unit_review_only", fixed = TRUE)
  expect_true(got$built)
  expect_identical(got$kind, "revision")
  expect_identical(vapply(got$conf, function(x) x$asked, character(1)),
                   c(rec_no("DemoPlot1_Temperature and DemoPlot2_Temperature"),
                     rec_yes("DemoPlot3_Temperature and DemoPlot4_Temperature")))
  # The settled record shows both lines.
  expect_match(strip(got$panel), paste("Copied series ·",
                                       rec_yes("DemoPlot3_Temperature and DemoPlot4_Temperature")),
               fixed = TRUE)
})
