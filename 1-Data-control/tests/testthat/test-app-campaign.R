# The campaign question in the app (app_server.R): one logger used in several
# campaigns, confirmed on the Review tab, after which each campaign gets its own
# identifier, <id>_1, <id>_2, and so on. It is a question the submitter confirms
# rather than an automatic rename. The pipeline half is in
# test-repeated-identifiers.R.

skip_if_not_installed("shiny")

html_of <- function(x) paste(as.character(x), collapse = " ")
strip <- function(h) trimws(gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", html_of(h))))
gets <- function(...) {
  v <- list(...)
  function(id) if (id %in% names(v)) v[[id]] else NULL
}
# Two cases as detect_campaign_split returns them, `n_rep` repeated in all.
cd_of <- function(n_rep = 2L) {
  one <- function(id, y2) list(id = id, sensor_code = "T1", campaigns = data.frame(
    start = c("2012-11-08", y2), end = c("2013-05-18", "2014-04-29"), site = c("1N", "10N"),
    readings = c(1152L, 1994L), identifier = paste0(id, c("_1", "_2")), stringsAsFactors = FALSE))
  structure(list(one("L1", "2013-06-01"), one("L2", "2013-06-01")), n_repeated = n_rep)
}

test_that("the card lists every campaign with its new identifier and chooses nothing", {
  h <- html_of(mebr:::.app_verify_card_campaign(cd_of()))
  expect_match(h, paste("2 Raw_data_identifiers are each one logger used in several campaigns. Give each",
                        "campaign its own Raw_data_identifier?"), fixed = TRUE)
  expect_match(h, "L1_1")
  expect_match(h, "L1_2")
  expect_false(grepl("keeps its name", h, fixed = TRUE))
  expect_match(h, "1,994")
  expect_match(h, "no row is removed", fixed = TRUE)
  expect_false(grepl("checked", h, fixed = TRUE))
  expect_false(grepl("other Raw_data_identifier", h, fixed = TRUE))
  expect_match(h, "Each is on several Metadata rows", fixed = TRUE)
  # One identifier: the whole card, word for word.
  one <- structure(cd_of()[1], n_repeated = 1L)
  h1 <- mebr:::.app_verify_card_campaign(one)
  txt <- trimws(gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", html_of(h1))))
  expect_match(txt, paste(
    "L1 is one logger used in several campaigns. Give each campaign its own Raw_data_identifier?",
    "It is on several Metadata rows whose periods follow each other, and every measurement falls within those",
    "dates, or within a day of them. The measurements link to Metadata by Raw_data_identifier alone, so each",
    "campaign needs its own. We add _1, _2, … to the identifier of each campaign, in date order, on its",
    "Metadata row and on the measurements of its dates. Nothing else in your file changes, and no row is removed.",
    "Raw_data_identifier Campaign Site Measurements Becomes",
    "L1 2012-11-08 to 2013-05-18 1N 1,152 L1_1",
    "L1 2013-06-01 to 2014-04-29 10N 1,994 L1_2",
    "Yes, give each campaign its own Raw_data_identifier",
    "No, leave them as they are (the submission stays blocked)"), fixed = TRUE)
  expect_false(grepl("readings", txt, ignore.case = TRUE))
  fl <- data.frame(severity = "Critical", flag_code = "CROSSREF_DUPLICATE_KEY", sheet = "METADATA",
                   column = "Metadata", stringsAsFactors = FALSE)
  # The strip above the findings names the Raw_data_identifier, as the card does.
  strip <- function(h) trimws(gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", html_of(h))))
  expect_match(strip(mebr:::.app_findings_howto(fl, c(X = "FAIL"), answerable = "campaigns", n_campaign = 1L)),
               paste("This Critical finding is about a Raw_data_identifier that is one logger used in",
                     "several campaigns, so nothing in your file needs to change for it."), fixed = TRUE)
  expect_match(html_of(mebr:::.app_findings_howto(fl, c(X = "FAIL"), answerable = "campaigns", n_campaign = 2L)),
               "about Raw_data_identifiers that are each one logger used in several campaigns", fixed = TRUE)
  # The card also names the other repeated Raw_data_identifiers in the file and
  # leaves them to the submitter. The text for several of them follows the
  # wording of the text for one (below).
  plain <- function(h) trimws(gsub("[[:space:]]+", " ", gsub("&#39;", "'", gsub("<[^>]+>", " ", html_of(h)),
                                                              fixed = TRUE)))
  h3 <- plain(mebr:::.app_verify_card_campaign(cd_of(n_rep = 5L)))
  expect_match(h3, paste("Your file repeats 3 other Raw_data_identifiers for other reasons, for example on rows",
                         "whose periods overlap or that have no complete start or end date; those stay in",
                         "Findings, where the reasons are given, and to solve them you'll need to settle them in",
                         "your uploaded file."), fixed = TRUE)
  # Counted as identifiers, not (identifier, Sensor_code) keys: one logger with
  # four Sensor_codes is one other identifier.
  cd1 <- cd_of(n_rep = 6L); attr(cd1, "n_other_ids") <- 1L
  h1 <- plain(mebr:::.app_verify_card_campaign(cd1))
  expect_match(h1, paste("Your file repeats 1 other Raw_data_identifier for another reason, for example on rows",
                         "whose periods overlap or that have no complete start or end date; it stays in",
                         "Findings, where the reason is given, and to solve it you'll need to settle it in your",
                         "uploaded file."), fixed = TRUE)
  expect_false(grepl("only you can settle", paste(h1, h3), fixed = TRUE))
})

test_that("step 4e counts the other repeated identifiers, and \"I don't know\" keeps the campaign question open", {
  m <- data.frame(meta_id = 1:6, Raw_data_identifier = c("L1", "L1", "P", "P", "P", "P"),
                  Sensor_code = c("T1", "T1", "T1", "T2", "T1", "T2"), stringsAsFactors = FALSE)
  m$Start_date_year <- c(2012L, 2013L, 2012L, 2012L, 2013L, 2013L)
  m$Start_date_month <- c(11L, 6L, 11L, 11L, 6L, 6L); m$Start_date_day <- c(8L, 1L, 8L, 8L, 1L, 1L)
  m$End_date_year <- c(2013L, 2014L, 2013L, 2013L, 2014L, 2014L)
  m$End_date_month <- c(5L, 4L, 5L, 5L, 4L, 4L); m$End_date_day <- c(18L, 29L, 18L, 18L, 29L, 29L)
  cases <- mebr:::.campaign_cases(list(Metadata = m))
  other <- unique(vapply(Filter(function(cs) !cs$kind %in% mebr:::.CAMPAIGN_ASKED, cases), `[[`, "", "id"))
  expect_identical(length(cases), 3L)
  expect_identical(other, c("L1", "P"))
  f <- html_of(mebr:::.app_verify_footer(list(), n_campaigns = 1L, unit_unknown = TRUE, n_units = 1L))
  expect_match(f, "answer the other questions above and apply them", fixed = TRUE)
  f2 <- html_of(mebr:::.app_verify_footer(list(), n_campaigns = 1L, unit_unknown = TRUE, n_units = 1L,
                                          campaign_declined = TRUE))
  expect_false(grepl("answer the other questions", f2, fixed = TRUE))
})

test_that("only a yes sends identifiers, and the checklist, footer and badge agree", {
  cd <- cd_of()
  expect_identical(mebr:::.app_campaign_pick(cd, gets()), "")
  expect_identical(mebr:::.app_campaign_pick(cd, gets(verify_campaign = "yes")), "yes")
  expect_identical(mebr:::.app_campaign_answers_vec(cd, "yes"), c("L1", "L2"))
  expect_length(mebr:::.app_campaign_answers_vec(cd, "no"), 0L)
  expect_length(mebr:::.app_campaign_answers_vec(list(), "yes"), 0L)

  row <- function(pick) html_of(mebr:::.app_verify_checklist(
    list(), all_pass = FALSE, campaign_detections = cd, campaign_pick = pick))
  expect_match(row(""), "Confirm the campaigns of the 2 Raw_data_identifiers")
  expect_match(row("yes"), "Each campaign of the 2 Raw_data_identifiers gets its own Raw_data_identifier")
  expect_match(row("no"), paste("The repeated Raw_data_identifiers stay a Critical finding until each campaign",
                                "has its own Raw_data_identifier in your file."), fixed = TRUE)
  # The summary line after "Yes".
  row1 <- html_of(mebr:::.app_verify_checklist(list(), all_pass = FALSE,
                                               campaign_detections = structure(cd[1], n_repeated = 1L),
                                               campaign_pick = "yes"))
  expect_match(row1, "Each campaign of L1 gets its own Raw_data_identifier", fixed = TRUE)

  none <- html_of(mebr:::.app_verify_footer(list(), n_campaigns = 2L))
  expect_true(grepl("disabled", none, fixed = TRUE))
  expect_match(none, "Answer the question above to apply your answer.", fixed = TRUE)
  live <- html_of(mebr:::.app_verify_footer(list(), n_campaigns = 2L, campaign_answered = TRUE))
  expect_match(live, "verify_apply")
  expect_false(grepl("disabled", live, fixed = TRUE))
  # "No" is an answer: the footer says there is nothing to apply and offers the
  # report, not "choose yes".
  no <- html_of(mebr:::.app_verify_footer(list(), n_campaigns = 2L, campaign_declined = TRUE))
  expect_match(no, paste("You chose to leave the Raw_data_identifiers as they are, so there is nothing",
                         "to apply. You can build the report and workbook now, then give each",
                         "campaign its own Raw_data_identifier in your file and upload it again."), fixed = TRUE)
  expect_match(no, "unit_review_only", fixed = TRUE)
  expect_false(grepl("verify_apply", no, fixed = TRUE))
  no2 <- html_of(mebr:::.app_verify_footer(list(), n_campaigns = 2L, campaign_declined = TRUE,
                                           n_licences = 1L))
  expect_match(no2, "answer the other questions above", fixed = TRUE)
  expect_match(no2, "You chose to leave the Raw_data_identifiers as they are. You can still answer", fixed = TRUE)
  expect_match(no2, "give each campaign its own Raw_data_identifier in your file", fixed = TRUE)
  # One Raw_data_identifier asked about: the "No" texts in the singular.
  one <- structure(cd[1], n_repeated = 1L)
  expect_match(html_of(mebr:::.app_verify_checklist(list(), all_pass = FALSE, campaign_detections = one,
                                                    campaign_pick = "no")),
               paste("The repeated Raw_data_identifier stays a Critical finding until each campaign",
                     "has its own Raw_data_identifier in your file."), fixed = TRUE)
  no1 <- html_of(mebr:::.app_verify_footer(list(), n_campaigns = 1L, campaign_declined = TRUE))
  expect_match(no1, paste("You chose to leave the Raw_data_identifier as it is, so there is nothing",
                          "to apply. You can build the report and workbook now, then give each",
                          "campaign its own Raw_data_identifier in your file and upload it again."), fixed = TRUE)
  no1b <- html_of(mebr:::.app_verify_footer(list(), n_campaigns = 1L, campaign_declined = TRUE,
                                            n_licences = 1L))
  expect_match(no1b, "You chose to leave the Raw_data_identifier as it is. You can still answer", fixed = TRUE)
  expect_false(grepl("Raw_data_identifiers", paste(no1, no1b), fixed = TRUE))

  rv <- list(verdicts = c(X = "FAIL"), dl_kind = NULL, sheet_detections = list(),
             campaign_detections = cd, flags = data.frame())
  expect_identical(mebr:::.app_review_badge_count(rv, gets()), 1L)
  expect_identical(mebr:::.app_review_badge_count(rv, gets(verify_campaign = "yes")), 1L)
  expect_identical(mebr:::.app_review_badge_count(rv, gets(verify_campaign = "no")), 0L)
})

test_that("the finding counts as answerable only when the question covers every repeat", {
  rv <- list(verdicts = c(X = "FAIL"), unit_detections = list(), licence_detections = list(),
             missing_height_detections = list(), geo_transforms = NULL, meta_preview = NULL,
             decimal_restore = FALSE, campaign_detections = cd_of(),
             flags = data.frame(severity = "Critical", flag_code = "CROSSREF_DUPLICATE_KEY",
                                sheet = "METADATA", column = "Metadata", stringsAsFactors = FALSE))
  expect_identical(mebr:::.app_answerable_topics(rv), "campaigns")
  how <- html_of(mebr:::.app_findings_howto(rv$flags, rv$verdicts, answerable = "campaigns"))
  expect_match(how, "Confirm the campaigns on the")
  # A repeat the question does not cover (rows the same apart from meta_id, say)
  # stays the submitter's: the finding is not answerable here.
  rv$campaign_detections <- cd_of(n_rep = 3L)
  expect_length(mebr:::.app_answerable_topics(rv), 0L)
  # Another Critical alongside: not answerable either.
  rv$campaign_detections <- cd_of()
  rv$flags <- rbind(rv$flags, data.frame(severity = "Critical", flag_code = "TS_VALUE_CONFLICT",
                                         sheet = "TIMESERIES", column = NA, stringsAsFactors = FALSE))
  expect_length(mebr:::.app_answerable_topics(rv), 0L)
})

test_that("the answer is recorded, kept across steps and part of a build", {
  rec <- mebr:::.app_submitter_confirmations(list(), function(id) NULL, campaign_split = c("L1", "L2"),
                                             record_geo = FALSE)
  stages <- vapply(rec, function(e) e$stage %||% NA_character_, "")
  expect_identical(sum(stages == "campaign_split", na.rm = TRUE), 2L)
  # In the card's words.
  e <- Filter(function(x) identical(x$subject, "L1"), rec)[[1]]
  expect_identical(e$question, paste("L1 is one logger used in several campaigns. Give each campaign its own",
                                     "Raw_data_identifier?"))
  expect_identical(e$answer, "Yes")
  expect_identical(e$asked, paste("Give each campaign of L1 its own Raw_data_identifier (L1_1, L1_2, … in",
                                  "date order, and a letter where that name is already taken), on its Metadata",
                                  "row and on the measurements of its dates."))
  expect_true("campaign_answers" %in% mebr:::.APP_DECISION_FIELDS)
  expect_true("campaign_detections" %in% mebr:::.APP_STATE_SNAPSHOT_FIELDS)
  expect_true(mebr:::.app_answers_applied(list(campaign_answers = "L1")))
  expect_false(mebr:::.app_answers_applied(list(campaign_answers = NULL)))
})

# The whole record line for a "No", with "please give".
rec_camp_no <- function(id) paste("You chose to leave", id, "as it is: please give each campaign its",
                                  "own Raw_data_identifier in your file. The finding stays as a",
                                  "Critical finding.")

test_that("a No is recorded too, one entry per identifier asked, in the approved words", {
  cd <- cd_of()
  rec <- mebr:::.app_submitter_confirmations(list(campaign_detections = cd),
                                             gets(verify_campaign = "no"), record_geo = FALSE)
  e <- Filter(function(x) identical(x$topic, "Campaigns"), rec)
  expect_length(e, 2L)
  expect_identical(e[[1]]$asked, paste("You chose to leave L1 as it is: please give each campaign its own",
                                       "Raw_data_identifier in your file. The finding stays as a Critical",
                                       "finding."))
  expect_identical(e[[2]]$asked, rec_camp_no("L2"))
  # An answer that leaves the fix to the file.
  expect_identical(e[[1]]$class, "settle_in_file")
  expect_identical(e[[1]]$subject, "")
  expect_identical(e[[1]]$answer, "No, leave them as they are (the submission stays blocked)")
  expect_identical(e[[1]]$question, paste("L1 is one logger used in several campaigns. Give each campaign",
                                          "its own Raw_data_identifier?"))
  expect_identical(e[[1]]$key, "L1")
  # As the record shows it: "Campaigns · You chose to leave L1 ...", alone.
  expect_identical(strip(shiny::tagList(mebr:::.app_confirmation_lines(e[1]))),
                   paste("Campaigns ·", rec_camp_no("L1")))
  # The card's answers are the record's.
  h <- html_of(mebr:::.app_verify_card_campaign(cd))
  expect_match(h, "No, leave them as they are (the submission stays blocked)", fixed = TRUE)
  expect_match(h, "Yes, give each campaign its own Raw_data_identifier", fixed = TRUE)
  # Unanswered, or a yes: no No entry.
  for (g in list(gets(), gets(verify_campaign = "yes")))
    expect_length(Filter(function(x) identical(x$asked, rec_camp_no("L1")),
      mebr:::.app_submitter_confirmations(list(campaign_detections = cd), g, record_geo = FALSE)), 0L)
  # A yes given later for the same identifier replaces its No, where it stood;
  # the No given again adds nothing.
  merge <- mebr:::.app_merge_confirmations
  r <- merge(NULL, rec)
  expect_identical(merge(r, rec, build = TRUE), r)
  later <- mebr:::.app_submitter_confirmations(list(), gets(), campaign_split = "L1", record_geo = FALSE)
  r2 <- merge(r, later)
  expect_length(r2, 2L)
  expect_identical(r2[[1]]$answer, "Yes")
  expect_identical(r2[[1]]$stage, "campaign_split")
  expect_identical(r2[[2]]$asked, rec_camp_no("L2"))
})

# ---- the app, end to end ----------------------------------------------------

test_that("the campaign question is asked, answered, applied, recorded and undone (end to end)", {
  # Through the app's own worker: the one answer that renames submitter
  # identifiers.
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr")) skip_if_not_installed(p)
  local_app_worker()
  fx <- .two_campaign_xlsx(withr::local_tempdir())
  L <- attr(fx, "logger")
  got <- new.env()
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(name = "Camp.xlsx", size = file.size(fx), type = "",
                                        datapath = fx, stringsAsFactors = FALSE))
    session$setInputs(check = 1)
    got$checked <- pump_until(session, function() run_finished(rv))
    got$v1 <- unname(rv$verdicts)
    got$q <- rv$campaign_detections
    got$cards <- paste(unlist(output$verify_cards), collapse = " ")
    got$gate <- attr(.banner_action(rv, uncertain_acked = TRUE), "gate")

    session$setInputs(verify_campaign = "yes")
    session$setInputs(verify_apply = 1)
    pump_until(session, function() !is.null(rv$proc), max_real_secs = 30)
    got$rechecked <- pump_until(session, function() run_finished(rv))
    got$v2 <- unname(rv$verdicts)
    got$codes2 <- rv$flags$flag_code
    got$answers <- rv$campaign_answers
    got$q2 <- rv$campaign_detections
    got$conf <- Filter(function(x) identical(x$stage, "campaign_split"), rv$confirmations)

    # Back rolls the answer back with everything else.
    session$setInputs(verify_step_back = 1)
    session$setInputs(confirm_step_back = 1)
    got$v3 <- unname(rv$verdicts)
    got$answers3 <- rv$campaign_answers
    got$q3 <- rv$campaign_detections
  })
  expect_true(got$checked)
  expect_identical(got$v1, "FAIL")
  expect_length(got$q, 1L)
  expect_identical(got$q[[1]]$id, L)
  expect_match(got$cards, "verify_campaign", fixed = TRUE)
  expect_identical(got$gate, "answerable")

  expect_true(got$rechecked)
  expect_identical(got$v2, "PASS")
  expect_false("CROSSREF_DUPLICATE_KEY" %in% got$codes2)
  expect_identical(got$answers, L)
  expect_length(got$q2, 0L)
  expect_length(got$conf, 1L)

  expect_identical(got$v3, "FAIL")
  expect_null(got$answers3)
  expect_length(got$q3, 1L)
})

test_that("a No to the campaign question is in the record of the report build (end to end)", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr")) skip_if_not_installed(p)
  local_app_worker()
  fx <- .two_campaign_xlsx(withr::local_tempdir())
  L <- attr(fx, "logger")
  got <- new.env()
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(name = "Camp.xlsx", size = file.size(fx), type = "",
                                        datapath = fx, stringsAsFactors = FALSE))
    session$setInputs(check = 1)
    got$checked <- pump_until(session, function() run_finished(rv))
    # No: nothing to apply, so the footer offers the report and workbook.
    session$setInputs(verify_campaign = "no")
    got$footer <- paste(unlist(output$verify_footer), collapse = " ")
    session$setInputs(unit_review_only = 1)
    got$built <- pump_until(session, function() run_finished(rv) && !is.null(rv$dl_kind),
                            max_real_secs = 600)
    got$v <- unname(rv$verdicts)
    got$conf <- Filter(function(x) identical(x$topic, "Campaigns"), rv$confirmations)
  })
  expect_true(got$checked)
  expect_match(got$footer, "unit_review_only", fixed = TRUE)
  expect_true(got$built)
  expect_identical(got$v, "FAIL")
  expect_length(got$conf, 1L)
  expect_identical(got$conf[[1]]$asked, rec_camp_no(L))
  expect_identical(got$conf[[1]]$class, "settle_in_file")
})

# ---- the shared day ---------------------------------------------------------

test_that("a logger with a shared day asks where its readings go, and a yes waits for that answer", {
  cd <- cd_of(); cd[[1]]$n_shared <- 96L; cd[[1]]$shared_days <- "2013-06-01"
  expect_true(mebr:::.app_campaign_needs_shared(cd))
  expect_false(mebr:::.app_campaign_needs_shared(cd_of()))
  # A yes counts only with the shared-day answer: alone it could not be applied.
  expect_identical(mebr:::.app_campaign_pick(cd, gets(verify_campaign = "yes")), "")
  expect_identical(mebr:::.app_campaign_pick(cd, gets(verify_campaign = "yes",
                                                      verify_campaign_shared = "remove")), "yes")
  expect_identical(mebr:::.app_campaign_pick(cd, gets(verify_campaign = "no")), "no")
  expect_identical(mebr:::.app_campaign_shared_pick(cd, gets(verify_campaign_shared = "later")), "later")
  expect_identical(mebr:::.app_campaign_shared_pick(cd, gets(verify_campaign_shared = "sideways")), "")
  expect_identical(mebr:::.app_campaign_shared_pick(cd_of(), gets(verify_campaign_shared = "later")), "")
  # Not asked where no logger has a shared day: a yes alone is the answer.
  expect_identical(mebr:::.app_campaign_pick(cd_of(), gets(verify_campaign = "yes")), "yes")

  h <- html_of(mebr:::.app_verify_card_campaign(cd))
  expect_match(h, "verify_campaign_shared", fixed = TRUE)
  expect_match(h, "L1: 96 measurements on 2013-06-01", fixed = TRUE)
  expect_match(h, paste("Some measurements fall on a day on which one campaign ends and the next starts, so",
                        "their date cannot tell which campaign they belong to. Where do they go?"), fixed = TRUE)
  expect_match(h, "the measurements table above leaves these measurements out.", fixed = TRUE)
  # "a day shared between two campaigns", on the card for several identifiers.
  txt <- trimws(gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", h)))
  expect_match(txt, paste("Nothing else in your file changes, unless you choose below to leave out the",
                          "measurements of a day shared between two campaigns."), fixed = TRUE)
  expect_false(grepl("a day two campaigns share", txt, fixed = TRUE))
  expect_match(h, "input.verify_campaign == &#39;yes&#39;|input.verify_campaign == 'yes'")
  expect_match(h, "unless you choose below to leave out the", fixed = TRUE)
  expect_false(grepl("no row is removed", h, fixed = TRUE))
  for (w in mebr:::.APP_CAMPAIGN_SHARED_CHOICES) expect_match(h, w, fixed = TRUE)
  # The earlier campaign marked as suggested, as the licence card marks its
  # suggestion, and still nothing chosen.
  expect_match(h, paste0("With the earlier campaign, the one that ends that day",
                         '<span class="text-muted" style="font-size:12px;"> - suggested</span>'), fixed = TRUE)
  expect_identical(lengths(regmatches(h, gregexpr(" - suggested", h, fixed = TRUE))), 1L)
  expect_false(grepl("checked", h, fixed = TRUE))
  expect_false(grepl("verify_campaign_shared", html_of(mebr:::.app_verify_card_campaign(cd_of())), fixed = TRUE))

  # The checklist and the badge read the same pick: a yes alone is still open.
  rv <- list(verdicts = c(X = "FAIL"), dl_kind = NULL, sheet_detections = list(),
             campaign_detections = cd, flags = data.frame())
  expect_identical(mebr:::.app_review_badge_count(rv, gets(verify_campaign = "yes")), 1L)

  # Recorded in the card's words, with the stage that holds the evidence; the
  # subject "the day shared between two campaigns".
  rec <- mebr:::.app_submitter_confirmations(list(), function(id) NULL, campaign_split = "L1",
                                             campaign_shared_day = "remove", record_geo = FALSE)
  e <- Filter(function(x) identical(x$subject, "the day shared between two campaigns"), rec)
  expect_length(e, 1L)
  expect_false(any(vapply(rec, function(x) identical(x$subject, "the day two campaigns share"), logical(1))))
  expect_identical(e[[1]]$answer, unname(mebr:::.APP_CAMPAIGN_SHARED_CHOICES["remove"]))
  expect_identical(e[[1]]$question, mebr:::.APP_CAMPAIGN_SHARED_QUESTION)
  expect_identical(e[[1]]$stage, "campaign_shared_day")
  expect_match(e[[1]]$asked, "^Leave out the measurements of a day on which one campaign ends")
  later <- mebr:::.app_submitter_confirmations(list(), function(id) NULL, campaign_split = "L1",
                                               campaign_shared_day = "later", record_geo = FALSE)
  e2 <- Filter(function(x) identical(x$subject, "the day shared between two campaigns"), later)[[1]]
  expect_identical(e2$stage, "campaign_split")
  # Raw_data_identifier, as the card names it.
  expect_identical(e2$asked, paste("Put the measurements of a day on which one campaign ends and the next",
                                   "starts with the later campaign, under its Raw_data_identifier."))
  # No identifiers confirmed: nothing to record about their shared day.
  none <- mebr:::.app_submitter_confirmations(list(), function(id) NULL, campaign_shared_day = "later",
                                              record_geo = FALSE)
  expect_length(Filter(function(x) identical(x$subject, "the day shared between two campaigns"), none), 0L)
  expect_true("campaign_shared_day" %in% mebr:::.APP_DECISION_FIELDS)
})

test_that("the shared-day question is asked, answered, applied, recorded and undone (end to end)", {
  # Through the app's own worker, so the answer reaches the worker's config.
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr")) skip_if_not_installed(p)
  local_app_worker()
  fx <- .two_campaign_xlsx(withr::local_tempdir(), touching = TRUE)
  L <- attr(fx, "logger")
  got <- new.env()
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(name = "Camp.xlsx", size = file.size(fx), type = "",
                                        datapath = fx, stringsAsFactors = FALSE))
    session$setInputs(check = 1)
    got$checked <- pump_until(session, function() run_finished(rv))
    got$v1 <- unname(rv$verdicts)
    got$q <- rv$campaign_detections
    got$cards <- paste(unlist(output$verify_cards), collapse = " ")

    session$setInputs(verify_campaign = "yes", verify_campaign_shared = "remove")
    session$setInputs(verify_apply = 1)
    pump_until(session, function() !is.null(rv$proc), max_real_secs = 30)
    got$rechecked <- pump_until(session, function() run_finished(rv))
    got$v2 <- unname(rv$verdicts)
    got$codes2 <- rv$flags$flag_code
    got$answers <- rv$campaign_answers
    got$shared <- rv$campaign_shared_day
    got$conf <- Filter(function(x) identical(x$subject, "the day shared between two campaigns"), rv$confirmations)

    session$setInputs(verify_step_back = 1)
    session$setInputs(confirm_step_back = 1)
    got$v3 <- unname(rv$verdicts)
    got$shared3 <- rv$campaign_shared_day
  })
  expect_true(got$checked)
  expect_identical(got$v1, "FAIL")
  expect_length(got$q, 1L)
  expect_true(got$q[[1]]$n_shared > 0L)
  expect_match(got$cards, "verify_campaign_shared", fixed = TRUE)

  expect_true(got$rechecked)
  expect_identical(got$v2, "PASS")
  expect_false("CROSSREF_DUPLICATE_KEY" %in% got$codes2)
  expect_identical(got$answers, L)
  expect_identical(got$shared, "remove")
  expect_length(got$conf, 1L)

  expect_identical(got$v3, "FAIL")
  expect_null(got$shared3)
})

test_that("a yes without the shared-day answer holds Apply, and a given answer is not asked again", {
  # This prevents two problems with the question about the day two campaigns
  # share. When the submitter had answered Yes but not yet said where the shared
  # day's measurements go, and another answer was ready, Apply would go live,
  # apply the other answers and clear that Yes. And a second answer about the
  # shared day, given in a later step, would place again the loggers that were
  # already split.
  cd <- cd_of(); cd[[1]]$n_shared <- 24L; cd[[1]]$shared_days <- "2013-06-01"
  expect_true(mebr:::.app_campaign_half(cd, gets(verify_campaign = "yes")))
  expect_false(mebr:::.app_campaign_half(cd, gets(verify_campaign = "yes", verify_campaign_shared = "later")))
  expect_false(mebr:::.app_campaign_half(cd, gets(verify_campaign = "no")))
  expect_false(mebr:::.app_campaign_half(cd_of(), gets(verify_campaign = "yes")))
  held <- html_of(mebr:::.app_verify_footer(list(), n_campaigns = 1L, n_licences = 1L,
                                            licence_answered = TRUE, campaign_half = TRUE))
  expect_false(grepl("verify_apply", held, fixed = TRUE))
  expect_match(held, "Choose where the measurements of the shared day go, or answer No", fixed = TRUE)
  live <- html_of(mebr:::.app_verify_footer(list(), n_campaigns = 1L, n_licences = 1L,
                                            licence_answered = TRUE))
  expect_match(live, "verify_apply", fixed = TRUE)

  # Answered in an earlier step: that answer counts, and the radio is not shown.
  attr(cd, "shared_prior") <- "earlier"
  expect_identical(mebr:::.app_campaign_shared_pick(cd, gets(verify_campaign_shared = "later")), "earlier")
  expect_identical(mebr:::.app_campaign_pick(cd, gets(verify_campaign = "yes")), "yes")
  expect_false(mebr:::.app_campaign_half(cd, gets(verify_campaign = "yes")))
  h <- html_of(mebr:::.app_verify_card_campaign(cd))
  expect_match(h, "You answered this before: with the earlier campaign, the one that ends that day.", fixed = TRUE)
  expect_false(grepl("verify_campaign_shared", h, fixed = TRUE))
})
