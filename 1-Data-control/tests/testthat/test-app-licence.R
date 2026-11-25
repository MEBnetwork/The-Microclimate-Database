# The licence question in the app (app_server.R): the card, the answer, the
# gate, the record, and the note on what C means. The pipeline half (the check,
# the CLEAN rewrite, .apply_licence_answers) is in test-licence.R.
#
# A licence outside CC-BY, CC0 and C is a Critical the submitter answers on the
# Review tab by choosing one of the three. The nearest one is marked as
# suggested but not selected in advance, like the unit question. C passes, and
# the app says what controlled access means and that it gets no DOI.

skip_if_not_installed("shiny")

md <- function(lic, n = length(lic)) {
  data.frame(META_ID = seq_len(n), RAW_DATA_IDENTIFIER = paste0("R", seq_len(n)),
             Licence = lic, stringsAsFactors = FALSE)
}
html_of <- function(x) paste(as.character(x), collapse = " ")
# A stand-in for Shiny's input: `gets("verify_licence_1" = "C")`.
gets <- function(...) {
  v <- list(...)
  function(id) if (id %in% names(v)) v[[id]] else NULL
}
# ExamplePass with its one Metadata row's Licence set to `value`.
with_licence <- function(value, dir) {
  skip_if_not_installed("openxlsx")
  src <- test_path("fixtures", "ExamplePass.xlsx")
  wb  <- openxlsx::loadWorkbook(src)
  j   <- which(names(readxl::read_excel(src, sheet = "Metadata",
                                        col_types = "text")) == "Licence")
  openxlsx::writeData(wb, "Metadata", x = value, startCol = j, startRow = 2,
                      colNames = FALSE)
  openxlsx::saveWorkbook(wb, file.path(dir, "ExamplePass.xlsx"), overwrite = TRUE)
  dir
}

# ---- the app: the question, the answer, the gate ---------------------------

ld_of <- function(...) validate_licence(md(c(...)))$detections

test_that("the key the app answers with is the key the pipeline writes against", {
  ld <- ld_of("CC-BY-SA", NA)
  picks <- mebr:::.app_licence_picks(ld, gets("verify_licence_1" = "CC-BY",
                                              "verify_licence_2" = "C"))
  ans <- mebr:::.app_licence_answers_vec(ld, picks)
  expect_identical(ans, c("CC-BY-SA" = "CC-BY", "(empty)" = "C"))
  st <- list(norm = list(DS = list(Metadata = md(c("CC-BY-SA", NA)))))
  out <- mebr:::.apply_licence_answers(st, ans)
  expect_identical(out$norm$DS$Metadata$Licence, c("CC-BY", "C"))
  # An unanswered question sends nothing.
  expect_length(mebr:::.app_licence_answers_vec(ld, c("", "")), 0L)
  expect_identical(mebr:::.app_licence_unanswered(c("", "C")), 1L)
})

test_that("the card asks about the value, offers the three with their meaning, and suggests one", {
  skip_if_not_installed("shiny")
  d <- ld_of("CC-BY-SA", "CC-BY-SA")[[1]]
  h <- html_of(mebr:::.app_verify_card_licence(d, 1L))
  expect_match(h, paste("Your file gives the licence 'CC-BY-SA' (2 rows). MDB accepts",
                        "CC-BY, CC0 or C. Choose the one that fits your data."),
               fixed = TRUE)
  expect_match(h, "verify_licence_1")
  # The three options word for word.
  expect_match(h, "<b>CC0</b>: open, no conditions", fixed = TRUE)
  expect_match(h, paste("<b>C</b>: controlled access: anyone who wants to use the data",
                        "needs the MDB Committee's approval, and the Committee consults",
                        "you on every request"), fixed = TRUE)
  expect_false(grepl("DOI|BEXIS", h))
  # The suggestion is marked once, beside CC-BY, and nothing is pre-selected.
  expect_identical(lengths(regmatches(h, gregexpr("suggested", h, fixed = TRUE))), 1L)
  # One run of text per option, so no stray space lands before the colon.
  expect_match(h, "<b>CC-BY</b>: open, with credit to the data creators<span[^>]*> - suggested")
  expect_false(grepl("checked", h, fixed = TRUE))
  # The two routes out every question carries.
  expect_match(h, "mebr-review-build", fixed = TRUE)
  # No licence at all: said as such, and nothing is suggested.
  e <- html_of(mebr:::.app_verify_card_licence(ld_of(NA)[[1]], 1L))
  expect_match(e, "Your file gives no licence (1 row).", fixed = TRUE)
  expect_false(grepl("suggested", e, fixed = TRUE))
  # ... with why a licence is needed and where to ask (the data use policy
  # named).
  expect_match(e, paste("Your file gives no licence (1 row). Data cannot be submitted",
                        "to MDB without a licence. Under the MDB data use policy, you can",
                        "choose one of three: CC-BY, CC0 or C. If in doubt, contact the",
                        "MDB team."), fixed = TRUE)
  expect_false(grepl("data use policy", h, fixed = TRUE))
})

test_that("the checklist, the footer and the badge agree on an open licence question", {
  skip_if_not_installed("shiny")
  ld <- ld_of("No")
  row <- function(pick) html_of(mebr:::.app_verify_checklist(
    list(), all_pass = FALSE, licence_detections = ld, licence_picks = pick))
  expect_match(row(""), "Choose a licence for the rows that give &#39;No&#39;|Choose a licence for the rows that give 'No'")
  expect_match(row("C"), "Licence chosen for")
  expect_match(row("C"), "record it as C")

  none <- html_of(mebr:::.app_verify_footer(list(), n_licences = 1L))
  expect_true(grepl("disabled", none, fixed = TRUE))
  expect_match(none, "Choose a licence above to apply your answer.", fixed = TRUE)
  both <- html_of(mebr:::.app_verify_footer(list(), n_units = 1L, n_licences = 1L))
  expect_match(both, "Answer the questions above to apply your answers.", fixed = TRUE)
  live <- html_of(mebr:::.app_verify_footer(list(), n_licences = 1L,
                                            licence_answered = TRUE))
  expect_match(live, "verify_apply")
  expect_false(grepl("disabled", live, fixed = TRUE))

  rv <- list(verdicts = c(X = "FAIL"), dl_kind = NULL, sheet_detections = list(),
             licence_detections = ld, flags = data.frame())
  expect_identical(mebr:::.app_review_badge_count(rv, gets()), 1L)
  # Chosen but not applied: the Apply is the one thing left, counted once.
  expect_identical(mebr:::.app_review_badge_count(rv, gets("verify_licence_1" = "C")), 1L)
})

banner_rv <- function() list(
  dl_kind = NULL, proc = NULL, mode = NULL, build_note = NULL,
  verdicts = c(X = "FAIL"), sheet_detections = list(), has_heights = FALSE,
  height_detections = list(), unit_detections = list(), licence_detections = list(),
  geo_transforms = NULL, meta_preview = NULL, decimal_restore = FALSE,
  flags = data.frame(severity = character(0), flag_code = character(0),
                     sheet = character(0), column = character(0),
                     stringsAsFactors = FALSE))
crit <- function(codes, cols = "LICENCE") data.frame(
  severity = "Critical", flag_code = codes, sheet = "METADATA", column = cols,
  stringsAsFactors = FALSE)

test_that("a FAIL whose only Critical is the licence sends them to answer it", {
  skip_if_not_installed("shiny")
  rv <- banner_rv()
  rv$licence_detections <- ld_of("No")
  rv$flags <- crit("LICENCE_NOT_ACCEPTED")
  expect_identical(mebr:::.app_answerable_topics(rv), "licence")
  a <- mebr:::.banner_action(rv, uncertain_acked = TRUE)
  expect_identical(attr(a, "gate"), "answerable")
  expect_match(html_of(a), "Answer on the Review tab")
  h <- html_of(mebr:::.render_verdict_banner(rv, uncertain_acked = TRUE))
  expect_match(h, "Your answer is needed")
  expect_match(h, "by answering a question on the Review tab", fixed = TRUE)
  how <- html_of(mebr:::.app_findings_howto(rv$flags, rv$verdicts,
                                            answerable = mebr:::.app_answerable_topics(rv)))
  expect_match(how, "Choose a licence on the")
  expect_match(how, "about the licence of your data")

  # The unit and the licence together: one gate, both named, two questions.
  rv$unit_detections <- list(list(measurement = "SOIL_MOISTURE", state = "blank"))
  rv$flags <- rbind(crit("LICENCE_NOT_ACCEPTED"), crit("MC_UNIT_MISSING", "UNIT"))
  expect_identical(mebr:::.app_answerable_topics(rv), c("unit", "licence"))
  h2 <- html_of(mebr:::.render_verdict_banner(rv, uncertain_acked = TRUE))
  expect_match(h2, "Your answers are needed")
  expect_match(h2, "by answering the questions", fixed = TRUE)
  how2 <- html_of(mebr:::.app_findings_howto(rv$flags, rv$verdicts,
                                             answerable = c("unit", "licence")))
  expect_match(how2, "Answer the questions on the")
  expect_match(how2, "the unit of some of your values and the licence of your data")

  # A Critical the answers cannot touch keeps the report as the action, with the
  # licence named in the nudge.
  rv$unit_detections <- list()
  rv$flags <- rbind(crit("LICENCE_NOT_ACCEPTED"), crit("TS_VALUE_CONFLICT", NA))
  expect_length(mebr:::.app_answerable_topics(rv), 0L)
  mixed_act <- mebr:::.banner_action(rv, uncertain_acked = TRUE)
  expect_match(html_of(mixed_act), "Build report and workbook")
  # The nudge is in the banner text.
  expect_match(html_of(attr(mixed_act, "body_note")), "Choose a licence on the Review tab")
  # A licence finding with no open question has nowhere to be answered.
  rv$licence_detections <- list()
  rv$flags <- crit("LICENCE_NOT_ACCEPTED")
  expect_false(mebr:::.app_criticals_all_answerable(rv))
})

test_that("the record lists the licence chosen, as the submitter's own answer", {
  skip_if_not_installed("shiny")
  rec <- mebr:::.app_submitter_confirmations(
    banner_rv(), gets(), licence_answers = c("CC-BY-NC" = "C", "(empty)" = "CC-BY"))
  e <- Filter(function(x) identical(x$topic, "Licence"), rec)
  expect_identical(length(e), 2L)
  expect_identical(e[[1]]$subject, "CC-BY-NC")
  expect_match(e[[1]]$question, "Your file gives the licence 'CC-BY-NC'", fixed = TRUE)
  expect_identical(e[[1]]$answer, paste(
    "C: controlled access: anyone who wants to use the data needs the MDB",
    "Committee's approval, and the Committee consults you on every request"))
  expect_identical(e[[2]]$answer, "CC-BY: open, with credit to the data creators")
  expect_identical(e[[1]]$stage, "licence_answer")
  expect_identical(e[[2]]$subject, "no licence given")
  expect_match(e[[2]]$asked, "rows that gave none")
  # The record keeps what was asked, why a licence was needed included.
  expect_match(e[[2]]$question, "Data cannot be submitted to MDB without a licence.",
               fixed = TRUE)
  expect_match(e[[2]]$question, "Which of CC-BY, CC0 or C fits your data?", fixed = TRUE)
})

test_that("a passing C submission is told what controlled access means, and that it gets no DOI", {
  skip_if_not_installed("shiny")
  rv <- banner_rv()
  rv$verdicts <- c(X = "PASS")
  rv$licence_values <- "C"
  h <- html_of(mebr:::.render_verdict_banner(rv, uncertain_acked = TRUE))
  expect_match(h, "Licence C.", fixed = TRUE)
  expect_match(h, paste("Your data is licensed C (controlled access): anyone who wants",
                        "to use it needs the MDB Committee's approval, and the Committee",
                        "consults you on every request. It gets no DOI."), fixed = TRUE)
  expect_false(grepl("kept in the MDB database only", h, fixed = TRUE))
  # ... and once the package is built, where they decide to send it.
  rv$dl_kind <- "package"; rv$dl_dir <- tempdir(); rv$dl_names <- character(0)
  expect_match(html_of(mebr:::.render_verdict_banner(rv, uncertain_acked = TRUE)),
               "Licence C.", fixed = TRUE)
  # Part C, part CC-BY: said for that part.
  expect_match(mebr:::.licence_c_note(c("CC-BY", "C")), "^Part of your data")
  # Not for an open licence.
  rv$licence_values <- "CC-BY"
  expect_false(grepl("Licence C", html_of(
    mebr:::.render_verdict_banner(rv, uncertain_acked = TRUE)), fixed = TRUE))
})

# ---- the app, end to end ----------------------------------------------------

test_that("the licence question is asked, answered, applied, recorded and undone (end to end)", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr")) skip_if_not_installed(p)
  root <- normalizePath(testthat::test_path("..", ".."), mustWork = FALSE)
  if (file.exists(file.path(root, "DESCRIPTION")))
    withr::local_envvar(MEBR_DEV_PKG = root)
  else skip_if_not("mebr" %in% rownames(installed.packages()))
  fx <- file.path(with_licence("CC-BY-NC", withr::local_tempdir()), "ExamplePass.xlsx")
  got <- new.env()
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(
      name = "ExamplePass.xlsx", size = file.size(fx), type = "",
      datapath = fx, stringsAsFactors = FALSE))
    session$setInputs(check = 1)
    got$checked <- pump_until(session, function() run_finished(rv))
    got$v1 <- unname(rv$verdicts)
    got$q <- rv$licence_detections
    got$cards <- paste(unlist(output$verify_cards), collapse = " ")
    got$gate <- attr(.banner_action(rv, uncertain_acked = TRUE), "gate")
    got$badge0 <- .app_review_badge_count(rv, function(id) input[[id]])

    session$setInputs(verify_licence_1 = "C")
    got$badge1 <- .app_review_badge_count(rv, function(id) input[[id]])
    session$setInputs(verify_apply = 1)
    pump_until(session, function() !is.null(rv$proc), max_real_secs = 30)
    got$rechecked <- pump_until(session, function() run_finished(rv))
    got$v2 <- unname(rv$verdicts)
    got$codes2 <- rv$flags$flag_code
    got$answers <- rv$licence_answers
    got$q2 <- rv$licence_detections
    got$values <- rv$licence_values
    got$conf <- Filter(function(x) identical(x$topic, "Licence"), rv$confirmations)
    got$banner <- paste(as.character(.render_verdict_banner(rv, uncertain_acked = TRUE)),
                        collapse = " ")
    got$history <- length(rv$history)

    # Back rolls the answer back with everything else.
    session$setInputs(verify_step_back = 1)
    session$setInputs(confirm_step_back = 1)
    got$v3 <- unname(rv$verdicts)
    got$answers3 <- rv$licence_answers
    got$q3 <- rv$licence_detections
    got$conf3 <- Filter(function(x) identical(x$topic, "Licence"), rv$confirmations)
  })
  expect_true(got$checked)
  expect_identical(got$v1, "FAIL")
  expect_length(got$q, 1L)
  expect_identical(got$q[[1]]$suggestion, "C")
  expect_match(got$cards, "verify_licence_1", fixed = TRUE)
  expect_identical(got$gate, "answerable")
  expect_identical(got$badge0, 1L)
  expect_identical(got$badge1, 1L)

  expect_true(got$rechecked)
  expect_identical(got$v2, "PASS")
  expect_false("LICENCE_NOT_ACCEPTED" %in% got$codes2)
  expect_identical(got$answers, c("CC-BY-NC" = "C"))
  expect_length(got$q2, 0L)
  expect_identical(got$values, "C")
  expect_length(got$conf, 1L)
  expect_identical(got$conf[[1]]$stage, "licence_answer")
  expect_match(got$banner, "Licence C.", fixed = TRUE)
  expect_identical(got$history, 1L)

  expect_identical(got$v3, "FAIL")
  expect_null(got$answers3)
  expect_length(got$q3, 1L)
  expect_length(got$conf3, 0L)
})
