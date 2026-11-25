# The DOI question.
#
# When the Metadata sheet gives a valid DOI, the Review tab asks once per file
# whether one of the DOIs is the DOI of the dataset itself. The answer changes
# no cell and never the verdict, is no Critical question, is required before the
# package is built (and not before the report and workbook), and is recorded in
# the app's record and printed in the PDF as the "Dataset DOI" block. The texts
# of SCHEMA_DOI_INVALID are pinned here too, so that its advice matches what the
# check accepts: a DOI with or without https://doi.org/ before it.

skip_if_not_installed("shiny")

gets <- function(...) {
  v <- list(...)
  function(id) if (id %in% names(v)) v[[id]] else NULL
}
html_of <- function(x) paste(as.character(shiny::tagList(x, attr(x, "side_action"))),
                             collapse = " ")
text_of <- function(x) trimws(gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", html_of(x))))

DOI_A <- "10.1000/j.example.2020.100001"
DOI_B <- "10.1000/vol-10-1-2020"
DOI_C <- "10.1000/2020EX000002"

# The Metadata sheet with `x` in a DOI column.
doi_sheet <- function(x, col = "EXPERIMENT_DOI") {
  d <- data.frame(META_ID = seq_along(x), stringsAsFactors = FALSE)
  d[[col]] <- x
  d
}
# What detect_dataset_dois() hands the app for the given DOIs and row counts.
doi_det <- function(dois = DOI_A, n_rows = 124L, columns = "EXPERIMENT_DOI")
  list(dois = data.frame(doi = dois, n_rows = n_rows, stringsAsFactors = FALSE),
       columns = columns)
doi_det3 <- function() doi_det(c(DOI_A, DOI_B, DOI_C), c(124L, 3L, 1L))

sev_flags <- function(...) {
  sev <- c(...)
  data.frame(severity = sev, flag_code = paste0("FLAG_", seq_along(sev)),
             sheet = "METADATA", column = NA_character_, stringsAsFactors = FALSE)
}
# A passing submission that gives `det` and nothing else outstanding.
doi_rv <- function(det = doi_det(), verdict = "PASS") list(
  verdicts = c(X = verdict), flags = sev_flags("Minor"),
  sheet_detections = list(), unit_detections = list(), height_detections = list(),
  has_heights = FALSE, geo_transforms = NULL, meta_preview = NULL,
  decimal_restore = FALSE, sensor_height_convert = NULL, geo_decision = NULL,
  major_choice = NULL, dl_kind = NULL, proc = NULL, mode = NULL,
  doi_detection = det, doi_answer = NULL, doi_which = NULL)


# ---- detection ------------------------------------------------------------------

test_that("a bare DOI and one with https://doi.org/ before it are one DOI, counted by the rows that give it", {
  r <- mebr:::detect_dataset_dois(doi_sheet(c(
    DOI_A, paste0("https://doi.org/", DOI_A), paste0("http://doi.org/", DOI_A),
    paste0(intToUtf8(0xA0), DOI_A, " "), NA, "")))
  expect_identical(r$dois$doi, DOI_A)
  expect_identical(r$dois$n_rows, 4L)
  expect_identical(r$columns, "EXPERIMENT_DOI")
  # Capitals do not make another DOI (a DOI is not case sensitive); it is shown
  # as the file first gives it.
  r2 <- mebr:::detect_dataset_dois(doi_sheet(c(DOI_A, toupper(DOI_A))))
  expect_identical(r2$dois$doi, DOI_A)
  expect_identical(r2$dois$n_rows, 2L)
})

test_that("a cell with a DOI and other text counts only when the DOI can be cut out exactly", {
  cut <- mebr:::.doi_cut
  # Cut out: the DOI is the first run up to white space and ends in a letter or digit.
  expect_identical(cut("10.1000/xyz123 (Smith et al. 2020)"), "10.1000/xyz123")
  expect_identical(cut("https://doi.org/10.1000/xyz123 see the paper."), "10.1000/xyz123")
  expect_identical(cut("10.1000/xyz123\nsecond line"), "10.1000/xyz123")
  # Left out: a punctuation mark glued to the end, two DOIs in a cell (the cell of
  # several DOIs is .doi_cut_all()'s, below), a text before the DOI, other web
  # addresses, a DOI too short to be one.
  for (x in c("10.1000/abc.", "10.1000/abc;", "10.1000/abc, 10.2000/def",
              "10.1000/abc 10.2000/def", "10.1000/abc (also https://doi.org/10.2000/def)",
              # Two DOIs in one cell, each with the doi.org prefix, two spaces
              # apart.
              "https://doi.org/10.1000/paper.10001  https://doi.org/10.1000/2018EX000001",
              "see 10.1000/abc", "DOI: 10.1000/abc", "doi:10.1000/abc",
              "https://dx.doi.org/10.1000/abc", "https://www.nature.com/articles/s41586",
              "10.12/abc", "10.1000/ (x)", "N/A", "", NA_character_))
    expect_true(is.na(cut(x)), info = as.character(x))
  expect_length(cut(c("a", "b")), 2L)
  # In a sheet, the cut DOI is the one listed.
  r <- mebr:::detect_dataset_dois(doi_sheet(c(paste(DOI_A, "(Smith 2020)"),
                                              "10.1000/abc, 10.2000/def")))
  expect_identical(r$dois$doi, DOI_A)
  expect_identical(r$dois$n_rows, 1L)
})

test_that("a cell of several DOIs is split into them when every part is a valid DOI", {
  all_ <- mebr:::.doi_cut_all
  # A cell of two DOIs, each with the doi.org prefix, two spaces apart.
  expect_identical(all_("https://doi.org/10.1000/paper.10001  https://doi.org/10.1000/2018EX000001"),
                   list(c("10.1000/paper.10001", "10.1000/2018EX000001")))
  # Bare, mixed forms, a line break or a no-break space between, three of them.
  expect_identical(all_(c("10.1000/abc 10.2000/def", "10.1000/abc\nhttps://doi.org/10.2000/def",
                          paste0("10.1000/abc", intToUtf8(0xA0), "10.2000/def 10.3000/ghi"))),
                   list(c("10.1000/abc", "10.2000/def"), c("10.1000/abc", "10.2000/def"),
                        c("10.1000/abc", "10.2000/def", "10.3000/ghi")))
  # A cell where any part is not a valid DOI stays as it was: the one DOI that can
  # be cut out exactly, or none.
  expect_identical(all_(c("10.1000/abc, 10.2000/def", "10.1000/abc 10.2000/def.",
                          "10.1000/abc 10.2000/def (Smith 2020)",
                          "10.1000/abc (also https://doi.org/10.2000/def)",
                          "see 10.1000/abc 10.2000/def", "10.1000/abc doi:10.2000/def")),
                   list(character(0), character(0), character(0), character(0),
                        character(0), character(0)))
  expect_identical(all_(c("10.1000/xyz123 (Smith et al. 2020)", "https://doi.org/10.1000/xyz123",
                          NA, "", "N/A", "10.1000/abc.")),
                   list("10.1000/xyz123", "10.1000/xyz123", character(0), character(0),
                        character(0), character(0)))
  # In a sheet each DOI of the cell is one of the file's DOIs, with the row; the same
  # DOI twice in a cell, or in another row, is counted once per row.
  r <- mebr:::detect_dataset_dois(doi_sheet(c(
    "https://doi.org/10.1000/paper.10001  https://doi.org/10.1000/2018EX000001",
    "10.1000/paper.10001", "10.1000/2018EX000001 10.1000/2018EX000001",
    "10.1000/abc, 10.2000/def")))
  expect_identical(r$dois$doi, c("10.1000/paper.10001", "10.1000/2018EX000001"))
  expect_identical(r$dois$n_rows, c(2L, 2L))
  expect_identical(r$columns, "EXPERIMENT_DOI")
  # The card, then, lists both, with its several-DOIs question.
  card <- mebr:::.app_verify_card_doi(r)
  expect_match(html_of(card), "Is one of these DOIs the DOI of this dataset itself?", fixed = TRUE)
  expect_match(text_of(card), "gives 2 DOIs.", fixed = TRUE)
  expect_match(html_of(card), "10.1000/2018EX000001 (2 rows)", fixed = TRUE)
  # A file whose only DOI cell is that cell gets the card (the question is asked).
  one <- mebr:::detect_dataset_dois(doi_sheet(
    "https://doi.org/10.1000/paper.10001  https://doi.org/10.1000/2018EX000001"))
  expect_identical(nrow(one$dois), 2L)
  expect_identical(one$dois$n_rows, c(1L, 1L))
})

test_that("several DOIs are listed once each, in the order the file gives them, with their rows", {
  r <- mebr:::detect_dataset_dois(doi_sheet(c(DOI_B, DOI_A, DOI_A, NA, DOI_C, DOI_A, DOI_B)))
  expect_identical(r$dois$doi, c(DOI_B, DOI_A, DOI_C))
  expect_identical(r$dois$n_rows, c(2L, 3L, 1L))
  expect_identical(nrow(r$dois), 3L)
})

test_that("no valid DOI gives an empty result, and the extra DOI column is read", {
  none <- mebr:::detect_dataset_dois(doi_sheet(c("https://example.org/project", "N/A", NA)))
  expect_identical(nrow(none$dois), 0L)
  expect_length(none$columns, 0L)
  expect_identical(nrow(mebr:::detect_dataset_dois(NULL)$dois), 0L)
  expect_identical(nrow(mebr:::detect_dataset_dois(data.frame())$dois), 0L)
  expect_identical(nrow(mebr:::detect_dataset_dois(doi_sheet(character(0)))$dois), 0L)
  # A sheet with no DOI column at all.
  expect_identical(nrow(mebr:::detect_dataset_dois(data.frame(META_ID = 1:2))$dois), 0L)
  # The extra DOI column, alone and beside EXPERIMENT_DOI; a row that gives the
  # same DOI in both counts once.
  d <- mebr:::detect_dataset_dois(doi_sheet(c(DOI_A, DOI_A, NA), col = "DOI"))
  expect_identical(d$columns, "DOI")
  expect_identical(d$dois$n_rows, 2L)
  both <- data.frame(META_ID = 1:3, EXPERIMENT_DOI = c(DOI_A, DOI_B, NA),
                     DOI = c(DOI_A, NA, DOI_C), stringsAsFactors = FALSE)
  b <- mebr:::detect_dataset_dois(both)
  expect_identical(b$columns, c("EXPERIMENT_DOI", "DOI"))
  expect_identical(b$dois$doi, c(DOI_A, DOI_B, DOI_C))
  expect_identical(b$dois$n_rows, c(1L, 1L, 1L))
  # The vegetation metadata's DOI is not read.
  veg <- list(DS = list(Metadata = data.frame(META_ID = 1L),
                        `Vegetation metadata` = data.frame(DOI = DOI_A)))
  expect_identical(length(mebr:::.app_doi_detection(list(norm = list(data = veg)), "DS")), 0L)
})

test_that("the worker reads the cleaned Metadata sheet of its dataset", {
  st <- list(norm = list(data = list(
    DS = list(Metadata = doi_sheet(c(DOI_A, DOI_B)), People = data.frame(META_ID = 1L)),
    OTHER = list(Metadata = doi_sheet(DOI_C)))))
  d <- mebr:::.app_doi_detection(st, "DS")
  expect_identical(d$dois$doi, c(DOI_A, DOI_B))
  expect_identical(mebr:::.app_doi_detection(st, "OTHER")$dois$doi, DOI_C)
  # No DOI, no such dataset, no Metadata sheet: nothing to ask, not an error.
  st$norm$data$NONE <- list(Metadata = doi_sheet("N/A"))
  expect_length(mebr:::.app_doi_detection(st, "NONE"), 0L)
  expect_length(mebr:::.app_doi_detection(st, "MISSING"), 0L)
  expect_length(mebr:::.app_doi_detection(st, NA_character_), 0L)
  st$norm$data$NOMETA <- list(People = data.frame(META_ID = 1L))
  expect_length(mebr:::.app_doi_detection(st, "NOMETA"), 0L)
  # Sheet names are read as the app reads them elsewhere.
  st$norm$data$LOWER <- list(metadata = doi_sheet(DOI_A))
  expect_identical(mebr:::.app_doi_detection(st, "LOWER")$dois$doi, DOI_A)
})


# ---- the card and the checklist -------------------------------------------------

test_that("the card for one DOI reads as approved", {
  h <- html_of(mebr:::.app_verify_card_doi(doi_det()))
  expect_match(h, "Is this DOI the DOI of this dataset itself?", fixed = TRUE)
  expect_match(text_of(mebr:::.app_verify_card_doi(doi_det())), paste(
    "Your Metadata sheet gives a DOI. A DOI can belong to the dataset itself,",
    "or to a paper or analysis that used the data. If your dataset already has its own DOI,",
    "we use it and do not create a new one."), fixed = TRUE)
  expect_match(h, "10.1000/j.example.2020.100001 (124 rows)", fixed = TRUE)
  expect_match(h, "No, it belongs to a paper or analysis that used the data", fixed = TRUE)
  expect_match(h, "Yes, it is the DOI of this dataset", fixed = TRUE)
  expect_match(h, "I am not sure", fixed = TRUE)
  # One DOI: no list to pick from.
  expect_false(grepl("Which one?", h, fixed = TRUE))
  expect_false(grepl("verify_doi_which", h, fixed = TRUE))
  # Nothing is pre-selected; the three values are the three answers.
  expect_null(bound_inputs(h)$verify_doi)
  expect_match(h, "value=\"no\"", fixed = TRUE)
  expect_match(h, "value=\"yes\"", fixed = TRUE)
  expect_match(h, "value=\"unsure\"", fixed = TRUE)
  # The two ways out every card carries.
  expect_match(h, "mebr-review-build", fixed = TRUE)
  # One row: "1 row", and thousands separators.
  expect_match(html_of(mebr:::.app_verify_card_doi(doi_det(n_rows = 1L))),
               "(1 row)", fixed = TRUE)
  expect_match(html_of(mebr:::.app_verify_card_doi(doi_det(n_rows = 12345L))),
               "(12,345 rows)", fixed = TRUE)
})

test_that("the card for several DOIs reads as approved, with Which one? under Yes", {
  card <- mebr:::.app_verify_card_doi(doi_det3())
  h <- html_of(card)
  expect_match(h, "Is one of these DOIs the DOI of this dataset itself?", fixed = TRUE)
  expect_match(text_of(card), paste(
    "Your Metadata sheet gives 3 DOIs. A DOI can belong to the dataset itself,",
    "or to a paper or analysis that used the data. If your dataset already has its own DOI,",
    "we use it and do not create a new one."), fixed = TRUE)
  # The list, each DOI with its rows.
  for (s in c("10.1000/j.example.2020.100001 (124 rows)", "10.1000/vol-10-1-2020 (3 rows)",
              "10.1000/2020EX000002 (1 row)"))
    expect_match(h, s, fixed = TRUE)
  expect_match(h, "No, they belong to papers or analyses that used the data", fixed = TRUE)
  expect_match(h, "Yes, one of them is the DOI of this dataset", fixed = TRUE)
  # "Which one?" sits under the Yes answer, before "I am not sure", and shows
  # only after Yes is chosen.
  at <- function(s) regexpr(s, h, fixed = TRUE)[[1]]
  expect_gt(at("Which one?"), at("Yes, one of them is the DOI of this dataset"))
  expect_lt(at("Which one?"), at("I am not sure"))
  expect_match(h, "input.verify_doi == &#39;yes&#39;|input.verify_doi == 'yes'")
  expect_match(h, "verify_doi_which", fixed = TRUE)
  # Its values are the DOIs themselves.
  expect_match(h, paste0("value=\"", DOI_B, "\""), fixed = TRUE)
  # The answer held is given back to the radios when the card is drawn again.
  b <- bound_inputs(html_of(mebr:::.app_verify_card_doi(doi_det3(), kind = "yes", which = DOI_B)))
  expect_identical(b$verify_doi, "yes")
  expect_identical(b$verify_doi_which, DOI_B)
  b1 <- bound_inputs(html_of(mebr:::.app_verify_card_doi(doi_det(), kind = "unsure")))
  expect_identical(b1$verify_doi, "unsure")
  # An answer that is not one of the options, or a DOI the file no longer gives,
  # is not drawn as chosen.
  b2 <- bound_inputs(html_of(mebr:::.app_verify_card_doi(doi_det3(), kind = "maybe",
                                                         which = "10.9999/zzz")))
  expect_null(b2$verify_doi)
  expect_null(b2$verify_doi_which)
})

test_that("the card's first sentence names no column, whichever column the DOIs are in", {
  # "Your Metadata sheet gives a DOI." / "... gives 3 DOIs."; the DOIs are listed
  # under it.
  for (cols in list("EXPERIMENT_DOI", "DOI", c("EXPERIMENT_DOI", "DOI"))) {
    one <- text_of(mebr:::.app_verify_card_doi(doi_det(columns = cols)))
    expect_match(one, "Your Metadata sheet gives a DOI. A DOI can belong", fixed = TRUE)
    d3 <- doi_det3(); d3$columns <- cols
    three <- text_of(mebr:::.app_verify_card_doi(d3))
    expect_match(three, "Your Metadata sheet gives 3 DOIs. A DOI can belong", fixed = TRUE)
    expect_false(grepl("EXPERIMENT_DOI| in DOI[.]", paste(one, three)))
  }
  expect_identical(mebr:::.doi_question_body(1L),
                   paste("Your Metadata sheet gives a DOI. A DOI can belong to the dataset itself,",
                         "or to a paper or analysis that used the data. If your dataset already has",
                         "its own DOI, we use it and do not create a new one."))
  expect_match(mebr:::.doi_question_body(12345L), "gives 12,345 DOIs.", fixed = TRUE)
})

test_that("the checklist line is the approved one, open and answered", {
  row <- function(det = doi_det(), pick = NULL) html_of(mebr:::.app_verify_checklist(
    list(), all_pass = TRUE, doi_detection = det, doi_pick = pick))
  expect_match(row(), "Tell us whether a DOI in your file is the DOI of this dataset",
               fixed = TRUE)
  expect_match(row(), "Choose an answer below.", fixed = TRUE)
  done <- row(pick = list(kind = "no", doi = NA_character_, n = 1L))
  expect_false(grepl("Tell us whether a DOI", done, fixed = TRUE))
  expect_false(grepl("Choose an answer below.", done, fixed = TRUE))
  expect_match(done, "circle-check", fixed = TRUE)
  # The open row's line, and the settled row's two.
  expect_identical(mebr:::.DOI_CHECKLIST_OPEN_SUB, "Choose an answer below.")
  expect_match(text_of(mebr:::.app_verify_checklist(list(), all_pass = TRUE,
    doi_detection = doi_det(), doi_pick = list(kind = "no", doi = NA_character_, n = 1L))),
    "You've told us about the DOI in your file We'll put your answer in your PDF report.",
    fixed = TRUE)
  # No DOI, no row; a tab with only this question is not "nothing to confirm".
  expect_false(grepl("DOI", html_of(mebr:::.app_verify_checklist(list(), all_pass = TRUE)),
                     fixed = TRUE))
  only <- html_of(mebr:::.app_verify_checklist(list(), all_pass = TRUE,
                                               doi_detection = doi_det()))
  expect_false(grepl("Nothing here needs your confirmation", only, fixed = TRUE))
  # It needs no re-check: the intro does not ask for one.
  expect_match(only, "Confirm the items below.", fixed = TRUE)
  expect_false(grepl("then re-check", only, fixed = TRUE))
})

test_that("the question is on the Review tab on a failing file too, and counted by the badge", {
  rv <- doi_rv(verdict = "FAIL")
  it <- mebr:::.app_review_items(rv, gets())
  expect_length(it, 1L)
  expect_identical(it[[1]]$title, "Tell us whether a DOI in your file is the DOI of this dataset")
  expect_identical(it[[1]]$open, 1L)
  expect_false(it[[1]]$staged)
  expect_identical(mebr:::.app_review_badge_count(rv, gets()), 1L)
  rv$doi_answer <- "no"
  expect_identical(mebr:::.app_review_badge_count(rv, gets()), 0L)
  # The cards do not look at the verdict: the same cards stand on a failing file.
  expect_match(html_of(mebr:::.app_verify_cards(list(), doi_detection = doi_det())),
               "Is this DOI the DOI of this dataset itself?", fixed = TRUE)
  expect_null(mebr:::.app_verify_cards(list(), doi_detection = list()))
  # A rejected file is asked nothing.
  rej <- doi_rv(verdict = "REJECTED")
  expect_length(mebr:::.app_review_items(rej, gets()), 0L)
  # Not once the package is built.
  built <- doi_rv(); built$dl_kind <- "package"
  expect_length(mebr:::.app_review_items(built, gets()), 0L)
})

test_that("it is not one of the Critical questions a submitter can answer", {
  rv <- doi_rv(verdict = "FAIL")
  rv$licence_detections <- list(list(key = "No", value = "No", blank = FALSE))
  rv$flags <- rbind(sev_flags("Critical"), sev_flags("Minor"))
  rv$flags$flag_code[1] <- "LICENCE_NOT_ACCEPTED"
  expect_identical(mebr:::.app_n_answerable_questions(rv), 1L)
  expect_identical(mebr:::.app_answerable_topics(rv), "licence")
  rv$doi_detection <- list()
  expect_identical(mebr:::.app_n_answerable_questions(rv), 1L)
  expect_identical(mebr:::.app_answerable_topics(rv), "licence")
  # With only the DOI question open, no Critical is answerable by it.
  only <- doi_rv(verdict = "FAIL")
  only$flags <- sev_flags("Critical")
  expect_identical(mebr:::.app_n_answerable_questions(only), 0L)
  expect_length(mebr:::.app_answerable_topics(only), 0L)
  expect_false(mebr:::.app_anyway_offered(only))
})


# ---- the answer and the gate ----------------------------------------------------

test_that("an answer counts once it is given; a Yes among several needs the DOI picked", {
  pick <- mebr:::.app_doi_pick
  rv <- doi_rv()
  expect_null(pick(rv))
  for (k in c("no", "unsure")) {
    rv$doi_answer <- k
    expect_identical(pick(rv), list(kind = k, doi = NA_character_, n = 1L))
  }
  # Yes with one DOI: the DOI is the one there is.
  rv$doi_answer <- "yes"
  expect_identical(pick(rv), list(kind = "yes", doi = DOI_A, n = 1L))
  # Yes among several: not an answer until one is picked, and the one picked must
  # be a DOI the file gives.
  rv3 <- doi_rv(doi_det3()); rv3$doi_answer <- "yes"
  expect_null(pick(rv3))
  rv3$doi_which <- "10.9999/not-in-the-file"
  expect_null(pick(rv3))
  rv3$doi_which <- DOI_B
  expect_identical(pick(rv3), list(kind = "yes", doi = DOI_B, n = 3L))
  # "No" and "not sure" among several need no pick.
  rv3$doi_answer <- "no"; rv3$doi_which <- NULL
  expect_identical(pick(rv3)$n, 3L)
  # Anything else is no answer, and no question means no answer.
  rv$doi_answer <- "maybe"
  expect_null(pick(rv))
  rv$doi_answer <- "no"; rv$doi_detection <- list()
  expect_null(pick(rv))
})

test_that("the package waits for the answer; a failing file's report and the other builds do not", {
  open <- function(rv, get = gets()) mebr:::.app_build_gate_open(rv, get)
  rv <- doi_rv()
  expect_true(mebr:::.app_doi_gate_open(rv))
  expect_true(open(rv))
  for (k in c("no", "unsure")) {
    rv$doi_answer <- k
    expect_false(open(rv), info = k)
  }
  rv$doi_answer <- "yes"
  expect_false(open(rv))
  rv3 <- doi_rv(doi_det3()); rv3$doi_answer <- "yes"
  expect_true(open(rv3))
  rv3$doi_which <- DOI_C
  expect_false(open(rv3))
  # A failing file builds the report and workbook, which the answer has no hold over.
  expect_false(open(doi_rv(verdict = "FAIL")))
  # No DOI, no question.
  expect_false(open(doi_rv(det = list())))
  # The gate is the guard's: whatever else is open, it is consulted, and it comes
  # before the Major findings question.
  rv_m <- doi_rv(); rv_m$flags <- sev_flags("Major")
  expect_true(open(rv_m))
  expect_true(mebr:::.app_build_gate_open(rv_m, gets(), skip_major = TRUE))
  expect_false(mebr:::.app_major_question_open(rv_m, gets()))
  rv_m$doi_answer <- "no"
  expect_false(mebr:::.app_build_gate_open(rv_m, gets(), skip_major = TRUE))
  expect_true(mebr:::.app_major_question_open(rv_m, gets()))
  expect_true(open(rv_m))
  # Whenever the gate holds the build for this question, the badge counts it.
  rv <- doi_rv()
  expect_true(open(rv)); expect_gt(mebr:::.app_review_badge_count(rv, gets()), 0L)
})

test_that("the banner points to the Review tab with the approved line, and keeps the verdict", {
  skip_if_not_installed("bslib")
  rv <- doi_rv()
  act <- mebr:::.banner_action(rv, uncertain_acked = TRUE, doi_open = TRUE)
  expect_identical(attr(act, "gate"), "doi")
  expect_match(text_of(act), paste(
    "Please tell us about the DOI in your file on the Review tab before you build the package."),
    fixed = TRUE)
  expect_false(grepl("id=\"generate\"", html_of(act), fixed = TRUE))
  # Answered: the build button is there.
  ok <- mebr:::.banner_action(rv, uncertain_acked = TRUE, doi_open = FALSE)
  expect_match(html_of(ok), "id=\"generate\"", fixed = TRUE)
  # Every other gate comes first.
  expect_identical(attr(mebr:::.banner_action(rv, uncertain_acked = TRUE,
                                              heights_confirmed = FALSE, doi_open = TRUE),
                        "gate"), "heights")
  expect_identical(attr(mebr:::.banner_action(rv, uncertain_acked = TRUE,
                                              units_confirmed = FALSE, doi_open = TRUE),
                        "gate"), "unit")
  # And it comes before the Major findings question.
  rv_m <- doi_rv(); rv_m$flags <- sev_flags("Major")
  expect_identical(attr(mebr:::.banner_action(rv_m, uncertain_acked = TRUE, doi_open = TRUE),
                        "gate"), "doi")
  expect_identical(attr(mebr:::.banner_action(rv_m, uncertain_acked = TRUE, doi_open = FALSE),
                        "gate"), "major")
  # No answer to it changes the pass: the verdict is named, not "waiting for your answers".
  h <- paste(as.character(mebr:::.render_verdict_banner(rv, uncertain_acked = TRUE,
                                                        doi_open = TRUE)), collapse = " ")
  expect_match(h, "Verdict: PASS", fixed = TRUE)
  expect_false(grepl("waiting for your answers", h, fixed = TRUE))
  # A failing file is not asked in the banner: it builds the report and workbook.
  fail <- doi_rv(verdict = "FAIL")
  hf <- paste(as.character(mebr:::.render_verdict_banner(fail, doi_open = FALSE)), collapse = " ")
  expect_false(grepl("DOI", hf, fixed = TRUE))
})


# ---- the record, section 6 and the PDF block ------------------------------------

doi_confs <- function(kind, doi = NA_character_, n = 1L, ...)
  mebr:::.app_submitter_confirmations(list(), gets(),
    doi = list(kind = kind, doi = doi, n = n), doi_asked = TRUE, ...)

test_that("the record has one entry for the answer, in the question's words and the block's sentence", {
  e <- doi_confs("yes", DOI_A)[[1]]
  expect_identical(e$class, "confirmed_as_is")
  expect_true(e$class %in% mebr:::.RECORD_CLASSES)
  expect_identical(e$topic, "Dataset DOI")
  expect_identical(e$question, "Is this DOI the DOI of this dataset itself?")
  expect_identical(e$answer, "Yes, it is the DOI of this dataset")
  expect_identical(e$asked, paste(
    "This dataset already has its own DOI, 10.1000/j.example.2020.100001, as you confirmed.",
    "The MDB team uses it in BExIS and does not create a new DOI."))
  expect_identical(c(e$doi_kind, e$doi, e$doi_n), c("yes", DOI_A, 1L))
  expect_true(isFALSE(e$lead)); expect_true(e$one_answer)
  expect_true(is.na(e$stage))
  # Several DOIs: the question and the answers of the several form.
  s <- doi_confs("no", n = 3L)[[1]]
  expect_identical(s$question, "Is one of these DOIs the DOI of this dataset itself?")
  expect_identical(s$answer, "No, they belong to papers or analyses that used the data")
  expect_identical(s$asked, paste(
    "The DOIs in this file belong to papers or analyses that used the data, as you confirmed.",
    "The dataset gets a new DOI in BExIS."))
  u <- doi_confs("unsure", n = 3L)[[1]]
  expect_identical(u$answer, "I am not sure")
  # Not asked, or asked and not answered, records nothing; the latter takes an
  # earlier answer back, which only a build does (an Apply does not pass `doi_asked`).
  expect_length(mebr:::.app_submitter_confirmations(list(), gets()), 0L)
  no <- mebr:::.app_submitter_confirmations(list(), gets(), doi = NULL, doi_asked = TRUE)
  expect_length(no, 0L)
  expect_identical(attr(no, "withdrawn"), mebr:::.app_answer_slot("Dataset DOI", "dataset_doi"))
})

test_that("a later answer takes the earlier one's place in the running record", {
  rec <- mebr:::.app_merge_confirmations(NULL, doi_confs("unsure"), build = TRUE)
  expect_length(rec, 1L)
  rec <- mebr:::.app_merge_confirmations(rec, doi_confs("no"), build = TRUE)
  expect_length(rec, 1L)
  expect_identical(rec[[1]]$answer, "No, it belongs to a paper or analysis that used the data")
  # A build with the question unanswered takes it back.
  rec <- mebr:::.app_merge_confirmations(rec,
    mebr:::.app_submitter_confirmations(list(), gets(), doi_asked = TRUE), build = TRUE)
  expect_length(rec, 0L)
  # It is a decision, listed on the Review tab like the others.
  one <- doi_confs("no")
  expect_length(mebr:::.app_decisions(one), 1L)
  lines <- html_of(mebr:::.app_confirmation_lines(one))
  expect_match(lines, "Dataset DOI", fixed = TRUE)
  expect_match(lines, "The DOI in this file belongs to a paper or analysis that used the data",
               fixed = TRUE)
})

# The code of a chunk of the report template, run on a stand-in `params`.
rmd_chunk <- function(name) {
  rmd <- testthat::test_path("..", "..", "inst", "report", "pipeline_report.Rmd")
  skip_if_not(file.exists(rmd), "package sources not available")
  src <- readLines(rmd, warn = FALSE)
  from <- grep(sprintf("^```[{]r %s[,}]", name), src)
  to <- from + grep("^```$", src[(from + 1L):length(src)])[1]
  src[(from + 1L):(to - 1L)]
}
run_chunk <- function(code, params, DF = NULL) {
  env <- new.env(parent = asNamespace("mebr"))
  env$params <- params; env$DF <- DF
  env$tables <- list()
  env$render_meta_table <- function(df, ...) {
    env$tables[[length(env$tables) + 1L]] <- df
    invisible(NULL)
  }
  out <- paste(utils::capture.output(eval(parse(text = code), envir = env)), collapse = "\n")
  list(text = out, tables = env$tables)
}

test_that("the PDF's Dataset DOI block says the approved sentence for each answer", {
  code <- rmd_chunk("dataset-doi")
  md <- doi_sheet(c(DOI_A, DOI_A, DOI_B))
  block <- function(confs, DF = list(METADATA = md))
    run_chunk(code, list(submitter_confirmations = confs), DF)$text
  flat <- function(x) gsub("\\\\allowbreak\\{\\}", "", gsub("[[:space:]]+", " ", x))

  yes <- flat(block(doi_confs("yes", DOI_A, n = 2L)))
  expect_match(yes, "\\textbf{Dataset DOI}", fixed = TRUE)
  expect_match(yes, "\\begin{tcolorbox}", fixed = TRUE)
  expect_match(yes, paste("This dataset already has its own DOI, 10.1000/j.example.2020.100001,",
                          "as you confirmed. The MDB team uses it in BExIS and does not create",
                          "a new DOI."), fixed = TRUE)
  no1 <- flat(block(doi_confs("no", n = 1L), list(METADATA = doi_sheet(DOI_A))))
  expect_match(no1, paste("The DOI in this file belongs to a paper or analysis that used the data,",
                          "as you confirmed. The dataset gets a new DOI in BExIS."), fixed = TRUE)
  no3 <- flat(block(doi_confs("no", n = 2L)))
  expect_match(no3, paste("The DOIs in this file belong to papers or analyses that used the data,",
                          "as you confirmed. The dataset gets a new DOI in BExIS."), fixed = TRUE)
  unsure <- flat(block(doi_confs("unsure", n = 2L)))
  expect_match(unsure, paste("You were not sure whether a DOI in this file is the dataset's own",
                             "DOI. The MDB team checks this before creating a new DOI in BExIS."),
               fixed = TRUE)
  # The block has no number, so the sections after it keep theirs.
  for (b in c(yes, no1, no3, unsure))
    expect_false(grepl("\\section|\\subsection", b, fixed = TRUE))
  expect_false(grepl("[0-9][.][[:space:]]+Dataset DOI", yes))

  # No block: no answer in the record (a batch or command-line run), a record of
  # other answers only, or a file that no longer gives a valid DOI.
  expect_identical(block(list()), "")
  expect_identical(block(NULL), "")
  other <- mebr:::.app_submitter_confirmations(list(), gets(), major_choice = "as_is", n_major = 2L)
  expect_identical(block(other), "")
  expect_identical(block(doi_confs("no"), list(METADATA = doi_sheet("N/A"))), "")
  expect_identical(block(doi_confs("no"), list(METADATA = NULL)), "")
  expect_identical(block(doi_confs("no"), NULL), "")
  # A "Yes" for a DOI the file does not give is not printed as the dataset's own.
  expect_identical(block(doi_confs("yes", "10.9999/not-in-the-file", n = 2L)), "")
  # A DOI with LaTeX specials is escaped, not passed to xelatex.
  odd <- "10.1000/a_b&c%d#e"
  tex <- block(doi_confs("yes", odd), list(METADATA = doi_sheet(odd)))
  expect_match(tex, "a\\_", fixed = TRUE)
  expect_match(tex, "b\\&", fixed = TRUE)
  expect_match(tex, "c\\%", fixed = TRUE)
  expect_match(tex, "d\\#", fixed = TRUE)
})

test_that("the block sits between Authorship and Summary, outside the numbered sections", {
  rmd <- testthat::test_path("..", "..", "inst", "report", "pipeline_report.Rmd")
  skip_if_not(file.exists(rmd), "package sources not available")
  src <- readLines(rmd, warn = FALSE)
  a <- grep("^# 1[.] Authorship", src)
  chunk <- grep("^```[{]r dataset-doi[,}]", src)
  s <- grep("^# 2[.] Summary", src)
  expect_length(a, 1L); expect_length(chunk, 1L); expect_length(s, 1L)
  expect_lt(a, chunk); expect_lt(chunk, s)
  # Right above Summary: nothing but the chunk between its end and the heading,
  # and the authorship chunk closed before it.
  authorship_chunk <- grep("^```[{]r authorship[,}]", src)
  close_of <- function(from) from + grep("^```$", src[(from + 1L):length(src)])[1]
  expect_lt(close_of(authorship_chunk), chunk)
  expect_true(all(!nzchar(trimws(src[(close_of(chunk) + 1L):(s - 1L)]))))
  # Numbers kept: the sections after Summary and the record are named by number.
  for (h in c("^# 2[.] Summary", "^# 3[.] Figures", "6[.] What you confirmed"))
    expect_true(any(grepl(h, src)), info = h)
})

test_that("section 6 prints the answer as the licence answer is printed, in its block", {
  code <- rmd_chunk("submitter-confirmations")
  sec6 <- function(confs, built = TRUE)
    run_chunk(code, list(submitter_confirmations = confs, package_built = built,
                         in_app = TRUE, transformations = data.frame()))
  r <- sec6(doi_confs("yes", DOI_A))
  expect_match(r$text, "Findings you confirmed as correct", fixed = TRUE)
  row <- r$tables[[1]]
  expect_identical(row$Topic, "Dataset DOI")
  expect_identical(row$Question, "Is this DOI the DOI of this dataset itself?")
  expect_identical(row$Answer, "Yes, it is the DOI of this dataset")
  expect_match(row$Outcome, "This dataset already has its own DOI, 10.1000/j.example.2020.100001",
               fixed = TRUE)
  # With the answers of other questions, in one record; a report without a package
  # says "left unchanged".
  both <- c(doi_confs("unsure", n = 3L),
            mebr:::.app_submitter_confirmations(list(), gets(), major_choice = "as_is",
                                                n_major = 2L))
  b <- sec6(both)
  expect_true(all(c("Dataset DOI", "Major findings") %in% b$tables[[1]]$Topic))
  expect_identical(nrow(b$tables[[1]]), 2L)
  expect_match(sec6(doi_confs("no"), built = FALSE)$text, "left unchanged", fixed = TRUE)
  # The class is one the report knows.
  expect_length(mebr:::.record_unknown_classes(doi_confs("no")), 0L)
})


# ---- the PDF, rendered ----------------------------------------------------------

# ExamplePass with `doi` in its one Metadata row's Experiment_doi.
doi_fixture <- function(dir, doi = DOI_A, name = "DoiCase.xlsx") {
  skip_if_not_installed("openxlsx")
  wb <- openxlsx::loadWorkbook(testthat::test_path("fixtures", "ExamplePass.xlsx"))
  hdr <- names(openxlsx::read.xlsx(wb, "Metadata", rows = 1:2))
  openxlsx::writeData(wb, "Metadata", doi, startCol = which(hdr == "Experiment_doi"),
                      startRow = 2L, colNames = FALSE)
  p <- file.path(dir, name)
  openxlsx::saveWorkbook(wb, p, overwrite = TRUE)
  p
}

test_that("the rendered PDF has the block between Authorship and Summary, and section 6 lists the answer", {
  skip_on_cran()
  skip_if_not_installed("openxlsx")
  skip_if_not(isTRUE(rmarkdown::pandoc_available()), "pandoc unavailable")
  skip_if(!nzchar(Sys.which("xelatex")) && !nzchar(Sys.which("tectonic")),
          "no LaTeX engine available")
  skip_if_not(file.exists(testthat::test_path("fixtures", "ExamplePass.xlsx")))
  run_tex <- function(confs) {
    dir <- withr::local_tempdir(); out <- withr::local_tempdir()
    doi_fixture(dir)
    withr::local_options(mebr.submitter_app = TRUE)
    pdf_doc <- rmarkdown::pdf_document
    testthat::local_mocked_bindings(
      pdf_document = function(...) { a <- list(...); a$keep_tex <- TRUE; do.call(pdf_doc, a) },
      .package = "rmarkdown")
    st <- suppressWarnings(suppressMessages(
      run_pipeline(mdb_config(dir, out, reference_year = 2026L,
                              submitter_confirmations = confs))))
    tex <- list.files(out, "-report[.]tex$", recursive = TRUE, full.names = TRUE)
    expect_length(tex, 1L)
    list(verdict = unname(st$verdicts),
         pdf = length(list.files(out, "-report[.]pdf$", recursive = TRUE)) > 0L,
         tex = paste(readLines(tex[[1]], warn = FALSE), collapse = "\n"))
  }
  r <- run_tex(doi_confs("yes", DOI_A))
  expect_identical(r$verdict, "PASS")
  expect_true(r$pdf)
  tex <- gsub("\\\\allowbreak\\{\\}", "", r$tex)
  pos <- function(pat) regexpr(pat, tex, fixed = TRUE)[[1]]
  expect_gt(pos("\\textbf{Dataset DOI}"), pos("\\section{1. Authorship}"))
  expect_lt(pos("\\textbf{Dataset DOI}"), pos("\\section{2. Summary}"))
  expect_match(tex, paste("This dataset already has its own DOI, 10.1000/j.example.2020.100001,",
                          "as you confirmed. The MDB team uses it in BExIS and does not create a new DOI."),
               fixed = TRUE)
  expect_match(tex, "\\section{6. What you confirmed}", fixed = TRUE)
  expect_match(tex, "Dataset DOI & Is this DOI the DOI of this dataset itself?", fixed = TRUE)
})


# ---- the app --------------------------------------------------------------------

# Stand in for the worker: keep what each run was handed, run nothing.
local_args_worker <- function(launch_run, got) {
  assign("ensure_worker", function() list(call = function(func, args) {
    got$runs <- c(got$runs, list(args))
    invisible(NULL)
  }), envir = environment(launch_run))
}

test_that("the package waits for the answer in the running app; the report and workbook do not", {
  for (p in c("shiny", "bslib", "DT")) skip_if_not_installed(p)
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  withr::local_options(mebr.temp_root = withr::local_tempdir())
  got <- new.env()
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(name = "ExamplePass.xlsx", size = file.size(fx),
                                        type = "", datapath = fx, stringsAsFactors = FALSE))
    local_args_worker(launch_run, got)
    rv$verdicts <- c(ExamplePass = "PASS")
    rv$flags <- sev_flags("Minor")
    rv$doi_detection <- doi_det3()
    session$flushReact()
    got$banner_open <- paste(unlist(output$verdict_banner), collapse = " ")
    got$checklist <- paste(unlist(output$verify_checklist), collapse = " ")
    got$cards <- paste(unlist(output$verify_cards), collapse = " ")
    got$badge <- paste(unlist(output$verify_tab_badge), collapse = " ")
    # The package: refused while the question is open.
    session$setInputs(generate = 1)
    got$refused <- length(got$runs) == 0L && !length(rv$history)
    # The report and workbook: not held back.
    session$setInputs(review_as_submitted = 1)
    session$flushReact()
    got$review <- if (length(got$runs)) got$runs[[length(got$runs)]]
    rv$proc <- NULL; rv$dl_kind <- NULL; got$runs <- NULL
    # "No": held on rv, the pointer goes, the badge goes, the package builds.
    session$setInputs(verify_doi = "no")
    session$flushReact()
    got$held <- rv$doi_answer
    got$banner_answered <- paste(unlist(output$verdict_banner), collapse = " ")
    got$checklist_answered <- paste(unlist(output$verify_checklist), collapse = " ")
    got$badge_answered <- paste(unlist(output$verify_tab_badge), collapse = " ")
    session$setInputs(generate = 2)
    session$flushReact()
    got$build <- if (length(got$runs)) got$runs[[length(got$runs)]]
    session$close()
  })
  expect_match(got$banner_open, paste("Please tell us about the DOI in your file on the Review",
                                      "tab before you build the package."), fixed = TRUE)
  expect_match(got$checklist, "Tell us whether a DOI in your file is the DOI of this dataset",
               fixed = TRUE)
  expect_match(got$cards, "Is one of these DOIs the DOI of this dataset itself?", fixed = TRUE)
  expect_match(got$badge, "1", fixed = TRUE)
  expect_true(got$refused)
  # The report and workbook were built, without any package, and the record holds
  # no answer to the question (none was given).
  expect_false(is.null(got$review))
  expect_true(got$review$review_only)
  expect_length(Filter(function(e) identical(e$topic, "Dataset DOI"),
                       got$review$submitter_confirmations), 0L)
  expect_identical(got$held, "no")
  expect_false(grepl("Please tell us about the DOI", got$banner_answered, fixed = TRUE))
  expect_match(got$banner_answered, "id=\"generate\"", fixed = TRUE)
  expect_false(grepl("Tell us whether a DOI", got$checklist_answered, fixed = TRUE))
  expect_false(grepl("1", got$badge_answered, fixed = TRUE))
  # The package build carries the answer in the record, and nothing else changes:
  # no mdb_config answer was added for it.
  expect_false(is.null(got$build))
  expect_false(got$build$review_only)
  doi <- Filter(function(e) identical(e$topic, "Dataset DOI"), got$build$submitter_confirmations)
  expect_length(doi, 1L)
  expect_identical(doi[[1]]$answer, "No, they belong to papers or analyses that used the data")
  expect_identical(doi[[1]]$doi_n, 3L)
  expect_false(any(grepl("doi", names(got$build), ignore.case = TRUE)))
})

test_that("a failing file is asked, and its report is built without the answer", {
  for (p in c("shiny", "bslib", "DT")) skip_if_not_installed(p)
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  withr::local_options(mebr.temp_root = withr::local_tempdir())
  got <- new.env()
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(name = "ExamplePass.xlsx", size = file.size(fx),
                                        type = "", datapath = fx, stringsAsFactors = FALSE))
    local_args_worker(launch_run, got)
    rv$verdicts <- c(ExamplePass = "FAIL")
    rv$flags <- sev_flags("Minor")
    rv$doi_detection <- doi_det()
    session$flushReact()
    got$cards <- paste(unlist(output$verify_cards), collapse = " ")
    got$checklist <- paste(unlist(output$verify_checklist), collapse = " ")
    got$badge <- paste(unlist(output$verify_tab_badge), collapse = " ")
    # The report and workbook are built with the question open.
    session$setInputs(generate = 1)
    session$flushReact()
    got$open_run <- if (length(got$runs)) got$runs[[length(got$runs)]]
    rv$proc <- NULL; got$runs <- NULL
    # ... and with it answered, the report carries the answer.
    session$setInputs(verify_doi = "yes")
    session$setInputs(generate = 2)
    session$flushReact()
    got$answered_run <- if (length(got$runs)) got$runs[[length(got$runs)]]
    session$close()
  })
  expect_match(got$cards, "Is this DOI the DOI of this dataset itself?", fixed = TRUE)
  expect_match(got$checklist, "Tell us whether a DOI in your file", fixed = TRUE)
  expect_match(got$badge, "1", fixed = TRUE)
  expect_false(is.null(got$open_run))
  expect_length(Filter(function(e) identical(e$topic, "Dataset DOI"),
                       got$open_run$submitter_confirmations), 0L)
  doi <- Filter(function(e) identical(e$topic, "Dataset DOI"),
                got$answered_run$submitter_confirmations)
  expect_length(doi, 1L)
  expect_identical(doi[[1]]$doi_kind, "yes")
  expect_identical(doi[[1]]$doi, DOI_A)
})

test_that("a step back keeps the answer; a new upload clears it", {
  for (p in c("shiny", "bslib", "DT")) skip_if_not_installed(p)
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  withr::local_options(mebr.temp_root = withr::local_tempdir())
  # The detection is a display field a snapshot takes; the answer is held like the
  # sensor-height unit, outside the applied decisions a step back restores.
  expect_true("doi_detection" %in% mebr:::.APP_STATE_SNAPSHOT_FIELDS)
  expect_false(any(c("doi_answer", "doi_which") %in% mebr:::.APP_DECISION_FIELDS))
  got <- new.env()
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(name = "ExamplePass.xlsx", size = file.size(fx),
                                        type = "", datapath = fx, stringsAsFactors = FALSE))
    local_args_worker(launch_run, got)
    rv$verdicts <- c(ExamplePass = "PASS")
    rv$flags <- sev_flags("Minor")
    rv$doi_detection <- doi_det3()
    session$flushReact()
    # A decision is applied (its snapshot taken), then the question is answered,
    # then the decision is undone: the answer is still there, and the package
    # still waits for nothing.
    rv$history <- list(mebr:::.app_snapshot_state(rv, "measurement units"))
    session$setInputs(verify_doi = "yes")
    session$setInputs(verify_doi_which = DOI_C)
    got$before <- list(rv$doi_answer, rv$doi_which)
    session$setInputs(verify_step_back = 1)
    session$setInputs(confirm_step_back = 1)
    session$flushReact()
    got$after <- list(rv$doi_answer, rv$doi_which)
    got$history <- length(rv$history)
    got$gate_after <- mebr:::.app_doi_gate_open(shiny::isolate(shiny::reactiveValuesToList(rv)))
    # A re-check that gives the DOIs again (a row count moved) draws the cards
    # again, with the answer held.
    rv$doi_detection <- doi_det(c(DOI_A, DOI_B, DOI_C), c(124L, 3L, 2L))
    session$flushReact()
    got$cards_after <- paste(unlist(output$verify_cards), collapse = " ")
    got$bound <- bound_inputs(got$cards_after)
    # A new file clears it, as it clears every other answer.
    session$setInputs(file = data.frame(name = "ExamplePass.xlsx", size = file.size(fx),
                                        type = "", datapath = fx, stringsAsFactors = FALSE))
    session$setInputs(confirm_new_file = 1)
    got$new <- list(rv$doi_answer, rv$doi_which, length(rv$doi_detection))
    session$close()
  })
  expect_identical(got$before, list("yes", DOI_C))
  expect_identical(got$history, 0L)
  expect_identical(got$after, list("yes", DOI_C))
  expect_false(got$gate_after)
  expect_identical(got$bound$verify_doi, "yes")
  expect_identical(got$bound$verify_doi_which, DOI_C)
  expect_identical(got$new, list(NULL, NULL, 0L))
})

test_that("a changed check keeps the answer only for a DOI the file still gives", {
  rv <- doi_rv(doi_det3()); rv$doi_answer <- "yes"; rv$doi_which <- DOI_B
  expect_false(mebr:::.app_doi_gate_open(rv))
  # The file now gives other DOIs (a sheet was reclassified, say): the DOI picked
  # is not among them, so the question is open again.
  rv$doi_detection <- doi_det(c(DOI_A, DOI_C), c(1L, 1L))
  expect_true(mebr:::.app_doi_gate_open(rv))
  # ... and none at all: nothing to ask.
  rv$doi_detection <- list()
  expect_false(mebr:::.app_doi_gate_open(rv))
})

test_that("a file that gives a DOI is asked, and its package carries the answer (end to end)", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr", "openxlsx", "withr"))
    skip_if_not_installed(p)
  skip_if_not(file.exists(testthat::test_path("fixtures", "ExamplePass.xlsx")))
  local_app_worker()
  p <- doi_fixture(withr::local_tempdir(), doi = paste0("https://doi.org/", DOI_A))
  got <- new.env()
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(name = "DoiCase.xlsx", size = file.size(p),
                                        type = "", datapath = p, stringsAsFactors = FALSE))
    session$setInputs(check = 1)
    expect_true(pump_until(session, function() run_finished(rv)),
                info = "the check did not finish")
    got$verdict <- unname(rv$verdicts)
    got$dois <- rv$doi_detection$dois
    got$columns <- rv$doi_detection$columns
    got$cards <- paste(unlist(output$verify_cards), collapse = " ")
    bind_like_browser(session, input, got$cards)
    # ExamplePass carries sensor heights and a Major finding, whose questions come
    # before and after this one: the sensor height unit first.
    session$setInputs(heights_unit = "cm")
    got$gate_open <- mebr:::.app_doi_gate_open(rv, ans)
    got$banner <- paste(unlist(output$verdict_banner), collapse = " ")
    session$setInputs(generate = 1)
    got$refused <- is.null(rv$proc) && !length(rv$history)
    session$setInputs(verify_doi = "yes")
    got$gate_answered <- mebr:::.app_doi_gate_open(rv, ans)
    # Then the Major findings question, the last.
    got$banner_major <- paste(unlist(output$verdict_banner), collapse = " ")
    session$setInputs(major_choice = "as_is")
    session$setInputs(generate = 2)
    expect_true(pump_until(session, function() run_finished(rv) && !is.null(rv$dl_kind)),
                info = "the build did not finish")
    got$dl_kind <- rv$dl_kind
    got$record <- Filter(function(e) identical(e$topic, "Dataset DOI"), rv$confirmations)
    got$settled <- paste(unlist(output$verify_checklist), collapse = " ")
    session$close()
  })
  expect_identical(got$verdict, "PASS")
  expect_identical(got$dois$doi, DOI_A)
  expect_identical(got$dois$n_rows, 1L)
  expect_identical(got$columns, "EXPERIMENT_DOI")
  expect_true(got$gate_open)
  expect_match(got$cards, "Is this DOI the DOI of this dataset itself?", fixed = TRUE)
  expect_match(got$banner, "Please tell us about the DOI in your file", fixed = TRUE)
  expect_true(got$refused)
  expect_false(got$gate_answered)
  expect_match(got$banner_major, "major_choice", fixed = TRUE)
  expect_identical(got$dl_kind, "package")
  expect_length(got$record, 1L)
  expect_identical(got$record[[1]]$doi, DOI_A)
  expect_match(got$settled, "Dataset DOI", fixed = TRUE)
})


# ---- SCHEMA_DOI_INVALID ---------------------------------------------------------

test_that("the SCHEMA_DOI_INVALID texts say what the check does, as approved", {
  code <- "SCHEMA_DOI_INVALID"
  g <- mebr:::.FLAG_GLOSSARY[[code]]
  expect_identical(g$suggestion, paste("Please enter the DOI in the form 10.1234/abc,",
                                       "with or without https://doi.org/ before it."))
  expect_identical(mebr:::.FLAG_EXAMPLES[[code]],
                   "A DOI entered as 'doi:10.1234/abc' or as a publisher's web page; enter 10.1234/abc.")
  expect_identical(mebr:::.FLAG_LOCATIONS[[code]], "Metadata sheet: EXPERIMENT_DOI")
  # The general line stays, and the exported glossary reads the same.
  expect_identical(g$description, paste("This cell should hold a DOI, but the value is not",
                                        "in the expected form."))
  d <- mebr::mdb_flag_glossary()
  row <- d[d[["Flag code"]] == code, , drop = FALSE]
  expect_identical(nrow(row), 1L)
  expect_identical(row[["How to fix"]], g$suggestion)
  expect_identical(row[["Where it appears"]], "Metadata sheet: EXPERIMENT_DOI")
  expect_identical(row[["Example"]], mebr:::.FLAG_EXAMPLES[[code]])
  # What the advice now says is true of the check: the doi.org prefix passes.
  expect_length(mebr:::check_doi(c("10.1234/abc", "https://doi.org/10.1234/abc")), 0L)
  expect_length(mebr:::check_doi("doi:10.1234/abc"), 1L)
  # No dash in the two texts (How to fix and the example).
  for (t in c(g$suggestion, mebr:::.FLAG_EXAMPLES[[code]]))
    expect_false(grepl(paste0("[", intToUtf8(c(0x2013, 0x2014)), "]"), t))
})


# ---- the words ------------------------------------------------------------------

test_that("the words of the question carry no dash and no colon construction", {
  texts <- c(mebr:::.doi_question_title(1L), mebr:::.doi_question_title(3L),
             mebr:::.doi_question_body(1L), mebr:::.doi_question_body(3L),
             unlist(mebr:::.doi_choices(1L)), unlist(mebr:::.doi_choices(3L)),
             mebr:::.DOI_WHICH_LABEL, mebr:::.DOI_CHECKLIST_TITLE, mebr:::.DOI_GATE_LINE,
             mebr:::.DOI_CHECKLIST_OPEN_SUB,
             mebr:::.DOI_CHECKLIST_DONE_TITLE, mebr:::.DOI_CHECKLIST_DONE_SUB,
             vapply(c("yes", "no", "unsure"), mebr:::.doi_block_text, "", doi = DOI_A, n = 2L))
  for (t in texts) {
    expect_false(grepl(paste0("[", intToUtf8(c(0x2013, 0x2014)), "]"), t), info = t)
    expect_false(grepl("[A-Za-z]: [A-Za-z]", t), info = t)
  }
  expect_true(is.na(mebr:::.doi_block_text("maybe")))
  expect_true(is.na(mebr:::.doi_block_text(NULL)))
})

test_that("every text of the question is approved: no DRAFT mark is left in the source", {
  src <- testthat::test_path("..", "..", "R", "dataset_doi.R")
  skip_if_not(file.exists(src), "package sources not available")
  expect_false(any(grepl("DRAFT", readLines(src, warn = FALSE), fixed = TRUE)))
  expect_false(exists(".doi_where", envir = asNamespace("mebr")))
})
