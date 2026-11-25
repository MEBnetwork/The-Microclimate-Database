# The licence.
# MDB accepts CC-BY, CC0 and C. A version of one of them is that licence and is
# read as such in CLEAN; anything else, an empty licence included, is ONE
# Critical per distinct value, which the submitter answers in the app by
# choosing one of the three. C passes, and the app and the PDF say what
# controlled access means and that it gets no DOI. This file holds the pipeline
# and the PDF; the app's question is in test-app-licence.R.

md <- function(lic, n = length(lic)) {
  data.frame(META_ID = seq_len(n), RAW_DATA_IDENTIFIER = paste0("R", seq_len(n)),
             Licence = lic, stringsAsFactors = FALSE)
}
reset_log <- function() {
  if (is.environment(.transform_env)) .transform_env$records <- list()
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
check <- function(dir, ...) suppressWarnings(suppressMessages(run_pipeline(
  mdb_config(dir, withr::local_tempdir(.local_envir = parent.frame()),
             validate_only = TRUE, reference_year = 2026L, ...))))
flag_table <- function(st) build_error_table(st$batch_tr$report[["ExamplePass"]])


# ---- CLEAN: the version forms ----------------------------------------------

test_that("a version or spelling of an accepted licence is read as that licence", {
  forms <- c("CC-BY-4.0", "CC BY 4.0", "CC-BY 4.0", "cc-by", "CC BY",
             "CC-BY 4.0 International", "CC0-1.0", "CC0 1.0", "cc0",
             "CC0 1.0 Universal", "CC-Zero", "c")
  expect_identical(mebr:::.licence_canonical(forms),
                   c(rep("CC-BY", 6), rep("CC0", 5), "C"))
  # A condition added is a different licence, never trimmed away to an open one.
  others <- c("CC-BY-SA", "CC-BY-ND", "CC-BY-NC", "CC BY-NC-SA 4.0", "No", "CC")
  expect_identical(mebr:::.licence_canonical(others), others)
  # Idempotent and NA-preserving, as .PRE_VALIDATION_REWRITES requires.
  once <- mebr:::.licence_canonical(c(forms, NA))
  expect_identical(mebr:::.licence_canonical(once), once)
  expect_true(is.na(once[length(once)]))
})

test_that("CC-BY followed by its own full name is read as CC-BY", {
  # Some files write CC-BY followed by its full name, with or without the
  # version (e.g., "CC-BY: Creative Commons Attribution 4.0 International").
  named <- c("CC-BY: Creative Commons Attribution 4.0 International",
             "CC BY: Creative Commons Attribution 4.0 International",
             "cc-by : creative commons attribution 4.0",
             "CC-BY: Creative Commons Attribution")
  expect_identical(mebr:::.licence_canonical(named), rep("CC-BY", 4))
  expect_true(all(mebr:::.licence_accepted(named)))
  # Only the licence's own name: a condition in the name, another name, or the
  # name without the short form before it is not read in.
  not_read <- c("CC-BY: Creative Commons Attribution-ShareAlike 4.0 International",
                "CC-BY: Creative Commons Attribution-NonCommercial 4.0 International",
                "CC-BY-NC: Creative Commons Attribution-NonCommercial 4.0 International",
                "CC-BY: after validation", "CC0: Creative Commons Attribution 4.0",
                "Creative Commons Attribution 4.0 International")
  expect_identical(mebr:::.licence_canonical(not_read), not_read)
  # It passes the check, with the rewrite recorded in CLEAN.
  reset_log()
  out <- canonicalise_special_columns(md(named[1]), "Metadata", identifier = "DS")
  expect_identical(out$Licence, "CC-BY")
  recs <- Filter(function(r) identical(r$column, "Licence"), .transform_env$records[["DS"]])
  expect_identical(length(recs), 1L)
  expect_identical(recs[[1]]$original, named[1])
  res <- validate_licence(md(rep(named[1], 15)))
  expect_identical(nrow(res$flags), 0L)
  expect_identical(res$values, "CC-BY")
  expect_identical(mebr:::.licence_canonical(mebr:::.licence_canonical(named)),
                   rep("CC-BY", 4))
})

test_that("a pasted dash, minus sign, space or quote does not hide the licence", {
  # Copied from a web page or a word processor: a Unicode hyphen (U+2010), a
  # non-breaking hyphen (U+2011), an en dash, a minus sign, a non-breaking space,
  # and straight or curly quotes around the value.
  pasted <- c("CC‐BY 4.0", "CC‑BY", "CC–BY 4.0", "CC−BY",
              "CC-BY 4.0", "“CC-BY”", "'CC0'", "\"CC0 1.0\"",
              "‘C’")
  expect_identical(mebr:::.licence_canonical(pasted),
                   c(rep("CC-BY", 6), "CC0", "CC0", "C"))
  expect_true(all(mebr:::.licence_accepted(pasted)))
  # A condition still is one, whatever the dash.
  expect_identical(mebr:::.licence_canonical("CC‐BY‐NC"), "CC‐BY‐NC")
  expect_identical(mebr:::.licence_suggest("CC–BY–NC 4.0"), "C")
  # The CLEAN rewrite reads them too, with a record of what it read.
  reset_log()
  out <- canonicalise_special_columns(md(c("CC‐BY 4.0", "“CC0”")),
                                      "Metadata", identifier = "DS")
  expect_identical(out$Licence, c("CC-BY", "CC0"))
  recs <- Filter(function(r) identical(r$column, "Licence"), .transform_env$records[["DS"]])
  expect_identical(length(recs), 2L)
})

test_that("CLEAN rewrites the version forms in the LICENCE column, and logs it", {
  reset_log()
  df <- md(c("CC-BY 4.0", "CC0-1.0", "CC-BY", "CC-BY-SA"))
  out <- canonicalise_special_columns(df, "Metadata", identifier = "DS")
  expect_identical(out$Licence, c("CC-BY", "CC0", "CC-BY", "CC-BY-SA"))
  recs <- .transform_env$records[["DS"]]
  lic <- Filter(function(r) identical(r$column, "Licence"), recs)
  expect_identical(length(lic), 2L)
  expect_identical(vapply(lic, `[[`, character(1), "stage"),
                   rep("canonicalise_special", 2))
  expect_setequal(vapply(lic, `[[`, character(1), "original"), c("CC-BY 4.0", "CC0-1.0"))
  expect_match(lic[[1]]$note, "recorded without its version")
  # Scoped to the one column: the same text elsewhere is left alone.
  other <- data.frame(COMMENT = "CC-BY 4.0", stringsAsFactors = FALSE)
  expect_identical(canonicalise_special_columns(other, "Metadata", "DS")$COMMENT,
                   "CC-BY 4.0")
})


# ---- VALIDATE: one Critical per distinct value -----------------------------

test_that("CC-BY, CC0 and C pass, and nothing is reported", {
  res <- validate_licence(md(c("CC-BY", "CC0", "C")))
  expect_identical(nrow(res$flags), 0L)
  expect_length(res$detections, 0L)
  expect_setequal(res$values, c("CC-BY", "CC0", "C"))
})

test_that("each kind of other licence is one Critical, with the nearest suggested", {
  cases <- list(
    "CC-BY-SA" = "CC-BY", "CC-BY-ND" = "CC-BY", "CC BY-SA 4.0" = "CC-BY",
    "CC-BY-NC" = "C", "CC-BY-NC-ND" = "C", "CC-BY-NC-SA 4.0" = "C",
    "No" = "C", "after validation" = "C", "contact the authors" = "C",
    "access after validation by the authors" = "C", "Moratorium" = "C",
    "Public domain" = "CC0", "CCO" = "CC0",
    # A condition written straight against the version is still that condition:
    # non-commercial is never suggested an open licence.
    "CC BY-NC4.0" = "C", "CC-BY-NC4.0" = "C", "CC-BY-SA4.0" = "CC-BY",
    # Wording that lifts a restriction is not a restriction; an embargo in any
    # form of the word is one.
    "No restrictions" = "CC0", "Open, no restrictions" = "CC0",
    "without any conditions" = "CC0", "embargoed until 2027" = "C")
  for (v in names(cases)) {
    res <- validate_licence(md(rep(v, 3)))
    expect_identical(nrow(res$flags), 1L, info = v)
    expect_identical(res$flags$flag, "LICENCE_NOT_ACCEPTED", info = v)
    expect_identical(res$flags$severity, "CRITICAL", info = v)
    expect_identical(res$detections[[1]]$suggestion, cases[[v]], info = v)
    expect_identical(res$detections[[1]]$n_rows, 3L, info = v)
    expect_match(res$flags$description, sprintf("'%s' on 3 rows", v), fixed = TRUE,
                 info = v)
    # The card does not name the nearest of the three: the suggestion is made on the
    # Review tab only, and stays in the detection above.
    expect_false(grepl("nearest", res$flags$description), info = v)
    expect_identical(nrow(res$per_row), 3L, info = v)
  }
  # Nothing recognisable: still a Critical, with no suggestion.
  for (v in c("Yes", "Open access", "Blurred coordinates only", "No embargo")) {
    res <- validate_licence(md(v))
    expect_identical(nrow(res$flags), 1L, info = v)
    expect_true(is.na(res$detections[[1]]$suggestion), info = v)
    expect_false(grepl("nearest", res$flags$description), info = v)
  }
})

test_that("an empty licence is one Critical with no suggestion", {
  res <- validate_licence(md(c("CC-BY", NA, "", "  ")))
  expect_identical(nrow(res$flags), 1L)
  d <- res$detections[[1]]
  expect_true(d$blank)
  expect_identical(d$key, "(empty)")
  expect_identical(d$n_rows, 3L)
  expect_true(is.na(d$suggestion))
  expect_match(res$flags$description, "gives no licence on 3 rows", fixed = TRUE)
  # Why a licence is needed, where the three come from and where to ask (the
  # data use policy named), in the finding and in each row's note for the
  # workbook.
  why <- paste("Data cannot be submitted to MDB without a licence. Under the MDB",
               "data use policy, you can choose one of three: CC-BY, CC0 or C. If",
               "in doubt, contact the MDB team.")
  expect_identical(mebr:::.LICENCE_BLANK_WHY, why)
  expect_match(res$flags$description, why, fixed = TRUE)
  expect_true(all(grepl(why, res$per_row$detail, fixed = TRUE)))
  # A value that is given gets none of it: it is a choice, not an oversight.
  other <- validate_licence(md("No"))
  expect_false(grepl("data use policy", other$flags$description, fixed = TRUE))
  # A sheet without the column gives no licence on every row.
  no_col <- md(c("CC-BY", "CC-BY"))[, c("META_ID", "RAW_DATA_IDENTIFIER")]
  res2 <- validate_licence(no_col)
  expect_identical(nrow(res2$flags), 1L)
  expect_identical(res2$detections[[1]]$n_rows, 2L)
  expect_identical(res2$flags$column, "LICENCE")
})

test_that("two spellings of one value are one finding; two values are two", {
  res <- validate_licence(md(c("No", "no ", "NO", "CC-BY-SA", NA, "CC-BY")))
  expect_identical(nrow(res$flags), 3L)
  expect_identical(vapply(res$detections, `[[`, integer(1), "n_rows"), c(3L, 1L, 1L))
  expect_identical(vapply(res$detections, `[[`, character(1), "value"),
                   c("No", "CC-BY-SA", ""))
  # Each row of the review workbook names its own value.
  expect_identical(sort(res$per_row$row), c(1L, 2L, 3L, 4L, 5L))
})

test_that("the schema's LEVELS check stands aside, so a cell never carries two findings", {
  sch <- mebr:::.apply_schema_overrides(
    mebr:::parse_schema(system.file("extdata", "columns_v3.xlsx", package = "mebr")))
  r <- sch$rules$METADATA$LICENCE
  expect_identical(r$checked_by, "validate_licence")
  expect_setequal(r$values, c("CC-BY", "CC0", "C"))
  # The template itself still lists eight; only the code-side override narrows it.
  raw <- mebr:::parse_schema(system.file("extdata", "columns_v3.xlsx", package = "mebr"))
  expect_length(raw$rules$METADATA$LICENCE$values, 8L)

  one <- function(df) validate_schema(df, "Metadata", sch)
  bad <- one(data.frame(META_ID = 1:2, Licence = c("No", "CC-BY-NC"),
                        stringsAsFactors = FALSE))
  expect_false("Licence" %in% bad$flags$column)
  expect_false("Licence" %in% names(bad$details))
  # Empty on every row, or missing altogether: no empty-column finding either.
  empty <- one(data.frame(META_ID = 1:2, Licence = NA_character_))
  expect_false("Licence" %in% empty$all_na_cols)
  absent <- one(data.frame(META_ID = 1:2))
  expect_false("LICENCE" %in% absent$unmatched_schema)
  # And the app's "You submitted" lookup has nothing to show for it.
  st <- list(schema = sch, norm = list(DS = list(Metadata = data.frame(
    META_ID = 1, Licence = "No", stringsAsFactors = FALSE))))
  expect_null(mebr:::.levels_offenders_for(st, "DS"))
})

test_that("mdb_explain traces a licence to the licence check, empty included", {
  expect_null(mdb_explain("Metadata", "LICENCE", "CC-BY 4.0")$code)
  expect_null(mdb_explain("Metadata", "LICENCE", "C")$code)
  sa <- mdb_explain("Metadata", "LICENCE", "CC-BY-SA")
  expect_identical(sa$code, "LICENCE_NOT_ACCEPTED")
  expect_true(sa$blocks)
  expect_true(any(grepl("suggests CC-BY", sa$steps$detail, fixed = TRUE)))
  blank <- mdb_explain("Metadata", "LICENCE", "")
  expect_identical(blank$code, "LICENCE_NOT_ACCEPTED")
  expect_true(blank$blocks)
})

test_that("the flag sits in all three glossary maps and blocks", {
  g <- mebr:::.FLAG_GLOSSARY$LICENCE_NOT_ACCEPTED
  expect_identical(g$severity, "CRITICAL")
  # The three with the meanings the app's question gives.
  expect_match(g$description, paste(
    "MDB accepts three: CC-BY (open, with credit to the data creators), CC0 (open,",
    "no conditions) and C (controlled access: anyone who wants to use the data",
    "needs the MDB Committee's approval, and the Committee consults you on every",
    "request)."), fixed = TRUE)
  for (lic in names(mebr:::.LICENCE_MEANING))
    expect_match(g$description, sprintf("%s (%s)", lic, mebr:::.LICENCE_MEANING[[lic]]),
                 fixed = TRUE, info = lic)
  expect_false(grepl("BEXIS|DOI|authors", g$description))
  expect_match(mebr:::.FLAG_LOCATIONS[["LICENCE_NOT_ACCEPTED"]], "LICENCE")
  expect_true(nzchar(mebr:::.FLAG_EXAMPLES[["LICENCE_NOT_ACCEPTED"]]))
  expect_true(mdb_explain_flag("LICENCE_NOT_ACCEPTED")$blocks)
  # The levels finding no longer uses a licence as its example: the licence
  # column cannot raise it any more.
  expect_false(grepl("CC0|CC-Zero|licence",
                     paste(mebr:::.FLAG_GLOSSARY$SCHEMA_LEVELS_VIOLATION$suggestion,
                           mebr:::.FLAG_EXAMPLES[["SCHEMA_LEVELS_VIOLATION"]])))
})


# ---- the answer -------------------------------------------------------------

test_that("an answer writes the cells it was asked about, and logs it", {
  reset_log()
  st <- list(norm = list(DS = list(Metadata = md(c("No", "no", "CC-BY", NA, "CC-BY-SA")))))
  out <- mebr:::.apply_licence_answers(st, c("No" = "C", "(empty)" = "CC0"))
  expect_identical(out$norm$DS$Metadata$Licence, c("C", "C", "CC-BY", "CC0", "CC-BY-SA"))
  recs <- .transform_env$records[["DS"]]
  expect_identical(length(recs), 2L)
  expect_identical(unique(vapply(recs, `[[`, character(1), "stage")), "licence_answer")
  r1 <- recs[[1]]
  expect_identical(r1$canonical, "C")
  expect_identical(r1$n_affected, 2L)
  expect_match(r1$original, "No")
  expect_match(r1$note, "chosen by the submitter in the app")
  expect_match(recs[[2]]$original, "(empty)", fixed = TRUE)
})

test_that("an answer never overwrites an accepted licence, and creates a missing column", {
  st <- list(norm = list(DS = list(Metadata = md(c("CC-BY", "CC0")))))
  out <- mebr:::.apply_licence_answers(st, c("CC-BY" = "C", "(empty)" = "C"))
  expect_identical(out$norm$DS$Metadata$Licence, c("CC-BY", "CC0"))
  no_col <- md(c("x", "y"))[, c("META_ID", "RAW_DATA_IDENTIFIER")]
  st2 <- list(norm = list(DS = list(Metadata = no_col)))
  out2 <- mebr:::.apply_licence_answers(st2, c("(empty)" = "CC-BY"))
  expect_identical(out2$norm$DS$Metadata$LICENCE, c("CC-BY", "CC-BY"))
  # An answer that is not one of the three writes nothing.
  st3 <- list(norm = list(DS = list(Metadata = md("No"))))
  expect_identical(mebr:::.apply_licence_answers(st3, c("No" = "CC-BY-SA"))$
                     norm$DS$Metadata$Licence, "No")
})

test_that("mdb_config takes licence_answers, refuses a fourth licence, and resumes a re-check", {
  dir <- withr::local_tempdir(); out <- withr::local_tempdir()
  file.copy(test_path("fixtures", "ExamplePass.xlsx"), file.path(dir, "ExamplePass.xlsx"))
  cfg <- mdb_config(dir, out, licence_answers = c("No" = "c", "(empty)" = "CC-BY 4.0"))
  expect_identical(cfg$licence_answers, c("No" = "C", "(empty)" = "CC-BY"))
  expect_error(mdb_config(dir, out, licence_answers = c("No" = "CC-BY-SA")),
               "CC-BY, CC0 or C")
  expect_error(mdb_config(dir, out, licence_answers = "C"), "named")
  # Applied after clean: a re-check resumes across it, a build does not.
  base <- mdb_config(dir, out, validate_only = TRUE)
  before <- mebr:::.mdb_resume_inputs(base)
  changed <- mdb_config(dir, out, validate_only = TRUE, licence_answers = c("No" = "C"))
  expect_true(mebr:::.mdb_check_clean_inputs(before, changed))
  expect_error(mebr:::.mdb_check_run_inputs(before, changed),
               class = "mebr_cannot_resume")
})


# ---- through the pipeline ---------------------------------------------------

test_that("a version form passes a real check, with the rewrite in the log", {
  skip_on_cran()
  st <- check(with_licence("CC-BY 4.0", withr::local_tempdir()))
  expect_equal(unname(st$verdicts), "PASS")
  expect_length(st$licence_detections, 0L)
  expect_identical(st$licence_values$ExamplePass, "CC-BY")
  tr <- get_transformations("ExamplePass")
  hit <- tr[tr$column == "Licence" & tr$stage == "canonicalise_special", , drop = FALSE]
  expect_identical(nrow(hit), 1L)
  expect_identical(hit$original, "CC-BY 4.0")
  expect_identical(hit$canonical, "CC-BY")
})

test_that("another licence fails with one finding, and the answer clears it", {
  skip_on_cran()
  dir <- with_licence("CC-BY-NC", withr::local_tempdir())
  st <- check(dir)
  expect_equal(unname(st$verdicts), "FAIL")
  et <- flag_table(st)
  crit <- et[et$Severity == "Critical", , drop = FALSE]
  # One finding, the licence check's own; no levels finding beside it.
  expect_identical(crit$Flag, "LICENCE_NOT_ACCEPTED")
  expect_false(any(et$Column %in% c("Licence", "LICENCE") &
                     et$Flag != "LICENCE_NOT_ACCEPTED"))
  expect_match(crit$Issue, "'CC-BY-NC' on 1 row", fixed = TRUE)
  q <- st$licence_detections$ExamplePass
  expect_length(q, 1L)
  expect_identical(q[[1]]$suggestion, "C")

  st2 <- check(dir, licence_answers = stats::setNames("C", q[[1]]$key))
  expect_equal(unname(st2$verdicts), "PASS")
  expect_length(st2$licence_detections, 0L)
  expect_identical(st2$licence_values$ExamplePass, "C")
  tr <- get_transformations("ExamplePass")
  expect_true(any(tr$stage == "licence_answer" & tr$canonical == "C"))
  # The re-check resumes from the end-of-clean state, as the app's does.
  st3 <- suppressWarnings(suppressMessages(run_revalidate(st$state_after_clean,
    mdb_config(dir, withr::local_tempdir(), validate_only = TRUE,
               reference_year = 2026L, licence_answers = c("CC-BY-NC" = "CC-BY")))))
  expect_equal(unname(st3$verdicts), "PASS")
})

test_that("an empty licence fails with no suggestion, and \"(empty)\" answers it", {
  skip_on_cran()
  dir <- with_licence("", withr::local_tempdir())
  st <- check(dir)
  expect_equal(unname(st$verdicts), "FAIL")
  et <- flag_table(st)
  expect_identical(et$Flag[et$Severity == "Critical"], "LICENCE_NOT_ACCEPTED")
  # The findings file and the PDF say why a licence is needed.
  issue <- et$Issue[et$Severity == "Critical"]
  expect_match(issue, mebr:::.LICENCE_BLANK_WHY, fixed = TRUE)
  expect_match(issue, "Under the MDB data use policy, you can choose one of three", fixed = TRUE)
  expect_false("SCHEMA_EMPTY_COLUMN" %in% et$Flag[et$Column %in% c("Licence", "LICENCE")])
  q <- st$licence_detections$ExamplePass[[1]]
  expect_true(q$blank)
  expect_true(is.na(q$suggestion))
  st2 <- check(dir, licence_answers = c("(empty)" = "CC0"))
  expect_equal(unname(st2$verdicts), "PASS")
})


# ---- the PDF says what C means ----------------------------------------------

test_that("the PDF's next steps carry the C note", {
  skip_on_cran()
  skip_if_not(isTRUE(rmarkdown::pandoc_available()) &&
                (nzchar(Sys.which("xelatex")) || nzchar(Sys.which("tectonic"))),
              "no LaTeX engine available")
  dir <- with_licence("C", withr::local_tempdir())
  out <- withr::local_tempdir()
  pdf_doc <- rmarkdown::pdf_document
  testthat::local_mocked_bindings(
    pdf_document = function(...) { a <- list(...); a$keep_tex <- TRUE; do.call(pdf_doc, a) },
    .package = "rmarkdown")
  st <- suppressWarnings(suppressMessages(
    run_pipeline(mdb_config(dir, out, reference_year = 2026L))))
  expect_equal(unname(st$verdicts), "PASS")
  tex <- list.files(out, "-report[.]tex$", recursive = TRUE, full.names = TRUE)
  expect_length(tex, 1L)
  tex <- paste(readLines(tex[[1]], warn = FALSE), collapse = " ")
  expect_match(tex, paste(
    "\\textbf{Licence C.} Your data is licensed C (controlled access): anyone who",
    "wants to use it needs the MDB Committee's approval, and the Committee",
    "consults you on every request. It gets no DOI."), fixed = TRUE)
  expect_false(grepl("kept in the MDB database only", tex, fixed = TRUE))
})

test_that("the C note says what controlled access means, and that C gets no DOI", {
  # The texts word for word.
  expect_identical(mebr:::.licence_c_note("C"), paste(
    "Your data is licensed C (controlled access): anyone who wants to use it",
    "needs the MDB Committee's approval, and the Committee consults you on every",
    "request. It gets no DOI."))
  expect_identical(mebr:::.licence_c_note(c("CC-BY", "C")), paste(
    "Part of your data is licensed C (controlled access): anyone who wants to",
    "use that part needs the MDB Committee's approval, and the Committee consults",
    "you on every request. That part gets no DOI."))
  # The archive sentence follows unchanged.
  expect_identical(mebr:::.licence_c_note("C", archive = TRUE), paste(
    mebr:::.licence_c_note("C"), "The submission package contains the encrypted",
    "archive (the file ending in -BEXIS.zip). This file can still be sent to the",
    "MDB for further processing, regardless of the licence."))
  expect_null(mebr:::.licence_c_note(c("CC-BY", "CC0")))
  # The three options, as the app's question and the glossary give them.
  expect_identical(mebr:::.LICENCE_MEANING, c(
    "CC-BY" = "open, with credit to the data creators",
    "CC0"   = "open, no conditions",
    "C"     = paste("controlled access: anyone who wants to use the data needs the",
                    "MDB Committee's approval, and the Committee consults you on",
                    "every request")))
})


