# What this file tests: an ORCID written with spaces, dots or missing hyphens
# (or with hyphens and stray spaces) is written XXXX-XXXX-XXXX-XXXX in the
# submission package when its check character is right, and that is the Adjusted
# finding SCHEMA_ORCID_ADJUSTED (one for each sheet and column, with the rows,
# no question and no verdict change). Every other value that is not in the form
# keeps the Major SCHEMA_ORCID_INVALID. The words of every text the submitter
# sees are pinned here. Sections: 1 the check character, 2 which values are
# written, 3 the schema check after the rewrite, 4 the glossary, 5 the
# transformation record, 6 the report entry, 7 the rows and the Your file line,
# 8 the Findings card, 9 a check run end to end on a real file path, 10 a build
# end to end.

skip_if_not_installed("shiny")

nor_code <- "SCHEMA_ORCID_ADJUSTED"
nor_means <- paste("We fixed the formatting of an ORCID that was written with spaces, dots or",
                   "missing hyphens, so it reads XXXX-XXXX-XXXX-XXXX.")
nor_fix <- "Nothing to do; you can write ORCIDs with hyphens in your file next time."
nor_example <- paste("An ORCID written as 0000 0002 1825 0097 becomes 0000-0002-1825-0097 in your",
                     "submission package.")
nor_invalid_example <- paste("An ORCID with a digit missing, such as 0000-0002-1825-009; please",
                             "check it on orcid.org.")
nor_ok <- "0000-0002-1825-0097"          # the example ORCID publishes (check character 7)
nor_dash <- paste0("[", intToUtf8(c(0x2013, 0x2014)), "]")
# Characters that are hard to see in a source file, made from their code points.
nor_nbsp <- intToUtf8(0xA0)          # no-break space
nor_nnbsp <- intToUtf8(0x202F)       # narrow no-break space
nor_endash <- intToUtf8(0x2013)      # en dash

nor_html <- function(x) paste(as.character(shiny::tagList(x)), collapse = " ")
nor_text <- function(x) gsub("<[^>]+>", "", nor_html(x))
nor_reset_log <- function(env = parent.frame()) {
  tenv <- mebr:::.transform_env
  old <- tenv$records
  tenv$records <- list()
  withr::defer(tenv$records <- old, envir = env)
}
nor_schema <- function() {
  mebr:::.apply_schema_overrides(mebr:::parse_schema(
    system.file("extdata", "columns_v3.xlsx", package = "mebr")))
}
nor_empty_report <- function() {
  empty <- list(MISSING = character(0), ERRORS = list())
  list(METADATA = list(Critical = empty, Major = empty, Minor = empty),
       PEOPLE = list(Critical = empty, Major = empty, Minor = empty))
}
nor_people <- function(orcid) data.frame(Firstname = paste0("P", seq_along(orcid)), OrcID = orcid,
                                         stringsAsFactors = FALSE)
# A People sheet through the clean step, as a dataset "D".
nor_clean <- function(orcid, id = "D") {
  suppressMessages(mebr:::normalise_orcid_batch(list(D = list(People = nor_people(orcid))), nor_schema()))
}

# =============================================================================
# 1. The check character
# =============================================================================

test_that("the check character is ISO 7064 Mod 11-2, a digit or X for 10", {
  cc <- mebr:::.orcid_check_char
  expect_identical(cc("000000021825009"), "7")                  # 0000-0002-1825-0097
  expect_identical(cc("000000012345678"), "9")                  # 0000-0001-2345-6789
  expect_identical(cc("000000021694233"), "X")                  # 0000-0002-1694-233X
  expect_identical(cc(c("000000021825009", "000000021694233", "000000012345678")), c("7", "X", "9"))
  # The check character is the one that makes the whole number right: no other digit does.
  expect_false(cc("000000021825009") %in% setdiff(as.character(0:9), "7"))
  # Worked by hand for 0000-0002-1825-009: total 0, then (total + d) * 2 for each digit.
  total <- 0
  for (d in as.integer(strsplit("000000021825009", "")[[1]])) total <- (total + d) * 2
  expect_identical((12 - total %% 11) %% 11, 7)
})

# =============================================================================
# 2. Which values are written
# =============================================================================

test_that("spaces, no separator, dots, hyphens in the wrong places, a no-break space and a lower-case x are written with hyphens", {
  h <- mebr:::.orcid_hyphenated
  expect_identical(h("0000 0002 1825 0097"), nor_ok)
  expect_identical(h("0000000218250097"), nor_ok)
  expect_identical(h("0000.0002.1825.0097"), nor_ok)
  expect_identical(h(paste0("0000", nor_nbsp, "0002", nor_nbsp, "1825", nor_nbsp, "0097")), nor_ok)    # no-break spaces
  expect_identical(h(paste0("0000", nor_nnbsp, "0002", nor_nnbsp, "1825", nor_nnbsp, "0097")), nor_ok) # narrow no-break spaces
  expect_identical(h("0000\t0002 1825  0097"), nor_ok)                            # a tab, a double space
  expect_identical(h("  0000 0002 1825 0097  "), nor_ok)                          # spaces at the ends
  expect_identical(h("0000 0001 2345 6789"), "0000-0001-2345-6789")
  # An X, in either case, written with an upper-case X.
  expect_identical(h(c("0000 0002 1694 233x", "0000 0002 1694 233X", "000000021694233x")),
                   rep("0000-0002-1694-233X", 3))
  # Vectorised, with the values the rule does not apply to as NA.
  expect_identical(h(c("0000 0002 1825 0097", NA, "", "0000 0002 1825 0098")),
                   c(nor_ok, NA, NA, NA))
})

test_that("hyphens with stray spaces, as some files have them, are written too", {
  h <- mebr:::.orcid_hyphenated
  # The two shapes with stray spaces: a space before a hyphen, and a space after
  # one.
  expect_identical(h("0000 -0002 -1825 -0097"), nor_ok)
  expect_identical(h("0000-0002- 1825-0097"), nor_ok)
  expect_identical(h("0000 - 0002 - 1825 - 0097"), nor_ok)
  expect_identical(h("0000-0002 1825 0097"), nor_ok)                  # a hyphen left in with spaces
  expect_identical(h("0000--0002-1825-0097"), nor_ok)                 # a doubled hyphen
  expect_identical(h("-0000000218250097-"), nor_ok)                   # hyphens at the ends
  expect_identical(h("0000 -0002 -1694 -233x"), "0000-0002-1694-233X")
  expect_identical(h("0000-0002-1694-233x"), "0000-0002-1694-233X")   # in the form but for the x
  # A hyphenated ORCID with a no-break space at an end, which the schema check does not trim.
  expect_identical(h(paste0(nor_ok, nor_nbsp)), nor_ok)
  expect_identical(h(paste0(nor_nbsp, nor_ok)), nor_ok)
  expect_identical(h(paste0(nor_ok, nor_nbsp, nor_nbsp)), nor_ok)
  # Hyphens are the ASCII hyphen-minus only: any other dash is not read.
  expect_true(is.na(h(paste0("0000", nor_endash, "0002", nor_endash, "1825", nor_endash, "0097"))))
  expect_true(is.na(h(paste0("0000 ", nor_endash, "0002 ", nor_endash, "1825 ", nor_endash, "0097"))))
  expect_true(is.na(h(paste0("0000-0002-1825", nor_endash, "0097"))))          # one en dash among hyphens
  expect_true(is.na(h(paste0("0000", intToUtf8(0x2212), "0002", intToUtf8(0x2212), "1825",
                             intToUtf8(0x2212), "0097"))))                     # the minus sign
  # A hyphenated value with a wrong check character is not written.
  expect_true(is.na(h("0000-0002-1825-0098")))
  expect_true(is.na(h("0000 -0002 -1825 -0098")))
  expect_true(is.na(h(paste0("0000-0002-1825-0098", nor_nbsp))))
})

test_that("a value that is already in the form, or that cannot be read, is left alone", {
  h <- mebr:::.orcid_hyphenated
  none <- c(
    nor_ok,                                          # already in the form
    " 0000-0002-1825-0097 ",                         # in the form, with spaces at the ends (the
                                                     # schema check trims them, and so does the clean)
    "0000-0002-1694-233X",
    "0000 0002 1825 0098",                           # a wrong check character
    "0000-0002-1825-0098",                           # ... also with the hyphens
    "0000 -0002 -1825 -0098",                        # ... also with stray spaces
    "0000 0002 1694 2330",                           # the X written as 0
    "000000021825009",                               # 15 digits
    "00000002182500977",                             # 17 digits
    "0000-0002-1825-009",                            # 15 digits with hyphens
    "0000 0002 18a5 0097",                           # a letter among the digits
    "ORCID 0000 0002 1825 0097",                     # words with it
    "0000-0002-1825-0097x",                          # a character too many
    paste0("0000", nor_endash, "0002", nor_endash, "1825", nor_endash, "0097"),   # en dashes
    "https://orcid.org/0000-0002-1825-0097",         # a URL prefix passes as it did, untouched
    "https://orcid.org/0000 0002 1825 0097",
    paste0("https://orcid.org/0000-0002-1825-0097", nor_nbsp),
    "orcid.org/0000000218250097")
  expect_identical(h(none), rep(NA_character_, length(none)))
})

test_that("the step writes the cells, records the rewrite once for the column, and leaves the rest", {
  nor_reset_log()
  vals <- c("0000 0002 1825 0097", nor_ok, "0000 0002 1825 0098", "000000021694233X",
            NA, "https://orcid.org/0000-0002-1825-0097", "0000 0001 2345 6789")
  out <- nor_clean(vals)$D$People$OrcID
  expect_identical(out, c(nor_ok, nor_ok, "0000 0002 1825 0098", "0000-0002-1694-233X", NA,
                          "https://orcid.org/0000-0002-1825-0097", "0000-0001-2345-6789"))
  tx <- mebr:::get_transformations("D")
  expect_identical(nrow(tx), 1L)
  expect_identical(c(tx$stage, tx$kind, tx$sheet, tx$column), c("orcid_adjusted", "coerce_value", "People", "OrcID"))
  expect_identical(tx$n_affected, 3L)
  expect_identical(tx$sample, "1;4;7")
  # No ORCID in the record: the log is written out and printed, and holds no contact detail.
  expect_true(is.na(tx$original) && is.na(tx$canonical))
  expect_false(grepl("[0-9]{4}", paste(tx$original, tx$canonical, tx$sample, tx$note)))
  expect_identical(tx$note, nor_means)
  # Nothing to write: no record, and the sheet is what it was.
  nor_reset_log()
  same <- c(nor_ok, "0000 0002 1825 0098", NA)
  expect_identical(nor_clean(same)$D$People$OrcID, same)
  expect_identical(nrow(mebr:::get_transformations("D")), 0L)
})

test_that("a column that is not typed ORCID, a sheet without one, and a number are left alone", {
  nor_reset_log()
  d <- list(D = list(Metadata = data.frame(meta_id = 1, Raw_data_identifier = "R1", Latitude = 51.2,
                                           Longitude = 4.4, Country_code = "BE", OrcID = "0000 0002 1825 0097",
                                           stringsAsFactors = FALSE),
                     People = data.frame(Firstname = "A", Comment = "0000 0002 1825 0097", stringsAsFactors = FALSE)))
  expect_identical(suppressMessages(mebr:::normalise_orcid_batch(d, nor_schema())), d)
  num <- list(D = list(People = data.frame(OrcID = 218250097, stringsAsFactors = FALSE)))
  expect_identical(suppressMessages(mebr:::normalise_orcid_batch(num, nor_schema())), num)
  expect_identical(suppressMessages(mebr:::normalise_orcid_batch(list(), nor_schema())), list())
  expect_identical(nrow(mebr:::get_transformations("D")), 0L)
})

# =============================================================================
# 3. The schema check, after the rewrite
# =============================================================================

test_that("the written ORCIDs pass the check, and every other value keeps SCHEMA_ORCID_INVALID", {
  nor_reset_log()
  sch <- nor_schema()
  vals <- c("0000 0002 1825 0097",                       # written
            "0000 0002 1825 0098",                       # a wrong check character
            "000000021825009",                           # 15 digits
            "abc",                                       # letters
            "https://orcid.org/0000-0002-1825-0097",     # a URL prefix passes, as it did
            nor_ok)
  p <- nor_people(vals)
  before <- mebr:::validate_schema(p, "People", sch)
  expect_identical(before$details$OrcID$OrcID, vals[1:4])
  now <- suppressMessages(mebr:::normalise_orcid_batch(list(D = list(People = p)), sch))$D$People
  after <- mebr:::validate_schema(now, "People", sch)
  fl <- after$flags[after$flags$flag == "schema_orcid", , drop = FALSE]
  expect_identical(nrow(fl), 1L)
  expect_identical(fl$severity, "MAJOR")
  expect_identical(after$details$OrcID$OrcID, vals[2:4])        # the first no longer, the rest as sent
  # Only the written value is not a violation any longer; nothing else about the sheet moved.
  expect_identical(setdiff(before$flags$flag, "schema_orcid"), setdiff(after$flags$flag, "schema_orcid"))
  # All written: no ORCID finding at all.
  ok <- suppressMessages(mebr:::normalise_orcid_batch(list(D = list(People = nor_people(c(vals[1], nor_ok)))), sch))$D$People
  expect_false("schema_orcid" %in% mebr:::validate_schema(ok, "People", sch)$flags$flag)
})

test_that("hyphens with stray spaces and a no-break space at an end were invalid and are written; a wrong check character and an en dash stay invalid", {
  nor_reset_log()
  sch <- nor_schema()
  vals <- c("0000 -0002 -1825 -0097",                    # written: hyphens with stray spaces
            "0000-0002- 1825-0097",
            paste0(nor_ok, nor_nbsp),                    # written: a no-break space the check does not trim
            "0000 -0002 -1825 -0098",                    # stays invalid: a wrong check character
            paste0("0000", nor_endash, "0002", nor_endash, "1825", nor_endash, "0097"),   # stays invalid
            "0000 -0002 -1825 -009",                     # stays invalid: 15 digits
            "https://orcid.org/0000-0002-1825-0097",     # passes, untouched
            nor_ok,                                      # passes, untouched
            " 0000-0002-1825-0097 ")                     # passes (the check trims it), untouched
  p <- nor_people(vals)
  before <- mebr:::validate_schema(p, "People", sch)
  expect_identical(before$details$OrcID$OrcID, vals[1:6])           # all six were invalid
  now <- suppressMessages(mebr:::normalise_orcid_batch(list(D = list(People = p)), sch))$D$People
  expect_identical(now$OrcID, c(rep(nor_ok, 3), vals[4:9]))
  after <- mebr:::validate_schema(now, "People", sch)
  expect_identical(after$details$OrcID$OrcID, vals[4:6])
  expect_identical(sum(after$flags$flag == "schema_orcid"), 1L)
  # Three rewritten, recorded once for the column with the count and the rows.
  tx <- mebr:::get_transformations("D")
  expect_identical(c(tx$n_affected, tx$sample), c(3L, "1;2;3"))
  # A hyphenated value with a wrong check character that is in the form passes the check, as
  # it always did (the check reads the pattern, not the check character), and is not touched.
  w <- nor_people("0000-0002-1825-0098")
  expect_identical(suppressMessages(mebr:::normalise_orcid_batch(list(D = list(People = w)), sch))$D$People, w)
  expect_false("schema_orcid" %in% mebr:::validate_schema(w, "People", sch)$flags$flag)
})

test_that("mdb_explain follows the value through the rewrite", {
  sch <- nor_schema()
  x <- mebr::mdb_explain("People", "ORCID", "0000 0002 1825 0097", sch)
  expect_null(x$code)
  expect_false(x$blocks)
  rw <- x$steps[x$steps$what == paste("0000 0002 1825 0097 becomes", nor_ok), , drop = FALSE]
  expect_identical(nrow(rw), 1L)
  expect_identical(rw$detail, nor_means)
  expect_identical(x$steps$what[x$steps$stage == "validate"], "accepted")
  # A wrong check character is a finding still.
  y <- mebr::mdb_explain("People", "ORCID", "0000 0002 1825 0098", sch)
  expect_identical(y$code, "SCHEMA_ORCID_INVALID")
  expect_identical(y$severity, "MAJOR")
  expect_false(any(grepl("becomes", y$steps$what)))
})

# =============================================================================
# 4. The glossary
# =============================================================================

test_that("the code is in the glossary as Adjusted, with the approved words", {
  g <- mebr:::.FLAG_GLOSSARY[[nor_code]]
  expect_identical(g$severity, "ADJUSTED")
  expect_identical(g$description, nor_means)
  expect_identical(g$suggestion, nor_fix)
  expect_identical(mebr:::.FLAG_EXAMPLES[[nor_code]], nor_example)
  expect_identical(mebr:::.FLAG_LOCATIONS[[nor_code]], "People sheet: ORCID")
  expect_identical(mebr:::.glossary_description(nor_code), nor_means)
  expect_identical(mebr:::.glossary_suggestion(nor_code, "Adjusted"), nor_fix)
  expect_identical(mebr:::.glossary_example(nor_code), nor_example)
  d <- mebr::mdb_flag_glossary()
  row <- d[d[["Flag code"]] == nor_code, , drop = FALSE]
  expect_identical(nrow(row), 1L)
  expect_identical(c(row[["Severity"]], row[["What it means"]], row[["How to fix"]], row[["Example"]],
                     row[["Where it appears"]]),
                   c("ADJUSTED", nor_means, nor_fix, nor_example, "People sheet: ORCID"))
  ef <- mebr::mdb_explain_flag(nor_code)
  expect_identical(c(ef$description, ef$suggestion, unname(ef$example), ef$where),
                   c(nor_means, nor_fix, nor_example, "People sheet: ORCID"))
  expect_false(ef$blocks)
  expect_false(any(grepl(nor_dash, c(g$description, g$suggestion, nor_example))))
})

test_that("it is a correction like the others, and the invalid ORCID has its new example", {
  expect_true(nor_code %in% mebr:::.FLAG_ADVISORY_KINDS)
  expect_identical(mebr:::flag_kind(c(nor_code, "SCHEMA_ORCID_INVALID")), c("advisory", "issue"))
  for (code in mebr:::.FLAG_ADVISORY_KINDS)
    expect_identical(mebr:::.FLAG_GLOSSARY[[code]]$severity, "ADJUSTED", info = code)
  expect_length(setdiff(names(mebr:::.FLAG_GLOSSARY), names(mebr:::.FLAG_EXAMPLES)), 0L)
  expect_length(setdiff(names(mebr:::.FLAG_GLOSSARY), names(mebr:::.FLAG_LOCATIONS)), 0L)
  # SCHEMA_ORCID_INVALID stays Major, with the description, suggestion, example
  # and location below.
  g <- mebr:::.FLAG_GLOSSARY[["SCHEMA_ORCID_INVALID"]]
  expect_identical(g$severity, "MAJOR")
  expect_identical(g$description, "This cell should hold an ORCID, but the value is not in the expected form.")
  expect_identical(g$suggestion, paste("An ORCID must look like XXXX-XXXX-XXXX-XXXX (four groups of four",
                                       "characters, separated by hyphens)."))
  expect_identical(mebr:::.FLAG_EXAMPLES[["SCHEMA_ORCID_INVALID"]], nor_invalid_example)
  expect_identical(mebr:::.glossary_example("SCHEMA_ORCID_INVALID"), nor_invalid_example)
  expect_identical(mebr:::.FLAG_LOCATIONS[["SCHEMA_ORCID_INVALID"]], "People sheet: ORCID")
  # The example's ORCID is one that cannot be written: a group is a digit short.
  expect_false(grepl(mebr:::.ORCID_PATTERN, "0000-0002-1825-009"))
  expect_true(is.na(mebr:::.orcid_hyphenated("0000-0002-1825-009")))
})

# =============================================================================
# 5. The transformation record
# =============================================================================

test_that("the stage is in the closed vocabulary, and the step has its own name", {
  expect_true("orcid_adjusted" %in% mebr:::.STAGE_VOCABULARY)
  expect_identical(mebr:::.ORCID_STAGE_ADJUSTED, "orcid_adjusted")
  # The stage's plain-language label, which the review workbook's
  # Transformations tab and the PDF show.
  expect_identical(mebr:::plain_stage_label("orcid_adjusted"), "Fixed the ORCID formatting (hyphens and spaces)")
})

# =============================================================================
# 6. The entry in the report
# =============================================================================

nor_route <- function(orcid, report = nor_empty_report(), id = "D") {
  nor_clean(orcid, id)
  mebr:::.route_orcid_adjustments(report, id)
}

test_that("one Adjusted entry on the People sheet, the general line and then the count", {
  nor_reset_log()
  rep <- nor_route(c("0000 0002 1825 0097", "0000 0001 2345 6789", nor_ok, "0000 0002 1825 0098",
                     "0000.0002.1694.233X"))
  e <- rep$PEOPLE$Adjusted$ERRORS
  expect_identical(names(e), nor_code)
  expect_identical(e[[nor_code]]$reference, "adjusted")
  er <- e[[nor_code]]$errors
  expect_identical(er$row, c(1L, 2L, 5L))
  expect_identical(unique(er$column), "OrcID")
  expect_true(all(is.na(er$value)))                              # no ORCID in the report
  expect_identical(unique(er$description), paste0(nor_means, "\nWe fixed the formatting of 3 ORCIDs."))
  expect_identical(unique(er$suggestion), nor_fix)
  # Nothing else was added, and no other sheet.
  expect_null(rep$METADATA$Adjusted)
})

test_that("the count line reads '1 ORCID' for one and has a thousands separator", {
  expect_identical(mebr:::.orcid_adjusted_line(1L), "We fixed the formatting of 1 ORCID.")
  expect_identical(mebr:::.orcid_adjusted_line(2L), "We fixed the formatting of 2 ORCIDs.")
  expect_identical(mebr:::.orcid_adjusted_line(5L), "We fixed the formatting of 5 ORCIDs.")
  expect_identical(mebr:::.orcid_adjusted_line(1204L), "We fixed the formatting of 1,204 ORCIDs.")
  expect_identical(mebr:::.orcid_adjusted_line(1000000L), "We fixed the formatting of 1,000,000 ORCIDs.")
  # The count is the records' (every ORCID written), not the five rows a record lists.
  nor_reset_log()
  mebr:::record_transformation("D", stage = "orcid_adjusted", kind = "coerce_value", sheet = "People",
                               column = "OrcID", n_affected = 1204L, sample = "1;2;3;4;5 (+1199 more)",
                               note = nor_means)
  rep <- mebr:::.route_orcid_adjustments(nor_empty_report(), "D")
  er <- rep$PEOPLE$Adjusted$ERRORS[[nor_code]]$errors
  expect_identical(er$row, 1:5)
  expect_identical(unique(er$description), paste0(nor_means, "\nWe fixed the formatting of 1,204 ORCIDs."))
  nor_reset_log()
  one <- nor_route("0000 0002 1825 0097")
  expect_identical(one$PEOPLE$Adjusted$ERRORS[[nor_code]]$errors$description,
                   paste0(nor_means, "\nWe fixed the formatting of 1 ORCID."))
})

test_that("nothing is routed without a record, routing again replaces the entry, and the verdict does not move", {
  nor_reset_log()
  clean <- nor_empty_report()
  expect_identical(mebr:::.route_orcid_adjustments(clean, "D"), clean)
  expect_identical(nor_route(c(nor_ok, "0000 0002 1825 0098")), clean)
  rep <- nor_route("0000 0002 1825 0097")
  again <- mebr:::.route_orcid_adjustments(rep, "D")
  expect_identical(names(again$PEOPLE$Adjusted$ERRORS), nor_code)
  expect_false(mebr:::bexis_eval(clean))
  expect_identical(mebr:::bexis_eval(rep), mebr:::bexis_eval(clean))
  crit <- clean
  crit$METADATA$Critical$ERRORS[["LICENCE_NOT_ACCEPTED"]] <-
    list(errors = data.frame(row = 1L, stringsAsFactors = FALSE), reference = "x")
  expect_true(mebr:::bexis_eval(mebr:::.route_orcid_adjustments(crit, "D")))
})

test_that("in the error table it is an automatic correction with the approved lines", {
  nor_reset_log()
  rep <- nor_route(c("0000 0002 1825 0097", "0000 0001 2345 6789"))
  for (after in c(FALSE, TRUE)) {                 # a check (_FLAGS.csv) and a build (PDF, workbook)
    et <- mebr:::build_error_table(rep, after_build = after)
    expect_identical(nrow(et), 1L)
    expect_identical(c(et$Sheet, et$Severity, et$Kind, et$Flag, et$Column),
                     c("PEOPLE", "Adjusted", "advisory", nor_code, "OrcID"))
    expect_identical(et$Issue, paste0(nor_means, "\nWe fixed the formatting of 2 ORCIDs.\nFix: ", nor_fix))
    # The PDF's cell is short, so the cut leaves it whole.
    expect_identical(mebr:::.pdf_cut_issue(et$Issue, et$Flag), et$Issue)
  }
})

# =============================================================================
# 7. The rows, and the Your file line
# =============================================================================

test_that("every row written has a record, with the approved line", {
  nor_reset_log()
  sent <- data.frame(Firstname = c("A", "B", "C", "D", "E"),
                     OrcID = c("0000 0001 2345 6789", nor_ok, "0000 0002 1825 0098", NA,
                               paste0("0000", nor_nbsp, "0002", nor_nbsp, "1694", nor_nbsp, "233x")),
                     stringsAsFactors = FALSE)
  now <- suppressMessages(mebr:::normalise_orcid_batch(list(D = list(People = sent)), nor_schema()))
  res <- mebr:::.orcid_adjusted_results(list(D = list(People = sent)), now)
  pr <- res$D$per_row
  expect_identical(names(pr), c("sheet", "row", "column", "flag_code", "severity", "detail", "rdi"))
  expect_identical(pr$row, c(1L, 5L))
  expect_true(all(pr$sheet == "People" & pr$column == "OrcID" & pr$severity == "ADJUSTED" &
                    pr$flag_code == nor_code))
  expect_identical(pr$detail, c("We changed 0000 0001 2345 6789 to 0000-0001-2345-6789.",
                                paste0("We changed 0000", nor_nbsp, "0002", nor_nbsp, "1694", nor_nbsp,
                                       "233x to 0000-0002-1694-233X.")))
  expect_true(all(is.na(pr$rdi)))                          # the People sheet has no identifier
  expect_identical(nrow(res$D$flags), 0L)                  # the finding comes from the record
  # No dataset with no rows, and no rows where the sheet changed length in between.
  expect_length(mebr:::.orcid_adjusted_results(list(D = list(People = sent)),
                                               list(D = list(People = sent))), 0L)
  expect_length(mebr:::.orcid_adjusted_results(list(D = list(People = sent[1:3, ])), now), 0L)
  expect_length(mebr:::.orcid_adjusted_results(list(), list()), 0L)
})

test_that("they merge into the check's results, and the workbook marks the cell but tints nothing", {
  nor_reset_log()
  sent <- nor_people(c("0000 0001 2345 6789", nor_ok))
  now <- suppressMessages(mebr:::normalise_orcid_batch(list(D = list(People = sent)), nor_schema()))
  res <- mebr:::.orcid_adjusted_results(list(D = list(People = sent)), now)
  merged <- mebr:::merge_sh_into_sl(list(), res)
  pr <- mebr:::gather_per_row_issues("D", sl_results = merged, norm_orig = list(D = list(People = sent)))
  expect_identical(sum(pr$flag_code == nor_code), 1L)
  aug <- mebr:::.augment_sheet_with_flags(sent, "People", pr)
  expect_identical(aug[["_MAX_SEVERITY_"]], c("", ""))
  expect_match(aug[["_FLAGS_"]][1], paste0(nor_code, " [OrcID]"), fixed = TRUE)
  # The workbook keeps the value as sent: the sheet it writes is the submitted one.
  expect_identical(sent$OrcID[1], "0000 0001 2345 6789")
})

test_that("the Your file tab shows the record's line as it is", {
  nor_reset_log()
  sent <- nor_people(c("0000 0001 2345 6789", nor_ok))
  k <- mebr:::.yfl_context(list(schema = nor_schema()), "D", "People", mebr:::.yf_chr(sent), sent)
  line <- function(detail, row = 1L)
    mebr:::.yf_lines(data.frame(flag_code = nor_code, severity = "ADJUSTED", column = "OrcID", row = row,
                                detail = detail, stringsAsFactors = FALSE), k)
  expect_true(nor_code %in% mebr:::.YFL_AS_RECORDED)
  expect_identical(line("We changed 0000 0001 2345 6789 to 0000-0001-2345-6789."),
                   "We changed 0000 0001 2345 6789 to 0000-0001-2345-6789.")
  expect_true(is.na(line("")))
})

# =============================================================================
# 8. The Findings tab
# =============================================================================

test_that("the card gives the general line once, then the count, then the advice and the example", {
  nor_reset_log()
  rep <- nor_route(c("0000 0002 1825 0097", "0000 0001 2345 6789", "0000 0002 1694 233X"))
  et <- mebr:::build_error_table(rep, after_build = FALSE)
  fl <- data.frame(sheet = et$Sheet, column = et$Column, severity = et$Severity, flag_code = et$Flag,
                   detail = et$Issue, stringsAsFactors = FALSE)
  h <- nor_text(mebr:::.render_flags_accordion(fl))
  expect_identical(lengths(regmatches(h, gregexpr(nor_means, h, fixed = TRUE))), 1L)
  expect_match(h, "We fixed the formatting of 3 ORCIDs.", fixed = TRUE)
  expect_identical(lengths(regmatches(h, gregexpr(nor_fix, h, fixed = TRUE))), 1L)
  expect_match(h, nor_example, fixed = TRUE)
  expect_match(h, "1 Adjusted", fixed = TRUE)
  expect_match(h, nor_code, fixed = TRUE)
  # The detail the card shows is the count line alone, the general line being above it.
  expect_identical(mebr:::.app_finding_detail(nor_code, et$Issue), "We fixed the formatting of 3 ORCIDs.")
  expect_true(nor_code %in% mebr:::.APP_DETAIL_CODES)
})

# =============================================================================
# 9. End to end: a check run on a real file path
# =============================================================================

nor_example_file <- function(orcid, env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  wb <- openxlsx::loadWorkbook(test_path("fixtures", "ExamplePass.xlsx"))
  ph <- names(openxlsx::read.xlsx(wb, "People", rows = 1:2))
  openxlsx::writeData(wb, "People", orcid, startCol = which(ph == "OrcID"), startRow = 2L, colNames = FALSE)
  openxlsx::saveWorkbook(wb, file.path(dir, "ExamplePass.xlsx"))
  dir
}
nor_check <- function(dir, env = parent.frame()) {
  out <- withr::local_tempdir(.local_envir = env)
  utils::capture.output(st <- suppressWarnings(suppressMessages(
    run_pipeline(mdb_config(dir, out, validate_only = TRUE)))))
  attr(st, "out") <- out
  st
}
nor_flags_csv <- function(st) {
  f <- list.files(attr(st, "out"), "_FLAGS[.]csv$", recursive = TRUE, full.names = TRUE)
  utils::read.csv(f[[1]], stringsAsFactors = FALSE)
}
nor_keys <- function(f) sort(paste(f$sheet, f$column, f$flag_code, f$severity)[f$flag_code != nor_code])
nor_skip_e2e <- function() {
  skip_on_cran()
  skip_if_not_installed("openxlsx")
  skip_if_not(file.exists(test_path("fixtures", "ExamplePass.xlsx")))
}

test_that("end to end: an ORCID with spaces is written in the package, Adjusted once, and the verdict is the control's", {
  nor_skip_e2e()
  st  <- nor_check(nor_example_file("0000 0001 2345 6789"))
  ctl <- nor_check(nor_example_file("0000-0001-2345-6789"))
  id <- names(st$verdicts)[1]
  expect_identical(st$norm$data[[id]]$People$OrcID[1], "0000-0001-2345-6789")        # the package
  expect_identical(st$norm_orig[[id]]$People$OrcID[1], "0000 0001 2345 6789")        # what the workbook shows
  f <- nor_flags_csv(st); fc <- nor_flags_csv(ctl)
  hit <- f[f$flag_code == nor_code, , drop = FALSE]
  expect_identical(nrow(hit), 1L)
  expect_identical(c(hit$sheet, hit$severity, hit$kind, hit$column), c("PEOPLE", "Adjusted", "advisory", "OrcID"))
  expect_identical(hit$detail, paste0(nor_means, "\nWe fixed the formatting of 1 ORCID.\nFix: ", nor_fix))
  expect_false(nor_code %in% fc$flag_code)
  expect_false("SCHEMA_ORCID_INVALID" %in% f$flag_code)
  # No verdict moves, and nothing else in the findings does.
  expect_identical(unname(st$verdicts), unname(ctl$verdicts))
  expect_identical(nor_keys(f), nor_keys(fc))
  n <- function(fl, lv) sum(fl$severity == lv)
  for (lv in c("Critical", "Major", "Minor"))
    expect_identical(n(f, lv), n(fc, lv), info = lv)
  expect_identical(n(f, "Adjusted"), n(fc, "Adjusted") + 1L)
  # The record is on the Transformations tab's source, with the count and no ORCID.
  recs <- Filter(function(r) identical(r$stage, "orcid_adjusted"), st$state_after_clean$transform_records_at_clean[[id]])
  expect_length(recs, 1L)
  expect_identical(recs[[1]]$n_affected, 1L)
  expect_true(is.na(recs[[1]]$original) && is.na(recs[[1]]$canonical))
  # The Your file tab: the row is marked, with the line as it was sent and as written.
  yf <- mebr:::.yf_payload(st, id)
  yff <- yf$findings[yf$findings$code == nor_code, , drop = FALSE]
  expect_identical(nrow(yff), 1L)
  expect_identical(yff$text, "We changed 0000 0001 2345 6789 to 0000-0001-2345-6789.")
  expect_true(yff$built)
  expect_identical(c(yff$sheet, yff$sev, yff$column), c("People", "ADJUSTED", "OrcID"))
  expect_gt(nrow(mebr:::.yf_card_findings(yf, hit$sheet, nor_code, hit$column, hit$severity)), 0L)
})

test_that("end to end: hyphens with stray spaces, and a no-break space at an end, are written, with the row's own line", {
  nor_skip_e2e()
  ctl <- nor_check(nor_example_file("0000-0001-2345-6789"))
  for (v in c("0000 -0001 -2345 -6789", "0000-0001- 2345-6789", paste0("0000-0001-2345-6789", nor_nbsp))) {
    st <- nor_check(nor_example_file(v))
    id <- names(st$verdicts)[1]
    expect_identical(st$norm$data[[id]]$People$OrcID[1], "0000-0001-2345-6789", info = v)    # the package
    expect_identical(st$norm_orig[[id]]$People$OrcID[1], v, info = v)                         # as sent
    f <- nor_flags_csv(st)
    hit <- f[f$flag_code == nor_code, , drop = FALSE]
    expect_identical(nrow(hit), 1L, info = v)
    expect_identical(hit$detail, paste0(nor_means, "\nWe fixed the formatting of 1 ORCID.\nFix: ", nor_fix), info = v)
    expect_false("SCHEMA_ORCID_INVALID" %in% f$flag_code, info = v)
    expect_identical(unname(st$verdicts), unname(ctl$verdicts), info = v)
    yf <- mebr:::.yf_payload(st, id)
    expect_identical(yf$findings$text[yf$findings$code == nor_code],
                     paste0("We changed ", trimws(v), " to 0000-0001-2345-6789."), info = v)
  }
  # A wrong check character with the same stray spaces, and an en dash, are still invalid.
  for (v in c("0000 -0001 -2345 -6780", paste0("0000", nor_endash, "0001", nor_endash, "2345", nor_endash, "6789"))) {
    st <- nor_check(nor_example_file(v))
    id <- names(st$verdicts)[1]
    expect_identical(st$norm$data[[id]]$People$OrcID[1], v, info = v)
    f <- nor_flags_csv(st)
    expect_false(nor_code %in% f$flag_code, info = v)
    expect_identical(f$severity[f$flag_code == "SCHEMA_ORCID_INVALID"], "Major", info = v)
  }
})

test_that("end to end: a wrong check character, 15 digits and a URL prefix are not written, and the findings are as before", {
  nor_skip_e2e()
  for (v in c("0000 0001 2345 6780", "000000012345678")) {
    st <- nor_check(nor_example_file(v))
    id <- names(st$verdicts)[1]
    expect_identical(st$norm$data[[id]]$People$OrcID[1], v, info = v)               # untouched
    f <- nor_flags_csv(st)
    expect_false(nor_code %in% f$flag_code, info = v)
    inv <- f[f$flag_code == "SCHEMA_ORCID_INVALID", , drop = FALSE]
    expect_identical(c(nrow(inv), inv$severity, inv$sheet), c("1", "Major", "PEOPLE"), info = v)
    yf <- mebr:::.yf_payload(st, id)
    expect_identical(yf$findings$text[yf$findings$code == "SCHEMA_ORCID_INVALID"],
                     paste("This is not an ORCID. An ORCID is four groups of four characters,",
                           "separated by hyphens (XXXX-XXXX-XXXX-XXXX)."), info = v)
    expect_false(any(yf$findings$code == nor_code), info = v)
  }
  url <- "https://orcid.org/0000-0001-2345-6789"
  st <- nor_check(nor_example_file(url))
  id <- names(st$verdicts)[1]
  expect_identical(st$norm$data[[id]]$People$OrcID[1], url)                         # untouched
  f <- nor_flags_csv(st)
  expect_false(any(c(nor_code, "SCHEMA_ORCID_INVALID") %in% f$flag_code))
  # An ORCID already in the form: the same.
  st <- nor_check(nor_example_file("0000-0001-2345-6789"))
  expect_false(any(c(nor_code, "SCHEMA_ORCID_INVALID") %in% nor_flags_csv(st)$flag_code))
})

# =============================================================================
# 10. End to end: a build
# =============================================================================

test_that("end to end: after a build the package has the hyphens, the workbook keeps the value as sent, and the tables list the correction", {
  nor_skip_e2e()
  skip_if_not(isTRUE(rmarkdown::pandoc_available()), "pandoc unavailable")
  skip_if(!nzchar(Sys.which("xelatex")) && !nzchar(Sys.which("tectonic")),
          "no LaTeX engine available")
  dir <- nor_example_file("0000 0001 2345 6789")
  out <- withr::local_tempdir()
  # Keep the .tex next to the PDF so the rendered text can be read back.
  pdf_doc <- rmarkdown::pdf_document
  testthat::local_mocked_bindings(
    pdf_document = function(...) { a <- list(...); a$keep_tex <- TRUE; do.call(pdf_doc, a) },
    .package = "rmarkdown")
  utils::capture.output(st <- suppressWarnings(suppressMessages(
    run_pipeline(mdb_config(dir, out, reference_year = 2026L)))))
  expect_identical(unname(st$verdicts), "PASS")
  id <- names(st$verdicts)[1]
  # The package carries the written ORCID, in the objects and in the file.
  expect_identical(st$norm$data[[id]]$People$OrcID[1], "0000-0001-2345-6789")
  pkg_pp <- list.files(out, "-people[.]csv$", recursive = TRUE, full.names = TRUE)
  pkg_pp <- pkg_pp[grepl("/submission/", pkg_pp, fixed = TRUE)]
  expect_length(pkg_pp, 1L)
  pq <- utils::read.csv(pkg_pp, stringsAsFactors = FALSE)
  oc <- pq[[grep("^orcid$", names(pq), ignore.case = TRUE)[1]]]
  expect_identical(oc, "0000-0001-2345-6789")
  # The workbook's own sheet keeps the value as sent ...
  wbk <- list.files(out, "_for_review[.]xlsx$", recursive = TRUE, full.names = TRUE)
  expect_true(length(wbk) >= 1L)
  pp <- openxlsx::read.xlsx(wbk[[1]], "PEOPLE")
  wo <- pp[[grep("^orcid$", names(pp), ignore.case = TRUE)[1]]]
  expect_identical(wo, "0000 0001 2345 6789")
  # ... and marks the cell: the row's flags name the finding.
  fl <- pp[["_FLAGS_"]]
  expect_match(fl[1], nor_code, fixed = TRUE)
  # The Automatic corrections tab lists it, with its words.
  ac <- openxlsx::read.xlsx(wbk[[1]], "Automatic corrections", sep.names = " ")
  hit <- ac[ac[["Code"]] == nor_code, , drop = FALSE]
  expect_identical(nrow(hit), 1L)
  expect_identical(c(hit[["Sheet"]], hit[["Column"]], hit[["Severity"]]), c("PEOPLE", "OrcID", "Adjusted"))
  expect_identical(hit[["What changed and what to do"]],
                   paste0(nor_means, "\nWe fixed the formatting of 1 ORCID.\nFix: ", nor_fix))
  # The Transformations tab has the record, under the step's own name.
  tx <- openxlsx::read.xlsx(wbk[[1]], "Transformations")
  tx <- tx[tx$Stage == "Fixed the ORCID formatting (hyphens and spaces)", , drop = FALSE]
  expect_identical(nrow(tx), 1L)
  # The PDF: a row of the "Automatic corrections (please verify)" table, with the words.
  tex <- list.files(out, "-report[.]tex$", recursive = TRUE, full.names = TRUE)
  expect_length(tex, 1L)
  lines <- readLines(tex[[1]], warn = FALSE)
  head <- grep("subsection{Automatic corrections (please", lines, fixed = TRUE)
  expect_length(head, 1L)
  at <- grep("SCHEMA\\_\\allowbreak{}ORCID\\_\\allowbreak{}ADJUSTED", lines, fixed = TRUE)
  expect_true(length(at) >= 1L && all(at > head))
  expect_true(any(grepl("We fixed the formatting of 1 ORCID.", lines, fixed = TRUE)))
  expect_true(any(grepl("Fix: Nothing to do; you can write ORCIDs with hyphens in your file next time.",
                        lines, fixed = TRUE)))
  # No ORCID is printed in the PDF's text of the finding or the record: the value as sent
  # is not there, and the written one only in the authors' line, as it always was.
  expect_false(any(grepl("0000 0001 2345 6789", lines, fixed = TRUE)))
  written <- grep("0000-0001-2345-6789", lines, fixed = TRUE)
  expect_length(written, 1L)
  expect_match(lines[written], "^ORCID: ", perl = TRUE)
})
