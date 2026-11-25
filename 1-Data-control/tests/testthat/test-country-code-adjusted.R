# The GEO_COUNTRY_CODE_ADJUSTED finding for a three-letter country code that the
# clean phase changes to its two-letter code, the Transformations note for it,
# and the progress caption without a space before its colon. These tests pin the
# behaviour and the words.

skip_if_not_installed("shiny")

# The Adjusted code for a changed country code, and its texts.
l22_code <- "GEO_COUNTRY_CODE_ADJUSTED"
l22_means <- "We changed a three-letter country code to its two-letter variant."
l22_fix <- "Nothing to do; you can use two-letter country codes in your file next time."
l22_note <- paste0("The template uses two-letter country codes, so we wrote the ",
                   "three-letter code as its two-letter code.")
# Its worked example.
l22_worked <- "A COUNTRY_CODE of 'ARG' becomes 'AR' in your submission package."

l22_html <- function(x) paste(as.character(shiny::tagList(x)), collapse = " ")
l22_reset_log <- function(env = parent.frame()) {
  tenv <- mebr:::.transform_env
  old <- tenv$records
  tenv$records <- list()
  withr::defer(tenv$records <- old, envir = env)
}
l22_empty_report <- function() {
  empty <- list(MISSING = character(0), ERRORS = list())
  list(METADATA = list(Critical = empty, Major = empty, Minor = empty))
}
# ExamplePass (one Belgian site) with its country replaced.
l22_example <- function(cc, env = parent.frame()) {
  fx <- test_path("fixtures", "ExamplePass.xlsx")
  dir <- withr::local_tempdir(.local_envir = env)
  wb <- openxlsx::loadWorkbook(fx)
  hdr <- names(openxlsx::read.xlsx(wb, "Metadata", rows = 1:2))
  openxlsx::writeData(wb, "Metadata", cc, startCol = which(hdr == "Country_code"),
                      startRow = 2L, colNames = FALSE)
  openxlsx::saveWorkbook(wb, file.path(dir, "ExamplePass.xlsx"))
  dir
}
l22_check <- function(dir, env = parent.frame()) {
  out <- withr::local_tempdir(.local_envir = env)
  utils::capture.output(st <- suppressWarnings(suppressMessages(
    run_pipeline(mdb_config(dir, out, validate_only = TRUE)))))
  attr(st, "out") <- out
  st
}
l22_flags_csv <- function(st) {
  f <- list.files(attr(st, "out"), "_FLAGS[.]csv$", recursive = TRUE, full.names = TRUE)
  utils::read.csv(f[[1]], stringsAsFactors = FALSE)
}

# =============================================================================
# 1. GEO_COUNTRY_CODE_ADJUSTED is a registered Adjusted code with its texts
# =============================================================================

test_that("the code is in the glossary as Adjusted, with the approved texts", {
  g <- mebr:::.FLAG_GLOSSARY[[l22_code]]
  expect_identical(g$severity, "ADJUSTED")
  expect_identical(g$description, l22_means)
  expect_identical(g$suggestion, l22_fix)
  # The tiers the app and the glossary read back.
  expect_identical(mebr:::.glossary_description(l22_code), l22_means)
  expect_identical(mebr:::.glossary_description(l22_code, "Adjusted"), l22_means)
  expect_identical(mebr:::.glossary_suggestion(l22_code, "Adjusted"), l22_fix)
  # The glossary table and the workbook's Glossary tab: what it means, how to fix, where.
  d <- mebr::mdb_flag_glossary()
  row <- d[d[["Flag code"]] == l22_code, , drop = FALSE]
  expect_identical(nrow(row), 1L)
  expect_identical(row[["Severity"]], "ADJUSTED")
  expect_identical(row[["What it means"]], l22_means)
  expect_identical(row[["How to fix"]], l22_fix)
  expect_identical(row[["Where it appears"]], "Metadata sheet: COUNTRY_CODE")
  # No dash of either kind in the words.
  expect_false(grepl(paste0("[", intToUtf8(c(0x2013, 0x2014)), "]"),
                     paste(g$description, g$suggestion, mebr:::.FLAG_LOCATIONS[[l22_code]])))
})

test_that("it is a correction like the coordinate repairs, and its place reads as theirs", {
  expect_true(l22_code %in% mebr:::.FLAG_ADVISORY_KINDS)
  expect_identical(mebr:::flag_kind(c(l22_code, "GEO_DECIMAL_ADJUSTED", "GEO_COUNTRY_MISMATCH")),
                   c("advisory", "advisory", "issue"))
  # The other GEO_*_ADJUSTED entries give the sheet and the schema's upper-case column
  # name, with no "the ... column": so does this one.
  sib <- c("GEO_DECIMAL_ADJUSTED", "GEO_LONGITUDE_ADJUSTED", "GEO_SWAP_ADJUSTED", "GEO_CRS_ADJUSTED")
  loc <- unlist(mebr:::.FLAG_LOCATIONS[c(sib, l22_code)])
  expect_true(all(startsWith(loc, "Metadata sheet: ")))
  expect_false(any(grepl("the .* column$", loc)))
  # It has its worked example, like every other glossary code.
  expect_length(setdiff(names(mebr:::.FLAG_GLOSSARY), names(mebr:::.FLAG_EXAMPLES)), 0L)
  expect_identical(mebr:::.glossary_example(l22_code), l22_worked)
  expect_identical(mebr:::.glossary_example(l22_code, "Adjusted"), l22_worked)
  expect_identical(mebr:::.flag_glossary_entry(l22_code, "Country_code", "Adjusted")$example,
                   l22_worked)
  expect_identical(mebr::mdb_flag_glossary()[["Example"]][
    mebr::mdb_flag_glossary()[["Flag code"]] == l22_code], l22_worked)
  # mdb_explain_flag() answers for it too: the texts, the place, and the example.
  ef <- mebr::mdb_explain_flag(l22_code)
  expect_identical(ef$description, l22_means)
  expect_identical(ef$suggestion, l22_fix)
  expect_identical(ef$where, "Metadata sheet: COUNTRY_CODE")
  expect_identical(unname(ef$example), l22_worked)
  expect_false(ef$blocks)
  # Every code that is an advisory is Adjusted in the glossary, this one included.
  for (code in mebr:::.FLAG_ADVISORY_KINDS)
    expect_identical(mebr:::.FLAG_GLOSSARY[[code]]$severity, "ADJUSTED", info = code)
})

# =============================================================================
# 2. The finding is emitted once per dataset where a code was converted, with the
#    converted rows, routed like the coordinate repairs; no verdict changes
# =============================================================================

test_that("one Adjusted finding for a dataset, with the converted rows; none for a dataset without a conversion", {
  l22_reset_log()
  md <- data.frame(Country_code = c("ARG", "ARG", "AR", "BEL"),
                   Latitude = 1:4, Longitude = 1:4, stringsAsFactors = FALSE)
  nd <- list(A = list(Metadata = md),
             B = list(Metadata = transform(md, Country_code = "AR")))
  invisible(suppressMessages(mebr:::normalise_country_code_batch(nd)))
  ra <- mebr:::.route_geo_adjustments(l22_empty_report(), "A")
  expect_identical(names(ra$METADATA$Adjusted$ERRORS), l22_code)          # once, not once per code
  e <- ra$METADATA$Adjusted$ERRORS[[l22_code]]
  expect_identical(e$reference, "adjusted")
  expect_identical(e$errors$row, c(1L, 2L, 4L))                           # the converted rows
  expect_identical(e$errors$value, c("ARG", "ARG", "BEL"))                # as they were sent
  expect_identical(unique(e$errors$column), "Country_code")
  expect_identical(unique(e$errors$suggestion), l22_fix)
  # A dataset with nothing converted has no finding, and its report is untouched.
  rb <- mebr:::.route_geo_adjustments(l22_empty_report(), "B")
  expect_identical(rb, l22_empty_report())
  # The column is named as the file names it.
  l22_reset_log()
  nd2 <- list(C = list(Metadata = data.frame(`Country code` = "ARG", check.names = FALSE,
                                             stringsAsFactors = FALSE)))
  invisible(suppressMessages(mebr:::normalise_country_code_batch(nd2)))
  rc <- mebr:::.route_geo_adjustments(l22_empty_report(), "C")
  expect_identical(rc$METADATA$Adjusted$ERRORS[[l22_code]]$errors$column, "Country code")
})

test_that("in the error table it is an automatic correction with the approved words", {
  l22_reset_log()
  md <- data.frame(Country_code = c("ARG", "BEL"), Latitude = 1:2, Longitude = 1:2,
                   stringsAsFactors = FALSE)
  invisible(suppressMessages(mebr:::normalise_country_code_batch(list(A = list(Metadata = md)))))
  rep <- mebr:::.route_geo_adjustments(l22_empty_report(), "A")
  for (after in c(FALSE, TRUE)) {            # a check (_FLAGS.csv) and a build (PDF, workbook)
    et <- mebr:::build_error_table(rep, after_build = after)
    expect_identical(nrow(et), 1L)
    expect_identical(c(et$Sheet, et$Severity, et$Kind, et$Flag, et$Column),
                     c("METADATA", "Adjusted", "advisory", l22_code, "Country_code"))
    expect_identical(et$Issue,
                     paste0(l22_means, " Original: ARG; BEL. Adjusted to: AR; BE. Fix: ", l22_fix))
  }
})

test_that("it is routed with the coordinate repairs, and none of them is lost", {
  l22_reset_log()
  id <- "J_ALL_FIVE"
  mebr:::record_transformation(id, stage = "repair_coordinates", kind = "coerce_value",
    column = "LATITUDE/LONGITUDE", original = "(4234.5, 1121.9)",
    canonical = "(42.345, 11.219)", n_affected = 1L)
  mebr:::record_transformation(id, stage = "apply_crs_wgs84", kind = "coerce_value",
    column = "EPSG", original = "3035", canonical = "4326", n_affected = 1L)
  mebr:::record_transformation(id, stage = "validate_geo_cc", kind = "canonicalise",
    sheet = "Metadata", column = "Country_code", original = "ARG", canonical = "AR",
    n_affected = 2L, sample = "1;2", note = l22_note)
  rep <- mebr:::.route_geo_adjustments(l22_empty_report(), id)
  expect_setequal(names(rep$METADATA$Adjusted$ERRORS),
                  c("GEO_DECIMAL_ADJUSTED", "GEO_CRS_ADJUSTED", l22_code))
  et <- mebr:::build_error_table(rep, after_build = TRUE)
  expect_setequal(et$Flag, c("GEO_DECIMAL_ADJUSTED", "GEO_CRS_ADJUSTED", l22_code))
  expect_true(all(et$Severity == "Adjusted" & et$Kind == "advisory"))
  # The coordinate repairs read as they did (the after-build hints).
  expect_match(et$Issue[et$Flag == "GEO_DECIMAL_ADJUSTED"], "Fix: Check that the adjusted location", fixed = TRUE)
  expect_match(et$Issue[et$Flag == "GEO_CRS_ADJUSTED"], "Fix: Please check that your coordinates", fixed = TRUE)
  # The EPSG the file declared is in it (3035 in this record).
  expect_match(et$Issue[et$Flag == "GEO_CRS_ADJUSTED"], "choose \"Build as EPSG:3035 (metres)\"", fixed = TRUE)
})

test_that("the finding changes no verdict", {
  l22_reset_log()
  md <- data.frame(Country_code = "ARG", Latitude = 1, Longitude = 1, stringsAsFactors = FALSE)
  invisible(suppressMessages(mebr:::normalise_country_code_batch(list(A = list(Metadata = md)))))
  clean <- l22_empty_report()
  with <- mebr:::.route_geo_adjustments(clean, "A")
  expect_false(mebr:::bexis_eval(clean))
  expect_identical(mebr:::bexis_eval(with), mebr:::bexis_eval(clean))
  # A Critical finding still decides, with or without it.
  crit <- clean
  crit$METADATA$Critical$ERRORS[["LICENCE_NOT_ACCEPTED"]] <-
    list(errors = data.frame(row = 1L, stringsAsFactors = FALSE), reference = "x")
  expect_true(mebr:::bexis_eval(crit))
  expect_true(mebr:::bexis_eval(mebr:::.route_geo_adjustments(crit, "A")))
})

test_that("end to end, a check lists it once as Adjusted and the verdict is the control's", {
  skip_on_cran()
  skip_if_not_installed("openxlsx")
  skip_if_not(file.exists(test_path("fixtures", "ExamplePass.xlsx")))
  st <- l22_check(l22_example("BEL"))
  ctl <- l22_check(l22_example("BE"))
  f <- l22_flags_csv(st); fc <- l22_flags_csv(ctl)
  hit <- f[f$flag_code == l22_code, , drop = FALSE]
  expect_identical(nrow(hit), 1L)
  expect_identical(c(hit$severity, hit$kind, hit$column), c("Adjusted", "advisory", "Country_code"))
  expect_identical(hit$detail, paste0(l22_means, " Original: BEL. Adjusted to: BE. Fix: ", l22_fix))
  expect_false(l22_code %in% fc$flag_code)
  # No verdict moves.
  expect_identical(unname(st$verdicts), unname(ctl$verdicts))
  expect_identical(unname(st$verdicts), "PASS")
  # The banner's Adjusted count goes up by one, and nothing else in it moves.
  n <- function(fl, lv) sum(fl$severity == lv)
  for (lv in c("Critical", "Major", "Minor"))
    expect_identical(n(f, lv), n(fc, lv), info = lv)
  expect_identical(n(f, "Adjusted"), n(fc, "Adjusted") + 1L)
  chips <- paste(as.character(mebr:::.banner_chips(f)), collapse = " ")
  expect_match(chips, sprintf("%d Adjusted", n(fc, "Adjusted") + 1L), fixed = TRUE)
})

# =============================================================================
# 3. The app's Findings tab lists it in the Adjusted group, with its texts
# =============================================================================

test_that("the Findings tab shows the two approved texts, in the Adjusted group, ahead of the other corrections", {
  fl <- data.frame(
    sheet = c("METADATA", "METADATA", "METADATA", "METADATA"),
    column = c("survey_id", "Country_code", "Licence", "SITE_COMMENTS"),
    severity = c("Adjusted", "Adjusted", "Critical", "Minor"),
    flag_code = c("PEOPLE_LINKAGE_AUTOFILLED", l22_code, "LICENCE_NOT_ACCEPTED",
                  "SCHEMA_EMPTY_COLUMN"),
    detail = NA_character_, stringsAsFactors = FALSE)
  h <- l22_html(mebr:::.render_flags_accordion(fl))
  expect_match(h, l22_means, fixed = TRUE)
  expect_match(h, l22_fix, fixed = TRUE)
  expect_match(h, l22_code, fixed = TRUE)
  # The group's chips count it among the Adjusted (two here: it and the owner link).
  expect_match(h, "2 Adjusted", fixed = TRUE)
  # Among the Adjusted findings it comes first: it is a location finding.
  expect_lt(regexpr(l22_code, h, fixed = TRUE), regexpr("PEOPLE_LINKAGE_AUTOFILLED", h, fixed = TRUE))
  # Its card gives the worked example, as the other correction's card does.
  cards <- strsplit(h, "<div class=\"flagx\">", fixed = TRUE)[[1]][-1]
  card <- cards[grepl(l22_code, cards, fixed = TRUE)]
  expect_length(card, 1L)
  expect_true(grepl("Example:", card, fixed = TRUE))
  expect_true(grepl(l22_html(l22_worked), card, fixed = TRUE))
  other <- cards[grepl("PEOPLE_LINKAGE_AUTOFILLED", cards, fixed = TRUE)]
  expect_length(other, 1L)
  expect_true(grepl("Example:", other, fixed = TRUE))
})

# =============================================================================
# 4. A build lists it in the PDF's corrections table and the workbook's
#    "Automatic corrections" tab; the Transformations record carries the note
# =============================================================================

test_that("the record's note is the approved sentence, in the log, the workbook table and the PDF's table", {
  l22_reset_log()
  md <- data.frame(Country_code = c("ARG", "BEL"), Latitude = 1:2, Longitude = 1:2,
                   stringsAsFactors = FALSE)
  invisible(suppressMessages(mebr:::normalise_country_code_batch(list(A = list(Metadata = md)))))
  tx <- mebr:::get_transformations("A")
  tx <- tx[tx$stage == "validate_geo_cc", , drop = FALSE]
  expect_identical(nrow(tx), 2L)
  expect_identical(unique(tx$note), l22_note)
  expect_identical(mebr:::.COUNTRY_CODE_NOTE, l22_note)
  # The workbook's Transformations tab and the PDF's table clean the note the same way.
  expect_identical(unique(mebr:::plainify_transform_text(tx$note)), l22_note)
  wbt <- mebr:::.build_transformations_df(tx)
  expect_identical(unique(wbt$Note), l22_note)
  expect_identical(unique(wbt$Stage), "Standardised country codes")
  # No dash in the sentence.
  expect_false(grepl(paste0("[", intToUtf8(c(0x2013, 0x2014)), "]"), l22_note))
})

test_that("after a build the PDF's corrections table and the workbook's Automatic corrections tab list it, and the Transformations tab shows the note", {
  skip_on_cran()
  skip_if_not_installed("openxlsx")
  skip_if_not(isTRUE(rmarkdown::pandoc_available()), "pandoc unavailable")
  skip_if(!nzchar(Sys.which("xelatex")) && !nzchar(Sys.which("tectonic")),
          "no LaTeX engine available")
  skip_if_not(file.exists(test_path("fixtures", "ExamplePass.xlsx")))
  dir <- l22_example("BEL")
  out <- withr::local_tempdir()
  # Keep the .tex next to the PDF so the rendered text can be read back.
  pdf_doc <- rmarkdown::pdf_document
  testthat::local_mocked_bindings(
    pdf_document = function(...) { a <- list(...); a$keep_tex <- TRUE; do.call(pdf_doc, a) },
    .package = "rmarkdown")
  utils::capture.output(st <- suppressWarnings(suppressMessages(
    run_pipeline(mdb_config(dir, out, reference_year = 2026L)))))
  expect_identical(unname(st$verdicts), "PASS")
  # The PDF: a row of the "Automatic corrections (please verify)" table, with its
  # words, and the note in the Transformations table.
  tex <- list.files(out, "-report[.]tex$", recursive = TRUE, full.names = TRUE)
  expect_length(tex, 1L)
  lines <- readLines(tex[[1]], warn = FALSE)
  # (The heading is wrapped over two lines in the .tex: "...corrections (please" / "verify)".)
  head <- grep("subsection{Automatic corrections (please", lines, fixed = TRUE)
  expect_length(head, 1L)
  row <- grep("GEO\\_\\allowbreak{}COUNTRY", lines, fixed = TRUE, value = TRUE)
  expect_length(row, 1L)
  expect_gt(grep("GEO\\_\\allowbreak{}COUNTRY", lines, fixed = TRUE), head)
  expect_match(row, l22_means, fixed = TRUE)
  expect_match(row, l22_fix, fixed = TRUE)
  expect_true(any(grepl(l22_note, lines, fixed = TRUE)))
  # The workbook: the Automatic corrections tab, and the Transformations tab's Note.
  wbk <- list.files(out, "_for_review[.]xlsx$", recursive = TRUE, full.names = TRUE)
  expect_true(length(wbk) >= 1L)
  ac <- openxlsx::read.xlsx(wbk[[1]], "Automatic corrections", sep.names = " ")
  hit <- ac[ac[["Code"]] == l22_code, , drop = FALSE]
  expect_identical(nrow(hit), 1L)
  expect_identical(hit[["Severity"]], "Adjusted")
  expect_identical(hit[["What changed and what to do"]],
                   paste0(l22_means, " Original: BEL. Adjusted to: BE. Fix: ", l22_fix))
  tx <- openxlsx::read.xlsx(wbk[[1]], "Transformations")
  tx <- tx[tx$Stage == "Standardised country codes", , drop = FALSE]
  expect_identical(nrow(tx), 1L)
  expect_identical(tx$Note, l22_note)
  # The built data and the sheet as sent are as they were (test-app-country-meta-id-and-layout.R).
  md <- openxlsx::read.xlsx(wbk[[1]], "METADATA")
  expect_identical(unique(md[[grep("country_code", names(md), ignore.case = TRUE)[1]]]), "BEL")
})

# =============================================================================
# 5. The check's captions have no space before the colon
# =============================================================================

test_that("the caption's markup puts the colon right after the stage name", {
  rv <- list(proc = TRUE, stage_max = 3L, mode = "validate", review = FALSE, verdicts = NULL)
  # The markup as the browser gets it: no white space between the stage name and the colon.
  for (s in c("[validate] geo", "[validate] schema", "[validate] translate_errors", NA)) {
    h <- htmltools::renderTags(mebr:::.render_stepper_caption(rv, if (is.na(s)) NULL else s))$html
    expect_false(grepl("</strong>[[:space:]]+:", h), info = s)
    expect_match(h, "<strong>Checking</strong>:", fixed = TRUE)
  }
  # And as text, with no word changed.
  txt <- function(rv, s) trimws(gsub("[[:space:]]+", " ", gsub("<[^>]+>", "",
    as.character(htmltools::renderTags(mebr:::.render_stepper_caption(rv, s))$html))))
  expect_identical(txt(rv, "[validate] geo"), "Checking: site locations")
  expect_identical(txt(rv, "[validate] schema"), "Checking: columns and values")
  expect_identical(txt(rv, NULL), "Checking: Running the checks")
  # Every stage's caption, the build's too.
  for (k in seq_along(mebr:::.APP_STAGES)) {
    rv2 <- modifyList(rv, list(stage_max = k))
    h <- htmltools::renderTags(mebr:::.render_stepper_caption(rv2, NULL))$html
    expect_false(grepl("</strong>[[:space:]]+:", h), info = k)
    expect_match(sub("&amp;", "&", txt(rv2, NULL), fixed = TRUE), "^[A-Za-z][A-Za-z &]*: [^:]", info = k)
  }
  rvb <- modifyList(rv, list(mode = "generate", stage_max = 4L, verdicts = c(a = "PASS")))
  hb <- htmltools::renderTags(mebr:::.render_stepper_caption(rvb, NULL))$html
  expect_false(grepl("</strong>[[:space:]]+:", hb))
})
