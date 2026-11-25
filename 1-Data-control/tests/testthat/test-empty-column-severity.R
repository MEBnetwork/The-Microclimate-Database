# SCHEMA_EMPTY_COLUMN's general line follows the finding's severity, which
# prevents a Major or Minor finding from being told that it is Critical. The
# app's card, the PDF's table, the review workbook's Glossary tab and the
# exported glossary each say it. Its How to fix follows the severity the same
# way, in the same places. TS_DUPLICATE_SERIES also has a text for each severity
# (test-duplicate-series.R); every other flag keeps its one description and its
# one How to fix.

crit_txt <- paste("This column is expected for this sheet, but every cell in it is",
                  "empty or NA. We cannot proceed without it.")
soft_txt <- paste("This column is expected for this sheet, but every cell in it is",
                  "empty or NA. It is part of the submission template, but not strictly",
                  "required for submission.")
# Its How to fix follows the severity too, verbatim.
crit_fix <- "Fill in this column and upload your file again: we cannot accept the dataset without it."
soft_fix <- paste("This column is not required for submission. If it applies to your data,",
                  "fill it in and upload your file again; otherwise you can leave it empty.")
# The one line all three severities had before.
old_fix_start <- "If this column applies to your data, fill it in and upload your file again. Some columns"
html_of <- function(x) paste(as.character(x), collapse = " ")
# The words a reader sees, without the markup (the template link included).
shown <- function(x) gsub("\\s+", " ", gsub("<[^>]+>", "", html_of(x)))

test_that("the general line is the one for the finding's severity", {
  expect_identical(mebr:::.glossary_description("SCHEMA_EMPTY_COLUMN", "CRITICAL"), crit_txt)
  expect_identical(mebr:::.glossary_description("SCHEMA_EMPTY_COLUMN", "Major"), soft_txt)
  expect_identical(mebr:::.glossary_description("SCHEMA_EMPTY_COLUMN", "minor"), soft_txt)
  # Without a severity: both, labelled by severity. A fallback only: no table
  # and no card shows it (the tests below).
  both <- paste("Critical:", crit_txt, "Major and Minor:", soft_txt)
  expect_identical(mebr:::.FLAG_GLOSSARY$SCHEMA_EMPTY_COLUMN$description, both)
  expect_identical(mebr:::.glossary_description("SCHEMA_EMPTY_COLUMN"), both)
  # For several with different texts: each labelled by the severities asked for.
  expect_identical(mebr:::.glossary_description("SCHEMA_EMPTY_COLUMN",
                                                c("MAJOR", "CRITICAL")),
                   paste("Critical:", crit_txt, "Major:", soft_txt))
  expect_identical(mebr:::.glossary_description("SCHEMA_EMPTY_COLUMN",
                                                c("MAJOR", "MINOR")), soft_txt)
  expect_identical(mebr:::.flag_glossary_lookup("SCHEMA_EMPTY_COLUMN", "Critical")$description,
                   crit_txt)
  expect_null(mebr:::.glossary_description("NO_SUCH_FLAG", "MAJOR"))
})

test_that("every other flag keeps its one description, whatever the severity", {
  g <- mebr:::.FLAG_GLOSSARY
  per_sev <- names(g)[vapply(g, function(e) length(e$severity_descriptions) > 0L,
                             logical(1))]
  # TS_DUPLICATE_SERIES also has a description for each severity
  # (test-duplicate-series.R).
  expect_identical(per_sev, c("TS_DUPLICATE_SERIES", "SCHEMA_EMPTY_COLUMN"))
  for (code in setdiff(names(g), per_sev)) {
    for (sev in c("CRITICAL", "Major", "Minor", "ADJUSTED"))
      expect_identical(mebr:::.glossary_description(code, sev), g[[code]]$description,
                       info = paste(code, sev))
    expect_identical(mebr:::.flag_glossary_lookup(code, "MAJOR"), g[[code]], info = code)
  }
})

test_that("the app's card shows the line for its own severity", {
  skip_if_not_installed("shiny")
  card <- function(sev) shown(.flag_row("METADATA", "SENSOR_DEPTH", sev, "SCHEMA_EMPTY_COLUMN"))
  expect_match(card("Critical"), crit_txt, fixed = TRUE)
  expect_false(grepl("not strictly required", card("Critical"), fixed = TRUE))
  for (sev in c("Major", "Minor")) {
    expect_match(card(sev), soft_txt, fixed = TRUE, info = sev)
    expect_false(grepl("We cannot proceed", card(sev), fixed = TRUE), info = sev)
  }
  # The template is the link it is everywhere else.
  expect_match(html_of(.flag_row("METADATA", "X", "Major", "SCHEMA_EMPTY_COLUMN")),
               "<a href=\"https://meb-network.com/how-to-submit-data/\"", fixed = TRUE)
  expect_identical(mebr:::.flag_glossary_entry("SCHEMA_EMPTY_COLUMN", NULL, "Minor")$description,
                   soft_txt)
})

test_that("the PDF's table and the findings file give each level its line", {
  report <- list(METADATA = list(
    Critical = list(MISSING = "LATITUDE"),
    Major    = list(MISSING = "SENSOR_DEPTH"),
    Minor    = list(MISSING = "COMMENT")))
  # The Fix too, each level its own, after_build or not. The line starts with
  # the general line: no "Empty (all NA). " before it, in _FLAGS.csv and the
  # PDF's table alike.
  for (ab in c(FALSE, TRUE)) {
    et <- build_error_table(report, after_build = ab)
    issue <- function(sev) et$Issue[et$Severity == sev & et$Flag == "SCHEMA_EMPTY_COLUMN"]
    expect_identical(issue("Critical"), paste0(crit_txt, " Fix: ", crit_fix))
    expect_identical(issue("Major"), paste0(soft_txt, " Fix: ", soft_fix))
    expect_identical(issue("Minor"), paste0(soft_txt, " Fix: ", soft_fix))
    expect_false(any(grepl("all NA", et$Issue, fixed = TRUE)))
  }
  # Two empty columns at one level: the Fix is said once, as for any finding.
  et2 <- build_error_table(list(METADATA = list(Major = list(MISSING = c("A", "B")))))
  expect_identical(et2$Issue, c(paste0(soft_txt, " Fix: ", soft_fix), soft_txt))
})

# ---- How to fix per severity --------------------------------------------------

test_that("How to fix is the one for the finding's severity, verbatim", {
  expect_identical(mebr:::.glossary_suggestion("SCHEMA_EMPTY_COLUMN", "CRITICAL"), crit_fix)
  expect_identical(mebr:::.glossary_suggestion("SCHEMA_EMPTY_COLUMN", "Major"), soft_fix)
  expect_identical(mebr:::.glossary_suggestion("SCHEMA_EMPTY_COLUMN", "minor"), soft_fix)
  # Without a severity: both, labelled, as the description. A fallback only.
  both <- paste("Critical:", crit_fix, "Major and Minor:", soft_fix)
  expect_identical(mebr:::.FLAG_GLOSSARY$SCHEMA_EMPTY_COLUMN$suggestion, both)
  expect_identical(mebr:::.glossary_suggestion("SCHEMA_EMPTY_COLUMN"), both)
  expect_identical(mebr:::.glossary_suggestion("SCHEMA_EMPTY_COLUMN", c("MAJOR", "CRITICAL")),
                   paste("Critical:", crit_fix, "Major:", soft_fix))
  expect_identical(mebr:::.glossary_suggestion("SCHEMA_EMPTY_COLUMN", c("MAJOR", "MINOR")),
                   soft_fix)
  expect_identical(mebr:::.flag_glossary_lookup("SCHEMA_EMPTY_COLUMN", "Critical")$suggestion,
                   crit_fix)
  expect_identical(mebr:::.flag_glossary_lookup("SCHEMA_EMPTY_COLUMN", "MINOR")$suggestion,
                   soft_fix)
  expect_null(mebr:::.glossary_suggestion("NO_SUCH_FLAG", "MAJOR"))
  # The old one line is gone from every text.
  txt <- c(both, crit_fix, soft_fix)
  expect_false(any(grepl("Some columns are required", txt, fixed = TRUE)))
  expect_false(any(grepl(intToUtf8(0x2014), txt, fixed = TRUE)))
})

test_that("every other flag keeps its one How to fix, whatever the severity", {
  g <- mebr:::.FLAG_GLOSSARY
  per_sev <- names(g)[vapply(g, function(e) length(e$severity_suggestions) > 0L,
                             logical(1))]
  # TS_DUPLICATE_SERIES also has a How to fix for each severity, so its Major
  # finding gets its own fix (test-duplicate-series.R).
  expect_identical(per_sev, c("TS_DUPLICATE_SERIES", "SCHEMA_EMPTY_COLUMN"))
  gl <- flag_glossary_df()
  for (code in setdiff(names(g), per_sev)) {
    for (sev in c("CRITICAL", "Critical", "MAJOR", "Major", "MINOR", "Minor",
                  "ADJUSTED", "Adjusted")) {
      expect_identical(mebr:::.glossary_suggestion(code, sev), g[[code]]$suggestion,
                       info = paste(code, sev))
      expect_identical(mebr:::.flag_glossary_lookup(code, sev)$suggestion,
                       g[[code]]$suggestion, info = paste(code, sev))
    }
    expect_identical(mebr:::.glossary_suggestion(code), g[[code]]$suggestion, info = code)
    # On every row of the code.
    expect_identical(unique(gl$suggestion[gl$flag_code == code]), g[[code]]$suggestion,
                     info = code)
  }
  # The app's card for every other flag, at every severity: its own advice.
  skip_if_not_installed("shiny")
  for (code in setdiff(names(g), per_sev))
    for (sev in c("Critical", "Major", "Minor", "Adjusted"))
      expect_identical(mebr:::.flag_glossary_entry(code, NULL, sev)$suggestion,
                       g[[code]]$suggestion %||% "", info = paste(code, sev))
})

test_that("the app's card gives How to fix for its own severity", {
  skip_if_not_installed("shiny")
  card <- function(sev) shown(.flag_row("METADATA", "SENSOR_DEPTH", sev, "SCHEMA_EMPTY_COLUMN"))
  expect_match(card("Critical"), paste("How to fix", crit_fix), fixed = TRUE)
  expect_false(grepl("not required for submission. If", card("Critical"), fixed = TRUE))
  for (sev in c("Major", "Minor")) {
    expect_match(card(sev), paste("How to fix", soft_fix), fixed = TRUE, info = sev)
    expect_false(grepl("we cannot accept", card(sev), fixed = TRUE), info = sev)
  }
  for (sev in c("Critical", "Major", "Minor"))
    expect_false(grepl(old_fix_start, card(sev), fixed = TRUE), info = sev)
  expect_identical(mebr:::.flag_glossary_entry("SCHEMA_EMPTY_COLUMN", NULL, "Minor")$suggestion,
                   soft_fix)
  expect_identical(mebr:::.flag_glossary_entry("SCHEMA_EMPTY_COLUMN", NULL, "Critical")$suggestion,
                   crit_fix)
  # Not advice written for the file: the card's own fix stays empty.
  expect_null(mebr:::.app_finding_fix("SCHEMA_EMPTY_COLUMN",
                                      paste0(soft_txt, " Fix: ", soft_fix)))
})

test_that("the review workbook's Summary gives each level its fix", {
  pr <- function(sev) .flag_rows_to_per_row("DS", data.frame(severity = sev,
    flag = "SCHEMA_EMPTY_COLUMN", column = "X", description = "Empty.",
    suggestion = NA_character_, stringsAsFactors = FALSE), "METADATA")
  expect_identical(.build_summary_df(pr("CRITICAL"))[["Suggested action"]], crit_fix)
  expect_identical(.build_summary_df(pr("MAJOR"))[["Suggested action"]], soft_fix)
  expect_identical(.build_summary_df(pr("MINOR"))[["Suggested action"]], soft_fix)
  # From the report tree as the workbook reads it (.per_row_from_report).
  rec <- mebr:::.per_row_from_report("DS", list(METADATA = list(
    Critical = list(MISSING = "LATITUDE"), Major = list(MISSING = "SENSOR_DEPTH"))))
  sm <- .build_summary_df(rec)
  expect_identical(sm[["Suggested action"]][sm$Column == "LATITUDE"], crit_fix)
  expect_identical(sm[["Suggested action"]][sm$Column == "SENSOR_DEPTH"], soft_fix)
  # Its Description is the general line for its severity, not "Empty (all NA)",
  # whichever way the record came in.
  expect_identical(sm$Description[sm$Column == "LATITUDE"], crit_txt)
  expect_identical(sm$Description[sm$Column == "SENSOR_DEPTH"], soft_txt)
  expect_identical(rec$detail[rec$column == "LATITUDE"], crit_txt)
  expect_identical(.build_summary_df(pr("CRITICAL"))$Description, crit_txt)
  expect_identical(.build_summary_df(pr("MINOR"))$Description, soft_txt)
  expect_false(any(grepl("all NA", c(sm$Description, rec$detail), fixed = TRUE)))
})

test_that("the review workbook's Glossary tab describes the tier it fired at", {
  gl <- mebr:::.build_glossary_for_codes(c("SCHEMA_EMPTY_COLUMN", "LICENCE_NOT_ACCEPTED"))
  fired <- function(codes, sev) mebr:::.glossary_descriptions_fired(gl, codes, sev)
  # A code's rows as (severity, description) pairs.
  rows <- function(df, code) {
    r <- df[df$flag_code == code, , drop = FALSE]
    list(severity = r$severity, description = r$description)
  }
  as_rows <- function(sev, txt) list(severity = sev, description = txt)
  maj <- fired(c("SCHEMA_EMPTY_COLUMN", "SCHEMA_EMPTY_COLUMN", "LICENCE_NOT_ACCEPTED"),
               c("MAJOR", "MINOR", "CRITICAL"))
  expect_identical(rows(maj, "SCHEMA_EMPTY_COLUMN"), as_rows("MAJOR/MINOR", soft_txt))
  expect_identical(rows(maj, "LICENCE_NOT_ACCEPTED"), rows(gl, "LICENCE_NOT_ACCEPTED"))
  expect_identical(rows(fired("SCHEMA_EMPTY_COLUMN", "Major"), "SCHEMA_EMPTY_COLUMN"),
                   as_rows("MAJOR", soft_txt))
  expect_identical(rows(fired("SCHEMA_EMPTY_COLUMN", "CRITICAL"), "SCHEMA_EMPTY_COLUMN"),
                   as_rows("CRITICAL", crit_txt))
  # When SCHEMA_EMPTY_COLUMN is found at both Critical and Major in one file,
  # the Glossary tab gives each severity its own row, and neither text has a
  # label such as "Critical:" inside it.
  #
  # Labels appear only in the general description ("Critical:" and "Major and
  # Minor:") and in the one for several severities ("Critical:" and "Major:").
  both <- fired(rep("SCHEMA_EMPTY_COLUMN", 2), c("CRITICAL", "MAJOR"))
  expect_identical(rows(both, "SCHEMA_EMPTY_COLUMN"),
                   as_rows(c("CRITICAL", "MAJOR"), c(crit_txt, soft_txt)))
  expect_false(any(grepl("Critical:|Major:", both$description)))
  # Each row carries its own How to fix.
  fix_of <- function(df) df$suggestion[df$flag_code == "SCHEMA_EMPTY_COLUMN"]
  expect_identical(fix_of(both), c(crit_fix, soft_fix))
  expect_identical(fix_of(maj), soft_fix)
  expect_identical(fix_of(fired("SCHEMA_EMPTY_COLUMN", "CRITICAL")), crit_fix)
  expect_false(any(grepl("Critical:|Major:", both$suggestion)))
  expect_identical(maj$suggestion[maj$flag_code == "LICENCE_NOT_ACCEPTED"],
                   mebr:::.FLAG_GLOSSARY$LICENCE_NOT_ACCEPTED$suggestion)
  # Nothing fired: left as it is.
  expect_identical(fired(character(0), character(0)), gl)
})

test_that("the Glossary tab's severity cells follow each row, not the code's first finding", {
  skip_if_not_installed("openxlsx")
  gl <- mebr:::.glossary_descriptions_fired(
    mebr:::.build_glossary_for_codes("SCHEMA_EMPTY_COLUMN"),
    rep("SCHEMA_EMPTY_COLUMN", 2), c("CRITICAL", "MAJOR"))
  fsm <- c(SCHEMA_EMPTY_COLUMN = "CRITICAL")
  fsm <- fsm[!names(fsm) %in% mebr:::.glossary_per_severity_codes()]
  wb <- openxlsx::createWorkbook()
  mebr:::.add_glossary_sheet(wb, gl, fired_severity_map = fsm)
  tab <- openxlsx::readWorkbook(wb, "Glossary", startRow = 2L)
  expect_identical(tab$severity, c("CRITICAL", "MAJOR"))
  expect_identical(tab$description, c(crit_txt, soft_txt))
  expect_identical(tab$suggestion, c(crit_fix, soft_fix))
  expect_identical(mebr:::.glossary_per_severity_codes(), c("TS_DUPLICATE_SERIES", "SCHEMA_EMPTY_COLUMN"))
})

test_that("the master glossary file gives each fix on its own row", {
  skip_if_not_installed("openxlsx")
  p <- write_flag_glossary(withr::local_tempdir())
  tab <- openxlsx::readWorkbook(p, "Glossary", startRow = 2L)
  r <- tab[tab$code == "SCHEMA_EMPTY_COLUMN", , drop = FALSE]
  expect_identical(r$severity, c("CRITICAL", "MAJOR/MINOR"))
  expect_identical(r$description, c(crit_txt, soft_txt))
  expect_identical(r$suggestion, c(crit_fix, soft_fix))
})

test_that("the exported glossary gives each line on its own row, under its severities", {
  g <- mdb_flag_glossary()
  row <- g[g[["Flag code"]] == "SCHEMA_EMPTY_COLUMN", , drop = FALSE]
  expect_identical(row[["What it means"]], c(crit_txt, soft_txt))
  expect_identical(row$Severity, c("CRITICAL", "MAJOR/MINOR"))
  # Side by side, where the one row stood, with the rest of the entry on each.
  at <- which(g[["Flag code"]] == "SCHEMA_EMPTY_COLUMN")
  expect_identical(diff(at), 1L)
  # Each row its own How to fix, under the same severities.
  expect_identical(row[["How to fix"]], c(crit_fix, soft_fix))
  # One row more for each of the two entries with two texts.
  expect_identical(nrow(g), length(mebr:::.FLAG_GLOSSARY) + 2L)
  # The master glossary reads the same rows, and mdb_explain_flag() the same
  # texts under the same severities.
  m <- flag_glossary_df("SCHEMA_EMPTY_COLUMN")
  expect_identical(m$description, row[["What it means"]])
  expect_identical(m$severity, row$Severity)
  expect_identical(m$suggestion, row[["How to fix"]])
  x <- mdb_explain_flag("SCHEMA_EMPTY_COLUMN")
  expect_identical(x$description, c(CRITICAL = crit_txt, `MAJOR/MINOR` = soft_txt))
  expect_identical(x$suggestion, c(CRITICAL = crit_fix, `MAJOR/MINOR` = soft_fix))
  out <- paste(utils::capture.output(print(x)), collapse = "\n")
  expect_match(out, "  means\n  CRITICAL    This column is expected", fixed = TRUE)
  expect_match(out, "  MAJOR/MINOR This column is expected", fixed = TRUE)
  expect_match(out, "  fix\n  CRITICAL    Fill in this column", fixed = TRUE)
  expect_match(out, "  MAJOR/MINOR This column is not required for submission", fixed = TRUE)
  expect_false(grepl("Critical:", out, fixed = TRUE))
  # Every other flag keeps its one row, its one "means" and its one "fix".
  expect_identical(mdb_explain_flag("LICENCE_NOT_ACCEPTED")$description,
                   mebr:::.FLAG_GLOSSARY$LICENCE_NOT_ACCEPTED$description)
  expect_identical(mdb_explain_flag("LICENCE_NOT_ACCEPTED")$suggestion,
                   mebr:::.FLAG_GLOSSARY$LICENCE_NOT_ACCEPTED$suggestion)
  lic <- paste(utils::capture.output(print(mdb_explain_flag("LICENCE_NOT_ACCEPTED"))),
               collapse = "\n")
  expect_match(lic, "\n  fix         ", fixed = TRUE)
  # No em-dash.
  expect_false(any(grepl(intToUtf8(0x2014), c(row[["What it means"]], row[["How to fix"]]),
                         fixed = TRUE)))
})
