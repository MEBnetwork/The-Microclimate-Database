# What the Review, Locations and Findings tabs show for a rejected file. It
# could not be read in full, so no answer can change its verdict. The app
# therefore asks the submitter no questions (e.g., the unit of a SOIL_MOISTURE
# sensor, or whether 47234561 is 47.234561). The Review tab says there is
# nothing to answer yet. The Locations tab, where the coordinates would need a
# decision, says the question comes once the file can be read.
#
# On the Findings tab, the findings about the columns of a missing Metadata or
# People sheet (e.g., SCHEMA_EMPTY_COLUMN for FIRSTNAME) are replaced by one
# CROSSREF_MISSING_SHEET finding per sheet. This prevents dozens of findings
# about columns that were never checked.

skip_if_not_installed("shiny")

html_of <- function(x) paste(as.character(x), collapse = " ")

empties <- function(sheet, cols, sev = "Critical")
  data.frame(identifier = "X", sheet = sheet, severity = sev, kind = "Format",
             flag_code = "SCHEMA_EMPTY_COLUMN", column = cols, detail = "",
             stringsAsFactors = FALSE)

test_that("findings on a sheet the rejected file does not have are not listed", {
  fl <- rbind(empties("METADATA", c("META_ID", "LATITUDE")),
              empties("METADATA", "ELEVATION", "Major"),
              data.frame(identifier = "X", sheet = "METADATA", severity = "Major",
                         kind = "Compatibility", flag_code = "UNPROCESSABLE_SHEETS",
                         column = "X", detail = "", stringsAsFactors = FALSE),
              empties("PEOPLE", c("FIRSTNAME", "EMAIL")))
  rej <- c(X = "REJECTED")
  # The reject reasons say that both the Metadata and the People sheet are
  # missing. The app drops every finding filed under those two sheets (here also
  # UNPROCESSABLE_SHEETS) and lists one Critical CROSSREF_MISSING_SHEET finding
  # per sheet instead, so two findings remain. A missing timeseries among the
  # reasons changes nothing.
  out <- mebr:::.app_screen_flags(fl, rej, c("missing_metadata", "missing_people",
                                             "missing_timeseries"))
  expect_identical(out$flag_code, rep("CROSSREF_MISSING_SHEET", 2L))
  expect_setequal(out$sheet, c("METADATA", "PEOPLE"))
  expect_identical(unique(out$severity), "Critical")
  # With only the People sheet missing (reason missing_people), the four
  # Metadata findings stay, because the Metadata sheet is there and was checked.
  # The People findings are still replaced by one CROSSREF_MISSING_SHEET
  # finding.
  out <- mebr:::.app_screen_flags(fl, rej, "missing_people")
  expect_identical(sum(out$sheet == "METADATA"), 4L)
  expect_identical(out$flag_code[out$sheet == "PEOPLE"], "CROSSREF_MISSING_SHEET")
  # When the timeseries is the missing part (reason missing_timeseries), the app
  # changes nothing, because it only replaces the findings of a missing Metadata
  # or People sheet. The check can report a missing timeseries itself
  # (CROSSREF_NO_TIMESERIES), so the findings are listed as it filed them.
  expect_identical(mebr:::.app_screen_flags(fl, rej, "missing_timeseries"), fl)
  # A failing or passing file is listed as checked.
  expect_identical(mebr:::.app_screen_flags(fl, c(X = "FAIL"), "missing_people"), fl)
  # A missing-sheet finding already there is not doubled.
  have <- rbind(fl, transform(fl[1, ], flag_code = "CROSSREF_MISSING_SHEET", column = ""))
  out <- mebr:::.app_screen_flags(have, rej, "missing_metadata")
  expect_identical(sum(out$flag_code == "CROSSREF_MISSING_SHEET"), 1L)
})

# A rejected result that would otherwise carry three kinds of question: a unit,
# an uncertain sheet and a coordinate decision (coordinates the check changed).
rejected_rv <- function(verdict = "REJECTED") {
  list(verdicts = c(X = verdict), reject_reasons = "missing_timeseries",
    flags = data.frame(identifier = "X", sheet = "METADATA",
      severity = c("Critical", "Critical"), kind = "Format",
      flag_code = c("CROSSREF_NO_TIMESERIES", "MC_UNIT_MEASUREMENT_MISMATCH"),
      column = c("", "UNIT"), detail = "", stringsAsFactors = FALSE),
    unit_detections = list(list(measurement = "SOIL_MOISTURE", state = "contradiction",
      allowed = c("%", "m3/m3"), suggestion = NULL, n_sensors = 3L)),
    sheet_detections = list(list(case = "uncertain", sheet = "Species details",
      named = "SPECIES_DETAILS", evidence = list(by_role = list()), excerpt = NULL)),
    geo_transforms = data.frame(stage = "repair_coordinates", original = "47234561",
      canonical = "47.234561", n_affected = 1L, note = "", stringsAsFactors = FALSE))
}

test_that("a rejected file is asked nothing, and told when it will be", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT")) skip_if_not_installed(p)
  shown <- function(verdict) {
    got <- new.env()
    shiny::testServer(app_server, {
      r <- rejected_rv(verdict)
      for (nm in names(r)) rv[[nm]] <- r[[nm]]
      session$flushReact()
      got$checklist <- html_of(unlist(output$verify_checklist))
      got$cards <- html_of(unlist(output$verify_cards))
      got$footer <- html_of(unlist(output$verify_footer))
      got$badge <- html_of(unlist(output$verify_tab_badge))
      got$geo_badge <- html_of(unlist(output$geo_tab_badge))
      got$banner <- html_of(unlist(output$verdict_banner))
      got$decision <- html_of(mebr:::.app_geo_decision_ui(shiny::reactiveValuesToList(rv)))
      session$close()
    })
    as.list(got)
  }
  rej <- shown("REJECTED")
  expect_match(rej$checklist, "Nothing to answer here yet", fixed = TRUE)
  expect_match(rej$checklist, "once your file can be read", fixed = TRUE)
  expect_false(grepl("Tell us the unit", rej$checklist, fixed = TRUE))
  expect_false(grepl("Confirm the", rej$checklist, fixed = TRUE))
  expect_false(grepl("Decide about your coordinates", rej$checklist, fixed = TRUE))
  for (part in c("cards", "footer", "badge", "geo_badge"))
    expect_false(grepl("<", rej[[part]], fixed = TRUE), info = part)
  expect_false(grepl("geo_confirm", rej$decision, fixed = TRUE))
  expect_match(rej$decision, "once your file can be read", fixed = TRUE)
  expect_false(grepl("also need a decision", rej$banner, fixed = TRUE))
  # A failing file with the same questions is asked them, as before.
  fail <- shown("FAIL")
  expect_match(fail$checklist, "Tell us the unit", fixed = TRUE)
  expect_match(fail$cards, "verify_unit_1", fixed = TRUE)
  expect_match(fail$decision, "geo_confirm", fixed = TRUE)
  expect_match(fail$banner, "also need a decision", fixed = TRUE)
})

test_that("a rejected file is never told its answer resolves it", {
  rv <- rejected_rv()
  rv$flags <- rv$flags[2, ]            # the unit finding alone
  expect_identical(mebr:::.app_answerable_topics(rv), character(0))
  rv$verdicts <- c(X = "FAIL")
  expect_identical(mebr:::.app_answerable_topics(rv), "unit")
})
