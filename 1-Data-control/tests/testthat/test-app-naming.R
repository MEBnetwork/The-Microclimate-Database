# One name per thing, on the app's own surfaces. test-naming.R guards the
# glossary, the PDF and the review workbook; this file guards what the app
# itself writes: the banner, the stepper, the tabs, the Review and Locations
# tabs, the Findings tab's own lines and the confirmation record.
#
# The labels 3a to 3g in the test names mark the naming rule a test guards: the
# report and workbook (3a), check (3b), finding (3c), Locations (3d), no actor
# (3e), upload it again (3f) and the submission template (3g).

.txt <- function(x) paste(as.character(x), collapse = " ")
# The words a submitter reads, without the markup around them, so a class name
# such as "flagx-issue" is not taken for text, nor a script or a stylesheet.
.shown <- function(x) {
  h <- gsub("(?s)<(script|style)[^>]*>.*?</\\1>", " ", .txt(x), perl = TRUE)
  gsub("\\s+", " ", gsub("<[^>]+>", " ", h))
}

test_that("running the checks is called check, never validate (3b)", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  skip_if_not_installed("DT")
  ui <- .shown(app_ui())
  expect_match(ui, "MDB submission check", fixed = TRUE)
  # The raw page, scripts included: the Start over overlay is written by one.
  expect_false(grepl("validat", .txt(app_ui()), ignore.case = TRUE))

  welcome <- .shown(.render_welcome())
  expect_false(grepl("validat", welcome, ignore.case = TRUE))
  expect_match(welcome, "We check it")

  # The stepper names the stage Check, while it runs and once it has run.
  labels <- vapply(.APP_STAGES, function(s) paste(s$short, s$doing, s$done, s$desc),
                   character(1))
  expect_false(any(grepl("validat", labels, ignore.case = TRUE)))
  done <- .shown(.render_stepper(list(proc = NULL, stage_max = 3L,
    verdicts = c(X = "FAIL"), cumulative_secs = 7, log = character())))
  expect_match(done, "Check finished")
  expect_false(grepl("validat", done, ignore.case = TRUE))

  # The error report and the mail that carries it travel to us through the
  # submitter, so they say check as well.
  rep <- .app_build_error_report("ERR-x", "0.9.89", "now")
  expect_false(grepl("validator", paste(rep, collapse = "\n"), ignore.case = TRUE))
  expect_false(grepl("validator",
    utils::URLdecode(.app_error_mailto("team@example.org", "ERR-x")),
    ignore.case = TRUE))
})

test_that("the files without a package are the report and workbook (3a)", {
  skip_if_not_installed("shiny")
  # The scope entry of the confirmation record goes into the PDF as evidence of
  # what the submitter asked for, so its answer names the outputs as the
  # question does, not as "Review files".
  rv <- list(verdicts = c(X = "PASS"), sheet_detections = list(),
             height_detections = list(), sensor_height_convert = NULL)
  rec <- .app_submitter_confirmations(rv, function(id) NULL, review = TRUE)
  scope <- Filter(function(e) identical(e$class, "scope"), rec)[[1]]
  expect_identical(scope$answer, "The report and workbook only")
  expect_match(scope$question, "the report and workbook only", fixed = TRUE)

  # The stepper, while the report-only build skips the package and after it.
  running <- .shown(.render_stepper_caption(list(proc = TRUE, stage_max = 5L,
    mode = "generate", review = TRUE, verdicts = c(X = "PASS")), NULL))
  expect_match(running, "Skipping the package")
  expect_match(running, "you asked for the report and workbook only")
  expect_false(grepl("archive|review run", running))

  # The upload card calls what was uploaded a file, never a workbook.
  expect_false(grepl("workbook", .APP_ROLES$workbook$label, ignore.case = TRUE))

  # The FAIL banner's button and its note use the one name.
  fail <- .shown(.banner_action(list(dl_kind = NULL, mode = NULL,
                                     verdicts = c(X = "FAIL"), build_note = NULL)))
  expect_match(fail, "Build report and workbook")
  expect_false(grepl("annotated|spreadsheet|Generate", fail))
})

test_that("what the checks report is a finding, never an issue (3c)", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  skip_if_not_installed("DT")
  no_issue <- function(x) expect_false(grepl("\\bissues?\\b", x, ignore.case = TRUE),
                                       info = x)
  for (v in c("PASS", "FAIL", "REJECTED")) no_issue(paste(.verdict_spec(v)$subtitle))
  expect_match(.verdict_spec("PASS")$subtitle, "No Critical findings")
  expect_match(.verdict_spec("FAIL")$subtitle, "Correct your file and upload it again")

  # Every passing gate's subtitle, and the gate the next check would show.
  rv <- list(verdicts = c(X = "PASS"), flags = NULL, sheet_detections = list(),
             unit_detections = list(), height_detections = list(),
             has_heights = TRUE, meta_preview = NULL, geo_transforms = NULL)
  for (args in list(list(heights_confirmed = FALSE), list(units_confirmed = FALSE),
                    list(units_confirmed = FALSE, units_unknown = TRUE),
                    list(heights_confirmed = FALSE, heights_unsure = TRUE),
                    list(geo_open = TRUE))) {
    b <- .shown(do.call(.render_verdict_banner,
                        c(list(rv, uncertain_acked = TRUE), args)))
    expect_match(b, "No Critical findings", info = paste(names(args), collapse = ","))
    no_issue(b)
  }

  # The stepper's finished line and the Review tab on a failing submission.
  done <- .shown(.render_stepper(list(proc = NULL, stage_max = 6L,
    verdicts = c(X = "FAIL"), cumulative_secs = 7, review = FALSE, log = character())))
  expect_match(done, "until the Critical findings are resolved")
  review <- .shown(.app_verify_checklist(list(), all_pass = FALSE))
  expect_match(review, "The Critical findings are in the Findings tab")
  no_issue(review)

  # The tab of flagged sensors' plots carries no "flag" in its name, and keeps
  # its value so nothing that selects it breaks.
  ui <- .txt(app_ui())
  expect_match(ui, "Timeseries findings")
  expect_false(grepl(">Flagged timeseries<", ui, fixed = TRUE))
  expect_match(ui, "data-value=\"Flagged timeseries\"", fixed = TRUE)
})

test_that("the Geolocation tab is shown as Locations, and every pointer says so (3d)", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  skip_if_not_installed("DT")
  # Displayed as Locations; the value stays Geolocation, as Review keeps Verify,
  # so nav_select() and the delegated tab links keep working.
  ui <- .txt(app_ui())
  expect_match(ui, "data-value=\"Geolocation\"", fixed = TRUE)
  expect_false(grepl("Geolocation", .shown(app_ui()), fixed = TRUE))
  expect_match(.shown(app_ui()), "Locations")

  expect_match(.txt(.geo_tab_link()), "Locations tab</a>", fixed = TRUE)
  expect_match(.geo_tab_link_html(), "Locations tab</a>", fixed = TRUE)
  expect_match(.shown(.app_geo_cta("<b>Confirm your coordinates.</b>")),
               "Go to the Locations tab")

  # The banner's advisory names the subject the tab names.
  fl <- data.frame(flag_code = "GEO_COUNTRY_MISMATCH", severity = "Major",
                   stringsAsFactors = FALSE)
  adv <- .shown(.app_geo_advisory(fl))
  expect_match(adv, "Please double-check your site locations.")
  expect_false(grepl("Geolocation", adv, fixed = TRUE))

  # The Review tab's coordinate rows point at the same tab.
  listed <- .shown(.app_verify_checklist(list(), geo_decision = TRUE,
                                         geo_case = "decimal_restore"))
  expect_false(grepl("Geolocation", listed, fixed = TRUE))
  expect_match(listed, "Locations tab")
})

test_that("the record of what was confirmed names no actor (3e)", {
  # The record is printed in the PDF. An approved automatic correction says what
  # happened to the coordinates, not that "the pipeline" made it.
  rv <- list(verdicts = c(X = "PASS"), sheet_detections = list(),
             height_detections = list(), sensor_height_convert = NULL,
             geo_decision = "confirmed",
             geo_transforms = data.frame(stage = "normalise_longitude", n_affected = 1L,
               original = "-341.2345", canonical = "18.7655", stringsAsFactors = FALSE))
  rec <- .app_submitter_confirmations(rv,
    function(id) if (identical(id, "geo_confirm")) TRUE else NULL)
  ours <- Filter(function(e) identical(e$class, "confirmed_our_change"), rec)[[1]]
  expect_identical(ours$question, "We moved your longitude from -341.2345 to 18.7655.")
  expect_identical(ours$asked, "Your coordinates were packaged with this correction.")
  expect_false(any(grepl("pipeline", unlist(rec), ignore.case = TRUE)))
})

test_that("the Locations tab introduces its checks without an actor (3d, 3e)", {
  for (p in c("shiny", "bslib", "DT", "leaflet")) skip_if_not_installed(p)
  withr::local_options(mebr.temp_root = withr::local_tempdir())
  got <- new.env()
  shiny::testServer(app_server, {
    rv$verdicts <- c(X = "PASS")
    session$flushReact()
    got$geo <- paste(unlist(output$geo_panel), collapse = " ")
    session$close()
  })
  geo <- .shown(got$geo)
  expect_match(geo, "Location checks")
  expect_match(geo, "These are the checks we ran on your site locations")
  expect_match(geo, "No location findings in this submission.", fixed = TRUE)
  expect_match(geo, "an interactive map shows where your sites land")
  expect_false(grepl("pipeline|geolocation|issue", geo, ignore.case = TRUE))
})

# Every string literal in the three app files. Most of the app's text is built
# inside cards and render calls that no single test draws, so the retired words
# are also checked at the source.
.app_strings <- function() {
  src <- testthat::test_path("..", "..", "R",
                             c("app_server.R", "app_ui.R", "app_backend.R"))
  if (!all(file.exists(src))) return(NULL)
  unlist(lapply(src, function(f) {
    pd <- utils::getParseData(parse(f, keep.source = TRUE))
    pd$text[pd$token == "STR_CONST"]
  }))
}

test_that("no string in the app uses a retired name", {
  strs <- .app_strings()
  skip_if(is.null(strs), "package source not available")
  retired <- c(
    "(?i)validat",                                      # 3b: check
    "annotated", "spreadsheet", "Review files", "review run",
    "Generate report", "metadata workbook",             # 3a: the report and workbook
    "(?i)(?<![-\\w])issues?\\b",                        # 3c: finding
    "Geolocation tab", "geolocation issues",            # 3d: Locations
    "Verify (checklist|tab)",                           # the Review tab
    "[Tt]he pipeline",                                  # 3e: no actor
    "(?i)re-?upload", "(?i)re-?submi", "upload again",  # 3f: upload it again
    "fix it in (my|your) file",
    "Submission files",                                 # 3g: the submission template
    "(?i)(?<!submission )template",
    "valid submission files",
    "this tab open", "result banner", "result above")   # a place the screen names
  # Code, not prose: the worker's mode ("validate"), the stage key ("VALIDATE"),
  # the run log's markers ("[validate] ...") that the stepper reads, and finding
  # codes such as "TEMPLATE_EXAMPLE_ROWS_REMOVED" (v0.9.97).
  code_token <- grepl("^[\"'](validate|VALIDATE)[\"']$|validate\\\\*\\]|^[\"'][A-Z][A-Z0-9]*(_[A-Z0-9]+)+[\"']$",
                      strs, perl = TRUE)
  # One exception: the empty Timeseries findings tab says "We did not find any
  # issues in your time series to plot" (.APP_NO_TS_PLOTS), with "issues" where
  # the rule of 3c says "findings".
  approved <- grepl("We did not find any issues in your time series", strs, fixed = TRUE)
  for (w in retired)
    expect_identical(strs[!code_token & !(approved & grepl("issue", w, fixed = TRUE)) &
                          grepl(w, strs, perl = TRUE)],
                     character(0), info = w)
  # Severity names inside a sentence are written as the pills write them. A
  # bare token ("CRITICAL" compared in code, "minor" as a class) is not prose,
  # and neither is a class or variable name around one.
  prose <- strs[grepl(" ", strs, fixed = TRUE)]
  sev <- "(?<![-.\\w])(critical|major|minor|adjusted|CRITICAL|MAJOR|MINOR|ADJUSTED)(?![-\\w{])"
  bad <- prose[grepl(sev, prose, perl = TRUE)]
  # "adjusted" as a plain verb ("We adjusted your coordinates") is English, not
  # the severity.
  bad <- bad[!grepl("(We|we) adjusted|the adjusted|\\[adjusted\\]", bad)]
  expect_identical(bad, character(0))
})

test_that("the running check names the browser page, not a tab", {
  skip_if_not_installed("shiny")
  chk <- .shown(.render_verdict_banner(list(mode = "validate", proc = TRUE,
                                            run_start = Sys.time())))
  expect_match(chk, "You can leave this page open.")
  expect_false(grepl("this tab", chk, fixed = TRUE))
})

test_that("the instruction to send the file again has one wording (3f)", {
  skip_if_not_installed("shiny")
  # The cards' own help lines, the checklist rows and the unsure-unit panel.
  dup <- .shown(.app_verify_card_dup(list(sheet = "Copy", pretty_detected = "Metadata",
    evidence = list(chips = "meta_id"), excerpt = NULL)))
  expect_match(dup, "correct the sheet in your file and upload it again")
  h <- .shown(.app_verify_card_height(list(case = "range", n_values = 2L, n = 2L,
    message = "Two heights are unusual.", table = NULL, context = NA), 1L))
  expect_match(h, "correct it in your file and upload it again")
  rows <- .shown(.app_verify_checklist(list(
    list(case = "duplicate", sheet = "Copy", pretty_detected = "Metadata"),
    list(case = "uncertain", sheet = "Odd")), all_pass = TRUE))
  expect_match(rows, "Where an item needs a change in your file, correct your file")
  expect_false(grepl("fix it in your file|resubmit|re-upload", rows))
  unsure <- .shown(.app_verify_cm_confirm_card())
  expect_match(unsure, "correct the unit in your file and upload it again")
  expect_false(grepl("re-submit", unsure))
})

test_that("the submission template is named once and always linked (3g)", {
  skip_if_not_installed("shiny")
  link <- paste0("<a href=\"https://meb-network.com/how-to-submit-data/\" ",
                 "target=\"_blank\">the submission template</a>")
  sheet <- function(sheet, named, detected) list(sheet = sheet, named = named,
    detected = detected, pretty_named = named, pretty_detected = detected,
    excerpt = NULL, evidence = list(chips = c("a", "b"), by_role = list()))
  cards <- list(
    mislabel  = .app_verify_card_mislabel(1L, sheet("Sites", "PEOPLE", "METADATA")),
    swap      = .app_verify_card_swap(1L, sheet("A", "PEOPLE", "METADATA"),
                                      sheet("B", "METADATA", "PEOPLE")),
    uncertain = .app_verify_card_unc(sheet("Odd", "SPECIES_DETAILS", NA_character_)))
  for (nm in names(cards)) {
    h <- .txt(cards[[nm]])
    expect_true(grepl(link, h, fixed = TRUE), info = nm)
    expect_false(grepl("Submission files", h, fixed = TRUE), info = nm)
  }
  # The uncertain card names it twice, both times as the link.
  expect_identical(lengths(regmatches(.txt(cards$uncertain),
    gregexpr("the submission template", .txt(cards$uncertain), fixed = TRUE))), 2L)
  expect_identical(lengths(regmatches(.txt(cards$uncertain),
    gregexpr(link, .txt(cards$uncertain), fixed = TRUE))), 2L)

  # The glossary's own mentions, as a finding's row shows them, are the same
  # link: about twenty findings name the template in their meaning or advice.
  named <- names(.FLAG_GLOSSARY)[vapply(.FLAG_GLOSSARY, function(g)
    grepl("submission template", paste(g$description, g$suggestion), fixed = TRUE),
    logical(1))]
  expect_gt(length(named), 5L)
  for (code in named) {
    h <- .txt(.flag_row("METADATA", "COLUMN", "Minor", code))
    n_said   <- lengths(regmatches(h, gregexpr("[Tt]he submission template", h)))
    n_linked <- lengths(regmatches(h, gregexpr(paste0(
      "<a href=\"https://meb-network.com/how-to-submit-data/\" target=\"_blank\">",
      "[Tt]he submission template</a>"), h)))
    expect_gt(n_said, 0L)
    expect_identical(n_linked, n_said, info = code)
  }
  # Text without it is left as it was.
  expect_identical(.app_link_template_text("Nothing to link."), "Nothing to link.")
})
