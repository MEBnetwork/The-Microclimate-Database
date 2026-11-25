# The contact lines (the line at the bottom of the questions, the Session ended
# card and the failed-upload message), when the app stops waiting for an upload
# ("Receiving your file..."), a few finding texts and the end of section 2 of
# the rejection PDF. Every text is pinned word for word. The regression tests of
# reading and checking bugs, the en dash in a People META_ID among them, are in
# test-reading-regressions.R.

html_of <- function(x) paste(as.character(x), collapse = " ")
flat_text <- function(x) {
  t <- gsub("<[^>]+>", " ", html_of(x))
  t <- gsub("&quot;", "\"", gsub("&amp;", "&", t, fixed = TRUE), fixed = TRUE)
  trimws(gsub("[[:space:]]+", " ", t))
}
page_js <- function(...) paste(as.character(app_ui(...)), collapse = "\n")
dash_rx <- paste0("[", intToUtf8(c(0x2013, 0x2014)), "]")

# ---- the line at the bottom of the questions, on the Review and Locations tabs
# ---------------------

test_that("the Review questions end with the approved line, one shared line", {
  skip_if_not_installed("shiny")
  withr::local_options(mebr.contact = NULL)
  txt <- flat_text(.app_question_routes())
  expect_match(txt, paste0(
    "Not sure what to answer? The answer is usually in the logger's manual, the header of the ",
    "logger's export file, your field notes, or with your co-authors. If the question does not fit ",
    "your file, or you think we read your file wrong, please write to the MDB team at ",
    .MDB_CONTACT_DEFAULT, " ."), fixed = TRUE)
  expect_false(grepl("Think we got this wrong", txt, fixed = TRUE))
  # The default is the Review line; it is the same call as "review".
  expect_identical(html_of(.app_question_routes()), html_of(.app_question_routes("review")))
  # The label of the block ("Not ready to answer?") and the line about building
  # the report and workbook first are there too.
  expect_match(txt, "Not ready to answer?", fixed = TRUE)
  expect_match(txt, "Build the report and workbook first", fixed = TRUE)
  expect_false(grepl(dash_rx, txt))
  # The address is the one setting.
  withr::local_options(mebr.contact = "beta_desk@example.org")
  h <- html_of(.app_question_routes())
  expect_match(h, "mailto:beta_desk@example.org", fixed = TRUE)
  expect_false(grepl(.MDB_CONTACT_DEFAULT, h, fixed = TRUE))
})

test_that("the Locations tab's cards have their own line", {
  skip_if_not_installed("shiny")
  withr::local_options(mebr.contact = NULL)
  txt <- flat_text(.app_question_routes("locations"))
  expect_match(txt, paste0(
    "Not sure what to answer? The maps below show what each reading means for your sites, and ",
    "your GPS records or field notes say where they really are. If neither reading fits, or you ",
    "think we read your coordinates wrong, please write to the MDB team at ",
    .MDB_CONTACT_DEFAULT, " ."), fixed = TRUE)
  # None of the Review line's words (logger manuals, export headers) on a location question.
  expect_false(grepl("logger's manual|export file|co-authors|Think we got this wrong", txt))
  expect_false(grepl(dash_rx, txt))
  # The same two routes otherwise: the build link stays, with its condition.
  expect_match(html_of(.app_question_routes("locations")), "data-display-if=\"!output.answers_applied\"",
               fixed = TRUE)
  expect_error(.app_question_routes("elsewhere"))
  withr::local_options(mebr.contact = "beta_desk@example.org")
  expect_match(html_of(.app_question_routes("locations")), "mailto:beta_desk@example.org", fixed = TRUE)
})

test_that("rows 15 and 17: each card is built with the line of its tab", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  withr::local_options(mebr.contact = NULL)
  # The coordinate decision card and the restore-decimal card: the Locations line.
  rv <- list(dl_kind = NULL, mode = NULL, proc = NULL, verdicts = c(X = "PASS"), build_note = NULL,
             flags = data.frame(flag_code = "GEO_CRS_MISMATCH", severity = "Major",
                                stringsAsFactors = FALSE),
             meta_preview = data.frame(LATITUDE = 4.35, LONGITUDE = 50.8, EPSG = 31370L))
  geo <- flat_text(.app_geo_decision_ui(rv))
  expect_match(geo, "The maps below show what each reading means for your sites", fixed = TRUE)
  expect_false(grepl("logger's manual", geo, fixed = TRUE))
  testthat::local_mocked_bindings(
    .app_decimal_restore_preview = function(md) list(
      epsg = 25832L, country = "DE", country_name = "Germany", n_in = 3L,
      n_total = 3L, ex_from = 5123456, ex_to = 51.23),
    .package = "mebr")
  restore <- flat_text(.app_geo_decimal_restore_ui(NULL, staged = FALSE))
  expect_match(restore, "The maps below show what each reading means for your sites", fixed = TRUE)
  expect_false(grepl("logger's manual", restore, fixed = TRUE))
  # A Review card: the shared line.
  d_unc <- list(case = "uncertain", sheet = "Species details", named = "SPECIES_DETAILS",
                detected = NA_character_,
                evidence = list(chips = character(0), n_total = 6L, by_role = list()))
  card <- flat_text(.app_verify_card_unc(d_unc, 1L))
  expect_match(card, "The answer is usually in the logger's manual", fixed = TRUE)
  expect_false(grepl("The maps below", card, fixed = TRUE))
})

# ---- the "Session ended" card
# ------------------------------------------------------------------

test_that("the Session ended card says what is approved, and the mail line is for the second time", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  withr::local_options(mebr.contact = NULL)
  js <- page_js()
  expect_match(js, "h.textContent='Session ended';", fixed = TRUE)
  expect_match(js, paste0(
    "p.textContent='The connection to the app was closed. This happens after a period of ",
    "inactivity, or when the app is updated. Nothing was submitted. Please reload the page to ",
    "start a new session. Uploaded files and your answers are not kept, so you will need to add ",
    "them again.';"), fixed = TRUE)
  expect_match(js, paste0(
    "document.createTextNode('If it happens again after you reload the page and try once more, ",
    "please email us at '));"), fixed = TRUE)
  # Two earlier wordings of the card must not come back.
  expect_false(grepl("If something did not work as expected", js, fixed = TRUE))
  expect_false(grepl("Uploaded files are not kept", js, fixed = TRUE))
  # The address follows the setting, and the sentence ends in a full stop after it.
  expect_match(js, paste0("a.href='mailto:", .MDB_CONTACT_DEFAULT, "';"), fixed = TRUE)
  expect_match(js, "e.appendChild(document.createTextNode('.'));", fixed = TRUE)
  withr::local_options(mebr.contact = "beta_desk@example.org")
  expect_match(page_js(), "a.href='mailto:beta_desk@example.org';", fixed = TRUE)
})

# ---- the failed-upload message
# -------------------------------------------------------------------

test_that("the failed-upload message asks for another browser or network, then for the facts", {
  withr::local_options(mebr.contact = NULL)
  expect_identical(
    .app_upload_failed_message(),
    paste0("We could not receive your file. Please try again. If the file is in a cloud folder ",
           "(for example OneDrive), please copy it to a folder on your computer first. If it ",
           "still fails, please try another browser or another network (for example without a ",
           "VPN). If none of that helps, please contact the MDB team (", .MDB_CONTACT_DEFAULT,
           ") and tell us which browser you used, when you tried and how large your file is."))
  expect_false(grepl(dash_rx, .app_upload_failed_message()))
})

# ---- the "Receiving your file..." lapse ------------------------------------------------------------

test_that("the lapse: a live watcher has no clock, the others have one", {
  now <- as.POSIXct("2026-10-26 12:00:00", tz = "UTC")
  ago <- function(min) now - min * 60
  lapsed <- function(watch, started, done = NULL, ...)
    .app_upload_pending_lapsed(watch, ago(started), if (!is.null(done)) ago(done), now, ...)
  # The watcher is on: nothing lapses it by time, however long the transfer takes.
  expect_false(lapsed("live", 1))
  expect_false(lapsed("live", 16))
  expect_false(lapsed("live", 600))
  # No watcher (no progress bar): only the long safety cap, from the start. 2 hours by default.
  expect_false(lapsed("none", 16))
  expect_false(lapsed("none", 119))
  expect_true(lapsed("none", 121))
  expect_true(lapsed("none", 16, cap_sec = 15 * 60))
  # The page saw "Upload complete": the file is expected within 15 minutes of that.
  expect_false(lapsed("done", 300, done = 14))
  expect_true(lapsed("done", 300, done = 16))
  # A "done" without its time falls back on the cap from the start.
  expect_false(lapsed("done", 60))
  expect_true(lapsed("done", 130))
})

test_that("the lapse: the page tells the app when its watcher is on and when it saw the upload complete", {
  js <- page_js()
  # One helper, two states, each with the number of the upload they are for.
  expect_match(js, "Shiny.setInputValue('upload_watch',{state:state,gen:window.__mus||0,n:Date.now()},",
               fixed = TRUE)
  expect_match(js, "tell('live');};", fixed = TRUE)
  expect_match(js, "indexOf('Upload complete')===0){stop();tell('done');return;}", fixed = TRUE)
  # Without a bar to watch, nothing is sent: the early return comes before the call.
  expect_match(js, "if(!p||!window.MutationObserver)return;", fixed = TRUE)
  # The upload's number is the one upload_started carries.
  expect_match(js, "window.__mus=(window.__mus||0)+1;", fixed = TRUE)
  expect_match(js, "Shiny.setInputValue('upload_started',window.__mus,", fixed = TRUE)
})

test_that("the lapse: the button keeps its label while the watcher is on, however long, and gives it up on a failure", {
  skip_if_not_installed("bslib")
  got <- new.env()
  shiny::testServer(app_server, {
    session$flushReact()
    session$setInputs(upload_started = 1)
    got$fresh <- isTRUE(upload_pending())
    # No watcher: 20 minutes of quiet do not lapse it, 3 hours do (the safety
    # cap is 2 hours).
    upload_started_at(Sys.time() - 20 * 60)
    got$none_20min <- isTRUE(upload_pending())
    upload_started_at(Sys.time() - 3 * 3600)
    got$none_3h <- isTRUE(upload_pending())
    # The page's watcher is on for this upload: no clock.
    session$setInputs(upload_watch = list(state = "live", gen = 1, n = 1))
    got$live_3h <- isTRUE(upload_pending())
    # A new upload: the earlier upload's report does not count for it.
    session$setInputs(upload_started = 2)
    upload_started_at(Sys.time() - 3 * 3600)
    got$other_upload_3h <- isTRUE(upload_pending())
    session$setInputs(upload_watch = list(state = "live", gen = 2, n = 2))
    got$live2_3h <- isTRUE(upload_pending())
    # The watcher fires (a failed or stalled upload): the label goes and the message shows.
    session$setInputs(upload_failed = list(n = 1))
    got$after_failure <- isTRUE(upload_pending())
    got$issue <- paste(unlist(output$upload_issue), collapse = " ")
  })
  expect_true(got$fresh)
  expect_true(got$none_20min)
  expect_false(got$none_3h)
  expect_true(got$live_3h)
  expect_false(got$other_upload_3h)
  expect_true(got$live2_3h)
  expect_false(got$after_failure)
  expect_match(got$issue, "We could not receive your file.", fixed = TRUE)
})

test_that("the lapse: after 'Upload complete' the file is expected within 15 minutes", {
  skip_if_not_installed("bslib")
  got <- new.env()
  shiny::testServer(app_server, {
    session$flushReact()
    session$setInputs(upload_started = 1)
    session$setInputs(upload_watch = list(state = "live", gen = 1, n = 1))
    session$setInputs(upload_watch = list(state = "done", gen = 1, n = 2))
    got$done_now <- isTRUE(upload_pending())
    upload_watch(list(gen = 1, state = "done", at = Sys.time() - 20 * 60))
    got$done_20min <- isTRUE(upload_pending())
  })
  expect_true(got$done_now)
  expect_false(got$done_20min)
})

# ---- the other texts ----------------------------------------------------------------------------

test_that("the coordinates set to degrees: the approved How to fix, with the EPSG the file declared", {
  skip_if_not_installed("shiny")
  # The general text (the glossary, the exported glossary): the dots stand for the number.
  app_text <- paste0("Please check that your coordinates are longitude and latitude in degrees. If they ",
                     "are really projected metres, please choose \"Build as EPSG:... (metres)\" on the ",
                     "Locations tab instead.")
  pdf_text <- paste0("Please check that your coordinates are longitude and latitude in degrees. If they ",
                     "are really projected metres, please upload your file again and choose \"Build as ",
                     "EPSG:... (metres)\" on the Locations tab.")
  expect_identical(.FLAG_GLOSSARY$GEO_CRS_ADJUSTED$suggestion, app_text)
  expect_identical(unname(.SUGGESTION_AFTER_BUILD["GEO_CRS_ADJUSTED"]), pdf_text)
  for (t in c(app_text, pdf_text)) {
    expect_false(grepl("MDB team|reach out|contact", t))
    expect_false(grepl(dash_rx, t))
  }
  # The number goes in for the dots.
  expect_identical(.crs_adjusted_fix(app_text, 31370L),
                   sub("EPSG:...", "EPSG:31370", app_text, fixed = TRUE))
  expect_identical(.crs_adjusted_fix(app_text, "3035"), sub("EPSG:...", "EPSG:3035", app_text, fixed = TRUE))
  expect_identical(.crs_adjusted_fix(app_text, NA), app_text)
  expect_identical(.crs_adjusted_fix(app_text, "abc"), app_text)
  expect_identical(.crs_adjusted_fix(app_text, 0), app_text)
})

test_that("the coordinates set to degrees: the finding of a file names the EPSG it declared, in each place", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  id <- "CRS_1026"
  mebr:::flush_transformations(id)
  mebr:::record_transformation(id, stage = "apply_crs_wgs84", kind = "coerce_value",
    column = "EPSG", original = "31370", canonical = "4326", n_affected = 1L)
  empty <- list(MISSING = character(0), ERRORS = list())
  rep <- mebr:::.route_geo_adjustments(
    list(METADATA = list(Critical = empty, Major = empty, Minor = empty)), id)
  e <- rep$METADATA$Adjusted$ERRORS$GEO_CRS_ADJUSTED$errors
  expect_identical(e$declared_epsg, "31370")
  # A check (_FLAGS.csv, and so the app) and a build (the PDF and the workbook).
  chk <- mebr:::build_error_table(rep)
  expect_match(chk$Issue, paste0("Fix: Please check that your coordinates are longitude and latitude in ",
    "degrees. If they are really projected metres, please choose \"Build as EPSG:31370 (metres)\" on the ",
    "Locations tab instead."), fixed = TRUE)
  bld <- mebr:::build_error_table(rep, after_build = TRUE)
  expect_match(bld$Issue, paste0("Fix: Please check that your coordinates are longitude and latitude in ",
    "degrees. If they are really projected metres, please upload your file again and choose \"Build as ",
    "EPSG:31370 (metres)\" on the Locations tab."), fixed = TRUE)
  expect_false(any(grepl("EPSG:...", c(chk$Issue, bld$Issue), fixed = TRUE)))
  # The app's card reads the number back from the finding.
  detail <- chk$Issue
  expect_identical(.app_crs_adjusted_fix("GEO_CRS_ADJUSTED", detail),
                   paste0("Please check that your coordinates are longitude and latitude in degrees. If ",
                          "they are really projected metres, please choose \"Build as EPSG:31370 (metres)\" ",
                          "on the Locations tab instead."))
  expect_null(.app_crs_adjusted_fix("GEO_SWAP_ADJUSTED", detail))
  expect_null(.app_crs_adjusted_fix("GEO_CRS_ADJUSTED", "No tail."))
  expect_null(.app_crs_adjusted_fix("GEO_CRS_ADJUSTED", NA_character_))
  sub <- data.frame(sheet = "METADATA", column = "EPSG", severity = "Adjusted",
                    flag_code = "GEO_CRS_ADJUSTED", detail = detail, stringsAsFactors = FALSE)
  card <- flat_text(.flag_card(sub, 1L))
  expect_match(card, "please choose \"Build as EPSG:31370 (metres)\" on the Locations tab instead.",
               fixed = TRUE)
  expect_false(grepl("EPSG:...", card, fixed = TRUE))
  # The example stays on the card; without the number in the finding, the general text shows.
  expect_match(card, "Example:", fixed = TRUE)
  sub$detail <- "Nothing here."
  expect_match(flat_text(.flag_card(sub, 1L)), "Build as EPSG:... (metres)", fixed = TRUE)
  mebr:::flush_transformations(id)
})

test_that("the scaled elevation column: the last sentence is the approved one", {
  last <- "If the values really are as intended, nothing needs to change, and this finding does not block your submission."
  expect_true(endsWith(.FLAG_GLOSSARY$ELEVATION_SCALE_SUSPECTED$suggestion, last))
  f <- validate_elevation(data.frame(RAW_DATA_IDENTIFIER = paste0("R", 1:30), COUNTRY_CODE = "DE",
                                     ELEVATION = rep(c(45000, 60000, 98000), 10),
                                     stringsAsFactors = FALSE))$flags
  s <- f$suggestion[f$flag == "ELEVATION_SCALE_SUSPECTED"]
  expect_true(endsWith(gsub("[[:space:]]+", " ", s), last))
})

test_that("extra sheets left out: the opening sentence is first, the team line is unchanged", {
  op <- "Only the sheets of the submission template are checked and packaged."
  expect_identical(mebr:::.UNPROC_OPENING, op)
  expect_true(startsWith(.FLAG_GLOSSARY$UNPROCESSABLE_SHEETS$description, paste(op, "Some sheets in your file")))
  expect_match(.FLAG_GLOSSARY$UNPROCESSABLE_SHEETS$suggestion, "or contact the MDB team.$")
  sheets <- list(
    Metadata = data.frame(Raw_data_identifier = "R1", Latitude = 50, Longitude = 4, stringsAsFactors = FALSE),
    People = data.frame(Firstname = "A", stringsAsFactors = FALSE),
    `Raw time series data` = data.frame(Raw_data_identifier = "R1", Year = 2020L, Month = 6L, Day = 1:3,
                                        Time = c("00:00", "08:00", "16:00"), T1 = c(5, 6, 7),
                                        stringsAsFactors = FALSE),
    Peat = data.frame(Depth = c(10, 20), Peat_type = c("a", "b"), stringsAsFactors = FALSE),
    Soil = data.frame(Depth = c(10, 20), Kind = c("a", "b"), stringsAsFactors = FALSE))
  one <- mebr:::validate_crossref(sheets[1:4], "D")$flags
  one <- one[one$flag == "UNPROCESSABLE_SHEETS", ]
  expect_true(startsWith(one$description, paste(op, "1 sheet in your file is not part")))
  many <- mebr:::validate_crossref(sheets, "D")$flags
  many <- many[many$flag == "UNPROCESSABLE_SHEETS", ]
  expect_true(startsWith(many$description, paste(op, "2 sheets in your file are not part")))
  expect_match(many$suggestion, "or contact the MDB team.$")
})

test_that("a value not on the list: the approved How to fix, columns with advice keep it before the last sentence", {
  g <- .FLAG_GLOSSARY$SCHEMA_LEVELS_VIOLATION$suggestion
  expect_identical(g, paste0(
    "Replace the value with one from the standard list shown with the finding in the review workbook, ",
    "using the exact spelling from that list (for example 'YES', not 'Y'). Please check spaces, capitals ",
    "and dashes too. If your value is something the list does not have yet, please get in touch with the ",
    "MDB team so it can be added."))
  sp <- mebr:::.flag_glossary_entry("SCHEMA_LEVELS_VIOLATION", "SPECIES_COMPOSITION")$suggestion
  expect_true(endsWith(sp, "please get in touch with the MDB team so it can be added."))
  expect_match(sp, "Please check spaces, capitals and dashes too. Answer Yes or No.", fixed = TRUE)
})

test_that("the rejection PDF's section 2 ends at the template link, without a full stop", {
  src <- readLines(testthat::test_path("..", "..", "inst", "report", "rejection_report.Rmd"),
                   warn = FALSE, encoding = "UTF-8")
  # (There is no full stop after the address, because a trailing dot would end
  # up in the link.)
  expect_length(grep("Please correct your file and upload it again. The submission template, ", src,
                     fixed = TRUE), 1L)
  expect_length(grep("\"with every required sheet, can be downloaded from \",", src, fixed = TRUE), 1L)
  expect_length(grep("\"\\\\url{https://meb-network.com/how-to-submit-data/}\\n\\n\", sep = \"\")", src,
                     fixed = TRUE), 1L)
  expect_false(any(grepl("how-to-submit-data/}.", src, fixed = TRUE)))
  # Only the in-app section 2 is checked. The batch run's curator version (a
  # later chunk) does ask the submitter to get in touch with the MDB team.
  at <- grep("# 2. What to do next", src, fixed = TRUE)
  expect_length(at, 1L)
  sec2 <- src[at:(at + 14L)]
  expect_false(any(grepl("restructure|contact the MDB team|latex_mailto", sec2)))
})


test_that("the template address in the in-app rejection PDF is a link that ends at the slash", {
  skip_on_cran()
  skip_if_not(isTRUE(rmarkdown::pandoc_available()), "pandoc unavailable")
  skip_if(!nzchar(Sys.which("xelatex")) && !nzchar(Sys.which("tectonic")), "no LaTeX engine available")
  rmd <- system.file("report", "rejection_report.Rmd", package = "mebr")
  skip_if_not(nzchar(rmd) && file.exists(rmd))
  diag <- list(identifier = "LinkCheck", detected_at = Sys.time(), first_name_guess = "",
               reason_codes = "missing_timeseries", reasons_curator = "No timeseries sheet detected.",
               reasons_submitter = "The data sheets do not contain a recognisable timeseries structure.",
               sheets_present = list(Metadata = list(cols = c("meta_id", "Licence"), n_rows = 3L)))
  out <- withr::local_tempdir()
  res <- render_rejection_report(diag, output_dir = out, rmd_path = rmd, quiet = TRUE,
                                 contact = "beta_desk@example.org", in_app = TRUE)
  expect_true(isTRUE(res$success), info = res$error)
  # Every link target in the PDF: the annotations sit in compressed object streams.
  raw <- readBin(res$pdf_path, "raw", file.info(res$pdf_path)$size)
  ends   <- grepRaw("endstream", raw, all = TRUE, fixed = TRUE)
  starts <- setdiff(grepRaw("stream", raw, all = TRUE, fixed = TRUE), ends + 3L)
  chunks <- list(rawToChar(raw[raw != as.raw(0)]))
  for (s in starts) {
    b <- s + 6L
    if (raw[b] == as.raw(0x0d)) b <- b + 1L
    if (raw[b] == as.raw(0x0a)) b <- b + 1L
    e <- ends[ends > b][1]
    if (is.na(e)) next
    dec <- tryCatch(memDecompress(raw[b:(e - 1L)], type = "gzip"), error = function(err) NULL)
    if (!is.null(dec)) chunks[[length(chunks) + 1L]] <- rawToChar(dec[dec != as.raw(0)])
  }
  uris <- unique(unlist(lapply(chunks, function(ch)
    regmatches(ch, gregexpr("/URI[[:space:]]*[(][^)]*[)]", ch, useBytes = TRUE))[[1]])))
  expect_true("/URI(https://meb-network.com/how-to-submit-data/)" %in% uris)
  expect_false(any(grepl("how-to-submit-data/[.]", uris)))
})
