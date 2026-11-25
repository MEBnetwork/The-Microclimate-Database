# The Review tab and the review workbook: an uncertain sheet's tick that was part of an Apply is
# settled, a mark quotes the cell as submitted, a species finding on an empty sheet, the copied-series
# banner and the spatial outlier check. The wording is pinned elsewhere; these tests pin behaviour.

skip_if_not_installed("shiny")

html_of <- function(x) paste(as.character(x), collapse = " ")
fw_unc <- function(sheet, named = "SPECIES_DETAILS")
  list(case = "uncertain", sheet = sheet, named = named, severity = "MINOR",
       evidence = list(by_role = list()), excerpt = NULL)
fw_get <- function(rv) function(id) mebr:::.app_answer(rv, id)

# ---- an uncertain sheet's tick that was part of an Apply is settled ----------

test_that("a tick given when an Apply was pressed is settled; any other is still a question", {
  a <- fw_unc("Species details"); b <- fw_unc("Extra traits")
  ka <- mebr:::.app_sheet_ack_key(a); kb <- mebr:::.app_sheet_ack_key(b)
  settled <- mebr:::.app_sheet_acks_settled
  expect_identical(settled(list(), list(), function(id) NULL), logical(0))
  # Ticked, and part of an Apply.
  rv <- list(sheet_detections = list(a), sheet_acks = ka, sheet_acks_applied = ka)
  expect_true(settled(list(a), rv, fw_get(rv)))
  # Ticked, no Apply yet: the card stays a live question.
  rv <- list(sheet_detections = list(a), sheet_acks = ka)
  expect_false(settled(list(a), rv, fw_get(rv)))
  # An Apply, but the tick is not held any more: asked, unticked.
  rv <- list(sheet_detections = list(a), sheet_acks = character(0), sheet_acks_applied = ka)
  expect_false(settled(list(a), rv, fw_get(rv)))
  # The sheet itself changed (retyped): another key, so asked afresh.
  moved <- fw_unc("Species details", named = "VEGETATION_DATA")
  rv <- list(sheet_detections = list(moved), sheet_acks = ka, sheet_acks_applied = ka)
  expect_false(settled(list(moved), rv, fw_get(rv)))
  # One of two.
  rv <- list(sheet_detections = list(b, a), sheet_acks = c(ka, kb), sheet_acks_applied = ka)
  expect_identical(settled(list(b, a), rv, fw_get(rv)), c(FALSE, TRUE))
})

test_that("a settled sheet gets no card and keeps the others' positions", {
  a <- fw_unc("Species details"); b <- fw_unc("Extra traits")
  both <- html_of(mebr:::.app_verify_cards(list(a, b), settled_acks = c(FALSE, FALSE)))
  expect_match(both, "verify_ack_1", fixed = TRUE)
  expect_match(both, "verify_ack_2", fixed = TRUE)
  one <- html_of(mebr:::.app_verify_cards(list(a, b), settled_acks = c(TRUE, FALSE)))
  expect_false(grepl("verify_ack_1", one, fixed = TRUE))
  expect_match(one, "verify_ack_2", fixed = TRUE)          # its id is still its position
  expect_false(grepl("Species details", one, fixed = TRUE))
  # Nothing else to ask: no cards at all.
  expect_null(mebr:::.app_verify_cards(list(a), settled_acks = TRUE))
  # Not told: as before.
  expect_match(html_of(mebr:::.app_verify_cards(list(a))), "verify_ack_1", fixed = TRUE)
})

test_that("a settled sheet is not a checklist item, and its answer is listed among the earlier ones", {
  a <- fw_unc("Species details")
  rv <- list(verdicts = c(DS = "PASS"), sheet_detections = list(a),
             sheet_acks = mebr:::.app_sheet_ack_key(a))
  rec <- mebr:::.app_submitter_confirmations(rv, fw_get(rv), record_geo = FALSE)
  rec <- mebr:::.app_merge_confirmations(NULL, rec)
  ack_words <- "I've checked the ‘Species details’ sheet and want to build the package as it is"
  expect_identical(vapply(rec, `[[`, "", "answer"), ack_words)
  live <- html_of(mebr:::.app_verify_checklist(list(a), unc_on = TRUE, confirmed = rec))
  expect_match(live, "You've confirmed the ‘Species details’ sheet", fixed = TRUE)
  done <- html_of(mebr:::.app_verify_checklist(list(a), unc_on = TRUE, unc_settled = TRUE,
                                               confirmed = rec))
  expect_false(grepl("You've confirmed the ‘Species details’ sheet", done, fixed = TRUE))
  expect_false(grepl("We'll build the package with it as you named it", done, fixed = TRUE))
  expect_match(done, "Confirmed in an earlier step", fixed = TRUE)
  expect_match(done, ack_words, fixed = TRUE)
  # The rule that an earlier answer is not listed while its question is open
  # again still holds: the same sheet, not settled and the tick taken back.
  rv_open <- c(rv, list(sheet_acks_applied = character(0)))
  expect_length(mebr:::.app_earlier_still_settled(rec, rv_open, function(id) NULL), 0L)
  # ... and settled, it is listed (the question is no longer on the page).
  rv_set <- c(rv, list(sheet_acks_applied = mebr:::.app_sheet_ack_key(a)))
  expect_length(mebr:::.app_earlier_still_settled(rec, rv_set, fw_get(rv_set)), 1L)
})

test_that("an Apply makes the ticked uncertain sheet a decision, and a step back gives it back (end to end)", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr", "openxlsx", "withr"))
    skip_if_not_installed(p)
  skip_if_not(file.exists(testthat::test_path("fixtures", "ExamplePass.xlsx")))
  local_app_worker()
  # An uncertain "Species details" sheet and a relative humidity sensor at -15
  # (below ground): the sheet is ticked, then the placement card's fix is
  # applied. After the Apply, neither card is shown: the sensor is above ground,
  # and the sheet's tick has become a decision.
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  wb <- openxlsx::loadWorkbook(fx)
  md <- openxlsx::read.xlsx(wb, sheet = "Metadata", check.names = FALSE, sep.names = " ")
  put <- function(col, value)
    openxlsx::writeData(wb, "Metadata", value, startCol = which(names(md) == col), startRow = 2)
  put("Microclimate_measurement", "Relative_humidity"); put("Unit", "%"); put("Sensor_height", -15)
  openxlsx::removeWorksheet(wb, "Species details")
  openxlsx::addWorksheet(wb, "Species details")
  openxlsx::writeData(wb, "Species details", data.frame(
    Site_id = "DemoPlot1", Latitude = md$Latitude[1], Longitude = md$Longitude[1],
    Elevation = 100, Observation_date_year = 2020, Plot_size = 4,
    Species_name = "Festuca rubra", check.names = FALSE))
  p <- tempfile(fileext = ".xlsx")
  openxlsx::saveWorkbook(wb, p, overwrite = TRUE)
  got <- new.env()
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(name = "Settled.xlsx", size = file.size(p),
                                        type = "", datapath = p, stringsAsFactors = FALSE))
    session$setInputs(check = 1)
    expect_true(pump_until(session, function() run_finished(rv)), info = "the check did not finish")
    got$cases_1 <- vapply(rv$sheet_detections, `[[`, "", "case")
    got$cards_1 <- paste(unlist(output$verify_cards), collapse = " ")
    bind_like_browser(session, input, got$cards_1)
    session$setInputs(heights_unit = "cm", verify_ack_1 = TRUE, verify_hpick_1 = "fix")
    got$checklist_ticked <- paste(unlist(output$verify_checklist), collapse = " ")
    session$setInputs(verify_apply = 1)
    expect_true(pump_until(session, function() run_finished(rv)), info = "the re-check did not finish")
    got$applied <- rv$sheet_acks_applied
    html <- paste(unlist(output$verify_cards), collapse = " ")
    got$bound_2 <- bound_inputs(html)
    bind_like_browser(session, input, html)
    got$cards_2 <- html
    got$checklist_2 <- paste(unlist(output$verify_checklist), collapse = " ")
    # Nothing else is left (the sensor is above ground now), so the build is
    # open but for the Major findings question. The sheet's tick still counts,
    # though its card is gone.
    got$gate_2 <- .app_build_gate_open(rv, function(id) mebr:::.app_answer(rv, id, function(i) input[[i]]),
                                       skip_major = TRUE)
    # A step back takes the Apply back, and the question with it.
    session$setInputs(verify_step_back = 1)
    session$setInputs(confirm_step_back = 1)
    html <- paste(unlist(output$verify_cards), collapse = " ")
    got$bound_3 <- bound_inputs(html)
    got$applied_3 <- rv$sheet_acks_applied
    got$checklist_3 <- paste(unlist(output$verify_checklist), collapse = " ")
    session$close()
  })
  expect_true("uncertain" %in% got$cases_1)
  expect_match(got$cards_1, "verify_ack_1", fixed = TRUE)
  # Ticked, not applied: the row is live.
  expect_match(got$checklist_ticked, "You've confirmed the ‘Species details’ sheet", fixed = TRUE)
  # After the Apply: a decision. No card, no box, no live row; the answer is
  # listed among the earlier ones, and the build still counts the tick.
  expect_length(got$applied, 1L)
  expect_false(grepl("verify_ack_1", got$cards_2, fixed = TRUE))
  expect_false("verify_ack_1" %in% names(got$bound_2))
  expect_false(grepl("Species details", got$cards_2, fixed = TRUE))
  expect_false(grepl("We'll build the package with it as you named it", got$checklist_2, fixed = TRUE))
  expect_match(got$checklist_2, "Confirmed in an earlier step", fixed = TRUE)
  expect_match(got$checklist_2, "want to build the package as it is", fixed = TRUE)
  expect_false(got$gate_2)
  # After the step back: the question is back, ticked as it was.
  expect_length(got$applied_3, 0L)
  expect_identical(got$bound_3[["verify_ack_1"]], TRUE)
  expect_match(got$checklist_3, "You've confirmed the ‘Species details’ sheet", fixed = TRUE)
})

# ---- a mark quotes a flagged value as the cell shows it ----------------------

# The degree sign, and "0.2 %" + the degree sign as it reaches a file that was
# read as Latin-1 and written as UTF-8 again: A-circumflex (U+00C2) before the
# degree sign (U+00B0). Built from the code points, so the test does not depend
# on how this file is saved.
fw_deg <- function() intToUtf8(0xB0L)
fw_garbled <- function() paste0("0.2 %", intToUtf8(0xC2L), intToUtf8(0xB0L), "C")

fw_schema_result <- function(col, rows, values) {
  d <- data.frame(row = as.integer(rows), v = values, error = "Should be a number.",
                  stringsAsFactors = FALSE)
  names(d)[2] <- col
  stats::setNames(list(list(
    flags = data.frame(flag = "schema_numeric", column = col, severity = "MAJOR",
                       stringsAsFactors = FALSE),
    details = stats::setNames(list(d), col))), "D/Metadata")
}

test_that("a mark quotes the cell as submitted when CLEAN only repaired its garbled text", {
  # A degree sign can reach the submitter's file as two characters (a capital A
  # with a circumflex, then the degree sign). The cleaning step (CLEAN) repairs
  # that text before the check runs, but the review workbook shows the cell as
  # submitted, so the mark (the finding's text in the row's _FLAGS_ column)
  # quotes the cell as submitted. It does so only when repairing the cell gives
  # exactly the value the check saw (.quoted_as_submitted in validate_schema.R).
  # Otherwise, and without the submitted sheet, the mark keeps the value the
  # check saw.
  deg <- fw_deg(); garbled <- fw_garbled(); repaired <- paste0("0.2 %", deg, "C")
  five <- paste0("5 %", deg, "C")
  snap <- list(Metadata = data.frame(
    Sensor_accuracy = c("0.1", garbled, repaired, "abc", garbled), stringsAsFactors = FALSE))
  sr <- fw_schema_result("Sensor_accuracy", c(2L, 3L, 4L, 5L),
                         c(repaired, repaired, "abc", five))
  pr <- mebr:::.schema_to_per_row("D", sr, snap)
  expect_identical(pr$flag_code, rep("SCHEMA_NUMERIC_INVALID", 4L))
  expect_identical(pr$detail, c(
    paste0("Should be a number: '", garbled, "'"),     # the cell holds the garbled text
    paste0("Should be a number: '", repaired, "'"),    # a proper degree sign stays as it is
    "Should be a number: 'abc'",
    paste0("Should be a number: '", five, "'")))       # not the same cell once repaired: left alone
  # No sheet to look at: the checked value, as before.
  pr0 <- mebr:::.schema_to_per_row("D", sr, list(Metadata = data.frame()))
  expect_identical(pr0$detail[1], paste0("Should be a number: '", repaired, "'"))
  expect_identical(mebr:::.quoted_as_submitted(repaired, 1L, NULL, "Sensor_accuracy"), repaired)
  # UTF-8 throughout: the degree sign is the two bytes C2 B0, never Latin-1's.
  expect_true(all(validUTF8(pr$detail)))
  b <- charToRaw(enc2utf8(pr$detail[2]))
  expect_identical(b[nchar("Should be a number: '0.2 %", "bytes") + 1:2], as.raw(c(0xc2, 0xb0)))
})

test_that("the review workbook's mark and cell agree for a garbled degree sign (end to end)", {
  skip_on_cran()
  for (p in c("openxlsx", "withr")) skip_if_not_installed(p)
  fx <- test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  garbled <- fw_garbled()
  dir <- withr::local_tempdir(); out <- withr::local_tempdir(); out2 <- withr::local_tempdir()
  wb <- openxlsx::loadWorkbook(fx)
  md <- openxlsx::read.xlsx(wb, "Metadata")
  col <- which(tolower(names(md)) == "sensor_accuracy")
  skip_if(!length(col), "the fixture has no Sensor_accuracy column")
  openxlsx::writeData(wb, "Metadata", garbled, startCol = col, startRow = 2L, colNames = FALSE)
  openxlsx::saveWorkbook(wb, file.path(dir, "ExamplePass.xlsx"))
  utils::capture.output(st <- suppressWarnings(suppressMessages(
    run_pipeline(mdb_config(dir, out, validate_only = TRUE)))))
  id <- names(st$verdicts)[1]
  pr <- mebr:::gather_per_row_issues(
    id, mc_results = st$mc_results, sl_results = st$sl_results,
    hb_results = st$hb_results, schema_results = st$schema_results,
    crossref_results = st$crossref_results, ts_results = st$ts_validate_results,
    geo_results = st$geo_results, report = st$batch_tr$report,
    norm_orig = st$norm_orig, schema = st$schema)
  mk <- pr[pr$flag_code == "SCHEMA_NUMERIC_INVALID" & toupper(pr$column) == "SENSOR_ACCURACY", ]
  expect_identical(nrow(mk), 1L)
  # The workbook shows the cell as submitted, and the mark names that.
  path <- mebr:::export_annotated_one(id, st$norm_orig[[id]], pr, out2, verdict = "FAIL")
  sheets <- openxlsx::getSheetNames(path)
  ms <- sheets[grepl("^metadata$", sheets, ignore.case = TRUE)][1]
  x <- openxlsx::read.xlsx(path, ms, check.names = FALSE, sep.names = " ")
  cell <- x[1, which(tolower(names(x)) == "sensor_accuracy")]
  flags <- x[1, "_FLAGS_"]
  expect_identical(cell, garbled)
  expect_true(grepl(sprintf("Should be a number: '%s'", garbled), flags, fixed = TRUE))
  expect_true(all(validUTF8(c(cell, flags))))
})

# ---- the species finding is emitted and shown ----------------------------------

test_that("a YES to species composition with an empty Vegetation data sheet is a Major finding on the Findings tab", {
  # Species_composition is YES in Metadata, but the Vegetation data sheet is
  # empty.
  meta <- data.frame(RAW_DATA_IDENTIFIER = "R1", SPECIES_COMPOSITION = "YES", SPECIES_TRAIT = "NO",
                     stringsAsFactors = FALSE)
  flags <- mebr:::validate_crossref(list(
    Metadata = meta,
    `Vegetation data` = data.frame(),
    `Species details` = data.frame(SPECIES_NAME = "Festuca rubra", stringsAsFactors = FALSE)))$flags
  hit <- flags[flags$flag == "CROSSREF_SPECIES_DATA_DECLARED_MISSING", , drop = FALSE]
  expect_identical(nrow(hit), 1L)
  expect_identical(toupper(hit$severity), "MAJOR")
  expect_identical(hit$column, "SPECIES_COMPOSITION")
  # And the Findings tab lists it, in the glossary's words.
  fl <- data.frame(identifier = "D", sheet = "METADATA", severity = "Major",
                   flag_code = "CROSSREF_SPECIES_DATA_DECLARED_MISSING", column = "SPECIES_COMPOSITION",
                   detail = NA_character_, stringsAsFactors = FALSE)
  h <- html_of(mebr:::.render_flags_accordion(fl))
  expect_match(h, "CROSSREF_SPECIES_DATA_DECLARED_MISSING", fixed = TRUE)
  expect_match(h, "The Metadata sheet says this submission includes species composition or species trait data, but the sheet that holds it is empty.",
               fixed = TRUE)
})

# ---- the Review tab pointer in the banner --------------------------------------

test_that("copied series alone asks for an answer; beside a repeated identifier the banner still points to the Review tab", {
  dd <- list(list(key = "A|v|B|v", a = "A", b = "B"))
  crit <- function(codes, cols) data.frame(
    severity = "Critical", flag_code = codes, sheet = c("TIMESERIES", "METADATA")[seq_along(codes)],
    column = cols, stringsAsFactors = FALSE)
  base <- list(verdicts = c(X = "FAIL"), dl_kind = NULL, mode = NULL, proc = NULL,
               sheet_detections = list(), unit_detections = list(), licence_detections = list(),
               missing_height_detections = list(), campaign_detections = list(),
               dup_series_detections = dd, geo_transforms = NULL, meta_preview = NULL,
               decimal_restore = FALSE)
  # The copied pairs (TS_DUPLICATE_SERIES: two sensors with the same
  # measurements) are the only Critical.
  case_copies <- c(base, list(flags = crit("TS_DUPLICATE_SERIES", "RAW_DATA_IDENTIFIER")))
  expect_identical(mebr:::.app_answerable_topics(case_copies), "copies")
  expect_true(mebr:::.app_anyway_offered(case_copies))
  expect_match(html_of(mebr:::.banner_action(case_copies)), "Answer on the Review tab", fixed = TRUE)
  # One Raw_data_identifier on two Metadata rows (CROSSREF_DUPLICATE_KEY),
  # beside the copied pairs. The app can clear this finding with its campaign
  # question (whether one logger was used in several campaigns) only when that
  # question covers every repeated identifier. Here the app found no campaign
  # split, so there is no question for it and the submitter has to change the
  # file.
  case_mixed <- c(base, list(flags = crit(c("TS_DUPLICATE_SERIES", "CROSSREF_DUPLICATE_KEY"),
                                    c("RAW_DATA_IDENTIFIER", "Metadata"))))
  expect_length(mebr:::.app_answerable_topics(case_mixed), 0L)
  expect_false(mebr:::.app_anyway_offered(case_mixed))
  act <- mebr:::.banner_action(case_mixed)
  expect_match(html_of(act), "Build report and workbook", fixed = TRUE)
  # The nudge is in the banner text now.
  h <- html_of(attr(act, "body_note"))
  expect_match(h, "One of these you can answer here.", fixed = TRUE)
  expect_match(h, "Tell us about the copied series on the Review tab", fixed = TRUE)
  # The Review tab still asks the one question the app can.
  expect_identical(mebr:::.app_n_answerable_questions(case_mixed), 1L)
})

# ---- the spatial check flags as many rows as stand out --------------------------

test_that("the spatial outlier check flags every row that stands out, not one", {
  set.seed(1)
  near <- data.frame(Latitude = -22 + runif(30, 0, 0.3), Longitude = 15.7 + runif(30, 0, 0.3))
  far  <- data.frame(Latitude = c(-77.50, -77.50, -77.50), Longitude = c(162.50, 162.51, 162.51))
  r <- mebr:::check_spatial_outliers(rbind(near, far), "Latitude", "Longitude")
  expect_identical(r$status, "flag")
  expect_identical(r$issues$outliers$n_flagged, 3L)
  expect_identical(sort(r$issues$outliers$rows), 31:33)
  expect_match(r$issues$outliers$message, "^3 point[(]s[)] farther than ")
  r1 <- mebr:::check_spatial_outliers(rbind(near, far[1, ]), "Latitude", "Longitude")
  expect_identical(r1$issues$outliers$n_flagged, 1L)
  # The spread is worked out from the distinct places: 30 near ones and the far rows'
  # two (or one), and the rows at a flagged place all stand out.
  expect_identical(r$n_places, 32L)
  expect_identical(r$issues$outliers$n_places_flagged, 2L)
  expect_identical(r1$n_places, 31L)
  # The 30 near places are spread over about 30 km, so the rule's own limit is above
  # the 10 km floor, which did not set it.
  expect_false(r$floor_applied)
  expect_gt(r$threshold_km, 10)
})
