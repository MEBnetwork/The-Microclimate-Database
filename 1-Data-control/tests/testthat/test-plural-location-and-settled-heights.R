# The plural location text in the app, the settled height ticks, the heights-unit preview from
# the heights as submitted, the mixed-file nudge in the banner text and the species
# finding's own sentence. These tests pin behaviour and where texts are shown.

skip_if_not_installed("shiny")

html_of <- function(x) paste(as.character(x), collapse = " ")
text <- function(x) trimws(gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", html_of(x))))

# ---- 1. The plural location sentence and advice in the app --------------------------

outlier_flags <- function(n_sites, detail = TRUE) {
  txt <- mebr:::.geo_outlier_text(n_sites)
  fl <- data.frame(sheet = "METADATA", column = "LATITUDE", severity = "Minor",
                   flag_code = "GEO_SPATIAL_OUTLIER", stringsAsFactors = FALSE)
  if (detail) fl$detail <- paste0(txt$description, " Fix: ", txt$suggestion)
  fl
}
sing_s <- paste("One site sits much farther away from the rest of the dataset's sites than",
                "the others do, so it stands out as a possible location error.")
sing_f <- paste("You can check the outlier site's coordinates; if the location is",
                "intentional, it can be left as is.")
plur_s <- paste("Some sites sit much farther away from the rest of the dataset's sites than",
                "the others do, so they stand out as possible location errors.")
plur_f <- paste("You can check the coordinates of the sites that stand out; if the",
                "locations are intentional, they can be left as they are.")

test_that("the Findings card gives the plural sentence and advice for several sites, the singular for one", {
  many <- text(mebr:::.render_flags_accordion(outlier_flags(6L)))
  expect_match(many, plur_s, fixed = TRUE)
  expect_match(many, plur_f, fixed = TRUE)
  expect_false(grepl("One site sits", many, fixed = TRUE))
  expect_false(grepl(sing_f, many, fixed = TRUE))
  one <- text(mebr:::.render_flags_accordion(outlier_flags(1L)))
  expect_match(one, sing_s, fixed = TRUE)
  expect_match(one, sing_f, fixed = TRUE)
  expect_false(grepl("Some sites sit", one, fixed = TRUE))
  # A frame with no detail (a flags file from before) keeps the glossary's text.
  old <- text(mebr:::.render_flags_accordion(outlier_flags(6L, detail = FALSE)))
  expect_match(old, sing_s, fixed = TRUE)
})

test_that("the Locations tab gives the same sentence and advice", {
  many <- text(mebr:::.app_geo_checks_summary(outlier_flags(6L)))
  expect_match(many, plur_s, fixed = TRUE)
  expect_match(many, plur_f, fixed = TRUE)
  expect_false(grepl("One site sits", many, fixed = TRUE))
  one <- text(mebr:::.app_geo_checks_summary(outlier_flags(1L)))
  expect_match(one, sing_s, fixed = TRUE)
  expect_match(one, sing_f, fixed = TRUE)
  old <- text(mebr:::.app_geo_checks_summary(outlier_flags(6L, detail = FALSE)))
  expect_match(old, sing_s, fixed = TRUE)
  # The other checks are as they were: a country mismatch keeps the glossary's line.
  cm <- data.frame(flag_code = "GEO_COUNTRY_MISMATCH", severity = "Major", detail = "x Fix: y",
                   stringsAsFactors = FALSE)
  expect_match(text(mebr:::.app_geo_checks_summary(cm)),
               "The coordinates do not fall inside the country given in COUNTRY_CODE",
               fixed = TRUE)
})

# ---- 2. A height card kept as recorded at an Apply is settled ----------------------

hcard <- function(case, rdis, values, n = length(rdis))
  list(case = case, n = n, rdis = rdis, values = values)

# These tests use the range card, which is kept as recorded with a tick, and the
# placement card, which offers a fix as well. Heights that look like millimetres
# or metres have no card of their own.
test_that("a card answered 'as recorded' when an Apply was pressed is settled; any other is not", {
  a <- hcard("range", "R1", 700); b <- hcard("sign", "R2", 50)
  ka <- mebr:::.app_height_pick_key(a); kb <- mebr:::.app_height_pick_key(b)
  settled <- mebr:::.app_height_acks_settled
  state <- function(cards, picks, applied)
    list(verdicts = c(DS = "PASS"), height_detections = cards, height_picks = picks,
         height_picks_applied = applied)
  verdict <- function(rv, cards) settled(cards, rv, function(id) mebr:::.app_answer(rv, id))
  expect_identical(settled(list(), list(), function(id) NULL), logical(0))
  # Both kept, one of them part of an Apply.
  both <- stats::setNames(c("keep", "keep"), c(ka, kb))
  expect_identical(verdict(state(list(a, b), both, ka), list(a, b)), c(TRUE, FALSE))
  # Kept, no Apply yet: still a live card.
  expect_false(verdict(state(list(a), both[1], character(0)), list(a)))
  # An Apply, but the answer is not "as recorded" any more (taken back).
  expect_false(verdict(state(list(a), NULL, ka), list(a)))
  # The card changed since (other values): another key, asked afresh.
  moved <- hcard("range", "R1", 800)
  expect_false(verdict(state(list(moved),
    stats::setNames("keep", mebr:::.app_height_pick_key(moved)), ka), list(moved)))
  # A card answered "fix" is not settled: the fix is applied, not kept.
  expect_false(verdict(state(list(b), stats::setNames("fix", kb), kb), list(b)))
})

test_that("a settled card gets no live card and no checklist row, and keeps its place for the others", {
  a <- hcard("range", "R1", 700); b <- hcard("sign", "R2", 50)
  both <- html_of(mebr:::.app_verify_cards(list(), height_detections = list(a, b)))
  expect_match(both, "verify_hconf_1", fixed = TRUE)
  expect_match(both, "verify_hpick_2", fixed = TRUE)
  one <- html_of(mebr:::.app_verify_cards(list(), height_detections = list(a, b),
                                          settled_heights = c(TRUE, FALSE)))
  expect_false(grepl("verify_hconf_1", one, fixed = TRUE))
  expect_match(one, "verify_hpick_2", fixed = TRUE)       # its id is still its position
  # Nothing else to ask: no cards at all.
  expect_null(mebr:::.app_verify_cards(list(), height_detections = list(a),
                                       settled_heights = TRUE))
  # The checklist: the row of a settled card is gone, the other's stays.
  live <- text(mebr:::.app_verify_checklist(list(), height_detections = list(a, b),
                                            height_on = c(TRUE, FALSE)))
  expect_match(live, "Sensor height confirmed", fixed = TRUE)
  settled <- text(mebr:::.app_verify_checklist(list(), height_detections = list(a, b),
                                               height_on = c(TRUE, FALSE),
                                               height_settled = c(TRUE, FALSE)))
  expect_false(grepl("Sensor height confirmed", settled, fixed = TRUE))
  expect_match(settled, "Confirm a sensor", fixed = TRUE)        # the placement card's row
  expect_match(settled, "placement", fixed = TRUE)
})

test_that("a settled card's answer is listed among the earlier ones, and its item is no open item", {
  a <- hcard("range", "R1", 700)
  ka <- mebr:::.app_height_pick_key(a)
  rv <- list(verdicts = c(DS = "PASS"), has_heights = TRUE, height_detections = list(a),
             height_picks = stats::setNames("keep", ka), height_picks_applied = ka,
             sheet_detections = list())
  get <- function(id) mebr:::.app_answer(rv, id)
  rec <- mebr:::.app_merge_confirmations(NULL, mebr:::.app_submitter_confirmations(
    rv, get, record_geo = FALSE))
  heights <- Filter(function(e) identical(e$topic, "Sensor heights"), rec)
  expect_length(heights, 1L)
  expect_identical(heights[[1]]$answer, "These heights are correct as recorded")
  # Settled: its question is not on the page, so the earlier list shows it.
  expect_length(mebr:::.app_earlier_still_settled(heights, rv, get), 1L)
  # Not applied: the question is on the page, answered the same way, still listed.
  rv_open <- c(rv[setdiff(names(rv), "height_picks_applied")],
               list(height_picks_applied = character(0)))
  expect_length(mebr:::.app_earlier_still_settled(heights, rv_open,
                  function(id) mebr:::.app_answer(rv_open, id)), 1L)
  # No item on the Review tab for it, settled or not answered.
  items <- mebr:::.app_review_items(rv, get)
  expect_false(any(vapply(items, function(i) grepl("out-of-range heights", i$title),
                          logical(1))))
  rv_open$height_picks <- NULL
  items0 <- mebr:::.app_review_items(rv_open, function(id) mebr:::.app_answer(rv_open, id))
  expect_true(any(vapply(items0, function(i) grepl("out-of-range heights", i$title) &&
                           i$open == 1L, logical(1))))
})

# A file of temperature sensors with the heights given, one per sensor (the
# copies of ExamplePass's first sensor on its time series sheet). `measurement`
# turns a sensor into another sort ("Relative_humidity", read in %).
heights_file <- function(heights, env = parent.frame(), measurement = NULL) {
  skip_if_not_installed("openxlsx")
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  ts_sheet <- "Raw time series data"
  meta <- as.data.frame(readxl::read_excel(fx, sheet = "Metadata"))
  ts <- as.data.frame(readxl::read_excel(fx, sheet = ts_sheet))
  wb <- openxlsx::loadWorkbook(fx)
  n <- length(heights)
  rows <- meta[rep(1L, n), , drop = FALSE]
  rows$meta_id <- seq_len(n)
  rows$Raw_data_identifier <- c(meta$Raw_data_identifier[1],
                                sprintf("DemoPlot1_Temperature%d", seq_len(n)[-1]))
  rows$Sensor_code <- paste0(rows$Sensor_code, c("", seq_len(n)[-1]))
  rows$Sensor_height <- heights
  if (!is.null(measurement)) {
    rows$Microclimate_measurement <- measurement
    rows$Unit <- ifelse(measurement == "Relative_humidity", "%", meta$Unit[1])
  }
  openxlsx::deleteData(wb, "Metadata", cols = seq_len(ncol(meta)), rows = 2:10,
                       gridExpand = TRUE)
  openxlsx::writeData(wb, "Metadata", rows, startRow = 2L, colNames = FALSE)
  all_ts <- do.call(rbind, lapply(rows$Raw_data_identifier, function(r) {
    t <- ts; t$Raw_data_identifier <- r; t }))
  openxlsx::deleteData(wb, ts_sheet, cols = 1:10, rows = 1:60, gridExpand = TRUE)
  openxlsx::writeData(wb, ts_sheet, all_ts)
  if (n > 1L) {
    phdr <- names(openxlsx::read.xlsx(wb, "People", rows = 1:2))
    openxlsx::writeData(wb, "People", sprintf("1-%d", n),
                        startCol = which(phdr == "meta_id"), startRow = 2L, colNames = FALSE)
  }
  p <- file.path(withr::local_tempdir(.local_envir = env), "Heights.xlsx")
  openxlsx::saveWorkbook(wb, p, overwrite = TRUE)
  p
}

test_that("an Apply makes a kept height card a decision, and a step back gives it back (end to end)", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr", "openxlsx", "withr", "readxl"))
    skip_if_not_installed(p)
  skip_if_not(file.exists(testthat::test_path("fixtures", "ExamplePass.xlsx")))
  local_app_worker()
  # A humidity sensor below ground (-15: the placement card) and a temperature
  # sensor at 7 m (700: the range card). The range card kept as recorded, the
  # placement card fixed, in one Apply.
  p <- heights_file(c(-15, 700), measurement = c("Relative_humidity", "Temperature"))
  got <- new.env()
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(name = "Heights.xlsx", size = file.size(p),
                                        type = "", datapath = p, stringsAsFactors = FALSE))
    session$setInputs(check = 1)
    expect_true(pump_until(session, function() run_finished(rv)), info = "the check did not finish")
    got$cases <- vapply(rv$height_detections, `[[`, "", "case")
    got$cards_1 <- paste(unlist(output$verify_cards), collapse = " ")
    bind_like_browser(session, input, got$cards_1)
    j_rng <- match("range", got$cases); j_sgn <- match("sign", got$cases)
    got$ids <- c(range = j_rng, sign = j_sgn)
    do.call(session$setInputs, stats::setNames(list(TRUE, "fix", "cm"),
      c(sprintf("verify_hconf_%d", j_rng), sprintf("verify_hpick_%d", j_sgn), "heights_unit")))
    got$checklist_ticked <- paste(unlist(output$verify_checklist), collapse = " ")
    session$setInputs(verify_apply = 1)
    expect_true(pump_until(session, function() run_finished(rv)), info = "the re-check did not finish")
    got$applied <- rv$height_picks_applied
    got$cases_2 <- vapply(rv$height_detections, `[[`, "", "case")
    html <- paste(unlist(output$verify_cards), collapse = " ")
    bind_like_browser(session, input, html)
    got$cards_2 <- html
    got$checklist_2 <- paste(unlist(output$verify_checklist), collapse = " ")
    got$gate_2 <- mebr:::.app_heights_gate_open(rv, function(id)
      mebr:::.app_answer(rv, id, function(i) input[[i]]))
    # A step back takes the Apply back, and the question with it.
    session$setInputs(verify_step_back = 1)
    session$setInputs(confirm_step_back = 1)
    html <- paste(unlist(output$verify_cards), collapse = " ")
    got$cards_3 <- html
    got$applied_3 <- rv$height_picks_applied
    session$close()
  })
  expect_true(all(c("range", "sign") %in% got$cases))
  id_rng <- sprintf("verify_hconf_%d", got$ids[["range"]])
  expect_match(got$cards_1, id_rng, fixed = TRUE)
  # Answered, not applied: the row is live.
  expect_match(got$checklist_ticked, "Sensor height confirmed", fixed = TRUE)
  # After the Apply: the kept card is a decision. No card, no box, no live row;
  # the answer is listed among the earlier ones; the gate still counts it.
  expect_length(got$applied, 1L)
  expect_true("range" %in% got$cases_2)                   # the question is still asked of the file
  expect_false(grepl(id_rng, got$cards_2, fixed = TRUE))
  expect_false(grepl("outside the usual range", got$cards_2, fixed = TRUE))
  expect_false(grepl("Sensor height confirmed", got$checklist_2, fixed = TRUE))
  expect_match(got$checklist_2, "Confirmed in an earlier step", fixed = TRUE)
  expect_match(got$checklist_2, "These heights are correct as recorded", fixed = TRUE)
  expect_false(got$gate_2)
  # After the step back: the card is back, with its answer as it was.
  expect_length(got$applied_3, 0L)
  expect_match(got$cards_3, id_rng, fixed = TRUE)
})

# ---- 3. The heights-unit preview works from the heights as submitted ---------------

sample_state <- function(now, submitted = now, rows_sub = length(submitted)) {
  mk <- function(h) data.frame(RAW_DATA_IDENTIFIER = paste0("R", seq_along(h)),
                               MICROCLIMATE_MEASUREMENT = "TEMPERATURE", SENSOR_HEIGHT = h,
                               stringsAsFactors = FALSE)
  state <- list(norm = list(data = list(DS = list(Metadata = mk(now)))))
  if (!is.null(submitted))
    state$state_after_clean <- list(norm = list(data = list(DS = list(Metadata =
      mk(submitted)[seq_len(rows_sub), , drop = FALSE]))))
  state
}

test_that("the sample keeps the heights as submitted beside the heights now", {
  # A card's conversion already applied: -0.2 m is -20 cm now.
  s <- mebr:::.app_metadata_height_sample(sample_state(c(-20, -10, 2), c(-0.2, -0.1, 2)), "DS")
  expect_identical(s$Height, c(-20, -10, 2))
  expect_identical(s$Submitted, c(-0.2, -0.1, 2))
  # The preview reads what each unit would do from the values as submitted.
  h <- text(mebr:::.app_height_unit_preview(s, 3L))
  expect_match(h, "-0.2 -20 -0.02", fixed = TRUE)           # cm, metres x100, mm /10
  expect_false(grepl("-2000", h, fixed = TRUE))
  # The summary of an applied conversion shows the heights now.
  conv <- text(mebr:::.app_height_table(s, 3L, highlight = FALSE, height_label = "Centimetres"))
  expect_match(conv, "-20", fixed = TRUE)
  expect_false(grepl("-0.2", conv, fixed = TRUE))
  # Without the state as clean left it, or for rows that do not match, the heights
  # now are the only ones there are, as before.
  s0 <- mebr:::.app_metadata_height_sample(sample_state(c(-20, 2), NULL), "DS")
  expect_identical(s0$Submitted, s0$Height)
  s1 <- mebr:::.app_metadata_height_sample(sample_state(c(-20, 2), c(-0.2, 2, 5), rows_sub = 3L), "DS")
  expect_identical(s1$Submitted, s1$Height)
  # The "cannot be millimetres" check reads the heights as submitted too.
  expect_identical(attr(s, "not_mm"), mebr:::.dh_not_mm_height(c(-0.2, -0.1, 2)))
})

test_that("a card-only Apply leaves the unit preview on the heights as submitted (end to end)", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr", "openxlsx", "withr", "readxl"))
    skip_if_not_installed(p)
  skip_if_not(file.exists(testthat::test_path("fixtures", "ExamplePass.xlsx")))
  local_app_worker()
  # A humidity sensor at -15 (a card: below ground) and a temperature sensor at
  # 2, so the unit question is asked as well. The card's fix moves a height
  # across the surface and leaves the unit question open, with the preview to
  # read from the heights as submitted.
  p <- heights_file(c(-15, 2), measurement = c("Relative_humidity", "Temperature"))
  got <- new.env()
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(name = "Heights.xlsx", size = file.size(p),
                                        type = "", datapath = p, stringsAsFactors = FALSE))
    session$setInputs(check = 1)
    expect_true(pump_until(session, function() run_finished(rv)), info = "the check did not finish")
    got$cases <- vapply(rv$height_detections, `[[`, "", "case")
    got$sample_1 <- rv$height_sample
    bind_like_browser(session, input, paste(unlist(output$verify_cards), collapse = " "))
    session$setInputs(verify_hpick_1 = "fix")
    session$setInputs(verify_apply = 1)
    expect_true(pump_until(session, function() run_finished(rv)), info = "the re-check did not finish")
    got$sample_2 <- rv$height_sample
    got$cards_2 <- paste(unlist(output$verify_cards), collapse = " ")
    session$close()
  })
  expect_identical(got$cases, "sign")
  expect_identical(got$sample_1$Height, c(-15, 2))
  # After the card's move the heights now are 15 and 2, and the sample still
  # has the heights as submitted for the preview.
  expect_identical(got$sample_2$Height, c(15, 2))
  expect_identical(got$sample_2$Submitted, c(-15, 2))
  pv <- text(got$cards_2)
  expect_match(pv, "-15 -1500 -1.5", fixed = TRUE)
  expect_false(grepl("1500 1.5", pv, fixed = TRUE))
})

# ---- 4. The mixed-file nudge in the banner text ------------------------------------

test_that("the nudge to the Review tab is in the banner text under the subtitle, in the same words", {
  skip_if_not_installed("xml2")
  dd <- list(list(key = "A|v|B|v", a = "A", b = "B"))
  crit <- data.frame(
    severity = "Critical", flag_code = c("TS_DUPLICATE_SERIES", "CROSSREF_DUPLICATE_KEY"),
    sheet = c("TIMESERIES", "METADATA"), column = c("RAW_DATA_IDENTIFIER", "Metadata"),
    stringsAsFactors = FALSE)
  rv <- list(verdicts = c(X = "FAIL"), dl_kind = NULL, mode = NULL, proc = NULL,
             sheet_detections = list(), unit_detections = list(), licence_detections = list(),
             missing_height_detections = list(), campaign_detections = list(),
             dup_series_detections = dd, geo_transforms = NULL, meta_preview = NULL,
             decimal_restore = FALSE, flags = crit)
  h <- html_of(mebr:::.render_verdict_banner(rv, uncertain_acked = TRUE))
  d <- xml2::read_html(paste0("<html><body>", h, "</body></html>"))
  one <- function(xp) xml2::xml_find_all(d, xp)
  note <- one("//div[contains(@class,'ab-body')]/div[contains(@class,'ab-body-note')]")
  expect_length(note, 1L)
  # The note's words, in full.
  expect_identical(trimws(gsub("[[:space:]]+", " ", xml2::xml_text(note))),
    paste("One of these you can answer here. Tell us about the copied series on the",
          "Review tab , then check again."))
  # Under the subtitle, before the Critical chips.
  kids <- xml2::xml_name(xml2::xml_children(one("//div[contains(@class,'ab-body')]")[[1]]))
  cls <- xml2::xml_attr(xml2::xml_children(one("//div[contains(@class,'ab-body')]")[[1]]), "class")
  expect_true(which(cls == "ab-body-note") == which(kids == "p" & cls == "ab-p") + 1L)
  # The note is not in the side column, where the "Build report and workbook"
  # button stays.
  expect_length(one("//div[contains(@class,'ab-side')]//*[contains(text(),'answer here')]"), 0L)
  expect_length(one("//div[contains(@class,'ab-side')]//button[contains(., 'Build report and workbook')]"), 1L)
  # The link still goes to the Review tab.
  expect_length(xml2::xml_find_all(note, ".//a[@data-tab='Verify']"), 1L)
  # Nothing to nudge to: no note, and not on a rejected file.
  rv$dup_series_detections <- list()
  expect_length(xml2::xml_find_all(xml2::read_html(paste0("<html><body>",
    html_of(mebr:::.render_verdict_banner(rv, uncertain_acked = TRUE)), "</body></html>")),
    "//div[contains(@class,'ab-body-note')]"), 0L)
})

# ---- 5. The species finding shows its own sentence ----------------------------------

test_that("the species finding's card shows its own sentence, naming the sheet, in place of the general line", {
  meta <- data.frame(RAW_DATA_IDENTIFIER = "R1", SPECIES_COMPOSITION = "YES", SPECIES_TRAIT = "YES",
                     stringsAsFactors = FALSE)
  flags <- mebr:::validate_crossref(list(
    Metadata = meta, `Vegetation data` = data.frame(), `Species details` = data.frame()))$flags
  hit <- flags[flags$flag == "CROSSREF_SPECIES_DATA_DECLARED_MISSING", , drop = FALSE]
  expect_identical(nrow(hit), 2L)
  fl <- data.frame(identifier = "D", sheet = "METADATA", severity = "Major",
                   flag_code = "CROSSREF_SPECIES_DATA_DECLARED_MISSING", column = hit$column,
                   detail = paste0(hit$description, " Fix: ", hit$suggestion),
                   stringsAsFactors = FALSE)
  h <- text(mebr:::.render_flags_accordion(fl))
  expect_match(h, paste("The Metadata sheet answers YES to SPECIES_COMPOSITION, but the",
                        "'Vegetation data' sheet, which holds which species are present, has no",
                        "records in this submission."), fixed = TRUE)
  expect_match(h, paste("The Metadata sheet answers YES to SPECIES_TRAIT, but the 'Species details'",
                        "sheet, which holds the measured species traits, has no records in this",
                        "submission."), fixed = TRUE)
  # Not the general line, and not the sentence twice; the advice stays.
  expect_false(grepl("A sheet with nothing under its header is left out", h, fixed = TRUE))
  expect_identical(lengths(regmatches(h, gregexpr("answers YES to SPECIES_COMPOSITION", h,
                                                  fixed = TRUE))), 1L)
  expect_match(h, "Add the species data to the sheet named in the finding", fixed = TRUE)
  # Without a detail the general line stays; other findings are untouched.
  fl0 <- fl[1, ]; fl0$detail <- NA_character_
  expect_match(text(mebr:::.render_flags_accordion(fl0)),
               "The Metadata sheet says this submission includes species composition", fixed = TRUE)
  expect_null(mebr:::.app_card_sentence("MC_UNIT_MISSING", "Row 4 has no unit. Fix: x"))
  expect_identical(mebr:::.app_card_sentence("CROSSREF_SPECIES_DATA_DECLARED_MISSING", "S. Fix: y"), "S.")
})

# ---- 6. The record's scope line -----------------------------------------------------

test_that("the scope line of a report built with changes applied says the sheets still show the data as sent", {
  applied <- paste("No package was built. The report and workbook give the findings for",
                   "your data with the changes you chose applied. The workbook's sheets",
                   "still show your data as you sent it.")
  as_sent <- "No package was built. The report and workbook describe your data as you sent it."
  scope <- function(rv, ...) {
    rec <- mebr:::.app_submitter_confirmations(rv, function(id) NULL, ...)
    s <- Filter(function(e) identical(e$class, "scope") &&
                  identical(e$topic, mebr:::.APP_BUILD_TOPIC) &&
                  identical(e$answer, "The report and workbook only"), rec)
    if (length(s)) s[[1]]$asked else NULL
  }
  rv <- list(verdicts = c(X = "PASS"), geo_decision = "swapped")
  # The answers kept after an Apply.
  expect_identical(scope(rv, review = TRUE, keep_answers = TRUE), applied)
  # A coordinate answer that changes the data, applied by a report built without
  # the answers waiting on Apply.
  expect_identical(scope(rv, review = TRUE, keep_answers = FALSE, geo_as_sent = FALSE,
                         geo_case = "swap_optional", apply_swap = TRUE), applied)
  # A coordinate answer that changes nothing, or none: the data as sent, as it was.
  rv_m <- list(verdicts = c(X = "PASS"), geo_decision = "confirmed",
               flags = data.frame(flag_code = "GEO_COUNTRY_MISMATCH", severity = "Major"))
  expect_identical(scope(rv_m, review = TRUE, keep_answers = FALSE, geo_as_sent = FALSE,
                         geo_case = "mismatch_only"), as_sent)
  expect_identical(scope(list(verdicts = c(X = "PASS")), review = TRUE, keep_answers = FALSE,
                         geo_as_sent = TRUE), as_sent)
  expect_identical(scope(list(verdicts = c(X = "PASS")), review = TRUE), as_sent)
  # No report-only build: no such line.
  expect_null(scope(rv, review = FALSE))
  # The old sentence is nowhere.
  expect_false(grepl("describe your data with the changes", applied, fixed = TRUE))
})
