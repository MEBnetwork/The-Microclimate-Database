# These tests check wording on and around the Review tab:
# - the checklist opens with "Confirm the items below, then re-check." only when
#   an answer needs "Apply and re-check" (e.g., metres as the unit of the sensor
#   heights);
# - the banner says "Tell us the unit of your sensor heights on the Review tab."
#   when the unit is the only open question, and counts the open questions;
# - the texts about missing heights speak of one sensor when only one has no
#   height (e.g., "You can enter its height there");
# - the how-to on the Findings tab says "This Critical finding" or "These
#   Critical findings" by the count, and "for it" or "for them" where nothing in
#   the file needs to change;
# - the card that asks for missing heights mentions a radiation shield question
#   only where a height above 0 can be entered, not when it covers soil sensors,
#   because the app refuses a height above 0 there;
# - the how-to for TS_REGIME_CHANGE_AMPLITUDE points to the Temperature findings
#   tab of the review workbook, and mentions the Timeseries findings chart only
#   as a condition, because most sensors with this finding have none;
# - the message about heights that look like metres is part of the unit question
#   and counts sensors the same way everywhere (e.g., three sensors at -0.2,
#   -0.2 and -0.1 read "3 sensor heights", not "2").

skip_if_not_installed("shiny")

html_of <- function(x) paste(as.character(x), collapse = " ")
txt_of <- function(x) gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", html_of(x)))

test_that("the checklist says 'then re-check' only when something needs one", {
  unc <- list(case = "uncertain", sheet = "Species details", named = "SPECIES_DETAILS")
  intro <- function(...) txt_of(mebr:::.app_verify_checklist(list(unc), all_pass = TRUE, ...))
  # A sheet to tick and the sensor-height unit to give: neither needs Apply.
  plain <- intro(has_heights = TRUE)
  expect_match(plain, "Confirm the items below. Where an item needs a change", fixed = TRUE)
  expect_false(grepl("then re-check", plain, fixed = TRUE))
  expect_false(grepl("then re-check", intro(has_heights = TRUE, unit = "cm"), fixed = TRUE))
  # Metres is converted by Apply and re-check.
  expect_match(intro(has_heights = TRUE, unit = "metres"),
               "Confirm the items below, then re-check.", fixed = TRUE)
  # So is a unit question, a sheet type, or a card's fix.
  ud <- list(list(measurement = "SOIL_MOISTURE", state = "blank"))
  expect_match(intro(unit_detections = ud, unit_picks = ""),
               "Confirm the items below, then re-check.", fixed = TRUE)
  mis <- list(case = "mislabel", sheet = "Odd", named = "SPECIES_DETAILS",
              detected = "VEGETATION_METADATA")
  expect_match(txt_of(mebr:::.app_verify_checklist(list(mis), all_pass = TRUE)),
               "then re-check", fixed = TRUE)
  sgn <- list(case = "sign", values = 50, n = 1L, measurements = "SOIL_MOISTURE")
  expect_false(grepl("then re-check", intro(height_detections = list(sgn),
                                            height_on = TRUE), fixed = TRUE))
  expect_match(intro(height_detections = list(sgn), height_conv = TRUE),
               "then re-check", fixed = TRUE)
})

banner_rv <- function(verdict = "PASS") list(
  dl_kind = NULL, proc = NULL, mode = NULL, build_note = NULL,
  verdicts = c(X = verdict), sheet_detections = list(), has_heights = TRUE,
  height_detections = list(), unit_detections = list(), licence_detections = list(),
  missing_height_detections = list(), geo_transforms = NULL, meta_preview = NULL,
  decimal_restore = FALSE,
  flags = data.frame(severity = character(0), flag_code = character(0),
                     sheet = character(0), column = character(0),
                     stringsAsFactors = FALSE))
subtitle <- function(rv, ...) {
  h <- html_of(mebr:::.render_verdict_banner(rv, uncertain_acked = TRUE, ...))
  sub("^.*<p class=\"ab-p\">([^<]*)</p>.*$", "\\1", h)
}

test_that("the height banner names as many questions as are open", {
  rv <- banner_rv()
  expect_match(subtitle(rv, heights_confirmed = FALSE,
                        heights_open = c(cards = 0L, unit = 1L)),
               "Tell us the unit of your sensor heights on the Review tab.", fixed = TRUE)
  expect_match(subtitle(rv, heights_confirmed = FALSE,
                        heights_open = c(cards = 1L, unit = 0L)),
               "Answer the sensor height question on the Review tab.", fixed = TRUE)
  expect_match(subtitle(rv, heights_confirmed = FALSE,
                        heights_open = c(cards = 2L, unit = 1L)),
               "Answer the sensor height questions on the Review tab.", fixed = TRUE)
  # The counts the banner is given are the gate's own.
  hd <- list(list(case = "range", values = 700, n = 1L, rdis = "R1"))
  rv$height_detections <- hd
  gets <- function(...) { v <- list(...); function(id) if (id %in% names(v)) v[[id]] else NULL }
  expect_identical(mebr:::.app_heights_open(rv, gets()), c(cards = 1L, unit = 1L))
  expect_identical(mebr:::.app_heights_open(rv, gets(heights_unit = "cm")),
                   c(cards = 1L, unit = 0L))
  expect_identical(mebr:::.app_heights_open(rv, gets(heights_unit = "cm", verify_hconf_1 = TRUE)),
                   c(cards = 0L, unit = 0L))
  expect_false(mebr:::.app_heights_gate_open(rv, gets(heights_unit = "cm", verify_hconf_1 = TRUE)))
})

test_that("the height banner does not ask again for an answer waiting for Apply", {
  # Some height answers only take effect at "Apply and re-check": metres or
  # millimetres as the unit of the sensor heights, or the fix a height card
  # offers. Until then nothing is converted, so the height gate (which keeps the
  # build locked until every height question is settled) still counts these
  # answers as open. When nothing else about the heights is open, the banner
  # says "Apply your sensor height answers on the Review tab." instead of asking
  # for these answers again ("Tell us the unit" or "Answer the sensor height
  # question"). Otherwise it asks for what is still open, e.g., the unit when a
  # card's fix waits but the unit has not been given.
  rv <- banner_rv()
  gets <- function(...) { v <- list(...); function(id) if (id %in% names(v)) v[[id]] else NULL }
  expect_identical(mebr:::.app_heights_staged(rv, gets(heights_unit = "metres")),
                   c(cards = 0L, unit = 1L))
  expect_identical(mebr:::.app_heights_staged(rv, gets(heights_unit = "cm")),
                   c(cards = 0L, unit = 0L))
  sgn <- list(case = "sign", values = -15, n = 2L, rdis = c("R1", "R2"),
              measurements = "RELATIVE_HUMIDITY")
  rv$height_detections <- list(sgn)
  expect_identical(mebr:::.app_heights_staged(rv, gets(heights_unit = "cm",
                                                       verify_hpick_1 = "fix")),
                   c(cards = 1L, unit = 0L))
  expect_identical(mebr:::.app_heights_staged(rv, gets(verify_hpick_1 = "keep")),
                   c(cards = 0L, unit = 0L))
  staged <- function(open, st) structure(open, staged = st)
  only_apply <- "No Critical findings. Apply your sensor height answers on the Review tab."
  expect_match(subtitle(banner_rv(), heights_confirmed = FALSE,
                        heights_open = staged(c(cards = 0L, unit = 1L), c(cards = 0L, unit = 1L))),
               only_apply, fixed = TRUE)
  expect_match(subtitle(banner_rv(), heights_confirmed = FALSE,
                        heights_open = staged(c(cards = 1L, unit = 0L), c(cards = 1L, unit = 0L))),
               only_apply, fixed = TRUE)
  # A card's fix waiting, the unit not given: the unit is what is asked.
  expect_match(subtitle(banner_rv(), heights_confirmed = FALSE,
                        heights_open = staged(c(cards = 1L, unit = 1L), c(cards = 1L, unit = 0L))),
               "Tell us the unit of your sensor heights on the Review tab.", fixed = TRUE)
})

test_that("in the app, metres or a card's fix picked reads as waiting for Apply", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT")) skip_if_not_installed(p)
  got <- new.env()
  shiny::testServer(app_server, {
    r <- banner_rv()
    for (nm in names(r)) rv[[nm]] <- r[[nm]]
    session$flushReact()
    session$setInputs(heights_unit = "metres")
    got$metres <- txt_of(unlist(output$verdict_banner))
    rv$height_detections <- list(list(case = "sign", values = -15, n = 2L,
                                      rdis = c("R1", "R2"),
                                      measurements = "RELATIVE_HUMIDITY"))
    session$flushReact()
    session$setInputs(heights_unit = "cm", verify_hpick_1 = "fix")
    got$fix <- txt_of(unlist(output$verdict_banner))
    session$close()
  })
  for (b in list(got$metres, got$fix)) {
    expect_match(b, "Apply your sensor height answers on the Review tab.", fixed = TRUE)
    expect_match(b, "Your sensor height answers are ready to apply.", fixed = TRUE)
    expect_false(grepl("Tell us the unit", b, fixed = TRUE))
    expect_false(grepl("Answer the sensor height", b, fixed = TRUE))
  }
})

test_that("the height banner in the app says 'the unit' when that is all that is open", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT")) skip_if_not_installed(p)
  got <- new.env()
  shiny::testServer(app_server, {
    r <- banner_rv()
    for (nm in names(r)) rv[[nm]] <- r[[nm]]
    session$flushReact()
    got$banner <- txt_of(unlist(output$verdict_banner))
    got$checklist <- txt_of(unlist(output$verify_checklist))
    session$close()
  })
  expect_match(got$banner, "Tell us the unit of your sensor heights on the Review tab.",
               fixed = TRUE)
  expect_false(grepl("questions", got$banner, fixed = TRUE))
  expect_match(got$checklist, "Confirm the items below. Where", fixed = TRUE)
})

test_that("one sensor with no height is not told about sensors that sit apart", {
  q <- function(n) list(list(n = n, types = c(TEMPERATURE = n), side = "any",
                             n_shield_open = 0L))
  rv <- banner_rv("FAIL")
  rv$flags <- data.frame(severity = "Critical", flag_code = "MC_HEIGHT_MISSING",
                         sheet = "METADATA", column = "SENSOR_HEIGHT",
                         stringsAsFactors = FALSE)
  rv$missing_height_detections <- q(1L)
  one <- subtitle(rv)
  expect_match(one, "by answering a question on the Review tab.", fixed = TRUE)
  expect_false(grepl("do not all sit at one height", one, fixed = TRUE))
  rv$missing_height_detections <- q(5L)
  expect_match(subtitle(rv), "If your sensors with no height do not all sit at one height",
               fixed = TRUE)
  how <- function(n) txt_of(mebr:::.app_findings_howto(rv$flags, rv$verdicts,
                                                       answerable = "height", n_height = n))
  expect_match(how(1L), "You can enter its height there, or add it to your file and upload it again.",
               fixed = TRUE)
  expect_false(grepl("the sensors with no height", how(1L), fixed = TRUE))
  expect_match(how(5L), "If the sensors with no height all sit at one height", fixed = TRUE)
  # The lead above it reads in the singular too. Otherwise, one Critical on one
  # sensor would read "These Critical findings are about the height of some of
  # your sensors. You can enter its height there".
  expect_match(how(1L), "This Critical finding is about the height of one of your sensors.",
               fixed = TRUE)
  expect_false(grepl("some of your sensors", how(1L), fixed = TRUE))
  expect_false(grepl("These Critical findings", how(1L), fixed = TRUE))
  expect_match(how(5L), "This Critical finding is about the height of some of your sensors.",
               fixed = TRUE)
  rv$flags <- rbind(rv$flags, rv$flags)
  expect_match(how(5L), "These Critical findings are about the height of some of your sensors.",
               fixed = TRUE)
  # Without the height, one finding is "it", several "them".
  unit1 <- data.frame(severity = "Critical", flag_code = "MC_UNIT_MISSING",
                      stringsAsFactors = FALSE)
  u <- function(fl) txt_of(mebr:::.app_findings_howto(fl, c(X = "FAIL"), answerable = "unit"))
  expect_match(u(unit1), paste("This Critical finding is about the unit of some of your",
                               "values, so nothing in your file needs to change for it."),
               fixed = TRUE)
  expect_match(u(rbind(unit1, unit1)),
               paste("These Critical findings are about the unit of some of your values,",
                     "so nothing in your file needs to change for them."), fixed = TRUE)
})

test_that("the shield note is shown only where a height above 0 can be entered", {
  d <- list(n = 68L, types = c(TEMPERATURE = 51L, SOIL_MOISTURE = 17L),
            n_shield_open = 51L, side = "below")
  expect_false(grepl("If you enter a height above 0",
                     html_of(mebr:::.app_verify_card_missing_height(d)), fixed = TRUE))
  d$types <- c(TEMPERATURE = 68L); d$side <- "any"
  expect_match(html_of(mebr:::.app_verify_card_missing_height(d)),
               "If you enter a height above 0", fixed = TRUE)
})

test_that("the regime-change how-to sends the reader where every shift is listed", {
  g <- mebr:::.FLAG_GLOSSARY$TS_REGIME_CHANGE_AMPLITUDE$suggestion
  expect_match(g, "Temperature findings tab of the review workbook", fixed = TRUE)
  expect_false(grepl("look at this sensor's plot", g, fixed = TRUE))
  expect_match(g, "If the sensor also has a plot on the Timeseries findings tab", fixed = TRUE)
})

test_that("a height card counts sensors in one way, everywhere on it", {
  md <- data.frame(RAW_DATA_IDENTIFIER = c("SWC_20cm_P1", "SWC_20cm_P2", "TS_10cm"),
                   MICROCLIMATE_MEASUREMENT = c("SOIL_MOISTURE", "SOIL_MOISTURE", "TEMPERATURE"),
                   SENSOR_HEIGHT = c(-0.2, -0.2, -0.1), stringsAsFactors = FALSE)
  d <- mebr:::detect_height_confirmations(md)[[1]]
  expect_identical(d$case, "unit_m")
  expect_match(d$message, "^3 sensor heights [(]from -0.2 to -0.1 cm[)] are under 1 cm")
  # The heights that look like metres have no card of their own: the unit
  # question shows the same sentence, with the same count of sensors.
  h <- txt_of(mebr:::.app_verify_cm_confirm_card(NULL, hints = list(d)))
  expect_match(h, "3 sensor heights (from -0.2 to -0.1 cm) are under 1 cm. They look like metres",
               fixed = TRUE)
  expect_false(grepl("2 sensor heights", h, fixed = TRUE))
  expect_false(grepl("Some sensor heights look like metres", h, fixed = TRUE))   # no card title
  # Three sensors at one height are three, not "a sensor height".
  md$SENSOR_HEIGHT <- -0.2
  d <- mebr:::detect_height_confirmations(md)[[1]]
  expect_match(d$message, "^3 sensor heights of -0.2 cm are under 1 cm")
  expect_match(txt_of(mebr:::.app_verify_cm_confirm_card(NULL, hints = list(d))),
               "3 sensor heights of -0.2 cm are under 1 cm", fixed = TRUE)
  # One sensor reads in the singular.
  d1 <- mebr:::detect_height_confirmations(md[1, ])[[1]]
  expect_match(d1$message, "^A sensor height of -0.2 cm is under 1 cm")
  # Six soil probes recorded above ground at one height.
  s <- mebr:::detect_height_confirmations(data.frame(
    RAW_DATA_IDENTIFIER = paste0("R", 1:6), MICROCLIMATE_MEASUREMENT = "SOIL_MOISTURE",
    SENSOR_HEIGHT = 50, stringsAsFactors = FALSE))[[1]]
  expect_match(s$message, "^6 soil moisture sensors are recorded at 50 cm [(]above ground[)]")
})

# When the submitter agrees that a sheet is the type its columns match (e.g., a
# sheet named "Vegetation data" whose columns are those of Vegetation metadata),
# the record of the submitter's answers names that type in plain words: "Treat
# the 'Vegetation data' sheet as Vegetation metadata." The Review tab and
# section 6 of the PDF report show this record. This prevents it from showing
# the internal sheet type (e.g., VEGETATION_METADATA) or the word "Package",
# which is wrong where no package is built.
test_that("a sheet answer reads in the record with a readable sheet type", {
  rv <- list(verdicts = c(X = "FAIL"), sheet_detections = list(), flags = NULL)
  rec <- mebr:::.app_submitter_confirmations(rv, function(id) NULL,
    sheet_reclassify = c("Vegetation data" = "VEGETATION_METADATA",
                         "Vegetation metadata" = "VEGETATION_DATA"))
  expect_length(rec, 2L)
  expect_identical(rec[[1]]$asked,
                   "Treat the 'Vegetation data' sheet as Vegetation metadata.")
  expect_identical(rec[[2]]$asked,
                   "Treat the 'Vegetation metadata' sheet as Vegetation data.")
  expect_identical(rec[[1]]$question, paste("The 'Vegetation data' sheet looks like a",
    "different type than its name. Treat it as the type its columns match?"))
  shown <- unlist(lapply(rec, `[`, c("topic", "subject", "question", "answer", "asked")))
  expect_false(any(grepl("VEGETATION_|Package", shown)))
  # The entry's stage stays reclassify_sheet: the report looks for that stage in
  # the transformation log to tell whether the change was applied.
  expect_identical(rec[[1]]$stage, "reclassify_sheet")
})

# Where no package is built, the record of the submitter's answers does not say
# that one was. The test checks the record an Apply writes (listed on the Review
# tab under "Confirmed in an earlier step") and the one in a report and workbook
# built with the answers kept. Neither says "before packaging" for a removed
# sheet or "were packaged" for the sensor heights, which would contradict the
# report's own "No package was built."
#
# A coordinate answer keeps its "packaged" wording only in a package build of a
# file where every verdict is PASS, as in this test.
test_that("a record says nothing was packaged where no package is built", {
  hd <- list(list(case = "range", values = 700, n = 1L, rdis = "R1"))
  rv <- list(verdicts = c(X = "PASS"), has_heights = TRUE, height_detections = hd,
             sheet_detections = list(list(case = "uncertain", sheet = "Notes")),
             flags = NULL)
  get <- function(id) switch(id, heights_unit = "cm", verify_hconf_1 = TRUE,
                             verify_ack_1 = TRUE, NULL)
  said <- function(rec) {
    rec <- Filter(function(e) !identical(e$class, "scope"), rec)
    vapply(rec, `[[`, "", "asked")
  }
  # An Apply, and a report and workbook built with the answers kept.
  apply <- mebr:::.app_submitter_confirmations(rv, get, record_geo = FALSE,
                                               sheet_drop = "Vegetation metadata")
  report <- mebr:::.app_submitter_confirmations(rv, get, review = TRUE, keep_answers = TRUE,
                                                sheet_drop = "Vegetation metadata")
  for (rec in list(apply, report)) {
    expect_length(said(rec), 4L)
    expect_false(any(grepl("packag", said(rec), ignore.case = TRUE)))
  }
  expect_setequal(said(report), c(
    "Remove the 'Vegetation metadata' sheet.",
    "No change. Your sensor heights are kept as you submitted them.",
    "No change. These sensor heights are kept as you submitted them.",
    "No change. The 'Notes' sheet keeps the name you gave it."))
  # With a fix chosen for some flagged heights (here a sign flip), the
  # centimetres answer says the heights are kept as submitted apart from those
  # the submitter chose to change.
  rv$sensor_height_convert <- "sign_flip"
  rec <- mebr:::.app_submitter_confirmations(rv, get, review = TRUE, keep_answers = TRUE)
  cm <- Filter(function(e) identical(e$answer, "Centimetres"), rec)[[1]]
  expect_identical(cm$asked, paste("No change to the unit. Apart from the flagged heights",
    "you chose to change, your sensor heights are kept as you submitted them."))

  # Each coordinate answer, on a report and workbook built with the answers kept.
  flag <- function(code) data.frame(flag_code = code, severity = "Major",
                                    stringsAsFactors = FALSE)
  base <- list(verdicts = c(X = "PASS"), sheet_detections = list(),
               height_detections = list())
  geo <- list(
    list(rv = c(base, list(geo_decision = "confirmed", flags = flag("GEO_LATLON_SWAP"))),
         case = "swap_impossible", swap = TRUE),
    list(rv = c(base, list(geo_decision = "swapped")), case = "swap_optional", swap = TRUE),
    list(rv = c(base, list(geo_decision = "as_submitted")), case = "swap_optional"),
    list(rv = c(base, list(geo_decision = "wgs84", flags = flag("GEO_CRS_MISMATCH"))),
         case = "crs_wgs84", crs = TRUE),
    list(rv = c(base, list(geo_decision = "as_submitted", flags = flag("GEO_CRS_MISMATCH"))),
         case = "crs_wgs84"),
    list(rv = c(base, list(geo_decision = "confirmed", flags = flag("GEO_COUNTRY_MISMATCH"))),
         case = "mismatch_only"))
  for (g in geo) {
    for (review in c(TRUE, FALSE)) {
      rec <- mebr:::.app_submitter_confirmations(g$rv, function(id) NULL,
        review = review, keep_answers = TRUE, geo_case = g$case,
        apply_swap = isTRUE(g$swap), apply_crs4326 = isTRUE(g$crs))
      expect_length(said(rec), 1L)
      # Only a package build keeps "packaged" in the coordinate answer.
      expect_identical(grepl("packag", said(rec), fixed = TRUE), !review,
                       info = paste(g$case, g$rv$geo_decision, review))
    }
  }
})
