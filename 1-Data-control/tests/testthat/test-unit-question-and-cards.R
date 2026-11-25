# The unit question, coordinate answers, sign and unit cards, and the regime legend.

html_of <- function(x) gsub("[[:space:]]+", " ", paste(as.character(x), collapse = " "))

mm_card <- function() list(case = "unit_mm", n = 4L, values = 2000, rdis = "S1",
                           table = data.frame(Sensor = "S1", Location = "P1",
                             Measurement = "T", Height = 2000, stringsAsFactors = FALSE))

# The unit question does not wait for a card about heights that look like
# millimetres or metres: there is no such card, the one unit question carries
# the hint, and nothing in the text points to a card.
test_that("the unit question waits for no card, and the texts point to none", {
  skip_if_not_installed("shiny")
  ns <- asNamespace("mebr")
  for (f in c(".app_cm_after_slip_cards", ".app_slip_cards_phrase", ".app_unit_slip_cards"))
    expect_false(exists(f, envir = ns, inherits = FALSE), info = f)
  h <- html_of(.app_verify_cards(list(), list(mm_card()), has_heights = TRUE))
  expect_match(h, "What unit are your sensor heights in?", fixed = TRUE)   # in the panel
  expect_false(grepl("Sensor height unit: ", h, fixed = TRUE))
  expect_false(grepl("once you have answered", h, fixed = TRUE))
  expect_false(grepl("verify_hpick", h, fixed = TRUE))                     # no card to wait for
  expect_false(grepl("data-display-if=\"(input.verify_hpick", h, fixed = TRUE))
  cl <- html_of(.app_verify_checklist(list(), height_detections = list(mm_card()),
                                      has_heights = TRUE))
  expect_false(grepl("First answer", cl, fixed = TRUE))
  expect_match(cl, "Choose the unit below.", fixed = TRUE)
  # Answered: the usual line.
  cl2 <- html_of(.app_verify_checklist(list(), height_detections = list(mm_card()),
                                       has_heights = TRUE, unit = "cm"))
  expect_match(cl2, "Sensor height unit confirmed", fixed = TRUE)
})

test_that("a coordinate answer counts only once confirmed", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  h <- html_of(.app_geo_ok_buttons(c(wgs84 = "Confirm: build as EPSG:4326 (degrees)",
                                     as_submitted = "Confirm: build as EPSG:31370 (metres)")))
  expect_match(h, "data-display-if=\"input.geo_choice == &#39;wgs84&#39;\"", fixed = TRUE)
  expect_match(h, "id=\"geo_ok_wgs84\"", fixed = TRUE)
  expect_match(h, "Confirm: build as EPSG:31370 (metres)", fixed = TRUE)
  expect_match(html_of(.app_geo_ok_buttons(c(confirmed = "Confirm my coordinates"))),
               "data-display-if=\"input.geo_confirm\"", fixed = TRUE)
  got <- new.env()
  shiny::testServer(app_server, {
    rv$verdicts <- c(X = "PASS")
    rv$flags <- data.frame(flag_code = "GEO_CRS_MISMATCH", severity = "Major",
                           stringsAsFactors = FALSE)
    rv$meta_preview <- data.frame(LATITUDE = 4.35, LONGITUDE = 50.8, EPSG = 31370L)
    session$setInputs(geo_choice = "wgs84"); session$flushReact()
    got$picked <- rv$geo_decision
    session$setInputs(geo_ok_as_submitted = 1); session$flushReact()   # not the one picked
    got$other <- rv$geo_decision
    session$setInputs(geo_ok_wgs84 = 1); session$flushReact()
    got$confirmed <- rv$geo_decision
  })
  expect_null(got$picked)
  expect_null(got$other)
  expect_identical(got$confirmed, "wgs84")
})

geo_result <- function(detected, outside, sheet = "Metadata") {
  structure(list(country_match = list(per_row_detected = detected, outside_rows = outside)),
            data_sheet = sheet)
}

test_that("the site table names the country a point falls in, for the sites the check put outside", {
  md <- data.frame(SITE_ID = c("P1", "P2"), LATITUDE = c(-45.1, 51.9),
                   LONGITUDE = c(-70.2, -70.4), EPSG = 4326L, COUNTRY_CODE = "AR",
                   stringsAsFactors = FALSE)
  t <- .app_site_coords(.app_add_detected_country(md,
         geo_result(c(`1` = "AR", `2` = "CA"), outside = 2L)))
  expect_identical(t$Country, c("AR (Argentina)", "AR (Argentina)"))
  expect_identical(t[["Point falls in"]], c("", "CA (Canada)"))
  # By the check's own verdict: a site it passed (its 5 km margin, an alpha-3
  # code) gets no column, even where the outlines say otherwise.
  passed <- .app_add_detected_country(md, geo_result(c(`1` = "(no polygon match)", `2` = "AR"),
                                                     outside = integer(0)))
  expect_identical(passed, md)
  expect_false("Point falls in" %in% names(.app_site_coords(passed)))
  # In no outline at all.
  sea <- .app_add_detected_country(md, geo_result(c(`2` = "(no polygon match)"), outside = 2L))
  expect_identical(.app_site_coords(sea)[["Point falls in"]],
                   c("", "No country (at sea, or between the outlines)"))
  # Not beside coordinates shown as submitted, unplaced (reproject = FALSE).
  expect_false("Point falls in" %in% names(.app_site_coords(sea, reproject = FALSE)))
  # The check read another sheet: its row numbers are not the preview's.
  expect_identical(.app_add_detected_country(md,
    geo_result(c(`2` = "CA"), outside = 2L, sheet = "Vegetation metadata")), md)
  expect_identical(.app_add_detected_country(md, NULL), md)
})

test_that("a file with both kinds of unit slip has one row, the unit question's, and no card", {
  m <- mm_card(); m$case <- "unit_m"
  skip_if_not_installed("shiny")
  cl <- html_of(.app_verify_checklist(list(), height_detections = list(mm_card(), m),
                                      has_heights = TRUE))
  expect_match(cl, "Confirm the sensor height unit", fixed = TRUE)
  expect_false(grepl("look like", cl, fixed = TRUE))
  expect_false(grepl("First answer", cl, fixed = TRUE))
  # The question gives the hint for each sort of slip (millimetres and metres),
  # and the device note only once.
  hint <- html_of(.app_height_unit_hint_lines(list(
    list(case = "unit_mm", message = "MM MESSAGE", context = "DEVICE NOTE"),
    list(case = "unit_m", message = "M MESSAGE", context = "DEVICE NOTE"))))
  expect_match(hint, "MM MESSAGE", fixed = TRUE)
  expect_match(hint, "M MESSAGE", fixed = TRUE)
  expect_identical(lengths(regmatches(hint, gregexpr("DEVICE NOTE", hint, fixed = TRUE))), 1L)
})

test_that("the tick's Confirm button says what it builds", {
  skip_if_not_installed("shiny")
  rv <- list(dl_kind = NULL, mode = NULL, proc = NULL, verdicts = c(X = "PASS"),
             build_note = NULL,
             flags = data.frame(flag_code = "GEO_LATLON_SWAP", severity = "Major",
                                stringsAsFactors = FALSE),
             meta_preview = data.frame(LATITUDE = 95.3, LONGITUDE = 4.0, EPSG = 4326L))
  h <- html_of(.app_geo_decision_ui(rv))
  expect_match(h, "Confirm: build with latitude and longitude swapped", fixed = TRUE)
  rv$flags$flag_code <- "GEO_COUNTRY_MISMATCH"
  rv$meta_preview <- data.frame(LATITUDE = 4.35, LONGITUDE = 50.8, EPSG = 4326L)
  expect_match(html_of(.app_geo_decision_ui(rv)),
               "Confirm: build with my coordinates as I entered them", fixed = TRUE)
})

test_that("a sign card says beforehand that moved sensors need their shielding", {
  md <- data.frame(RAW_DATA_IDENTIFIER = c("R1", "R2"),
                   MICROCLIMATE_MEASUREMENT = "RELATIVE_HUMIDITY",
                   SENSOR_HEIGHT = c(-15, -15), SENSOR_SHIELDING = c(NA, "YES"),
                   LOGGER_BRAND = "Campbell Scientific", LOGGER_TYPE = "CS215",
                   stringsAsFactors = FALSE)
  d <- detect_height_confirmations(md)
  expect_identical(d[[1]]$case, "sign")
  expect_identical(d[[1]]$n_shield_open, 1L)          # R2 has its shielding
  # The card's table gives the logger's brand and type as written in the file,
  # so the submitter can check the card's device note against it.
  expect_identical(unique(d[[1]]$table$Logger), "Campbell Scientific CS215")
  expect_match(.app_sign_shield_note(2L, 1L),
    "^One of them is a temperature or humidity sensor with no SENSOR_SHIELDING\\. Moved above ground")
  expect_match(.app_sign_shield_note(1L, 1L), "your submission needs changes until you add", fixed = TRUE)
  expect_null(.app_sign_shield_note(2L, 0L))
  skip_if_not_installed("shiny")
  h <- html_of(.app_verify_card_height(d[[1]], 1L))
  expect_match(h, "with no SENSOR_SHIELDING. Moved above ground", fixed = TRUE)
  expect_match(h, ">Logger<", fixed = TRUE)
  # A card with no logger in the file has no Logger column.
  md$LOGGER_BRAND <- NA; md$LOGGER_TYPE <- NA
  expect_false("Logger" %in% names(detect_height_confirmations(md)[[1]]$table))
})

test_that("a timeseries correction says how much of the dataset it touched", {
  expect_identical(.tcs_share_txt(120L, 30000L),
                   " (0.4% of the dataset's 30,000 timeseries rows)")
  expect_identical(.tcs_share_txt(1L, 100000L),
                   " (less than 0.1% of the dataset's 100,000 timeseries rows)")
  expect_identical(.tcs_share_txt(5L, 0L), "")
  fl <- ts_conflict_advisory_flags(list(n_na_collapsed = 12L,
                                        row_totals = list(dataset = 4000L)))
  expect_match(fl$description, "^At 12 timestamp\\(s\\) \\(0\\.3% of the dataset's 4,000 timeseries rows\\) a sensor")
})

test_that("the regime shift lines have a legend entry", {
  skip_if_not_installed("ggplot2")
  start <- as.POSIXct("2021-01-01", tz = "UTC")
  dtv <- start + (seq_len(2000L) - 1L) * 3600
  raw_ts <- data.frame(RAW_DATA_IDENTIFIER = "LOG_1_T1",
    YEAR = as.integer(format(dtv, "%Y")), MONTH = as.integer(format(dtv, "%m")),
    DAY = as.integer(format(dtv, "%d")), `TIME (24H)` = format(dtv, "%H:%M:%S"),
    T1 = round(10 + sin(seq_len(2000L) / 50), 3), check.names = FALSE,
    stringsAsFactors = FALSE)
  cols <- .resolve_ts_columns(raw_ts)
  per_row <- data.frame(rdi = "LOG_1_T1", sensor_col = "T1", row = 50L, value = raw_ts$T1[50],
    flag_code = "TEMP_SPIKE_SUSPECTED", note = "", stringsAsFactors = FALSE)
  td <- tempfile(); dir.create(td)
  info <- .render_flagged_ts_plot("LOG_1_T1", "T1", raw_ts, cols, per_row, td,
    regime_shifts = data.frame(shift_date = as.Date("2021-02-01")))
  expect_false(is.null(info))
  aes_of <- unlist(lapply(info$ggplot$scales$scales, function(s) s$aesthetics))
  expect_true("linetype" %in% aes_of)
  seg <- Filter(function(ly) inherits(ly$geom, "GeomSegment") && "linetype" %in% names(ly$mapping),
                info$ggplot$layers)
  expect_length(seg, 1L)
})

test_that("the unit card gives the logger, and the fraction reads as one", {
  md <- data.frame(RAW_DATA_IDENTIFIER = c("94200009_Soil moisture", "94200037_Soil moisture"),
                   MICROCLIMATE_MEASUREMENT = "SOIL_MOISTURE", UNIT = NA,
                   LOGGER_BRAND = "TOMST", LOGGER_TYPE = "TMS-4", stringsAsFactors = FALSE)
  t <- .du_table(md, 1:2, mi = 2L, ui = 3L, ri = 1L)
  expect_identical(names(t)[1:2], c("Sensor", "Logger"))
  expect_identical(unique(t$Logger), "TOMST TMS-4")
  md$LOGGER_BRAND <- NA; md$LOGGER_TYPE <- NA
  expect_false("Logger" %in% names(.du_table(md, 1:2, mi = 2L, ui = 3L, ri = 1L)))
  expect_identical(unname(.APP_UNIT_LABEL[["m3/m3"]]), "A fraction (0-1)")
  skip_if_not_installed("shiny")
  h <- html_of(.app_unit_table(t, 2L))
  expect_match(h, ">Logger<", fixed = TRUE)
  expect_match(h, "TOMST TMS-4", fixed = TRUE)
})

test_that("the unit card gives each sensor's average, and says why when it has no values", {
  ts <- data.frame(Raw_data_identifier = c("S1", "S1", "S2", "S2"),
                   clim_ts_values = c(0.1, 0.3, 0.2, 0.6), stringsAsFactors = FALSE)
  v <- .du_values(list(Timeseries = ts), c("S1", "S2"))
  expect_true(v$found)
  expect_equal(v$per_sensor$avg, c(0.2, 0.4))
  md <- data.frame(RAW_DATA_IDENTIFIER = c("S1", "S2"), MICROCLIMATE_MEASUREMENT = "SOIL_MOISTURE",
                   UNIT = NA, stringsAsFactors = FALSE)
  t <- .du_table(md, 1:2, mi = 2L, ui = 3L, ri = 1L, per_sensor = v$per_sensor)
  expect_identical(t$Recorded, c("0.1 to 0.3, average 0.2", "0.2 to 0.6, average 0.4"))
  # An identifier that does not appear in the timeseries (e.g., "S1_Soil
  # moisture", where the timeseries holds only S1 and S2) has no measurements to
  # show.
  none <- .du_values(list(Timeseries = ts), "S1_Soil moisture")
  expect_identical(none$n, 0L)
  expect_false(none$found)
  skip_if_not_installed("shiny")
  expect_match(html_of(.app_unit_no_values_line(4L)),
    "We found no measurements for these sensors in your timeseries: their Raw_data_identifier", fixed = TRUE)
  expect_match(html_of(.app_unit_no_values_line(1L, found = TRUE)),
    "Your timeseries has this sensor, but we could not tell which column holds its measurements", fixed = TRUE)
  # Blank readings in the one value column are not blamed on the columns.
  ts_na <- ts; ts_na$clim_ts_values <- NA
  blank <- .du_values(list(Timeseries = ts_na), c("S1", "S2"))
  expect_identical(blank$why, "no_numbers")
  expect_match(html_of(.app_unit_no_values_line(2L, found = TRUE, why = blank$why)),
    "Your timeseries has these sensors, but none of their measurements is a number", fixed = TRUE)
  expect_match(html_of(.app_unit_no_values_line(4L)), "their Raw_data_identifiers do not appear there",
               fixed = TRUE)
})
