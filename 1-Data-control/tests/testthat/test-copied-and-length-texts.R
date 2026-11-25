# Tests of the texts about copied measurements and sensor length, each pinned
# word for word, plus the line under every Review question and the limits set
# for the current server. This file holds the cases that cut across several
# source files; the pinned texts of the copied-measurements findings themselves
# are in test-duplicate-series.R, test-duplicate-timeframe.R and
# test-copied-texts.R.

b_wave <- function(n, shift = 0) round(10 + 5 * sin((seq_len(n) + shift) / 20), 4)
b_ts <- function(series, start = as.POSIXct("2021-11-04", tz = "UTC"), step = 900, time = TRUE) {
  x <- do.call(rbind, lapply(names(series), function(id) {
    v <- series[[id]]; t <- start + (seq_along(v) - 1L) * step
    data.frame(Raw_data_identifier = id, Year = as.integer(format(t, "%Y")),
               Month = as.integer(format(t, "%m")), Day = as.integer(format(t, "%d")),
               `Time (24H)` = format(t, "%H:%M:%S"), clim_ts_values = v,
               check.names = FALSE, stringsAsFactors = FALSE)
  }))
  if (!time) x[["Time (24H)"]] <- NULL
  x
}
b_md <- function(ids, logger = ids, height = 100)
  data.frame(meta_id = seq_along(ids), Raw_data_identifier = ids, Logger_code = logger,
             Microclimate_measurement = "TEMPERATURE", Sensor_height = height,
             stringsAsFactors = FALSE)
b_find <- function(series, md = b_md(names(series)), ..., not_copies = NULL)
  .dup_series_findings(list(Metadata = md, Timeseries = b_ts(series, ...)),
                       not_copies = not_copies, timeframe = TRUE)
b_lines <- function(f, code) strsplit(f$flags$description[f$flags$flag == code], "\n", fixed = TRUE)[[1]]
b_text <- function(tags) gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", paste(as.character(tags), collapse = " ")))

# ---- "have" where the text states what the file holds --------------------------------

test_that("the openings, the Review question and the glossary say 'have'; 'recorded' stays for who measured", {
  expect_identical(.dup_series_text(1L, "copy"), paste(
    "Two sensors have the same measurements: exactly the same value at 99% or more of the times they",
    "both have a measurement. Two separate sensors almost never do that. We suspect that the",
    "measurements of one sensor were copied under the Raw_data_identifier of the other, for example when",
    "the data were put together in a spreadsheet, so that one sensor's own measurements for the times",
    "they share are missing:"))
  expect_match(.dup_series_text(3L, "copy"), "^3 pairs of sensors have the same measurements: in each pair, exactly",
               perl = TRUE)
  # The Major form: 'have' in the opening, 'recorded' in what the submitter confirmed.
  expect_identical(.dup_series_text(2L, "copy", "MAJOR"), paste(
    "2 pairs of sensors have the same measurements: in each pair, exactly the same value at 99% or more",
    "of the times the two both have a measurement. Such a match usually means one sensor's measurements",
    "were copied under the other sensor's Raw_data_identifier, but you confirmed that the sensors really",
    "recorded these values:"))
  expect_match(.dup_series_text(1L, "copy", "MAJOR"), "^Two sensors have the same measurements: exactly")
  expect_identical(.timeframe_opening(1L, 1L), paste(
    "For part of the time only, two sensors have exactly the same measurements; at their other shared",
    "times, their values differ. We suspect that part of one sensor's measurements was copied under the",
    "Raw_data_identifier of the other, but we cannot be certain. Please check the following timeframe:"))
  expect_match(.timeframe_opening(4L, 9L), "^For part of the time only, 4 pairs of sensors have exactly the same measurements, in 9 timeframes;")
  expect_identical(.app_dup_series_title(1L),
                   "Two sensors have the same measurements. Did both sensors really record them?")
  expect_identical(.app_dup_series_title(2L),
                   "2 pairs of sensors have the same measurements. Did both sensors of each pair really record them?")
  # The question, the answers and the advice keep 'recorded'.
  expect_identical(unname(.APP_DUP_SERIES_CHOICES[["no"]]), "Yes, both sensors really recorded these values")
  expect_match(.DUP_FIX_COPY, "which of the two sensors actually recorded these measurements", fixed = TRUE)
  g <- .FLAG_GLOSSARY
  expect_match(g$TS_DUPLICATE_SERIES$severity_descriptions[["CRITICAL"]], "^Two sensors have the same measurements: at 99%")
  expect_match(g$TS_DUPLICATE_SERIES$severity_descriptions[["MAJOR"]],
               "^Two sensors have the same measurements: at 99%.* both sensors really recorded these values")
  expect_match(g$TS_DUPLICATE_TIMEFRAME$description, "^For part of the time only, two sensors have exactly the same measurements:")
  expect_match(g$TS_DUPLICATE_TIMEFRAME_NOT_RUN$description,
               "^The check for two sensors that have exactly the same measurements for part of the time")
  expect_match(.timeframe_not_run_partial(10L, 4L), "than the check for two sensors that have exactly the same measurements for part of the time compares",
               fixed = TRUE)
  expect_match(.check_not_run_text("copied_series"), "two sensors with the same measurements on your file", fixed = TRUE)
  # Nothing in the glossary entries of these three findings says 'recorded the
  # same' or 'recorded exactly the same'.
  src <- c(unlist(g[c("TS_DUPLICATE_SERIES", "TS_DUPLICATE_TIMEFRAME", "TS_DUPLICATE_TIMEFRAME_NOT_RUN")]))
  expect_false(any(grepl("recorded (exactly )?the same", src)))
})

# ---- several timeframes -------------------------------------------------------

test_that("the summary mark of a pair with many timeframes does not say 'consecutive' in all", {
  n <- 6000L; a <- b_wave(n); b <- b_wave(n, 9)
  for (s in c(501L, 1501L, 2501L, 3501L, 4501L)) b[s + 0:209] <- a[s + 0:209]
  f <- b_find(list(A = a, B = b))
  expect_match(f$marks$text[1], "in 5 timeframes between ", fixed = TRUE)
  expect_match(f$marks$text[1], "(1,050 measurements in all); at their other shared times, their values differ. Each timeframe is listed on the Identical measurements sheet.",
               fixed = TRUE)
  expect_false(grepl("consecutive measurements in all", f$marks$text[1], fixed = TRUE))
})

test_that("the app card indents the timeframe lines under their pair's bullet, the other sinks keep plain lines", {
  txt <- paste("opening:", "• P1, 2 timeframes:", "First timeframe: aa", "Second timeframe: bb",
               "• P2, 3 timeframes:", "First timeframe: cc", "Second timeframe: dd", "Third timeframe: ee",
               "the last line", sep = "\n")
  html <- as.character(.app_text_lines(txt))
  cls <- regmatches(html, gregexpr('class="[^"]*"', html))[[1]]
  expect_identical(cls, c('class="fline"', 'class="fline fline-b"', 'class="fline fline-sub"',
                          'class="fline fline-sub"', 'class="fline fline-b"', 'class="fline fline-sub"',
                          'class="fline fline-sub"', 'class="fline fline-sub"', 'class="fline"'))
  # A line that only mentions a timeframe is not indented.
  expect_false(grepl("fline-sub", as.character(.app_text_lines("a\nTimeframes are listed above."))))
  # The style is in the page, the finding's text is not changed.
  src <- file.path(testthat::test_path("..", ".."), "R", "app_ui.R")
  if (file.exists(src))
    expect_true(any(grepl(".fline-sub{margin-left:1.6em;}", readLines(src, warn = FALSE), fixed = TRUE)))
  n <- 3000L; a <- b_wave(n); b <- b_wave(n, 9); b[501:760] <- a[501:760]; b[1501:1760] <- a[1501:1760]
  d <- b_lines(b_find(list(A = a, B = b)), "TS_DUPLICATE_TIMEFRAME")
  expect_true(any(startsWith(d, "First timeframe: ")))
})

# ---- days, not times, for a file with dates only -----------------------------------

test_that("the marks say days for a file without a time of day, and times for a file with one", {
  a <- b_wave(400); c3 <- b_wave(400, 40); d <- b_wave(400, 90); d[101:330] <- c3[101:330]
  f <- b_find(list(A = a, B = a, C = c3, D = d), step = 86400, time = FALSE)
  s <- f$marks[f$marks$flag_code == "TS_DUPLICATE_SERIES", ]
  expect_identical(s$text[1], paste(
    "On the time series sheet, 'A' has the same value as 'B' on all 400 days they both have a measurement,",
    "from 4 November 2021 to 8 December 2022 (your file gives dates only, no time of day)."))
  tm <- f$marks[f$marks$flag_code == "TS_DUPLICATE_TIMEFRAME", ]
  expect_identical(tm$text[1], paste(
    "On the time series sheet, 'C' has the same value as 'D' on every day they both have a measurement from",
    "12 February 2022 to 29 September 2022 (230 consecutive measurements; your file gives dates only, no time",
    "of day); at their other shared times, their values differ."))
  # 995 of the 1,000 days.
  g <- b_wave(1000); h <- g; h[c(10, 300, 500, 800, 990)] <- h[c(10, 300, 500, 800, 990)] + 1
  fg <- b_find(list(A = g, B = h), step = 86400, time = FALSE)
  expect_match(fg$marks$text[1], "has the same value as 'B' on 995 of the 1,000 days they both have a measurement, from ",
               fixed = TRUE)
  # A file with times keeps times.
  ft <- b_find(list(A = a, B = a))
  expect_match(ft$marks$text[1], "has the same value as 'B' at all 400 times they both have a measurement, from 4 November 2021 at 00:00",
               fixed = TRUE)
})

# ---- the contact line --------------------------------------------------------------

test_that("one sensor entered twice has no 'cannot tell apart' line; pairs of two sensors keep it", {
  a <- b_wave(500); b <- b_wave(500, 9)
  # The line does not send the submitter to the MDB team; the loggers' original
  # files or the people who collected the data can settle it. This prevents the
  # earlier line, which asked the submitter to contact the MDB team, from coming
  # back.
  contact <- paste("If you cannot tell the measurements of the two sensors apart, you may need to",
                   "consult the original files of the two loggers, or whoever was responsible for",
                   "the data's collection.")
  twice <- b_find(list(A = a, B = b, C = a), md = b_md(c("A", "B", "C"), logger = c("L1", "L2", "L1")))
  expect_false(grepl("you cannot tell the measurements", twice$flags$suggestion, fixed = TRUE))
  expect_false(grepl("contact the MDB team", twice$flags$suggestion, fixed = TRUE))
  expect_match(twice$flags$suggestion, "If both sensors really recorded these values, please say so", fixed = TRUE)
  copy <- b_find(list(A = a, B = b, C = a), md = b_md(c("A", "B", "C"), logger = c("L1", "L2", "L3")))
  expect_true(grepl(contact, copy$flags$suggestion, fixed = TRUE))
  # Beside a copy, an entered-twice pair does not take the line away.
  both <- b_find(list(A = a, B = b, C = a, D = b), md = b_md(c("A", "B", "C", "D"), logger = c("L1", "L2", "L1", "L4")))
  expect_true(grepl(contact, both$flags$suggestion, fixed = TRUE))
  # Two columns of one identifier are two sensors.
  w <- b_ts(list(Plot1 = b_wave(700, 1))); names(w)[names(w) == "clim_ts_values"] <- "T1"; w$T2 <- w$T1
  md <- data.frame(meta_id = 1:2, Raw_data_identifier = "Plot1", Logger_code = "Plot1", Sensor_code = c("T1", "T2"),
                   Microclimate_measurement = "TEMPERATURE", Sensor_height = c(-6, 2), stringsAsFactors = FALSE)
  cols <- .dup_series_findings(list(Metadata = md, Timeseries = w))$flags
  expect_true(grepl(contact, cols$suggestion, fixed = TRUE))
})

# ---- the checklist line ------------------------------------------------------------

test_that("the checklist line is as approved for one pair and for several", {
  expect_identical(.app_q_title_dup_series(1L),
                   "Tell us whether both sensors with the same measurements really recorded them")
  expect_identical(.app_q_title_dup_series(2L),
                   "Tell us, for each pair of sensors with the same measurements, whether both sensors really recorded them")
  expect_identical(.app_q_title_dup_series(380L), .app_q_title_dup_series(2L))
})

# ---- the glossary's How to fix is the card's words, one labelled paragraph per case ----

test_that("the glossary's Critical How to fix is made of the card's own lines, labelled per case", {
  expected <- paste(
    paste("Two Raw_data_identifiers:", .DUP_FIX_COPY),
    paste("One sensor entered twice:", .DUP_FIX_TWICE),
    .DUP_FIX_COLS,
    "If you cannot tell the measurements of the two sensors apart, you may need to consult the original files of the two loggers, or whoever was responsible for the data's collection.",
    .DUP_FIX_REVIEW, sep = "\n")
  expect_identical(.glossary_suggestion("TS_DUPLICATE_SERIES", "CRITICAL"), expected)
  # The card's line is the glossary's, word for word, and names neither the team
  # nor an address.
  expect_identical(.dup_fix_contact(),
                   "If you cannot tell the measurements of the two sensors apart, you may need to consult the original files of the two loggers, or whoever was responsible for the data's collection.")
  expect_identical(.dup_fix_contact(), strsplit(expected, "\n", fixed = TRUE)[[1]][4])
  expect_false(grepl("MDB team|@", .dup_fix_contact()))
  # The three labels start the paragraphs of the cases.
  l <- strsplit(expected, "\n", fixed = TRUE)[[1]]
  expect_true(startsWith(l[1], "Two Raw_data_identifiers: "))
  expect_true(startsWith(l[2], "One sensor entered twice: "))
  expect_true(startsWith(l[3], "Two columns of one identifier: "))
  # Each case's card line is in the glossary whole, so the two cannot drift.
  for (card in c(.DUP_FIX_COPY, .DUP_FIX_TWICE, .DUP_FIX_COLS))
    expect_true(grepl(card, expected, fixed = TRUE))
  # The Major row's example: a pair the submitter confirmed.
  x <- mdb_flag_glossary()
  r <- x[x[["Flag code"]] == "TS_DUPLICATE_SERIES", ]
  expect_identical(r$Example[2], paste(
    "Site3_T1 and Site4_T1 have the same value at all 20,904 times they both have a measurement; the",
    "submitter answered that both sensors really recorded these values."))
})

# ---- keep or remove, side by side ------------------------------------------------------------

test_that("the copied series' advice puts the two cases of an unavailable own measurement side by side", {
  side <- paste("If its own measurements are unavailable: when the copied measurements are all it has,",
                "remove them and its Metadata row, as a Metadata row without measurements also blocks the",
                "submission; otherwise remove only the copied ones, and keep the rest of its measurements and",
                "its Metadata row.")
  expect_true(grepl(side, .DUP_FIX_COPY, fixed = TRUE))
  expect_true(endsWith(.DUP_FIX_COPY, side))
  expect_true(grepl(side, .glossary_suggestion("TS_DUPLICATE_SERIES", "CRITICAL"), fixed = TRUE))
  f <- b_find(list(A = b_wave(500), B = b_wave(500)), md = b_md(c("A", "B"), logger = c("L1", "L2")))
  expect_true(grepl(side, f$flags$suggestion, fixed = TRUE))
  # This prevents the old second sentence of this advice, which contained "If
  # the other sensor then has no measurements left at all", from coming back.
  expect_false(grepl("If the other sensor then has no measurements left at all", f$flags$suggestion, fixed = TRUE))
  # The card shows the same lines.
  card <- b_text(.flag_row("TIMESERIES", "RAW_DATA_IDENTIFIER", "Critical", "TS_DUPLICATE_SERIES",
    detail = .app_finding_detail("TS_DUPLICATE_SERIES", paste(f$flags$description, "Fix:", f$flags$suggestion)),
    fix = .app_finding_fix("TS_DUPLICATE_SERIES", paste(f$flags$description, "Fix:", f$flags$suggestion))))
  expect_match(card, side, fixed = TRUE)
})

# ---- snow ----------------------------------------------------------------------------------------

test_that("the copied timeframe's glossary says near one value, near 0 degrees under snow; the Review question keeps its example", {
  g <- .FLAG_GLOSSARY$TS_DUPLICATE_TIMEFRAME$description
  expect_true(grepl("so that two sensors that both stay near one value, for example near 0 °C under snow, are not flagged.",
                    g, fixed = TRUE))
  expect_false(grepl("almost constant", g, fixed = TRUE))
  expect_true(grepl("for example under the same snow cover", .APP_DUP_SERIES_BODY, fixed = TRUE))
})

# ---- the Review tab's 'Not ready to answer?' line ---------------------------------------------------

test_that("the line under every question reads as two whole sentences after the link", {
  txt <- b_text(.app_question_routes())
  expect_match(txt, paste("Build the report and workbook first : they are made from your file as it is now, without the",
                          "answers you have not yet applied. They are not a submission package, but they show what we found."),
               fixed = TRUE)
  expect_false(grepl("On your data without the answers", txt, fixed = TRUE))
  # The same on the card of a copied-series question.
  dd <- list(list(key = "A|c|B|c", a = "A", b = "B", pair = "A and B"))
  card <- b_text(.app_verify_card_dup_series(dd))
  expect_match(card, "they are made from your file as it is now, without the answers you have not yet applied.", fixed = TRUE)
  html <- as.character(.app_question_routes())
  expect_match(html, '>Build the report and workbook first</a>', fixed = TRUE)
  expect_match(html, '<span class="ab-offramp-note">: they are made from your file', fixed = TRUE)
})

# ---- sensor length -----------------------------------------------------------------------------------

test_that("the sensor length advice and examples name no device's length", {
  g <- .FLAG_GLOSSARY
  expect_identical(g$SENSOR_LENGTH_MISSING$suggestion, paste(
    "Please fill in SENSOR_LENGTH (in cm, a positive number) for the affected rows. It is the length over",
    "which the sensor takes its measurement, not the length of the visible housing. Please take it from the",
    "manufacturer's specifications for your logger model, or measure it on the logger itself."))
  expect_identical(.FLAG_EXAMPLES[["SENSOR_LENGTH_MISSING"]], "A soil-moisture sensor row with SENSOR_LENGTH left blank.")
  expect_identical(.FLAG_EXAMPLES[["SENSOR_LENGTH_OUT_OF_RANGE"]], paste(
    "SENSOR_LENGTH entered as 140 for a sensor that is 14 cm long, which looks like millimetres entered as",
    "centimetres."))
  for (t in c(g$SENSOR_LENGTH_MISSING$suggestion, .FLAG_EXAMPLES[["SENSOR_LENGTH_MISSING"]]))
    expect_false(grepl("TMS|16 cm|14 cm", t))
  # The range check's own advice is pinned word for word.
  expect_identical(g$SENSOR_LENGTH_OUT_OF_RANGE$suggestion, paste(
    "Verify SENSOR_LENGTH. Check for unit confusion (mm vs cm), decimal-separator errors, or whether the",
    "deployed sensor actually matches the declared LOGGER_TYPE."))
  x <- mdb_flag_glossary()
  expect_identical(x$Example[x[["Flag code"]] == "SENSOR_LENGTH_MISSING"], .FLAG_EXAMPLES[["SENSOR_LENGTH_MISSING"]])
})

# ---- the limits set for the current server ----------------------------------------------------------------

test_that("the limits set for the current server are the code's values", {
  expect_identical(.TIMEFRAME_MAX_CANDIDATES, 30000L)
  expect_identical(.APP_PEEK_MAX_CONCURRENT, 2L)
  expect_identical(.APP_PEEK_TIMEOUT_SEC, 120)
  expect_identical(formals(mdb_run_app)$max_upload_mb, 100)
  expect_identical(formals(mdb_run_app)$max_run_minutes, 45)
})
