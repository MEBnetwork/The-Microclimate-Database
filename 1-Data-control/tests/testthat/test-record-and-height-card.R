# The record of a build, the country beside its code, the Major findings button,
# coordinate answers and the card that lists the sensors with no height. These
# tests pin behaviour; the review workbook's Identical measurements tab is in
# test-dup-series-when.R and test-dup-series-marks.R.

skip_if_not_installed("shiny")

html_of <- function(x) paste(as.character(x), collapse = " ")
flat <- function(x) trimws(gsub("[[:space:]]+", " ", html_of(x)))
text <- function(x) trimws(gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", html_of(x))))
get_none <- function(id) NULL

# ---- "Changes you applied" -------------------------------------------------------

test_that("the first block of section 6 is titled 'Changes you applied'", {
  rmd <- testthat::test_path("..", "..", "inst", "report", "pipeline_report.Rmd")
  skip_if_not(file.exists(rmd), "package sources not available")
  src <- paste(readLines(rmd, warn = FALSE), collapse = "\n")
  expect_match(src, "blk(which(cls == \"changed_on_request\"), \"Changes you applied\",",
               fixed = TRUE)
  expect_false(grepl("Changes you chose", src, fixed = TRUE))
})

# ---- a yellow warning sign on the three notes of what a build left out

test_that("the unanswered, not-yet-applied and as-you-sent-them lines take the warning sign", {
  rv <- list(verdicts = c(X = "PASS"), geo_decision = "swapped")
  rec <- mebr:::.app_submitter_confirmations(rv, get_none, review = TRUE, keep_answers = FALSE,
    geo_case = "swap_optional",
    unanswered = c("Choose a licence", "Tell us the unit"), unapplied = "Choose a licence")
  warn <- Filter(function(e) isTRUE(e$warn), rec)
  asked <- vapply(warn, `[[`, "", "asked")
  expect_match(asked[1], "^You built the report and workbook with 2 questions on the Review tab still unanswered: ")
  expect_match(asked[2], "^You built the report and workbook with 1 answer on the Review tab not yet applied, so it is not in this report: ")
  # The text of every line is the one it had.
  expect_identical(asked[1], paste("You built the report and workbook with 2 questions on the",
    "Review tab still unanswered: 'Choose a licence' and 'Tell us the unit'."))
  # The coordinate line that ends "... as you sent them.", where a caller asks for it.
  sent <- mebr:::.app_geo_record_entry(rv, "swap_optional", report_as_sent = TRUE)
  expect_true(isTRUE(sent$warn))
  expect_match(sent$asked, "so they show your coordinates as you sent them.$")
  rec_sent <- mebr:::.app_submitter_confirmations(rv, get_none, review = TRUE,
                                                  geo_case = "swap_optional")
  expect_true(any(vapply(rec_sent, function(e) isTRUE(e$warn) &&
                           grepl("as you sent them.", e$asked, fixed = TRUE), logical(1))))
  # In the record each of them draws the yellow warning sign, in the colour the
  # app's alerts use, and no green tick; every other line keeps the tick.
  lines <- mebr:::.app_confirmation_lines(warn)
  for (l in lines) {
    h <- html_of(l)
    expect_match(h, "fa-triangle-exclamation", fixed = TRUE)
    expect_match(h, "color:var(--bs-warning)", fixed = TRUE)
    expect_false(grepl("circle-check", h, fixed = TRUE))
    expect_false(grepl("bs-success", h, fixed = TRUE))
  }
  other <- Filter(function(e) !isTRUE(e$warn), rec)
  expect_true(length(other) >= 1L)
  for (l in mebr:::.app_confirmation_lines(other)) {
    h <- html_of(l)
    expect_match(h, "fa-circle-check", fixed = TRUE)
    expect_match(h, "color:var(--bs-success)", fixed = TRUE)
    expect_false(grepl("triangle-exclamation", h, fixed = TRUE))
  }
  # The same lines listed as an earlier step's keep the back-in-time marker.
  expect_match(html_of(mebr:::.app_confirmation_lines(warn, muted = TRUE)),
               "fa-clock-rotate-left", fixed = TRUE)
  # The flag is no part of what an entry says: a merge keeps it and dedupes on the words.
  merged <- mebr:::.app_merge_confirmations(NULL, rec, build = TRUE)
  expect_identical(sum(vapply(merged, function(e) isTRUE(e$warn), logical(1))), length(warn))
})

# ---- the country by name beside its code -------------------------------------------

test_that("a three-letter code gets its name beside it, a two-letter code keeps its form", {
  skip_if_not_installed("rnaturalearth")
  expect_identical(
    mebr:::.app_country_label(c("AR", "ARG", "FR", "FRA", "NO", "NOR", "NA", "NAM", "arg", "Ar")),
    c("AR (Argentina)", "ARG (Argentina)", "FR (France)", "FRA (France)", "NO (Norway)",
      "NOR (Norway)", "NA (Namibia)", "NAM (Namibia)", "arg (Argentina)", "Ar (Argentina)"))
  # No name known, a blank, or nothing: the code stays as it is.
  expect_identical(mebr:::.app_country_label(c("XX", "XXX", "", NA, "ARGENTINA")),
                   c("XX", "XXX", "", NA, "ARGENTINA"))
  # The site table has it in its Country column.
  t <- mebr:::.app_site_coords(data.frame(SITE_ID = c("P1", "P2"), LATITUDE = c(-45.1, 46.1),
    LONGITUDE = c(-70.2, 2.2), EPSG = 4326L, COUNTRY_CODE = c("ARG", "FR")))
  expect_identical(t$Country, c("ARG (Argentina)", "FR (France)"))
  # And the swap comparison's.
  s <- mebr:::.app_swap_table(data.frame(SITE_ID = "P1", LATITUDE = -45.1, LONGITUDE = -70.2,
                                         COUNTRY_CODE = "ARG"))
  expect_identical(s$Country, "ARG (Argentina)")
})

# ---- "Show me the Major findings" is a button ---------------------------------------

test_that("the Major findings control is a button with the same text and action", {
  gate <- function(n) mebr:::.banner_major_gate(n, locked = shiny::div("locked"),
                                                live = shiny::div("live"), note = shiny::div("note"))
  for (n in c(5L, 1L)) {
    h <- html_of(gate(n))
    txt <- if (n == 1L) "Show me the Major finding" else "Show me the Major findings"
    expect_match(h, sprintf(">%s</button>", txt), fixed = TRUE)
    # A button (filled in the Major colour), with the class and
    # tab the one handler reads.
    expect_match(h, "<button type=\"button\" class=\"btn btn-major btn-sm mebr-tab-link mebr-show-major\" data-tab=\"Findings\">",
                 fixed = TRUE)
    expect_false(grepl(sprintf(">%s</a>", txt), h, fixed = TRUE))
  }
  # The question around it is as it was.
  expect_match(text(gate(5L)), "You have 5 Major findings. Look at them before you build?",
               fixed = TRUE)
  expect_match(text(gate(5L)), "such as a value that looks wrong. Show me the Major findings",
               fixed = TRUE)
  # The delegated click handler reads the class, so a button works as the link did.
  ui <- paste(readLines(testthat::test_path("..", "..", "R", "app_ui.R"), warn = FALSE),
              collapse = "\n")
  skip_if_not(nzchar(ui), "package sources not available")
  expect_match(ui, "e.target.closest('.mebr-tab-link')", fixed = TRUE)
  expect_match(ui, "tl.classList.contains('mebr-show-major')", fixed = TRUE)
  # Any other tab link is still a link.
  expect_match(html_of(mebr:::.app_tab_link("Go", "Verify")), "<a class=\"mebr-tab-link\"",
               fixed = TRUE)
})

# ---- a confirmed coordinate answer counts in every build

test_that("the 'first' route reads as approved (reworded: two whole sentences after the link)", {
  h <- text(mebr:::.app_question_routes())
  expect_match(h, paste("Build the report and workbook first : they are made from your file as it is",
                        "now, without the answers you have not yet applied. They are not a submission",
                        "package, but they show what we found."), fixed = TRUE)
  expect_false(grepl("On your data without the answers", h, fixed = TRUE))
  expect_false(grepl("as you sent it", h, fixed = TRUE))
  expect_false(grepl("before any of your answers are applied", h, fixed = TRUE))
})

test_that("a made coordinate decision is applied by every build, an open one is not", {
  geo <- function(d) list(verdicts = c(X = "PASS"), geo_decision = d,
    flags = data.frame(flag_code = "GEO_LATLON_SWAP", severity = "Major"),
    geo_transforms = NULL)
  made <- mebr:::.app_geo_decision_made
  expect_false(made(list()))
  expect_false(made(list(geo_decision = "")))
  expect_false(made(list(geo_decision = NA_character_)))
  for (d in c("confirmed", "swapped", "wgs84", "as_submitted"))
    expect_true(made(geo(d)))
  as_sent <- mebr:::.app_geo_as_sent
  # The report on the data without the answers waiting on Apply: as sent until
  # the decision is made.
  expect_true(as_sent(geo(NULL), review = TRUE, keep_answers = FALSE))
  expect_true(as_sent(geo(""), review = TRUE, keep_answers = FALSE))
  for (d in c("confirmed", "swapped", "wgs84", "as_submitted"))
    expect_false(as_sent(geo(d), review = TRUE, keep_answers = FALSE))
  # A package build never reports them as sent, a report that keeps the answers
  # does while the decision is open, as before.
  expect_false(as_sent(geo("confirmed"), review = FALSE))
  expect_false(as_sent(geo(NULL), review = FALSE))
  expect_true(as_sent(geo(NULL), review = TRUE, keep_answers = TRUE))
  expect_false(as_sent(geo("confirmed"), review = TRUE, keep_answers = TRUE))
  # No coordinate question at all: as sent, as before.
  expect_true(as_sent(list(verdicts = c(X = "PASS")), review = TRUE, keep_answers = FALSE))
})

test_that("the record gives an applied coordinate answer its usual line, not 'as you sent them'", {
  note <- paste("The report and workbook describe your data as you sent it, so they show your",
                "coordinates as you sent them.")
  rec_of <- function(rv, case, ...) mebr:::.app_submitter_confirmations(rv, get_none,
    review = TRUE, keep_answers = FALSE, geo_case = case, ...)
  geo_of <- function(rec) Filter(function(e) identical(e$topic, "Coordinates"), rec)
  built_of <- function(rec) Filter(function(e) identical(e$topic, mebr:::.APP_BUILD_TOPIC), rec)
  said <- function(rec) paste(vapply(rec, function(e) paste(e$answer, e$asked), ""), collapse = " ")

  # The swap, confirmed: applied by the build, in the usual words.
  rv_a <- list(verdicts = c(X = "PASS"), geo_decision = "confirmed",
               flags = data.frame(flag_code = "GEO_LATLON_SWAP", severity = "Major"))
  rec <- rec_of(rv_a, "swap_impossible", geo_as_sent = FALSE, apply_swap = TRUE,
                unapplied = "Choose a licence for the rows that give no licence")
  g <- geo_of(rec)
  expect_length(g, 1L)
  expect_identical(g[[1]]$class, "changed_on_request")
  expect_identical(g[[1]]$answer, "Build with the swapped coordinates")
  expect_identical(g[[1]]$asked, "Swap latitude and longitude.")
  expect_false(isTRUE(g[[1]]$warn))
  expect_false(grepl("as you sent them", said(rec), fixed = TRUE))
  # The answer waiting on Apply is listed as not in the report, beside it.
  un <- Filter(function(e) isTRUE(e$warn), rec)
  expect_length(un, 1L)
  expect_match(un[[1]]$asked, "1 answer on the Review tab not yet applied, so it is not in this report: ", fixed = TRUE)
  # The note on what was built does not claim the data as sent over a swap.
  b <- built_of(rec)
  expect_true(any(vapply(b, function(e) identical(e$asked, paste(
    "No package was built. The report and workbook give the findings for your data with the",
    "changes you chose applied. The workbook's sheets still show your data as you sent it.")),
    logical(1))))

  # The coordinate system.
  rv_c <- list(verdicts = c(X = "PASS"), geo_decision = "wgs84",
               flags = data.frame(flag_code = "GEO_CRS_MISMATCH", severity = "Major"))
  g <- geo_of(rec_of(rv_c, "crs_wgs84", geo_as_sent = FALSE, apply_crs4326 = TRUE))
  expect_identical(g[[1]]$asked, "Set the coordinate system to WGS84.")

  # The submitter ticks "I've checked the map below and these coordinates are
  # right." for coordinates that the cleaning step had already corrected. The
  # test puts one such correction in the app's log of coordinate corrections
  # (rv$geo_transforms) and checks only the line that the record of the
  # submitter's answers writes for it. With no package built, that line reads
  # "Your report and workbook use this correction."
  tr <- data.frame(stage = "repair_coordinates", n_affected = 3L,
                   original = "-34.1", canonical = "34.1", note = "added missing minus signs",
                   stringsAsFactors = FALSE)
  rv_p <- list(verdicts = c(X = "PASS"), geo_decision = "confirmed", geo_transforms = tr,
               flags = data.frame(flag_code = character(0), severity = character(0)))
  rec <- rec_of(rv_p, "none", geo_as_sent = FALSE)
  g <- geo_of(rec)
  expect_length(g, 1L)
  expect_identical(g[[1]]$class, "confirmed_our_change")
  expect_identical(g[[1]]$asked, "Your report and workbook use this correction.")
  expect_false(grepl("as you sent them", said(rec), fixed = TRUE))

  # A tick that changes nothing (a country mismatch ticked): the data is as sent,
  # and the note on what was built still says so.
  rv_m <- list(verdicts = c(X = "PASS"), geo_decision = "confirmed",
               flags = data.frame(flag_code = "GEO_COUNTRY_MISMATCH", severity = "Major"))
  rec <- rec_of(rv_m, "mismatch_only", geo_as_sent = FALSE)
  expect_identical(geo_of(rec)[[1]]$asked,
                   "No change. Your coordinates are kept as you submitted them.")
  expect_true(any(vapply(built_of(rec), function(e) identical(e$asked,
    "No package was built. The report and workbook describe your data as you sent it."),
    logical(1))))

  # No decision made: nothing about the coordinates, the note as it was.
  rec <- rec_of(list(verdicts = c(X = "PASS")), "none", geo_as_sent = TRUE)
  expect_length(geo_of(rec), 0L)

  # A caller that still asks for the report on the data as sent (the default for
  # a review that keeps no answers) gets the line, flagged with the warning sign.
  rec <- rec_of(list(verdicts = c(X = "PASS"), geo_decision = "swapped"), "swap_optional")
  g <- geo_of(rec)
  expect_match(g[[1]]$asked, note, fixed = TRUE)
  expect_true(isTRUE(g[[1]]$warn))
})

# ---- the sensors with no height, in a table on the height card

md_heights <- function(n, with_site = TRUE, meas = "TEMPERATURE") {
  d <- data.frame(META_ID = seq_len(n), RAW_DATA_IDENTIFIER = sprintf("S%02d_T1", seq_len(n)),
                  LOGGER_CODE = sprintf("L%02d", seq_len(n)), SENSOR_CODE = rep("T1", n),
                  MICROCLIMATE_MEASUREMENT = rep(meas, n), SENSOR_HEIGHT = NA_real_,
                  stringsAsFactors = FALSE)
  if (with_site) d$SITE_ID <- sprintf("SITE%d", seq_len(n))
  d
}
card_rows <- function(h) {
  tr <- regmatches(h, gregexpr("(?s)<tr>.*?</tr>", h, perl = TRUE))[[1]]
  lapply(tr, function(r) {
    cells <- regmatches(r, gregexpr("(?s)<t[hd][^>]*>(.*?)</t[hd]>", r, perl = TRUE))[[1]]
    gsub("<[^>]+>", "", cells)
  })
}

test_that("the card lists every sensor with no height", {
  md <- md_heights(12)
  d <- mebr:::detect_missing_heights(list(Metadata = md))[[1]]
  h <- html_of(mebr:::.app_verify_card_missing_height(d, md))
  rows <- card_rows(h)
  # meta_id, the template's own name, comes after Row.
  expect_identical(rows[[1]], c("Row", "meta_id", "Raw_data_identifier", "Site", "Logger",
                                "Sensor", "Measurement"))
  expect_length(rows, 13L)                      # the header and all twelve sensors, with no "and N more" line
  # Row is the row of the review workbook's Metadata tab: the column names are row 1.
  expect_identical(rows[[2]], c("2", "1", "S01_T1", "SITE1", "L01", "T1", "TEMPERATURE"))
  expect_identical(rows[[13]], c("13", "12", "S12_T1", "SITE12", "L12", "T1", "TEMPERATURE"))
  expect_false(grepl("more.", h, fixed = TRUE))
  # The table sits with the question, after the measurement types and before the box.
  expect_lt(regexpr("By measurement type", h, fixed = TRUE),
            regexpr("<table", h, fixed = TRUE))
  expect_lt(regexpr("<table", h, fixed = TRUE),
            regexpr("verify_height_value", h, fixed = TRUE))
  # The card's lead names the matter only; the two answers (fill in one height
  # here, or add the heights to the file) are the radio buttons after the table.
  expect_match(h, "12 sensors have no height.", fixed = TRUE)
  expect_false(grepl("enter it here; if not", h, fixed = TRUE))
})

test_that("one sensor, no 'and N more'; a missing column is an empty cell", {
  md <- md_heights(1, with_site = FALSE)
  d <- mebr:::detect_missing_heights(list(Metadata = md))[[1]]
  h <- html_of(mebr:::.app_verify_card_missing_height(d, md))
  rows <- card_rows(h)
  expect_length(rows, 2L)
  expect_identical(rows[[2]], c("2", "1", "S01_T1", "", "L01", "T1", "TEMPERATURE"))
  expect_false(grepl("more.", h, fixed = TRUE))
  # The lead only (the two answers are the radio's).
  expect_match(h, "One sensor has no height.", fixed = TRUE)
  expect_false(grepl("Enter it here", h, fixed = TRUE))
  # Exactly ten: all shown, no last line.
  md10 <- md_heights(10)
  d10 <- mebr:::detect_missing_heights(list(Metadata = md10))[[1]]
  h10 <- html_of(mebr:::.app_verify_card_missing_height(d10, md10))
  expect_length(card_rows(h10), 11L)
  expect_false(grepl("more.", h10, fixed = TRUE))
})

test_that("only the sensors with no height are listed, with their own Metadata row numbers", {
  md <- md_heights(6)
  md$SENSOR_HEIGHT <- c(10, NA, 20, NA, 30, 40)
  d <- mebr:::detect_missing_heights(list(Metadata = md))[[1]]
  rows <- card_rows(html_of(mebr:::.app_height_missing_table(d, md)))
  expect_identical(vapply(rows[-1], `[`, "", 1L), c("3", "5"))
  expect_identical(vapply(rows[-1], `[`, "", 2L), c("2", "4"))               # their meta_ids
  expect_identical(vapply(rows[-1], `[`, "", 3L), c("S02_T1", "S04_T1"))
})

test_that("without the Metadata, or with rows that are not in it, there is no table", {
  md <- md_heights(3)
  d <- mebr:::detect_missing_heights(list(Metadata = md))[[1]]
  expect_null(mebr:::.app_height_missing_table(d, NULL))
  expect_null(mebr:::.app_height_missing_table(d, md[0, ]))
  expect_null(mebr:::.app_height_missing_table(d, md[1:2, ]))
  h <- html_of(mebr:::.app_verify_card_missing_height(d))
  expect_false(grepl("<table", h, fixed = TRUE))
  expect_match(h, "3 sensors have no height.", fixed = TRUE)
  # Column names as the app's Metadata preview has them, whatever their case.
  low <- md; names(low) <- c("meta_id", "Raw_data_identifier", "Logger_code", "Sensor_code",
                            "Microclimate_measurement", "Sensor_height", "Site_ID")
  expect_identical(card_rows(html_of(mebr:::.app_height_missing_table(d, low)))[[2]],
                   c("2", "1", "S01_T1", "SITE1", "L01", "T1", "TEMPERATURE"))
})

test_that("the cards pass the Metadata to the height card", {
  md <- md_heights(4)
  d <- mebr:::detect_missing_heights(list(Metadata = md))
  h <- html_of(mebr:::.app_verify_cards(list(), missing_height_detections = d, meta = md))
  expect_length(card_rows(h), 5L)
  expect_false(grepl("<table", html_of(mebr:::.app_verify_cards(list(),
                       missing_height_detections = d)), fixed = TRUE))
})
