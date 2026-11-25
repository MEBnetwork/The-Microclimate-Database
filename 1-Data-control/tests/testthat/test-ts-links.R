# This file tests the links to the Timeseries findings tab. There are three: one
# on a Findings card whose finding has a plot there, one line above the findings
# list, and the words in the sentence on the Your file tab. The first two appear
# only for plots the check (or a build) actually drew.

skip_if_not_installed("shiny")
skip_if_not_installed("bslib")

html_of <- function(x) paste(as.character(x), collapse = " ")
# The words a reader sees: the tags taken out and the white space made one space.
plain_of <- function(x) trimws(gsub("[[:space:]]+", " ", gsub("<[^>]+>", "", html_of(x))))
tl_png <- function(path) { writeBin(as.raw(c(137, 80, 78, 71)), path); path }

# A folder of flagged-sensor plots as the check or a build leaves it: a picture for each
# row of `rows` (rdi, sensor, codes) and the manifest.
tl_flagged <- function(dir, rows) {
  d <- file.path(dir, "flagged"); dir.create(d, showWarnings = FALSE)
  files <- sprintf("f%02d.png", seq_len(nrow(rows)))
  for (f in files) tl_png(file.path(d, f))
  utils::write.csv(cbind(data.frame(file = files, stringsAsFactors = FALSE), rows, height = 15),
                   file.path(d, "_manifest.csv"), row.names = FALSE)
  d
}
tl_sensors <- function(...) {
  x <- list(...)
  data.frame(rdi = vapply(x, `[`, "", 1L), sensor = vapply(x, `[`, "", 2L),
             codes = vapply(x, `[`, "", 3L), stringsAsFactors = FALSE)
}
# One pair as the check's previews hold it.
tl_pair <- function(dir, p, code, severity, a, b)
  list(path = tl_png(file.path(dir, sprintf("c%d.png", p))), pair = p, caption = "A caption.",
       alt = "An alt.", severity = severity, code = code, name_a = a, name_b = b)
tl_pv <- function(flagged_dir = NA_character_, copied = list())
  list(flagged_dir = flagged_dir, flagged_n = 0L, flagged_more = 0L, copied = copied,
       copied_total = length(copied), planned = 0L, failed = 0L)

SERIES <- "TS_DUPLICATE_SERIES"; TFRAME <- "TS_DUPLICATE_TIMEFRAME"
LINK_RE <- "Show the plots? on the Timeseries findings tab"

# The links on the card of one finding, from the Findings tab's html.
card_links <- function(h, code) {
  pieces <- strsplit(h, "<div class=\"flagx\">", fixed = TRUE)[[1L]][-1L]
  piece <- pieces[grepl(sprintf("<span class=\"fcode\">%s</span>", code), pieces, fixed = TRUE)]
  stopifnot(length(piece) >= 1L)
  regmatches(piece[1L], gregexpr(LINK_RE, piece[1L]))[[1L]]
}
# The cards of the findings of `codes` (severity `sev` each) under the plots `idx`.
tl_cards <- function(codes, sev, idx) {
  fl <- data.frame(sheet = "TIMESERIES", column = NA_character_, severity = sev,
                   flag_code = codes, stringsAsFactors = FALSE)
  html_of(.render_flags_accordion(fl, ts_plots = idx))
}
ALL_CODES <- c(SERIES, SERIES, TFRAME, "TEMP_RANGE_UNUSUAL", "TEMP_FAILURE_SENTINEL",
               "TEMP_FLATLINE_SUSPECTED", "TEMP_SPIKE_SUSPECTED", "TS_REGIME_CHANGE_AMPLITUDE")
ALL_SEV <- c("Critical", "Major", "Major", "Major", "Major", "Major", "Minor", "Major")

# ---- the texts --------------------------------------------------------------------------

test_that("the three texts are as specified, word for word", {
  # 1. The link on a card: one plot, several.
  expect_identical(.app_ts_card_link_text(1L), "Show the plot on the Timeseries findings tab")
  expect_identical(.app_ts_card_link_text(2L), "Show the plots on the Timeseries findings tab")
  expect_identical(.app_ts_card_link_text(30L), "Show the plots on the Timeseries findings tab")
  # 2. The Your file sentence: the same words as before, the tab's name the link.
  for (nm in c("intro", "intro_no_excel", "no_sheets")) {
    tx <- .YF_TEXT[[nm]]
    expect_identical(plain_of(.yf_with_ts_link(tx)), tx, info = nm)
    h <- html_of(.yf_with_ts_link(tx))
    expect_match(h, "<a class=\"mebr-tab-link\" data-tab=\"Flagged timeseries\" data-scroll=\"details_anchor\" href=\"#\">Timeseries findings tab</a>.",
                 fixed = TRUE, info = nm)
  }
  expect_identical(.YF_TEXT$intro, paste(
    "Your file as you sent it, with the rows that have a finding marked.",
    "Row numbers are the row numbers in Excel. Empty rows and columns are left out.",
    "Time series sheets are not shown here; their findings are on the Timeseries findings tab."))
  # A text without the words comes back as it is.
  expect_identical(.yf_with_ts_link("Nothing to link."), "Nothing to link.")
  # 3. The line above the findings: six sensors, one sensor.
  six <- list(flagged = tl_sensors(c("A", "T1", "X"), c("A", "T2", "X"), c("B", "T1", "X"),
                                   c("B", "T2", "X"), c("C", "T1", "X"), c("C", "T2", "X")),
              copied = .app_ts_plot_index(NULL)$copied)
  expect_identical(plain_of(.app_ts_findings_line(six)),
                   "The plots of 6 sensors are on the Timeseries findings tab.")
  one <- list(flagged = tl_sensors(c("A", "T1", "X")), copied = six$copied)
  expect_identical(plain_of(.app_ts_findings_line(one)),
                   "The plot of 1 sensor is on the Timeseries findings tab.")
  expect_match(html_of(.app_ts_findings_line(one)),
               "<a class=\"mebr-tab-link\" data-tab=\"Flagged timeseries\" data-scroll=\"details_anchor\" href=\"#\">Timeseries findings tab</a>.",
               fixed = TRUE)
})

test_that("the texts keep the house style and are marked as approved in the source", {
  txt <- c(.app_ts_card_link_text(1L), .app_ts_card_link_text(5L),
           plain_of(.app_ts_findings_line(list(flagged = tl_sensors(c("A", "T", "X")),
                                               copied = .app_ts_plot_index(NULL)$copied))),
           plain_of(.app_ts_findings_line(list(flagged = tl_sensors(c("A", "T", "X"), c("B", "T", "X")),
                                               copied = .app_ts_plot_index(NULL)$copied))))
  dash <- paste(intToUtf8(c(0x2014L, 0x2013L), multiple = TRUE), collapse = "|")
  for (t in txt) {
    expect_false(grepl(dash, t))
    expect_false(grepl("reading|\\bfire[sd]?\\b|worksheet|spreadsheet", t, ignore.case = TRUE))
    # "Timeseries findings tab" is the tab's name; the one-word form is only that.
    expect_identical(lengths(regmatches(t, gregexpr("[Tt]imeseries", t))), 1L)
    expect_match(t, "Timeseries findings tab", fixed = TRUE)
  }
})

# ---- when they appear -----------------------------------------------------------------------

test_that("with no plot there is no link and no line, whatever the findings", {
  idx <- .app_ts_plot_index(NULL)
  expect_identical(nrow(idx$flagged), 0L)
  expect_identical(nrow(idx$copied), 0L)
  expect_null(.app_ts_findings_line(idx))
  expect_null(.app_ts_findings_line(NULL))
  for (i in seq_along(ALL_CODES)) expect_null(.app_ts_card_link(idx, ALL_CODES[i], ALL_SEV[i]))
  h <- tl_cards(ALL_CODES, ALL_SEV, idx)
  expect_false(grepl("ts-link|Flagged timeseries|The plots? of [0-9]+ sensors?", h))
  # The previews of a check that drew nothing are the same, and so is a folder with no picture.
  d <- withr::local_tempdir()
  expect_identical(.app_ts_plot_index(tl_pv()), idx)
  expect_identical(.app_ts_plot_index(tl_pv(flagged_dir = d)), idx)
  expect_identical(.app_ts_plot_index(NULL, d, d), idx)
  # No findings list, no cards: the Findings tab says so and has no line (see the end-to-end tests).
  expect_false(grepl("ts-link", html_of(.render_flags_accordion(NULL, ts_plots = idx))))
})

test_that("a file with only copied pairs: the links of the pairs' findings, the line counts the pairs' sensors", {
  d <- withr::local_tempdir()
  idx <- .app_ts_plot_index(tl_pv(copied = list(
    tl_pair(d, 1L, SERIES, "Critical", "A1", "B1"), tl_pair(d, 2L, TFRAME, "Major", "A2", "B2"))))
  expect_identical(.app_ts_sensor_n(idx), 4L)
  expect_identical(plain_of(.app_ts_findings_line(idx)),
                   "The plots of 4 sensors are on the Timeseries findings tab.")
  h <- tl_cards(ALL_CODES, ALL_SEV, idx)
  # The copied series that blocks and the timeframe have one plot each; the series answered
  # (Major) has none of its own, and the temperature findings have none.
  expect_identical(card_links(h, SERIES)[1L], "Show the plot on the Timeseries findings tab")
  expect_identical(card_links(h, TFRAME), "Show the plot on the Timeseries findings tab")
  for (code in c("TEMP_RANGE_UNUSUAL", "TEMP_FAILURE_SENTINEL", "TEMP_FLATLINE_SUSPECTED",
                 "TEMP_SPIKE_SUSPECTED", "TS_REGIME_CHANGE_AMPLITUDE"))
    expect_length(card_links(h, code), 0L)
  expect_identical(lengths(regmatches(h, gregexpr(LINK_RE, h))), 2L)
})

test_that("a card counts the plots of its own code and severity: one plot, several", {
  d <- withr::local_tempdir()
  idx <- .app_ts_plot_index(tl_pv(copied = list(
    tl_pair(d, 1L, SERIES, "Critical", "A1", "B1"), tl_pair(d, 2L, SERIES, "Critical", "A2", "B2"),
    tl_pair(d, 3L, SERIES, "Major", "A3", "B3"), tl_pair(d, 4L, TFRAME, "Major", "A4", "B4"))))
  expect_identical(.app_ts_link_n(idx, SERIES, "Critical"), 2L)
  expect_identical(.app_ts_link_n(idx, SERIES, "Major"), 1L)
  expect_identical(.app_ts_link_n(idx, TFRAME, "Major"), 1L)
  expect_identical(.app_ts_link_n(idx, SERIES, "Minor"), 0L)
  # The copied series that blocks has two plots, the one answered has one, on a card of its own.
  expect_identical(card_links(tl_cards(SERIES, "Critical", idx), SERIES),
                   "Show the plots on the Timeseries findings tab")
  expect_identical(card_links(tl_cards(SERIES, "Major", idx), SERIES),
                   "Show the plot on the Timeseries findings tab")
  expect_identical(card_links(tl_cards(TFRAME, "Major", idx), TFRAME),
                   "Show the plot on the Timeseries findings tab")
  expect_length(card_links(tl_cards(SERIES, "Minor", idx), SERIES), 0L)
  expect_identical(.app_ts_sensor_n(idx), 8L)
})

test_that("a file with only flagged sensors: the links of their findings, one plot or several", {
  d <- withr::local_tempdir()
  fd <- tl_flagged(d, tl_sensors(c("R1", "T1", "TEMP_SPIKE_SUSPECTED"),
                                 c("R1", "T2", "TEMP_RANGE_UNUSUAL TEMP_SPIKE_SUSPECTED"),
                                 c("R2", "T1", "TEMP_FLATLINE_SUSPECTED")))
  idx <- .app_ts_plot_index(tl_pv(flagged_dir = fd))
  expect_identical(nrow(idx$flagged), 3L)
  expect_identical(.app_ts_sensor_n(idx), 3L)
  expect_identical(plain_of(.app_ts_findings_line(idx)),
                   "The plots of 3 sensors are on the Timeseries findings tab.")
  h <- tl_cards(ALL_CODES, ALL_SEV, idx)
  expect_identical(card_links(h, "TEMP_SPIKE_SUSPECTED"), "Show the plots on the Timeseries findings tab")
  expect_identical(card_links(h, "TEMP_RANGE_UNUSUAL"), "Show the plot on the Timeseries findings tab")
  expect_identical(card_links(h, "TEMP_FLATLINE_SUSPECTED"), "Show the plot on the Timeseries findings tab")
  # No plot for it: no link. The regime finding has plots only through a temperature finding,
  # so it has no link of its own either way.
  expect_length(card_links(h, "TEMP_FAILURE_SENTINEL"), 0L)
  expect_length(card_links(h, "TS_REGIME_CHANGE_AMPLITUDE"), 0L)
  expect_length(card_links(h, SERIES), 0L)
  expect_length(card_links(h, TFRAME), 0L)
  # One sensor: the singular line.
  one <- .app_ts_plot_index(tl_pv(flagged_dir = tl_flagged(withr::local_tempdir(),
                                                           tl_sensors(c("R1", "T1", "TEMP_SPIKE_SUSPECTED")))))
  expect_identical(plain_of(.app_ts_findings_line(one)),
                   "The plot of 1 sensor is on the Timeseries findings tab.")
})

test_that("both kinds of plot, and a sensor in a pair and in a flagged plot counts once", {
  d <- withr::local_tempdir()
  # A1 is flagged and in the first pair; X, column T1 is flagged and X, column T2 is in the
  # second pair with it; R9 is flagged on its own.
  fd <- tl_flagged(d, tl_sensors(c("A1", "clim_ts_values", "TEMP_SPIKE_SUSPECTED"),
                                 c("X", "T1", "TEMP_SPIKE_SUSPECTED"),
                                 c("R9", "T1", "TEMP_RANGE_UNUSUAL")))
  idx <- .app_ts_plot_index(tl_pv(flagged_dir = fd, copied = list(
    tl_pair(d, 1L, SERIES, "Critical", "A1", "B1"),
    tl_pair(d, 2L, TFRAME, "Major", "X, column T1", "X, column T2"))))
  # Flagged: A1, X/T1, R9. Pairs add B1 and X/T2: five sensors, not seven.
  expect_identical(.app_ts_sensor_n(idx), 5L)
  expect_identical(plain_of(.app_ts_findings_line(idx)),
                   "The plots of 5 sensors are on the Timeseries findings tab.")
  h <- tl_cards(ALL_CODES, ALL_SEV, idx)
  expect_identical(card_links(h, SERIES)[1L], "Show the plot on the Timeseries findings tab")
  expect_identical(card_links(h, TFRAME), "Show the plot on the Timeseries findings tab")
  expect_identical(card_links(h, "TEMP_SPIKE_SUSPECTED"), "Show the plots on the Timeseries findings tab")
  expect_identical(card_links(h, "TEMP_RANGE_UNUSUAL"), "Show the plot on the Timeseries findings tab")
  # The same sensor twice in the pairs counts once too.
  twice <- .app_ts_plot_index(tl_pv(copied = list(
    tl_pair(d, 1L, SERIES, "Critical", "A", "B"), tl_pair(d, 2L, TFRAME, "Major", "A", "C"))))
  expect_identical(.app_ts_sensor_n(twice), 3L)
})

test_that("a picture that is not on disk is not counted, and the check's plots win over a build's, as on the tab", {
  d <- withr::local_tempdir()
  pair <- tl_pair(d, 1L, SERIES, "Critical", "A1", "B1")
  unlink(pair$path)
  expect_identical(nrow(.app_ts_plot_index(tl_pv(copied = list(pair)))$copied), 0L)
  fd <- tl_flagged(d, tl_sensors(c("R1", "T1", "TEMP_SPIKE_SUSPECTED"), c("R2", "T1", "TEMP_SPIKE_SUSPECTED")))
  unlink(file.path(fd, "f02.png"))
  expect_identical(.app_ts_plot_index(tl_pv(flagged_dir = fd))$flagged$rdi, "R1")
  # The check drew plots (pv is not NULL): the build's folders are not looked at, as the tab does.
  bd <- tl_flagged(withr::local_tempdir(), tl_sensors(c("B1", "T1", "TEMP_SPIKE_SUSPECTED")))
  expect_identical(nrow(.app_ts_plot_index(tl_pv(), bd, NULL)$flagged), 0L)
  expect_identical(.app_ts_plot_index(NULL, bd, NULL)$flagged$rdi, "B1")
})

test_that("a build's own plots get the links too: its manifests carry the codes and the sensors", {
  skip_if_not_installed("ggplot2"); skip_if_not_installed("cowplot"); skip_if_not_installed("png")
  skip_if_not_installed("digest")
  # The flagged-sensor manifest.
  tb <- list(per_row = data.frame(sheet = "S", rdi = c("R1", "R1", "R2"), sensor_col = c("T1", "T1", "T2"),
                                  row = c(1L, 2L, 70L), value = c(80, 81, 5),
                                  flag_code = c("TEMP_RANGE_UNUSUAL", "TEMP_SPIKE_SUSPECTED", "TEMP_RANGE_UNUSUAL"),
                                  note = NA_character_, stringsAsFactors = FALSE))
  n <- 60L; t <- as.POSIXct("2023-06-01", tz = "UTC") + (seq_len(n) - 1L) * 3600
  ts <- data.frame(Raw_data_identifier = rep(c("R1", "R2"), each = n),
                   Year = 2023L, Month = 6L, Day = rep(as.integer(format(t, "%d")), 2L),
                   Time = rep(format(t, "%H:%M:%S"), 2L), T1 = c(10 + sin(seq_len(n)), rep(NA, n)),
                   T2 = c(rep(NA, n), 12 + cos(seq_len(n))), check.names = FALSE)
  out <- withr::local_tempdir()
  pl <- suppressWarnings(.build_flagged_ts_plots(tb, list(`Raw time series data` = ts), out))
  skip_if(is.null(pl), "no flagged plot could be drawn here")
  man <- utils::read.csv(file.path(out, "_manifest.csv"), stringsAsFactors = FALSE, colClasses = "character")
  expect_true("codes" %in% names(man))
  expect_identical(man$codes[man$rdi == "R1"], "TEMP_RANGE_UNUSUAL TEMP_SPIKE_SUSPECTED")
  idx <- .app_ts_plot_index(NULL, out, NULL)
  expect_identical(.app_ts_link_n(idx, "TEMP_SPIKE_SUSPECTED"), 1L)
  expect_identical(.app_ts_link_n(idx, "TEMP_RANGE_UNUSUAL"), nrow(idx$flagged))
  # The copied-pair manifest, as a build writes it.
  cd <- withr::local_tempdir()
  tl_png(file.path(cd, "copied_01.png"))
  utils::write.csv(data.frame(file = "copied_01.png", pair = 1L, caption = "A caption.", alt = "An alt.",
                              severity = "Critical", code = SERIES, name_a = "A1", name_b = "B1",
                              stringsAsFactors = FALSE), file.path(cd, "_manifest.csv"),
                   row.names = FALSE, fileEncoding = "UTF-8")
  idx2 <- .app_ts_plot_index(NULL, NULL, cd)
  expect_identical(.app_ts_link_n(idx2, SERIES, "Critical"), 1L)
  expect_identical(.app_ts_sensor_n(idx2), 2L)
  # An older manifest (no names, no severity) still gives the card its link, and counts no sensor.
  utils::write.csv(data.frame(file = "copied_01.png", pair = 1L, caption = "A caption.", alt = "An alt.",
                              code = SERIES, stringsAsFactors = FALSE), file.path(cd, "_manifest.csv"),
                   row.names = FALSE, fileEncoding = "UTF-8")
  idx3 <- .app_ts_plot_index(NULL, NULL, cd)
  expect_identical(.app_ts_link_n(idx3, SERIES, "Critical"), 1L)
  expect_identical(.app_ts_sensor_n(idx3), 0L)
  expect_null(.app_ts_findings_line(idx3))
})

# ---- where the links go -----------------------------------------------------------------------

test_that("the links switch to the Timeseries findings tab; a card's lands on its section, the others on the tab strip", {
  d <- withr::local_tempdir()
  fd <- tl_flagged(d, tl_sensors(c("R1", "T1", "TEMP_SPIKE_SUSPECTED")))
  idx <- .app_ts_plot_index(tl_pv(flagged_dir = fd, copied = list(tl_pair(d, 1L, SERIES, "Critical", "A1", "B1"))))
  copied <- html_of(.app_ts_card_link(idx, SERIES, "Critical"))
  flagged <- html_of(.app_ts_card_link(idx, "TEMP_SPIKE_SUSPECTED", "Minor"))
  expect_match(copied, "class=\"mebr-tab-link ts-link\" data-tab=\"Flagged timeseries\" data-scroll=\"ts_copied_anchor\"", fixed = TRUE)
  expect_match(flagged, "class=\"mebr-tab-link ts-link\" data-tab=\"Flagged timeseries\" data-scroll=\"ts_flagged_anchor\"", fixed = TRUE)
  expect_match(copied, "fa-chart-line", fixed = TRUE)
  # The tab the links name is the tab the page has, by its value ...
  ui <- html_of(app_ui())
  expect_match(ui, sprintf("data-value=\"%s\"", .APP_TS_TAB_VALUE), fixed = TRUE)
  expect_identical(.APP_TS_TAB_VALUE, "Flagged timeseries")
  # ... the handler switches to the tab and lands on the element a link names ...
  expect_match(ui, "getAttribute('data-scroll')", fixed = TRUE)
  expect_match(ui, "e.target.closest('.mebr-tab-link')", fixed = TRUE)
  # ... and the two sections have the ids the cards' links name.
  tab <- html_of(.app_timeseries_panel(tl_pv(flagged_dir = fd, copied = list(
    tl_pair(d, 1L, SERIES, "Critical", "A1", "B1"))), NULL, NULL, NULL))
  expect_match(tab, sprintf("id=\"%s\"", .APP_TS_COPIED_ANCHOR), fixed = TRUE)
  expect_match(tab, sprintf("id=\"%s\"", .APP_TS_FLAGGED_ANCHOR), fixed = TRUE)
  expect_identical(c(.APP_TS_COPIED_ANCHOR, .APP_TS_FLAGGED_ANCHOR), c("ts_copied_anchor", "ts_flagged_anchor"))
  # A link that names no place is as it was.
  expect_false(grepl("data-scroll", html_of(.app_tab_link("Go", "Verify")), fixed = TRUE))
  expect_false(grepl("data-scroll", html_of(.app_tab_link("Go", "Verify", button = TRUE)), fixed = TRUE))
  expect_match(html_of(.app_tab_link("Go", "Verify", scroll = "x_anchor")), "data-scroll=\"x_anchor\"", fixed = TRUE)
})

test_that("the link sits beside 'Show these N rows in your file', after 'How to fix', and not on other cards", {
  d <- withr::local_tempdir()
  idx <- .app_ts_plot_index(tl_pv(copied = list(tl_pair(d, 1L, SERIES, "Critical", "A1", "B1"))))
  rows <- shiny::tags$a(class = "yf-link", href = "#", "Show these 2 rows in your file")
  card <- html_of(.flag_row("TIMESERIES", "RAW_DATA_IDENTIFIER", "Critical", SERIES, rows_link = rows,
                            ts_link = .app_ts_card_link(idx, SERIES, "Critical")))
  expect_lt(regexpr("How to fix", card, fixed = TRUE), regexpr("yf-link", card, fixed = TRUE))
  expect_lt(regexpr("yf-link", card, fixed = TRUE), regexpr("ts-link", card, fixed = TRUE))
  # Both links (yf-link and ts-link) are children of the card.
  expect_match(html_of(app_ui()), ".flagx>.ts-link{", fixed = TRUE)
  expect_match(.yf_css(), ".flagx>.yf-link:has(+.ts-link){margin-right:20px;}", fixed = TRUE)
  # Nothing of the Your file tab travels in the page when it is off.
  withr::local_options(mebr.app_your_file = FALSE)
  expect_false(grepl("yf-link", html_of(app_ui()), fixed = TRUE))
  # A card of the Your file tab (its "How to fix" opened by the reader) has none.
  yf <- html_of(.flag_row("TIMESERIES", "RAW_DATA_IDENTIFIER", "Critical", SERIES, fix_open = TRUE))
  expect_false(grepl("ts-link", yf, fixed = TRUE))
})

# ---- the app, end to end --------------------------------------------------------------------------

test_that("the Findings tab is only counted from the plots the tab shows: the list, the line and the card links follow rv (end to end)", {
  skip_on_cran()
  for (p in c("DT", "callr")) skip_if_not_installed(p)
  skip_if_not(file.exists(testthat::test_path("fixtures", "ExamplePass.xlsx")))
  d <- withr::local_tempdir()
  fd <- tl_flagged(d, tl_sensors(c("R1", "T1", "TEMP_SPIKE_SUSPECTED"), c("R2", "T1", "TEMP_SPIKE_SUSPECTED")))
  pv <- tl_pv(flagged_dir = fd, copied = list(tl_pair(d, 1L, SERIES, "Critical", "A1", "B1")))
  fl <- data.frame(sheet = "TIMESERIES", column = NA_character_, severity = c("Critical", "Minor"),
                   flag_code = c(SERIES, "TEMP_SPIKE_SUSPECTED"), stringsAsFactors = FALSE)
  got <- new.env()
  shiny::testServer(app_server, {
    rv$verdicts <- c(X = "FAIL"); rv$flags <- fl
    session$flushReact()
    got$none <- html_of(output$flags$html)
    rv$ts_previews <- pv
    session$flushReact()
    got$with <- html_of(output$flags$html)
    rv$ts_previews <- NULL
    session$flushReact()
    got$off <- html_of(output$flags$html)
    # A build's plots when the check drew none.
    rv$review_ts_dir <- fd
    session$flushReact()
    got$build <- html_of(output$flags$html)
  })
  expect_false(grepl("ts-link|Flagged timeseries|The plots? of [0-9]+ sensors?", got$none))
  expect_match(got$with, "The plots of 4 sensors are on the", fixed = TRUE)
  expect_identical(lengths(regmatches(got$with, gregexpr(LINK_RE, got$with))), 2L)
  # The line is above the list.
  expect_lt(regexpr("The plots of 4 sensors", got$with, fixed = TRUE), regexpr("flags-accordion", got$with, fixed = TRUE))
  expect_false(grepl("ts-link|Flagged timeseries|The plots? of [0-9]+ sensors?", got$off))
  expect_match(got$build, "The plots of 2 sensors are on the", fixed = TRUE)
  expect_identical(lengths(regmatches(got$build, gregexpr(LINK_RE, got$build))), 1L)
})
