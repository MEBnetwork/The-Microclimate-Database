# Three small parts of the app. K2a, T1 and T3 are only labels for them; T1 and
# T3 also appear in the test names:
#   K2a  a switch that keeps the screen awake while the page is open (the
#        browser's Screen Wake Lock), off until the visitor turns it on;
#   T1   the column name on a finding card is darker and bold;
#   T3   the Timeseries findings tab says who picks the plots.
# The script of K2a is pinned the way test-upload-drop.R pins the upload script:
# the pieces that make it work are matched in the page the app serves.

page_html <- function() paste(as.character(app_ui()), collapse = "\n")

test_that("the sidebar carries a keep-my-screen-on switch, off and hidden until the browser has a wake lock", {
  skip_if_not_installed("bslib")
  ui <- page_html()
  # In the sidebar, after the upload controls and the size note.
  aside <- regmatches(ui, regexpr("(?s)<aside[^>]*class=\"sidebar\".*?</aside>", ui, perl = TRUE))
  expect_length(aside, 1L)
  expect_match(aside, "id=\"keep_awake\"", fixed = TRUE)
  expect_match(aside, "role=\"switch\"", fixed = TRUE)
  expect_match(aside, .APP_WAKE_LABEL, fixed = TRUE)
  expect_match(aside, .APP_WAKE_HELP, fixed = TRUE)
  expect_lt(regexpr("Maximum upload", aside, fixed = TRUE)[[1]],
            regexpr("id=\"keep_awake\"", aside, fixed = TRUE)[[1]])
  # Off by default: the input is not rendered checked.
  input <- regmatches(aside, regexpr("<input[^>]*id=\"keep_awake\"[^>]*>", aside))
  expect_length(input, 1L)
  expect_false(grepl("checked", input, fixed = TRUE))
  # The wrapper starts hidden; only the script shows it. Without a wake lock in the
  # browser (or without script) no one sees a switch that cannot work.
  expect_match(aside, "<div id=\"mebr-wake\" hidden", fixed = TRUE)
})

test_that("the switch's script asks the browser for the screen wake lock and keeps the choice", {
  js <- page_html()
  # The browser's own API, for the screen, asked for when the switch is on.
  expect_match(js, "navigator.wakeLock.request('screen')", fixed = TRUE)
  # Shown only when the API is there.
  expect_match(js, "!navigator.wakeLock||typeof navigator.wakeLock.request!=='function'", fixed = TRUE)
  expect_match(js, "b.hidden=false;", fixed = TRUE)
  # The choice is kept in localStorage, every access inside try/catch.
  expect_match(js, "try{return window.localStorage.getItem(KEY)==='1';}catch(e){return false;}", fixed = TRUE)
  expect_match(js, "try{window.localStorage.setItem(KEY,on?'1':'0');}catch(e){}", fixed = TRUE)
  script <- regmatches(js, regexpr("(?s)\\(function\\(\\)\\{var KEY='mebr_keep_awake'.*?\\}\\)\\(\\);", js, perl = TRUE))
  expect_length(script, 1L)
  expect_identical(lengths(regmatches(script, gregexpr("localStorage", script, fixed = TRUE))), 2L)
  # The browser lets the lock go when the tab is hidden: ask again when the page is
  # back in view, if the switch is still on (and never while it is hidden, where a
  # refusal would turn the switch off for no reason).
  expect_match(js, "document.addEventListener('visibilitychange',function(){", fixed = TRUE)
  expect_match(js, "if(document.visibilityState!=='visible')return;", fixed = TRUE)
  expect_match(js, "if(lock&&lock.released)lock=null;", fixed = TRUE)
  # A refused request turns the switch back off, quietly (no message, no alert).
  expect_match(js, "}).catch(function(){asking=false;show(false);save(false);});}", fixed = TRUE)
  # Turning the switch off lets the lock go; so does losing the connection.
  expect_match(js, "if(s.checked)ask();else release();", fixed = TRUE)
  expect_match(js, "jQuery(document).on('shiny:disconnected',function(){", fixed = TRUE)
  # Nothing in the script tells the visitor anything.
  expect_false(grepl("alert(", script, fixed = TRUE))
})

test_that("the switch is not on until the visitor turns it on, and is not a Shiny input the server reads", {
  # No server code reads input$keep_awake: the switch lives in the browser.
  expect_false(grepl("keep_awake", paste(deparse(app_server), collapse = "\n"), fixed = TRUE))
})

test_that("the new texts keep to the app's voice", {
  txt <- c(.APP_WAKE_LABEL, .APP_WAKE_HELP, .APP_NO_TS_PLOTS)
  expect_false(any(grepl("—|–|--", txt)))
  expect_false(any(grepl("\\bplease\\b|\\bfires?\\b|\\breadings?\\b|submission template", txt,
                         ignore.case = TRUE)))
  # The texts, word for word.
  expect_identical(.APP_WAKE_LABEL, "Keep my screen on")
  expect_identical(.APP_WAKE_HELP, paste("Keeps your screen from turning off while this page",
    "is open, so a long check is not interrupted."))
})

test_that("a finding's column name is its own span, styled darker and bold (T1)", {
  skip_if_not_installed("bslib")
  h <- paste(as.character(.flag_row("METADATA", "LATITUDE", "Major", "GEO_RANGE_VIOLATION")),
             collapse = "")
  where <- regmatches(h, regexpr("<div class=\"flagx-where\">.*?</div>", h))
  expect_length(where, 1L)
  # The sheet stays the bold <b>, the code its pill, the column gets the span.
  expect_match(where, "<b>METADATA</b>", fixed = TRUE)
  expect_match(where, "<span class=\"fcol\">LATITUDE</span>", fixed = TRUE)
  expect_match(where, "<span class=\"fcode\">GEO_RANGE_VIOLATION</span>", fixed = TRUE)
  # The text of the line is what it was: sheet, middle dot, column, code.
  words <- gsub("\\s+", " ", gsub("<[^>]+>", " ", where))
  expect_match(words, "METADATA · LATITUDE GEO_RANGE_VIOLATION", fixed = TRUE)
  # A finding without a column has no empty span.
  none <- paste(as.character(.flag_row("METADATA", NA_character_, "Minor", "X_CODE")), collapse = "")
  expect_false(grepl("fcol", none, fixed = TRUE))
  # The style: the body text colour (so it follows the light and the dark theme)
  # and weight 600; the grey of the line and the sheet's colour are untouched.
  css <- page_html()
  expect_match(css, ".flagx-where .fcol{color:var(--bs-body-color);font-weight:600;}", fixed = TRUE)
  expect_match(css, ".flagx-where{font-size:.75rem;color:var(--bs-tertiary-color);margin-bottom:2px;}", fixed = TRUE)
  expect_match(css, ".flagx-where b{color:var(--bs-secondary-color);}", fixed = TRUE)
})

test_that("the Timeseries findings tab says who picks the plots (T3)", {
  # Reworded now that the plots come with the check.
  expect_identical(.APP_NO_TS_PLOTS, paste(
    "We did not find any issues in your time series to plot. This tab only shows plots of",
    "sensors with unusual values, spikes or flat lines, and of each sensor pair with identical",
    "measurements."))
  body <- paste(deparse(.app_timeseries_panel), collapse = "\n")
  expect_match(body, "helpText(.APP_NO_TS_PLOTS)", fixed = TRUE)
  expect_false(grepl("flagged for plotting", body, fixed = TRUE))
})
