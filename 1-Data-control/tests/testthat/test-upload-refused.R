# A refused, failed or stalled upload. This prevents a file over the upload
# limit, an upload Shiny reported as failed and a transfer that stopped moving
# from leaving the button on "Receiving your file..." until the app's time
# limit, with Shiny's red line in the progress bar as the only sign.
#
# - A file over the limit is caught in the browser when it is chosen or dropped:
#   no "Receiving" state, no upload, and the app's existing sentence for a file
#   that is too big under the file box.
# - A failed upload (the bar shows Shiny's error) or one that made no progress
#   for 60 seconds gives the button back and says "We could not receive your
#   file ...", with the address from .mdb_contact().
#
# The page's script is pinned below. What the browser does with a picked file, a
# dropped one, a failed POST and a stall was checked by hand in Chromium and
# Firefox against the running app.

page_js <- function(...) paste(as.character(app_ui(...)), collapse = "\n")

.big <- list(names = list("SamplePersonL.xlsx"), sizes = list(122591096),
             limit = 100 * 1024^2, n = 1)

test_that("the page knows the upload limit, the one it names in the sidebar", {
  expect_match(page_js(), "window.__mebrMaxBytes=104857600;", fixed = TRUE)
  expect_match(page_js(), "Maximum upload: 100 MB.", fixed = TRUE)
  expect_match(page_js(max_upload_mb = 5), "window.__mebrMaxBytes=5242880;", fixed = TRUE)
  # No limit known: the guard lets everything through (the server still refuses).
  expect_match(page_js(max_upload_mb = NULL), "window.__mebrMaxBytes=0;", fixed = TRUE)
})

test_that("a file over the limit is stopped before Shiny starts it, once, in one place", {
  js <- page_js()
  # Bound on the file input itself in the ready callback, so it runs before the
  # handler Shiny binds a tick after ready, and before the receiving state is set.
  expect_match(js, "jQuery(function(){jQuery('#file').on('change.mebrGuard',function(e){",
               fixed = TRUE)
  expect_match(js, "if(!(lim>0)||tot<=lim){window.__mebrRefused=false;return;}", fixed = TRUE)
  expect_match(js, "e.stopImmediatePropagation();", fixed = TRUE)
  # The same file can be chosen again.
  expect_match(js, "try{this.value='';}catch(err){}", fixed = TRUE)
  expect_identical(lengths(regmatches(js, gregexpr("setInputValue('upload_refused'", js,
                                                   fixed = TRUE))), 1L)
  # The receiving state is still set from one place only, and never for a refused file.
  expect_identical(lengths(regmatches(js, gregexpr("setInputValue('upload_started'", js,
                                                   fixed = TRUE))), 1L)
  # A refused drop on the box is not handed over again a second later.
  expect_match(js, "window.__mebrRefused=true;window.__mebrShinyTookAt=Date.now();",
               fixed = TRUE)
})

test_that("a failed or stalled upload is reported to the app, once, from Shiny's own bar", {
  js <- page_js()
  expect_match(js, "var STALL=60000", fixed = TRUE)
  # Shiny's error is its class on the bar; "Upload complete" ends the watch.
  expect_match(js, "b.classList.contains('progress-bar-danger')", fixed = TRUE)
  expect_match(js, "indexOf('Upload complete')===0", fixed = TRUE)
  expect_match(js, "#file_progress .progress-bar", fixed = TRUE)
  expect_match(js, "new MutationObserver(look)", fixed = TRUE)
  expect_identical(lengths(regmatches(js, gregexpr("setInputValue('upload_failed'", js,
                                                   fixed = TRUE))), 1L)
  # Watching starts when a file is taken, from the same handler that sets the state.
  expect_match(js, "window.__mebrUploadStarted();window.__mebrWatchUpload();});",
               fixed = TRUE)
  # The file input is cleared after a failure so the same file can be tried again.
  expect_match(js, "var f=document.getElementById('file');if(f){try{f.value='';}catch(err){}}",
               fixed = TRUE)
})

test_that("the progress bar and the box the script watches are the ones the page draws", {
  ui <- page_js()
  expect_match(ui, "id=\"file_progress\"", fixed = TRUE)
  expect_match(ui, "class=\"progress-bar\"", fixed = TRUE)
  expect_match(ui, "id=\"upload_issue\"", fixed = TRUE)
})

test_that("the sentences are the approved ones, with the address of the day", {
  expect_identical(
    .app_upload_failed_message(),
    # The team can only look at the server side, so the browser, the time and
    # the file size are asked for.
    paste0("We could not receive your file. Please try again. If the file is in a cloud ",
           "folder (for example OneDrive), please copy it to a folder on your computer ",
           "first. If it still fails, please try another browser or another network (for ",
           "example without a VPN). If none of that helps, please contact the MDB team (",
           .mdb_contact(), ") and tell us which browser you used, when you tried and how ",
           "large your file is."))
  # A file over the limit: the app's existing sentence, filled from what the page reports.
  expect_identical(
    .app_refused_message(.big, max_bytes = 100 * 1024^2),
    paste0("The upload is larger than the 100.0 MB limit. For very large datasets, ",
           "contact the MDB team (", .mdb_contact(), ")."))
  expect_identical(.app_refused_message(.big, 100 * 1024^2),
                   .app_upload_problem(data.frame(name = "SamplePersonL.xlsx",
                                                  size = 122591096), 100 * 1024^2))
  # Several files count together, as Shiny counts them.
  two <- list(names = list("a.xlsx", "b.xlsx"), sizes = list(60e6, 50e6),
              limit = 100 * 1024^2)
  expect_match(.app_refused_message(two, 100 * 1024^2), "larger than the 100.0 MB limit")
  # The smaller of the page's limit and the server's is the one named.
  expect_match(.app_refused_message(.big, max_bytes = Inf), "100.0 MB limit", fixed = TRUE)
  small <- .big; small$limit <- 50 * 1024^2
  expect_match(.app_refused_message(small, max_bytes = 100 * 1024^2), "50.0 MB limit",
               fixed = TRUE)
  # A report that cannot be read gives no sentence of its own.
  expect_null(.app_refused_message(list(names = list("a.xlsx"), sizes = list()), 1e6))
  # Neither sentence has a dash, "fires", "readings" or "the submission template".
  txt <- c(.app_upload_failed_message(), .app_refused_message(.big, 100 * 1024^2))
  expect_false(any(grepl("—|–|\\bfires?\\b|\\breadings?\\b|submission template", txt,
                         ignore.case = TRUE)))
})

test_that("a non-default contact reaches the failure sentence", {
  withr::local_options(mebr.contact = "beta_desk@example.org")
  expect_match(.app_upload_failed_message(), "(beta_desk@example.org) and tell us which browser",
               fixed = TRUE)
  expect_false(grepl(.MDB_CONTACT_DEFAULT, .app_upload_failed_message(), fixed = TRUE))
  expect_match(.app_refused_message(.big, 100 * 1024^2), "(beta_desk@example.org).",
               fixed = TRUE)
})

# ---- the app's side --------------------------------------------------------------

issue_html <- function(output) paste(unlist(output$upload_issue), collapse = " ")
a_file <- function(p) data.frame(name = "Demo.xlsx", size = file.size(p), type = "",
                                 datapath = p, stringsAsFactors = FALSE)

test_that("a refused file shows the sentence, sets no receiving state, and leaves a going upload alone", {
  skip_if_not_installed("bslib")
  got <- new.env()
  shiny::testServer(app_server, {
    got$none_at_start <- issue_html(output)
    session$setInputs(upload_refused = .big)
    got$html <- issue_html(output)
    got$receiving <- isTRUE(upload_pending())
    # A new attempt clears it.
    session$setInputs(upload_started = 1)
    got$cleared_by_new_attempt <- issue_html(output)
    got$pending_during <- isTRUE(upload_pending())
    # A refusal while an upload is going leaves that upload's state alone.
    session$setInputs(upload_refused = modifyList(.big, list(n = 2)))
    got$pending_after_refusal <- isTRUE(upload_pending())
    got$html2 <- issue_html(output)
  })
  expect_false(nzchar(got$none_at_start))
  expect_match(got$html, "The upload is larger than the 100.0 MB limit. For very large datasets, contact the MDB team",
               fixed = TRUE)
  expect_match(got$html, "alert alert-warning", fixed = TRUE)
  expect_false(got$receiving)
  expect_false(nzchar(got$cleared_by_new_attempt))
  expect_true(got$pending_during)
  expect_true(got$pending_after_refusal)
  expect_match(got$html2, "larger than the 100.0 MB limit", fixed = TRUE)
})

test_that("a failed upload gives the button back and says so; the file arriving clears it", {
  skip_if_not_installed("bslib")
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  got <- new.env()
  shiny::testServer(app_server, {
    session$flushReact()   # the session has started: the first flush ran
    session$setInputs(upload_started = 1)
    got$pending_before <- isTRUE(upload_pending())
    session$setInputs(upload_failed = list(n = 1))
    got$pending_after <- isTRUE(upload_pending())
    got$html <- issue_html(output)
    # Trying again: the message goes with the new attempt.
    session$setInputs(upload_started = 2)
    got$html_retry <- issue_html(output)
    got$pending_retry <- isTRUE(upload_pending())
    # A failure reported during the new attempt, then the file arrives after all.
    session$setInputs(upload_failed = list(n = 2))
    got$html_again <- issue_html(output)
    session$setInputs(upload_started = 3)
    session$setInputs(file = a_file(fx))
    got$html_after_file <- issue_html(output)
  })
  expect_true(got$pending_before)
  expect_false(got$pending_after)
  expect_match(got$html, "We could not receive your file. Please try again.", fixed = TRUE)
  expect_match(got$html, "(for example OneDrive)", fixed = TRUE)
  expect_match(got$html, .mdb_contact(), fixed = TRUE)
  expect_false(nzchar(got$html_retry))
  expect_true(got$pending_retry)
  expect_match(got$html_again, "We could not receive your file.", fixed = TRUE)
  expect_false(nzchar(got$html_after_file))
})

test_that("a failure reported after the file arrived is not a failure", {
  skip_if_not_installed("bslib")
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  got <- new.env()
  shiny::testServer(app_server, {
    session$flushReact()   # the session has started: the first flush ran
    session$setInputs(upload_started = 1)
    session$setInputs(file = a_file(fx))
    # The page gave up on a slow answer; the server had the file all along.
    session$setInputs(upload_failed = list(n = 1))
    got$html <- issue_html(output)
  })
  expect_false(nzchar(got$html))
})

test_that("a second upload shows Receiving and hides the first file's Check until it arrives", {
  skip_if_not_installed("bslib")
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  got <- new.env()
  shiny::testServer(app_server, {
    session$flushReact()
    session$setInputs(upload_started = 1)
    got$recv_first <- isTRUE(receiving())
    session$setInputs(file = a_file(fx))
    Sys.sleep(0.8); session$elapse(1000); session$flushReact()   # past the reading spinner
    got$ready_first <- isTRUE(upload_ready())
    got$recv_after_first <- isTRUE(receiving())
    # A second file is chosen: it is on its way, the first file's button goes.
    session$setInputs(upload_started = 2)
    got$recv_second <- isTRUE(receiving())
    got$ready_during_second <- isTRUE(upload_ready())
    # The second upload fails: the first file's button comes back.
    session$setInputs(upload_failed = list(n = 2))
    session$flushReact()
    got$recv_failed <- isTRUE(receiving())
    got$ready_after_failure <- isTRUE(upload_ready())
  })
  expect_true(got$recv_first)
  expect_true(got$ready_first)
  expect_false(got$recv_after_first)
  expect_true(got$recv_second)
  expect_false(got$ready_during_second)
  expect_false(got$recv_failed)
  expect_true(got$ready_after_failure)
})

test_that("the clock is only a safety cap now: 2 hours, and only where the page's watcher is not on", {
  # The label follows the 60-second stall watcher, not a 15-minute clock;
  # test-contact-lines.R tests that behaviour.
  src <- readLines(testthat::test_path("..", "..", "R", "app_server.R"), warn = FALSE)
  expect_true(any(grepl(".UPLOAD_PENDING_MAX_SEC <- 2 * 60 * 60", src, fixed = TRUE)))
  expect_false(any(grepl(".UPLOAD_PENDING_MAX_SEC <- 15 * 60", src, fixed = TRUE)))
})
