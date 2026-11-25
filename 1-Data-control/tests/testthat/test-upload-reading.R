# "Reading your file..." shows as soon as an upload has ended.
#
# After an upload, the app takes a quick look at the new file, reading its
# sheets and headers (.app_peek_file(), 3 to 7 s for a large workbook). For at
# least 0.6 s after each upload (the spinner window), nothing reads the headers,
# so the button shows "Reading your file..." before the look starts. The window
# starts when something first asks about the new file, and everything that reads
# the headers asks first.
#
# This prevents the button from staying on "Receiving your file..." for the
# whole look. Otherwise, the window could be started by an observer that Shiny
# runs after the others, and the observer that records the "which copy of a
# sheet given twice?" answers could read the headers before the spinner was up.
#
# By default the look runs in a separate process (option mebr.app_async_peek,
# tested in test-upload-peek.R). These tests take it in the main process,
# because setup-app-peek.R turns the option off for the suite.

skip_if_not_installed("shiny")

.pick_file <- function(p, nm = basename(p))
  data.frame(name = nm, size = file.size(p), type = "", datapath = p,
             stringsAsFactors = FALSE)

test_that("the headers are not read until the reading spinner is up", {
  skip_if_not_installed("bslib")
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  real <- .app_peek_file
  n_peek <- 0L
  testthat::local_mocked_bindings(.app_peek_file = function(name, path) {
    n_peek <<- n_peek + 1L
    real(name, path)
  })
  got <- new.env()
  shiny::testServer(app_server, {
    session$setInputs(file = .pick_file(fx, "Demo.xlsx"))
    # The flush that carries the new file: the button says Reading, and nobody has
    # opened the file yet.
    got$peeks_at_upload <- n_peek
    got$receiving <- isTRUE(upload_pending())
    got$reading   <- isTRUE(showing_spinner())
    got$ready     <- isTRUE(upload_ready())
    got$panel     <- paste(unlist(output$upload_panel), collapse = " ")
    got$reading_out <- reading_now()
    # Once the window has passed, the file is read once and the form takes over.
    Sys.sleep(0.8); session$elapse(1000); session$flushReact()
    got$peeks_after <- n_peek
    got$reading_after <- isTRUE(showing_spinner())
    got$reading_out_after <- reading_now()
    got$ready_after   <- isTRUE(upload_ready())
  })
  expect_identical(got$peeks_at_upload, 0L)
  expect_false(got$receiving)
  expect_true(got$reading)
  expect_false(got$ready)
  # "Reading your file..." is said once, by the button (output$reading, shown in
  # app_ui); the panel under it says nothing while the file is read.
  expect_true(got$reading_out)
  expect_false(grepl("Reading your file", got$panel, fixed = TRUE))
  expect_false(got$reading_out_after)
  expect_identical(got$peeks_after, 1L)
  expect_false(got$reading_after)
  expect_true(got$ready_after)
})

test_that("a second upload is announced as being read before it is opened as well", {
  skip_if_not_installed("bslib")
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  d <- withr::local_tempdir()
  fx2 <- file.path(d, "second.xlsx")
  file.copy(fx, fx2)
  real <- .app_peek_file
  n_peek <- 0L
  testthat::local_mocked_bindings(.app_peek_file = function(name, path) {
    n_peek <<- n_peek + 1L
    real(name, path)
  })
  got <- new.env()
  shiny::testServer(app_server, {
    session$setInputs(file = .pick_file(fx, "First.xlsx"))
    Sys.sleep(0.8); session$elapse(1000); session$flushReact()
    # The form of the first file is on screen, its name field and Re-check button too.
    got$name_first <- paste(unlist(output$name_field), collapse = " ")
    rv$verdicts <- c(First = "PASS")
    got$recheck_first <- paste(unlist(output$recheck_ui), collapse = " ")
    n_peek <<- 0L
    session$setInputs(file = .pick_file(fx2, "Second.xlsx"))
    got$peeks_at_second <- n_peek
    got$reading <- isTRUE(showing_spinner())
    Sys.sleep(0.8); session$elapse(1000); session$flushReact()
    got$peeks_after <- n_peek
    got$reading_after <- isTRUE(showing_spinner())
  })
  expect_match(got$name_first, "Submission name", fixed = TRUE)
  expect_identical(got$peeks_at_second, 0L)
  expect_true(got$reading)
  expect_identical(got$peeks_after, 1L)
  expect_false(got$reading_after)
})

# ---- "Reading your file..." is said once --------------------------------------------

test_that("the page says Reading your file once: in the blue button, not under it", {
  # The button's text is in the page itself (a conditionalPanel on output.reading).
  html <- as.character(app_ui())
  expect_identical(lengths(regmatches(html, gregexpr("Reading your file", html, fixed = TRUE))), 1L)
  expect_true(grepl("output.reading", html, fixed = TRUE))
  # And the grey line is no longer made by the upload panel in any state.
  src <- paste(deparse(app_server), collapse = "\n")
  expect_false(grepl("Reading your file", src, fixed = TRUE))
})

test_that("the button reads Reading for a file the app will refuse, as the grey line did", {
  skip_if_not_installed("bslib")
  d <- withr::local_tempdir()
  bad <- file.path(d, "notes.docx")
  writeLines("not a submission", bad)
  got <- new.env()
  shiny::testServer(app_server, {
    session$setInputs(file = .pick_file(bad))
    got$reading <- reading_now()
    got$receiving <- receiving()
    got$panel <- paste(unlist(output$upload_panel), collapse = " ")
    Sys.sleep(0.8); session$elapse(1000); session$flushReact()
    got$reading_after <- reading_now()
    got$panel_after <- paste(unlist(output$upload_panel), collapse = " ")
  })
  expect_true(got$reading)
  expect_false(got$receiving)
  expect_false(grepl("Reading your file", got$panel, fixed = TRUE))
  expect_false(got$reading_after)
  expect_match(got$panel_after, "Unsupported file type", fixed = TRUE)
})

test_that("a new file arriving while the last is still read says Receiving, not Reading", {
  skip_if_not_installed("bslib")
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  got <- new.env()
  shiny::testServer(app_server, {
    session$setInputs(file = .pick_file(fx, "First.xlsx"))
    # The page reports the next file as chosen while the first is still in its
    # reading window.
    session$setInputs(upload_started = 1)
    got$reading <- reading_now()
    got$receiving <- receiving()
  })
  expect_false(got$reading)
  expect_true(got$receiving)
})
