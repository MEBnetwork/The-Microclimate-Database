# One line per finished run in the container log, so that a reference a user
# quotes ("MDB-20261006-140322-a1b2") can be looked up, and the memory a run used
# set against the estimate. The line must carry nothing from the submission: file
# names often carry a person's name, and the container log is kept for some
# time. It carries instead the run's reference (ref=, one for each upload,
# the same on its [mebr-peek] and [mebr-check] lines) and the file's fingerprint
# (fp=, the first 12 characters of the SHA-256 of its bytes).

test_that("the run log line carries exactly the agreed fields", {
  t0 <- as.POSIXct("2026-10-06 14:03:22", tz = "UTC")
  line <- .app_run_log_line("validate", "FAIL", reference = "MDB-20261006-140322-a1b2",
                            fingerprint = "0123456789ab",
                            peak_bytes = 3.24 * 1024^3, est_gib = 4, secs = 41.4,
                            checks_failed = 2, version = "9.9.9", time = t0)
  expect_identical(line, paste(
    "[mebr-run] time=2026-10-06T14:03:22+0000 ref=MDB-20261006-140322-a1b2",
    "fp=0123456789ab run=check verdict=FAIL peak_mem=3.2GB est_mem=4.0GB secs=41",
    "checks_failed=2 version=9.9.9"))
  # Nothing measured, no reference, no fingerprint: explicit placeholders, never
  # "NULL" or a gap.
  bare <- .app_run_log_line("generate", "PASS", version = "9.9.9", time = t0)
  expect_match(bare, "ref=- fp=- run=build verdict=PASS peak_mem=NA est_mem=NA secs=NA",
               fixed = TRUE)
  # A run that ended without a result has no count: NA, never 0.
  expect_match(bare, "secs=NA checks_failed=NA version=9.9.9", fixed = TRUE)
  expect_match(.app_run_log_line("validate", "PASS", checks_failed = 0),
               "checks_failed=0 ", fixed = TRUE)
  expect_match(.app_run_log_line(NULL, "CANCELLED", est_gib = NULL), "run=unknown",
               fixed = TRUE)
  # A reference or fingerprint that is not one token of safe characters cannot
  # break the line: the reference is made safe, a fingerprint that is not 12 hex
  # characters is "-".
  odd <- .app_run_log_line("validate", "PASS", reference = "has space\nand break",
                           fingerprint = "not a fingerprint", version = "9.9.9", time = t0)
  expect_false(grepl("\n", odd, fixed = TRUE))
  expect_match(odd, " ref=has_space_and_break fp=- run=check ", fixed = TRUE)
})

test_that("the line goes to stderr, which the container log keeps", {
  err <- capture.output(
    out <- capture.output(.app_log_run("validate", "PASS", version = "9.9.9")),
    type = "message")
  expect_identical(out, character(0))
  expect_length(grep("^\\[mebr-run\\] .*verdict=PASS", err), 1L)
})

test_that("a finished check logs one line and nothing from the submission", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr")) skip_if_not_installed(p)
  # The worker runs this checkout, not whatever build the image has installed.
  # Otherwise, an older installed build could fail these tests for no fault of
  # the app.
  local_app_worker()
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  # A file name of the kind submitters really use: a person and a place.
  d <- withr::local_tempdir()
  named <- file.path(d, "Jane_Doe_Placename.xlsx")
  file.copy(fx, named)

  # An environment, not `<<-`: testServer evaluates its block against a data
  # mask, and a superassignment from there never reaches this function's locals.
  got <- new.env()
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(
      name = basename(named), size = file.size(named), type = "",
      datapath = named, stringsAsFactors = FALSE))
    got$err <- capture.output(type = "message", {
      session$setInputs(check = 1)
      expect_true(pump_until(session, function() run_finished(rv)),
                  info = "validate run did not finish before the timeout")
    })
    expect_equal(unname(rv$verdicts), "PASS")
  })
  runs <- grep("[mebr-run]", got$err, fixed = TRUE, value = TRUE)
  expect_length(runs, 1L)
  # The upload's reference and the fingerprint of the file's bytes (not of its
  # name: the copy is called Jane_Doe_Placename.xlsx).
  expect_match(runs, paste0(" ref=MDB-[0-9]{8}-[0-9]{6}-[0-9a-f]{4} fp=",
                            .mdb_file_fingerprint(named), " run=check verdict=PASS "))
  # No check stopped with an error: no "[mebr-check]" line, and the count says 0
  # (not NA: the run finished and the worker reported).
  expect_match(runs, " checks_failed=0 version=", fixed = TRUE)
  expect_length(grep("[mebr-check]", got$err, fixed = TRUE), 0L)
  expect_match(runs, paste0("version=", as.character(utils::packageVersion("mebr")),
                            "$"))
  if (requireNamespace("ps", quietly = TRUE))
    expect_match(runs, "peak_mem=[0-9.]+GB")
  for (leak in c("Jane", "Doe", "Placename", "ExamplePass", "xlsx", "Metadata",
                 "People", "/"))
    expect_false(grepl(leak, runs, fixed = TRUE), info = leak)
})

test_that("a run stopped by the watchdog logs its reference, and the banner and report show it", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr")) skip_if_not_installed(p)
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  # A ceiling so low that the first poll after the launch trips it.
  withr::local_options(mebr.app_max_run_min = 1e-6)

  got <- new.env()
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(
      name = "ExamplePass.xlsx", size = file.size(fx), type = "",
      datapath = fx, stringsAsFactors = FALSE))
    got$err <- capture.output(type = "message", {
      session$setInputs(check = 1)
      expect_true(pump_until(session, function() !is.null(rv$error_id),
                             max_real_secs = 60))
    })
    got$ref <- rv$error_id
    got$upload_ref <- upload_ids$ref
    got$banner <- paste(unlist(output$verdict_banner), collapse = " ")
    got$report <- paste(readLines(output$error_report, warn = FALSE), collapse = "\n")
    got$report_name <- basename(output$error_report)
  })
  # It is the upload's reference in the MDB- format, and no separate ERR-
  # reference appears in the banner or the error report.
  expect_match(got$ref, "^MDB-[0-9]{8}-[0-9]{6}-[0-9a-f]{4}$")
  expect_identical(got$ref, got$upload_ref)
  runs <- grep("[mebr-run]", got$err, fixed = TRUE, value = TRUE)
  expect_length(runs, 1L)
  expect_match(runs, paste0(" ref=", got$ref, " fp="), fixed = TRUE)
  expect_match(runs, " run=check verdict=STOPPED ", fixed = TRUE)
  # What the submitter sees and sends: "Reference <the same>" in the banner, and
  # the reference in the error report and in its file name.
  expect_match(got$banner, paste0("Reference ", got$ref), fixed = TRUE)
  expect_false(grepl("ERR-", got$banner, fixed = TRUE))
  expect_match(got$report, got$ref, fixed = TRUE)
  expect_false(grepl("ERR-", got$report, fixed = TRUE))
})

test_that("a run that ends in an error logs the same reference the banner shows", {
  # The other way a run ends without a result: the worker returns an error. (The
  # run is patched in the worker's copy of the package, which is another process.)
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr")) skip_if_not_installed(p)
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  root <- normalizePath(testthat::test_path("..", ".."), mustWork = FALSE)
  skip_if_not(file.exists(file.path(root, "DESCRIPTION")))
  dst <- withr::local_tempdir()
  for (d in c("R", "inst")) file.copy(file.path(root, d), dst, recursive = TRUE)
  file.copy(file.path(root, c("DESCRIPTION", "NAMESPACE")), dst)
  cat("\nrun_pipeline <- function(...) stop(\"boom in the pipeline\")\n",
      file = file.path(dst, "R", "run_pipeline.R"), append = TRUE)
  withr::local_envvar(MEBR_DEV_PKG = dst)
  withr::local_options(mebr.temp_root = withr::local_tempdir())

  got <- new.env()
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(
      name = "ExamplePass.xlsx", size = file.size(fx), type = "",
      datapath = fx, stringsAsFactors = FALSE))
    got$err <- capture.output(type = "message", {
      session$setInputs(check = 1)
      expect_true(pump_until(session, function() !is.null(rv$error_id),
                             max_real_secs = 120))
    })
    got$ref <- rv$error_id
    got$error <- rv$error
    got$banner <- paste(unlist(output$verdict_banner), collapse = " ")
    got$report <- paste(readLines(output$error_report, warn = FALSE), collapse = "\n")
  })
  expect_match(got$error, "boom in the pipeline", fixed = TRUE)
  expect_match(got$ref, "^MDB-[0-9]{8}-[0-9]{6}-[0-9a-f]{4}$")
  runs <- grep("[mebr-run]", got$err, fixed = TRUE, value = TRUE)
  expect_length(runs, 1L)
  expect_match(runs, paste0(" ref=", got$ref, " fp=[0-9a-f]{12} run=check verdict=ERROR "))
  expect_match(got$banner, paste0("Reference ", got$ref), fixed = TRUE)
  expect_match(got$report, got$ref, fixed = TRUE)
})

test_that("one upload has one reference on every line of its checks, re-checks and builds; another upload has another", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr")) skip_if_not_installed(p)
  local_app_worker()
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  other <- file.path(withr::local_tempdir(), "Other.xlsx")
  file.copy(fx, other)

  got <- new.env()
  got$err <- capture.output(type = "message", shiny::testServer(app_server, {
    session$setInputs(file = data.frame(
      name = "ExamplePass.xlsx", size = file.size(fx), type = "",
      datapath = fx, stringsAsFactors = FALSE))
    session$setInputs(check = 1)
    expect_true(pump_until(session, function() run_finished(rv)))
    got$ref1 <- rv$run_ref
    session$setInputs(recheck = 1)
    expect_true(pump_until(session, function() run_finished(rv)))
    # The two questions the build waits for (see "build resumes from the validated
    # state" in test-app.R), then the build.
    session$setInputs(heights_unit = "cm")
    session$setInputs(major_choice = "as_is")
    session$setInputs(generate = 1)
    expect_true(pump_until(session, function() run_finished(rv) && !is.null(rv$dl_kind),
                           max_real_secs = 600))
  }))
  runs <- grep("[mebr-run]", got$err, fixed = TRUE, value = TRUE)
  expect_length(runs, 3L)                            # the check, the re-check, the build
  expect_match(got$ref1, "^MDB-[0-9]{8}-[0-9]{6}-[0-9a-f]{4}$")
  expect_true(all(grepl(paste0(" ref=", got$ref1, " fp="), runs, fixed = TRUE)))
  expect_identical(sort(unique(sub(".* run=([a-z]+) .*", "\\1", runs))), c("build", "check"))
  # The same file bytes on every line.
  fps <- unique(sub(".* fp=([0-9a-f]{12}) .*", "\\1", runs))
  expect_identical(fps, .mdb_file_fingerprint(fx))

  # A second upload (a copy, with a name of its own) is another attempt.
  got2 <- new.env()
  got2$err <- capture.output(type = "message", shiny::testServer(app_server, {
    session$setInputs(file = data.frame(
      name = "Other.xlsx", size = file.size(other), type = "",
      datapath = other, stringsAsFactors = FALSE))
    session$setInputs(check = 1)
    expect_true(pump_until(session, function() run_finished(rv)))
    got2$ref <- rv$run_ref
  }))
  runs2 <- grep("[mebr-run]", got2$err, fixed = TRUE, value = TRUE)
  expect_length(runs2, 1L)
  expect_match(runs2, paste0(" ref=", got2$ref, " fp="), fixed = TRUE)
  expect_match(got2$ref, "^MDB-[0-9]{8}-[0-9]{6}-[0-9a-f]{4}$")
  expect_false(identical(got$ref1, got2$ref))
  # Same bytes, so the same fingerprint: that is what it is for.
  expect_match(runs2, paste0(" fp=", .mdb_file_fingerprint(fx), " "), fixed = TRUE)
})

test_that("a run dropped before it finished still logs its line, once", {
  # Closing the tab on a slow or heavy run is the case where the memory reached
  # so far is most worth knowing. This prevents such a run from leaving no line
  # at all.
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr")) skip_if_not_installed(p)
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  local_app_worker()
  upload <- data.frame(name = "ExamplePass.xlsx", size = file.size(fx), type = "",
                       datapath = fx, stringsAsFactors = FALSE)

  # The page closes while the check runs.
  got <- new.env()
  got$err <- capture.output(type = "message", shiny::testServer(app_server, {
    session$setInputs(file = upload)
    session$setInputs(check = 1)
    got$running <- !is.null(rv$proc)
    got$ref <- rv$run_ref
    session$close()
  }))
  expect_true(got$running)
  runs <- grep("[mebr-run]", got$err, fixed = TRUE, value = TRUE)
  expect_length(runs, 1L)
  # A run dropped part way carries the reference and the fingerprint it had.
  expect_match(got$ref, "^MDB-[0-9]{8}-[0-9]{6}-[0-9a-f]{4}$")
  expect_match(runs, paste0(" ref=", got$ref, " fp=", .mdb_file_fingerprint(fx),
                            " run=check verdict=ABANDONED "), fixed = TRUE)

  # A new file is chosen while the check runs: logged then, and not again when
  # the page closes afterwards. (A different name, since an identical input value
  # would not fire the observer.)
  other <- upload
  other$name <- "Another.xlsx"
  got2 <- new.env()
  got2$err <- capture.output(type = "message", shiny::testServer(app_server, {
    session$setInputs(file = upload)
    session$setInputs(check = 1)
    got2$running <- !is.null(rv$proc)
    got2$ref <- rv$run_ref
    session$setInputs(file = other)
    got2$after <- is.null(rv$proc)
    session$close()
  }))
  expect_true(got2$running)
  expect_true(got2$after)
  runs2 <- grep("[mebr-run]", got2$err, fixed = TRUE, value = TRUE)
  expect_length(runs2, 1L)
  expect_match(runs2, "verdict=ABANDONED", fixed = TRUE)
  # The line is the dropped run's own, not the new file's.
  expect_match(runs2, paste0(" ref=", got2$ref, " "), fixed = TRUE)
})

test_that("a cancelled run logs its reference and fingerprint too", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr")) skip_if_not_installed(p)
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  local_app_worker()
  got <- new.env()
  got$err <- capture.output(type = "message", shiny::testServer(app_server, {
    session$setInputs(file = data.frame(
      name = "ExamplePass.xlsx", size = file.size(fx), type = "",
      datapath = fx, stringsAsFactors = FALSE))
    session$setInputs(check = 1)
    got$running <- !is.null(rv$proc)
    got$ref <- rv$run_ref
    session$setInputs(cancel = 1)
    session$close()
  }))
  expect_true(got$running)
  runs <- grep("[mebr-run]", got$err, fixed = TRUE, value = TRUE)
  expect_length(runs, 1L)
  expect_match(runs, paste0(" ref=", got$ref, " fp=", .mdb_file_fingerprint(fx),
                            " run=check verdict=CANCELLED "), fixed = TRUE)
})
