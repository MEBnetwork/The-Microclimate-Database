# Sizing a submission before running it.
#
# A check too big for the server does not fail fast. It fills the memory cap,
# stalls for most of an hour and is then killed, and the run-time watchdog
# cannot help because it is starved along with everything else. The only help is
# knowing beforehand: before a check starts, the app estimates the memory the
# file needs (mdb_preflight_estimate) and, for a large file, warns the submitter
# and asks before it runs (.app_capacity_note).
#
# The note must never refuse a file. "beyond_measured" means the estimator has
# no comparable file to reason from, not that the run will fail.

pf <- function(decision, est = 30, budget = 32)
  list(decision = decision, est_peak_gib = est, budget_gib = budget)


test_that("a submission that fits says nothing", {
  expect_null(.app_capacity_note(pf("ok", est = 2)))
  expect_null(.app_capacity_note(NULL))
  expect_null(.app_capacity_note(list()))
  # Nothing useful to say when there is no estimate at all.
  expect_null(.app_capacity_note(pf("unknown")))
  expect_null(.app_capacity_note(pf("estimate_only")))
})

test_that("a large one says it may not finish, in plain words", {
  # One text for both cases, no memory figures.
  for (d in c("warn", "beyond_measured")) {
    n <- .app_capacity_note(pf(d, est = 30, budget = 32))
    expect_match(n, "may be too big for the MDB submission check", fixed = TRUE)
    expect_match(n, "You can go ahead", fixed = TRUE)
    expect_match(n, "runs out of memory", fixed = TRUE)
    expect_match(n, "longer than 45 minutes", fixed = TRUE)
    expect_match(n, "meb-network@outlook.com", fixed = TRUE)
    expect_false(grepl("GB|GiB|NA|decision|preflight|est_peak|validat", n))
  }
  withr::with_options(list(mebr.app_max_run_min = 30),
    expect_match(.app_capacity_note(pf("warn")), "longer than 30 minutes", fixed = TRUE))
  withr::with_options(list(mebr.app_max_run_min = Inf),
    expect_false(grepl("minutes", .app_capacity_note(pf("warn")))))
})

test_that("the note never refuses", {
  # The capacity note (.app_capacity_note) warns the submitter that the file may
  # need more memory than the server has. It never refuses a file, because
  # refusing a file that would have run is the failure to avoid. For example, an
  # xlsx file with more timeseries rows than any xlsx file the estimate was
  # measured on gets beyond_measured. That means the estimate has nothing to
  # compare the file with, not that the run will fail.
  for (d in c("warn", "beyond_measured")) {
    n <- .app_capacity_note(pf(d))
    expect_match(n, "go ahead", fixed = TRUE)
    expect_false(grepl("cannot be checked|too large to check|refus", n))
  }
})

# ---- split submissions ------------------------------------------------------

test_that("the worst file decides, and the rows are totalled", {
  # The engine merges a split into ONE dataset, so the whole is what has to fit.
  est <- list(list(decision = "ok", ts_rows = 1000, est_peak_gib = 1),
              list(decision = "warn", ts_rows = 500000, est_peak_gib = 30),
              list(decision = "ok", ts_rows = 2000, est_peak_gib = 1))
  w <- .app_capacity_worst(est)
  expect_identical(w$decision, "warn")
  expect_identical(w$est_peak_gib, 30)
  expect_identical(w$ts_rows_total, 503000)
  expect_identical(w$n_files, 3L)
})

test_that("beyond_measured outranks warn", {
  w <- .app_capacity_worst(list(list(decision = "warn", ts_rows = 1, est_peak_gib = 30),
                                list(decision = "beyond_measured", ts_rows = 2,
                                     est_peak_gib = NA_real_)))
  expect_identical(w$decision, "beyond_measured")
})

test_that("a file that could not be sized does not sink the rest", {
  # tryCatch gives NULL for a file the estimator choked on; the others still
  # decide, because one unreadable member must not silence the warning.
  w <- .app_capacity_worst(list(NULL,
                                list(decision = "warn", ts_rows = 9, est_peak_gib = 30),
                                NULL))
  expect_identical(w$decision, "warn")
  expect_identical(w$ts_rows_total, 9)
  expect_null(.app_capacity_worst(list(NULL, NULL)))
  expect_null(.app_capacity_worst(list()))
})

test_that("all-unknown rows report NA rather than a total of zero", {
  w <- .app_capacity_worst(list(list(decision = "unknown", ts_rows = NA_real_,
                                     est_peak_gib = NA_real_)))
  expect_true(is.na(w$ts_rows_total))
})


# ---- the estimator's own API ------------------------------------------------

test_that("the format is read from the name when the path has no extension", {
  # An upload is stored under a temporary path that need not keep the original
  # extension, so passing a datapath alone would misread the format and report
  # "unknown". This is the integration the app depends on.
  skip_if_not_installed("readxl")
  src <- system.file("extdata", "columns_v3.xlsx", package = "mebr")
  skip_if(!nzchar(src) || !file.exists(src), "no bundled xlsx to test with")
  tmp <- tempfile()                       # deliberately no extension
  on.exit(unlink(tmp), add = TRUE)
  file.copy(src, tmp)

  bare  <- mdb_preflight_estimate(tmp)
  named <- mdb_preflight_estimate(tmp, name = "submission.xlsx")
  expect_identical(named$format, "xlsx")
  expect_false(identical(bare$format, named$format))
})

test_that("a nonsense name falls back to the path rather than erroring", {
  skip_if_not_installed("readxl")
  src <- system.file("extdata", "columns_v3.xlsx", package = "mebr")
  skip_if(!nzchar(src) || !file.exists(src), "no bundled xlsx to test with")
  expect_error(mdb_preflight_estimate(src, name = NA_character_), NA)
  expect_error(mdb_preflight_estimate(src, name = c("a", "b")), NA)
})


# ---- the server path --------------------------------------------------------
# The helpers above are pure; these check the wiring actually gates the run.

test_that("a large submission asks before it runs, and an ordinary one does not", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr")) skip_if_not_installed(p)
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))

  # Force the estimator's hand rather than fabricating a giant file: the budget
  # is what "large" is measured against, so a tiny budget makes the fixture read
  # as one. That exercises the real code path end to end.
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(
      name = "ExamplePass.xlsx", size = file.size(fx), type = "",
      datapath = fx, stringsAsFactors = FALSE))

    withr::with_options(list(mebr.preflight_budget_gib = 0.001), {
      session$setInputs(check = 1)
    })
    # The run must NOT have started: no worker, no verdicts, and the estimate is
    # on rv for the crash banner to use if it ever gets there.
    expect_null(rv$proc)
    expect_null(rv$verdicts)
    expect_false(is.null(rv$preflight))
    expect_true(rv$preflight$decision %in% c("warn", "beyond_measured"))
  })
})

test_that("an ordinary submission is not interrupted", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr")) skip_if_not_installed(p)
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))

  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(
      name = "ExamplePass.xlsx", size = file.size(fx), type = "",
      datapath = fx, stringsAsFactors = FALSE))
    session$setInputs(check = 1)
    # A normal-sized file against the real budget starts the run rather than
    # asking about it. Asserted on the launch, not on the run finishing, because
    # this test is about the gate, not about the pipeline.
    expect_identical(rv$preflight$decision, "ok")
    expect_identical(rv$mode, "validate")
    expect_false(is.null(rv$run_start))
  })
})

test_that("sizing is not repeated on a re-check of the same upload", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr")) skip_if_not_installed(p)
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  # A giant costs ~17s to size; paying that again on every re-check would be felt.
  calls <- 0L
  testthat::local_mocked_bindings(
    mdb_preflight_estimate = function(path, ...) {
      calls <<- calls + 1L
      list(decision = "ok", ts_rows = 1, est_peak_gib = 1, budget_gib = 32)
    })
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(
      name = "ExamplePass.xlsx", size = file.size(fx), type = "",
      datapath = fx, stringsAsFactors = FALSE))
    session$setInputs(check = 1)
    first <- calls
    session$setInputs(recheck = 1)
    expect_identical(calls, first)
  })
})
