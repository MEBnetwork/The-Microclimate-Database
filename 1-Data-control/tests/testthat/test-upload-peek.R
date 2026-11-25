# The header read of an upload runs in a process of its own.
#
# Each upload is read by its own short-lived callr::r_bg() child, started when
# the file arrives and polled on a timer, with the answer published to
# detected(). This prevents a 19 to 49 MB workbook read in the main Shiny
# process from freezing the page of every other visitor for 5 to 7 s and using 2
# to 4 GB of the shared process.
#
# These tests use the REAL child where the answer itself is compared with the
# in-process read (the first two), and a stand-in child where the point is what the
# app does around it (a child that is slow, fails, dies, or sleeps for ever), since
# a real read of the small fixtures finishes before anything can be observed.
# The rest of the suite runs with the option off (setup-app-peek.R).

skip_if_not_installed("shiny")
skip_if_not_installed("callr")

# ---- stand-in children (self-contained: callr resets their environment) -------

# Returns, after `secs`, one answer per file whose `cols` is the file's name, so a
# test can tell whose answer it holds.
make_child <- function(secs = 0) {
  eval(parse(text = sprintf('function(fnames, paths, dev_pkg, load_mebr, ...) {
    Sys.sleep(%s)
    list(peeks = lapply(fnames, function(n) list(ext = "xlsx", cols = n, multi = FALSE,
      complete = FALSE, missing = character(0), sheets = NULL, roles_inside = character(0),
      besides_ts = character(0), sheet_cols = list(), empty_optional = character(0))),
      peak_bytes = NA_real_)
  }', secs)))
}
child_stop    <- function(fnames, paths, dev_pkg, load_mebr, ...) stop("boom")
child_die     <- function(fnames, paths, dev_pkg, load_mebr, ...)
  tools::pskill(Sys.getpid(), tools::SIGKILL)
child_nonsense <- function(fnames, paths, dev_pkg, load_mebr, ...) list(peeks = list())
child_forever <- function(fnames, paths, dev_pkg, load_mebr, ...) { Sys.sleep(120); NULL }

.upload <- function(paths, names = basename(paths))
  data.frame(name = names, size = file.size(paths), type = "", datapath = paths,
             stringsAsFactors = FALSE)

# Copies of ExamplePass.xlsx under other names, each in a folder of its own like
# Shiny's uploads.
.upload_copies <- function(names, env = parent.frame()) {
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  vapply(names, function(n) {
    d <- withr::local_tempdir(.local_envir = env)
    p <- file.path(d, n)
    file.copy(fx, p)
    p
  }, character(1), USE.NAMES = FALSE)
}

# A csv (the Metadata sheet), a SheetName parquet (ExamplePass's sheets in one
# table, as the converter writes them) and an xlsx, to read in one upload.
.upload_formats <- function(env = parent.frame()) {
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  d <- withr::local_tempdir(.local_envir = env)
  sh <- stats::setNames(
    lapply(readxl::excel_sheets(fx), function(s) as.data.frame(readxl::read_excel(fx, sheet = s))),
    readxl::excel_sheets(fx))
  csv <- file.path(d, "Metadata.csv")
  data.table::fwrite(sh[["Metadata"]], csv)
  rows <- lapply(names(sh), function(s) {
    x <- sh[[s]]
    if (!nrow(x)) return(NULL)
    x[] <- lapply(x, as.character)
    x$SheetName <- s
    x
  })
  pq <- file.path(d, "Demo.parquet")
  arrow::write_parquet(dplyr::bind_rows(rows), pq, chunk_size = 7L)
  xl <- file.path(d, "Demo.xlsx")
  file.copy(fx, xl)
  c(xlsx = xl, csv = csv, parquet = pq)
}

# Run a job to its end the way the server's timer does.
.run_job <- function(job, ..., max_secs = 120) {
  t0 <- Sys.time()
  repeat {
    out <- .app_peek_job_step(job, ...)
    if (!is.null(out)) return(out)
    if (as.numeric(difftime(Sys.time(), t0, units = "secs")) > max_secs) stop("job did not end")
    Sys.sleep(0.05)
  }
}

# ---- 1. the child's answer is the in-process answer -----------------------------

test_that("the headers read in a separate process equal the in-process read: xlsx, csv, parquet", {
  skip_if_not_installed("arrow")
  skip_if_not_installed("data.table")
  local_app_worker()
  p <- .upload_formats()
  f <- .upload(p)
  job <- .app_peek_job_new(f, withr::local_tempdir())
  out <- .run_job(job)
  expect_identical(out$outcome, "ok")
  expect_length(out$peeks, 3L)
  for (i in seq_along(p))
    expect_identical(out$peeks[[i]], .app_peek_file(f$name[i], f$datapath[i]),
                     info = names(p)[i])
  # And each is the answer for its kind of file, not a degraded one.
  expect_true(out$peeks[[1]]$multi)          # the workbook
  expect_false(out$peeks[[2]]$multi)         # the csv
  expect_true(out$peeks[[3]]$multi)          # the SheetName parquet
  expect_false(anyNA(out$peeks[[1]]$missing))
  # The job cleaned up after itself: its TMPDIR and its place are gone.
  expect_false(dir.exists(job$tmp))
  expect_length(.app_peek_pool$procs, 0L)
  expect_match(.app_peek_log_line(out), "^\\[mebr-peek\\] time=.* outcome=ok files=3 size=")
})

test_that("an upload of several files gives detected() the same answer as the in-process read", {
  skip_if_not_installed("arrow")
  skip_if_not_installed("data.table")
  local_app_worker()
  p <- .upload_formats()
  f <- .upload(p)
  got <- new.env()
  n_main <- 0L
  real <- .app_peek_file
  testthat::local_mocked_bindings(.app_peek_file = function(name, path) {
    n_main <<- n_main + 1L
    real(name, path)
  })
  # Option on: the read happens in the child, detected() is NULL until it is back.
  withr::with_options(list(mebr.app_async_peek = TRUE), shiny::testServer(app_server, {
    session$setInputs(file = f)
    got$null_at_first <- is.null(detected())
    got$reading_at_first <- isTRUE(showing_spinner())
    got$button_reading_at_first <- reading_now()
    got$ready_at_first <- isTRUE(upload_ready())
    got$job_started <- !is.null(peek_state$job)
    expect_true(pump_until(session, function() !is.null(detected()), max_real_secs = 120))
    got$async <- detected()
    got$spinner_after <- isTRUE(showing_spinner())
    got$ready_after <- isTRUE(upload_ready())
    got$panel <- paste(unlist(output$upload_panel), collapse = " ")
    # The process goes on to the size estimate after the headers: the job is over
    # when that is in.
    got$job_during <- !is.null(peek_state$job) || !is.null(est_result())
    expect_true(pump_until(session, function() is.null(peek_state$job), max_real_secs = 120))
    got$job_after <- peek_state$job
    got$est_key <- est_result()$key
    got$f_key <- .app_peek_key(f)
  }))
  got$n_main_async <- n_main
  # Option off: the same upload read in this process.
  n_main <- 0L
  withr::with_options(list(mebr.app_async_peek = FALSE), shiny::testServer(app_server, {
    session$setInputs(file = f)
    got$job_sync <- peek_state$job
    Sys.sleep(0.8); session$elapse(1000); session$flushReact()
    got$sync <- detected()
    got$ready_sync <- isTRUE(upload_ready())
  }))
  got$n_main_sync <- n_main
  expect_true(got$null_at_first)
  expect_true(got$reading_at_first)
  expect_true(got$button_reading_at_first)     # the blue button says Reading with the read in its own process too
  expect_false(got$ready_at_first)
  expect_true(got$job_started)
  expect_identical(got$async, got$sync)
  expect_identical(got$async$n, 3L)
  expect_identical(vapply(got$async$info, `[[`, "", "role"), c("workbook", "metadata", "workbook"))
  expect_false(got$spinner_after)
  # (Ready or not is the same as in this process: the workbook and the parquet give
  # some sheets twice, which asks which copy to use before Check.)
  expect_identical(got$ready_after, got$ready_sync)
  expect_null(got$job_after)
  expect_identical(got$est_key, got$f_key)       # and the estimate is in, for this upload
  expect_false(grepl("Reading your file", got$panel, fixed = TRUE))
  # Nothing was read in this (the main) process with the option on, and the old
  # path is untouched with it off: one read per file, no child.
  expect_identical(got$n_main_async, 0L)
  expect_identical(got$n_main_sync, 3L)
  expect_null(got$job_sync)
})

# ---- 2. a new file, a stale read ------------------------------------------------

test_that("a read for a file that has been replaced is stopped and its answer never used", {
  local_app_worker()
  testthat::local_mocked_bindings(.app_peek_child = make_child(30))
  p <- .upload_copies(c("A.xlsx", "B.xlsx"))
  got <- new.env()
  withr::with_options(list(mebr.app_async_peek = TRUE), shiny::testServer(app_server, {
    session$setInputs(file = .upload(p[1]))
    job_a <- peek_state$job
    proc_a <- job_a$proc
    got$a_alive <- proc_a$is_alive()
    got$a_tmp <- job_a$tmp
    session$setInputs(file = .upload(p[2]))
    job_b <- peek_state$job
    got$b_is_new <- !identical(job_a$id, job_b$id)
    got$a_alive_after <- proc_a$is_alive()
    got$a_tmp_after <- dir.exists(job_a$tmp)
    got$b_key <- job_b$key
    # An answer for the first upload that arrives late is not the second's answer.
    peek_result(list(key = job_a$key, peeks = list(.app_peek_degraded("A.xlsx"))))
    got$stale_ignored <- is.null(detected())
    got$stale_pending <- isTRUE(peek_pending())
    got$stale_ready <- isTRUE(upload_ready())
  }))
  expect_true(got$a_alive)
  expect_true(got$b_is_new)
  expect_false(got$a_alive_after)
  expect_false(got$a_tmp_after)
  expect_true(got$stale_ignored)
  expect_true(got$stale_pending)
  expect_false(got$stale_ready)
})

test_that("'Proceed with the new file' does not stop the read of the new file", {
  local_app_worker()
  testthat::local_mocked_bindings(.app_peek_child = make_child(1.5))
  p <- .upload_copies(c("First.xlsx", "Second.xlsx"))
  got <- new.env()
  withr::with_options(list(mebr.app_async_peek = TRUE), shiny::testServer(app_server, {
    session$setInputs(file = .upload(p[1]))
    expect_true(pump_until(session, function() !is.null(detected()), max_real_secs = 60))
    rv$verdicts <- c(First = "PASS")           # results on screen
    session$setInputs(file = .upload(p[2]))    # the question about switching files
    got$asked <- isTRUE(awaiting_file_confirm())
    proc <- peek_state$job$proc
    session$setInputs(confirm_new_file = 1)    # abandon_run() runs now
    got$alive_after_abandon <- proc$is_alive()
    got$folder_after_abandon <- dir.exists(peek_state$job$tmp)
    expect_true(pump_until(session, function() !is.null(detected()), max_real_secs = 60))
    got$answer_cols <- peek_result()$peeks[[1]]$cols
    got$verdicts_cleared <- is.null(rv$verdicts)
  }))
  expect_true(got$asked)
  expect_true(got$alive_after_abandon)
  expect_true(got$folder_after_abandon)
  expect_identical(got$answer_cols, "Second.xlsx")
  expect_true(got$verdicts_cleared)
})

# ---- 3. a child that fails ------------------------------------------------------

test_that("a read that fails, dies or answers nonsense degrades to 'could not read which sheets'", {
  local_app_worker()
  xl <- .upload_copies("Demo.xlsx")
  csv <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("a,b", "1,2"), csv)
  logged <- character(0)
  testthat::local_mocked_bindings(.app_log_peek = function(out) {
    logged <<- c(logged, out$outcome); invisible(NULL)
  })
  got <- new.env()
  one <- function(child, f, tag) {
    testthat::local_mocked_bindings(.app_peek_child = child)
    withr::with_options(list(mebr.app_async_peek = TRUE), shiny::testServer(app_server, {
      session$setInputs(file = f)
      expect_true(pump_until(session, function() !is.null(detected()), max_real_secs = 60))
      Sys.sleep(0.7); session$elapse(1000); session$flushReact()   # past the spinner window
      got[[tag]] <- list(
        missing = detected()$info[[1]]$missing, multi = detected()$info[[1]]$multi,
        role = detected()$info[[1]]$role,
        ready = isTRUE(upload_ready()),
        panel = paste(unlist(output$upload_panel), collapse = " "),
        job = peek_state$job)
    }))
  }
  one(child_stop, .upload(xl), "stop")
  one(child_die, .upload(xl), "die")
  one(child_nonsense, .upload(xl), "nonsense")
  one(child_stop, .upload(csv), "csv")
  for (k in c("stop", "die", "nonsense")) {
    expect_true(is.na(got[[k]]$missing), info = k)
    expect_true(got[[k]]$multi, info = k)
    expect_identical(got[[k]]$role, "workbook", info = k)
    expect_true(got[[k]]$ready, info = k)          # the file can still be checked
    expect_match(got[[k]]$panel, "We could not read which sheets this file holds", info = k)
    expect_null(got[[k]]$job, info = k)
  }
  expect_identical(got$csv$role, "unknown")
  expect_match(got$csv$panel, "We could not tell what this file is")
  expect_true(got$csv$ready)
  expect_identical(logged, rep("error", 4L))
})

test_that("a read that takes too long is killed after the time limit and degrades the same way", {
  local_app_worker()
  testthat::local_mocked_bindings(.app_peek_child = child_forever)
  logged <- character(0)
  testthat::local_mocked_bindings(.app_log_peek = function(out) {
    logged <<- c(logged, out$outcome); invisible(NULL)
  })
  p <- .upload_copies("Slow.xlsx")
  got <- new.env()
  withr::with_options(list(mebr.app_async_peek = TRUE, mebr.app_peek_timeout_sec = 1.5),
    shiny::testServer(app_server, {
      t0 <- Sys.time()
      session$setInputs(file = .upload(p))
      proc <- peek_state$job$proc
      tmp <- peek_state$job$tmp
      got$running <- proc$is_alive()
      expect_true(pump_until(session, function() !is.null(detected()), max_real_secs = 60))
      got$secs <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
      got$alive_after <- proc$is_alive()
      got$tmp_after <- dir.exists(tmp)
      got$missing <- detected()$info[[1]]$missing
    }))
  expect_true(got$running)
  expect_gte(got$secs, 1.4)
  expect_lt(got$secs, 10)
  expect_false(got$alive_after)
  expect_false(got$tmp_after)
  expect_true(is.na(got$missing))
  expect_identical(logged, "timeout")
  expect_length(.app_peek_pool$procs, 0L)
})

# ---- 4. the session ends, the places, the files ----------------------------------

test_that("closing the session kills a read still going and removes its files", {
  local_app_worker()
  testthat::local_mocked_bindings(.app_peek_child = child_forever)
  p <- .upload_copies("Going.xlsx")
  got <- new.env()
  withr::with_options(list(mebr.app_async_peek = TRUE), shiny::testServer(app_server, {
    session$setInputs(file = .upload(p))
    proc <- peek_state$job$proc
    tmp <- peek_state$job$tmp
    Sys.sleep(0.3)
    got$running <- proc$is_alive()
    got$tmp_made <- dir.exists(tmp)
    got$pool_before <- length(.app_peek_pool$procs)
    session$close()
    got$alive_after <- proc$is_alive()
    got$tmp_after <- dir.exists(tmp)
    got$pool_after <- length(.app_peek_pool$procs)
  }))
  expect_true(got$running)
  expect_true(got$tmp_made)
  expect_identical(got$pool_before, 1L)
  expect_false(got$alive_after)
  expect_false(got$tmp_after)
  expect_identical(got$pool_after, 0L)
})

test_that("at most two reads run at once in the whole app; a third waits and then runs", {
  local_app_worker()
  f <- .upload(.upload_copies(c("One.xlsx", "Two.xlsx", "Three.xlsx")))
  root <- withr::local_tempdir()
  jobs <- lapply(seq_len(3), function(i) .app_peek_job_new(f[i, ], root))
  on.exit(lapply(jobs, .app_peek_job_dispose), add = TRUE)
  # (callr makes a few files once per process; they are not a leak, so start after a first read.)
  .run_job(.app_peek_job_new(f[1, ], root), fn = make_child(0))
  before <- list.files(tempdir(), all.files = TRUE, recursive = TRUE)
  step <- function(j, fn = child_forever) .app_peek_job_step(j, timeout_sec = 100, fn = fn)
  expect_null(step(jobs[[1]])); expect_null(step(jobs[[2]]))
  expect_identical(jobs[[1]]$state, "running"); expect_identical(jobs[[2]]$state, "running")
  expect_null(step(jobs[[3]]))
  expect_identical(jobs[[3]]$state, "queued")          # no process for it yet
  expect_null(jobs[[3]]$proc)
  expect_length(.app_peek_pool_live(), 2L)
  # Its wait is not counted against the time limit: it has not started.
  expect_null(jobs[[3]]$started)
  # A place frees up (the first read is stopped): the third starts.
  .app_peek_job_dispose(jobs[[1]])
  expect_null(step(jobs[[3]]))
  expect_identical(jobs[[3]]$state, "running")
  expect_length(.app_peek_pool_live(), 2L)
  # A place also frees up when a child simply exits, without anyone disposing of it.
  jobs[[2]]$proc$kill()
  expect_length(.app_peek_pool_live(), 1L)
  lapply(jobs, .app_peek_job_dispose)
  expect_length(.app_peek_pool$procs, 0L)
  # And callr's files for the three (the saved calls, which name the upload's
  # files) are gone from this process's temp folder, not left for the session end.
  after <- list.files(tempdir(), all.files = TRUE, recursive = TRUE)
  expect_identical(setdiff(after, before), character(0))
})

# ---- 5. the option, the loader --------------------------------------------------

test_that("the option and MEBR_APP_ASYNC_PEEK turn the separate process off", {
  expect_true(.app_async_peek_setting(env = "", opt = TRUE))
  expect_false(.app_async_peek_setting(env = "", opt = FALSE))
  for (v in c("0", "false", "FALSE", "no", "off", " 0 "))
    expect_false(.app_async_peek_setting(env = v, opt = TRUE), info = v)
  for (v in c("1", "true", "yes", "on"))
    expect_true(.app_async_peek_setting(env = v, opt = FALSE), info = v)
  withr::with_options(list(mebr.app_async_peek = FALSE), expect_false(.app_async_peek_enabled()))
  withr::with_options(list(mebr.app_async_peek = NULL),  expect_true(.app_async_peek_enabled()))
  # mdb_run_app() hands the resolved setting to the server (the variable wins).
  src <- paste(deparse(mdb_run_app), collapse = "\n")
  expect_match(src, "mebr.app_async_peek = .app_async_peek_setting()", fixed = TRUE)
})

test_that("the worker and the header read load the package with one shared function", {
  # The loader is handed to each child with its environment reset to the global one,
  # so the child does not have to load the installed mebr just to read it.
  ld <- .app_child_loader()
  expect_identical(environment(ld), globalenv())
  expect_identical(body(ld), body(.app_load_mebr_in_child))
  expect_match(paste(deparse(body(ld)), collapse = "\n"), "pkgload::load_all", fixed = TRUE)
  # Both spawn sites pass it; the worker no longer carries a copy of the snippet.
  server_src <- paste(deparse(app_server), collapse = "\n")
  expect_match(server_src, "load_mebr = .app_child_loader()", fixed = TRUE)
  expect_match(server_src, "load_mebr(dev_pkg)", fixed = TRUE)
  expect_false(grepl("pkgload::load_all", server_src, fixed = TRUE))
  start_src <- paste(deparse(.app_peek_job_start), collapse = "\n")
  expect_match(start_src, "load_mebr = .app_child_loader()", fixed = TRUE)
  child_src <- paste(deparse(.app_peek_child), collapse = "\n")
  expect_match(child_src, "load_mebr(dev_pkg)", fixed = TRUE)
})

# ---- 6. Check after the read ------------------------------------------------------

test_that("a Check pressed before the headers are back does nothing; after them it runs as before", {
  skip_on_cran()
  for (p in c("bslib", "DT")) skip_if_not_installed(p)
  local_app_worker()
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  n_main <- 0L
  real <- .app_peek_file
  testthat::local_mocked_bindings(.app_peek_file = function(name, path) {
    n_main <<- n_main + 1L
    real(name, path)
  })
  got <- new.env()
  withr::with_options(list(mebr.app_async_peek = TRUE), shiny::testServer(app_server, {
    session$setInputs(file = .upload(fx, "ExamplePass.xlsx"))
    session$setInputs(check = 1)                 # the read is still going
    got$early_proc <- rv$proc
    got$early_verdicts <- rv$verdicts
    got$early_job <- !is.null(peek_state$job)
    expect_true(pump_until(session, function() !is.null(detected()), max_real_secs = 60))
    Sys.sleep(0.7); session$elapse(1000); session$flushReact()   # past the spinner window
    session$setInputs(check = 2)
    expect_true(pump_until(session, function() run_finished(rv)), info = "the check did not finish")
    got$verdict <- unname(rv$verdicts)
    got$flags <- nrow(rv$flags)
  }))
  expect_null(got$early_proc)
  expect_null(got$early_verdicts)
  expect_true(got$early_job)
  expect_equal(got$verdict, "PASS")
  expect_gt(got$flags, 0L)
  expect_identical(n_main, 0L)                   # the headers were never read in this process
})

# ---- 7. the size estimate, made by the same process ------------------------------
# The child makes Check's size estimate (capacity_estimate in app_server.R,
# which calls mdb_preflight_estimate) right after the headers. The headers do
# not wait for it, and a Check pressed before it is in waits for it. This keeps
# the estimate (3 to 13 s and 0.4 to 4 GB for a 3 to 49 MB workbook) out of the
# main process when Check is pressed.

# A stand-in child with a header stage and an estimate stage. It puts its headers down
# in `stage_file` like the real child, sleeps `head_secs` first, then `est_secs`, and
# ends as `how` says: "ok" and "warn" with one estimate per file (decision ok / warn,
# against the budget it was handed, so a test sees what the main process passed on),
# "nulls" with every estimate failed, "fail" with an error, "die" killed, "forever"
# never ending.
make_sized_child <- function(est_secs = 0, how = "ok", head_secs = 0) {
  tails <- c(
    ok    = 'c(first, list(est = lapply(fnames, function(n) est_one("ok")), est_peak_bytes = 2e9))',
    warn  = 'c(first, list(est = lapply(fnames, function(n) est_one("warn")), est_peak_bytes = 2e9))',
    nulls = 'c(first, list(est = lapply(fnames, function(n) NULL), est_peak_bytes = NA_real_))',
    fail  = 'stop("boom")',
    die   = 'tools::pskill(Sys.getpid(), tools::SIGKILL)',
    forever = '{ Sys.sleep(120); NULL }')
  eval(parse(text = sprintf('function(fnames, paths, dev_pkg, load_mebr, estimate = FALSE,
                             stage_file = NULL, budget_gib = 32) {
    est_one <- function(d) structure(list(path = "p", file_mb = 1, format = "xlsx",
      ts_sheets = "TS", n_ts_sheets = 1L, ts_rows = 100, est_peak_gib = if (d == "warn") 30 else 1,
      beyond_measured = FALSE, budget_gib = budget_gib, decision = d), class = "mdb_preflight")
    Sys.sleep(%s)
    first <- list(peeks = lapply(fnames, function(n) list(ext = "xlsx", cols = n, multi = FALSE,
      complete = FALSE, missing = character(0), sheets = NULL, roles_inside = character(0),
      besides_ts = character(0), sheet_cols = list(), empty_optional = character(0))),
      peak_bytes = 1e9)
    if (!is.null(stage_file)) {
      saveRDS(first, paste0(stage_file, ".part"))
      file.rename(paste0(stage_file, ".part"), stage_file)
    }
    Sys.sleep(%s)
    %s
  }', head_secs, est_secs, tails[[how]])))
}

# An xlsx, a timeseries csv (the Raw time series data sheet, named for its role) and
# a SheetName parquet to size in one upload; every one finds a real row count.
.upload_sized_formats <- function(env = parent.frame()) {
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  d <- withr::local_tempdir(.local_envir = env)
  sh <- stats::setNames(
    lapply(readxl::excel_sheets(fx), function(s) as.data.frame(readxl::read_excel(fx, sheet = s))),
    readxl::excel_sheets(fx))
  csv <- file.path(d, "TIMESERIES_Demo.csv")
  data.table::fwrite(sh[["Raw time series data"]], csv)
  rows <- lapply(names(sh), function(s) {
    x <- sh[[s]]
    if (!nrow(x)) return(NULL)
    x[] <- lapply(x, as.character)
    x$SheetName <- s
    x
  })
  pq <- file.path(d, "Demo.parquet")
  arrow::write_parquet(dplyr::bind_rows(rows), pq, chunk_size = 7L)
  xl <- file.path(d, "Demo.xlsx")
  file.copy(fx, xl)
  c(xlsx = xl, csv = csv, parquet = pq)
}

# Steps a job to the event named `until` ("header" or "done"), collecting every event.
.run_events <- function(job, until = "done", ..., max_secs = 120) {
  t0 <- Sys.time(); evs <- list()
  repeat {
    ev <- .app_peek_job_step(job, ...)
    if (!is.null(ev)) {
      ev$at <- Sys.time()
      evs[[length(evs) + 1L]] <- ev
      if (identical(ev$event, until) || identical(ev$event, "done")) return(evs)
    }
    if (as.numeric(difftime(Sys.time(), t0, units = "secs")) > max_secs) stop("job did not end")
    Sys.sleep(0.05)
  }
}

test_that("the estimate made by the child equals the in-process estimate: xlsx, csv, parquet", {
  skip_if_not_installed("arrow")
  skip_if_not_installed("data.table")
  local_app_worker()
  p <- .upload_sized_formats()
  f <- .upload(p)
  # What the main process makes, file by file, when mebr.app_async_peek is off.
  want <- lapply(seq_along(p), function(i) mdb_preflight_estimate(f$datapath[i], name = f$name[i]))
  for (w in want) expect_false(is.na(w$ts_rows))     # real row counts, not "unknown"
  job <- .app_peek_job_new(f, withr::local_tempdir(), estimate = TRUE, budget_gib = 32)
  evs <- .run_events(job)
  expect_identical(vapply(evs, `[[`, "", "event"), c("header", "done"))
  head <- evs[[1]]; done <- evs[[2]]
  # The headers come first, and are the in-process headers.
  expect_identical(head$outcome, "ok")
  for (i in seq_along(p))
    expect_identical(head$peeks[[i]], .app_peek_file(f$name[i], f$datapath[i]), info = names(p)[i])
  # Then the estimate, identical to the in-process one, whole object, file by file.
  expect_identical(done$est_outcome, "ok")
  expect_true(done$head_sent)
  expect_length(done$est, 3L)
  for (i in seq_along(p)) expect_identical(done$est[[i]], want[[i]], info = names(p)[i])
  # What Check goes by is the same number, too.
  expect_identical(.app_peek_capacity(done$est, 32), .app_capacity_worst(want))
  # The job cleaned up after itself, and says so in its log line.
  expect_false(dir.exists(job$tmp))
  expect_length(.app_peek_pool$procs, 0L)
  expect_match(.app_peek_log_line(done), " est=ok est_secs=[0-9.]+ child_peak_mem=")
  expect_true(done$est_peak_bytes > 0 || is.na(done$est_peak_bytes))
})

test_that("an estimate is judged against the budget the main process has, which a child does not inherit", {
  skip_if_not_installed("data.table")
  local_app_worker()
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  f <- .upload(fx, "ExamplePass.xlsx")
  for (b in list(0.5, NA)) {
    job <- .app_peek_job_new(f, withr::local_tempdir(), estimate = TRUE, budget_gib = b)
    done <- .run_events(job)[[2]]
    expect_identical(done$est[[1]], mdb_preflight_estimate(fx, budget_gib = b, name = "ExamplePass.xlsx"),
                     info = format(b))
  }
  # An estimate made against one budget, set against another without reading the file
  # again, is the estimate made against that one (the option is set at launch, so this
  # is only for a budget changed between the upload and Check).
  est <- list(mdb_preflight_estimate(fx, budget_gib = 32, name = "ExamplePass.xlsx"))
  for (b in list(0.001, 0.5, 1, 32, NA_real_)) {
    expect_identical(.app_peek_capacity(est, 32, b),
                     .app_capacity_worst(list(mdb_preflight_estimate(fx, budget_gib = b,
                                                                     name = "ExamplePass.xlsx"))),
                     info = format(b))
  }
  expect_identical(.app_peek_capacity(est, 32, 32), .app_capacity_worst(est))
  # Nothing usable is no estimate, never an error.
  expect_null(.app_peek_capacity(NULL, 32))
  expect_null(.app_peek_capacity(list(NULL), 32, 1))
  expect_null(.app_peek_capacity(list("nonsense"), 32, 1))
  expect_true(.app_peek_est_ok(est, 1L))
  expect_false(.app_peek_est_ok(list(NULL), 1L))
  expect_false(.app_peek_est_ok(est, 2L))
  expect_false(.app_peek_est_ok(NULL, 1L))
})

test_that("the headers are given out before the estimate is made, and the job holds its place until it is", {
  local_app_worker()
  p <- .upload_copies("Big.xlsx")
  f <- .upload(p)
  job <- .app_peek_job_new(f, withr::local_tempdir(), estimate = TRUE)
  t0 <- Sys.time()
  head <- NULL
  repeat {
    head <- .app_peek_job_step(job, fn = make_sized_child(est_secs = 5))
    if (!is.null(head)) break
    Sys.sleep(0.05)
    expect_lt(as.numeric(difftime(Sys.time(), t0, units = "secs")), 20)
  }
  t_head <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  expect_identical(head$event, "header")
  expect_identical(head$peeks[[1]]$cols, "Big.xlsx")
  expect_lt(t_head, 4.5)                              # not held back by the estimate (5 s)
  expect_true(job$proc$is_alive())                    # the process goes on
  expect_length(.app_peek_pool_live(), 1L)            # and keeps its place
  expect_identical(job$state, "running")
  expect_null(.app_peek_job_step(job, fn = make_sized_child(est_secs = 5)))   # nothing new yet
  done <- .run_events(job, fn = make_sized_child(est_secs = 5))[[1]]
  expect_identical(done$event, "done")
  expect_identical(done$est_outcome, "ok")
  expect_gte(done$est_secs, 3)                        # the estimate's own time
  expect_identical(done$est[[1]]$budget_gib, 32)
  expect_length(.app_peek_pool$procs, 0L)
})

test_that("each stage has the whole time limit; a stage that goes over loses only its own answer", {
  local_app_worker()
  p <- .upload_copies("Slow.xlsx")
  f <- .upload(p)
  # 2 s for the headers and 2.6 s for the estimate: 4.6 s in all, over a 4 s limit,
  # and each stage in time.
  job <- .app_peek_job_new(f, withr::local_tempdir(), estimate = TRUE)
  evs <- .run_events(job, timeout_sec = 4, fn = make_sized_child(est_secs = 2.6, head_secs = 2))
  expect_identical(vapply(evs, `[[`, "", "event"), c("header", "done"))
  expect_identical(evs[[2]]$outcome, "ok")
  expect_identical(evs[[2]]$est_outcome, "ok")
  # An estimate that runs over its limit is stopped; the headers it came after stay.
  job <- .app_peek_job_new(f, withr::local_tempdir(), estimate = TRUE)
  evs <- .run_events(job, timeout_sec = 2.5, fn = make_sized_child(how = "forever"))
  expect_identical(vapply(evs, `[[`, "", "event"), c("header", "done"))
  expect_identical(evs[[2]]$outcome, "ok")
  expect_identical(evs[[2]]$est_outcome, "timeout")
  expect_null(evs[[2]]$est)
  expect_gte(evs[[2]]$est_secs, 2.4)
  expect_identical(evs[[2]]$peeks[[1]]$cols, "Slow.xlsx")      # the real headers, not degraded
  expect_length(.app_peek_pool$procs, 0L)
  # A header stage that goes over its limit loses both (the estimate never began).
  job <- .app_peek_job_new(f, withr::local_tempdir(), estimate = TRUE)
  evs <- .run_events(job, timeout_sec = 1, fn = make_sized_child(est_secs = 1, head_secs = 30))
  expect_length(evs, 1L)
  expect_identical(evs[[1]]$event, "done")
  expect_identical(evs[[1]]$outcome, "timeout")
  expect_identical(evs[[1]]$est_outcome, "timeout")
  expect_true(is.na(evs[[1]]$peeks[[1]]$missing))
})

test_that("an estimate that fails, is killed or comes out empty is no estimate, and the headers stand", {
  local_app_worker()
  p <- .upload_copies("Fail.xlsx")
  f <- .upload(p)
  for (how in c("fail", "die", "nulls")) {
    job <- .app_peek_job_new(f, withr::local_tempdir(), estimate = TRUE)
    evs <- .run_events(job, fn = make_sized_child(how = how))
    expect_identical(vapply(evs, `[[`, "", "event"), c("header", "done"), info = how)
    expect_identical(evs[[1]]$outcome, "ok", info = how)
    expect_identical(evs[[1]]$peeks[[1]]$cols, "Fail.xlsx", info = how)
    expect_identical(evs[[2]]$est_outcome, "error", info = how)
    expect_null(evs[[2]]$est, info = how)
    expect_null(.app_peek_capacity(evs[[2]]$est, 32), info = how)
  }
  # A child that fails before it has any headers gives the degraded answer, as before,
  # and no estimate.
  job <- .app_peek_job_new(f, withr::local_tempdir(), estimate = TRUE)
  evs <- .run_events(job, fn = function(fnames, paths, dev_pkg, load_mebr, ...) stop("boom"))
  expect_length(evs, 1L)
  expect_identical(evs[[1]]$outcome, "error")
  expect_identical(evs[[1]]$est_outcome, "error")
  expect_true(is.na(evs[[1]]$peeks[[1]]$missing))
  # And the old kind of job is unchanged: no estimate asked for, one event.
  job <- .app_peek_job_new(f, withr::local_tempdir())
  evs <- .run_events(job, fn = make_child(0))
  expect_length(evs, 1L)
  expect_identical(evs[[1]]$event, "done")
  expect_identical(evs[[1]]$est_outcome, "off")
  expect_false(grepl(" est=", .app_peek_log_line(evs[[1]]), fixed = TRUE))
})

test_that("the estimate stage keeps its place against a third upload (at most two children)", {
  local_app_worker()
  f <- .upload(.upload_copies(c("One.xlsx", "Two.xlsx", "Three.xlsx")))
  root <- withr::local_tempdir()
  jobs <- lapply(seq_len(3), function(i) .app_peek_job_new(f[i, ], root, estimate = TRUE))
  on.exit(lapply(jobs, .app_peek_job_dispose), add = TRUE)
  forever <- make_sized_child(how = "forever")
  step <- function(j) .app_peek_job_step(j, timeout_sec = 100, fn = forever)
  got <- list()
  t0 <- Sys.time()
  while (!(isTRUE(jobs[[1]]$head_sent) && isTRUE(jobs[[2]]$head_sent))) {
    for (j in jobs[1:2]) { e <- step(j); if (!is.null(e)) got[[length(got) + 1L]] <- e$event }
    Sys.sleep(0.05)
    if (as.numeric(difftime(Sys.time(), t0, units = "secs")) > 30) stop("headers not out")
  }
  # Both headers are out and both children are in their estimate: a third waits.
  expect_null(step(jobs[[3]]))
  expect_identical(jobs[[3]]$state, "queued")
  expect_length(.app_peek_pool_live(), 2L)
  # When one ends, the third starts.
  .app_peek_job_dispose(jobs[[1]])
  step(jobs[[3]])
  expect_identical(jobs[[3]]$state, "running")
  lapply(jobs, .app_peek_job_dispose)
  expect_length(.app_peek_pool$procs, 0L)
})

# ---- 8. Check and the estimate, in the app -----------------------------------------

# Options for an app test that uses the separate process; a stand-in child is
# mocked in by the caller.
.with_async <- function(code, ...) {
  withr::with_options(list(mebr.app_async_peek = TRUE, ...), code)
}

test_that("a Check pressed before the estimate is back waits, shows the size message, and then runs", {
  skip_on_cran()
  for (p in c("bslib", "DT")) skip_if_not_installed(p)
  local_app_worker()
  testthat::local_mocked_bindings(.app_peek_child = make_sized_child(est_secs = 3))
  p <- .upload_copies("Wait.xlsx")
  got <- new.env()
  n_est <- 0L
  real_est <- mdb_preflight_estimate
  testthat::local_mocked_bindings(mdb_preflight_estimate = function(...) {
    n_est <<- n_est + 1L; real_est(...)
  })
  .with_async(shiny::testServer(app_server, {
    session$setInputs(file = .upload(p))
    expect_true(pump_until(session, function() !is.null(detected()), max_real_secs = 60))
    got$estimate_not_in <- is.null(est_ready())
    got$job_going <- !is.null(peek_state$job)
    session$setInputs(check = 1)
    got$waiting <- !is.null(check_waiting())
    got$progress <- inherits(est_wait$progress, "Progress")
    p1 <- est_wait$progress
    got$no_run <- is.null(rv$proc) && is.null(rv$mode) && is.null(rv$run_start)
    session$setInputs(check = 2)                     # a second press while it waits
    got$same_progress <- identical(est_wait$progress, p1)
    expect_true(pump_until(session, function() !is.null(rv$proc), max_real_secs = 60))
    got$waiting_after <- !is.null(check_waiting())
    got$progress_after <- !is.null(est_wait$progress)
    got$mode <- rv$mode
    got$decision <- rv$preflight$decision
    got$est_mem <- rv$preflight$est_peak_gib
    session$setInputs(cancel = 1)
  }))
  expect_true(got$estimate_not_in)
  expect_true(got$job_going)
  expect_true(got$waiting)
  expect_true(got$progress)
  expect_true(got$no_run)
  expect_true(got$same_progress)
  expect_false(got$waiting_after)
  expect_false(got$progress_after)
  expect_identical(got$mode, "validate")
  expect_identical(got$decision, "ok")
  expect_identical(got$est_mem, 1)
  expect_identical(n_est, 0L)                        # nothing was sized in this process
})

test_that("a large estimate asks before the run, whether Check came before it was in or after", {
  skip_on_cran()
  for (p in c("bslib", "DT")) skip_if_not_installed(p)
  local_app_worker()
  testthat::local_mocked_bindings(.app_peek_child = make_sized_child(est_secs = 2, how = "warn"))
  p <- .upload_copies("Large.xlsx")
  got <- new.env()
  .with_async(shiny::testServer(app_server, {
    session$setInputs(file = .upload(p))
    expect_true(pump_until(session, function() !is.null(detected()), max_real_secs = 60))
    session$setInputs(check = 1)                     # before the estimate is in
    expect_true(pump_until(session, function() !is.null(rv$preflight), max_real_secs = 60))
    got$early_asked <- is.null(rv$proc) && identical(rv$preflight$decision, "warn")
    got$early_note <- !is.null(.app_capacity_note(rv$preflight))
    session$setInputs(cancel_large_run = 1)
    got$cancelled <- is.null(rv$proc)
    session$setInputs(check = 2)                     # the estimate is in now: no wait
    got$late_waiting <- !is.null(check_waiting())
    got$late_asked <- is.null(rv$proc) && identical(rv$preflight$decision, "warn")
    session$setInputs(confirm_large_run = 1)         # "Check it anyway"
    got$confirmed_runs <- !is.null(rv$proc) && identical(rv$mode, "validate")
    session$setInputs(cancel = 1)
  }))
  expect_true(got$early_asked)
  expect_true(got$early_note)
  expect_true(got$cancelled)
  expect_false(got$late_waiting)
  expect_true(got$late_asked)
  expect_true(got$confirmed_runs)
})

test_that("a failed or timed-out estimate lets Check run with no estimate, as a failing mdb_preflight_estimate did", {
  skip_on_cran()
  for (p in c("bslib", "DT")) skip_if_not_installed(p)
  local_app_worker()
  p <- .upload_copies("Fails.xlsx")
  logged <- character(0)
  testthat::local_mocked_bindings(.app_log_peek = function(out) {
    logged <<- c(logged, paste(out$outcome, out$est_outcome)); invisible(NULL)
  })
  got <- new.env()
  one <- function(child, tag, ...) {
    testthat::local_mocked_bindings(.app_peek_child = child)
    .with_async(shiny::testServer(app_server, {
      session$setInputs(file = .upload(p))
      expect_true(pump_until(session, function() !is.null(detected()), max_real_secs = 60))
      session$setInputs(check = 1)                   # waits for the estimate that will not come
      expect_true(pump_until(session, function() !is.null(rv$proc), max_real_secs = 60))
      got[[tag]] <- list(mode = rv$mode, pf = rv$preflight, est = est_result(),
                         waiting = !is.null(check_waiting()), note = .app_capacity_note(rv$preflight),
                         missing = detected()$info[[1]]$missing)
      session$setInputs(cancel = 1)
    }), ...)
  }
  one(make_sized_child(how = "fail"), "fail")
  one(make_sized_child(how = "die"), "die")
  one(make_sized_child(how = "forever"), "late", mebr.app_peek_timeout_sec = 2)
  for (k in c("fail", "die", "late")) {
    expect_identical(got[[k]]$mode, "validate", info = k)       # the check ran
    expect_null(got[[k]]$pf, info = k)                          # with no estimate ...
    expect_null(got[[k]]$note, info = k)                        # ... so no dialog,
    expect_null(got[[k]]$est$est, info = k)
    expect_false(got[[k]]$waiting, info = k)
    expect_identical(got[[k]]$missing, character(0), info = k)  # the real headers stood
  }
  expect_identical(logged, c("ok error", "ok error", "ok timeout"))
  # The same with the option off and mdb_preflight_estimate failing in this process:
  # the old path gives the same, no estimate and a run.
  testthat::local_mocked_bindings(mdb_preflight_estimate = function(...) stop("boom"))
  withr::with_options(list(mebr.app_async_peek = FALSE), shiny::testServer(app_server, {
    session$setInputs(file = .upload(p))
    session$setInputs(check = 1)
    got$old <- list(mode = rv$mode, pf = rv$preflight)
    session$setInputs(cancel = 1)
  }))
  expect_identical(got$old$mode, "validate")
  expect_null(got$old$pf)
})

test_that("an estimate for an earlier upload is never used, and a waiting Check is dropped with its upload", {
  skip_on_cran()
  for (p in c("bslib", "DT")) skip_if_not_installed(p)
  local_app_worker()
  testthat::local_mocked_bindings(.app_peek_child = make_sized_child(est_secs = 30))
  p <- .upload_copies(c("A.xlsx", "B.xlsx"))
  got <- new.env()
  .with_async(shiny::testServer(app_server, {
    fa <- .upload(p[1]); fb <- .upload(p[2])
    session$setInputs(file = fa)
    expect_true(pump_until(session, function() !is.null(detected()), max_real_secs = 60))
    job_a <- peek_state$job
    proc_a <- job_a$proc
    got$a_in_estimate <- isTRUE(job_a$head_sent) && proc_a$is_alive()
    session$setInputs(check = 1)                     # A's Check, waiting for A's estimate
    got$a_waits <- identical(check_waiting(), .app_peek_key(fa))
    prog <- est_wait$progress
    session$setInputs(file = fb)                     # a new upload
    expect_true(pump_until(session, function() !is.null(detected()), max_real_secs = 60))
    got$a_stopped <- !proc_a$is_alive() && !dir.exists(job_a$tmp)
    got$wait_dropped <- is.null(check_waiting()) && is.null(est_wait$progress)
    got$no_run <- is.null(rv$proc) && is.null(rv$mode)
    # An estimate of A's that turns up late (or is still on screen from A) is not B's.
    est_result(list(key = .app_peek_key(fa), est = list(structure(list(
      path = "x", file_mb = 1, format = "xlsx", ts_sheets = "TS", n_ts_sheets = 1L,
      ts_rows = 1, est_peak_gib = 99, beyond_measured = FALSE, budget_gib = 32,
      decision = "warn"), class = "mdb_preflight")), budget_gib = 32))
    got$a_est_not_used <- is.null(est_ready())
    session$setInputs(check = 2)                     # B's Check: B's estimate is not in
    got$b_waits <- identical(check_waiting(), .app_peek_key(fb))
    got$b_not_run <- is.null(rv$proc) && is.null(rv$preflight)
    # B's own estimate arrives and is the one used.
    est_result(list(key = .app_peek_key(fb), est = list(structure(list(
      path = "y", file_mb = 1, format = "xlsx", ts_sheets = "TS", n_ts_sheets = 1L,
      ts_rows = 1, est_peak_gib = 1, beyond_measured = FALSE, budget_gib = 32,
      decision = "ok"), class = "mdb_preflight")), budget_gib = 32))
    session$flushReact()
    got$b_runs <- !is.null(rv$proc) && identical(rv$preflight$est_peak_gib, 1)
    session$setInputs(cancel = 1)
  }))
  expect_true(got$a_in_estimate)
  expect_true(got$a_waits)
  expect_true(got$a_stopped)
  expect_true(got$wait_dropped)
  expect_true(got$no_run)
  expect_true(got$a_est_not_used)
  expect_true(got$b_waits)
  expect_true(got$b_not_run)
  expect_true(got$b_runs)
})

test_that("the budget the main process has is handed to the child, and a budget changed before Check applies", {
  skip_on_cran()
  for (p in c("bslib", "DT")) skip_if_not_installed(p)
  local_app_worker()
  testthat::local_mocked_bindings(.app_peek_child = make_sized_child())
  p <- .upload_copies("Budget.xlsx")
  got <- new.env()
  .with_async(shiny::testServer(app_server, {
    # The option as a deployment sets it at launch, before the upload.
    withr::with_options(list(mebr.preflight_budget_gib = 28), session$setInputs(file = .upload(p)))
    expect_true(pump_until(session, function() !is.null(est_ready()), max_real_secs = 60))
    got$handed <- est_result()$est[[1]]$budget_gib
    got$job_budget <- est_result()$budget_gib
    # Changed after the upload (a test would; a deployment sets it once): the estimate
    # (1 GiB) is judged against the budget Check is pressed under, as it was before.
    withr::with_options(list(mebr.preflight_budget_gib = 1), session$setInputs(check = 1))
    got$asked <- is.null(rv$proc) && identical(rv$preflight$decision, "warn")
    got$pf_budget <- rv$preflight$budget_gib
  }))
  expect_identical(got$handed, 28)
  expect_identical(got$job_budget, 28)
  expect_true(got$asked)
  expect_identical(got$pf_budget, 1)
})

test_that("with the option on nothing is sized in the main process; with it off the old path runs, and the two give one number", {
  skip_on_cran()
  for (p in c("bslib", "DT")) skip_if_not_installed(p)
  local_app_worker()
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  p <- .upload_copies("Same.xlsx")
  want <- .app_capacity_worst(list(mdb_preflight_estimate(p, name = "Same.xlsx")))
  expect_false(is.null(want))
  n_est <- 0L; n_head <- 0L
  real_est <- mdb_preflight_estimate
  real_peek <- .app_peek_file
  testthat::local_mocked_bindings(
    mdb_preflight_estimate = function(...) { n_est <<- n_est + 1L; real_est(...) },
    .app_peek_file = function(name, path) { n_head <<- n_head + 1L; real_peek(name, path) })
  got <- new.env()
  withr::with_options(list(mebr.app_async_peek = TRUE), shiny::testServer(app_server, {
    session$setInputs(file = .upload(p))
    expect_true(pump_until(session, function() !is.null(est_ready()), max_real_secs = 120))
    session$setInputs(check = 1)
    got$on <- list(started = !is.null(rv$proc), pf = rv$preflight, waited = !is.null(check_waiting()),
                   est = est_result()$est[[1]])
    session$setInputs(cancel = 1)
  }))
  got$on_est <- n_est; got$on_head <- n_head
  n_est <- 0L; n_head <- 0L
  withr::with_options(list(mebr.app_async_peek = FALSE), shiny::testServer(app_server, {
    session$setInputs(file = .upload(p))
    got$off_job <- peek_state$job
    session$setInputs(check = 1)
    got$off <- list(started = !is.null(rv$proc), pf = rv$preflight)
    session$setInputs(cancel = 1)
  }))
  got$off_est <- n_est; got$off_head <- n_head
  # On: the check ran at once (the estimate was in), with the estimate made in the
  # child, and the main process neither sized nor read anything.
  expect_true(got$on$started)
  expect_false(got$on$waited)
  expect_identical(got$on_est, 0L)
  expect_identical(got$on_head, 0L)
  expect_identical(got$on$pf, want)
  expect_identical(got$on$est, mdb_preflight_estimate(p, name = "Same.xlsx"))
  # Off: the main process makes the estimate and reads the headers once per
  # file, nothing is started in a child, and the number is the same.
  expect_true(got$off$started)
  expect_null(got$off_job)
  expect_identical(got$off_est, 1L)
  expect_identical(got$off_head, 1L)
  expect_identical(got$off$pf, want)
})

# ---- 9. the upload's reference and the fingerprint of its files ---------------------
# The fingerprint is a hash of all the bytes of the files, so it is made by the
# upload's own process, never by the one that serves every visitor; the reference is
# made by the server when the file arrives and goes with the job into the [mebr-peek]
# line.

# A stand-in child that puts its fingerprint down first, as the real one does, and
# then never ends ("forever") or is killed ("die").
make_fp_child <- function(how = "forever") {
  tails <- c(forever = "Sys.sleep(120)", die = "tools::pskill(Sys.getpid(), tools::SIGKILL)")
  eval(parse(text = sprintf('function(fnames, paths, dev_pkg, load_mebr, estimate = FALSE,
                             stage_file = NULL, budget_gib = 32) {
    writeLines("0123456789ab", paste0(stage_file, ".fp"))
    %s
  }', tails[[how]])))
}

test_that("the child makes the fingerprint of the files; the job's events and the peek line carry it with the reference", {
  skip_if_not_installed("arrow")
  skip_if_not_installed("data.table")
  local_app_worker()
  p <- .upload_formats()
  f <- .upload(p)
  want <- .mdb_file_fingerprint(f$datapath)
  expect_true(.mdb_is_fingerprint(want))
  ref <- "MDB-20261025-093000-ab12"
  job <- .app_peek_job_new(f, withr::local_tempdir(), estimate = TRUE, ref = ref)
  evs <- .run_events(job)
  expect_identical(vapply(evs, `[[`, "", "event"), c("header", "done"))
  # On the headers' event already, so a log line made at any point has it.
  for (ev in evs) {
    expect_identical(ev$fp, want)
    expect_identical(ev$ref, ref)
  }
  expect_match(.app_peek_log_line(evs[[2]]),
               paste0("^\\[mebr-peek\\] time=[^ ]+ ref=", ref, " fp=", want, " outcome=ok files=3 "))
  # The order the files came in does not change it.
  job2 <- .app_peek_job_new(f[3:1, ], withr::local_tempdir(), estimate = TRUE, ref = ref)
  expect_identical(.run_events(job2)[[2]]$fp, want)
  # A job that sizes nothing has it in its one event, from what the child handed back.
  job3 <- .app_peek_job_new(f, withr::local_tempdir(), ref = ref)
  ev3 <- .run_events(job3)
  expect_length(ev3, 1L)
  expect_identical(ev3[[1]]$fp, want)
  expect_identical(ev3[[1]]$ref, ref)
  # The headers are what they were: the fingerprint changed nothing in them.
  for (i in seq_along(p))
    expect_identical(evs[[1]]$peeks[[i]], .app_peek_file(f$name[i], f$datapath[i]), info = names(p)[i])
})

test_that("a child that does not make one, or no reference given, leaves '-' on the line", {
  local_app_worker()
  p <- .upload_copies("Plain.xlsx")
  f <- .upload(p)
  job <- .app_peek_job_new(f, withr::local_tempdir())
  done <- .run_job(job, fn = make_child(0))
  expect_true(is.na(done$fp))
  expect_null(done$ref)
  expect_match(.app_peek_log_line(done), " ref=- fp=- outcome=ok ", fixed = TRUE)
  # A reference with a space or a line break in it cannot break the line.
  done$ref <- "not a\nreference"
  ln <- .app_peek_log_line(done)
  expect_false(grepl("\n", ln, fixed = TRUE))
  expect_match(ln, " ref=not_a_reference fp=- ", fixed = TRUE)
})

test_that("a read that hangs or dies after the fingerprint was made still gives the fingerprint", {
  local_app_worker()
  p <- .upload_copies("Hang.xlsx")
  f <- .upload(p)
  job <- .app_peek_job_new(f, withr::local_tempdir(), estimate = TRUE, ref = "MDB-20261025-093000-ab12")
  evs <- .run_events(job, timeout_sec = 1.5, fn = make_fp_child("forever"))
  expect_length(evs, 1L)
  expect_identical(evs[[1]]$outcome, "timeout")
  expect_identical(evs[[1]]$fp, "0123456789ab")
  expect_match(.app_peek_log_line(evs[[1]]), " fp=0123456789ab outcome=timeout ", fixed = TRUE)
  job <- .app_peek_job_new(f, withr::local_tempdir(), estimate = TRUE)
  evs <- .run_events(job, fn = make_fp_child("die"))
  expect_length(evs, 1L)
  expect_identical(evs[[1]]$outcome, "error")
  expect_identical(evs[[1]]$fp, "0123456789ab")
  expect_length(.app_peek_pool$procs, 0L)
})

test_that("the file's fingerprint is made in the child before the header read, and nothing else is slowed", {
  # The real child, driven directly: the fingerprint is put down in its own file
  # before anything else, and is in what the child returns.
  local_app_worker()
  p <- .upload_copies("Order.xlsx")
  f <- .upload(p)
  stage <- file.path(withr::local_tempdir(), "headers.rds")
  res <- .app_peek_child(f$name, f$datapath, Sys.getenv("MEBR_DEV_PKG"),
                         function(dev_pkg) invisible(NULL), estimate = FALSE, stage_file = stage)
  expect_identical(res$fp, .mdb_file_fingerprint(p))
  expect_identical(readLines(paste0(stage, ".fp"), warn = FALSE), res$fp)
  expect_false(file.exists(paste0(stage, ".fp.part")))
})

test_that("with the separate read, the fingerprint is made by its process and never by this one, and every line carries it", {
  skip_on_cran()
  for (p in c("bslib", "DT")) skip_if_not_installed(p)
  local_app_worker()
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  want <- .mdb_file_fingerprint(fx)
  real <- .mdb_file_fingerprint
  n_main <- 0L
  testthat::local_mocked_bindings(.mdb_file_fingerprint = function(paths) {
    n_main <<- n_main + 1L
    real(paths)
  })
  lf <- withr::local_tempfile(fileext = ".log")
  withr::local_options(mebr.app_log_file = lf)
  got <- new.env()
  got$err <- capture.output(type = "message", .with_async(shiny::testServer(app_server, {
    session$setInputs(file = .upload(fx, "ExamplePass.xlsx"))
    got$ref <- upload_ids$ref
    got$job_ref <- peek_state$job$ref
    expect_true(pump_until(session, function() !is.null(est_ready()), max_real_secs = 120))
    got$fp_kept <- upload_ids$fp
    session$setInputs(check = 1)
    expect_true(pump_until(session, function() run_finished(rv)), info = "the check did not finish")
    session$setInputs(recheck = 1)
    expect_true(pump_until(session, function() run_finished(rv)), info = "the re-check did not finish")
  })))
  expect_identical(n_main, 0L)                       # never in this process
  expect_identical(got$job_ref, got$ref)
  expect_match(got$ref, "^MDB-[0-9]{8}-[0-9]{6}-[0-9a-f]{4}$")
  expect_identical(got$fp_kept, want)
  peek <- grep("[mebr-peek]", got$err, fixed = TRUE, value = TRUE)
  runs <- grep("[mebr-run]", got$err, fixed = TRUE, value = TRUE)
  expect_length(peek, 1L)
  expect_length(runs, 2L)                            # the check and the re-check
  # One search for the reference finds the read and both runs, and the same
  # fingerprint is on each.
  both <- c(peek, runs)
  expect_true(all(grepl(paste0(" ref=", got$ref, " fp=", want, " "), both, fixed = TRUE)))
  expect_match(peek, " outcome=ok ", fixed = TRUE)
  # The same lines are in the log file, in the order they were written (the plots'
  # own line, [mebr-plot], is one of them, and carries the same reference and fingerprint).
  expect_identical(readLines(lf, warn = FALSE), grep("^\\[mebr-(peek|run|check|plot)\\] ", got$err, value = TRUE))
  plots <- grep("[mebr-plot]", got$err, fixed = TRUE, value = TRUE)
  expect_length(plots, 2L)
  expect_true(all(grepl(paste0(" ref=", got$ref, " fp=", want, " "), plots, fixed = TRUE)))
  # ... and none of them holds the file's name.
  expect_false(any(grepl("ExamplePass|xlsx", both)))
})

test_that("with the separate read off, this process makes the fingerprint once for the upload, and it is the same one", {
  skip_on_cran()
  for (p in c("bslib", "DT")) skip_if_not_installed(p)
  local_app_worker()
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  want <- .mdb_file_fingerprint(fx)
  real <- .mdb_file_fingerprint
  n_main <- 0L
  testthat::local_mocked_bindings(.mdb_file_fingerprint = function(paths) {
    n_main <<- n_main + 1L
    real(paths)
  })
  got <- new.env()
  got$err <- capture.output(type = "message", withr::with_options(list(mebr.app_async_peek = FALSE),
    shiny::testServer(app_server, {
      session$setInputs(file = .upload(fx, "ExamplePass.xlsx"))
      got$before <- n_main                           # nothing is hashed until a run needs it
      session$setInputs(check = 1)
      expect_true(pump_until(session, function() run_finished(rv)), info = "the check did not finish")
      session$setInputs(recheck = 1)
      expect_true(pump_until(session, function() run_finished(rv)), info = "the re-check did not finish")
    })))
  expect_identical(got$before, 0L)
  expect_identical(n_main, 1L)                       # once, for the check and the re-check
  runs <- grep("[mebr-run]", got$err, fixed = TRUE, value = TRUE)
  expect_length(runs, 2L)
  expect_true(all(grepl(paste0(" fp=", want, " "), runs, fixed = TRUE)))
  expect_length(unique(sub(".* ref=([^ ]+) .*", "\\1", runs)), 1L)
  # No read of its own in this mode, so no [mebr-peek] line.
  expect_length(grep("[mebr-peek]", got$err, fixed = TRUE), 0L)
})

test_that("the reference and fingerprint travel with the files that were checked, not with a newer file", {
  # "Keep current results": a newer file waits behind the checked one's results, and a
  # run (the build) continues from the checked files. Its lines are the checked file's.
  skip_on_cran()
  for (p in c("bslib", "DT", "openxlsx")) skip_if_not_installed(p)
  local_app_worker()
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  # The same workbook saved again: other bytes, so another fingerprint.
  other <- file.path(withr::local_tempdir(), "Another.xlsx")
  openxlsx::saveWorkbook(openxlsx::loadWorkbook(fx), other, overwrite = TRUE)
  expect_false(identical(.mdb_file_fingerprint(other), .mdb_file_fingerprint(fx)))
  got <- new.env()
  withr::with_options(list(mebr.app_async_peek = FALSE), shiny::testServer(app_server, {
    session$setInputs(file = .upload(fx, "ExamplePass.xlsx"))
    session$setInputs(check = 1)
    expect_true(pump_until(session, function() run_finished(rv)), info = "the check did not finish")
    got$first <- list(ref = rv$run_ref, fp = rv$run_fp)
    session$setInputs(file = .upload(other, "Another.xlsx"))      # the question about switching
    session$setInputs(cancel_new_file = 1)                         # "Keep current results"
    up <- upload_for_run()                                          # what a run would continue from
    got$run_from <- list(ref = up$ref, fp = up$fp)
    got$newer <- list(ref = upload_ref(), fp = upload_fp())
  }))
  expect_identical(got$run_from, got$first)
  expect_false(identical(got$newer$ref, got$first$ref))
  expect_false(identical(got$newer$fp, got$first$fp))
  expect_identical(got$newer$fp, .mdb_file_fingerprint(other))
})
