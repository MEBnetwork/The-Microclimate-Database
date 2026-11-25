# =============================================================================
# app_peek.R
#
# The quick look at each uploaded file (the "peek"): .app_peek_file reads a
# file's sheet names and column headers. This file moves that read out of the
# process that serves every visitor.
# readxl cannot read just a header: read_excel(n_max = 0) parses each whole
# sheet before it returns no rows. On a 19 to 49 MB workbook that took 5 to 7
# seconds and 2.2 to 4.2 GB of memory in the main Shiny process, which is one
# thread for all visitors. Every other page froze while the file was read (a
# second visitor's first page took 2 to 5 s), and two such uploads at once could
# use up the server's memory and end every session.
#
# So each upload is read in a short-lived process of its own, called the child
# below. It is started with callr::r_bg() when the upload arrives:
#
#   * It is not the session's worker (ensure_worker in app_server.R):
#     abandon_run() kills that worker on every new file, "Keep current results"
#     keeps an old worker that holds those results, and the worker may be busy
#     with a run of several minutes.
#   * There is one child per upload, which reads all of its files one after the
#     other, so its memory goes back to the system when it exits.
#   * At most `mebr.app_peek_max_concurrent` (2) children run at once in the
#     whole app. A further upload waits for a free place, with its "Reading your
#     file..." message showing.
#   * A child is killed after `mebr.app_peek_timeout_sec` (120) seconds. A read that fails, crashes or times out gives the file its degraded answer (.app_peek_degraded): "could not read which sheets" for a workbook or parquet file, "could not tell what this file is" for a single table. The upload panel already words both answers, so the submitter can still check the file.
#   * The child's TMPDIR is under the session's temp root, like the worker's
#     (app_temp.R), so the boot sweep can clean up what a killed child leaves.
# Once the header answer is out, the same child makes the size estimate that
# Check needs (capacity_estimate in app_server.R, which uses
# mdb_preflight_estimate). The estimate takes 3 to 13 s and 0.4 to 4 GB for a 3
# to 49 MB workbook. It used to run in the main process and still does when
# `mebr.app_async_peek` is FALSE.
# The header answer does not wait for the estimate. The child writes the headers
# to a file (`stage_file`) and goes on to the estimate, and the server publishes
# the headers from that file while the estimate is still being made. So one
# child gives an upload two answers: first the headers, as the "header" event,
# then the estimate, as the "done" event.
#   * The estimate gets the same inputs as it did in the main process: the same
#     files under the same names, and the main process's memory budget
#     (mebr.preflight_budget_gib, which the child does not inherit, so it is
#     passed on). It reads only the uploaded files and that budget, so no answer
#     on the upload panel can change it.
#   * The time limit applies to each stage: to the header read from the child's
#     start, and to the estimate from the moment the header answer is out. So a
#     child lives at most twice the limit and keeps its place in the pool until
#     it ends. An estimate that fails, crashes or runs over its limit leaves no
#     estimate (NULL), as a failing mdb_preflight_estimate did in the main
#     process: no warning dialog, and est_mem NA in the run log. When this child
#     is used, the main process never makes the estimate, not even after a
#     failure.
# Before the headers, the same child makes the fingerprint of the upload's files
# (.mdb_file_fingerprint in run_reference.R: the first 12 hex characters of a
# SHA-256 hash of the file bytes). Hashing a file means reading all of it, which
# must not happen in the process that serves every visitor.
# The child writes the fingerprint to `<stage_file>.fp` at once, so a read that
# then hangs or dies still leaves it for the [mebr-peek] line, and the server
# keeps it for the [mebr-check] and [mebr-run] lines of the upload's runs. With
# mebr.app_async_peek off, the main process makes it once, when the first run
# starts.
#
# The job logic is kept here, apart from the Shiny server, so it can be tested
# on its own. The server (app_server.R) starts a job when a file arrives, polls
# it on a timer, as it does for the worker, and publishes the headers to
# detected() and the estimate to the Check path.
#
# The option `mebr.app_async_peek` (default TRUE) turns all of this off: with
# FALSE the headers are read, and the size estimated, in the main process. The
# environment variable MEBR_APP_ASYNC_PEEK=0 does the same at launch.
# =============================================================================

# Seconds a stage may take before the child is killed, and how many children may
# run at once in the whole app. The options mebr.app_peek_timeout_sec and
# mebr.app_peek_max_concurrent override them (the tests do).
.APP_PEEK_TIMEOUT_SEC    <- 120
.APP_PEEK_MAX_CONCURRENT <- 2L

# Whether the read runs in its own process (the default) or in the main process.
#' @noRd
.app_async_peek_enabled <- function() isTRUE(getOption("mebr.app_async_peek", TRUE))

# The setting mdb_run_app() starts the app with: the environment variable
# MEBR_APP_ASYNC_PEEK when it is set (0, false, f, no, n or off turn the
# separate process off; anything else leaves it on), else the option, else TRUE.
# The variable is the way to turn it off on a running server without touching
# the command.
#' @noRd
.app_async_peek_setting <- function(env = Sys.getenv("MEBR_APP_ASYNC_PEEK", ""),
                                    opt = getOption("mebr.app_async_peek", TRUE)) {
  v <- tolower(trimws(env))
  if (!nzchar(v)) return(isTRUE(opt))
  !v %in% c("0", "false", "f", "no", "n", "off")
}

# A key that identifies an upload, so its read can be told apart from the read
# of another upload. It combines the file names, the paths where Shiny stored
# the files, and the file sizes.
#' @noRd
.app_peek_key <- function(f) {
  paste(f$name, f$datapath, f$size, sep = "\r", collapse = "\n")
}

# ---- loading the package in a child -----------------------------------------

# Loads mebr in a child R process: the installed package or, in development, the
# source at `dev_pkg` (the MEBR_DEV_PKG environment variable), so that edits
# take effect without a reinstall. In production `dev_pkg` is empty and the
# development branch does nothing. The same function serves the worker
# (launch_run in app_server.R) and the upload's header read below, so the two
# cannot drift apart.
#
# In development the worker would otherwise load a stale installed copy with
# library(), because load_all() only patches the app's main process.
#
# The source is loaded once per child, not once per call. The worker is
# persistent (it is reused across a check and its build, and across re-checks of
# one upload), and calling load_all() repeatedly in the same process accumulates
# state (it re-registers S4 and namespace hooks and resets cached handles). That
# was observed to leave the geolocation output of later runs corrupt (e.g., an
# empty Locations tab, or a country lookup that silently fails, so that a
# longitude that could be normalised stays flagged). A new upload starts a new
# worker (abandon_run closes the old one), so source edits are still picked up
# on the next dataset. The marker for "already loaded" lives in the child's
# globalenv, so it persists across calls within one child but not across a
# restart.
#
# This function runs in a child that has not loaded mebr yet, so it names only
# base functions, pkgload and mebr itself. Always get it through
# .app_child_loader().
#' @noRd
.app_load_mebr_in_child <- function(dev_pkg) {
  if (nzchar(dev_pkg) && requireNamespace("pkgload", quietly = TRUE)) {
    if (!isTRUE(mget(".mebr_dev_loaded", envir = globalenv(),
                     ifnotfound = list(FALSE))[[1]])) {
      tryCatch({
        pkgload::load_all(dev_pkg, quiet = TRUE, helpers = FALSE)
        assign(".mebr_dev_loaded", TRUE, envir = globalenv())
      }, error = function(e) base::library("mebr", character.only = TRUE))
    }
  } else {
    base::library("mebr", character.only = TRUE)
  }
  invisible(NULL)
}

# Returns that function with its environment reset to the global one, ready to
# be passed to a child as an argument. Otherwise the function would carry mebr's
# namespace with it, and the child would have to load the installed mebr just to
# read it, which is the stale copy that the load_all() call above exists to
# avoid.
#' @noRd
.app_child_loader <- function() {
  f <- .app_load_mebr_in_child
  environment(f) <- globalenv()
  f
}

# ---- the read itself (runs in the child) ------------------------------------

# Runs in the child. Reads every file of an upload and returns the answers, plus
# the peak memory the child reached, for the log line (Linux only; NA
# elsewhere). `load_mebr` is .app_child_loader().
#
# With `estimate` (what the app uses), the size estimate of each file follows
# the header read. The headers are first written to `stage_file`, under a
# temporary name and then renamed, so that the server never reads a half-written
# file. Then the estimate is made, one file after the other, against the memory
# budget `budget_gib`. A file whose estimate fails has none (NULL) and the
# others keep theirs. A header read that failed does not stop the estimate: the
# stage file then holds no headers, which the server takes as a failed read. The
# returned result carries the headers again (for a server that finds the process
# already gone) and the estimates.
#
# Like the worker's function, it has to be self-contained: callr sets its
# environment to the global one, so it can name only base functions, `::` and
# the loader.
#' @noRd
.app_peek_child <- function(fnames, paths, dev_pkg, load_mebr,
                            estimate = FALSE, stage_file = NULL, budget_gib = 32) {
  load_mebr(dev_pkg)
  hwm <- function() {
    h <- tryCatch({
      st <- readLines("/proc/self/status")
      as.numeric(gsub("[^0-9]", "", grep("^VmHWM:", st, value = TRUE))) * 1024
    }, error = function(e) NA_real_, warning = function(w) NA_real_)
    if (length(h) == 1L) h else NA_real_
  }
  # The fingerprint of the files (run_reference.R), first: it is a read of the
  # bytes that takes a fraction of a second even for the largest upload, and it
  # is put down at once in a file of its own (`<stage_file>.fp`), so a header read
  # that then hangs or dies still leaves the fingerprint for the log line. NA
  # when a file cannot be read.
  fp <- tryCatch(utils::getFromNamespace(".mdb_file_fingerprint", "mebr")(paths),
                 error = function(e) NA_character_)
  if (!is.null(stage_file)) {
    part <- paste0(stage_file, ".fp.part")
    tryCatch({ writeLines(if (is.na(fp)) "" else fp, part)
               file.rename(part, paste0(stage_file, ".fp")) },
             error = function(e) NULL, warning = function(w) NULL)
  }
  peek <- utils::getFromNamespace(".app_peek_file", "mebr")
  read_all <- function() lapply(seq_along(paths), function(i) peek(fnames[i], paths[i]))
  if (!isTRUE(estimate)) return(list(peeks = read_all(), peak_bytes = hwm(), fp = fp))
  first <- list(peeks = tryCatch(read_all(), error = function(e) NULL), peak_bytes = hwm(),
                fp = fp)
  if (!is.null(stage_file)) {
    part <- paste0(stage_file, ".part")
    tryCatch({ saveRDS(first, part); file.rename(part, stage_file) },
             error = function(e) NULL, warning = function(w) NULL)
  }
  # The headers' memory goes back before the estimate asks for its own.
  invisible(gc())
  size_up <- utils::getFromNamespace("mdb_preflight_estimate", "mebr")
  est <- lapply(seq_along(paths), function(i)
    tryCatch(size_up(paths[i], budget_gib = budget_gib, name = fnames[i]),
             error = function(e) NULL))
  c(first, list(est = est, est_peak_bytes = hwm()))
}

# The answer given for a file that could not be read, in the same form as the
# answer of .app_peek_file. For a workbook or a parquet file it is the answer
# .app_peek_file itself gives when the sheets cannot be listed (multi-sheet,
# `missing` NA), which the upload panel words as "We could not read which sheets
# this file holds. You can still check it, ...". For a single table it is a file
# of no known role, worded as "We could not tell what this file is. ...". No new
# text is needed.
#' @noRd
.app_peek_degraded <- function(name) {
  ext <- tolower(tools::file_ext(name))
  workbook <- ext %in% c("xlsx", "ods", "parquet")
  list(ext = ext, cols = character(0), multi = workbook, complete = FALSE,
       missing = if (workbook) NA_character_ else character(0),
       sheets = NULL, roles_inside = character(0), besides_ts = character(0),
       sheet_cols = list(), empty_optional = character(0))
}

# ---- the jobs and the places for them ---------------------------------------

# The reads running now in the whole app (every session shares this process), as
# a list of processes named by job id. When all places are taken, a further read
# waits for one to free up. `n` counts the jobs made so far and gives each job
# its id.
#' @noRd
.app_peek_pool <- new.env(parent = emptyenv())
.app_peek_pool$procs <- list()
.app_peek_pool$n <- 0L

# The processes still running; a finished or killed one gives its place up.
#' @noRd
.app_peek_pool_live <- function() {
  p <- .app_peek_pool$procs
  if (!length(p)) return(p)
  alive <- vapply(p, function(x) isTRUE(tryCatch(x$is_alive(), error = function(e) FALSE)),
                  logical(1))
  .app_peek_pool$procs <- p[alive]
  .app_peek_pool$procs
}

#' @noRd
.app_peek_slot_free <- function() {
  length(.app_peek_pool_live()) <
    getOption("mebr.app_peek_max_concurrent", .APP_PEEK_MAX_CONCURRENT)
}

# Makes the job for one upload's read. A job is an environment (so it can be
# changed in place) whose state is "queued" while it waits for a free place,
# then "running", "failed" or "done". The server keeps the job of the upload on
# screen. `tmp_root` is the session's folder for it; the child's TMPDIR is a
# folder of its own below that.
#
# With `estimate`, the job also sizes the files once their headers are read,
# against `budget_gib` (the server passes it the main process's
# mebr.preflight_budget_gib, which a child does not inherit). `head_sent` and
# `stage_at` follow the first answer: whether the headers have been handed to
# the server, and when (the estimate's time limit starts then). `ref` is the
# upload's reference (run_reference.R), which the log line carries.
#' @noRd
.app_peek_job_new <- function(f, tmp_root, estimate = FALSE, budget_gib = 32, ref = NULL) {
  .app_peek_pool$n <- .app_peek_pool$n + 1L
  job <- new.env(parent = emptyenv())
  job$id      <- sprintf("peek%d", .app_peek_pool$n)
  # The upload's reference (run_reference.R), made by the server when the file
  # arrived, for the log line; and the fingerprint of the files once the child has
  # made it (it puts it down in `<stage_file>.fp` first thing).
  job$ref     <- ref
  job$fp      <- NULL
  job$key     <- .app_peek_key(f)
  job$fnames  <- as.character(f$name)
  job$paths   <- as.character(f$datapath)
  job$bytes   <- sum(as.numeric(f$size), na.rm = TRUE)
  job$tmp     <- file.path(tmp_root, job$id)
  job$estimate   <- isTRUE(estimate)
  job$budget_gib <- budget_gib
  job$stage_file <- file.path(job$tmp, "headers.rds")
  job$head_sent  <- FALSE
  job$head       <- NULL
  job$stage_at   <- NULL
  job$state   <- "queued"
  job$proc    <- NULL
  job$started <- NULL
  job
}

# Start the job's process if a place is free. TRUE when it has started (or could
# not: state "failed"), FALSE while it still waits. The clock of the time limit
# starts here, not when the job was made.
#' @noRd
.app_peek_job_start <- function(job, dev_pkg = Sys.getenv("MEBR_DEV_PKG"),
                                fn = .app_peek_child) {
  if (!.app_peek_slot_free()) return(FALSE)
  args <- list(fnames = job$fnames, paths = job$paths, dev_pkg = dev_pkg,
               load_mebr = .app_child_loader())
  if (isTRUE(job$estimate))
    args <- c(args, list(estimate = TRUE, stage_file = job$stage_file,
                         budget_gib = job$budget_gib))
  # suppressMessages: R6 says "Superclass process has cloneable=FALSE ..." each
  # time callr makes a process object, which would put a line in the container
  # log for every upload.
  proc <- tryCatch(
    suppressMessages(callr::r_bg(
      func = fn,
      args = args,
      env = .mebr_child_env(job$tmp),
      stdout = NULL, stderr = NULL)),
    error = function(e) NULL)
  job$started <- Sys.time()
  if (is.null(proc)) {
    job$state <- "failed"
  } else {
    job$proc  <- proc
    job$state <- "running"
    .app_peek_pool$procs[[job$id]] <- proc
  }
  TRUE
}

# Stops a job for good. It kills the process if it is still running. It removes
# callr's files for it from this process's temp folder, namely the saved call,
# which names the upload's files. callr removes them itself only when a result
# is read or the object is garbage collected. It also gives the job's place back
# and deletes the child's TMPDIR. Safe on NULL and on a job already disposed of.
#' @noRd
.app_peek_job_dispose <- function(job) {
  if (is.null(job)) return(invisible(NULL))
  proc <- job$proc
  if (!is.null(proc)) {
    if (isTRUE(tryCatch(proc$is_alive(), error = function(e) FALSE)))
      try(proc$kill(), silent = TRUE)
    try(proc$finalize(), silent = TRUE)
  }
  .app_peek_pool$procs[[job$id]] <- NULL
  try(unlink(job$tmp, recursive = TRUE, force = TRUE), silent = TRUE)
  job$proc  <- NULL
  job$state <- "done"
  invisible(NULL)
}

# TRUE when what a child handed back is one answer per file, each with the
# fields the upload panel reads.
#' @noRd
.app_peek_result_ok <- function(res, n) {
  is.list(res) && is.list(res$peeks) && length(res$peeks) == n &&
    all(vapply(res$peeks, function(p) is.list(p) && is.logical(p$multi) &&
                 !is.null(p$missing), logical(1)))
}

# TRUE when what a child handed back as its estimates is one per file, each NULL
# (that file's estimate failed) or an estimate with its decision, and at least one
# is a real estimate.
#' @noRd
.app_peek_est_ok <- function(est, n) {
  is.list(est) && length(est) == n &&
    all(vapply(est, function(e) is.null(e) || (is.list(e) && !is.null(e$decision)),
               logical(1))) &&
    any(!vapply(est, is.null, logical(1)))
}

# The fingerprint of the job's files (run_reference.R), once the child has made
# it: from the file it puts down before anything else, else from the result it
# handed back. NA until then, and when the files could not be read. Read before
# the job is disposed of, which deletes the file.
#' @noRd
.app_peek_job_fp <- function(job, res = NULL) {
  if (!.mdb_is_fingerprint(job$fp)) {
    v <- tryCatch(readLines(paste0(job$stage_file, ".fp"), n = 1L, warn = FALSE),
                  error = function(e) NA_character_, warning = function(w) NA_character_)
    v <- if (length(v) == 1L) v else NA_character_
    job$fp <- if (.mdb_is_fingerprint(v)) v
              else if (is.list(res) && .mdb_is_fingerprint(res$fp)) res$fp
              else NULL
  }
  if (.mdb_is_fingerprint(job$fp)) job$fp else NA_character_
}

# One step of a job: it starts the job when a place is free, then checks whether
# the job has anything new. It returns NULL while the job is waiting, or running
# with nothing new. Otherwise it returns an event:
#   list(event = "header" | "done", outcome = "ok" | "timeout" | "error", peeks,
#        secs, peak_bytes, bytes, n, head_sent,
#        est_outcome = "ok" | "error" | "timeout" | "off", est, est_secs, est_peak_bytes,
#        ref (the upload's reference), fp (the files' fingerprint, NA when not made))
# A job without an estimate has a single event, "done", which holds the whole
# answer, and the job is then disposed of.
# A job with an estimate gives a "header" event as soon as the child has written
# the headers. The outcome, peeks, secs and peak_bytes fields of that event are
# the headers answer, and the job goes on. When the child has ended or been
# stopped, the job gives a "done" event. That event repeats the same four
# fields, and `head_sent` says whether the headers were already given. Its `est`
# holds the estimate of each file (NULL for a file whose estimate failed), or is
# NULL altogether when no file has one.
# A read that timed out, crashed or returned unusable output gives every file
# its degraded answer (.app_peek_degraded), so the caller always has something
# to show.
#' @noRd
.app_peek_job_step <- function(job, timeout_sec = getOption("mebr.app_peek_timeout_sec",
                                                            .APP_PEEK_TIMEOUT_SEC),
                               dev_pkg = Sys.getenv("MEBR_DEV_PKG"),
                               fn = .app_peek_child) {
  if (identical(job$state, "queued") && !.app_peek_job_start(job, dev_pkg, fn)) return(NULL)
  n <- length(job$fnames)
  since <- function(t) if (is.null(t)) NA_real_
                       else as.numeric(difftime(Sys.time(), t, units = "secs"))
  secs <- if (is.null(job$started)) 0 else since(job$started)
  degraded <- function(outcome)
    list(outcome = outcome, peeks = lapply(job$fnames, .app_peek_degraded),
         secs = secs, peak_bytes = NA_real_)
  event <- function(name, head, est_outcome = "off", est = NULL,
                    est_secs = NA_real_, est_peak = NA_real_, res = NULL)
    list(event = name, outcome = head$outcome, peeks = head$peeks, secs = head$secs,
         peak_bytes = head$peak_bytes, bytes = job$bytes, n = n,
         head_sent = isTRUE(job$head_sent),
         est_outcome = if (isTRUE(job$estimate)) est_outcome else "off",
         est = est, est_secs = est_secs, est_peak_bytes = est_peak,
         ref = job$ref, fp = .app_peek_job_fp(job, res))
  finish <- function(head, ...) {
    out <- event("done", head, ...)
    .app_peek_job_dispose(job)
    out
  }
  if (identical(job$state, "failed")) return(finish(degraded("error"), "error"))

  # The headers, as soon as the child has put them down: the job goes on to the
  # estimate, the caller publishes the headers now.
  if (isTRUE(job$estimate) && !job$head_sent && file.exists(job$stage_file)) {
    stage <- tryCatch(readRDS(job$stage_file), error = function(e) NULL)
    job$head <- if (.app_peek_result_ok(stage, n))
      list(outcome = "ok", peeks = stage$peeks, secs = secs, peak_bytes = stage$peak_bytes)
    else degraded("error")
    job$head_sent <- TRUE
    job$stage_at  <- Sys.time()
    return(event("header", job$head))
  }

  proc <- job$proc
  if (isTRUE(tryCatch(proc$is_alive(), error = function(e) FALSE))) {
    # Each stage has the whole limit: the header read from the child's start, the
    # estimate from the moment its headers were given out.
    if (isTRUE(job$head_sent)) {
      est_secs <- since(job$stage_at)
      if (est_secs <= timeout_sec) return(NULL)
      return(finish(job$head, "timeout", est_secs = est_secs))
    }
    if (secs <= timeout_sec) return(NULL)
    return(finish(degraded("timeout"), "timeout"))
  }
  res <- tryCatch(proc$get_result(), error = function(e) NULL)
  head <- if (isTRUE(job$head_sent)) job$head
          else if (.app_peek_result_ok(res, n))
            list(outcome = "ok", peeks = res$peeks, secs = secs, peak_bytes = res$peak_bytes)
          else degraded("error")
  est_ok <- isTRUE(job$estimate) && .app_peek_est_ok(res$est, n)
  est_peak <- if (est_ok && length(res$est_peak_bytes) == 1L) as.numeric(res$est_peak_bytes)
              else NA_real_
  finish(head, if (est_ok) "ok" else "error", est = if (est_ok) res$est,
         est_secs = since(job$stage_at), est_peak = est_peak, res = res)
}

# The size estimate Check goes by (what capacity_estimate made in the main
# process): the worst decision over the files, worked out from the per-file
# estimates the child made. They were made against `made_with`, the memory
# budget the main process had when the upload arrived. If the option has changed
# since (it is set at launch, so only a test changes it), each decision is
# judged again against the current budget, using the numbers the child found.
# This is arithmetic and reads no file. Never an error: an unusable result
# counts as no estimate, as when mdb_preflight_estimate failed.
#' @noRd
.app_peek_capacity <- function(est, made_with,
                               budget_gib = getOption("mebr.preflight_budget_gib", 32)) {
  tryCatch({
    if (!identical(as.numeric(made_with), as.numeric(budget_gib)))
      est <- lapply(est, function(e) {
        if (is.null(e)) return(NULL)
        e$decision   <- .preflight_decision(e$ts_rows, e$est_peak_gib, e$beyond_measured,
                                            budget_gib)
        e$budget_gib <- budget_gib
        e
      })
    .app_capacity_worst(est)
  }, error = function(e) NULL)
}

# Builds the [mebr-peek] line for the container log, one per read, in the style
# of the run lines (.app_log_run): key=value fields with no file name, only
# counts and sizes. A read that failed or timed out is seen by the submitter
# only as "could not read which sheets" (a workbook or parquet file) or "could
# not tell what this file is" (a single table). This line leaves a trace of it
# for whoever runs the server. It also lets the memory a read used be compared
# with the file's size. `ref=` is the upload's reference and `fp=` the
# fingerprint of its files (run_reference.R). The [mebr-check] and [mebr-run]
# lines of that upload's checks and builds carry the same two.
#' @noRd
.app_peek_log_line <- function(out, version = as.character(utils::packageVersion("mebr")),
                               time = Sys.time()) {
  gb <- function(x) if (length(x) != 1L || is.na(x)) "NA" else sprintf("%.1fGB", x / 1024^3)
  # The size estimate part: how the estimate ended and how long it took after
  # the headers. The peak memory logged below is the larger of the child's peaks
  # at the end of the header read and at the end of the estimate. Each peak is
  # the process's high-water mark at that moment.
  est <- if (!is.null(out$est_outcome) && !identical(out$est_outcome, "off"))
    paste0(" est=", out$est_outcome,
           " est_secs=", if (is.na(out$est_secs)) "NA" else sprintf("%.1f", out$est_secs))
  peak <- suppressWarnings(max(c(out$peak_bytes, out$est_peak_bytes), na.rm = TRUE))
  paste0("[mebr-peek]",
         " time=", format(time, "%Y-%m-%dT%H:%M:%S%z"),
         " ref=", .mdb_log_ref_token(out$ref),
         " fp=", .mdb_log_fp_token(out$fp),
         " outcome=", out$outcome,
         " files=", out$n,
         " size=", sprintf("%.1fMB", out$bytes / 1024^2),
         " secs=", sprintf("%.1f", out$secs),
         est,
         " child_peak_mem=", gb(if (is.finite(peak)) peak else NA_real_),
         " version=", version)
}

#' @noRd
.app_log_peek <- function(out) {
  line <- tryCatch(.app_peek_log_line(out), error = function(e) NULL)
  if (!is.null(line)) .app_log_write(line)
  invisible(line)
}
