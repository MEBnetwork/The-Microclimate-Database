# Temp-directory hardening for the app (app_temp.R). The app's in-process cleanup
# cannot run under a SIGKILL (OOM killer, docker kill), so a killed worker or
# container leaks its scratch and it accumulates until the disk fills. The fix is
# a single known temp root the worker writes under too, plus a boot-time sweep -
# the only reclamation that survives a SIGKILL. These tests pin that behaviour.

test_that(".mebr_temp_root resolves option, then env, then a default under temp", {
  old <- options(mebr.temp_root = NULL); on.exit(options(old), add = TRUE)
  Sys.unsetenv("MEBR_TEMP_ROOT")
  # Default: <system temp base>/mebr
  expect_identical(.mebr_temp_root(), file.path(dirname(tempdir()), "mebr"))
  # Env var wins over the default.
  Sys.setenv(MEBR_TEMP_ROOT = "/data/mebr-tmp"); on.exit(Sys.unsetenv("MEBR_TEMP_ROOT"), add = TRUE)
  expect_identical(.mebr_temp_root(), "/data/mebr-tmp")
  # Option wins over the env var.
  options(mebr.temp_root = "/opt/mebr")
  expect_identical(.mebr_temp_root(), "/opt/mebr")
})

test_that(".mebr_session_dir makes a mebr_app_ dir under the root", {
  root <- tempfile("root_"); on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)
  d <- .mebr_session_dir(root)
  expect_true(dir.exists(d))
  expect_true(startsWith(normalizePath(d, "/"), normalizePath(root, "/")))
  expect_match(basename(d), "^mebr_app_")
  # A second call is a distinct dir (per-session isolation).
  expect_false(identical(d, .mebr_session_dir(root)))
})

test_that(".mebr_worker_options steers the worker tempdir and keeps callr defaults", {
  skip_if_not_installed("callr")
  root <- tempfile("root_"); on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)
  wtmp <- file.path(root, "worker")
  o <- .mebr_worker_options(wtmp)
  expect_true(dir.exists(wtmp))                       # created up front, so R will accept it
  expect_identical(unname(o$env[c("TMPDIR", "TMP", "TEMP")]), rep(wtmp, 3))
  expect_true("TERM" %in% names(o$env))               # callr's own defaults preserved
  expect_equal(sum(names(o$env) == "TMPDIR"), 1L)     # no duplicate override
})

test_that(".mebr_temp_sweep reaps stale entries but spares recent ones", {
  root <- tempfile("root_"); dir.create(root)
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)
  stale <- file.path(root, "mebr_app_stale"); dir.create(stale)
  writeLines("x", file.path(stale, "big.bin"))
  fresh <- file.path(root, "mebr_app_fresh"); dir.create(fresh)
  Sys.setFileTime(stale, Sys.time() - 3 * 3600)       # 3h old

  reaped <- .mebr_temp_sweep(root, min_age_min = 60)
  expect_false(dir.exists(stale))                     # older than the guard -> reaped
  expect_true(dir.exists(fresh))                      # within the guard -> spared
  expect_true(any(grepl("mebr_app_stale", reaped)))

  # Aggressive mode (0 min) reaps everything; a missing root is a harmless no-op.
  .mebr_temp_sweep(root, min_age_min = 0)
  expect_false(dir.exists(fresh))
  expect_identical(.mebr_temp_sweep(file.path(root, "does-not-exist")), character(0))
})

test_that("a SIGKILLed worker leaks scratch that the boot sweep reclaims", {
  # The whole point of the fix: cleanup that runs at DEATH cannot fire under a
  # kill, so we prove (a) the worker's scratch lands under the app-known worker
  # dir, (b) it survives the kill, and (c) the next-start sweep clears it.
  skip_on_cran()
  skip_if_not_installed("callr")
  root <- tempfile("root_"); dir.create(root)
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)
  sess <- file.path(root, "mebr_app_live"); dir.create(sess)
  wtmp <- file.path(sess, "worker")

  rs <- callr::r_session$new(.mebr_worker_options(wtmp))
  # Mimic the pipeline's export scratch (export_bexis's bexis_* dir).
  scratch <- rs$run(function() {
    d <- tempfile("bexis_"); dir.create(d)
    writeLines("x", file.path(d, "unencrypted.rds")); d
  })
  expect_true(startsWith(normalizePath(scratch, "/"), normalizePath(wtmp, "/")))

  rs$kill()                                           # SIGKILL: no in-process cleanup runs
  expect_false(rs$is_alive())
  expect_true(dir.exists(scratch))                    # leaked - nothing cleaned it

  .mebr_temp_sweep(root, min_age_min = 0)             # boot sweep at the next start
  expect_false(dir.exists(sess))
  expect_false(dir.exists(scratch))
})


# =============================================================================
# CONCURRENCY + CRASH RECOVERY
# =============================================================================
# Three concurrent users are three browser sessions, so three app_server() calls
# in ONE process, each with its own session dir, its own worker scratch and its
# own callr worker. Nothing is shared but the parent directory. These model that
# with real workers and prove the property that matters on a shared box: one
# user's crash, or a kill of the whole process, must never touch another user's
# data.
#
# Cleanup that runs at death cannot fire under a kill, which is the whole reason
# the boot sweep exists.

# Three sessions, three live workers, each holding a scratch dir with a file in
# it. Returns the paths so a test can assert on them, and registers cleanup.
.conc_sessions <- function(root, n = 3L, env = parent.frame()) {
  out <- lapply(seq_len(n), function(i) {
    sess <- file.path(root, sprintf("mebr_app_s%d", i))
    dir.create(sess, recursive = TRUE, showWarnings = FALSE)
    wtmp <- file.path(sess, "worker")
    rs <- callr::r_session$new(.mebr_worker_options(wtmp))
    scratch <- rs$run(function(tag) {
      d <- tempfile("bexis_"); dir.create(d)
      writeLines(tag, file.path(d, "unencrypted.rds")); d
    }, args = list(sprintf("session-%d", i)))
    # A run output dir alongside the worker scratch, as launch_run() creates.
    run <- file.path(sess, "run_1", "out")
    dir.create(run, recursive = TRUE, showWarnings = FALSE)
    writeLines(sprintf("session-%d", i), file.path(run, "_FLAGS.csv"))
    list(i = i, sess = sess, wtmp = wtmp, rs = rs, scratch = scratch, run = run)
  })
  withr::defer(for (s in out) try(if (s$rs$is_alive()) s$rs$kill(), silent = TRUE),
               envir = env)
  out
}

# What reap_dead_run() does for one session: its run output and worker scratch.
.conc_reap <- function(s) {
  unlink(dirname(s$run), recursive = TRUE, force = TRUE)
  unlink(s$wtmp, recursive = TRUE, force = TRUE)
}


test_that("three concurrent sessions keep their temp entirely separate", {
  skip_on_cran(); skip_if_not_installed("callr")
  root <- tempfile("root_"); dir.create(root)
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)
  ss <- .conc_sessions(root)

  # Each worker's scratch is under ITS OWN session dir, and the three are
  # distinct paths: nothing is shared but the root.
  for (s in ss)
    expect_true(startsWith(normalizePath(s$scratch, "/"),
                           normalizePath(s$wtmp, "/")), info = s$i)
  expect_length(unique(vapply(ss, function(s) s$sess, character(1))), 3L)
  expect_length(unique(vapply(ss, function(s) s$scratch, character(1))), 3L)
  # ... and each holds its own data, not a neighbour's.
  for (s in ss)
    expect_identical(readLines(file.path(s$run, "_FLAGS.csv")),
                     sprintf("session-%d", s$i))
})

test_that("killing one worker reaps only that user, whichever user it is", {
  # Run the same scenario for worker 1, then 2, then 3: the reap must be
  # per-session, not "clear the root".
  skip_on_cran(); skip_if_not_installed("callr")
  for (victim in 1:3) {
    root <- tempfile("root_"); dir.create(root)
    ss <- .conc_sessions(root)
    others <- setdiff(1:3, victim)

    ss[[victim]]$rs$kill()
    expect_false(ss[[victim]]$rs$is_alive(), info = victim)
    # A kill runs no cleanup, so the scratch leaks and the survivors are untouched.
    expect_true(dir.exists(ss[[victim]]$scratch), info = victim)
    for (j in others) {
      expect_true(ss[[j]]$rs$is_alive(), info = sprintf("%d survives %d", j, victim))
      expect_true(dir.exists(ss[[j]]$scratch))
      expect_identical(readLines(file.path(ss[[j]]$run, "_FLAGS.csv")),
                       sprintf("session-%d", j))
    }

    .conc_reap(ss[[victim]])
    expect_false(dir.exists(ss[[victim]]$scratch), info = victim)
    expect_false(dir.exists(ss[[victim]]$run), info = victim)
    for (j in others) {
      expect_true(dir.exists(ss[[j]]$scratch),
                  info = sprintf("%d intact after reaping %d", j, victim))
      expect_true(dir.exists(ss[[j]]$run))
    }
    unlink(root, recursive = TRUE, force = TRUE)
  }
})

test_that("two users can crash without disturbing the third", {
  skip_on_cran(); skip_if_not_installed("callr")
  root <- tempfile("root_"); dir.create(root)
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)
  ss <- .conc_sessions(root)

  for (v in c(1L, 2L)) {
    ss[[v]]$rs$kill()
    .conc_reap(ss[[v]])
    expect_false(dir.exists(ss[[v]]$scratch), info = v)
  }
  # The third is still running and still has everything.
  expect_true(ss[[3]]$rs$is_alive())
  expect_true(dir.exists(ss[[3]]$scratch))
  expect_identical(readLines(file.path(ss[[3]]$run, "_FLAGS.csv")), "session-3")
  # And it can still work: the worker is responsive, not wedged by its neighbours.
  expect_identical(ss[[3]]$rs$run(function() 6 * 7), 42)
})

test_that("killing the whole process leaves every tree for the next boot sweep", {
  # A container SIGKILL: nothing in-process runs, so no reap fires for ANY
  # session. Every tree must survive, and the next start must reclaim them all.
  skip_on_cran(); skip_if_not_installed("callr")
  root <- tempfile("root_"); dir.create(root)
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)
  ss <- .conc_sessions(root)
  for (s in ss) s$rs$kill()                 # the process died; no cleanup ran

  for (s in ss) {
    expect_true(dir.exists(s$scratch), info = s$i)
    expect_true(dir.exists(s$run), info = s$i)
  }
  reaped <- .mebr_temp_sweep(root, min_age_min = 0)
  expect_length(reaped, 3L)
  for (s in ss) expect_false(dir.exists(s$sess), info = s$i)
  expect_length(list.files(root, all.files = TRUE, no.. = TRUE), 0L)
})

test_that("a boot sweep spares another process's in-flight sessions", {
  # The age guard is what makes the sweep safe when two app processes share a
  # root: a second process starting up must not reap the first one's live runs.
  skip_on_cran()
  root <- tempfile("root_"); dir.create(root)
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)
  live  <- file.path(root, "mebr_app_live");  dir.create(live)
  stale <- file.path(root, "mebr_app_stale"); dir.create(stale)
  Sys.setFileTime(stale, Sys.time() - 3 * 60 * 60)   # three hours old

  reaped <- .mebr_temp_sweep(root, min_age_min = 60)
  expect_true(dir.exists(live))                       # still in flight elsewhere
  expect_false(dir.exists(stale))
  expect_identical(basename(reaped), "mebr_app_stale")
})


test_that("the isolation comes from the worker options, not from luck", {
  # A negative control, so the assertions above cannot pass for the wrong
  # reason. A plain callr worker puts its scratch in a sibling Rtmp dir that the
  # app never learns about and the boot sweep cannot reach, which is the leak
  # .mebr_worker_options() prevents. Without the options the scratch lands in
  # <temp>/Rtmp<random>, outside the root entirely.
  skip_on_cran(); skip_if_not_installed("callr")
  root <- tempfile("root_"); dir.create(root)
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)
  sess <- file.path(root, "mebr_app_x"); dir.create(sess)
  wtmp <- file.path(sess, "worker"); dir.create(wtmp)

  steered <- callr::r_session$new(.mebr_worker_options(wtmp))
  on.exit(try(if (steered$is_alive()) steered$kill(), silent = TRUE), add = TRUE)
  a <- steered$run(function() { d <- tempfile("bexis_"); dir.create(d); d })
  expect_true(startsWith(normalizePath(a, "/"), normalizePath(wtmp, "/")))

  plain <- callr::r_session$new()
  on.exit(try(if (plain$is_alive()) plain$kill(), silent = TRUE), add = TRUE)
  b <- plain$run(function() { d <- tempfile("bexis_"); dir.create(d); d })
  expect_false(startsWith(normalizePath(b, "/"), normalizePath(wtmp, "/")))
  expect_false(startsWith(normalizePath(b, "/"), normalizePath(root, "/")))
  # ... so a sweep of the root would leave it behind, which is the leak.
  .mebr_temp_sweep(root, min_age_min = 0)
  expect_true(dir.exists(b))
})


# =============================================================================
# THE FOOTER'S PROMISE ON THE CRASH PATH
# =============================================================================
# The footer tells a submitter their files are deleted when they close the page.
# Besides the session folder (out_dir), callr keeps per-call files in the APP
# process's own temp folder: the saved call, whose arguments name the
# submission, and the worker's captured output. callr deletes them only when a
# result is read or the session object is garbage collected, so closing a busy
# worker (cancel, the watchdog, a new file, the page closing mid-run) leaves
# them behind, outside anything the session end or the boot sweep cleans.
# .app_worker_dispose() in app_temp.R deletes them on those paths, and the tests
# below check that.

# callr's per-call files in this process's temp folder.
.callr_files <- function() list.files(tempdir(), "^callr-(fun|rs-)")

test_that("the footer claims only what the session end delivers", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  page <- paste(as.character(app_ui()), collapse = " ")
  expect_match(page, paste("Your files stay on our server only while you use this",
                           "page and are deleted when you close it."), fixed = TRUE)
  # This prevents the footer from saying the files are never stored, which is
  # not true: they are on the server for as long as the page is open. No place
  # is named either, since the app can be hosted anywhere.
  expect_false(grepl("never stored|R Shiny", page))
})

test_that("a worker stopped mid-run leaves no callr files once disposed", {
  skip_on_cran(); skip_if_not_installed("callr")
  root <- withr::local_tempdir()
  busy <- function(id) { cat("checking", id, "\n"); Sys.sleep(60) }

  # Closed while busy, as cancel, the watchdog and the session end do, then
  # disposed.
  before <- .callr_files()
  rs <- callr::r_session$new(.mebr_worker_options(file.path(root, "w1")))
  rs$call(busy, args = list(id = "Jane_Doe_Placename"))
  Sys.sleep(1)
  mine <- setdiff(.callr_files(), before)
  saved <- file.path(tempdir(), grep("^callr-fun-", mine, value = TRUE))
  expect_length(saved, 1L)
  expect_identical(readRDS(saved)[[2]]$id, "Jane_Doe_Placename")   # names the submission
  rs$close()
  expect_true(all(file.exists(file.path(tempdir(), mine))))     # closing alone leaves them
  .app_worker_dispose(rs)
  expect_false(any(file.exists(file.path(tempdir(), mine))))

  # Killed outright, as an out-of-memory kill does, and never read.
  before <- .callr_files()
  rs2 <- callr::r_session$new(.mebr_worker_options(file.path(root, "w2")))
  rs2$call(busy, args = list(id = "Jane_Doe_Placename"))
  Sys.sleep(1)
  mine2 <- setdiff(.callr_files(), before)
  expect_gt(length(mine2), 0L)
  rs2$kill()
  .app_worker_dispose(rs2)
  expect_false(any(file.exists(file.path(tempdir(), mine2))))

  expect_null(.app_worker_dispose(NULL))
})

test_that("closing the page mid-run deletes the session's files", {
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr")) skip_if_not_installed(p)
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  local_app_worker()
  before <- .callr_files()
  got <- new.env()
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(
      name = "ExamplePass.xlsx", size = file.size(fx), type = "",
      datapath = fx, stringsAsFactors = FALSE))
    session$setInputs(check = 1)
    got$running <- isTRUE(rv$proc)
    got$out_dir <- out_dir
    got$during <- setdiff(.callr_files(), before)
    session$close()                       # the tab closes while the check runs
  })
  expect_true(got$running)
  expect_gt(length(got$during), 0L)
  expect_false(dir.exists(got$out_dir))
  expect_identical(setdiff(.callr_files(), before), character(0))
})

test_that("a crashed worker's files are deleted when the page closes", {
  # The path the footer has to hold on: the worker is killed mid-run (as the
  # out-of-memory killer does), the app reports it, and the page is closed.
  skip_on_cran()
  for (p in c("shiny", "bslib", "DT", "callr", "ps")) skip_if_not_installed(p)
  fx <- testthat::test_path("fixtures", "ExamplePass.xlsx")
  skip_if_not(file.exists(fx))
  local_app_worker()
  before <- .callr_files()
  got <- new.env()
  shiny::testServer(app_server, {
    session$setInputs(file = data.frame(
      name = "ExamplePass.xlsx", size = file.size(fx), type = "",
      datapath = fx, stringsAsFactors = FALSE))
    session$setInputs(check = 1)
    got$out_dir <- out_dir
    # The worker is this process's only child R session.
    kids <- ps::ps_children(ps::ps_handle())
    for (k in kids) try(ps::ps_kill(k), silent = TRUE)
    got$killed <- length(kids)
    expect_true(pump_until(session, function() !is.null(rv$error_id),
                           max_real_secs = 60))
    got$died <- rv$error_died
    session$close()
  })
  expect_gt(got$killed, 0L)
  expect_true(got$died)
  expect_false(dir.exists(got$out_dir))
  expect_identical(setdiff(.callr_files(), before), character(0))
})
