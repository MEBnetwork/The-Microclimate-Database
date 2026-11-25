# =============================================================================
# app_temp.R
#
# Temp-directory management for the Shiny app, hardened for a server deploy.
#
# The app and its validation worker write scratch files and per-run output under
# the system temp dir. All of the app's own cleanup (session$onSessionEnded, the
# worker close, the pipeline's on.exit unlink calls) runs inside the app and
# worker processes themselves, so none of it can run when a process is killed
# with SIGKILL. That is the signal the Linux OOM killer and `docker kill` (or
# the end of `docker stop`) send. A worker that is OOM-killed mid-run, or a
# whole container that is killed, therefore leaves its multi-GB scratch and
# partial output on disk. These files accumulate across restarts until the disk
# fills and every run fails at export.
#
# Two things make that survivable:
#   1. A stable temp root (.mebr_temp_root), independent of any one process,
#      that both the app and the worker write under, so there is one known
#      place to reclaim. The worker's tempdir() is steered there too
#      (.mebr_worker_options), so its scratch is no longer in an unreachable
#      sibling Rtmp folder.
#   2. A boot-time sweep (.mebr_temp_sweep), run once at app start before any
#      session exists. It is the only cleanup that survives a SIGKILL, because
#      it runs at the next start instead of at the moment of death. An age
#      guard keeps it from removing a run that is still in progress.
#
# Deploy note: keep this root on disk, never on tmpfs. A big run already peaks
# near the memory cap, and RAM-backed temp would turn a full disk into an
# out-of-memory kill.
# =============================================================================

# The stable root under which the app and its workers put their temp files. It
# does not depend on the per-process tempdir(), which is a new RtmpXXXX folder
# at each start, so a restarted process could never find the files of a dead
# one. The root is taken from the mebr.temp_root option, else the MEBR_TEMP_ROOT
# environment variable, else <system temp>/mebr.
#' @noRd
.mebr_temp_root <- function() {
  root <- getOption("mebr.temp_root", "")
  if (!nzchar(root)) root <- Sys.getenv("MEBR_TEMP_ROOT", "")
  if (!nzchar(root)) root <- file.path(dirname(tempdir()), "mebr")
  root
}

# A fresh per-session output dir under the known root (replaces a bare
# tempfile("mebr_app_"), which would sit under the per-process Rtmp dir and so be
# invisible to the boot sweep after a restart).
#' @noRd
.mebr_session_dir <- function(root = .mebr_temp_root()) {
  dir.create(root, recursive = TRUE, showWarnings = FALSE)
  d <- tempfile("mebr_app_", tmpdir = root)
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  d
}

# Returns the callr r_session options that put the worker's tempdir() under
# `wtmp`, so the worker's scratch (bexis_*, rejection_*, b5a_plots_*, the
# unencrypted <id>.rds) ends up where the app and the boot sweep can find and
# remove it. Without this, the worker uses its own sibling Rtmp folder, which
# the app cannot see and which leaks when the worker is killed (OOM or SIGKILL).
# R reads TMPDIR, TMP and TEMP at startup, so all three are set, for Windows and
# Linux alike, replacing any inherited value.
#' @noRd
.mebr_worker_options <- function(wtmp) {
  dir.create(wtmp, recursive = TRUE, showWarnings = FALSE)
  o <- callr::r_session_options()
  keep <- !names(o$env) %in% c("TMPDIR", "TMP", "TEMP")
  o$env <- c(o$env[keep], TMPDIR = wtmp, TMP = wtmp, TEMP = wtmp)
  o
}

# Returns the environment for a short-lived callr::r_bg() child, such as the
# quick look at the header of an uploaded file (app_peek.R), with TMPDIR, TMP
# and TEMP pointing at `tmp`, which this function creates. The caller puts `tmp`
# inside the session folder, so the end of the session and the boot sweep reach
# what a killed child leaves behind.
#' @noRd
.mebr_child_env <- function(tmp) {
  dir.create(tmp, recursive = TRUE, showWarnings = FALSE)
  e <- callr::rcmd_safe_env()
  e <- e[!names(e) %in% c("TMPDIR", "TMP", "TEMP")]
  c(e, TMPDIR = tmp, TMP = tmp, TEMP = tmp)
}

# Stops a worker session for good and deletes the files callr keeps for it in
# this process's temp folder. These are the saved call, whose arguments name the
# submission (its folder and id, and the submitter's answers), and the worker's
# captured output. callr deletes them when a result is read or when the session
# object is garbage collected. Neither happens when a busy worker is closed (a
# cancel, the watchdog, a new file, the session ending mid-run) or when a dead
# one is never read. The files also sit outside the session folder, where
# neither the session-end unlink nor the boot sweep looks. This prevents them
# from staying until R happens to collect garbage or the process exits.
# finalize() is callr's own cleanup, the code that garbage collection would run.
# It also makes sure the process is gone. It is safe to call on a NULL, closed
# or dead session.
#' @noRd
.app_worker_dispose <- function(rs) {
  if (is.null(rs)) return(invisible(NULL))
  if (isTRUE(tryCatch(rs$is_alive(), error = function(e) FALSE)))
    try(rs$close(), silent = TRUE)
  try(rs$finalize(), silent = TRUE)
  invisible(NULL)
}

# Boot-time sweep: removes stale session folders, and anything else left over,
# from the stable temp root (.mebr_temp_root) when no live run is still using
# them. It runs once at app start, before any session, so a restarted process
# reclaims what a SIGKILLed one left behind.
#
# The age guard protects a run that is still in progress in another process:
# only items whose modification time is older than min_age_min minutes (default
# 60) are removed. In the normal single-process deployment no session is live at
# boot, so nothing recent needs protecting. An item whose modification time
# cannot be read counts as old and is removed. Returns the removed paths
# invisibly. An item that cannot be removed is skipped, so the sweep never
# fails.
#' @noRd
.mebr_temp_sweep <- function(root = .mebr_temp_root(),
                             min_age_min = getOption("mebr.temp_sweep_min_age_min", 60)) {
  if (!dir.exists(root)) return(invisible(character(0)))
  kids <- list.files(root, all.files = TRUE, no.. = TRUE, full.names = TRUE)
  if (!length(kids)) return(invisible(character(0)))
  cutoff <- Sys.time() - min_age_min * 60
  reaped <- character(0)
  for (k in kids) {
    mt <- tryCatch(file.info(k)$mtime, error = function(e) NA)
    if (is.na(mt) || mt < cutoff) {
      ok <- tryCatch(unlink(k, recursive = TRUE, force = TRUE),
                     error = function(e) 1L)
      if (identical(ok, 0L)) reaped <- c(reaped, k)
    }
  }
  invisible(reaped)
}
