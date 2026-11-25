# =============================================================================
# app_run.R
#
# mdb_run_app(): the launcher for the Shiny submission app. The app is a thin
# front-end over run_pipeline(): it uploads one submission, validates it in a
# separate process (callr), and shows the verdict and the findings. The
# interface is in app_ui.R and the server logic in app_server.R. The helper
# functions are in the other app_*.R files.
#
# shiny, bslib, DT and callr are Suggests (needed only for the app). The
# launcher checks for them and stops with a message that says how to install any
# that are missing.
# =============================================================================

#' Launch the MDB submission validation app
#'
#' Opens a small Shiny front-end over [run_pipeline()]. A submitter uploads one
#' workbook; the app validates it in a separate process (via \pkg{callr}) and
#' shows the verdict and the findings. The upload and everything a run writes
#' are kept in temporary folders that are removed when the session ends, also
#' when a run crashed or was stopped, and nothing is submitted from the app.
#'
#' The app packages (\pkg{shiny}, \pkg{bslib}, \pkg{DT}, \pkg{callr}) are
#' Suggests; install them first if they are missing.
#'
#' @param max_upload_mb Upload size cap in megabytes (default 100). Shiny
#'   refuses files above this. The sidebar states the limit and tells submitters
#'   of larger datasets to contact the MDB team. Raise it for a local or batch
#'   run.
#' @param contact The email address submitters are pointed to: in the sidebar,
#'   the page footer, the error banner, the review cards and the PDF reports.
#'   `NULL` (default) uses the `mebr.contact` option when it is set, else the
#'   MDB team's standard address. Must be one plain email address.
#' @param reference_year Integer upper bound for the YEAR check, to **pin** so
#'   that the same submission gets the same verdict whatever the run date or the
#'   host's clock. This matters for a reproducible deployment: a device with a
#'   wrong clock would otherwise shift the bound. `NULL` (default) uses the
#'   calendar year at run time. run_pipeline() prints the value used in the run
#'   log either way.
#' @param resume_idle_minutes After a check, the worker (the separate process
#'   that runs it) keeps the validated state in memory so that Build can resume
#'   without recomputing. If the submitter neither builds nor interacts for this
#'   many minutes, that state is freed (the session stays alive, and a later
#'   Build does a full run). Any interaction resets the clock. Default 30. Lower
#'   it on a busy shared server to protect memory; on a single-user local run
#'   the state is freed anyway when the app or R session ends.
#' @param max_run_minutes Safety ceiling on a single check or build. A run that
#'   exceeds it is stopped cleanly, with a clear message and an error report, so
#'   the app does not stay on a spinner forever when the worker hangs. Default
#'   45, which is generous because a very large submission can take that long.
#'   Raise it for a large-dataset deployment, or lower it on a shared server.
#'   `Inf` disables it.
#' @param show_run_log Development aid. When `TRUE`, the Progress card carries a
#'   "Show technical details" disclosure with the raw pipeline log. Off by
#'   default: the log is still emitted (and travels in the error report), but it
#'   is not shown to submitters. Turn it on while developing or debugging a run.
#' @param ... Passed to [shiny::runApp()] (e.g. `port`, `host`,
#'   `launch.browser`).
#' @return The value of [shiny::runApp()], invisibly (called for its side
#'   effect of running the app).
#' @export
mdb_run_app <- function(max_upload_mb = 100, contact = NULL,
                        reference_year = NULL, resume_idle_minutes = 30,
                        max_run_minutes = 45, show_run_log = FALSE, ...) {
  .need_app_pkgs()
  contact <- .app_resolve_contact(contact)
  # The mebr.contact option is read by every text that names the address, both
  # in this process and in the worker that renders the PDF report (launch_run
  # passes it on to the worker).
  old <- options(shiny.maxRequestSize = max_upload_mb * 1024^2,
                 mebr.app_reference_year = reference_year,
                 mebr.app_resume_idle_min = resume_idle_minutes,
                 mebr.app_max_run_min = max_run_minutes,
                 # Whether the sheet names and headers of an upload, and the
                 # size estimate that Check needs, are read in a process of
                 # their own (the default; see app_peek.R) instead of in the
                 # app's main process. To turn it off on a running server, set
                 # MEBR_APP_ASYNC_PEEK=0 in the container's environment, or call
                 # options(mebr.app_async_peek = FALSE) before mdb_run_app().
                 mebr.app_async_peek = .app_async_peek_setting(),
                 # The log file that the [mebr-run], [mebr-check] and
                 # [mebr-peek] lines are also appended to, so that they outlive
                 # a container that is replaced (app_logfile.R). It comes from
                 # MEBR_APP_LOG_FILE in the container's environment, else from
                 # the option; there is no file when neither is set.
                 mebr.app_log_file = .app_log_file_setting(),
                 mebr.contact = contact)
  on.exit(options(old), add = TRUE)
  .app_log_file_announce(getOption("mebr.app_log_file"))
  www <- system.file("app", "www", package = "mebr")
  if (nzchar(www)) shiny::addResourcePath("mebr", www)  # serves the MEB logo
  # Removes temporary files left by an earlier process that was killed before it
  # could clean up (e.g., an out-of-memory kill, or docker kill or stop). This
  # boot sweep is the only cleanup that survives a SIGKILL, because it runs at
  # the next start and not when the process dies. It is age-guarded so that a
  # concurrent run is never removed, and a failure here is safe to ignore (see
  # app_temp.R).
  reaped <- tryCatch(.mebr_temp_sweep(), error = function(e) character(0))
  if (length(reaped))
    message(sprintf("mebr: cleared %d stale temp item(s) from %s",
                    length(reaped), .mebr_temp_root()))
  shiny::runApp(
    shiny::shinyApp(
      ui = app_ui(max_upload_mb = max_upload_mb, contact = contact,
                  show_run_log = show_run_log),
      server = app_server),
    ...
  )
}

# The contact address the app will use: the caller's, else the mebr.contact
# option, else the default. A malformed one stops the launch here, from either
# source, rather than the app quietly falling back to the default address and
# nobody reading what users send. (.mdb_contact() does fall back, but only at
# render time, where stopping is no longer an option.)
#' @noRd
.app_resolve_contact <- function(contact) {
  from_option <- is.null(contact)
  if (from_option) contact <- getOption("mebr.contact")
  if (is.null(contact)) return(.MDB_CONTACT_DEFAULT)
  if (!.mdb_contact_ok(contact))
    stop(if (from_option) "The mebr.contact option" else "`contact`",
         " must be one email address, such as \"name@example.org\".",
         call. = FALSE)
  contact
}

# Stop with an actionable message when an app-only Suggests package is missing.
#' @noRd
.need_app_pkgs <- function() {
  need <- c("shiny", "bslib", "DT", "callr")
  miss <- need[!vapply(need, requireNamespace, logical(1), quietly = TRUE)]
  if (length(miss)) {
    stop("mdb_run_app() needs these packages: ", paste(miss, collapse = ", "),
         ".\nInstall them with:\n  install.packages(c(",
         paste(sprintf('"%s"', miss), collapse = ", "), "))",
         call. = FALSE)
  }
  invisible(TRUE)
}
