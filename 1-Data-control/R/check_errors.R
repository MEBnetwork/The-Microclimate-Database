# =============================================================================
# check_errors.R
# A step that stops with an error must leave a trace that outlives the session.
# Many steps catch the error of one dataset and carry on, so that one odd file
# cannot take the whole run down. Before this file, that left nothing durable
# behind: only a warning in the worker's per-session log, which is deleted with
# the session, and a result that looked the same as "nothing found".
#
# Every place that catches such an error calls .note_check_error(). It adds a
# record (the check, the dataset id and a short scrubbed message) to a small
# collector, which each phase empties into `state$check_errors` (the state of
# the run). The app's worker hands the errors of its run to the main process,
# which writes one "[mebr-check]" line for each to the container log and counts
# them on the "[mebr-run]" line (checks_failed=). A batch run prints the same
# lines with message().
#
# Recording changes no finding and no verdict. For some checks, check_not_run.R
# turns a stopped check into a Critical finding (CHECK_NOT_RUN).
#
# Data protection: nothing here reads a sheet, the People sheet included. A log
# line holds the run's reference and the file's fingerprint (both in
# run_reference.R; they tie the line to one attempt), the check's name, and the
# first line of the error's own message. In that message anything that looks
# like an e-mail address, a long run of digits or a file path is replaced
# (.scrub_check_message). A personal name that an error message happens to quote
# cannot be recognised, so the checks must not put submitted values in their
# error text (test-no-pii-in-messages.R watches the columns with personal data).
# The dataset id is the submission's name, which can be a person's name, so the
# record in state$check_errors keeps it but the log line does not print it.
# =============================================================================

.check_errors_env <- new.env(parent = emptyenv())
.check_errors_env$records <- list()

# A phase keeps at most this many error records; when there are this many, the
# number alone already shows that something is badly wrong.
.CHECK_ERRORS_MAX <- 1000L

#' Empty the collector. Each phase calls it first, so an error recorded between
#' runs (or left by a run that stopped) never reaches the next state.
#' @noRd
.check_errors_reset <- function() {
  .check_errors_env$records <- list()
  invisible(NULL)
}

#' The errors recorded since the last reset, and empty the collector.
#' @noRd
.check_errors_take <- function() {
  recs <- .check_errors_env$records
  .check_errors_env$records <- list()
  recs
}

#' Add what a phase recorded to the errors the state already carries (the
#' errors of the phases before it, or of the check a resumed run starts from).
#' @noRd
.check_errors_into <- function(state) {
  state$check_errors <- c(state$check_errors %||% list(), .check_errors_take())
  state
}

#' Record that a check stopped with an error.
#'
#' Called from the error handler of a tryCatch that keeps the run going. It only
#' records: the caller still does what it did before (e.g., give a warning or
#' return a default value), so its behaviour is unchanged. It never raises an
#' error itself.
#'
#' @param check A short name for the step, as the site's own warning names it
#'   ("validate_habitat", "cadence_probe").
#' @param id    The dataset the step was working on; NULL or NA when it is not
#'   tied to one.
#' @param e     The condition caught (or a message).
#' @return NULL, invisibly.
#' @noRd
.note_check_error <- function(check, id = NULL, e = NULL) {
  tryCatch({
    is_cond <- inherits(e, "condition")
    msg <- if (is_cond) conditionMessage(e) else paste(as.character(e), collapse = " ")
    rec <- list(
      check   = .check_log_token(check, 60L),
      id      = .check_log_token(id, 80L),
      message = .scrub_check_message(msg),
      class   = if (is_cond) class(e)[1] else NA_character_,
      time    = Sys.time())
    cur <- .check_errors_env$records
    same <- vapply(cur, function(r)
      identical(r$check, rec$check) && identical(r$id, rec$id) &&
        identical(r$message, rec$message), logical(1))
    # A step that fails the same way for every row of a loop is one error.
    if (!any(same) && length(cur) < .CHECK_ERRORS_MAX)
      .check_errors_env$records[[length(cur) + 1L]] <- rec
  }, error = function(err) NULL)
  invisible(NULL)
}

#' Make an error message safe for a log line. Only its first line is kept.
#' Anything that looks like an e-mail address, a long run of digits (e.g., an
#' ORCID, a phone number or an id number) or a file path is replaced by
#' "<removed>" or "<path>", and the result is cut to `max` characters. The cut
#' comes after the replacements, so a half-cut address or number cannot be left
#' behind.
#' @noRd
.scrub_check_message <- function(x, max = 200L) {
  x <- tryCatch({
    x <- as.character(x)
    x <- if (!length(x) || all(is.na(x))) "" else paste(x[!is.na(x)], collapse = " ")
    x <- enc2utf8(x)
    if (!validUTF8(x)) x <- iconv(x, "UTF-8", "UTF-8", sub = "?")
    x <- strsplit(x, "\r?\n")[[1]][1]
    if (is.na(x)) x <- ""
    # Long messages are cut early only to keep the patterns below fast; the
    # final cut is after the scrub.
    x <- substr(x, 1L, 2000L)
    # Anything with an @ in it is taken for an address, whatever its letters.
    x <- gsub("\\S*@\\S*", "<removed>", x, perl = TRUE)
    # File paths often carry a file name, and a file name a person's name: a
    # drive path or an absolute path is replaced up to the next quote.
    x <- gsub("[A-Za-z]:[/\\\\][^'\"]*", "<path>", x, perl = TRUE)
    x <- gsub("(?<![\\w])/(?:[^'\"/]*/)+[^'\"]*", "<path>", x, perl = TRUE)
    x <- gsub("(?:[^\\s/'\"]+/){2,}[^\\s/'\"]*", "<path>", x, perl = TRUE)
    x <- .scrub_digit_runs(x)
    x <- gsub("\\s+", " ", x, perl = TRUE)
    trimws(x)
  }, error = function(err) "message unavailable")
  if (!nzchar(x)) x <- "no message"
  if (nchar(x, "chars") > max) x <- paste0(substr(x, 1L, max - 3L), "...")
  x
}

#' Replace a run of digits with "<removed>" when it holds 7 or more digits in
#' total. Groups of digits joined by a single space, dot or hyphen count as one
#' run, e.g., "12 3 456 78 90", "0000-0002-1825-0097" or "20261025". Shorter
#' numbers (a row, a count, a version) stay.
#' @noRd
.scrub_digit_runs <- function(x) {
  m <- gregexpr("[0-9]+([ .-][0-9]+)*", x)
  regmatches(x, m) <- lapply(regmatches(x, m), function(h) {
    if (!length(h)) return(h)
    h[nchar(gsub("[^0-9]", "", h)) >= 7L] <- "<removed>"
    h
  })
  x
}

#' Turn a check name or dataset id into one token for a key=value log line. It
#' is scrubbed like a message, spaces become underscores, it is cut to `max`
#' characters, and "-" is used when there is nothing.
#' @noRd
.check_log_token <- function(x, max = 80L) {
  x <- tryCatch(as.character(x)[1], error = function(e) NA_character_)
  if (length(x) != 1L || is.na(x) || !nzchar(trimws(x))) return("-")
  x <- .scrub_check_message(x, max)
  x <- gsub(" ", "_", x, fixed = TRUE)
  if (nzchar(x)) x else "-"
}

#' One "[mebr-check]" line for the container log, in the style of the
#' "[mebr-run]" line (.app_run_log_line): key=value fields, with the error last
#' except for the version. The run's reference (ref=) and the file's fingerprint
#' (fp=) tie the line to one submitter's attempt. The dataset id is not printed,
#' because in the app it is the submission's name, which is often a person's
#' name (the record keeps it as `rec$id`). When no `reference` is given, the
#' line uses the one the worker was handed, if any (.mdb_run_reference); a batch
#' run has none, so its line says "ref=-".
#' @noRd
.check_error_log_line <- function(rec,
                                  version = as.character(utils::packageVersion("mebr")),
                                  time = rec$time,
                                  reference = NULL, fingerprint = NULL) {
  if (is.null(time) || length(time) != 1L || is.na(time)) time <- Sys.time()
  if (is.null(reference)) reference <- .mdb_run_reference()
  paste0("[mebr-check]",
         " time=", format(time, "%Y-%m-%dT%H:%M:%S%z"),
         " ref=", .mdb_log_ref_token(reference),
         " fp=", .mdb_log_fp_token(fingerprint),
         " check=", .check_log_token(rec$check, 60L),
         " error=", .scrub_check_message(rec$message %||% ""),
         " version=", version)
}

#' Close a driver's run: the errors recorded since it started are put on
#' `state$check_errors_new`, and a batch run prints their lines. The state may
#' already carry earlier errors (from the clean that a re-check resumes or the
#' check that a build resumes); those were reported when they happened. The
#' app's worker prints nothing: the main process writes the lines to the
#' container log, and a line in the worker's log would only show up in the
#' progress list.
#' @param n0 How many errors the state carried when the run began.
#' @noRd
.check_errors_finish_run <- function(state, n0 = 0L) {
  all <- state$check_errors %||% list()
  new <- if (length(all) > n0) all[(n0 + 1L):length(all)] else list()
  state$check_errors_new <- new
  if (length(new) && !.mdb_submitter_app()) {
    for (r in new) {
      ln <- tryCatch(.check_error_log_line(r), error = function(e) NULL)
      if (!is.null(ln)) message(ln)
    }
  }
  state
}
