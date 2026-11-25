# =============================================================================
# check_not_run.R
# A check that stops with an error has not been done, and a file that has not
# been fully checked must not go on. Before this, when one of four checks
# stopped with an error, it handed back "nothing found": a file with text in a
# latitude, a missing height, an unaccepted licence or two identical sensors
# passed as if the check had run. Now each of them gives one Critical finding,
# CHECK_NOT_RUN. It names the check, says that it stopped with an error, and
# asks the submitter to contact the MDB team with the run's reference
# (run_reference.R), with which the "[mebr-check]" log line of the error can be
# found (check_errors.R). It promises nothing about what the MDB team will do
# and does not say that the data is fine.
#
# The checks that give this finding, with the function that runs each one:
#   schema           validate_schema_batch      the values in the sheets against the template
#   microclimate     validate_microclimate_batch  sensor heights and what each sensor measures
#   licence          validate_licence_batch     the licence
#   copied_series    .dup_series_findings       two sensors with the same measurements
# The copied-timeframe check gives it too when it stops with an error. Its limit
# of 30,000 pairs still gives TS_DUPLICATE_TIMEFRAME_NOT_RUN, which has texts of
# its own.
# TODO: Give the other twenty checks that stop silently the same finding.
# =============================================================================

# The check as the finding names it: "We could not run the check of {what} on
# your file". One entry for each check that can give this finding.
.CHECK_NOT_RUN_WHAT <- c(
  schema           = "the values in your sheets against the submission template",
  microclimate     = "the sensor heights and what each sensor measures",
  licence          = "the licence",
  copied_series    = "two sensors with the same measurements",
  copied_timeframe = "two sensors with the same measurements for part of the time")

# The text of the finding: it says that the check stopped with an error and
# makes no claim about whose fault that is.
#' @noRd
.check_not_run_text <- function(check = names(.CHECK_NOT_RUN_WHAT)) {
  check <- match.arg(check)
  sprintf(paste("We could not run the check of %s on your file: the check stopped with an error.",
                "Until it has run, your file has not been fully checked, so the submission is",
                "blocked."), .CHECK_NOT_RUN_WHAT[[check]])
}

# The advice of the finding (how to fix it): whom to contact and with which
# reference, and nothing about what the MDB team will do or about the data. The
# contact address is a single setting, read with .mdb_contact(), and the
# reference is the run's, read with .mdb_run_reference(). Both are read when the
# finding is made. The reference is added whenever the run has one. Outside the
# app there is none, so " and mention reference ..." is left out. The same
# advice is used for TS_DUPLICATE_TIMEFRAME_NOT_RUN.
#' @noRd
.check_not_run_fix <- function() {
  ref <- .mdb_run_reference()
  sprintf("Please contact the MDB team (%s)%s, so we can look into it.",
          .mdb_contact(), if (is.null(ref)) "" else paste0(" and mention reference ", ref))
}

#' The CHECK_NOT_RUN finding for a check that stopped with an error: one Critical
#' row (make_flag), the check named in its text.
#' @param check One of names(.CHECK_NOT_RUN_WHAT).
#' @param column The column the finding is filed under: "RAW_DATA_IDENTIFIER" for
#'   the time series checks, none (NA) for the others.
#' @keywords internal
#' @noRd
.check_not_run_flag <- function(check, column = NA_character_) {
  make_flag("CRITICAL", "CHECK_NOT_RUN", column, .check_not_run_text(check),
            .check_not_run_fix())
}

#' A check's result when it stopped with an error, in the shape the METADATA-level
#' validators return (flags and one per-row record), so the finding reaches the
#' report, the verdict and the review workbook's Summary like any of their own.
#' @param id The dataset.
#' @param check One of names(.CHECK_NOT_RUN_WHAT).
#' @param sheet The sheet the record is filed under.
#' @keywords internal
#' @noRd
.check_not_run_result <- function(id, check, sheet = "METADATA") {
  fl <- .check_not_run_flag(check)
  list(flags = fl,
       per_row = data.frame(sheet = sheet, row = NA_integer_, column = NA_character_,
                            flag_code = "CHECK_NOT_RUN", severity = "CRITICAL",
                            detail = fl$description, rdi = NA_character_,
                            stringsAsFactors = FALSE))
}

#' The CHECK_NOT_RUN findings of the schema check, one per dataset, in the shape
#' of the result of a Metadata-level check. validate_schema_batch() gives each
#' sheet whose check stopped a CHECK_NOT_RUN flag in its own result. The report
#' only assembles the columns of the sheets it lists (translate_errors), so that
#' flag would never reach a finding or the verdict: a file with text in a
#' latitude would pass although the schema check had stopped. So phase_validate
#' files it with the Metadata-level findings instead, once for the dataset
#' however many of its sheets stopped.
#' @param schema_results validate_schema_batch(), keyed by "id/sheet".
#' @return A named list by dataset (the ids that had a sheet that stopped).
#' @keywords internal
#' @noRd
.schema_not_run_results <- function(schema_results) {
  out <- list()
  for (key in names(schema_results)) {
    f <- schema_results[[key]]$flags
    if (!is.data.frame(f) || !nrow(f) || !any(f$flag == "CHECK_NOT_RUN")) next
    id <- sub("/[^/]*$", "", key)
    if (is.null(out[[id]])) out[[id]] <- .check_not_run_result(id, "schema")
  }
  out
}
