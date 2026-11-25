# =============================================================================
# clean_dates.R
#
# Date and time cleaning steps that run in the clean phase, before the
# validators. Each works on `norm$data[[id]][[sheet]]` (the submission data: a
# list of sheets for each dataset) and has a batch function that visits every
# dataset:
#   Section 1:  recover_ymd_from_excel_date turns YEAR/MONTH/DAY cells that Excel formatted as dates back into integers.
#   Section 1b: recover_metadata_date_components does the same for START_DATE_* and END_DATE_* on the Metadata sheet, and also fills empty dates.
#   Section 2:  derive_date_components derives YEAR/MONTH/DAY from one Date column.
#   Section 3:  canonicalise_time_batch rewrites the TIME column as "HH:MM:SS".
#   Last section: recover_ts_date_components repairs other damage to timeseries dates.
# Section 1c is a check (validate_metadata_date_span) that runs later, in the
# validate phase.
#
# Section 1 runs before section 2, so that section 2 finds plain integers when
# it checks whether YEAR/MONTH/DAY are already filled.
#
# Each repair writes transformation records. Section 1 also keeps diagnostics
# that validate_timeseries adds to the TS_DATE_USABILITY finding.
# =============================================================================


# =============================================================================
# SECTION 1 - RECOVER Y/M/D FROM EXCEL-DATE-FORMATTED CELLS
# =============================================================================

# Recover integer YEAR / MONTH / DAY from columns that Excel has accidentally
# formatted as dates.
#
# Problem: a submitter types "2" into a MONTH cell, but the cell format is Date.
# Excel displays "1900-01-02" and readxl returns a POSIXct("1900-01-02").
# Downstream, check_date_components() in assemble_bexis.R finds the type
# mismatch and sets every affected row to NA, which loses all data of that
# column. In one file, this lost 1.3 million rows.
#
# Recovery: the code reverses the Excel date encoding:
#     original_integer = as.integer(as.Date(posix) - as.Date("1899-12-30"))
# POSIXct("1905-07-13")  -> 2021
# POSIXct("1900-01-02")  -> 3, although the cell held 2: readxl corrects Excel's
# 1900 leap-year bug for values below 61, so every recovered MONTH and DAY comes
# out one too high.
#
# This differs from derive_date_components (Section 2 of this file), which
# builds YEAR/MONTH/DAY from a separate Date column when the sheet has none.
# This section handles YEAR/MONTH/DAY columns whose cells are integers that
# Excel shows as dates. Both rewrite the data before validation, and both
# recover what the submitter meant without changing it.
#
# Rules:
#   * Only Date, POSIXct and POSIXlt columns are candidates. Plain integer or numeric YEAR/MONTH/DAY columns pass through unchanged: if the submitter typed integers, integers are what they meant.
#   * For POSIXct, the time of day of every non-NA cell must be exactly 00:00:00. Any other time means the cell held a real datetime and not an integer shown as a date, so recovery of that column is aborted.
#   * The recovered integer must fall in the plausible range (YEAR 1950 to 2100, MONTH 1 to 12, DAY 1 to 31), otherwise recovery of that column is aborted. The ranges equal .DATE_COMPONENT_RANGES in assemble_bexis.R, so the two thresholds cannot drift apart.
#   * All or nothing per sheet: if any YEAR/MONTH/DAY column of date class fails, none of the three is changed on that sheet, because a mix of recovered and original columns would give inconsistent year/month/day triples.
#   * One transformation record per recovered column, plus one combined record when recovery is aborted, so the curator sees why nothing changed. The records use kind "coerce_value", like the column type rewrites of check_date_components().
#   * The step runs in phase_clean before derive_date_components, so that the check there for existing YEAR/MONTH/DAY data (.has_any_ymd_data) finds plain integers and skips. It also runs before validate_schema and assemble_bexis, so both see the recovered integers.
# =============================================================================


# =============================================================================
# CONSTANTS
# =============================================================================

.RECOVER_YMD_COLS <- c("YEAR", "MONTH", "DAY")

# The plausible range of each recovered integer. It must stay equal to
# .DATE_COMPONENT_RANGES in assemble_bexis.R: if the two differed, recovery
# could produce a value that the downstream check then rejects. If that check
# ever tightens, change both together.
.RECOVER_RANGES <- list(
  YEAR  = c(1950L, 2100L),
  MONTH = c(1L,    12L),
  DAY   = c(1L,    31L)
)

# Excel date origin (same as derive_date_components). Using 1899-12-30 rather
# than 1900-01-01 absorbs the 1900 leap-year bug for serials from 61 on; readxl
# already corrects dates before 1900-03-01, so for those it gives one day too
# many.
.RECOVER_EXCEL_ORIGIN <- "1899-12-30"


# =============================================================================
# PER-COLUMN DIAGNOSTIC CACHE (consumed by validate_timeseries.R)
# =============================================================================
# An environment that keeps, for each dataset identifier and column name, why
# the recovery of that column was aborted. validate_timeseries uses it to put
# the reason in the description of the TS_DATE_USABILITY finding, usually from
# the copy that phase_clean passes on in the state. Without it, the finding
# would only carry the generic message that the column is date-formatted in
# Excel. The useful detail (e.g., "12 cells have a time of day such as 11:20:00,
# so the column holds logger timestamps and not integer months") would appear
# only in the transformations table of the PDF report (Section 5).
#
# This section creates the diagnostics and validate_timeseries reads them. The
# transformations log stays the authoritative record; the environment only
# spares the reader from parsing the text of the log's notes.
#
# If the same column occurs on several timeseries sheets with different
# outcomes, the last sheet processed is kept. This is not a problem in practice,
# because the class of a submitter's column is the same on all sheets (e.g.,
# MONTH does not change from POSIXct to integer within a dataset).
.ymd_recovery_diag_env <- new.env(parent = emptyenv())
.ymd_recovery_diag_env$per_identifier <- list()


#' Stash a structured ymd-recovery diagnostic for an (identifier, column) pair.
#'
#' @param identifier  Dataset identifier. NULL suppresses the stash
#'                    (isolated testing path).
#' @param sheet       Sheet name where the diagnostic originated.
#' @param col_name    "YEAR", "MONTH", or "DAY".
#' @param detail      Named list. Required field: `reason` (one of
#'                    "non_midnight", "out_of_range", "all_na"). Other
#'                    fields are reason-specific (see `.recover_one_ymd_column`).
#' @keywords internal
#' @noRd
.record_ymd_recovery_diagnostic <- function(identifier, sheet, col_name, detail) {
  if (is.null(identifier)) return(invisible(NULL))
  if (is.null(.ymd_recovery_diag_env$per_identifier[[identifier]])) {
    .ymd_recovery_diag_env$per_identifier[[identifier]] <- list()
  }
  .ymd_recovery_diag_env$per_identifier[[identifier]][[col_name]] <-
    c(list(sheet = sheet), detail)
  invisible(NULL)
}


#' Look up the ymd-recovery diagnostic for one (identifier, column).
#' Returns NULL when none was recorded.
#' @noRd
get_ymd_recovery_diagnostic <- function(identifier, col_name) {
  if (is.null(identifier) ||
      is.null(.ymd_recovery_diag_env$per_identifier[[identifier]])) return(NULL)
  .ymd_recovery_diag_env$per_identifier[[identifier]][[col_name]]
}


#' Clear the diagnostic cache.
#'
#' phase_clean (phases.R) calls this before the recovery step, so that
#' diagnostics of an earlier run in the same R session do not leak into the next
#' one. With an identifier, only the entries of that dataset are cleared.
#' @noRd
clear_ymd_recovery_diagnostics <- function(identifier = NULL) {
  if (is.null(identifier)) {
    .ymd_recovery_diag_env$per_identifier <- list()
  } else {
    .ymd_recovery_diag_env$per_identifier[[identifier]] <- NULL
  }
  invisible(NULL)
}


# =============================================================================
# INTERNAL HELPERS
# =============================================================================

#' Column names trimmed, upper-cased and without a trailing asterisk, so that
#' YEAR, MONTH and DAY can be found whatever the case. It calls
#' .derive_norm_colnames (Section 2).
#' @keywords internal
#' @noRd
.recover_norm_colnames <- function(nms) {
  .derive_norm_colnames(nms)
}


#' Attempt to recover an integer vector from one Date/POSIXct/POSIXlt column.
#'
#' Non-date-class columns are not candidates and return ok=FALSE with
#' reason="not_date_class" - the caller treats this as "nothing to do,
#' leave alone" rather than a failure.
#'
#' @param x         A column vector.
#' @param col_name  "YEAR", "MONTH", or "DAY".
#' @return List with:
#'   * `recovered`    integer vector same length as x (or NULL on failure)
#'   * `ok`           TRUE only when recovery succeeded and passed the
#'                    sanity gate. FALSE for columns that are not
#'                    candidates, for POSIXct with a time other than
#'                    midnight, and for out-of-range recovered values.
#'   * `class_label`  original class of x (for log messages)
#'   * `reason`       when ok=FALSE: short tag - one of
#'                    "not_date_class", "all_na", "non_midnight",
#'                    "out_of_range", "unknown_col"
#'   * `diagnostic`   free-form detail for the transformation-log note
#' @keywords internal
#' @noRd
.recover_one_ymd_column <- function(x, col_name) {
  n <- length(x)
  input_na <- is.na(x)
  class_label <- class(x)[1]

  is_date_class <- inherits(x, "POSIXct") ||
                    inherits(x, "POSIXlt") ||
                    inherits(x, "Date")
  if (!is_date_class) {
    return(list(recovered = NULL, ok = FALSE,
                class_label = class_label,
                reason = "not_date_class",
                diagnostic = NA_character_,
                detail = NULL))
  }

  nonna <- x[!input_na]
  if (length(nonna) == 0L) {
    return(list(recovered = NULL, ok = FALSE,
                class_label = class_label,
                reason = "all_na",
                diagnostic = NA_character_,
                detail = list(reason = "all_na",
                              class_label = class_label,
                              n_input = n)))
  }

  # Midnight check (POSIXct and POSIXlt only, since a Date has no time of day).
  # Excel stores a date as a day count, and the fraction of a day encodes the
  # time of day. An integer shown as a date therefore has the time 00:00:00 in
  # every cell, and any other time means the cell was a real datetime.
  if (inherits(x, "POSIXct") || inherits(x, "POSIXlt")) {
    secs_of_day <- as.numeric(nonna) %% 86400
    nonmidnight_mask <- abs(secs_of_day) > 1e-6
    if (any(nonmidnight_mask)) {
      n_nm <- sum(nonmidnight_mask)
      sample_times <- utils::head(
        format(nonna[nonmidnight_mask], "%H:%M:%S"), 3L)
      return(list(recovered = NULL, ok = FALSE,
                  class_label = class_label,
                  reason = "non_midnight",
                  diagnostic = sprintf(
                    "%d of %d non-NA cell(s) carry a non-midnight time-of-day (e.g. %s); column is an actual datetime, not an integer formatted as a date.",
                    n_nm, length(nonna),
                    paste(sample_times, collapse = ", ")),
                  detail = list(reason = "non_midnight",
                                class_label = class_label,
                                n_nonmidnight = n_nm,
                                n_nonna = length(nonna),
                                sample_times = sample_times)))
    }
  }

  # Reverse Excel date encoding. Use the column's declared timezone
  # (same tz-safe pattern as derive_date_components' .parse_date_strict)
  # so as.Date() doesn't silently shift the day under non-UTC tz.
  tz_x <- if (inherits(x, "POSIXct") || inherits(x, "POSIXlt")) {
    attr(x, "tzone")
  } else NULL
  if (is.null(tz_x) || !nzchar(tz_x[1])) tz_x <- "UTC"

  as_date <- as.Date(nonna, tz = tz_x[1])
  origin_date <- as.Date(.RECOVER_EXCEL_ORIGIN)
  integer_vals <- as.integer(as_date - origin_date)

  # Sanity gate - recovered value must land in the plausible range.
  vr <- .RECOVER_RANGES[[col_name]]
  if (is.null(vr)) {
    return(list(recovered = NULL, ok = FALSE,
                class_label = class_label,
                reason = "unknown_col",
                diagnostic = NA_character_,
                detail = NULL))
  }
  out_of_range_mask <- integer_vals < vr[1] | integer_vals > vr[2]
  if (any(out_of_range_mask)) {
    n_oor <- sum(out_of_range_mask)
    sample_oor <- utils::head(integer_vals[out_of_range_mask], 3L)
    return(list(recovered = NULL, ok = FALSE,
                class_label = class_label,
                reason = "out_of_range",
                diagnostic = sprintf(
                  "%d of %d filled value(s) would read as whole numbers outside the plausible %s range [%d, %d] (e.g. %s), so they were not converted.",
                  n_oor, length(nonna), col_name, vr[1], vr[2],
                  paste(sample_oor, collapse = ", ")),
                detail = list(reason = "out_of_range",
                              class_label = class_label,
                              n_out_of_range = n_oor,
                              n_nonna = length(nonna),
                              sample_out_of_range = sample_oor,
                              range = vr)))
  }

  # Success - reassemble full-length vector with NAs in place.
  out <- rep(NA_integer_, n)
  out[!input_na] <- integer_vals
  list(recovered = out, ok = TRUE,
       class_label = class_label,
       reason = NA_character_,
       diagnostic = NA_character_,
       detail = NULL)
}


# =============================================================================
# PUBLIC API
# =============================================================================

#' Recover integer YEAR/MONTH/DAY on one sheet.
#'
#' @param df          A data.frame (one TS-shaped sheet).
#' @param sheet       Sheet name (for the transformation record).
#' @param identifier  Dataset identifier. Pass NULL for isolated testing -
#'                    recovery still runs, just doesn't emit records.
#' @return List:
#'   * `df`              possibly-mutated data.frame
#'   * `status`          one of "recovered", "skipped_not_df",
#'                       "skipped_not_ts", "skipped_no_ymd",
#'                       "skipped_no_date_class",
#'                       "skipped_recovery_aborted"
#'   * `cols_recovered`  character vector of column names actually
#'                       mutated (empty unless status == "recovered")
#'   * `per_col`         per-column recovery result list (for debugging /
#'                       smoke assertions)
#' @noRd
recover_ymd_from_excel_date <- function(df, sheet, identifier = NULL) {
  result <- function(df, status, cols_recovered = character(0),
                      per_col = list()) {
    list(df = df, status = status,
         cols_recovered = cols_recovered,
         per_col = per_col)
  }

  if (is.null(df) || !is.data.frame(df) || ncol(df) == 0L) {
    return(result(df, "skipped_not_df"))
  }

  # Reuse the timeseries-shape test of derive_date_components. The defensive
  # fallback keeps this file usable when it is sourced on its own, for smoke
  # tests.
  is_ts <- FALSE
  if (exists("is_timeseries_sheet", mode = "function")) {
    is_ts <- isTRUE(is_timeseries_sheet(df))
  } else if (ncol(df) >= 3L) {
    nms <- .recover_norm_colnames(names(df))
    if (any(grepl("^TIME", nms))) is_ts <- TRUE
  }
  if (!is_ts) return(result(df, "skipped_not_ts"))

  # Locate Y/M/D columns (case-insensitive; first match per name wins).
  norm_nms <- .recover_norm_colnames(names(df))
  col_idx <- list()
  for (target in .RECOVER_YMD_COLS) {
    hits <- which(norm_nms == target)
    if (length(hits)) col_idx[[target]] <- hits[1]
  }
  if (length(col_idx) == 0L) return(result(df, "skipped_no_ymd"))

  # Attempt per-column recovery. Classify outcomes:
  #   candidate = column's class is Date/POSIXct/POSIXlt
  #   non-candidate = integer/numeric/character - leave alone, not a
  #     failure, not a success. These always pass through.
  per_col <- list()
  candidates_ok <- character(0)
  candidates_failed <- list()
  for (cn in names(col_idx)) {
    x <- df[[col_idx[[cn]]]]
    res <- .recover_one_ymd_column(x, cn)
    per_col[[cn]] <- res
    if (isTRUE(res$class_label %in% c("POSIXct", "POSIXlt", "Date"))) {
      if (res$ok) {
        candidates_ok <- c(candidates_ok, cn)
      } else {
        candidates_failed[[cn]] <- res
      }
    }
  }

  if (length(candidates_ok) == 0L && length(candidates_failed) == 0L) {
    return(result(df, "skipped_no_date_class", per_col = per_col))
  }

  # All-or-nothing: if any candidate failed, abort the whole sheet's
  # recovery. A mixed "some recovered, some NA'd" state would produce
  # inconsistent triples (YEAR recovered but DAY still POSIXct ->
  # sheet is unusable either way).
  if (length(candidates_failed) > 0L) {
    # Cache per-column structured diagnostics so validate_timeseries
    # can splice them into the TS_DATE_USABILITY flag description
    # (instead of the generic "date-formatted in Excel" boilerplate).
    for (cn in names(candidates_failed)) {
      det <- candidates_failed[[cn]]$detail
      if (!is.null(det)) {
        .record_ymd_recovery_diagnostic(identifier, sheet, cn, det)
      }
    }
    if (!is.null(identifier) &&
        exists("record_transformation", mode = "function")) {
      failed_names <- names(candidates_failed)
      reasons <- vapply(candidates_failed, `[[`, character(1), "reason")
      class_labels <- vapply(candidates_failed, `[[`, character(1),
                              "class_label")
      diagnostics <- vapply(candidates_failed, function(r) {
        if (is.na(r$diagnostic)) "" else r$diagnostic
      }, character(1))
      diagnostic_line <- paste(diagnostics[nzchar(diagnostics)],
                                collapse = " | ")
      if (!nzchar(diagnostic_line)) diagnostic_line <- "no further detail"

      record_transformation(
        identifier = identifier,
        stage      = "recover_ymd_from_excel_date",
        kind       = "coerce_value",
        sheet      = sheet,
        column     = paste(failed_names, collapse = ", "),
        original   = paste(sprintf("<%s>", class_labels), collapse = ", "),
        canonical  = NA_character_,
        n_affected = 0L,
        sample     = NA_character_,
        # The submitter reads this note (in section 5 of the PDF report and in
        # the Transformations tab of the review workbook), so it ends with an
        # instruction on what to do.
        note       = sprintf(paste0("The dates in column(s) %s on sheet ",
                                      "'%s' could not be read back as whole ",
                                      "numbers (reason(s): %s). %s No year, ",
                                      "month or day column was changed on this ",
                                      "sheet. Correct YEAR, MONTH and DAY in ",
                                      "your file to plain whole numbers and ",
                                      "upload it again."),
                              paste(failed_names, collapse = ", "),
                              sheet,
                              paste(unique(reasons), collapse = ", "),
                              diagnostic_line)
      )
    }
    message(sprintf(
      "  [%s::%s] recovery aborted (%s): %s",
      identifier %||% "unknown", sheet,
      paste(names(candidates_failed), collapse = ", "),
      paste(vapply(candidates_failed, `[[`, character(1), "reason"),
            collapse = ", ")))
    return(result(df, "skipped_recovery_aborted", per_col = per_col))
  }

  # Commit mutations + emit one record per recovered column.
  for (cn in candidates_ok) {
    res <- per_col[[cn]]
    idx <- col_idx[[cn]]
    df[[idx]] <- res$recovered

    if (!is.null(identifier) &&
        exists("record_transformation", mode = "function")) {
      n_recovered <- sum(!is.na(res$recovered))
      sample_vals <- utils::head(res$recovered[!is.na(res$recovered)], 5L)
      vr <- .RECOVER_RANGES[[cn]]
      record_transformation(
        identifier = identifier,
        stage      = "recover_ymd_from_excel_date",
        kind       = "coerce_value",
        sheet      = sheet,
        column     = cn,
        original   = sprintf("<%s column>", res$class_label),
        canonical  = "<integer>",
        n_affected = n_recovered,
        sample     = paste(sample_vals, collapse = ";"),
        note       = sprintf(paste0("Column '%s' on sheet '%s' was ",
                                      "type %s (Excel-date-formatted cells ",
                                      "containing integers). Recovered %d ",
                                      "value(s) to plain integers by ",
                                      "reversing the Excel date encoding. ",
                                      "All source times were exactly ",
                                      "midnight (confirming integer-dressed-",
                                      "as-date, not actual datetimes); all ",
                                      "recovered integers fell within the ",
                                      "plausible %s range [%d, %d]. ",
                                      "Submitter intent: integer %s values ",
                                      "typed into cells that Excel ",
                                      "auto-formatted as dates. Please ",
                                      "verify before export."),
                              cn, sheet, res$class_label, n_recovered,
                              cn, vr[1], vr[2], cn)
      )
    }
  }

  message(sprintf(
    "  [%s::%s] Recovered integer %s from Excel-date-formatted column(s).",
    identifier %||% "unknown", sheet,
    paste(candidates_ok, collapse = ", ")))

  result(df, "recovered",
         cols_recovered = candidates_ok,
         per_col = per_col)
}


#' Batch wrapper - iterate datasets + sheets. Mirrors
#' `derive_date_components_batch()`'s shape.
#'
#' Returns the mutated `norm_data` and a snapshot of the diagnostic
#' cache (`.ymd_recovery_diag_env$per_identifier`) at the end of the batch.
#' Callers pass the snapshot into `validate_timeseries_batch()` so Y/M/D flag
#' descriptions survive a partial pipeline re-run after an R restart. The env
#' is the internal accumulator, not the cross-step state transport.
#' `clear_ymd_recovery_diagnostics()` should still be called at batch start to
#' keep consecutive same-session runs from cross-contaminating.
#'
#' @param norm_data  Named list as held in `norm$data`.
#' @return A list with `$norm_data` (mutated) and `$ymd_recovery_diagnostics`
#'   (named-by-id list of per-column diagnostic entries).
#' @noRd
recover_ymd_from_excel_date_batch <- function(norm_data) {
  if (is.null(norm_data) || length(norm_data) == 0L) {
    return(list(norm_data = norm_data, ymd_recovery_diagnostics = list()))
  }
  for (id in names(norm_data)) {
    tryCatch({
    sheets <- norm_data[[id]]
    if (is.null(sheets) || length(sheets) == 0L) next
    for (sname in names(sheets)) {
      res <- recover_ymd_from_excel_date(sheets[[sname]], sname, id)
      norm_data[[id]][[sname]] <- res$df
    }
    }, error = function(e) {
      .note_check_error("recover_ymd_from_excel_date", id, e)
      warning(sprintf(
      "recover_ymd_from_excel_date [%s]: %s (dataset left unchanged)",
      id, conditionMessage(e)))
    })
  }
  list(
    norm_data       = norm_data,
    ymd_recovery_diagnostics = as.list(.ymd_recovery_diag_env$per_identifier)
  )
}


# =============================================================================
# SECTION 1b - RECOVER METADATA START_DATE_* / END_DATE_* COMPONENTS
# =============================================================================
#
# Problem: some Metadata sheets hold a full date (an Excel serial or POSIXct) in
# START_DATE_YEAR, START_DATE_MONTH and START_DATE_DAY, and likewise in
# END_DATE_*, instead of the date split into integer components. Such a cell is
# outside the integer range of the schema (YEAR from 1950, MONTH 1 to 12, DAY 1
# to 31), so the check raises six Critical SCHEMA_RANGE_VIOLATION findings and
# the dataset fails.
#
# This differs from Section 1 (recover_ymd_from_excel_date) and Section 2
# (derive_date_components): both only handle timeseries sheets and the bare
# YEAR/MONTH/DAY columns. This section handles the prefixed START_DATE_* and
# END_DATE_* columns of the Metadata sheet.
#
# A group is recovered only when it matches this pattern (see
# .meta_date_group_candidate). In every row where any of the three cells is
# filled, all three are filled and each is either a plausible full date (year
# from 1950 up to the reference year + 1) or a valid integer for its column, and
# together they agree on one date. At least one row holds a full date. Columns
# that already hold valid integers contain no full date, so they are never
# touched and need no separate check.
#
# Cross-check with the timeseries: when the dataset's timeseries is available,
# every recovered date whose Raw_data_identifier has an observed date span must
# lie within that span, plus or minus .META_DATE_TS_SLACK_DAYS (90 days). That
# slack allows for the normal gap between deployment and the first measurement,
# and still catches an error of a year or an origin (e.g., the 1904 date system
# of Excel for Mac is about 1,462 days off). If any date disagrees, the whole
# group is left untouched for a human to look at, because a value that
# contradicts the data is not guessed. Without a timeseries, or when no
# recovered row matches a series, the pattern alone decides, and the recovery is
# logged as unconfirmed.
#
# All or nothing per START or END group: a Metadata column is rewritten as a
# whole or not at all.
# =============================================================================

.META_DATE_GROUPS <- list(
  list(prefix = "START_DATE", year = "START_DATE_YEAR",
       month = "START_DATE_MONTH", day = "START_DATE_DAY"),
  list(prefix = "END_DATE",   year = "END_DATE_YEAR",
       month = "END_DATE_MONTH",   day = "END_DATE_DAY")
)

# The range of years accepted for a recovered date: from the lower bound of
# .RECOVER_RANGES$YEAR to the reference year + 1, so that a typo in the future
# is not silently "recovered". The reference year comes from
# .mdb_reference_year(), which can be pinned so that the range does not change
# with the date the pipeline runs. The range is computed each time it is used,
# not once when the file is loaded. If flags.R is not loaded (e.g., in tests),
# the current year is used.
.meta_date_year_range <- function() {
  ry <- if (exists(".mdb_reference_year", mode = "function")) {
    .mdb_reference_year()
  } else as.integer(format(Sys.Date(), "%Y"))
  c(1950L, as.integer(ry) + 1L)
}

# Timeseries cross-check tolerance, in days. The section header explains it.
.META_DATE_TS_SLACK_DAYS <- 90L


#' Does this sheet carry a START/END date group? (cheap metadata-sheet test)
#' @keywords internal
#' @noRd
.has_meta_date_group <- function(df) {
  if (is.null(df) || !is.data.frame(df) || ncol(df) == 0L) return(FALSE)
  norm <- .recover_norm_colnames(names(df))
  any(norm %in% c("START_DATE_YEAR", "END_DATE_YEAR"))
}

#' Does this sheet have the bare YEAR, MONTH and DAY columns and a
#' Raw_data_identifier column of a long-format timeseries? Used to pick the
#' sheet for the span cross-check.
#'
#' is_timeseries_sheet() is not used here because it also matches the Metadata
#' sheet, which has a Raw_data_identifier column and a column such as
#' TIME_DIFFERENCE. The Metadata sheet has START_DATE_YEAR and END_DATE_YEAR but
#' never a bare YEAR, so this test selects the real timeseries sheet and never
#' the Metadata sheet.
#' @keywords internal
#' @noRd
.has_ymd_ts_columns <- function(df) {
  if (is.null(df) || !is.data.frame(df) || ncol(df) < 4L) return(FALSE)
  norm <- .recover_norm_colnames(names(df))
  any(grepl("^RAW_DATA_IDENTIFIER", norm)) &&
    all(c("YEAR", "MONTH", "DAY") %in% norm)
}

#' The metadata sheet's Raw_data_identifier values (or NULL if absent).
#' @keywords internal
#' @noRd
.meta_rdi_vector <- function(df) {
  norm <- .recover_norm_colnames(names(df))
  i <- which(grepl("^RAW_DATA_IDENTIFIER", norm))[1]
  if (is.na(i)) return(NULL)
  as.character(df[[i]])
}

#' The first and last date of each Raw_data_identifier in a timeseries sheet.
#'
#' Returns a named list, rdi -> list(min = <Date>, max = <Date>), or NULL when
#' the sheet has no usable dates. Each date is turned into an integer key
#' yyyymmdd, which sorts like the date. So the minimum and maximum are found on
#' integers, and only the two end points of each series are converted to Dates.
#' This avoids building Dates for a timeseries of millions of rows. It uses
#' data.table's GForce when data.table is available, and base tapply otherwise.
#' @keywords internal
#' @noRd
.compute_ts_date_spans <- function(ts_df) {
  if (is.null(ts_df) || !is.data.frame(ts_df) || nrow(ts_df) == 0L) return(NULL)
  norm <- .recover_norm_colnames(names(ts_df))
  ri <- which(grepl("^RAW_DATA_IDENTIFIER", norm))[1]
  yi <- which(norm == "YEAR")[1]
  mi <- which(norm == "MONTH")[1]
  di <- which(norm == "DAY")[1]
  if (any(is.na(c(ri, yi, mi, di)))) return(NULL)

  yy <- suppressWarnings(as.integer(ts_df[[yi]]))
  mm <- suppressWarnings(as.integer(ts_df[[mi]]))
  dd <- suppressWarnings(as.integer(ts_df[[di]]))
  rd <- as.character(ts_df[[ri]])
  valid <- !is.na(yy) & !is.na(mm) & !is.na(dd) & !is.na(rd) &
    yy >= 1900L & yy <= 2100L & mm >= 1L & mm <= 12L & dd >= 1L & dd <= 31L
  if (!any(valid)) return(NULL)

  key <- yy[valid] * 10000L + mm[valid] * 100L + dd[valid]
  rd  <- rd[valid]

  if (requireNamespace("data.table", quietly = TRUE)) {
    DT  <- data.table::data.table(rd = rd, key_ = key)
    agg <- DT[, list(mn = min(key_), mx = max(key_)), by = rd]
    ids <- agg$rd; kmn <- agg$mn; kmx <- agg$mx
  } else {
    kmn <- tapply(key, rd, min); kmx <- tapply(key, rd, max)
    ids <- names(kmn); kmn <- as.integer(kmn); kmx <- as.integer(kmx)
  }
  to_date <- function(k) as.Date(sprintf("%04d-%02d-%02d",
                                          k %/% 10000L, (k %/% 100L) %% 100L,
                                          k %% 100L))
  out <- Map(function(a, b) list(min = to_date(a), max = to_date(b)), kmn, kmx)
  names(out) <- ids
  out
}

#' Resolve one START/END group, tolerating a mix of correct integer components
#' and misplaced full dates within a row.
#'
#' Each cell is one of two kinds: a full date (parses to a plausible date from
#' 1950 on) or a valid component integer (in the range of its column). The kinds
#' cannot overlap: a year up to the present, read as an Excel serial, is a date
#' before 1950, and a real date is a serial of about 18,263 or more, far above
#' any year, month or day integer. A row with any cell filled can be resolved
#' when each of its three cells is of one of these kinds and they all agree on a
#' single date D. Full-date cells must be identical, and integer cells must
#' equal the matching part of D. The rebuilt components are the parts of D. So
#' "1 full date + 2 matching integers" and "2 full dates + 1 matching integer"
#' are recovered like "3 full dates", the correct integers only confirming D. A
#' conflict, a cell of neither kind, or a partly blank row stops the whole
#' group, which is left for a human. Rows with all three cells NA are skipped
#' and stay NA.
#'
#' @return NULL when the group is absent, has no full date to reshape (already
#'   valid, or a plain typo like month=26), or cannot be resolved cleanly.
#'   On a match: list(yi, mi, di, year, month, day, date, inscope, held). yi, mi and di are the column positions. year, month and day are full-length integer vectors: the rebuilt components, with valid integers kept and NA for out-of-scope rows. `date` is the per-row date D used for the timeseries check (NA on rows that already held integers and on out-of-scope rows). `inscope` marks the rows with any cell filled. `held` says which of the three cells of each row held the full date.
#' @keywords internal
#' @noRd
.meta_date_group_candidate <- function(df, grp) {
  norm <- .recover_norm_colnames(names(df))
  yi <- which(norm == grp$year)[1]
  mi <- which(norm == grp$month)[1]
  di <- which(norm == grp$day)[1]
  if (any(is.na(c(yi, mi, di)))) return(NULL)

  cy <- df[[yi]]; cm <- df[[mi]]; cd <- df[[di]]
  n  <- length(cy)

  # Per-column parse to a date, then "is this cell a plausible full date?"
  py <- .parse_date_strict(cy)$date_vec
  pm <- .parse_date_strict(cm)$date_vec
  pd <- .parse_date_strict(cd)$date_vec
  is_fd <- function(d) {
    yr <- as.integer(format(d, "%Y"))
    !is.na(yr) & yr >= .meta_date_year_range()[1] & yr <= .meta_date_year_range()[2]
  }
  fy <- is_fd(py); fm <- is_fd(pm); fd <- is_fd(pd)

  # "is this cell a valid component integer?"
  iy <- suppressWarnings(as.integer(as.character(cy)))
  im <- suppressWarnings(as.integer(as.character(cm)))
  id <- suppressWarnings(as.integer(as.character(cd)))
  vy <- !is.na(iy) & iy >= .meta_date_year_range()[1] & iy <= .meta_date_year_range()[2]
  vm <- !is.na(im) & im >= 1L  & im <= 12L
  vd <- !is.na(id) & id >= 1L  & id <= 31L

  na_y <- is.na(cy); na_m <- is.na(cm); na_d <- is.na(cd)
  inscope <- !(na_y & na_m & na_d)
  if (!any(inscope)) return(NULL)

  out_y <- rep(NA_integer_, n); out_m <- rep(NA_integer_, n)
  out_d <- rep(NA_integer_, n); d_ts  <- rep(as.Date(NA), n)
  any_fulldate <- FALSE

  for (i in which(inscope)) {
    # Every cell must be classifiable (full date OR valid int) and non-NA.
    if (na_y[i] || na_m[i] || na_d[i] ||
        !(fy[i] || vy[i]) || !(fm[i] || vm[i]) || !(fd[i] || vd[i])) {
      return(NULL)
    }
    # Seed with an empty Date so c.Date is always dispatched - otherwise a
    # leading NULL (when the year/month cell isn't the full date) makes the
    # default c() strip the Date class to a raw number.
    fds <- c(as.Date(character(0)),
             if (fy[i]) py[i], if (fm[i]) pm[i], if (fd[i]) pd[i])
    if (length(fds) == 0L) {                 # all three are valid integers
      out_y[i] <- iy[i]; out_m[i] <- im[i]; out_d[i] <- id[i]
      next
    }
    any_fulldate <- TRUE
    D <- fds[1]
    if (any(fds != D)) return(NULL)          # full-date cells disagree
    Dy <- as.integer(format(D, "%Y"))
    Dm <- as.integer(format(D, "%m"))
    Dd <- as.integer(format(D, "%d"))
    # A correct-integer cell must corroborate D's matching component.
    if (!fy[i] && iy[i] != Dy) return(NULL)
    if (!fm[i] && im[i] != Dm) return(NULL)
    if (!fd[i] && id[i] != Dd) return(NULL)
    out_y[i] <- Dy; out_m[i] <- Dm; out_d[i] <- Dd; d_ts[i] <- D
  }

  if (!any_fulldate) return(NULL)            # nothing to reshape
  list(yi = yi, mi = mi, di = di,
       year = out_y, month = out_m, day = out_d,
       date = d_ts, inscope = inscope,
       # which of the three cells of each row held the full date (the message
       # names them)
       held = list(year = fy, month = fm, day = fd))
}

#' Cheap pre-check: does any START/END group have a fully-empty (all three cells
#' NA) row? Used to decide whether the (expensive) timeseries-span computation is
#' worth doing for the back-fill pass.
#' @keywords internal
#' @noRd
.meta_any_missing_date_group <- function(df) {
  norm <- .recover_norm_colnames(names(df))
  for (grp in .META_DATE_GROUPS) {
    yi <- which(norm == grp$year)[1]; mi <- which(norm == grp$month)[1]
    di <- which(norm == grp$day)[1]
    if (any(is.na(c(yi, mi, di)))) next
    if (any(is.na(df[[yi]]) & is.na(df[[mi]]) & is.na(df[[di]]))) return(TRUE)
  }
  FALSE
}

#' Plan a back-fill for one START or END group: rows where all three date cells
#' are empty, and whose Raw_data_identifier has an observed timeseries span, are
#' filled from that span (START from the first measurement, END from the last).
#' Returns NULL when any filled cell of the group is not a valid component
#' integer (e.g., a date or text that the recovery pass left alone), so the
#' back-fill never overwrites such a value.
#' @keywords internal
#' @noRd
.meta_date_group_backfill <- function(df, grp, ts_spans, rdi) {
  if (is.null(ts_spans) || is.null(rdi)) return(NULL)
  norm <- .recover_norm_colnames(names(df))
  yi <- which(norm == grp$year)[1]; mi <- which(norm == grp$month)[1]
  di <- which(norm == grp$day)[1]
  if (any(is.na(c(yi, mi, di)))) return(NULL)

  iy <- suppressWarnings(as.integer(as.character(df[[yi]])))
  im <- suppressWarnings(as.integer(as.character(df[[mi]])))
  id <- suppressWarnings(as.integer(as.character(df[[di]])))
  vy <- !is.na(iy) & iy >= .meta_date_year_range()[1] & iy <= .meta_date_year_range()[2]
  vm <- !is.na(im) & im >= 1L & im <= 12L
  vd <- !is.na(id) & id >= 1L & id <= 31L
  na_y <- is.na(df[[yi]]); na_m <- is.na(df[[mi]]); na_d <- is.na(df[[di]])
  # any populated-but-not-valid-integer cell -> leftover date/garbage -> decline
  if (any((!na_y & !vy) | (!na_m & !vm) | (!na_d & !vd))) return(NULL)

  missing <- na_y & na_m & na_d
  if (!any(missing)) return(NULL)

  want_min <- identical(grp$prefix, "START_DATE")
  fill_rows <- integer(0); fill_dates <- as.Date(character(0))
  for (i in which(missing)) {
    key <- rdi[i]
    if (is.na(key)) next
    sp <- ts_spans[[key]]
    if (is.null(sp)) next
    fill_rows  <- c(fill_rows, i)
    fill_dates <- c(fill_dates, if (want_min) sp$min else sp$max)
  }
  if (!length(fill_rows)) return(NULL)
  list(yi = yi, mi = mi, di = di, iy = iy, im = im, id = id,
       fill_rows = fill_rows, fill_dates = fill_dates)
}

#' Recover METADATA START_DATE_*/END_DATE_* components on one metadata sheet.
#'
#' @param meta_df     The metadata data.frame.
#' @param ts_df       The dataset's timeseries sheet (for the span cross-check),
#'                    or NULL.
#' @param identifier  Dataset identifier (NULL for isolated testing - recovery
#'                    still runs, just emits no transformation records).
#' Two passes: (1) reshape misplaced full dates into integer components
#' (declined when a date falls outside the matching timeseries span) and (2)
#' back-fill fully-empty Start/End
#' dates from that span (START = first reading, END = last). Both emit an
#' ADJUSTED
#' advisory (METADATA_DATE_RECOVERED / METADATA_DATE_BACKFILLED) plus a
#' transformation record.
#'
#' @return list(df, status, groups_recovered, groups_backfilled, flags,
#'   per_row).
#'   status: "skipped_not_df", "skipped_no_candidate", "recovered",
#'           "recovered_unconfirmed", "backfilled", "skipped_ts_mismatch".
#' @noRd
recover_metadata_date_components <- function(meta_df, ts_df = NULL,
                                             identifier = NULL) {
  empty_flags <- data.frame(severity = character(0), flag = character(0),
                            column = character(0), description = character(0),
                            suggestion = character(0), stringsAsFactors = FALSE)
  empty_pr <- data.frame(row = integer(0), detail = character(0),
                         stringsAsFactors = FALSE)
  result <- function(df, status, groups_recovered = character(0),
                     groups_backfilled = character(0),
                     flags = empty_flags, per_row = empty_pr) {
    list(df = df, status = status, groups_recovered = groups_recovered,
         groups_backfilled = groups_backfilled, flags = flags, per_row = per_row)
  }
  if (is.null(meta_df) || !is.data.frame(meta_df) || ncol(meta_df) == 0L) {
    return(result(meta_df, "skipped_not_df"))
  }

  rdi <- .meta_rdi_vector(meta_df)
  cands <- list()
  for (grp in .META_DATE_GROUPS) {
    cand <- .meta_date_group_candidate(meta_df, grp)
    if (!is.null(cand)) cands[[grp$prefix]] <- list(grp = grp, cand = cand)
  }
  # A back-fill only applies when a date is completely empty and there is a
  # Raw_data_identifier (RDI) to look its span up by. The expensive span
  # computation is skipped when there is neither a recovery candidate nor a
  # back-fill target, which is the usual case for clean data.
  backfill_possible <- !is.null(rdi) && .meta_any_missing_date_group(meta_df)
  if (length(cands) == 0L && !backfill_possible) {
    return(result(meta_df, "skipped_no_candidate"))
  }

  ts_spans <- .compute_ts_date_spans(ts_df)
  can_log  <- !is.null(identifier) &&
    exists("record_transformation", mode = "function")

  groups_recovered  <- character(0)
  groups_backfilled <- character(0)
  any_unconfirmed   <- FALSE
  flag_acc <- list()   # Adjusted findings; merged into sl_results (the validators' results) in phase_validate
  rec_acc  <- list()   # the rows each advisory is about (per_row records)
  rdi_of <- function(rows) if (is.null(rdi)) rep(NA_character_, length(rows)) else rdi[rows]

  for (pf in names(cands)) {
    grp  <- cands[[pf]]$grp
    cand <- cands[[pf]]$cand
    date <- cand$date
    reshaped <- which(!is.na(date))   # rows actually rebuilt from a full date

    # Timeseries cross-check (when both a span table and an RDI column exist).
    confirmed <- 0L
    mismatch  <- 0L
    if (!is.null(ts_spans) && !is.null(rdi)) {
      for (i in reshaped) {
        sp <- ts_spans[[rdi[i]]]
        if (is.null(sp)) next
        lo <- sp$min - .META_DATE_TS_SLACK_DAYS
        hi <- sp$max + .META_DATE_TS_SLACK_DAYS
        if (date[i] < lo || date[i] > hi) {
          mismatch <- mismatch + 1L
        } else {
          confirmed <- confirmed + 1L
        }
      }
    }

    if (mismatch > 0L) {
      if (can_log) {
        record_transformation(
          identifier = identifier, stage = "recover_metadata_dates",
          kind = "coerce_value", sheet = "METADATA",
          column = paste(grp$year, grp$month, grp$day, sep = ", "),
          original = "<full date in component column(s)>",
          canonical = NA_character_, n_affected = 0L, sample = NA_character_,
          note = sprintf(paste0("%s component column(s) carry a misplaced full ",
                                  "date, but %d recovered date(s) fell outside ",
                                  "the matching timeseries span (+/-%d days). ",
                                  "Recovery declined; left for manual ",
                                  "correction."),
                          grp$prefix, mismatch, .META_DATE_TS_SLACK_DAYS))
      }
      message(sprintf("  [%s::METADATA] %s recovery declined (%d TS mismatch)",
                      identifier %||% "unknown", grp$prefix, mismatch))
      next
    }

    # The cells that held the full date, as the Your file tab shows them, read
    # before they are rewritten. The message names them once, however many of
    # the three cells hold it.
    cells <- .yf_chr(meta_df[c(cand$yi, cand$mi, cand$di)])
    held_x <- vapply(reshaped, function(i) {
      v <- trimws(c(cells[[1]][i], cells[[2]][i], cells[[3]][i]))
      v <- v[c(cand$held$year[i], cand$held$month[i], cand$held$day[i])]
      x <- .yfl_list(unique(v[!is.na(v)]), "and")
      if (length(x)) x else NA_character_
    }, character(1))

    # Commit: write the reconstructed integer components (existing valid
    # integers are preserved; only the misplaced-full-date cells change).
    meta_df[[cand$yi]] <- cand$year
    meta_df[[cand$mi]] <- cand$month
    meta_df[[cand$di]] <- cand$day
    groups_recovered <- c(groups_recovered, pf)
    # The rows rebuilt from a full date, each with its message. The message
    # names the cell that held the full date and writes the date out, e.g., "1
    # June 2023", with an English month name and no leading zero.
    rec_acc[[length(rec_acc) + 1L]] <- .meta_date_per_row(
      "METADATA", reshaped, paste(names(meta_df)[c(cand$yi, cand$mi, cand$di)], collapse = ", "),
      "METADATA_DATE_RECOVERED", "ADJUSTED",
      sprintf(paste("We changed %s to year %d, month %d and day %d. The cell held a full date",
                    "(%d %s %d), so we split it into year, month and day."),
              held_x, cand$year[reshaped], cand$month[reshaped], cand$day[reshaped],
              cand$day[reshaped], month.name[cand$month[reshaped]], cand$year[reshaped]),
      rdi_of(reshaped))

    unconfirmed <- is.null(ts_spans) || confirmed == 0L
    if (unconfirmed) any_unconfirmed <- TRUE
    ts_note <- if (is.null(ts_spans)) {
      "no timeseries available to confirm; recovered on date-format fingerprint alone"
    } else if (confirmed == 0L) {
      "no matching timeseries series to confirm against; recovered on fingerprint alone"
    } else {
      sprintf("confirmed against the timeseries span for %d series (+/-%d days)",
              confirmed, .META_DATE_TS_SLACK_DAYS)
    }

    if (can_log) {
      n_rec <- length(reshaped)
      sample_vals <- utils::head(sprintf("%04d-%02d-%02d",
                                          cand$year[reshaped],
                                          cand$month[reshaped],
                                          cand$day[reshaped]), 5L)
      record_transformation(
        identifier = identifier, stage = "recover_metadata_dates",
        kind = "coerce_value", sheet = "METADATA",
        column = paste(grp$year, grp$month, grp$day, sep = ", "),
        original = "<full date in component column(s)>",
        canonical = "<integer YEAR / MONTH / DAY>",
        n_affected = n_rec,
        sample = paste(sample_vals, collapse = ";"),
        note = sprintf(paste0("%s had a full date placed in one or more of the ",
                                "YEAR/MONTH/DAY component columns. Split %d ",
                                "row(s) into plain integer YEAR, MONTH and DAY ",
                                "(existing correct integer components were left ",
                                "as-is and used to corroborate). %s. Please ",
                                "verify before export."),
                        grp$prefix, n_rec, ts_note))
    }
    flag_acc[[length(flag_acc) + 1L]] <- make_flag(
      "ADJUSTED", "metadata_date_recovered",
      paste(grp$year, grp$month, grp$day, sep = ", "),
      sprintf(paste0("%s held a full date in its YEAR/MONTH/DAY component cells ",
                      "on %d row(s); it was split into plain integer ",
                      "YEAR/MONTH/DAY (%s). Please verify before export."),
              grp$prefix, length(reshaped), ts_note),
      "Verify the recovered Start/End dates; enter Y/M/D as plain integers to avoid this.")
    message(sprintf("  [%s::METADATA] recovered %s integer Y/M/D (%s)",
                    identifier %||% "unknown", grp$prefix, ts_note))
  }

  # --- Pass 2: back-fill fully-empty Start/End dates from the timeseries span --
  for (grp in .META_DATE_GROUPS) {
    bf <- .meta_date_group_backfill(meta_df, grp, ts_spans, rdi)
    if (is.null(bf)) next
    ny <- bf$iy; nm <- bf$im; nd <- bf$id
    ny[bf$fill_rows] <- as.integer(format(bf$fill_dates, "%Y"))
    nm[bf$fill_rows] <- as.integer(format(bf$fill_dates, "%m"))
    nd[bf$fill_rows] <- as.integer(format(bf$fill_dates, "%d"))
    meta_df[[bf$yi]] <- ny; meta_df[[bf$mi]] <- nm; meta_df[[bf$di]] <- nd
    groups_backfilled <- c(groups_backfilled, grp$prefix)
    n_bf <- length(bf$fill_rows)
    which_end   <- if (identical(grp$prefix, "START_DATE")) "first" else "last"
    # The rows that were filled, each with its message.
    rec_acc[[length(rec_acc) + 1L]] <- .meta_date_per_row(
      "METADATA", bf$fill_rows, paste(names(meta_df)[c(bf$yi, bf$mi, bf$di)], collapse = ", "),
      "METADATA_DATE_BACKFILLED", "ADJUSTED",
      sprintf("This date was empty, so we filled it from the sensor's %s measurement (%s).",
              which_end, .meta_date_text(bf$fill_dates)),
      rdi_of(bf$fill_rows))
    sample_vals <- utils::head(format(bf$fill_dates, "%Y-%m-%d"), 5L)
    if (can_log) {
      record_transformation(
        identifier = identifier, stage = "recover_metadata_dates",
        kind = "coerce_value", sheet = "METADATA",
        column = paste(grp$year, grp$month, grp$day, sep = ", "),
        original = "<empty>", canonical = "<integer YEAR / MONTH / DAY>",
        n_affected = n_bf, sample = paste(sample_vals, collapse = ";"),
        note = sprintf(paste0("%s was empty for %d row(s); filled from the ",
                                "matching timeseries span (%s recorded ",
                                "measurement per Raw_data_identifier). Verify ",
                                "the deployment date before export."),
                        grp$prefix, n_bf, which_end))
    }
    flag_acc[[length(flag_acc) + 1L]] <- make_flag(
      "ADJUSTED", "metadata_date_backfilled",
      paste(grp$year, grp$month, grp$day, sep = ", "),
      sprintf(paste0("%s was empty on %d row(s); filled from the matching ",
                      "timeseries span (%s recorded measurement per ",
                      "Raw_data_identifier). Confirm the deployment date."),
              grp$prefix, n_bf, which_end),
      "Confirm the filled date matches the intended deployment date; enter it explicitly if different.")
    message(sprintf("  [%s::METADATA] back-filled %s from timeseries (%d row(s))",
                    identifier %||% "unknown", grp$prefix, n_bf))
  }

  flags   <- if (length(flag_acc)) do.call(rbind, flag_acc) else empty_flags
  # The rows of the changes, in the 7-column layout the other producers of
  # findings use, which merge_sh_into_sl combines with rbind. The batch function
  # fills in the sheet. An empty (row, detail) data frame when nothing was
  # written.
  per_row <- if (length(rec_acc)) do.call(rbind, rec_acc) else empty_pr

  if (length(groups_recovered) == 0L && length(groups_backfilled) == 0L) {
    return(result(meta_df,
                  if (length(cands)) "skipped_ts_mismatch" else "skipped_no_candidate",
                  flags = flags, per_row = per_row))
  }
  status <- if (length(groups_recovered)) {
    if (any_unconfirmed) "recovered_unconfirmed" else "recovered"
  } else {
    "backfilled"
  }
  result(meta_df, status, groups_recovered, groups_backfilled,
         flags = flags, per_row = per_row)
}

#' Batch wrapper: for each dataset, find the Metadata sheet (the first sheet
#' with a START/END date group) and the timeseries sheet (the first other sheet
#' with bare YEAR, MONTH, DAY and Raw_data_identifier columns, see
#' .has_ymd_ts_columns), then recover the dates. It has the same shape as
#' recover_ymd_from_excel_date_batch().
#'
#' @param norm_data  Named list as held in `norm$data`.
#' @return list(norm_data = <mutated>, results = <per-id list(flags, per_row)>).
#'   `results` is merged into sl_results (the validators' results) in phase_validate, so the Adjusted findings reach the PDF report, _FLAGS.csv and BATCH_SUMMARY, and not only the review workbook.
#' @noRd
recover_metadata_date_components_batch <- function(norm_data) {
  results <- list()
  if (is.null(norm_data) || length(norm_data) == 0L) {
    return(list(norm_data = norm_data, results = results))
  }
  for (id in names(norm_data)) {
    tryCatch({
    sheets <- norm_data[[id]]
    if (is.null(sheets) || length(sheets) == 0L) next

    meta_name <- NULL
    for (sname in names(sheets)) {
      if (.has_meta_date_group(sheets[[sname]])) { meta_name <- sname; break }
    }
    if (is.null(meta_name)) next

    # Timeseries sheet for the per-RDI span cross-check: the one with bare
    # Y/M/D columns. Never the metadata sheet itself (see .has_ymd_ts_columns).
    ts_df <- NULL
    for (sname in names(sheets)) {
      if (identical(sname, meta_name)) next
      if (.has_ymd_ts_columns(sheets[[sname]])) { ts_df <- sheets[[sname]]; break }
    }

    res <- recover_metadata_date_components(sheets[[meta_name]], ts_df, id)
    norm_data[[id]][[meta_name]] <- res$df
    # The records name the sheet the dates were on, as the file writes it.
    if (nrow(res$per_row) > 0L && "sheet" %in% names(res$per_row))
      res$per_row$sheet <- meta_name
    if (nrow(res$flags) > 0L || nrow(res$per_row) > 0L) {
      results[[id]] <- list(flags = res$flags, per_row = res$per_row)
    }
    }, error = function(e) {
      .note_check_error("recover_metadata_date_components", id, e)
      warning(sprintf(
      "recover_metadata_date_components [%s]: %s (dataset left unchanged)",
      id, conditionMessage(e)))
    })
  }
  list(norm_data = norm_data, results = results)
}


# =============================================================================
# SECTION 1c - VALIDATE METADATA DATES AGAINST THE TIMESERIES SPAN
# =============================================================================
#
# A consistency check that runs in phase_validate, after the recovery and
# back-fill in phase_clean. For every Metadata row it compares the Start and End
# date with the first and last measurement of that row's Raw_data_identifier in
# the timeseries. When a date lies more than .META_DATE_TS_SLACK_DAYS (90) days
# outside that span, it gives a Major finding, METADATA_DATE_TS_MISMATCH.
#
# This catches dates that are plausible but wrong (e.g., a valid year that is
# simply the wrong year), which the schema range check cannot see. Recovered
# dates (confirmed within 90 days) and back-filled dates (taken from the span)
# never trigger it, so nothing is reported twice. The finding is only Major,
# because a harmless gap between deployment and the first measurement should not
# make a dataset fail. The results are merged into sl_results (the validators'
# results), as validate_date_order does.
# =============================================================================

#' The per-row records of the metadata date findings, in the shape of the other
#' validators' per_row (sheet, row, column, flag_code, severity, detail, rdi), so
#' they merge into sl_results. `columns` is one string per row: the sheet's own
#' names of the date columns the finding is about, joined with ", ". Empty when
#' there are no rows.
#' @keywords internal
#' @noRd
.meta_date_per_row <- function(sheet, rows, columns, code, severity, detail, rdi = NA_character_) {
  n <- length(rows)
  data.frame(sheet = rep(sheet, n), row = as.integer(rows), column = rep(columns, length.out = n),
             flag_code = rep(code, n), severity = rep(severity, n),
             detail = rep(detail, length.out = n), rdi = rep(rdi, length.out = n),
             stringsAsFactors = FALSE)
}

#' A date as a line writes it: 2021-11-05.
#' @keywords internal
#' @noRd
.meta_date_text <- function(d) format(as.Date(d), "%Y-%m-%d")

#' The sentence for one date that sits more than the slack outside the days the
#' sensor measured (METADATA_DATE_TS_MISMATCH): "The end date, 2021-11-05, is 178
#' days after the sensor's last measurement (2021-05-11)." `which` is "start" or
#' "end", `d` the date, `sp` the sensor's span (min, max).
#' @keywords internal
#' @noRd
.meta_off_sentence <- function(which, d, sp) {
  before <- d < sp$min
  sprintf("The %s date, %s, is %s days %s the sensor's %s measurement (%s).", which,
          .meta_date_text(d), format(.meta_span_deviation(d, sp), big.mark = ",", trim = TRUE),
          if (before) "before" else "after", if (before) "first" else "last",
          .meta_date_text(if (before) sp$min else sp$max))
}

#' Distance (days) a date sits OUTSIDE a [min, max] interval; 0 when inside.
#' @keywords internal
#' @noRd
.meta_span_deviation <- function(d, sp) {
  if (is.na(d) || is.null(sp)) return(NA_integer_)
  if (d < sp$min) as.integer(sp$min - d)
  else if (d > sp$max) as.integer(d - sp$max)
  else 0L
}

#' Validate METADATA Start/End dates against the timeseries span (one dataset).
#'
#' @param sheets  Named list (one dataset's sheets).
#' @return list(flags = data.frame, per_row = data.frame).
#' @noRd
validate_metadata_date_span <- function(sheets) {
  empty_flags <- data.frame(severity = character(0), flag = character(0),
                            column = character(0), description = character(0),
                            suggestion = character(0), stringsAsFactors = FALSE)
  empty_pr <- data.frame(row = integer(0), detail = character(0),
                         stringsAsFactors = FALSE)
  empty <- list(flags = empty_flags, per_row = empty_pr)

  if (!is.list(sheets)) return(empty)
  meta_nm <- NULL
  for (sn in names(sheets)) if (.has_meta_date_group(sheets[[sn]])) { meta_nm <- sn; break }
  if (is.null(meta_nm)) return(empty)
  meta <- sheets[[meta_nm]]
  if (!is.data.frame(meta) || nrow(meta) == 0L) return(empty)

  ts_df <- NULL
  for (sn in names(sheets)) {
    if (identical(sn, meta_nm)) next
    if (.has_ymd_ts_columns(sheets[[sn]])) { ts_df <- sheets[[sn]]; break }
  }
  if (is.null(ts_df)) return(empty)                 # no timeseries to compare to
  ts_spans <- .compute_ts_date_spans(ts_df)
  if (is.null(ts_spans)) return(empty)
  rdi <- .meta_rdi_vector(meta)
  if (is.null(rdi)) return(empty)

  norm <- .recover_norm_colnames(names(meta))
  col_int <- function(cn) {
    i <- which(norm == cn)[1]
    if (is.na(i)) return(NULL)
    suppressWarnings(as.integer(as.character(meta[[i]])))
  }
  mk_date <- function(y, m, d) {
    if (is.null(y) || is.null(m) || is.null(d)) return(NULL)
    ok <- !is.na(y) & !is.na(m) & !is.na(d) & m >= 1 & m <= 12 & d >= 1 & d <= 31
    out <- rep(as.Date(NA), length(y))
    out[ok] <- as.Date(sprintf("%04d-%02d-%02d", y[ok], m[ok], d[ok]))
    out
  }
  s_date <- mk_date(col_int("START_DATE_YEAR"), col_int("START_DATE_MONTH"), col_int("START_DATE_DAY"))
  e_date <- mk_date(col_int("END_DATE_YEAR"),   col_int("END_DATE_MONTH"),   col_int("END_DATE_DAY"))
  if (is.null(s_date) && is.null(e_date)) return(empty)

  slack <- .META_DATE_TS_SLACK_DAYS
  pr_rows <- integer(0); pr_detail <- character(0)
  # The record of each row: the sentence for each date that is off, and the
  # columns of those dates, in the sheet's own spelling.
  rec_line <- character(0); rec_cols <- character(0)
  cols_of <- function(grp) names(meta)[match(c(grp$year, grp$month, grp$day), norm)]
  for (i in seq_len(nrow(meta))) {
    key <- rdi[i]; if (is.na(key)) next
    sp <- ts_spans[[key]]; if (is.null(sp)) next
    parts <- character(0); said <- character(0); where <- character(0)
    if (!is.null(s_date)) {
      ds <- .meta_span_deviation(s_date[i], sp)
      if (!is.na(ds) && ds > slack) {
        parts <- c(parts, sprintf("START %s vs data %s..%s (%dd off)",
                                   s_date[i], sp$min, sp$max, ds))
        said <- c(said, .meta_off_sentence("start", s_date[i], sp))
        where <- c(where, cols_of(.META_DATE_GROUPS[[1]]))
      }
    }
    if (!is.null(e_date)) {
      de <- .meta_span_deviation(e_date[i], sp)
      if (!is.na(de) && de > slack) {
        parts <- c(parts, sprintf("END %s vs data %s..%s (%dd off)",
                                   e_date[i], sp$min, sp$max, de))
        said <- c(said, .meta_off_sentence("end", e_date[i], sp))
        where <- c(where, cols_of(.META_DATE_GROUPS[[2]]))
      }
    }
    if (length(parts)) {
      pr_rows   <- c(pr_rows, i)
      pr_detail <- c(pr_detail, sprintf("%s: %s", key, paste(parts, collapse = "; ")))
      rec_line <- c(rec_line, paste(said, collapse = " "))
      rec_cols <- c(rec_cols, paste(unique(where[!is.na(where)]), collapse = ", "))
    }
  }
  if (!length(pr_rows)) return(empty)

  n <- length(pr_rows)
  show_n <- min(5L, n)
  sample_str <- paste(pr_detail[seq_len(show_n)], collapse = " | ")
  if (n > show_n) sample_str <- sprintf("%s | ... (%d more)", sample_str, n - show_n)
  flag <- make_flag(
    "MAJOR", "metadata_date_ts_mismatch", "START_DATE / END_DATE",
    sprintf(paste0("%d Metadata row(s) have a Start/End date more than %d days ",
                    "outside the logger's recorded timeseries span: %s. The date ",
                    "is a valid number but doesn't match when the data was ",
                    "collected."),
            n, slack, sample_str),
    "Check the flagged Start/End dates against the logger's data - usually a wrong year or a typo.")
  # One record per row, in the 7-column layout the other producers use (which
  # merge_sh_into_sl combines with rbind). Its detail is the message, and its
  # columns are the date columns that are off. The summary flag keeps the sample
  # list.
  per_row <- .meta_date_per_row(meta_nm, pr_rows, rec_cols, "METADATA_DATE_TS_MISMATCH",
                                "MAJOR", rec_line, rdi[pr_rows])
  list(flags = flag, per_row = per_row)
}

#' Batch wrapper. Returns list(results = per-id list(flags, per_row)) for merging
#' into sl_results in phase_validate.
#' @keywords internal
#' @noRd
validate_metadata_date_span_batch <- function(norm_data, verbose = FALSE) {
  results <- list()
  if (is.null(norm_data) || length(norm_data) == 0L) return(list(results = results))
  for (id in names(norm_data)) {
    r <- tryCatch(
      validate_metadata_date_span(norm_data[[id]]),
      error = function(e) {
        .note_check_error("validate_metadata_date_span", id, e)
        warning(sprintf("validate_metadata_date_span [%s]: %s", id, e$message))
        NULL
      })
    if (is.null(r)) next
    if (nrow(r$flags) > 0L || nrow(r$per_row) > 0L) {
      results[[id]] <- r
      if (verbose) message(sprintf("  [meta_date_span] %-36s -> %d row(s) >%dd off",
                                   id, nrow(r$per_row), .META_DATE_TS_SLACK_DAYS))
    }
  }
  list(results = results)
}


# =============================================================================
# SECTION 2 - DERIVE Y/M/D FROM A SINGLE DATE COLUMN
# =============================================================================

# Derive YEAR / MONTH / DAY columns from a single Date-like column on timeseries
# sheets before validation. This prevents a submitter who gives one Date column
# (text such as "2020-06-15", Date class, POSIXct or an Excel serial) from being
# rejected for a missing YEAR/MONTH/DAY.
#
# Rules:
#   * Strict parsing only, with no guessing of formats. DD/MM/YYYY and the like are not supported, because keeping the data as submitted is better than guessing wrong.
#   * YEAR/MONTH/DAY entered by the submitter win. If the sheet already has any of them as a column with at least one non-NA value, nothing is derived.
#   * If several Date-like columns are present, nothing is derived, and the ambiguity is recorded so that the curator sees it.
#   * One transformation record per sheet, when the components were derived or when derivation was skipped as ambiguous. No record is written when there is no Date column or when YEAR/MONTH/DAY are already filled, since nothing was done.
#   * No finding is produced here. The curator sees the change through the transformation record (Section 5 of the PDF report).
#
# Position: in phase_clean after recover_ymd_from_excel_date and before
# validate_schema, so the validators see the derived columns and do not report
# YEAR/MONTH/DAY as missing.
#
# It follows the same pattern as try_accept_timeseries_synonyms in
# assemble_bexis.R (detect, check strictly, change, record), works per sheet,
# and uses is_timeseries_sheet() to recognise a timeseries sheet.
# =============================================================================


# =============================================================================
# CONSTANTS
# =============================================================================

# Canonical column names the pipeline looks for after derivation. Matches
# the rest of the codebase (check_date_components, add_ts_derived_cols).
.DERIVE_YMD_COLS <- c("YEAR", "MONTH", "DAY")

# The column names accepted as a single Date column, compared after trimming,
# upper-casing and removing a trailing asterisk. The list is deliberately short:
# names such as DateTime or Timestamp also hold a time of day, so they are not
# treated as a date. Add a name only when real submissions use it.
.DERIVE_DATE_NAMES <- c("DATE", "ISO_DATE", "OBS_DATE", "RECORD_DATE")

# Excel stores dates as days since 1899-12-30 (Lotus 1-2-3 leap-year bug
# carried forward). Range [1, 60000] covers 1900-01 through ~2064, which
# brackets every microclimate dataset we realistically expect. Values
# outside this are treated as "not an Excel serial" and stay NA.
.DERIVE_EXCEL_SERIAL_RANGE <- c(1, 60000)
.DERIVE_EXCEL_ORIGIN       <- "1899-12-30"

# Strict ISO 8601 date pattern: YYYY-MM-DD. Anchored so partial matches
# (e.g. "2020-06-15 14:30:00") don't slip through - a datetime string is
# NOT a date string for this module's purposes.
.DERIVE_ISO_DATE_PATTERN <- "^[[:space:]]*\\d{4}-\\d{2}-\\d{2}[[:space:]]*$"


# =============================================================================
# INTERNAL HELPERS
# =============================================================================

#' Normalise a column name vector for case-insensitive lookup.
#' Mirrors the logic in normalise_ts_colnames() without actually mutating
#' the data.frame. Trimmed, upper-cased, trailing asterisk stripped.
#' @keywords internal
#' @noRd
.derive_norm_colnames <- function(nms) {
  nms <- toupper(trimws(nms))
  gsub("\\*$", "", nms)
}

#' Find the Date column to parse on this sheet.
#'
#' Returns a tagged list so the caller can discriminate cleanly:
#'   list(status = "none")                            - no match
#'   list(status = "single",    name = <col name>)    - exactly one match
#'   list(status = "ambiguous", names = <chr vec>)    - two or more matches
#'
#' The result is a list with a status field, not a plain string that carries the
#' names as an attribute. identical() also compares attributes, so a comparison
#' such as identical(x, "ambiguous") on such a string would be FALSE, and the
#' sheet would silently go on to the parsing step.
#' @keywords internal
#' @noRd
.find_date_column <- function(df) {
  if (is.null(df) || ncol(df) == 0L) return(list(status = "none"))
  nms <- names(df)
  idx <- which(.derive_norm_colnames(nms) %in% .DERIVE_DATE_NAMES)
  if (length(idx) == 0L) return(list(status = "none"))
  if (length(idx) > 1L) {
    return(list(status = "ambiguous", names = nms[idx]))
  }
  list(status = "single", name = nms[idx])
}

#' Check whether any of YEAR/MONTH/DAY already has data.
#'
#' Returns TRUE if a Y/M/D column (case-insensitive) exists AND at least
#' one of its cells is non-NA. Even a partially-populated Y/M/D is
#' considered "submitter has started entering date components" - we skip
#' derivation rather than overwrite or mix.
#' @keywords internal
#' @noRd
.has_any_ymd_data <- function(df) {
  if (is.null(df) || ncol(df) == 0L) return(FALSE)
  norm_nms <- .derive_norm_colnames(names(df))
  for (target in .DERIVE_YMD_COLS) {
    hits <- which(norm_nms == target)
    for (i in hits) {
      col <- df[[i]]
      if (any(!is.na(col))) return(TRUE)
    }
  }
  FALSE
}

#' Parse a Date-like column strictly.
#'
#' Dispatches by class:
#'   * Date                 -> as-is
#'   * POSIXct / POSIXlt    -> as.Date()
#'   * character            -> strict ISO 8601 regex + as.Date()
#'   * numeric              -> Excel serial in allowed range + as.Date()
#'   * anything else        -> all NA
#'
#' Returns list(date_vec = <Date vector same length as x>,
#'              unparseable_mask = <logical>,
#'              parser = <one of "date", "posix", "iso8601",
#'                        "excel_serial", "unsupported">).
#'
#' `unparseable_mask` does NOT include rows where the input was already NA
#' - those rows were never parseable to begin with. It marks rows where
#' the input carried data that the strict parser rejected.
#' @keywords internal
#' @noRd
.parse_date_strict <- function(x) {
  n <- length(x)
  input_na <- is.na(x) |
    (is.character(x) & !nzchar(trimws(as.character(x))))

  if (inherits(x, "Date")) {
    return(list(date_vec = x, unparseable_mask = rep(FALSE, n),
                parser = "date"))
  }
  if (inherits(x, "POSIXct") || inherits(x, "POSIXlt")) {
    # Keep the timestamp's own time zone when reducing it to a Date. as.Date()
    # on a POSIXct uses UTC by default and shifts the day for any timestamp
    # whose local date differs from its UTC date. E.g., "2021-11-01 23:00:00" in
    # America/New_York is 2021-11-02 03:00 in UTC, so the default gives Nov 2
    # (wrong), while tz = "America/New_York" gives Nov 1, the day the submitter
    # entered. A missing or empty time zone is treated as UTC, as readxl does
    # for date cells.
    tz_x <- attr(x, "tzone")
    if (is.null(tz_x) || !nzchar(tz_x[1])) tz_x <- "UTC"
    return(list(date_vec = as.Date(x, tz = tz_x[1]),
                unparseable_mask = rep(FALSE, n),
                parser = "posix"))
  }
  if (is.character(x)) {
    raw <- trimws(x)
    matches_iso <- grepl(.DERIVE_ISO_DATE_PATTERN, raw)
    out <- rep(as.Date(NA), n)
    parsed_idx <- which(matches_iso)
    if (length(parsed_idx)) {
      out[parsed_idx] <- suppressWarnings(as.Date(raw[parsed_idx]))
    }
    # Unparseable: had input data but no ISO match OR match failed to parse.
    unparseable <- !input_na & is.na(out)
    return(list(date_vec = out, unparseable_mask = unparseable,
                parser = "iso8601"))
  }
  if (is.numeric(x)) {
    in_range <- !is.na(x) &
      x >= .DERIVE_EXCEL_SERIAL_RANGE[1] &
      x <= .DERIVE_EXCEL_SERIAL_RANGE[2]
    out <- rep(as.Date(NA), n)
    if (any(in_range)) {
      out[in_range] <- as.Date(x[in_range],
                                origin = .DERIVE_EXCEL_ORIGIN)
    }
    unparseable <- !input_na & is.na(out)
    return(list(date_vec = out, unparseable_mask = unparseable,
                parser = "excel_serial"))
  }

  # Anything else (factor without explicit handling, list, etc.): bail.
  # Callers treat this as "all unparseable".
  list(date_vec = rep(as.Date(NA), n),
       unparseable_mask = !input_na,
       parser = "unsupported")
}

#' Build a short sample-of-dates string for the transformation-log
#' `sample` field. Takes the first ~5 successfully-parsed dates, formatted
#' as ISO strings, semicolon-joined.
#' @keywords internal
#' @noRd
.derive_sample_string <- function(date_vec, n = 5L) {
  ok <- !is.na(date_vec)
  if (!any(ok)) return(NA_character_)
  picks <- utils::head(date_vec[ok], n)
  paste(format(picks, "%Y-%m-%d"), collapse = "; ")
}


# =============================================================================
# PUBLIC API
# =============================================================================

#' Derive YEAR / MONTH / DAY columns from a single Date column on one sheet.
#'
#' Follows the rules in the Section 2 header above. Writes exactly one
#' transformation record when the components are derived and when derivation is
#' skipped as ambiguous; the other skip paths write none, since there is nothing
#' to report.
#'
#' @param df          A data.frame (a single TS-shaped sheet).
#' @param sheet       Sheet name (for the transformation record + messages).
#' @param identifier  Dataset identifier (for the transformation record).
#'                    Pass NULL to skip the transformation-log call (useful
#'                    for isolated testing).
#' @return A list:
#'   * `df`              possibly-augmented data.frame
#'   * `status`          one of "derived", "skipped_has_ymd",
#'                       "skipped_no_date", "skipped_ambiguous",
#'                       "skipped_not_ts"
#'   * `n_parsed`        rows successfully parsed into a Date (status
#'                       "derived" only; 0 otherwise)
#'   * `n_unparseable`   rows with non-NA input that the strict parser
#'                       rejected (status "derived" only; 0 otherwise)
#'   * `sample`          semicolon-joined sample of parsed dates, or
#'                       NA_character_
#'   * `date_col`        the original-case Date column name used
#'                       (NA if none)
#' @noRd
derive_date_components <- function(df, sheet, identifier = NULL) {
  result <- function(df, status,
                      n_parsed = 0L, n_unparseable = 0L,
                      sample = NA_character_, date_col = NA_character_) {
    list(df = df, status = status,
         n_parsed = as.integer(n_parsed),
         n_unparseable = as.integer(n_unparseable),
         sample = sample, date_col = date_col)
  }

  if (is.null(df) || !is.data.frame(df) || ncol(df) == 0L) {
    return(result(df, "skipped_not_ts"))
  }

  # --- Gate 1: is this a TS-shaped sheet at all? ---------------------------
  # is_timeseries_sheet() (assemble_bexis.R) accepts a sheet that has a
  # Raw_data_identifier column and a TIME-like column. A sheet that uses a
  # synonym for Raw_data_identifier is not accepted here (see
  # try_accept_timeseries_synonyms). Other sheets, such as Metadata and People,
  # are out of scope.
  is_ts <- FALSE
  if (exists("is_timeseries_sheet", mode = "function")) {
    is_ts <- isTRUE(is_timeseries_sheet(df))
  } else {
    # Fallback for when is_timeseries_sheet() is not available (e.g., when this
    # file is loaded without assemble_bexis.R): a looser test that needs at
    # least 3 columns and one whose name starts with TIME, and does not look for
    # a Raw_data_identifier column.
    if (ncol(df) >= 3L) {
      nms <- .derive_norm_colnames(names(df))
      if (any(grepl("^TIME", nms))) is_ts <- TRUE
    }
  }
  if (!is_ts) return(result(df, "skipped_not_ts"))

  # --- Gate 2: submitter already has Y/M/D data? skip unconditionally -----
  if (.has_any_ymd_data(df)) {
    return(result(df, "skipped_has_ymd"))
  }

  # --- Gate 3: find the Date column ---------------------------------------
  dc <- .find_date_column(df)
  if (dc$status == "none") return(result(df, "skipped_no_date"))

  if (dc$status == "ambiguous") {
    cand_names <- dc$names
    if (!is.null(identifier) &&
        exists("record_transformation", mode = "function")) {
      record_transformation(
        identifier = identifier,
        stage      = "derive_date_components",
        kind       = "coerce_value",
        sheet      = sheet,
        column     = paste(cand_names, collapse = ", "),
        original   = paste(sprintf("'%s'", cand_names), collapse = ", "),
        canonical  = NA_character_,
        n_affected = 0L,
        sample     = NA_character_,
        note       = sprintf(paste0("Multiple Date-like columns (%s) ",
                                      "found on sheet '%s'; derivation ",
                                      "skipped to avoid guessing. Rename ",
                                      "all but one, or provide YEAR/MONTH/",
                                      "DAY directly."),
                              paste(sprintf("'%s'", cand_names),
                                    collapse = ", "),
                              sheet)
      )
    }
    message(sprintf(
      "  [%s::%s] skipped derivation: multiple Date-like columns (%s).",
      identifier %||% "unknown", sheet,
      paste(cand_names, collapse = ", ")))
    return(result(df, "skipped_ambiguous", date_col = NA_character_))
  }

  # --- Gate 4: parse strictly --------------------------------------------
  date_col <- dc$name
  raw <- df[[date_col]]
  parsed <- .parse_date_strict(raw)
  date_vec <- parsed$date_vec
  n_parsed <- sum(!is.na(date_vec))
  n_unparseable <- sum(parsed$unparseable_mask)

  # Derive Y/M/D as integers; NA where parsing failed. POSIXlt exposes the
  # fields directly as integers - much faster than three format() round-trips
  # when date_vec has millions of rows (TS-scale; 10-30x speedup measured on
  # a 5M-row sheet).
  lt <- as.POSIXlt(date_vec)
  df$YEAR  <- as.integer(lt$year + 1900L)
  df$MONTH <- as.integer(lt$mon  + 1L)
  df$DAY   <- as.integer(lt$mday)

  sample <- .derive_sample_string(date_vec)

  if (!is.null(identifier) &&
      exists("record_transformation", mode = "function")) {
    record_transformation(
      identifier = identifier,
      stage      = "derive_date_components",
      kind       = "derive",
      sheet      = sheet,
      column     = "YEAR, MONTH, DAY",
      original   = sprintf("<Date column: %s; class: %s>",
                             date_col, parsed$parser),
      canonical  = "YEAR, MONTH, DAY",
      n_affected = n_parsed,
      sample     = sample,
      note       = sprintf(paste0("Derived YEAR/MONTH/DAY from column ",
                                    "'%s' on sheet '%s' (parser: %s). %d ",
                                    "of %d rows parsed; %d unparseable. ",
                                    "Submitter did not provide YEAR/MONTH/",
                                    "DAY directly - values were ",
                                    "reconstructed by splitting the Date ",
                                    "column. Please verify before export."),
                            date_col, sheet, parsed$parser,
                            n_parsed, nrow(df), n_unparseable)
    )
  }

  message(sprintf(
    "  [%s::%s] Derived YEAR/MONTH/DAY from '%s' (%s): %d/%d parsed, %d unparseable.",
    identifier %||% "unknown", sheet, date_col, parsed$parser,
    n_parsed, nrow(df), n_unparseable))

  result(df, "derived",
         n_parsed = n_parsed,
         n_unparseable = n_unparseable,
         sample = sample,
         date_col = date_col)
}

#' Batch wrapper: runs derive_date_components() on every sheet of every dataset
#' and returns the updated norm_data.
#'
#' @param norm_data  Named list as held in `norm$data` (per-dataset list of
#'                   per-sheet data.frames).
#' @return The mutated norm_data.
#' @noRd
derive_date_components_batch <- function(norm_data) {
  if (is.null(norm_data) || length(norm_data) == 0L) return(norm_data)

  for (id in names(norm_data)) {
    tryCatch({
    sheets <- norm_data[[id]]
    if (is.null(sheets) || length(sheets) == 0L) next
    for (sname in names(sheets)) {
      res <- derive_date_components(sheets[[sname]], sname, id)
      norm_data[[id]][[sname]] <- res$df
    }
    }, error = function(e) {
      .note_check_error("derive_date_components", id, e)
      warning(sprintf(
      "derive_date_components [%s]: %s (dataset left unchanged)",
      id, conditionMessage(e)))
    })
  }
  norm_data
}


# =============================================================================
# SECTION 3 - CANONICALISE TIMESERIES TIME COLUMN UPSTREAM
# =============================================================================
#
# The time column is canonicalised here in phase_clean, which means it is
# rewritten as "HH:MM:SS" text. Every later consumer of
# `state$norm$data[[id]][[ts]]` (the validators, the B5a and B5b plot helpers,
# the review workbook, plot_timeseries) then sees the same format. It must run
# before the assemble phase. For Excel cells that hold only a time, readxl
# returns a POSIXct anchored to 1899-12-31, and code that does `paste(date,
# as.character(time))` on that produces strings that cannot be parsed and
# silently falls back to midnight. The pivot-time call in assemble_bexis then
# finds mostly canonical data and reports "unchanged" for most rows; it is kept
# as a second safety net.
#
# The structure mirrors the recover_ymd and derive_date_components steps above:
# one function for a single sheet of a single dataset and a batch function that
# walks `norm$data`. The transformation records are aggregated (one per sheet
# and status) to keep the transformations log manageable for timeseries with 8
# million rows.
# =============================================================================


# What the TIME step could and could not read, as submitted.
# canonicalise_time_sheet() sets every TIME cell it cannot read to blank. The
# validators therefore see a blank where the submitter wrote, e.g., '8h30', and
# TS_TIME_UNPARSEABLE, which reads the cleaned column, could never find it. So
# for every timeseries sheet the step notes how many TIME cells it read, how
# many it could not (with a few of those values), and which rows it blanked.
#
# The counts go onto the state as `time_readability`, for TS_TIME_UNPARSEABLE
# (validate_timeseries). The blanked row numbers go to the cadence probe
# (TS_TIME_NOT_DISTINCT), which then does not count these rows as "time of day
# missing"; they are not kept on the state. Only values and row numbers are
# noted, and nothing is read that the step had not read already.
.time_read_env <- new.env(parent = emptyenv())
.time_read_env$readability <- list()
.time_read_env$unreadable  <- list()

# Empty the collector (phase_clean calls it before the TIME step).
#' @noRd
.time_read_reset <- function() {
  .time_read_env$readability <- list()
  .time_read_env$unreadable  <- list()
  invisible(NULL)
}

# Note one sheet: `n_readable` TIME cells were read; the cells in `log` (the
# unparseable and out-of-range rows of canonicalise_time()'s log) could not be.
#' @noRd
.time_read_note <- function(id, sheet, n_readable, log, n_rows) {
  if (is.null(id) || is.na(id) || is.null(sheet) || is.na(sheet)) return(invisible(NULL))
  bad <- if (is.data.frame(log) && nrow(log))
    log[log$status %in% c("unparseable", "out_of_range"), , drop = FALSE] else NULL
  n_bad <- if (is.null(bad)) 0L else nrow(bad)
  .time_read_env$readability[[id]][[sheet]] <- list(
    n_total = as.integer(n_readable + n_bad), n_unreadable = as.integer(n_bad),
    sample = if (n_bad) utils::head(unique(as.character(bad$original)), 5L) else character(0))
  if (n_bad)
    .time_read_env$unreadable[[id]][[sheet]] <- list(n_rows = as.integer(n_rows),
                                                     idx = as.integer(bad$index))
  invisible(NULL)
}

# The two notes, and empty the collector.
#' @noRd
.time_read_take <- function() {
  out <- list(readability = .time_read_env$readability, unreadable = .time_read_env$unreadable)
  .time_read_reset()
  out
}

#' Canonicalise the TIME column of a single TIMESERIES sheet to
#' "HH:MM:SS" character strings.
#'
#' Returns the (possibly mutated) data frame plus a status string for
#' diagnostics. No-op when the sheet has no TIME column or no rows.
#' Records aggregated transformation-log entries when `identifier` is
#' not NA and `record_transformation` is sourced.
#'
#' @param df          Single sheet data.frame.
#' @param sheet       Sheet name (for the transformation log).
#' @param identifier  Dataset identifier (for the transformation log).
#' @return list(df = ..., status = "ok" | "skipped_not_ts" |
#'         "skipped_no_time" | "skipped_empty").
#' @keywords internal
#' @noRd
canonicalise_time_sheet <- function(df, sheet = NA_character_,
                                      identifier = NA_character_) {
  result <- function(df, status) list(df = df, status = status)

  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0L) {
    return(result(df, "skipped_empty"))
  }

  is_ts <- FALSE
  if (exists("is_timeseries_sheet", mode = "function")) {
    is_ts <- isTRUE(is_timeseries_sheet(df))
  }
  if (!is_ts) {
    # Sheets that is_timeseries_sheet() rejects (e.g., those without a
    # Raw_data_identifier column), or every sheet when that function is not
    # available, still count when they have at least 3 columns and one whose
    # name starts with TIME.
    if (ncol(df) >= 3L) {
      nms <- toupper(gsub("[^A-Za-z0-9]+", "_", names(df)))
      if (any(grepl("^TIME", nms))) is_ts <- TRUE
    }
  }
  if (!is_ts) return(result(df, "skipped_not_ts"))

  # Locate the TIME column. Mirrors `.resolve_ts_columns`'s
  # exclude-TIMEZONE-and-friends pattern so we don't grab a non-time
  # column that just happens to start with "TIME".
  norm <- toupper(gsub("\\*$", "", trimws(names(df))))
  time_excludes <- c("TIMEZONE", "TIME_DIFFERENCE", "TIME_DIFF",
                      "TIMEDIFFERENCE", "TIMESTAMP")
  hit <- which(grepl("^TIME($|[^A-Z])", norm) & !norm %in% time_excludes)
  if (length(hit) == 0L) return(result(df, "skipped_no_time"))
  time_col <- names(df)[hit[1L]]

  # Column-level step for TIME stored as integer seconds since midnight. A
  # single value is ambiguous (900 could be "09:00"), so the whole column is
  # judged first. This happens before the per-value function
  # canonicalise_time(), which would read these large integers as out-of-range
  # HH:MM and set them to NA. The step only applies when the spread of the
  # column shows that it cannot be HHMM (see recover_seconds_since_midnight). It
  # is logged like any other TIME fix, and canonicalise_time() then sees
  # "HH:MM:SS" strings that are already canonical, so nothing is logged twice.
  ssm <- if (exists("recover_seconds_since_midnight", mode = "function")) {
    recover_seconds_since_midnight(df[[time_col]])
  } else list(recovered = FALSE)
  if (isTRUE(ssm$recovered)) {
    df[[time_col]] <- ssm$values
    if (!is.na(identifier) && exists("record_transformation", mode = "function")) {
      record_transformation(
        identifier = identifier, stage = "canonicalise_time",
        kind = "canonicalise", sheet = sheet, column = time_col,
        original = "integer seconds since midnight", canonical = "HH:MM:SS",
        n_affected = ssm$n, sample = ssm$sample, note = ssm$detail)
    }
  }

  # Column-level step for TIME stored as an Excel day fraction (0 to 1). A
  # single value is ambiguous (0.5 could be the decimal hour 00:30), so the
  # whole column is judged first. This happens before canonicalise_time(), which
  # would read "0.0104" as an ambiguous two-part dotted value and set it to NA.
  # recover_excel_day_fraction only applies when all values are in [0, 1) and
  # have a real spread. It cannot overlap with the seconds step above (integers
  # above 2359 versus fractions below 1).
  frac <- if (exists("recover_excel_day_fraction", mode = "function")) {
    recover_excel_day_fraction(df[[time_col]])
  } else list(recovered = FALSE)
  if (isTRUE(frac$recovered)) {
    df[[time_col]] <- frac$values
    if (!is.na(identifier) && exists("record_transformation", mode = "function")) {
      record_transformation(
        identifier = identifier, stage = "canonicalise_time",
        kind = "canonicalise", sheet = sheet, column = time_col,
        original = "Excel day-fraction (0..1)", canonical = "HH:MM:SS",
        n_affected = frac$n, sample = frac$sample, note = frac$detail)
    }
  }

  # Column-level step for TIME stored as colon-less HHMM integers (815 means
  # 08:15). A single value is ambiguous (815 could be 8.15 hours), so the whole
  # column is judged first. This happens before canonicalise_time(), which would
  # read these as decimal hours and set every value of 24 or more to NA.
  # recover_hhmm_integer only applies when most values are impossible as decimal
  # hours, so a column of whole hours (0 to 23) is left for the decimal-hour
  # path. It cannot overlap with the two steps above: this step takes integers
  # with a maximum up to 2359, the seconds step takes integers above 2359, and
  # the day-fraction step takes fractions below 1.
  hhmm <- if (exists("recover_hhmm_integer", mode = "function")) {
    recover_hhmm_integer(df[[time_col]])
  } else list(recovered = FALSE)
  if (isTRUE(hhmm$recovered)) {
    df[[time_col]] <- hhmm$values
    if (!is.na(identifier) && exists("record_transformation", mode = "function")) {
      record_transformation(
        identifier = identifier, stage = "canonicalise_time",
        kind = "canonicalise", sheet = sheet, column = time_col,
        original = "colon-less HHMM integer", canonical = "HH:MM:SS",
        n_affected = hhmm$n, sample = hhmm$sample, note = hhmm$detail)
    }
  }

  # Canonicalise + assign back
  ct <- canonicalise_time(df[[time_col]],
                            identifier = if (is.na(identifier)) "unknown"
                                          else identifier)
  df[[time_col]] <- ct$values
  # How many TIME cells were read and how many could not be, as submitted.
  if (!is.na(identifier))
    .time_read_note(identifier, sheet, sum(!is.na(ct$values)), ct$log, nrow(df))

  # Per-status aggregated transformation log entries.
  if (!is.na(identifier) && !is.null(ct$log) && nrow(ct$log) > 0L &&
      exists("record_transformation", mode = "function")) {
    for (st in unique(ct$log$status)) {
      sub <- ct$log[ct$log$status == st, , drop = FALSE]
      sample_str <- if (exists(".format_row_index_sample",
                                mode = "function")) {
                       .format_row_index_sample(sub$index)
                     } else {
                       paste(utils::head(sub$index, 5L), collapse = ", ")
                     }
      rep_note  <- sub$note[1L]
      rep_orig  <- sub$original[1L]
      rep_canon <- sub$canonical[1L]
      record_transformation(
        identifier = identifier,
        stage      = "canonicalise_time",
        kind       = "canonicalise",
        sheet      = sheet,
        column     = time_col,
        original   = if (st == "canonicalised") "various submitter forms"
                      else rep_orig,
        canonical  = if (st == "canonicalised") "HH:MM:SS"
                      else NA_character_,
        n_affected = nrow(sub),
        sample     = sample_str,
        note       = sprintf("status=%s; example: '%s' -> %s%s",
                              st, rep_orig,
                              if (is.na(rep_canon)) "NA"
                                else paste0("'", rep_canon, "'"),
                              if (nzchar(rep_note))
                                paste0("; ", rep_note) else "")
      )
    }
  }

  result(df, "ok")
}


#' Batch entry point: walk `norm$data` and canonicalise the TIME
#' column on every TS sheet of every dataset.
#'
#' In `phase_clean` this runs after the mojibake repair, the LEVELS and
#' LOGGER_TYPE canonicalisation and the recovery or derivation of dates
#' (YEAR/MONTH/DAY and the Metadata START/END dates). TIME does not depend on
#' any of them. It has to run before the duplicate-row collapse and before the
#' TS_VALUE_CONFLICT check, so that both see the same canonical time (see
#' phases.R).
#'
#' @param norm_data  Named list of (identifier -> sheet-list).
#' @return The mutated norm_data.
#' @noRd
canonicalise_time_batch <- function(norm_data) {
  if (is.null(norm_data) || length(norm_data) == 0L) return(norm_data)
  for (id in names(norm_data)) {
    tryCatch({
    sheets <- norm_data[[id]]
    if (is.null(sheets) || length(sheets) == 0L) next
    for (sname in names(sheets)) {
      res <- canonicalise_time_sheet(sheets[[sname]],
                                       sheet = sname,
                                       identifier = id)
      norm_data[[id]][[sname]] <- res$df
    }
    }, error = function(e) {
      .note_check_error("canonicalise_time", id, e)
      warning(sprintf(
      "canonicalise_time [%s]: %s (dataset left unchanged)",
      id, conditionMessage(e)))
    })
  }
  norm_data
}


# =============================================================================
# TIMESERIES DATE-COMPONENT RECOVERY (phase_clean, upstream of validate)
# =============================================================================
#
# Repairs timeseries YEAR/MONTH/DAY columns that are damaged in a way that would
# otherwise drop rows from validation (TS_DATE_USABILITY) or leave them without
# a usable order (TS_TIME_NOT_DISTINCT). In phase_clean it runs after
# recover_metadata_date_components (so the measurement period from the Metadata
# sheet is clean) and before the cadence probe and the validators.
#
# Branches:
#   1. D/M/Y order swap: a row with the year in the DAY column and the day in the YEAR column (e.g., Year = "1", Month = "1", Day = "2022" becomes 2022-01-01).
#   2. Two-digit year confirmed by the Metadata sheet: a Year from 0 to 99 is expanded to the century whose 4-digit year falls in the year span of the Metadata sheet.
#   3. Excel date formatting: a YEAR, MONTH or DAY column that arrived date-formatted (POSIXct or Excel serials) is rebuilt from the value of each column itself.
#
# Rewrites are checked against the dataset's measurement period, and a guess
# outside it is declined. Branch 1 requires a valid calendar date within the
# Metadata START to END span or, when there is no such span, within the range of
# the dataset's own valid dates, both plus or minus .META_DATE_TS_SLACK_DAYS.
# Branches 2 and 3 use the Metadata year span (earliest and latest year plus or
# minus 1); without that span branch 2 does nothing and branch 3 falls back to
# the day-level window of branch 1. When the dataset has neither a Metadata span
# nor any valid date, branches 1 and 3 only require a valid calendar date. Rows
# are changed one by one, and rows that are already valid are never touched.

#' Vectorised, safe Y/M/D -> Date. Uses an EXPLICIT format (so an invalid
#' well-formed string like "2022-02-31" yields NA instead of erroring on
#' Windows) and a round-trip check (so a rollover like Feb 31 -> Mar 3 is
#' rejected, not silently accepted). NA in any component -> NA.
#' @keywords internal
#' @noRd
.safe_ymd_date <- function(y, m, d) {
  y <- suppressWarnings(as.integer(y)); m <- suppressWarnings(as.integer(m))
  d <- suppressWarnings(as.integer(d))
  s  <- sprintf("%04d-%02d-%02d", y, m, d)
  dt <- suppressWarnings(as.Date(s, format = "%Y-%m-%d"))
  valid <- !is.na(dt) & !is.na(y) & !is.na(m) & !is.na(d) &
    as.integer(format(dt, "%Y")) == y &
    as.integer(format(dt, "%m")) == m &
    as.integer(format(dt, "%d")) == d
  valid[is.na(valid)] <- FALSE
  dt[!valid] <- NA
  dt
}

#' Measurement window (Date pair, +/- slack) from a Metadata sheet's
#' START_DATE_* / END_DATE_* components. NULL when unparseable.
#' @keywords internal
#' @noRd
.ts_recover_metadata_window <- function(meta_df) {
  if (is.null(meta_df) || !is.data.frame(meta_df) || ncol(meta_df) == 0L) return(NULL)
  norm <- .recover_norm_colnames(names(meta_df))
  gi <- function(cn) {
    i <- which(norm == cn)[1]
    if (is.na(i)) NULL else suppressWarnings(as.integer(meta_df[[i]]))
  }
  mk <- function(y, m, d) {
    if (is.null(y) || is.null(m) || is.null(d)) return(as.Date(character(0)))
    .safe_ymd_date(y, m, d)
  }
  safe <- function(x, f) { x <- x[!is.na(x)]; if (!length(x)) NA else f(x) }
  starts <- mk(gi("START_DATE_YEAR"), gi("START_DATE_MONTH"), gi("START_DATE_DAY"))
  ends   <- mk(gi("END_DATE_YEAR"),   gi("END_DATE_MONTH"),   gi("END_DATE_DAY"))
  lo <- safe(starts, min); if (is.na(lo)) lo <- safe(ends, min)
  hi <- safe(ends, max);   if (is.na(hi)) hi <- safe(starts, max)
  if (is.na(lo) || is.na(hi)) return(NULL)
  c(as.Date(lo, origin = "1970-01-01") - .META_DATE_TS_SLACK_DAYS,
    as.Date(hi, origin = "1970-01-01") + .META_DATE_TS_SLACK_DAYS)
}

#' Fallback window (Date pair, +/- slack) from the envelope of the dataset's own
#' already-valid TIMESERIES dates across all TS sheets. NULL when none.
#' @keywords internal
#' @noRd
.ts_observed_window <- function(sheets) {
  mins <- as.Date(character(0)); maxs <- as.Date(character(0))
  for (s in sheets) {
    if (!(exists(".has_ymd_ts_columns", mode = "function") &&
          isTRUE(.has_ymd_ts_columns(s)))) next
    sp <- .compute_ts_date_spans(s)
    if (is.null(sp)) next
    mins <- c(mins, do.call(c, lapply(sp, `[[`, "min")))
    maxs <- c(maxs, do.call(c, lapply(sp, `[[`, "max")))
  }
  mins <- mins[!is.na(mins)]; maxs <- maxs[!is.na(maxs)]
  if (!length(mins) || !length(maxs)) return(NULL)
  c(min(mins) - .META_DATE_TS_SLACK_DAYS, max(maxs) + .META_DATE_TS_SLACK_DAYS)
}

#' The year span of the Metadata sheet as c(lo, hi), taken from START_DATE_YEAR
#' and END_DATE_YEAR with one year of slack on each side (only years from 1950
#' to 2100 count). It is used to pick the century of a 2-digit year. NULL when
#' the Metadata sheet gives no usable year, so a 2-digit year is only expanded
#' when the Metadata sheet confirms it.
#' @keywords internal
#' @noRd
.ts_recover_metadata_year_window <- function(meta_df) {
  if (is.null(meta_df) || !is.data.frame(meta_df) || ncol(meta_df) == 0L) return(NULL)
  norm <- .recover_norm_colnames(names(meta_df))
  gy <- function(cn) {
    i <- which(norm == cn)[1]
    if (is.na(i)) return(integer(0))
    v <- suppressWarnings(as.integer(meta_df[[i]]))
    v[!is.na(v) & v >= 1950L & v <= 2100L]
  }
  yrs <- c(gy("START_DATE_YEAR"), gy("END_DATE_YEAR"))
  if (!length(yrs)) return(NULL)
  c(min(yrs) - 1L, max(yrs) + 1L)
}

#' Read one date part (comp = "%Y", "%m" or "%d") from a YEAR, MONTH or DAY cell
#' that may be date-formatted. readxl reads a date-formatted Excel column as
#' POSIXct even when a cell holds a plain integer, so "2" (February) arrives as
#' the date 1900-01-02, whereas a real date arrives as itself. Both cases are
#' recovered, whether the column came as Date/POSIXct or as numeric Excel
#' serials:
#'   * a real date (year 1950 or later, or a serial of 9999 or more): the requested part is read from the date;
#'   * a small integer shown as a date near 1900, or a small number (below 9999): that integer is the original value.
#' The cases cannot be confused: integers up to 2100 become dates before about
#' 1906 (or stay serials up to 2100), and real dates start in 1950 (serials from
#' about 18,000). A real-date serial counts from 1899-12-30. A date before 1950
#' is
#' turned back into an integer by counting from 1899-12-31, which is right below
#' 61
#' (readxl corrects Excel's 1900 leap-year bug there) but one too low from 61
#' on, so a YEAR of 2021 shown as 1905-07-13 comes back as 2020.
#' @keywords internal
#' @noRd
.ts_extract_date_component <- function(x, comp) {
  n <- length(x)
  out <- rep(NA_integer_, n)
  if (inherits(x, c("POSIXct", "POSIXlt", "Date"))) {
    dt <- as.Date(x, tz = "UTC")
    yr <- suppressWarnings(as.integer(format(dt, "%Y")))
    real    <- !is.na(yr) & yr >= 1950L
    phantom <- !is.na(yr) & yr <  1950L   # a small integer readxl mapped into ~1900
    out[real]    <- as.integer(format(dt[real], comp))
    out[phantom] <- as.integer(as.numeric(dt[phantom]) -
                                 as.numeric(as.Date("1899-12-31")))
  } else {
    s     <- suppressWarnings(as.numeric(as.character(x)))
    big   <- !is.na(s) & s >= 9999
    small <- !is.na(s) & s <  9999
    out[small] <- as.integer(round(s[small]))
    if (any(big)) {
      dt <- as.Date(floor(s[big]), origin = .RECOVER_EXCEL_ORIGIN)  # 1899-12-30
      out[big] <- as.integer(format(dt, comp))
    }
  }
  out
}

#' Recover corrupted TIMESERIES Y/M/D on one sheet (see section header).
#' @return list(df, status = "skipped_empty"|"skipped_not_ts"|"no_change"|"ok").
#' @keywords internal
#' @noRd
recover_ts_date_components_sheet <- function(df, window = NULL,
                                             year_window = NULL,
                                             sheet = NA_character_,
                                             identifier = NA_character_) {
  result <- function(df, status) list(df = df, status = status)
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0L)
    return(result(df, "skipped_empty"))
  # Gate on the BARE Y/M/D + RDI columns of a real timeseries sheet -- this
  # (unlike is_timeseries_sheet) never matches the metadata sheet, which uses
  # START_DATE_YEAR / END_DATE_YEAR rather than bare YEAR.
  if (!(exists(".has_ymd_ts_columns", mode = "function") &&
        isTRUE(.has_ymd_ts_columns(df))))
    return(result(df, "skipped_not_ts"))

  norm <- .recover_norm_colnames(names(df))
  yc <- names(df)[which(norm == "YEAR")[1]]
  mc <- names(df)[which(norm == "MONTH")[1]]
  dc <- names(df)[which(norm == "DAY")[1]]

  # A column counts as Excel date-formatted when it is a Date or POSIXct column
  # (readxl reads a fully date-formatted column that way). It also counts when
  # it is a numeric column in which at least 2 cells, and at least 1% of the
  # non-empty cells, are Excel serials (9999 or more). A single stray typo must
  # not make the whole sheet be handled as dates, which would invent a date from
  # it. A text column always returns FALSE without any conversion, since text
  # cannot carry a serial here, which keeps this fast on very large sheets.
  is_dateish <- function(col) {
    if (inherits(col, c("POSIXct", "POSIXlt", "Date"))) return(TRUE)
    if (!is.numeric(col)) return(FALSE)
    nn <- !is.na(col); n <- sum(nn)
    n > 0L && sum(col[nn] >= 9999) >= max(2L, ceiling(0.01 * n))
  }

  y <- suppressWarnings(as.integer(df[[yc]]))
  d <- suppressWarnings(as.integer(df[[dc]]))
  # Quick exit: skip the work of all branches, and the remaining passes over
  # whole columns, when none of the three recoveries can apply. This is the
  # usual case for a clean dataset with millions of rows.
  swap_possible     <- any(!is.na(d) & d >= 1950L & d <= 2100L &
                           !is.na(y) & y >= 1L & y <= 31L)
  twodigit_possible <- !is.null(year_window) && any(!is.na(y) & y >= 0L & y <= 99L)
  date_formatted    <- is_dateish(df[[yc]]) || is_dateish(df[[mc]]) || is_dateish(df[[dc]])
  if (!swap_possible && !twodigit_possible && !date_formatted)
    return(result(df, "no_change"))
  m <- suppressWarnings(as.integer(df[[mc]]))

  in_window <- function(dt) {
    if (is.null(window)) return(!is.na(dt))
    !is.na(dt) & dt >= window[1] & dt <= window[2]
  }
  any_fixed <- FALSE

  # --- Branch 1: D/M/Y column-order swap (year in DAY slot, day in YEAR slot) ---
  # Day in [1950,2100] is impossible for a real day, so a year-range value in the
  # Day column is an unambiguous "year misplaced into the day slot" marker.
  swap <- !is.na(d) & d >= 1950L & d <= 2100L & !is.na(y) & y >= 1L & y <= 31L
  if (any(swap)) {
    cand <- .safe_ymd_date(d, m, y)   # recovered date = (year<-Day, month, day<-Year)
    ok <- swap & in_window(cand)
    if (any(ok)) {
      egn <- utils::head(which(ok), 3L)
      sample_str <- paste(sprintf("Y=%s/M=%s/D=%s -> %s",
                                   y[egn], m[egn], d[egn],
                                   format(cand[egn], "%Y-%m-%d")),
                          collapse = "; ")
      df[[yc]][ok] <- d[ok]      # year <- the value from the Day column
      df[[dc]][ok] <- y[ok]      # day  <- the value from the Year column (Month unchanged)
      any_fixed <- TRUE
      if (!is.na(identifier) && exists("record_transformation", mode = "function")) {
        record_transformation(
          identifier = identifier, stage = "recover_ts_date_components",
          kind = "coerce_value", sheet = sheet,
          column = paste(yc, dc, sep = ", "),
          original = "day/month/year column order (the year was in the Day column)",
          canonical = "year/month/day", n_affected = sum(ok), sample = sample_str,
          note = sprintf(paste0(
            "Swapped the Year and Day values on %d row(s) that stored the date ",
            "in day/month/year order, so the dates read correctly (for example ",
            "%s). Every swapped date was checked to fall within the study's ",
            "measurement period."), sum(ok), sample_str))
      }
      # refresh the local Year/Day vectors so later branches see the fix
      y <- suppressWarnings(as.integer(df[[yc]]))
      d <- suppressWarnings(as.integer(df[[dc]]))
    }
  }

  # --- Branch 2: metadata-confirmed 2-digit year ---
  # A Year from 0 to 99 (a 2-digit year) beside a valid Month and Day is
  # expanded to 20YY or 19YY, whichever lands inside the year span of the
  # Metadata sheet (year_window). The row is declined when there is no span, or
  # when both centuries fall inside it. This is an exception to the general rule
  # against pivoting a 2-digit year, and only for this case, where the Metadata
  # sheet confirms the century.
  if (!is.null(year_window)) {
    two_digit <- !is.na(y) & y >= 0L & y <= 99L &
      !is.na(m) & m >= 1L & m <= 12L & !is.na(d) & d >= 1L & d <= 31L
    if (any(two_digit)) {
      in_yr <- function(yy) yy >= year_window[1] & yy <= year_window[2]
      cA <- 2000L + y; cB <- 1900L + y
      okA <- two_digit & in_yr(cA) & !in_yr(cB) & !is.na(.safe_ymd_date(cA, m, d))
      okB <- two_digit & in_yr(cB) & !in_yr(cA) & !is.na(.safe_ymd_date(cB, m, d))
      chosen <- ifelse(okA, cA, ifelse(okB, cB, NA_integer_))
      fix <- !is.na(chosen)
      if (any(fix)) {
        egn <- utils::head(which(fix), 3L)
        sample_str <- paste(sprintf("%s -> %d", y[egn], chosen[egn]), collapse = "; ")
        df[[yc]][fix] <- chosen[fix]
        any_fixed <- TRUE
        if (!is.na(identifier) && exists("record_transformation", mode = "function")) {
          record_transformation(
            identifier = identifier, stage = "recover_ts_date_components",
            kind = "coerce_value", sheet = sheet, column = yc,
            original = "2-digit year", canonical = "4-digit year",
            n_affected = sum(fix), sample = sample_str,
            note = sprintf(paste0(
              "Expanded a 2-digit year to 4 digits on %d row(s) (for example ",
              "%s), using the study's recorded start and end year to confirm the ",
              "century. Rows where the century was not clear from the study ",
              "period were left unchanged."), sum(fix), sample_str))
        }
        y <- suppressWarnings(as.integer(df[[yc]]))
      }
    }
  }

  # --- Branch 3: per-column datetime extraction (Excel date-formatted Y/M/D) ---
  # When a YEAR/MONTH/DAY column arrives date-formatted (as POSIXct, or with a
  # real share of Excel serials; `date_formatted`, decided above), each part is
  # rebuilt from its own column with .ts_extract_date_component. A real date
  # gives its year, month or day, and a plain integer stays that integer, except
  # that one of 61 or more shown as a date comes back one too low. It is guarded
  # by the year window, or by the day-level window when there is no year window.
  if (date_formatted) {
    ey <- .ts_extract_date_component(df[[yc]], "%Y")
    em <- .ts_extract_date_component(df[[mc]], "%m")
    ed <- .ts_extract_date_component(df[[dc]], "%d")
    cand <- .safe_ymd_date(ey, em, ed)
    # Because the extraction reproduces exactly what Excel shows, it is checked
    # against the Metadata year span (plus or minus 1 year) and not against the
    # stricter day-level window. A logger often records a few months past its
    # declared end date, and the day-level window would wrongly reject those
    # rows. Without a year span, the day-level window is used.
    in_guard <- if (!is.null(year_window)) {
      yy <- suppressWarnings(as.integer(format(cand, "%Y")))
      !is.na(yy) & yy >= year_window[1] & yy <= year_window[2]
    } else in_window(cand)
    fix  <- !is.na(cand) & in_guard
    if (any(fix)) {
      egn <- utils::head(which(fix), 3L)
      sample_str <- paste(format(cand[egn], "%Y-%m-%d"), collapse = "; ")
      # Only the recovered rows are overwritten. A row that is not recovered
      # (outside the year window, or a genuine, pre-existing integer date past
      # the declared period) keeps its original value and is not set to NA.
      keepY <- as.character(df[[yc]])
      keepM <- as.character(df[[mc]])
      keepD <- as.character(df[[dc]])
      df[[yc]] <- ifelse(fix, as.character(ey), keepY)
      df[[mc]] <- ifelse(fix, as.character(em), keepM)
      df[[dc]] <- ifelse(fix, as.character(ed), keepD)
      any_fixed <- TRUE
      if (!is.na(identifier) && exists("record_transformation", mode = "function")) {
        record_transformation(
          identifier = identifier, stage = "recover_ts_date_components",
          kind = "coerce_value", sheet = sheet,
          column = paste(yc, mc, dc, sep = ", "),
          original = "Excel date-formatted Year/Month/Day columns",
          canonical = "year/month/day", n_affected = sum(fix), sample = sample_str,
          note = sprintf(paste0(
            "Rebuilt the date on %d row(s) whose Year, Month and Day columns were ",
            "stored with Excel date formatting, reading each part from its own ",
            "column so the dates match what the file shows (for example %s). Each ",
            "recovered date was checked to fall within the study's measurement ",
            "period."), sum(fix), sample_str))
      }
    }
  }

  result(df, if (any_fixed) "ok" else "no_change")
}

#' Batch driver: TIMESERIES date-component recovery across every dataset / sheet.
#' Resolves one measurement window per dataset (metadata span, else the observed
#' valid-date envelope) and passes it to every TS sheet as the recovery guard.
#' @noRd
recover_ts_date_components_batch <- function(norm_data) {
  if (is.null(norm_data) || length(norm_data) == 0L) return(norm_data)
  for (id in names(norm_data)) {
    tryCatch({
    sheets <- norm_data[[id]]
    if (is.null(sheets) || length(sheets) == 0L) next
    win <- NULL; ywin <- NULL
    for (s in sheets) {
      if (exists(".has_meta_date_group", mode = "function") &&
          isTRUE(.has_meta_date_group(s))) {
        if (is.null(win))  win  <- .ts_recover_metadata_window(s)
        if (is.null(ywin)) ywin <- .ts_recover_metadata_year_window(s)
        if (!is.null(win) && !is.null(ywin)) break
      }
    }
    if (is.null(win)) win <- .ts_observed_window(sheets)
    for (sname in names(sheets)) {
      res <- recover_ts_date_components_sheet(sheets[[sname]], window = win,
                                              year_window = ywin,
                                              sheet = sname, identifier = id)
      norm_data[[id]][[sname]] <- res$df
    }
    }, error = function(e) {
      .note_check_error("recover_ts_date_components", id, e)
      warning(sprintf(
      "recover_ts_date_components [%s]: %s (dataset left unchanged)",
      id, conditionMessage(e)))
    })
  }
  norm_data
}
