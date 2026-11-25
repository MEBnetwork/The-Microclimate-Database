# =============================================================================
# validate_date_order.R
#
# Cross-column check on the Metadata sheet: on each row where the start and end
# dates both have a number for year, month and day, the end date must not be
# before the start date. A violation is Major: the dataset gets one finding that
# gives the number of rows and shows up to five of them, and each row gets its
# own record.
#
# Each year, month and day is checked by validate_schema (YEAR and RANGE types).
# This check does not repeat that: it skips rows where any of the six parts is
# empty or not a number, and only compares the two dates. A decimal such as 3.5
# is cut to 3 (see .do_to_int()). If one of the six columns is missing, it
# reports nothing, because the schema check already reports that.
#
# It runs in phase_validate after validate_schema and before the verdict is set.
# Its results are added to the combined `sl_results` list with
# merge_sh_into_sl(), as for validate_sensor_height and
# validate_soil_moisture_unit.
# =============================================================================


.DO_START_COLS <- c("START_DATE_YEAR", "START_DATE_MONTH", "START_DATE_DAY")
.DO_END_COLS   <- c("END_DATE_YEAR",   "END_DATE_MONTH",   "END_DATE_DAY")

#' An empty data frame with the seven columns of the per-row results (sheet,
#' row, column, flag_code, severity, detail, rdi). It is returned when there is
#' nothing to report and by the batch error path, so that merge_sh_into_sl() can
#' always bind the per-row part.
#' @keywords internal
#' @noRd
.do_empty_per_row <- function() {
  data.frame(sheet = character(0), row = integer(0), column = character(0),
             flag_code = character(0), severity = character(0),
             detail = character(0), rdi = character(0),
             stringsAsFactors = FALSE)
}

#' Converts a column to integer where possible and to NA otherwise. Whitespace
#' is trimmed, and "", "NA", "N/A" and "NONE" (in any capitals) become NA.
#' @keywords internal
#' @noRd
.do_to_int <- function(x) {
  s <- trimws(as.character(x))
  s[s == "" | toupper(s) %in% c("NA", "N/A", "NONE")] <- NA_character_
  n <- suppressWarnings(as.integer(s))
  # Meant to turn anything that is not a whole number into NA. as.integer()
  # gives NA for text that is not a number, but it truncates "3.5" to 3 instead
  # of rejecting it.
  bad <- !is.na(s) & is.na(n)
  n[bad] <- NA_integer_
  n
}

#' Packs year, month and day into one integer so that two dates can be compared
#' in time order. The result is NA where any of the three is NA. It does not
#' check that the date exists (e.g., 31 February): validate_schema is the
#' authority on what is valid.
#' @noRd
.do_pack <- function(y, m, d) {
  valid <- !is.na(y) & !is.na(m) & !is.na(d)
  out <- rep(NA_integer_, length(y))
  out[valid] <- y[valid] * 10000L + m[valid] * 100L + d[valid]
  out
}


#' Validate that END_DATE >= START_DATE on each METADATA row.
#'
#' @param sheets  Named list (one dataset). Must include a "Metadata"
#'                sheet or equivalent.
#' @return list(flags = data.frame, per_row = data.frame).
#' @noRd
validate_date_order <- function(sheets) {

  empty_flags   <- data.frame(severity = character(), flag = character(),
                               column = character(), description = character(),
                               suggestion = character(), stringsAsFactors = FALSE)
  # per_row must have the seven columns of the sl_results per-row schema: sheet,
  # row, column, flag_code, severity, detail and rdi. merge_sh_into_sl() binds
  # it with the per-row results of the other checks, e.g., sensor height and
  # logger type. A data frame with fewer columns would make that bind fail and
  # stop phase_validate for the whole batch.
  # per_row_issues::.per_row_from_result() reads the same six named columns; rdi
  # is local to each producing check.
  empty_per_row <- .do_empty_per_row()
  empty <- list(flags = empty_flags, per_row = empty_per_row)

  if (!is.list(sheets)) return(empty)
  meta_nm <- grep("^metadata$", names(sheets), ignore.case = TRUE, value = TRUE)[1]
  if (is.na(meta_nm)) return(empty)
  meta <- sheets[[meta_nm]]
  if (!is.data.frame(meta) || nrow(meta) == 0L) return(empty)

  # If any of the six date columns is missing, nothing is checked: the schema
  # check already reports that as a REQUIRED error, so this would only repeat
  # it.
  names_u <- toupper(names(meta))
  needed  <- c(.DO_START_COLS, .DO_END_COLS)
  if (!all(needed %in% names_u)) return(empty)
  pick <- function(col) .do_to_int(meta[[which(names_u == col)[1]]])

  sy <- pick("START_DATE_YEAR");  sm <- pick("START_DATE_MONTH")
  sd <- pick("START_DATE_DAY");   ey <- pick("END_DATE_YEAR")
  em <- pick("END_DATE_MONTH");   ed <- pick("END_DATE_DAY")

  start_pack <- .do_pack(sy, sm, sd)
  end_pack   <- .do_pack(ey, em, ed)

  # Only compare rows where both sides are fully populated. Partially-
  # populated rows are schema errors, not ordering errors.
  both_known <- !is.na(start_pack) & !is.na(end_pack)
  if (!any(both_known)) return(empty)

  bad_rows <- which(both_known & end_pack < start_pack)
  if (length(bad_rows) == 0L) return(empty)

  # Build per-row detail for the PDF error table. Prefer RDI label when
  # the column is present; fall back to a row-number string otherwise.
  rdi_col <- grep("^raw[_. ]data[_. ]ident", names(meta),
                   ignore.case = TRUE, value = TRUE)[1]
  labels  <- if (!is.na(rdi_col)) trimws(as.character(meta[[rdi_col]]))
             else sprintf("row %d", seq_len(nrow(meta)))
  details <- sprintf("%s: start=%04d-%02d-%02d, end=%04d-%02d-%02d",
                      labels[bad_rows],
                      sy[bad_rows], sm[bad_rows], sd[bad_rows],
                      ey[bad_rows], em[bad_rows], ed[bad_rows])
  # The per-row records name all six date columns, spelled as in the submitted
  # sheet, so that the Your file tab can outline their cells and show their
  # values. The finding itself keeps the column label "START_DATE / END_DATE".
  six <- paste(names(meta)[match(c(.DO_START_COLS, .DO_END_COLS), names_u)], collapse = ", ")
  per_row <- data.frame(
    sheet     = meta_nm,
    row       = as.integer(bad_rows),
    column    = six,
    flag_code = "DATE_ORDER_INVALID",
    severity  = "MAJOR",
    detail    = details,
    rdi       = labels[bad_rows],
    stringsAsFactors = FALSE)

  n_bad <- length(bad_rows)
  show_n <- min(5L, n_bad)
  sample_str <- paste(details[seq_len(show_n)], collapse = "; ")
  if (n_bad > show_n)
    sample_str <- sprintf("%s; ... (%d more)", sample_str, n_bad - show_n)

  flag <- make_flag(
    "MAJOR", "date_order_invalid", "START_DATE / END_DATE",
    sprintf("%d Metadata row(s) have END_DATE before START_DATE: %s. Deployment cannot end before it begins; one of the dates is typed wrong.",
            n_bad, sample_str),
    "Verify both dates on the flagged rows; correct the mistyped date in your file and upload it again."
  )
  list(flags = flag, per_row = per_row)
}


#' Batch wrapper.
#' @param norm_data  A `norm$data` list (identifier -> sheet list).
#' @param verbose    Logical; print progress.
#' @return list(results = per-identifier, summary = data.frame)
#' @noRd
validate_date_order_batch <- function(norm_data, verbose = TRUE) {
  results <- list()
  summary_rows <- list()
  for (id in names(norm_data)) {
    if (verbose) message(sprintf("  [date_order] %-40s", id), appendLF = FALSE)
    r <- tryCatch(
      validate_date_order(norm_data[[id]]),
      error = function(e) {
        .note_check_error("validate_date_order", id, e)
        warning(sprintf("validate_date_order [%s]: %s", id, e$message))
        list(flags = data.frame(severity = "CRITICAL", flag = "date_order_error",
                                column = NA_character_,
                                description = paste("Date-order check error:", e$message),
                                suggestion = NA_character_,
                                stringsAsFactors = FALSE),
             per_row = .do_empty_per_row())
      }
    )
    results[[id]] <- r
    summary_rows[[id]] <- data.frame(
      identifier = id,
      n_flags    = nrow(r$flags),
      n_rows     = nrow(r$per_row),
      stringsAsFactors = FALSE
    )
    if (verbose) message(sprintf(" -> %d flag%s",
                                 nrow(r$flags),
                                 if (nrow(r$flags) == 1L) "" else "s"))
  }
  list(results = results,
       summary = do.call(rbind, summary_rows))
}
