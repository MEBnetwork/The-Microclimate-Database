# =============================================================================
# headerless_text_columns.R
#
# A column without a header on a timeseries sheet, in which no filled cell reads
# as a number, is not a sensor but a note. It is left out in the clean step,
# early enough that the cross-reference check, the pivot, the copied-series
# check and the value checks never see it. The submitter is told by the Adjusted
# finding TS_HEADERLESS_TEXT_COLUMNS_REMOVED, one for each sheet.
#
# Why: the Excel reader now reads the cells below row 1,000 (.XLSX_GUESS_MAX).
# Before that, a headerless column holding only a few short words far down the
# sheet (readxl names such a column, e.g., "...15") was never read, so it was
# not a sensor. Read now, it counted as a sensor column without a Metadata row,
# and the file failed on the Critical CROSSREF_RDI_MULTISENSOR_UNRESOLVED.
#
# The rule, and its edges:
#   - a timeseries sheet is one that find_ts_sheets() finds: it has a
#     Raw_data_identifier column and is not the Metadata sheet;
#   - a column has no header when its name is empty or missing, or is the name
#     a reader gives to a blank header (e.g., "...15", "X__2", "Unnamed: 4").
#     A duplicated header (e.g., "Temp...5") counts as a header;
#   - only a text column is a candidate. A column the reader typed as numbers,
#     dates or logicals is left alone;
#   - no filled cell reads as a number. A cell is read the way the app's
#     decimal-comma recovery reads it: the comma is swapped for a dot, then
#     as.numeric() is applied. So "7,5" is a number and the column is kept;
#   - and not every filled cell is a placeholder. Placeholders are NA, N/A, -, NaN, empty and the other words normalise_na_sentinels_one() reads as missing (.NA_SENTINELS). A column of placeholders only is not touched here: it is dropped as empty elsewhere.
#
# The Your file tab does not show timeseries sheets, so there are no per-row
# lines. The record in the transformations log (stage drop_headerless_text_cols)
# holds the column name, the number of filled cells and the first five rows with
# a filled cell. It never holds the words themselves, because the log is written
# out and printed. The glossary entry for the finding is in flags.R.
# =============================================================================


#' The words that stand for "nothing here", in lower case: the app's NA sentinels,
#' the reader's own NA strings, a dash and the empty string.
#' @noRd
.headerless_placeholders <- function() {
  tolower(unique(c(.NA_SENTINELS, .na_strings, "-", "")))
}

#' Is this column name the name of a column without a header?
#' @param nm Character vector of column names.
#' @return Logical vector.
#' @noRd
.is_blank_header <- function(nm) {
  nm <- as.character(nm)
  s <- trimws(nm)
  is.na(nm) | !nzchar(s) |
    grepl("^[.]{3}[0-9]+$|^X__[0-9]+$|^Unnamed: ?[0-9]+$", s)
}

#' Does this column hold text and no number, with at least one cell that is not a
#' placeholder?
#' @param x A column.
#' @return TRUE when the column is one to leave out.
#' @noRd
.headerless_text_only <- function(x) {
  if (!is.character(x)) return(FALSE)
  v <- unique(x[!is.na(x)])
  if (!length(v)) return(FALSE)
  v <- trimws(v)
  v <- v[!(tolower(v) %in% .headerless_placeholders())]
  if (!length(v)) return(FALSE)
  as_num <- suppressWarnings(as.numeric(chartr(",", ".", v)))
  all(is.na(as_num))
}

#' The finding's line for one sheet.
#' @param n     Number of columns left out of the sheet.
#' @param sheet Sheet name.
#' @noRd
.headerless_note <- function(n, sheet) {
  if (n == 1L)
    return(sprintf(paste("We left out 1 column without a header on your %s sheet.",
                         "It holds only text, such as notes, and no measurements."), sheet))
  sprintf(paste("We left out %s columns without a header on your %s sheet.",
                "They hold only text, such as notes, and no measurements."),
          format(n, big.mark = ","), sheet)
}

#' The finding's How to fix for one sheet: the glossary's text for several
#' columns, the singular for one.
#' @param n Number of columns left out of the sheet.
#' @noRd
.headerless_fix <- function(n) {
  if (n == 1L)
    return(paste("Nothing to do; if this column holds measurements, please give it a",
                 "header and upload your file again."))
  paste("Nothing to do; if these columns hold measurements, please give them a",
        "header and upload your file again.")
}

#' Leave out, on each time series sheet of one dataset, the columns without a
#' header that hold only text.
#'
#' @param sheets     Named list of data.frames (one dataset).
#' @param identifier Dataset id for the transformation log.
#' @return list(sheets, n_dropped, per_sheet (named integer: columns left out of
#'   each sheet), flags (the Adjusted finding, one row for each sheet; 0 rows when
#'   none)).
#' @noRd
drop_headerless_text_columns <- function(sheets, identifier = NULL) {
  empty_flags <- make_flag("ADJUSTED", "x", NA_character_, "x", "x")[0L, , drop = FALSE]
  res <- list(sheets = sheets, n_dropped = 0L, per_sheet = integer(0), flags = empty_flags)
  if (!is.list(sheets) || !length(sheets)) return(res)
  ts_names <- intersect(find_ts_sheets(sheets), names(sheets))
  for (sn in ts_names) {
    df <- sheets[[sn]]
    blank <- which(.is_blank_header(names(df)))
    if (!length(blank)) next
    hit <- blank[vapply(blank, function(j) .headerless_text_only(df[[j]]), logical(1))]
    if (!length(hit)) next
    if (!is.null(identifier) && exists("record_transformation", mode = "function")) {
      for (j in hit) {
        filled <- which(!is.na(df[[j]]))
        record_transformation(
          identifier = identifier, stage = "drop_headerless_text_cols", kind = "drop_column",
          sheet = sn, column = names(df)[j],
          original = "a column without a header that holds only text",
          canonical = NA_character_, n_affected = length(filled),
          sample = paste(utils::head(filled, 5L), collapse = ";"),
          note = .headerless_note(1L, sn))
      }
    }
    sheets[[sn]] <- df[, -hit, drop = FALSE]
    res$per_sheet[sn] <- length(hit)
    res$n_dropped <- res$n_dropped + length(hit)
    rm(df)
  }
  res$sheets <- sheets
  if (res$n_dropped == 0L) return(res)

  fl <- lapply(names(res$per_sheet), function(sn) {
    n <- res$per_sheet[[sn]]
    make_flag("ADJUSTED", "headerless_text_columns_removed", NA_character_,
              .headerless_note(n, sn), .headerless_fix(n))
  })
  res$flags <- do.call(rbind, fl)
  message(sprintf("  [%s] left out %d column(s) without a header that hold only text.",
                  identifier %||% "unknown", res$n_dropped))
  res
}

#' Run drop_headerless_text_columns() across every dataset. Returns
#' list(norm_data, results); `results` feeds the validator-results channel
#' (merged into sl_results in phase_validate) so the Adjusted finding reaches the
#' report, _FLAGS.csv and BATCH_SUMMARY.
#' @noRd
drop_headerless_text_columns_batch <- function(norm_data) {
  results <- list()
  if (is.null(norm_data) || length(norm_data) == 0L)
    return(list(norm_data = norm_data, results = results))
  empty_pr <- data.frame(row = integer(0), detail = character(0), stringsAsFactors = FALSE)
  for (id in names(norm_data)) {
    tryCatch({
      sheets <- norm_data[[id]]
      if (!is.list(sheets) || length(sheets) == 0L) next
      out <- drop_headerless_text_columns(sheets, identifier = id)
      if (out$n_dropped > 0L) {
        norm_data[[id]] <- out$sheets
        results[[id]] <- list(flags = out$flags, per_row = empty_pr)
      }
    }, error = function(e) {
      .note_check_error("drop_headerless_text_columns", id, e)
      warning(sprintf(
        "drop_headerless_text_columns [%s]: %s (dataset left unchanged)",
        id, conditionMessage(e)))
    })
  }
  list(norm_data = norm_data, results = results)
}
