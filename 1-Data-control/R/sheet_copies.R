# =============================================================================
# sheet_copies.R
# A sheet given twice. One upload can hold the same sheet twice: in the workbook
# and as a separate file, in two separate files, or as two timeseries sheets of
# one workbook. Before v0.9.97 the loader kept one copy without telling the
# submitter: the workbook's, or both copies for a parquet file, which were then
# packaged twice. It also set a second logger in a file of its own aside as if
# it were a copy.
#
# Which copy is used is the submitter's choice, asked in the upload panel before
# the check. The loader (normalise_structure) uses exactly that copy and the run
# records it (stage "choose_sheet_copy"), so the record of what the submitter
# confirmed and the PDF say which copy was used and that the other was not.
#
# What counts as a second copy. The panel and the loader ask it of the same
# helpers below, so they cannot disagree:
#   * Metadata, People and the three optional sheets: two copies of one sheet
#     that both hold data rows (.sheet_data_rows). A copy with no rows (only a
#     header, or only the template's instruction row) is no copy: the other one
#     fills the sheet.
#   * A timeseries: two copies that share a Raw_data_identifier. A timeseries
#     whose identifiers are all different is another logger, not a copy, and
#     joins the dataset as another timeseries sheet without a question, as it
#     does in one workbook or one parquet. Partial overlap (some identifiers
#     shared, some not) is a copy too: a shared identifier means the same sensor
#     would be read twice, and the question says which loggers only one copy has.
#
# A batch run has no panel. The loader then keeps the copy it read first (the
# workbook's) and records that no choice was made. mdb_config(sheet_copies=) is
# the hook that sets the choice outside the app.
# =============================================================================


#' The sheets a copy can be of: the five the loader reads by their name
#' (upper-cased, as classify_sheets() does), and TIMESERIES, found by columns.
#' Values are the names a submitter reads.
#' @noRd
.COPY_ROLE_LABELS <- c(METADATA = "Metadata", PEOPLE = "People",
                       TIMESERIES = "timeseries",
                       "VEGETATION DATA" = "Vegetation data",
                       "VEGETATION METADATA" = "Vegetation metadata",
                       "SPECIES DETAILS" = "Species details")

#' How many data rows a sheet holds, as the check will see them: the rows with
#' any value, less the rows strip_instruction_rows() removes. Those are the
#' template's instruction row, its own example rows (an exact match, see
#' template_rows.R) and free-text note rows. A sheet with no data rows is no
#' copy, so a sheet holding only template content is filled by a separate file
#' without a question. The upload panel counts a sheet as read. The loader
#' counts it after strip_instruction_rows() has run, which happens before
#' normalise_structure and marks each sheet, so both count the same rows.
#' @noRd
.sheet_data_rows <- function(df) {
  if (is.null(df) || !is.data.frame(df) || !nrow(df) || !ncol(df)) return(0L)
  filled <- Reduce(`|`, lapply(df, function(x) {
    f <- !is.na(x)
    if (is.character(x)) f <- f & nzchar(trimws(x))
    f
  }))
  if (isTRUE(attr(df, "mebr_template_stripped"))) return(as.integer(sum(filled)))
  keep <- filled
  if (isTRUE(filled[1]) && isTRUE(detect_instruction_row(df)$is_instruction))
    keep[1] <- FALSE
  rest <- df[keep, , drop = FALSE]
  # In the order strip_instruction_rows() uses: free-text notes first, then the
  # template's rows. Free-text notes are only looked for on a sheet of 5 to 200
  # rows, as in detect_commentary_rows().
  n <- nrow(rest)
  if (n >= 5L && n <= 200L) rest <- rest[!detect_commentary_rows(rest), , drop = FALSE]
  as.integer(sum(!.template_example_mask(rest)))
}

#' Which sheet a copy is of: the upper-cased name for the five sheets read by
#' name, TIMESERIES for a sheet with the timeseries' columns (and no meta_id,
#' which only Metadata carries), NA for anything else.
#' @noRd
.copy_role <- function(name, df = NULL) {
  nm <- toupper(trimws(as.character(name)))
  if (nm %in% .ROLE_SHEETS_BY_NAME) return(nm)
  if (is.data.frame(df) && .is_appendable_timeseries(df) &&
      !"META_ID" %in% toupper(trimws(gsub("[*]$", "", names(df)))))
    return("TIMESERIES")
  NA_character_
}

#' The identifiers of a timeseries sheet (upper-cased and trimmed, empty ones
#' left out): its Raw_data_identifier column, or an identifier synonym when it
#' has none, as .timeseries_belongs_to() reads them.
#' @noRd
.ts_identifier_set <- function(df) {
  if (!is.data.frame(df) || !ncol(df)) return(character(0))
  nms <- toupper(gsub("[*]$", "", trimws(names(df))))
  idx <- which(grepl("^RAW_DATA_IDENTIFIER", nms))
  if (!length(idx)) idx <- .find_rdi_synonym_cols(df)
  if (!length(idx)) return(character(0))
  v <- unique(toupper(trimws(as.character(df[[idx[1]]]))))
  v[!is.na(v) & nzchar(v)]
}

#' Is this copy pair a second copy? `ids_a`/`ids_b` are .ts_identifier_set()
#' results for a timeseries, `rows_a`/`rows_b` the data rows for any other
#' sheet.
#' @noRd
.is_second_copy <- function(role, rows_a = 0L, rows_b = 0L,
                            ids_a = character(0), ids_b = character(0)) {
  if (identical(role, "TIMESERIES")) return(length(intersect(ids_a, ids_b)) > 0L)
  isTRUE(rows_a > 0L) && isTRUE(rows_b > 0L)
}


# ---- The choice, as the loader is given it ------------------------------------
# mdb_config(sheet_copies=) takes a list of choices, one per sheet given twice:
#
#   list(id   = "Alps",                   # the dataset; NULL or NA = any
#        role = "PEOPLE",                 # a name of .COPY_ROLE_LABELS
#        keep = list(kind = "file", label = "people.csv", rows = 5),
#        drop = list(kind = "sheet", sheet = "People",
#                    label = "the People sheet in Alps.xlsx", rows = 4))
#
# `kind` says where the copy is:
#   "sheet"     a sheet of the dataset's workbook, named by `sheet`; the loader
#               leaves it out when it reads the workbook;
#   "file"      a separate file named for the role (PEOPLE_Alps.csv), which the
#               loader leaves out when it arrives;
#   "unstaged"  a file that was never handed to the run (the app does not stage
#               the copy the submitter did not pick), so there is nothing to
#               leave out and the run only records it.
# `label` and `rows` are only the words the record uses. A choice made outside
# the app may leave them out, and the loader then uses its own words.

#' Check and tidy mdb_config(sheet_copies=). Returns a list of choices, or NULL.
#' @noRd
.mdb_check_sheet_copies <- function(x) {
  if (is.null(x) || !length(x)) return(NULL)
  bad <- function(why) stop(paste0("`sheet_copies` ", why, " See ?mdb_config."),
                            call. = FALSE)
  if (!is.list(x) || is.data.frame(x)) bad("must be a list of choices.")
  side <- function(s, nm) {
    if (!is.list(s) || is.null(s$kind) ||
        !s$kind %in% c("sheet", "file", "unstaged"))
      bad(sprintf("needs `%s$kind`, one of \"sheet\", \"file\" or \"unstaged\".", nm))
    if (identical(s$kind, "sheet") &&
        (is.null(s$sheet) || !is.character(s$sheet) || !nzchar(s$sheet)))
      bad(sprintf("needs `%s$sheet`, the sheet's name, where `%s$kind` is \"sheet\".",
                  nm, nm))
    list(kind = s$kind,
         sheet = if (is.null(s$sheet)) NA_character_ else as.character(s$sheet)[1],
         label = if (is.null(s$label)) NA_character_ else as.character(s$label)[1],
         rows = if (is.null(s$rows)) NA_integer_ else suppressWarnings(as.integer(s$rows)[1]))
  }
  lapply(x, function(ch) {
    if (!is.list(ch)) bad("must be a list of choices.")
    role <- toupper(trimws(as.character(ch$role %||% "")))
    if (!role %in% names(.COPY_ROLE_LABELS))
      bad(sprintf("has a choice for '%s', which is not one of %s.", ch$role %||% "",
                  paste(names(.COPY_ROLE_LABELS), collapse = ", ")))
    list(id = if (is.null(ch$id) || !length(ch$id)) NA_character_ else as.character(ch$id)[1],
         role = role, keep = side(ch$keep, "keep"), drop = side(ch$drop, "drop"))
  })
}

#' A choice's identity, for the resume guard (a different choice is a different
#' load, so a re-check or a build cannot resume across it).
#' @noRd
.sheet_copies_signature <- function(x) {
  if (!length(x)) return(character(0))
  sort(vapply(x, function(ch) paste(ch$id %||% NA, ch$role,
                                    ch$keep$kind, ch$keep$sheet %||% NA,
                                    ch$drop$kind, ch$drop$sheet %||% NA,
                                    ch$keep$label %||% NA, ch$drop$label %||% NA,
                                    sep = "|"), character(1)))
}


# ---- What the run says about it -----------------------------------------------

#' A copy as a reader names it: a workbook sheet by its sheet and file, a file
#' by its name.
#' @noRd
.copy_label <- function(file, sheet = NA_character_, multi = FALSE) {
  if (isTRUE(multi) && !is.na(sheet) && nzchar(sheet))
    sprintf("the '%s' sheet in %s", sheet, file)
  else file
}

#' "(4 rows)", or "" when the count is not known.
#' @noRd
.copy_rows_txt <- function(n) {
  if (length(n) != 1L || is.na(n)) return("")
  sprintf(" (%s row%s)", format(n, big.mark = ","), if (n == 1L) "" else "s")
}

#' One resolved copy, as the loader made it: what was used, what was not, and
#' whether the submitter chose it or the run kept the first copy.
#' @noRd
.copy_used_entry <- function(id, role, kept_label, kept_rows, dropped_label,
                             dropped_rows, by = c("submitter", "default"),
                             identical = FALSE, dropped_file = NA_character_) {
  list(id = id, role = role, kept = kept_label, kept_rows = kept_rows,
       dropped = dropped_label, dropped_rows = dropped_rows,
       by = match.arg(by), identical = isTRUE(identical),
       dropped_file = dropped_file)
}

#' The transformation record of each resolved copy. Called by phase_clean right
#' after it resets the log (the loader runs before that reset), so the records
#' stand in section 5 of the report, in the transformations CSV and in the
#' review workbook, and section 6 can mark the submitter's choice as applied.
#' @noRd
.record_sheet_copies <- function(used) {
  for (u in used %||% list()) {
    if (is.null(u$id) || is.na(u$id)) next
    lab <- .COPY_ROLE_LABELS[[u$role]] %||% u$role
    sheet_word <- if (identical(u$role, "TIMESERIES")) "timeseries" else
      sprintf("%s sheet", lab)
    note <- if (identical(u$by, "submitter")) {
      sprintf(paste("Used %s%s as the %s, as the submitter chose in the app.",
                    "%s%s gives the same sheet and was not used."),
              u$kept, .copy_rows_txt(u$kept_rows), sheet_word,
              .copy_cap(u$dropped), .copy_rows_txt(u$dropped_rows))
    } else {
      sprintf(paste("The %s was given twice: %s%s and %s%s.%s With no choice made,",
                    "we used the copy read first, %s. %s was not used."),
              sheet_word, u$kept, .copy_rows_txt(u$kept_rows),
              u$dropped, .copy_rows_txt(u$dropped_rows),
              if (isTRUE(u$identical)) " The two copies are identical." else "",
              u$kept, .copy_cap(u$dropped))
    }
    record_transformation(u$id, stage = "choose_sheet_copy", kind = "drop_sheet",
      sheet = if (identical(u$role, "TIMESERIES")) "TIMESERIES" else lab,
      original = u$dropped, canonical = u$kept,
      n_affected = if (is.na(u$dropped_rows %||% NA)) 1L else as.integer(u$dropped_rows),
      note = note)
  }
  invisible(NULL)
}

#' A label at the start of a sentence: "the 'People' sheet" -> "The 'People' sheet".
#' @noRd
.copy_cap <- function(x) {
  x <- as.character(x)
  ifelse(startsWith(x, "the "), paste0("The", substring(x, 4L)), x)
}

#' The input files of a run, less those whose copy of a sheet given twice was
#' not used. Only these are copied into the package as source files and named as
#' raw data in the report.
#' @noRd
.mdb_used_paths <- function(state) {
  p <- state$paths %||% character(0)
  setdiff(p, state$unused_paths %||% character(0))
}
