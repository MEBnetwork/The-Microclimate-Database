# =============================================================================
# review_workbook.R
#
# Writes the review workbook, `<id>_for_review.xlsx`, for one dataset. It takes
# the per-row findings and the submitter's original sheets, as loaded but with
# the instruction rows removed and before any cleaning. The workbook contains:
#
#   The Summary tab:
#     A verdict banner, an overview line and a table with one row per finding
#     (flag code, sheet and column), coloured by severity (red, orange or
#     yellow). The columns include the flag code, severity, description,
#     sheet, column, an example value, the number of rows affected, sample
#     rows (as Excel numbers them on the sheet's tab) and the suggested
#     action. The submitter sees at a glance, e.g., "72 Major
#     MC_HEIGHT_DOMAIN_MISMATCH findings in METADATA".
#
#   One tab for each of the submitter's sheets. A timeseries sheet is left out
#   for its size.
#     The same structure and columns as the submitter wrote, with two columns
#     appended:
#       _FLAGS_         semicolon-separated list of "FLAG_CODE [column]: detail" entries for this row (no "[column]" when the finding has no column; empty for a clean row)
#       _MAX_SEVERITY_  highest severity for this row (CRITICAL / MAJOR /
#                       MINOR / blank; an automatic correction alone leaves it
#                       blank). The cell is coloured pastel red, orange or
#                       yellow accordingly. The submitter can sort by this
#                       column to see the urgent rows first.
#
# Why xlsx (not parquet or csv): submitters work in Excel. Auto-filter, colour
# coding and sorting by a column are built in there, and the file can be edited
# and sent back without any R or Python tooling.
#
# openxlsx writes the workbook. If it is not installed, writexl is used instead
# (no colour coding and no auto-filter, but the data and the flag columns are
# still there, so the curator can use it).
#
# The workbook is written after the PDF report, by export_annotated_batch()
# (called from phases.R), so it lists the same findings as the report.
# =============================================================================


# The severity levels are defined in flags.R (`.SEVERITY_LEVELS` and
# `.SEVERITY_RANK`), so adding a level or renaming one is a one-line change.

# Excel does not allow the characters `[ ] : * ? / \` in a sheet name, and caps
# its length at 31.
# The regex must run in PCRE mode (perl = TRUE). R's default TRE engine does not
# honour backslash-escaped brackets inside a character class, and it gives no
# error, so without `perl = TRUE` the substitution would not do what is
# intended.
.EXCEL_SHEET_NAME_BAD_CHARS <- "[\\[\\]:*?/\\\\]"
.EXCEL_SHEET_NAME_MAX_LEN   <- 31L

# Excel holds at most 32,767 characters in a cell, and a longer cell makes Excel
# open the workbook with its repair prompt (e.g., a TS_DUPLICATE_SERIES finding
# that lists 380 pairs runs to more than 52,000 characters). So the review
# workbook, and only the workbook, cuts such a cell at a line end
# (.xlsx_cut_cell, below, says where) and adds a closing line that says how much
# is left out (.XLSX_CELL_CUT_LINE). The app, the PDF and _FLAGS.csv (the
# findings file the MDB team gets) keep every line. The closing line's wording
# is one constant, so it can be changed in one place.
.XLSX_CELL_MAX      <- 32767L
.XLSX_CELL_CUT_LINE <- "and %s more, all listed under this finding."

# Cuts one cell's text to fit Excel's limit. It keeps whole lines up to the last
# line end that still leaves room for the closing line, then adds the closing
# line. The closing line gives the number of bullet lines left out, or of all
# lines left out when none of them is a bullet. If even the first line is too
# long for the room, which no finding has, it is cut inside the line and counts
# as left out together with every line after it.
#' @noRd
.xlsx_cut_cell <- function(s, max = .XLSX_CELL_MAX) {
  lines <- strsplit(s, "\n", fixed = TRUE)[[1]]
  # The timeframe lines under a pair's bullet (TS_DUPLICATE_TIMEFRAME, a pair with
  # two or three timeframes) belong to it: the cut never falls before one.
  cont <- grepl("^(First|Second|Third) timeframe: ", lines)
  # A last line under the list of bullets (for TS_DUPLICATE_SERIES, the line
  # that says where the measurements are) is not part of the list, so it is kept
  # after the closing line.
  n0 <- length(lines)
  tail_line <- if (n0 > 2L && !startsWith(lines[n0], .BULLET) &&
                   (startsWith(lines[n0 - 1L], .BULLET) || cont[n0 - 1L]))
    lines[n0]
  if (!is.null(tail_line)) {
    lines <- lines[-n0]
    cont <- cont[-n0]
    max <- max - nchar(tail_line) - 1L
  }
  done <- function(x) if (is.null(tail_line)) x else paste(x, tail_line, sep = "\n")
  n <- length(lines)
  upto <- cumsum(nchar(lines)) + seq_len(n) - 1L
  bullet <- startsWith(lines, .BULLET)
  closing <- function(m)
    sprintf(.XLSX_CELL_CUT_LINE, format(m, big.mark = ",", scientific = FALSE, trim = TRUE))
  # Bullet lines and lines after line k.
  b_after <- sum(bullet) - cumsum(bullet); l_after <- n - seq_len(n)
  # A cut after line k must not leave the next line, a timeframe line, without its bullet.
  can_cut <- c(!cont[-1L], TRUE)
  for (k in rev(seq_len(min(n - 1L, sum(upto <= max))))) {
    if (!can_cut[k]) next
    cl <- closing(if (b_after[k] > 0L) b_after[k] else l_after[k])
    if (upto[k] + 1L + nchar(cl) <= max)
      return(done(paste(c(lines[seq_len(k)], cl), collapse = "\n")))
  }
  cl <- closing(n)
  done(paste(substr(lines[1L], 1L, max - 1L - nchar(cl)), cl, sep = "\n"))
}

# Returns `x` (a data frame or a vector) with every text cell that Excel could
# not hold cut to fit by .xlsx_cut_cell(). All other cells are unchanged.
#' @noRd
.xlsx_fit_cells <- function(x, max = .XLSX_CELL_MAX) {
  fit <- function(v) {
    if (!is.character(v)) return(v)
    long <- which(!is.na(v) & nchar(v, type = "chars", allowNA = TRUE) > max)
    for (i in long) v[i] <- .xlsx_cut_cell(v[i], max)
    v
  }
  if (is.data.frame(x)) {
    for (j in seq_along(x)) x[[j]] <- fit(x[[j]])
    x
  } else fit(x)
}

# Calls openxlsx::writeData() after cutting every cell to Excel's limit. Every
# cell this file writes into the review workbook goes through it.
#' @noRd
.wb_write_data <- function(wb, sheet, x, ...) openxlsx::writeData(wb, sheet, .xlsx_fit_cells(x), ...)
.sanitise_sheet_name <- function(sname) {
  substr(gsub(.EXCEL_SHEET_NAME_BAD_CHARS, "_", sname, perl = TRUE),
         1L, .EXCEL_SHEET_NAME_MAX_LEN)
}

# Returns `name`, or, when an existing tab already has that name in any letter
# case, `name` with "_SHEET" added (then "_SHEET2", ...). Excel, and so
# openxlsx, refuses two tabs whose names differ only in case. The result stays
# within the 31-character limit.
.unique_tab_name <- function(name, taken) {
  taken <- toupper(as.character(taken %||% character(0)))
  cand <- name
  k <- 1L
  while (toupper(cand) %in% taken) {
    suffix <- if (k == 1L) "_SHEET" else sprintf("_SHEET%d", k)
    cand <- paste0(substr(name, 1L, .EXCEL_SHEET_NAME_MAX_LEN - nchar(suffix)), suffix)
    k <- k + 1L
  }
  cand
}

# Converts a sheet name to the upper-case form with underscores that the schema
# uses (e.g., "Vegetation data" becomes VEGETATION_DATA and "Metadata" becomes
# METADATA), so that the same sheet is not listed twice. Submitter files often
# have names like "Metadata", and the validators record findings under the name
# as the submitter wrote it, while the transformations log uses the schema
# names. The workbook applies this wherever a sheet name is displayed or used as
# a key.
#
# NA and empty input pass through unchanged, so the placeholders for "no column"
# and "no sheet" are kept.
.canonical_sheet_name <- function(s) {
  if (length(s) == 0L) return(s)
  s_chr <- as.character(s)
  ifelse(is.na(s_chr) | !nzchar(s_chr),
         s_chr,
         toupper(gsub("(^_+)|(_+$)", "",
                      gsub("[^A-Za-z0-9]+", "_", trimws(s_chr)))))
}


# =============================================================================
# INTERNAL HELPERS
# =============================================================================

#' Reduces a vector of severities to the worst one (CRITICAL > MAJOR > MINOR >
#' ADJUSTED). Returns NA_character_ when none of them is a recognised severity
#' (e.g., empty or blank input).
#' @keywords internal
#' @noRd
.max_severity <- function(sevs) {
  sevs <- sevs[!is.na(sevs) & nzchar(sevs)]
  if (length(sevs) == 0L) return(NA_character_)
  buckets <- vapply(sevs, .severity_bucket, character(1))
  buckets <- buckets[!is.na(buckets)]
  if (length(buckets) == 0L) return(NA_character_)
  for (lvl in .SEVERITY_LEVELS) if (lvl %in% buckets) return(lvl)
  NA_character_
}

#' Extracts up to N distinct offending values from the per-row detail strings.
#'
#' Each validator's per-row detail carries the offending value as the first
#' `'<value>'` token. Examples:
#'   SCHEMA_LEVELS_VIOLATION [Licence]: Values should be in the list: 'CC0'. Allowed: 'CC-BY', 'CC-Zero'
#'   SCHEMA_RANGE_VIOLATION [EPSG]: Values out of range: 'EPSG-4326 [WGS84]'
#'   TIMEZONE_CROSS_REFERENCE_INCONSISTENT [...]: TIMEZONE 'GMT (UTC-5)': ...
#'
#' Only the first token of each detail string is used, because later quoted
#' tokens (e.g., the "Allowed: 'X', 'Y'" suffix on LEVELS violations) are not
#' offending values.
#'
#' Rows that share (flag_code, sheet, column) can have different offending
#' values, each in its own detail string, so the values are de-duplicated across
#' the group. A column flagged for both "RH" and "Snow depth" then reports "RH,
#' Snow depth" rather than just "RH".
#'
#' Returns "" (an empty string, not NA) when no quoted token is found, so the
#' Summary column stays a plain character vector and no NA reaches an Excel
#' cell.
#' @keywords internal
#' @noRd
.extract_example_value <- function(details, max_show = 3L) {
  if (is.null(details) || length(details) == 0L) return("")
  details <- as.character(details)
  details <- details[!is.na(details) & nzchar(details)]
  if (length(details) == 0L) return("")

  # Dedupe detail strings first - a grouped flag often emits identical
  # detail strings across many rows (one per affected row).
  details <- unique(details)

  # A quote mark has no letter or digit on its outer side, while an apostrophe
  # inside a word (e.g., "logger's", "doesn't") does. This prevents an
  # apostrophe from being read as a quote. Otherwise the cell would show the
  # middle of a sentence, e.g., for a finding whose detail is the flag's own
  # description, which contains both.
  tokens <- character(0)
  for (d in details) {
    m <- regmatches(d, regexec("(?<![[:alnum:]])'([^']+)'(?![[:alnum:]])", d,
                               perl = TRUE))[[1]]
    if (length(m) >= 2L) tokens <- c(tokens, m[2])
  }

  tokens <- unique(tokens[nzchar(tokens)])
  if (length(tokens) == 0L) return("")
  if (length(tokens) <= max_show) return(paste(tokens, collapse = ", "))
  paste0(paste(utils::head(tokens, max_show), collapse = ", "),
         sprintf(" (+%d more)", length(tokens) - max_show))
}


# The Excel row that holds the column names on each data tab of the review
# workbook. Both writers put them on the tab's first row (the styled writer
# through this constant, writexl always), so data row k of a sheet, the `row`
# of a per-row record, is Excel row k + 1 of its tab.
.REVIEW_TAB_HEADER_ROW <- 1L

#' The sheets the review workbook writes as tabs, as the Summary names them
#' (canonical), each with the Excel row its column names are on. A sheet with
#' no rows is not written, and a timeseries sheet is never passed in.
#' @param sheets The augmented sheets, keyed by the submitter's sheet name.
#' @return A named integer vector.
#' @keywords internal
#' @noRd
.review_tab_header_rows <- function(sheets) {
  nm <- names(sheets)[vapply(sheets, function(df) is.data.frame(df) && nrow(df) > 0L,
                             logical(1))]
  stats::setNames(rep(.REVIEW_TAB_HEADER_ROW, length(nm)), .canonical_sheet_name(nm))
}

#' The "Sample rows" cell: up to eight rows, numbered as Excel numbers them on
#' the tab that shows the sheet. The data rows are counted from 1 and the tab
#' shows one more (the column names are on its first row), so numbering them as
#' data rows would send a reader to the row above the one meant. A sheet the
#' workbook has no tab for gets no row numbers, since nobody could look them up,
#' and the cell says so. A timeseries sheet is such a sheet, because it is left
#' out for its size.
#' @param rows  The records' `row` values (data rows of the loaded sheet).
#' @param sheet The sheet as the Summary names it (canonical).
#' @param tabs  .review_tab_header_rows() of the workbook, or NULL to read
#'   every sheet as a tab with the column names on .REVIEW_TAB_HEADER_ROW.
#' @param meta_ids The meta_id of each data row of the sheet (the location
#'   findings', .geo_attach_meta_ids), or NULL: each row is then given as
#'   "6 (meta_id 12)", the tab row with the meta_id of that row beside it
#' .
#' @keywords internal
#' @noRd
.summary_sample_rows <- function(rows, sheet, tabs = NULL, meta_ids = NULL) {
  header <- if (is.null(tabs)) .REVIEW_TAB_HEADER_ROW else unname(tabs[sheet])
  if (length(header) != 1L || is.na(header)) return("(sheet not in this workbook)")
  data_rows <- sort(unique(as.integer(rows[!is.na(rows)])))
  rows <- .row_with_meta_id(data_rows, meta_ids, shown = data_rows + as.integer(header))
  out <- paste(utils::head(rows, 8L), collapse = ", ")
  if (length(rows) > 8L) out <- sprintf("%s (+%d more)", out, length(rows) - 8L)
  out
}

# The location findings that list rows, whose "Sample rows" give the meta_id
# beside each row: the codes validate_geo emits per row (.geo_to_per_row).
# GEO_CRS_MISMATCH has no rows.
.GEO_ROW_FLAGS <- c("GEO_RANGE_VIOLATION", "GEO_LATLON_SWAP", "GEO_COUNTRY_MISMATCH",
                    "GEO_SPATIAL_OUTLIER")

#' Builds the Summary tab's data frame from one dataset's per-row findings. It
#' has one row per (flag_code, sheet, column), and one row for each finding that
#' has no row index (several per-sensor findings are folded into one row where
#' the PDF folds them). The rows are sorted by severity: CRITICAL, then MAJOR,
#' then MINOR. A curator sees the sheet, column, an example value and the
#' suggested action at a glance, and only needs to open the data sheet for the
#' full per-row detail.
#' @param tabs The workbook's tabs (.review_tab_header_rows), which give the
#'   "Sample rows" their numbers; NULL reads every sheet as a tab.
#' @param meta_ids The meta_id of each data row of the sheet the location checks
#'   read (.geo_attach_meta_ids), or NULL. The location findings that list rows
#'   (.GEO_ROW_FLAGS) give it beside each sample row; no other finding does.
#' @keywords internal
#' @noRd
.build_summary_df <- function(per_row_one_dataset, tabs = NULL, meta_ids = NULL) {
  # TS_DUPLICATE_SERIES and TS_DUPLICATE_TIMEFRAME are also marked on individual
  # Metadata rows (in the `_FLAGS_` column), while the finding itself is
  # recorded on the timeseries sheet. These row marks are left out here, so the
  # Summary lists the finding once, like every other timeseries finding (sheet
  # TIMESERIES, Sheet-level).
  if (nrow(per_row_one_dataset) > 0L)
    per_row_one_dataset <- per_row_one_dataset[
      !(per_row_one_dataset$flag_code %in% .DUP_FLAG_CODES & !is.na(per_row_one_dataset$row)), ,
      drop = FALSE]
  if (nrow(per_row_one_dataset) == 0L) {
    return(data.frame(
      `Flag code`        = character(0),
      Severity           = character(0),
      Kind               = character(0),
      Source             = character(0),
      Description        = character(0),
      Sheet              = character(0),
      Column             = character(0),
      `Example value`    = character(0),
      `Rows affected`    = character(0),
      `Sample rows`      = character(0),
      `Suggested action` = character(0),
      check.names = FALSE,
      stringsAsFactors = FALSE
    ))
  }

  # Some findings write their own text and advice for this file
  # (.OWN_FIX_FLAGS), and their rows are also located (.crossref_locate_rows).
  # Such a finding is one Summary row: the text and advice come from its
  # sheet-level record, and the count, row numbers and example come from its
  # rows. Without that record, the row would show the glossary's general text.
  #
  # The severity is part of the key, because one flag can have a different text
  # for each severity: TS_DUPLICATE_SERIES is Critical for some pairs and Major
  # for the pairs the submitter answered No, and each of these is its own
  # Summary row with its own rows.
  #
  # The findings in .SUMMARY_LEAD_FLAGS are paired with their rows in the same
  # way, even when the two are on different sheets. For example, the People rows
  # of a meta_id that points nowhere sit under a finding that the Metadata
  # section lists. The species finding has one finding for each column
  # (SPECIES_COMPOSITION, SPECIES_TRAIT), each with its own text, so it is also
  # paired by column (.SUMMARY_LEAD_BY_COLUMN).
  own_key <- function(code, sheet, severity, column = NA_character_)
    paste(code, ifelse(code %in% .SUMMARY_LEAD_FLAGS, "*", sheet),
          toupper(as.character(severity)),
          ifelse(code %in% .SUMMARY_LEAD_BY_COLUMN, normalise_colname(as.character(column)), ""),
          sep = "\u001f")
  own_lead <- list()
  own <- .merges_lead(per_row_one_dataset$flag_code)
  if (any(own)) {
    code_sheet <- own_key(per_row_one_dataset$flag_code,
                          .canonical_sheet_name(per_row_one_dataset$sheet),
                          per_row_one_dataset$severity, per_row_one_dataset$column)
    lead <- own & is.na(per_row_one_dataset$row)
    located <- intersect(code_sheet[lead], code_sheet[own & !is.na(per_row_one_dataset$row)])
    for (k in located) own_lead[[k]] <- per_row_one_dataset$detail[lead & code_sheet == k][1L]
    if (length(located))
      per_row_one_dataset <- per_row_one_dataset[!(lead & code_sheet %in% located), , drop = FALSE]
  }

  # Group-key sentinel for rows with no single offending column (e.g.
  # CROSSREF_RDI_NOT_IN_METADATA, sheet-scoped crossref flags). Internal
  # only - the rendered Column cell is blank for these so the Summary
  # doesn't show a misleading "(no single column)" placeholder next to
  # a Sheet like "Vegetation metadata, Vegetation data". Unicode US (0x1F)
  # chosen because it can't appear in any submitter-supplied column name.
  .COL_SENTINEL <- "\u001fNO_COLUMN\u001f"
  col_key <- ifelse(is.na(per_row_one_dataset$column) |
                      !nzchar(per_row_one_dataset$column),
                    .COL_SENTINEL,
                    per_row_one_dataset$column)
  # A finding in .SUMMARY_LEAD_FLAGS is one Summary row whichever columns its
  # rows are on (e.g., a metadata date that is off may be the start date, the
  # end date or both), and its Column cell names them all. The exception is the
  # finding that is paired by column (.SUMMARY_LEAD_BY_COLUMN), which keeps one
  # row for each column.
  one_row <- per_row_one_dataset$flag_code %in% setdiff(.SUMMARY_LEAD_FLAGS, .SUMMARY_LEAD_BY_COLUMN)
  col_key[one_row] <- .COL_SENTINEL

  # Rows are grouped by (flag_code, sheet, column). The sheet name is
  # canonicalised, so the same sheet written with different casing (e.g.,
  # "Metadata" as the submitter wrote it, from a validator, and the canonical
  # "METADATA" from the transformations or the schema) ends up in one row, not
  # two.
  #
  # A record with no row index is a whole finding of its own (one per flag, see
  # .flag_rows_to_per_row), so its detail is part of the key. Otherwise, a
  # finding on several sensors of a long-format file, which share one value
  # column, would make one row that shows the first sensor's detail, while the
  # PDF lists every sensor. The same finding recorded twice still makes one row,
  # and records with a row index still roll up per column.
  sheet_key  <- .canonical_sheet_name(per_row_one_dataset$sheet)
  detail_key <- ifelse(is.na(per_row_one_dataset$row),
                       as.character(per_row_one_dataset$detail), "")
  # The exception is a per-sensor finding on more than
  # .PER_SENSOR_COLLAPSE_THRESHOLD sensors of one sheet. The PDF folds these
  # into one row (.collapse_per_sensor_flag_rows), and the app's chips count
  # that row, so they are folded the same way here, whatever their column.
  # Otherwise, one row per sensor would make the overview line read 53 where the
  # PDF and the app read 1.
  per_sensor <- is.na(per_row_one_dataset$row) &
    per_row_one_dataset$flag_code %in% .PER_SENSOR_COLLAPSE_FLAGS
  fold_key <- paste(per_row_one_dataset$flag_code, sheet_key,
                    toupper(as.character(per_row_one_dataset$severity)),
                    sep = "\u001f")
  n_sensors <- tapply(paste(col_key, detail_key)[per_sensor], fold_key[per_sensor],
                      function(x) length(unique(x)))
  fold <- per_sensor &
    fold_key %in% names(n_sensors)[n_sensors > .PER_SENSOR_COLLAPSE_THRESHOLD]
  col_key[fold]    <- .COL_SENTINEL
  detail_key[fold] <- paste0("\u001ffolded\u001f", fold_key[fold])
  per_row_one_dataset$.folded <- fold
  # A finding with its own text keeps its severities apart (see own_key above).
  # `own` is computed again from the frame as it is now, because the sheet-level
  # records set aside in own_lead were taken out of the frame above. The earlier
  # `own` is longer than the frame and would give the rows wrong keys: one
  # finding would be split in two, and split() would warn about the split
  # variable.
  own <- .merges_lead(per_row_one_dataset$flag_code)
  sev_key <- ifelse(own, toupper(as.character(per_row_one_dataset$severity)), "")
  keys <- paste(per_row_one_dataset$flag_code,
                sheet_key,
                col_key, detail_key, sev_key, sep = "\u001f")
  grouped <- split(per_row_one_dataset, keys)

  rows <- lapply(grouped, function(g) {
    code     <- g$flag_code[1]
    sheet    <- .canonical_sheet_name(g$sheet[1])
    column   <- if (code %in% setdiff(.SUMMARY_LEAD_FLAGS, .SUMMARY_LEAD_BY_COLUMN)) {
                  paste(unique(g$column[!is.na(g$column) & nzchar(g$column)]), collapse = "; ")
                } else if (!is.na(g$column[1]) && nzchar(g$column[1])) {
                  g$column[1]
                } else {
                  ""
                }
    severity <- .max_severity(g$severity)
    n        <- nrow(g)
    # Sheet-level findings have no row index. Examples are SCHEMA_EMPTY_COLUMN
    # ("this entire column is NA") and any sheet-scoped CROSSREF_ finding that
    # describes the whole sheet. They have nothing meaningful for "Rows
    # affected": n would only be "1 column-level finding", which most submitters
    # read as 1 broken row. A dash in both Rows affected and Sample rows plus an
    # empty Example value would also be confusing, so these rows show
    # "Sheet-level" and "(see Description)" instead. That steers the curator to
    # the Description column, which does carry the specifics (e.g., "5 RDIs in
    # METADATA not found in TIMESERIES: ID-001, ID-002, ...").
    is_sheet_level <- all(is.na(g$row))
    n_display <- if (is_sheet_level) "Sheet-level"
                  else as.character(n)
    sample_rows <- if (is_sheet_level) "(see Description)"
                   else .summary_sample_rows(g$row, sheet, tabs,
                          meta_ids = if (code %in% .GEO_ROW_FLAGS) meta_ids)
    glossary <- .flag_glossary_lookup(code, severity)
    # A finding with advice written for this file (.OWN_FIX_FLAGS) carries that
    # advice as a " Fix: ..." tail of its detail, on its one sheet-level record.
    # That record is set aside above (own_lead) where the rows of the finding
    # were found. The Description and the Example value are read from the detail
    # without the tail.
    own_fix <- NULL
    own_text <- NULL
    if (.merges_lead(code)) {
      parts <- lapply(g$detail, .split_own_fix)
      g$detail <- vapply(parts, function(p) as.character(p$issue), character(1))
      fixes <- unlist(lapply(parts, `[[`, "fix"))
      lead <- own_lead[[own_key(code, sheet, severity, g$column[1])]]
      if (!is.null(lead)) {
        lp <- .split_own_fix(lead)
        own_text <- as.character(lp$issue)
        fixes <- c(lp$fix, fixes)
      }
      fixes <- fixes[!is.na(fixes) & nzchar(trimws(fixes))]
      if (length(fixes)) own_fix <- fixes[1L]
    }
    # The example of a finding paired with its own record is read from that
    # record's text too, as it was when the record stood alone (e.g., the
    # 'Soil_moisture' of a Sensor_code with no column), and then from the rows.
    example  <- .extract_example_value(if (code %in% .SUMMARY_LEAD_FLAGS && !is.null(own_text))
                                         c(own_text, g$detail) else g$detail)
    # The Description column. For a sheet-level finding (no row index, e.g.,
    # CROSSREF_RDI_NOT_IN_TIMESERIES), all records carry the same validator
    # detail, with the specifics of this dataset, e.g., "2 identifiers in
    # Metadata have no measurements in the timeseries sheet." followed by one
    # bullet line per identifier. That detail is shown instead of the glossary's
    # general text, so the curator sees the identifiers without searching for
    # them.
    # A row-level finding has a different detail on each row, so the first row's
    # detail would mislead. The glossary text is kept, and the `_FLAGS_` cells
    # of each sheet carry the detail of each row.
    description <- if (is_sheet_level && length(g$detail) >= 1L &&
                        !is.na(g$detail[1L]) &&
                        nzchar(as.character(g$detail[1L]))) {
                     as.character(g$detail[1L])
                   } else {
                     (glossary$description %||% "")[1]
                   }
    # For the rows of a finding that writes its own text (own_lead), the
    # description is that text.
    if (!is.null(own_text) && !is.na(own_text) && nzchar(own_text)) description <- own_text
    # For an empty column, the glossary's general line for its severity is used
    # in place of the technical "Empty (all NA)".
    if (identical(code, "SCHEMA_EMPTY_COLUMN"))
      description <- .glossary_description(code, severity) %||% description
    # The Suggested action of such a finding is that advice rather than the
    # glossary's.
    suggested <- (glossary$suggestion %||% "")[1]
    if (!is.null(own_fix)) suggested <- own_fix
    # A folded per-sensor finding (see above) says what the PDF's folded row
    # says, and where each sensor's own finding is.
    if (isTRUE(g$.folded[1L])) {
      n_sens  <- length(unique(paste(g$column, g$detail)))
      cols    <- unique(g$column[!is.na(g$column) & nzchar(g$column)])
      column  <- if (length(cols) == 1L) cols else ""
      meaning <- unname(.PER_SENSOR_COLLAPSE_MEANING[code])
      if (is.na(meaning) || !nzchar(meaning)) meaning <- (glossary$description %||% "")[1]
      description <- trimws(sprintf(paste(
        "%s %d sensors affected. The full per-sensor list is in the",
        "'Temperature findings' tab."), meaning, n_sens))
      example <- ""
    }
    data.frame(
      `Flag code`        = code,
      Severity           = severity %||% "MAJOR",
      Kind               = flag_kind(code),
      Source             = (glossary$source %||% "")[1],
      Description        = description,
      Sheet              = sheet,
      Column             = column,
      `Example value`    = example,
      `Rows affected`    = n_display,
      `Sample rows`      = sample_rows,
      `Suggested action` = suggested,
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
  })
  # The list of Summary rows (`rows`, one data frame row per group of findings)
  # is passed to rbind() without its names. Those names are the group keys
  # (`keys`, above), which for a finding with no row number include the
  # finding's detail text. do.call() turns list names into argument names, which
  # R limits to 10,000 bytes. This prevents a long TS_DUPLICATE_SERIES detail
  # (e.g., 380 pairs, more than 52,000 characters) from stopping the build of
  # the whole review workbook.
  out <- do.call(rbind, unname(rows))

  # Sort: severity desc (CRITICAL first), then flag_code, then sheet,
  # then column (groups each flag's sheets together, each sheet's
  # columns together).
  sev_order <- match(out$Severity, .SEVERITY_LEVELS)
  sev_order[is.na(sev_order)] <- length(.SEVERITY_LEVELS) + 1L
  out <- out[order(sev_order, out[["Flag code"]], out$Sheet, out$Column),
              , drop = FALSE]
  rownames(out) <- NULL
  out
}

#' The Summary sheet's overview line, e.g., "11 findings across 3 sheets: 1
#' Major, 10 Minor; 2 automatic corrections". A finding is counted as one row of
#' the Summary table, with the severity names the app's chips use, so each
#' number in the line can be matched to the table and to the app. How many rows
#' a finding touches is in that finding's "Rows affected" cell.
#'
#' Automatic corrections are counted apart, as the PDF's tally does, and from
#' the same list as the "Automatic corrections (N) - please verify" block
#' further down the sheet (`n_corrections`, the rows of advisories_df). A
#' correction that marks the cells it changed (e.g., a standardised logger type)
#' also has a row in the Summary table, but that row is not counted as a
#' finding. Otherwise, the line would disagree with that block on the same
#' sheet.
#' @keywords internal
#' @noRd
.review_overview_line <- function(summary_df, n_corrections = 0L) {
  sdf <- if (is.null(summary_df)) data.frame() else summary_df
  buckets <- vapply(as.character(sdf$Severity), .severity_bucket, character(1),
                    USE.NAMES = FALSE)
  is_fix <- buckets %in% "ADJUSTED" |
    (if ("Kind" %in% names(sdf)) sdf$Kind %in% "advisory" else FALSE)
  n_fix <- if (length(n_corrections) == 1L && !is.na(n_corrections))
             as.integer(n_corrections) else 0L
  fixes <- if (n_fix > 0L)
             sprintf("%d automatic correction%s", n_fix, if (n_fix == 1L) "" else "s")
           else ""
  b <- buckets[!is_fix]
  n <- length(b)
  if (n == 0L)
    return(if (nzchar(fixes)) paste0("No findings to report; ", fixes, ".")
           else "No findings to report - every row passes all checks.")
  counts <- vapply(.SEVERITY_LEVELS, function(lvl) sum(b == lvl, na.rm = TRUE),
                   integer(1))
  label <- paste0(substr(.SEVERITY_LEVELS, 1L, 1L),
                  tolower(substring(.SEVERITY_LEVELS, 2L)))
  by_sev <- paste(sprintf("%d %s", counts, label)[counts > 0L], collapse = ", ")
  n_sheets <- length(unique(sdf$Sheet[!is_fix]))
  paste0(sprintf("%d finding%s across %d sheet%s%s",
                 n, if (n == 1L) "" else "s",
                 n_sheets, if (n_sheets == 1L) "" else "s",
                 if (nzchar(by_sev)) paste0(": ", by_sev) else ""),
         if (nzchar(fixes)) paste0("; ", fixes) else "")
}

#' Build the curator-facing auto-corrections table for the review workbook
#' from build_error_table()'s Kind == "advisory" rows. These are changes the
#' pipeline applied automatically (owner-linkage, duplicate-row collapses, date
#' recovery, logger-type standardisation); the curator sanity-checks them, they
#' are not problems to fix. Empty (0-row) frame when there are none.
#' @keywords internal
#' @noRd
.build_advisories_df <- function(advisories) {
  empty <- data.frame(Sheet = character(0), Flag = character(0),
                      Severity = character(0), Column = character(0),
                      `What changed and what to do` = character(0),
                      check.names = FALSE, stringsAsFactors = FALSE)
  if (is.null(advisories) || !is.data.frame(advisories) ||
      nrow(advisories) == 0L) return(empty)
  get <- function(nm) if (nm %in% names(advisories)) as.character(advisories[[nm]])
                      else rep(NA_character_, nrow(advisories))
  data.frame(
    Sheet    = get("Sheet"),
    Flag     = get("Flag"),
    Severity = get("Severity"),
    Column   = get("Column"),
    `What changed and what to do` = get("Issue"),
    check.names = FALSE, stringsAsFactors = FALSE)
}

#' Returns a copy of a table with the wording a submitter sees in the review
#' workbook: the columns `Flag code` and `Flag` are called "Code", and Kind
#' "issue" is shown as "finding" ("advisory" as "automatic correction"). The
#' data frames themselves keep their original keys, which the writers, the tests
#' and the severity colouring read, so only the copy that is written to a sheet
#' is renamed.
#' @keywords internal
#' @noRd
.review_display <- function(df) {
  if (is.null(df) || !is.data.frame(df)) return(df)
  nm <- names(df)
  nm[nm %in% c("Flag code", "Flag")] <- "Code"
  names(df) <- nm
  if ("Kind" %in% nm) {
    k <- as.character(df$Kind)
    df$Kind <- ifelse(k %in% "issue", "finding",
                      ifelse(k %in% "advisory", "automatic correction", k))
  }
  df
}

#' Adds the columns `_FLAGS_` and `_MAX_SEVERITY_` to a single sheet, from the
#' per-row findings of this dataset that belong to this sheet.
#'
#' The work is vectorised with `split` and `vapply`, so it grows with M, the
#' number of findings for this sheet, rather than with N x M, where N is
#' nrow(sheet_df). The previous loop over every row was the main bottleneck on
#' large sheets. A METADATA sheet of 50,000 rows with 200 findings now takes
#' almost no time.
#' @keywords internal
#' @noRd
.augment_sheet_with_flags <- function(sheet_df, sheet_name, per_row_issues) {
  if (is.null(sheet_df) || !is.data.frame(sheet_df) || nrow(sheet_df) == 0L) {
    return(sheet_df)
  }
  flags_col <- character(nrow(sheet_df))
  sev_col   <- character(nrow(sheet_df))

  if (nrow(per_row_issues) > 0L) {
    pr <- per_row_issues[per_row_issues$sheet == sheet_name &
                           !is.na(per_row_issues$row) &
                           per_row_issues$row >= 1L &
                           per_row_issues$row <= nrow(sheet_df),
                          , drop = FALSE]
    if (nrow(pr) > 0L) {
      # One bucket per affected row index. Walk only those buckets - the
      # majority of sheet rows are clean and we never touch them.
      bucket_keys <- as.integer(pr$row)
      # Build "FLAG_CODE [column]: detail" strings up front (vectorised),
      # then group + concatenate per row. Column in bracket notation so
      # when two columns hit the same flag on the same row (e.g. PEOPLE's
      # STATUS_TIMESERIES + STATUS_SPECIES_DATA both = 'NA') the curator
      # can tell which column each entry came from. Bracket omitted when
      # column is NA / blank (some validators emit row-level flags
      # without a single offending column).
      has_col <- !is.na(pr$column) & nzchar(pr$column)
      prefixes <- ifelse(has_col,
                          sprintf("%s [%s]", pr$flag_code, pr$column),
                          pr$flag_code)
      # A row of a finding with advice written for the file carries that
      # advice as a " Fix: ..." tail (.crossref_locate_rows) for the Summary's
      # Suggested action; the row's cell says what is wrong with it only.
      det <- as.character(pr$detail)
      own <- which(.is_own_fix(pr$flag_code))
      if (length(own))
        det[own] <- vapply(det[own], function(d) as.character(.split_own_fix(d)$issue),
                           character(1), USE.NAMES = FALSE)
      pr_strs <- sprintf("%s: %s", prefixes, det)
      flag_groups <- split(pr_strs,             bucket_keys)
      sev_groups  <- split(pr$severity,         bucket_keys)
      affected_rows <- as.integer(names(flag_groups))
      flags_col[affected_rows] <- vapply(flag_groups,
                                          function(s) paste(s, collapse = "; "),
                                          character(1))
      # An automatic correction (severity ADJUSTED) stays in _FLAGS_ but does
      # not set _MAX_SEVERITY_. That column exists for sorting. CRITICAL, MAJOR
      # and MINOR happen to sort in order of urgency, but ADJUSTED would sort
      # ahead of all three. This prevents a row whose only entry is a
      # standardised logger type from coming before the rows that block the
      # submission. Such a row is left blank in _MAX_SEVERITY_, like a clean
      # row, and sorts last.
      sev_col[affected_rows]   <- vapply(sev_groups, function(s) {
        s <- s[!(vapply(s, .severity_bucket, character(1)) %in% "ADJUSTED")]
        m <- .max_severity(s)
        if (is.na(m)) "" else m
      }, character(1))
    }
  }
  sheet_df[["_FLAGS_"]]        <- flags_col
  sheet_df[["_MAX_SEVERITY_"]] <- sev_col
  sheet_df
}

#' Builds the table for the Transformations tab from the transformation records.
#' Like section 5 of the PDF report, it has one row per record, but as a flat
#' table that can be sorted and filtered in Excel (e.g., by Stage, Sheet or
#' Kind) to find specific rewrites.
#'
#' Three columns are left out, because they add nothing here.
#'   * `identifier`: the same on every row (the dataset's own file).
#'   * `recorded_at`: the PDF report carries it, and the workbook focuses on what was changed.
#'   * `sample`: the sample of row numbers is more useful in `<id>-transformations.csv`.
#'
#' Returns an empty data frame with the same columns as a full table when there
#' are no records, so the writer can skip the tab.
#' @keywords internal
#' @noRd
.build_transformations_df <- function(tx_records) {
  empty <- data.frame(
    Stage      = character(0),
    Sheet      = character(0),
    Column     = character(0),
    Kind       = character(0),
    Original   = character(0),
    Canonical  = character(0),
    `n rows`   = integer(0),
    Note       = character(0),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  if (is.null(tx_records) || !is.data.frame(tx_records) ||
      nrow(tx_records) == 0L) {
    return(empty)
  }
  # The stage and kind labels and the note and value cells are reworded in plain
  # language for the curator by functions that the PDF report shares
  # (report_helpers.R). The raw _TRANSFORMATIONS.csv file keeps the original
  # text.
  .dj <- exists("plainify_transform_text", mode = "function")
  out <- data.frame(
    Stage      = if (.dj) plain_stage_label(tx_records$stage) else as.character(tx_records$stage),
    # Canonicalise sheet name so the Transformations tab uses the same
    # casing as the Summary, Glossary, and data-sheet tabs (which are
    # all canonicalised UPPER_SNAKE).
    Sheet      = .canonical_sheet_name(as.character(tx_records$sheet)),
    Column     = as.character(tx_records$column),
    Kind       = if (.dj) plain_kind_label(tx_records$kind) else as.character(tx_records$kind),
    Original   = if (.dj) plainify_transform_text(tx_records$original) else as.character(tx_records$original),
    Canonical  = if (.dj) plainify_transform_text(tx_records$canonical) else as.character(tx_records$canonical),
    `n rows`   = as.integer(tx_records$n_affected),
    Note       = if (.dj) plainify_transform_text(tx_records$note) else as.character(tx_records$note),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  # NA is shown as a hyphen, so an empty original value (e.g., for the "pad"
  # kind, which creates a column rather than rewriting a value) does not show up
  # as "NA" in the cells.
  for (j in c("Sheet", "Column", "Original", "Canonical", "Note")) {
    out[[j]][is.na(out[[j]])] <- .NO_VALUE_DASH
  }
  # Stable sort: stage first (so all `validate_microclimate` records
  # group together), then sheet, then kind.
  out[order(out$Stage, out$Sheet, out$Kind), , drop = FALSE]
}

# A hyphen shown in place of a missing value in the tables of this workbook. It
# has the same value as `.NO_VALUE` in report_helpers.R.
.NO_VALUE_DASH <- "-"


#' Build the "Allowed values" tab data.frame for SCHEMA_LEVELS_VIOLATION
#' findings.
#'
#' Each Summary cell for a LEVELS violation truncates the canonical list
#' to "first 3 + (N total; see Allowed values tab)" so the rollup stays
#' readable. This helper reconstitutes the FULL canonical list per fired
#' (sheet, column) so the curator has the authoritative reference inside
#' the same workbook \u2014 no need to alt-tab to the schema xlsx.
#'
#' Returns NULL when:
#'   * pr_one has no LEVELS violations, OR
#'   * schema is NULL or carries no parsed rules
#' (the writer skips the tab when NULL is returned).
#'
#' @param pr_one  Per-row records for ONE dataset.
#' @param schema  Parsed schema (output of `parse_schema()`); needs the
#'                `$rules` slot.
#' @return        data.frame with columns Sheet / Column / Submitted
#'                values / Allowed values, or NULL.
#' @keywords internal
#' @noRd
.build_allowed_values_df <- function(pr_one, schema = NULL) {
  if (is.null(pr_one) || nrow(pr_one) == 0L) return(NULL)
  if (is.null(schema) || is.null(schema$rules)) return(NULL)

  lv <- pr_one[pr_one$flag_code == "SCHEMA_LEVELS_VIOLATION" &
                 !is.na(pr_one$column) & nzchar(pr_one$column), ,
               drop = FALSE]
  if (nrow(lv) == 0L) return(NULL)

  # Group by canonical (sheet, column) so duplicate-cased entries
  # collapse like everything else in this workbook.
  sheet_canon <- .canonical_sheet_name(lv$sheet)
  key <- paste(sheet_canon, lv$column, sep = "")
  grouped <- split(lv, key)
  # Carry sheet_canon alongside groups so the lapply doesn't have to
  # recompute it per group.
  sheet_canon_per_group <- vapply(split(sheet_canon, key),
                                   function(v) v[1], character(1))

  rows <- lapply(seq_along(grouped), function(i) {
    g           <- grouped[[i]]
    sheet_canon <- sheet_canon_per_group[i]
    col_raw     <- g$column[1]

    # Lookup schema rule. parse_schema keys rules by canonical sheet
    # name; the sheet-rules sub-list keys by canonical column name
    # (normalise_colname). Fallback to NULL when the column isn't a
    # LEVELS-typed schema column (defensive \u2014 shouldn't fire for a
    # SCHEMA_LEVELS_VIOLATION but handles older fixtures gracefully).
    sheet_rules <- schema$rules[[sheet_canon]]
    rule <- if (!is.null(sheet_rules) &&
                  exists("normalise_colname", mode = "function")) {
              sheet_rules[[normalise_colname(col_raw)]]
            } else NULL
    allowed <- if (!is.null(rule$values)) as.character(rule$values)
               else character(0)

    # Pull every offending value the validator flagged for this
    # (sheet, column). validate_schema's per-row detail strings carry
    # the offending value as the first single-quoted token (see
    # .extract_example_value() at the top of this file for the exact
    # contract). Dedupe across the group.
    submitted <- character(0)
    for (d in g$detail) {
      m <- regmatches(d, regexec("'([^']+)'", d))[[1]]
      if (length(m) >= 2L) submitted <- c(submitted, m[2])
    }
    submitted <- unique(submitted[nzchar(submitted)])

    data.frame(
      Sheet                                    = sheet_canon,
      Column                                   = col_raw,
      `Submitted values not in schema`         = if (length(submitted) > 0L)
                                                    paste(submitted, collapse = ", ")
                                                  else .NO_VALUE_DASH,
      `Allowed values (full canonical list)`   = if (length(allowed) > 0L)
                                                    paste(allowed, collapse = ", ")
                                                  else "(no LEVELS rule found in schema)",
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out[order(out$Sheet, out$Column), , drop = FALSE]
}


# ============================================================================
# Date issue samples
# ============================================================================

# The year limits used by the timeseries check (validate_timeseries.R). A YEAR
# outside the wide range [1950, 2100] is not usable (TS_DATE_USABILITY). A YEAR
# inside the wide range but outside the tight range [2000, 2040] fires
# TS_YEAR_UNUSUAL. These constants are copies of .DATE_COMPONENT_RANGES and
# .DATE_COMPONENT_TIGHT_RANGES in assemble_bexis.R.
.YEAR_TIGHT_LOW  <- 2000L
.YEAR_TIGHT_HIGH <- 2040L
.YEAR_WIDE_LOW   <- 1950L
.YEAR_WIDE_HIGH  <- 2100L
.DATE_ISSUE_SAMPLE_CAP      <- 50L

# The fixed text for each date finding: what was expected, and why the finding
# was raised. The Date findings tab shows them under the labels "Expected:" and
# "Why we flagged it:". They are kept in one table, so the wording can change
# without touching the code that picks the sample rows.
.DATE_ISSUE_FLAG_BOILERPLATE <- list(
  TS_DATE_USABILITY = list(
    expected = paste0("Plain integer YEAR (",
                       .YEAR_WIDE_LOW, "-", .YEAR_WIDE_HIGH,
                       "), MONTH (1-12), and DAY (1-31) columns that",
                       " parse to a valid calendar date."),
    why = paste0("Some or all rows could not be assembled into a valid",
                  " calendar date (YEAR / MONTH / DAY missing,",
                  " non-integer, or out of the wide validity range).",
                  " Common cause: Excel auto-formatted the cells as",
                  " dates or stored them as serial numbers.")
  ),
  TS_YEAR_UNUSUAL = list(
    expected = paste0("YEAR within the tight expected window [",
                       .YEAR_TIGHT_LOW, ", ", .YEAR_TIGHT_HIGH,
                       "] for MDB recordings."),
    why = paste0("Year passes the wide ingest gate [",
                  .YEAR_WIDE_LOW, ", ", .YEAR_WIDE_HIGH,
                  "] but falls outside the tight expected range. Often",
                  " a typo (1998 entered as 1898, 2020 as 2080); rare",
                  " cases are legitimate long-term records.")
  ),
  DATE_ORDER_INVALID = list(
    expected = paste0("Within each Raw_data_identifier, dates ascend",
                       " monotonically over the recording period."),
    why = paste0("One or more rows show a date earlier than the row",
                  " before it for the same RDI. Common cause: rows",
                  " sorted by sensor first, then time - but with the",
                  " sort accidentally reversed for some sensors.")
  )
)


#' Finds the timeseries sheet in dataset_sheets and returns its name. It uses
#' the same test on the shape of a sheet that decides which sheets the
#' for-review workbook leaves out as timeseries, so the sampler finds the sheet
#' whatever name the submitter gave it.
#' @keywords internal
#' @noRd
.find_ts_sheet_name <- function(dataset_sheets) {
  for (nm in names(dataset_sheets)) {
    df <- dataset_sheets[[nm]]
    if (.looks_like_timeseries(df, sheet_name = nm)) return(nm)
  }
  NULL
}


#' Finds the names of the columns RAW_DATA_IDENTIFIER, YEAR, MONTH, DAY and TIME
#' on a timeseries sheet, whatever their letter case (a trailing * is ignored).
#' Returns a named list (rdi, year, month, day, time) with NA_character_ for any
#' column that is missing.
#' @keywords internal
#' @noRd
.resolve_ts_columns <- function(ts) {
  if (is.null(ts) || ncol(ts) == 0L) {
    return(list(rdi = NA_character_, year = NA_character_,
                month = NA_character_, day = NA_character_,
                time = NA_character_))
  }
  norm <- toupper(gsub("\\*$", "", trimws(names(ts))))
  pick <- function(pat) {
    h <- which(grepl(pat, norm))
    if (length(h)) names(ts)[h[1]] else NA_character_
  }
  # The time column. The submission template names it "Time (24H)" by default,
  # with parentheses, so a bare `^TIME$` pattern would miss it and the time of
  # day would be silently lost. Without the time, .build_ts_datetime() falls
  # back to dates only, and every measurement of the same day is drawn at
  # midnight, which shows as vertical bars in the timeseries plots. The pattern
  # matches TIME, TIME (24H), TIME_OF_DAY and similar names, and explicitly
  # excludes TIMEZONE and TIME_DIFFERENCE, which mean something else.
  time_excludes <- c("TIMEZONE", "TIME_DIFFERENCE", "TIME_DIFF",
                      "TIMEDIFFERENCE", "TIMESTAMP")
  pick_time <- function() {
    h <- which(grepl("^TIME($|[^A-Z])", norm) &
                !norm %in% time_excludes)
    if (length(h)) names(ts)[h[1]] else NA_character_
  }
  list(
    rdi   = pick("^RAW_DATA_IDENTIFIER$"),
    year  = pick("^YEAR$"),
    month = pick("^MONTH$"),
    day   = pick("^DAY$"),
    time  = pick_time()
  )
}


#' Checks each value of `x` for being a whole number (e.g., 2020 or "2020").
#' Returns FALSE for anything else: a POSIXct or Date value, a decimal number,
#' text that is not a number, or NA.
#' @keywords internal
#' @noRd
.is_clean_integer <- function(x) {
  if (length(x) == 0L) return(logical(0))
  if (inherits(x, c("POSIXt", "Date"))) return(rep(FALSE, length(x)))
  num <- suppressWarnings(as.numeric(x))
  ok  <- !is.na(num) & num == floor(num)
  ok
}


#' Turns a cell of the timeseries sheet into text for the sample tables of the
#' Date findings tab, keeping what the file holds. A POSIXct becomes a date and
#' time (e.g., 2020-01-31 08:30:00), a Date becomes a date, and an empty cell
#' becomes "(blank)". Other values, including invalid ones, keep their text.
#' @keywords internal
#' @noRd
.render_date_issue_cell <- function(x) {
  if (length(x) == 0L) return(character(0))
  if (inherits(x, "POSIXt")) return(format(x, "%Y-%m-%d %H:%M:%S"))
  if (inherits(x, "Date"))   return(format(x, "%Y-%m-%d"))
  out <- as.character(x)
  # A genuinely empty cell reads as a cryptic "NA" to a submitter; say "(blank)"
  # so it is clear the cell was empty, not that something errored. Real values
  # (including invalid ones like "13" or "abc") pass through so the row is
  # diagnosable.
  empty <- is.na(x) | (!is.na(out) & !nzchar(trimws(out)))
  out[empty] <- "(blank)"
  out
}


#' Samples the rows behind TS_DATE_USABILITY: rows where YEAR, MONTH or DAY is
#' not a whole number in its range (YEAR within the wide range), or where the
#' day does not exist in its month (e.g., 30 February). Returns a table of up to
#' .DATE_ISSUE_SAMPLE_CAP rows, with the reason for each row in the "Why this
#' row" column, e.g., "YEAR=1 outside wide range [1950, 2100]" or "MONTH is not
#' a clean integer". The number of rows found is in the `total_bad` attribute.
#' @keywords internal
#' @noRd
.date_usability_issue_examples <- function(ts, cols) {
  if (is.null(ts) || nrow(ts) == 0L) return(NULL)
  needed <- c("year", "month", "day")
  miss <- needed[is.na(unlist(cols[needed]))]
  if (length(miss) > 0L) {
    # No YEAR / MONTH / DAY columns to sample from - skip the section
    # rather than emit a misleading empty table.
    return(NULL)
  }

  # Only the logical checks of each component are computed for every row,
  # because `bad` cannot be found without them. They are cheap: two vectorised
  # comparisons and a coercion.
  #
  # The text of the reasons is not built here, but later, only for the rows that
  # are shown. It used to be built for every row, by a nested ifelse() around
  # sprintf() and .render_date_issue_cell() over the whole column, which was
  # very slow on a large sheet. On a timeseries of 41.3 million rows it
  # formatted about 124 million strings (the whole column, for each of YEAR,
  # MONTH and DAY) to fill a table of at most .DATE_ISSUE_SAMPLE_CAP = 50 rows.
  # That took 114 seconds and about 31 GB of allocation, which was 60% of the
  # review workbook's runtime and the single largest contributor to the
  # pipeline's peak memory. The nested ifelse() made it worse: it evaluates both
  # branches over the full vector and allocates a result of that length, however
  # few elements match.
  #
  # Neither logical can be NA, so the indexed version below gives exactly the
  # same result as the nested ifelse(). .is_clean_integer() returns `!is.na(num)
  # & num == floor(num)`, and `in_rng` is guarded by `!is.na(num)`. In both
  # cases `FALSE & NA` is FALSE in R, so no NA survives. An ifelse() with an NA
  # test gives NA, whereas indexed assignment skips the element, so the
  # equivalence depends on there being no NA.
  diag_component <- function(x, lo, hi) {
    int_ok <- .is_clean_integer(x)
    num    <- suppressWarnings(as.numeric(x))
    in_rng <- !is.na(num) & num >= lo & num <= hi
    list(int_ok = int_ok, in_rng = in_rng, ok = int_ok & in_rng, num = num)
  }
  yr <- diag_component(ts[[cols$year]], .YEAR_WIDE_LOW, .YEAR_WIDE_HIGH)
  mo <- diag_component(ts[[cols$month]], 1L, 12L)
  dy <- diag_component(ts[[cols$day]],   1L, 31L)

  ok  <- yr$ok & mo$ok & dy$ok
  # A day that is 1 to 31 but not a day of its month (30 February) is unusable too
  # (TS_DATE_USABILITY counts it); only a DAY above 28 can be one. Its row is
  # sampled with a reason of its own below.
  late <- which(ok & dy$num > 28)
  no_such_day <- late[!.ymd_day_exists(yr$num[late], mo$num[late], dy$num[late])]
  ok[no_such_day] <- FALSE
  bad <- which(!ok)
  if (length(bad) == 0L) return(NULL)
  total_bad <- length(bad)
  bad <- utils::head(bad, .DATE_ISSUE_SAMPLE_CAP)

  # The reasons are built only for the rows that will be shown, with the same
  # precedence as the old nested ifelse(): "not a clean integer" takes
  # precedence over "out of range". A component that is fine gets an empty
  # reason, which is what character() starts with and what the else-branch of
  # the old ifelse() produced.
  reason_at <- function(d, x, lo, hi, label, idx) {
    r       <- character(length(idx))
    not_int <- !d$int_ok[idx]
    out_rng <- !not_int & !d$in_rng[idx]
    if (any(not_int))
      r[not_int] <- sprintf("%s is not a clean integer", label)
    if (any(out_rng))
      r[out_rng] <- sprintf("%s=%s outside wide range [%d, %d]",
                            label, .render_date_issue_cell(x[idx][out_rng]),
                            lo, hi)
    r
  }
  yr_reason <- reason_at(yr, ts[[cols$year]],  .YEAR_WIDE_LOW, .YEAR_WIDE_HIGH, "YEAR",  bad)
  mo_reason <- reason_at(mo, ts[[cols$month]], 1L, 12L, "MONTH", bad)
  dy_reason <- reason_at(dy, ts[[cols$day]],   1L, 31L, "DAY",   bad)

  # First-failing-component wins for the Why cell - keeps the message
  # short. Curator can drill into source data if more than one
  # component is bad on the same row.
  why <- ifelse(!yr$ok[bad], yr_reason,
                ifelse(!mo$ok[bad], mo_reason, dy_reason))
  # A day that does not exist in its month: all three are fine on their own, so the
  # reason names the date they make.
  gone <- bad %in% no_such_day
  if (any(gone))
    why[gone] <- sprintf("%d %s %d is not a day that exists",
                         as.integer(dy$num[bad[gone]]), month.name[as.integer(mo$num[bad[gone]])],
                         as.integer(yr$num[bad[gone]]))

  out <- data.frame(
    RDI            = if (!is.na(cols$rdi))
                       as.character(ts[[cols$rdi]][bad])
                     else rep("(no RDI column)", length(bad)),
    `Sheet row`    = bad,
    YEAR           = .render_date_issue_cell(ts[[cols$year]][bad]),
    MONTH          = .render_date_issue_cell(ts[[cols$month]][bad]),
    DAY            = .render_date_issue_cell(ts[[cols$day]][bad]),
    `Why this row` = why,
    check.names = FALSE,
    stringsAsFactors = FALSE,
    row.names = NULL
  )
  attr(out, "total_bad") <- total_bad
  out
}


#' Sampler for TS_YEAR_UNUSUAL. Picks rows where YEAR parses to a
#' clean integer but falls outside the tight [2000, 2040] range.
#' @keywords internal
#' @noRd
.year_unusual_issue_examples <- function(ts, cols) {
  if (is.null(ts) || nrow(ts) == 0L || is.na(cols$year)) return(NULL)
  num <- suppressWarnings(as.numeric(ts[[cols$year]]))
  yr_clean <- .is_clean_integer(ts[[cols$year]])
  unusual <- yr_clean &
              (num < .YEAR_TIGHT_LOW | num > .YEAR_TIGHT_HIGH) &
              !is.na(num)
  bad <- which(unusual)
  if (length(bad) == 0L) return(NULL)
  total_bad <- length(bad)
  bad <- utils::head(bad, .DATE_ISSUE_SAMPLE_CAP)
  out <- data.frame(
    RDI            = if (!is.na(cols$rdi))
                       as.character(ts[[cols$rdi]][bad])
                     else rep("(no RDI column)", length(bad)),
    `Sheet row`    = bad,
    YEAR           = as.integer(num[bad]),
    `Why this row` = sprintf("YEAR %d outside tight range [%d, %d]",
                              as.integer(num[bad]),
                              .YEAR_TIGHT_LOW,
                              .YEAR_TIGHT_HIGH),
    check.names = FALSE,
    stringsAsFactors = FALSE,
    row.names = NULL
  )
  attr(out, "total_bad") <- total_bad
  out
}


#' Sampler for DATE_ORDER_INVALID. Per RDI, picks rows where the
#' assembled date is earlier than the row before it (in sheet order).
#' @keywords internal
#' @noRd
.date_order_issue_examples <- function(ts, cols) {
  if (is.null(ts) || nrow(ts) == 0L) return(NULL)
  if (any(is.na(unlist(cols[c("year", "month", "day")])))) return(NULL)

  yr <- suppressWarnings(as.integer(ts[[cols$year]]))
  mo <- suppressWarnings(as.integer(ts[[cols$month]]))
  dy <- suppressWarnings(as.integer(ts[[cols$day]]))
  ok <- !is.na(yr) & !is.na(mo) & !is.na(dy)
  if (!any(ok)) return(NULL)

  d <- as.Date(NA)
  d[ok] <- suppressWarnings(as.Date(sprintf("%04d-%02d-%02d",
                                              yr[ok], mo[ok], dy[ok])))
  rdi_vec <- if (!is.na(cols$rdi)) as.character(ts[[cols$rdi]])
             else rep("(no RDI column)", nrow(ts))

  # Walk each RDI and pick the rows whose date is earlier than the date of the
  # row before it.
  #
  # The rows are grouped once, with split(). A loop over the unique identifiers
  # that calls which(rdi_vec == id) for each logger would rescan the whole
  # vector every time, which is about 16 billion comparisons for 400 loggers on
  # a sheet of 41.3 million rows. A profile never showed this, only because
  # DATE_ORDER_INVALID did not fire on the submissions measured. The cost is
  # latent, not absent, and would dominate on a submission where it does fire.
  #
  # The order of the groups does not matter: `bad` is sorted before it is
  # capped, so the result depends only on which row positions fail. split()
  # returns the groups in sorted (factor-level) order, not in order of first
  # appearance. NA identifiers contribute nothing either way. split() drops
  # them, and a loop would find which(rdi_vec == NA) to be integer(0).
  #
  # The results are collected in a list and unlisted once, instead of being
  # grown with c() inside the loop, which would reallocate the accumulator on
  # every hit.
  groups <- split(seq_along(rdi_vec), rdi_vec)
  bad_parts <- vector("list", length(groups))
  for (k in seq_along(groups)) {
    idx <- groups[[k]]
    if (length(idx) < 2L) next
    di   <- d[idx]
    prev <- c(NA, utils::head(di, -1L))
    drop <- which(!is.na(di) & !is.na(prev) & di < prev)
    if (length(drop) > 0L) bad_parts[[k]] <- idx[drop]
  }
  bad <- unlist(bad_parts, use.names = FALSE)
  if (is.null(bad)) bad <- integer(0)
  if (length(bad) == 0L) return(NULL)
  total_bad <- length(bad)
  bad <- utils::head(sort(bad), .DATE_ISSUE_SAMPLE_CAP)

  out <- data.frame(
    RDI            = rdi_vec[bad],
    `Sheet row`    = bad,
    Date           = format(d[bad], "%Y-%m-%d"),
    `Why this row` = "Date earlier than previous row for same RDI",
    check.names = FALSE,
    stringsAsFactors = FALSE,
    row.names = NULL
  )
  attr(out, "total_bad") <- total_bad
  out
}


#' Build per-flag sample sections for the "Date findings" tab.
#' Returns a list of section descriptors; NULL if no date-related
#' flags fired or no samples could be derived.
#'
#' Each descriptor is `list(code, sheet, expected, why, table, total)`.
#' @keywords internal
#' @noRd
.build_date_issue_samples <- function(pr_one, dataset_sheets) {
  if (is.null(pr_one) || nrow(pr_one) == 0L) return(NULL)
  if (is.null(dataset_sheets) || length(dataset_sheets) == 0L) return(NULL)

  fired <- intersect(names(.DATE_ISSUE_FLAG_BOILERPLATE),
                     unique(pr_one$flag_code))
  if (length(fired) == 0L) return(NULL)

  ts_name <- .find_ts_sheet_name(dataset_sheets)
  if (is.null(ts_name)) return(NULL)
  ts   <- dataset_sheets[[ts_name]]
  cols <- .resolve_ts_columns(ts)

  samplers <- list(
    TS_DATE_USABILITY  = .date_usability_issue_examples,
    TS_YEAR_UNUSUAL    = .year_unusual_issue_examples,
    DATE_ORDER_INVALID = .date_order_issue_examples
  )

  sections <- list()
  for (code in fired) {
    fn <- samplers[[code]]
    if (is.null(fn)) next
    tbl <- fn(ts, cols)
    if (is.null(tbl) || nrow(tbl) == 0L) next
    bp  <- .DATE_ISSUE_FLAG_BOILERPLATE[[code]]
    sections[[length(sections) + 1L]] <- list(
      code     = code,
      sheet    = .canonical_sheet_name(ts_name),
      expected = bp$expected,
      why      = bp$why,
      table    = tbl,
      total    = attr(tbl, "total_bad") %||% nrow(tbl)
    )
  }
  if (length(sections) == 0L) return(NULL)
  sections
}


# ============================================================================
# Flagged TS plots
# ============================================================================

# The most plots drawn for one dataset: one for each combination of raw data
# identifier and sensor column. Drawing and inserting a plot takes a few hundred
# milliseconds, so 30 keeps the worst-case time to write the workbook bounded,
# while still showing every offending sensor in the vast majority of
# submissions.
.TEMP_FLAG_PLOT_CAP_PER_DATASET <- 30L

# The number of points above which a flagged timeseries plot is not converted to
# an interactive plotly widget. plotly::ggplotly() fails with "subscript out of
# bounds" on a multi-year 15-minute series (about 150,000 rows). It also piles
# up native memory in the V8 layer, which can crash the worker process when it
# exits. Above this limit the conversion is skipped and the PNG is embedded in
# the HTML page instead. The limit is checked against the rows of the plot's
# line, which .decimate_flagged_line() already cuts to .TS_PLOT_SAMPLE_CAP rows
# plus the minimum and maximum, so with the default caps it is not reached. The
# static PNG, which is what the app and the xlsx show, is drawn from that same
# thinned line.
.TEMP_TS_WIDGET_MAX_POINTS <- 20000L

# Colours of the highlighted points, one per flag. They are meant to be easy to
# tell apart and colour-blind-friendly. FLATLINE and SPIKE in particular are
# kept far enough apart to be distinguished on dense plots.
#   * red    = value out of plausible range     (RANGE_UNUSUAL)
#   * brown  = sensor failure, dead measurement (FAILURE_SENTINEL)
#   * blue   = static, stuck, frozen sensor     (FLATLINE_SUSPECTED)
#   * orange = violent transient change         (SPIKE_SUSPECTED)
# Magenta (#A21CAF) is reserved for the markers of regime shifts, so it differs
# from all four flag colours.
.TEMP_FLAG_COLORS <- c(
  TEMP_RANGE_UNUSUAL      = "#DC2626",
  TEMP_FAILURE_SENTINEL   = "#92400E",  # brown - distinct from "axis-text black"
  TEMP_FLATLINE_SUSPECTED = "#1D4ED8",
  TEMP_SPIKE_SUSPECTED    = "#F59E0B"
)

# Point shape for each flag, so that a row with two flags (e.g., RANGE_UNUSUAL
# and SPIKE_SUSPECTED at the same datetime and value) can still be read. Dots of
# different colours drawn on top of each other overprint completely, and only
# the topmost flag is visible. Different shapes cover different pixels: a circle
# and a triangle at the same point both stay visible, because the circle fills
# the centre and the triangle's corners stick out beyond it. The numbers are
# ggplot's solid shape numbers, which take their colour from `colour =`:
#   16 = filled circle
#   17 = filled triangle
#   15 = filled square
#   18 = filled diamond
.TEMP_FLAG_SHAPES <- c(
  TEMP_RANGE_UNUSUAL      = 16L,   # circle  (most common, baseline shape)
  TEMP_FAILURE_SENTINEL   = 18L,   # diamond (rarer; visually distinctive)
  TEMP_FLATLINE_SUSPECTED = 15L,   # square  (matches the legend swatch glyph)
  TEMP_SPIKE_SUSPECTED    = 17L    # triangle (points up - suggests "spike")
)


#' Runs an expression with the ggplot warning "Ignoring unknown aesthetics:
#' text" muffled. ggplot raises this warning every time a layer with a
#' plotly-only `text` aesthetic is built, which here means once for each
#' geom_line, geom_segment and geom_point in every flagged timeseries plot.
#' Across many datasets that floods the console with hundreds of harmless
#' warnings. `suppressWarnings()` would hide every warning of the expression,
#' real ones included. `withCallingHandlers()` muffles only the matching ones,
#' through the `muffleWarning` restart. The match is on
#' the literal message text, so any other warning (e.g., a real bug or a
#' deprecation notice) still comes through.
#' @keywords internal
#' @noRd
.muffle_text_aes_warning <- function(expr) {
  withCallingHandlers(
    expr,
    warning = function(w) {
      m <- conditionMessage(w)
      # Two ggplot warnings are expected and cosmetic.
      #   * "Ignoring unknown aesthetics: text": `text` is an aesthetic that
      #     only plotly uses (the ggplotly hover text). The warning is raised
      #     when a layer is constructed, so callers must wrap the building of
      #     the plot, not just ggsave or ggplotly.
      #   * "Duplicated `override.aes` is ignored.": colour and shape share
      #     one legend (same title) and both set override.aes to merge. The
      #     warning is raised at render time.
      # The match is on the literal text, so a real aesthetic typo or a
      # deprecation still comes through.
      if (grepl("unknown aesthetics: text", m, fixed = TRUE) ||
          grepl("Duplicated `override.aes`", m, fixed = TRUE)) {
        invokeRestart("muffleWarning")
      }
    }
  )
}


#' Build a POSIXct datetime vector from raw YEAR/MONTH/DAY (and optional
#' TIME) columns. Returns NA where any component fails to parse so the
#' caller can drop those rows. Mirrors the strict-then-fallback pattern
#' from `plot_timeseries()` (TIME-included parse first, midnight fallback
#' on failure).
#' @keywords internal
#' @noRd
.build_ts_datetime <- function(year_v, month_v, day_v, time_v = NULL) {
  yr <- suppressWarnings(as.integer(year_v))
  mo <- suppressWarnings(as.integer(month_v))
  dy <- suppressWarnings(as.integer(day_v))
  ok <- !is.na(yr) & !is.na(mo) & !is.na(dy)
  d  <- rep(as.Date(NA), length(yr))
  # The format is given explicitly. Without it, as.Date() on a character vector
  # raises an error, not a warning, so suppressWarnings() cannot catch it. The
  # error comes as soon as its first non-NA value is not a standard date, e.g.,
  # an out-of-range component, or a raw Excel or epoch serial that reached the
  # pre-canonicalisation snapshot. One such value would abort the whole plot.
  # With `format` supplied, values that do not match become NA and the plot is
  # drawn without them.
  d[ok] <- suppressWarnings(as.Date(sprintf("%04d-%02d-%02d",
                                              yr[ok], mo[ok], dy[ok]),
                                     format = "%Y-%m-%d"))
  if (!is.null(time_v) && length(time_v) == length(yr)) {
    t_str <- .coerce_time_to_hms(time_v)
    dt <- suppressWarnings(as.POSIXct(
      paste(as.character(d), t_str),
      format = "%Y-%m-%d %H:%M:%S", tz = "UTC"
    ))
    # Rows whose time of day failed to parse fall back to midnight. The value is
    # built from the date as text, never from a Date object, which would
    # dispatch to as.POSIXct.default and fail with "do not know how to convert".
    bad <- is.na(dt) & !is.na(d)
    if (any(bad)) dt[bad] <- suppressWarnings(as.POSIXct(
      paste(as.character(d[bad]), "00:00:00"),
      format = "%Y-%m-%d %H:%M:%S", tz = "UTC"))
    return(dt)
  }
  suppressWarnings(as.POSIXct(paste(as.character(d), "00:00:00"),
                              format = "%Y-%m-%d %H:%M:%S", tz = "UTC"))
}


#' Coerce a TIME column value to an `"HH:MM:SS"` string suitable for
#' pasting onto a date string. Handles three submitter shapes:
#'
#'   1. Plain HH:MM:SS strings  -> "08:30:00" (passthrough).
#'   2. POSIXct/POSIXt          -> readxl reads time-only Excel cells
#'      (e.g. the canonical "Time(24H)" column) as POSIXct anchored to
#'      Excel's 1899-12-31 epoch ("1899-12-31 17:00:00"). Extract just
#'      the time-of-day with format(): calling `as.character()` and
#'      pasting the full timestamp onto the date produces
#'      "2020-09-26 1899-12-31 17:00:00", which
#'      `as.POSIXct(format="%Y-%m-%d %H:%M:%S")` rejects - the
#'      midnight-fallback then kicks in for every row and the plot
#'      shows vertical bars.
#'   3. Numeric (Excel "fraction of day") -> 0.70833 -> "17:00:00".
#'
#' Empty and NA values (and a Date) become "00:00:00", so the caller's strict
#' parse still produces a valid datetime (midnight) rather than NA. Other text
#' is passed through unchanged; when it is not HH:MM:SS the strict parse fails
#' and .build_ts_datetime() falls back to midnight for that row.
#' @keywords internal
#' @noRd
.coerce_time_to_hms <- function(time_v) {
  out <- rep("00:00:00", length(time_v))
  if (length(time_v) == 0L) return(out)

  if (inherits(time_v, "POSIXt")) {
    out <- format(time_v, "%H:%M:%S", tz = "UTC")
    out[is.na(out) | !nzchar(out)] <- "00:00:00"
    return(out)
  }
  if (inherits(time_v, "Date")) {
    return(out)  # Date carries no time-of-day; midnight is correct
  }
  if (is.numeric(time_v)) {
    # Excel-style fraction of a day, taken modulo 1 (e.g., 1.25 is read as 0.25,
    # which is 06:00:00, and -0.25 as 0.75, which is 18:00:00).
    frac <- time_v %% 1
    secs <- round(frac * 86400)
    hh <- (secs %/% 3600) %% 24
    mm <- (secs %% 3600) %/% 60
    ss <- secs %% 60
    out <- sprintf("%02d:%02d:%02d", hh, mm, ss)
    out[is.na(time_v)] <- "00:00:00"
    return(out)
  }

  # Character fallback. Strip any leading "1899-12-31 " prefix that
  # readxl emits when round-tripping POSIXct via as.character().
  cv  <- as.character(time_v)
  cv  <- sub("^\\s*\\d{4}-\\d{2}-\\d{2}\\s+", "", cv)
  cv  <- trimws(cv)
  blank <- is.na(cv) | !nzchar(cv)
  out[!blank] <- cv[!blank]
  out
}


#' Turns a string into a filename component. Each run of characters other than
#' A-Z, a-z, 0-9 and _ becomes one _, and leading and trailing _ are removed.
#' The length is capped at 80 characters to keep paths short enough on Windows.
#' @keywords internal
#' @noRd
.slugify_for_filename <- function(s) {
  out <- gsub("[^A-Za-z0-9_]+", "_", s)
  out <- gsub("(^_+)|(_+$)", "", out)
  substr(out, 1, 80L)
}


#' A one-line subtitle with the number of findings for each flag in a subset of
#' `temperature_bundle$per_row` (one raw data identifier and sensor column).
#' Empty string when there are no flags.
#' @keywords internal
#' @noRd
.summarise_flagged_counts <- function(per_row_subset) {
  if (is.null(per_row_subset) || nrow(per_row_subset) == 0L) return("")
  tab <- table(per_row_subset$flag_code)
  paste(sprintf("%d %s", as.integer(tab), names(tab)),
        collapse = "  \u00b7  ")
}


#' Same as `.summarise_flagged_counts()`, but each (count, flag_code) fragment
#' is wrapped in an HTML <span> tag with the flag's colour. It is used both by
#' the markdown subtitle of the PNG (via ggtext) and by the preamble caption of
#' the HTML widget (as raw HTML span tags). Empty string when there are no
#' flags.
#' @keywords internal
#' @noRd
.summarise_flagged_counts_md <- function(per_row_subset) {
  if (is.null(per_row_subset) || nrow(per_row_subset) == 0L) return("")
  tab <- table(per_row_subset$flag_code)
  parts <- vapply(seq_along(tab), function(i) {
    code  <- names(tab)[i]
    n     <- as.integer(tab[i])
    # A code with no colour in .TEMP_FLAG_COLORS (e.g., archived data that still
    # carries a since-renamed flag code) gets grey (#666666). The code is
    # checked against the names first because `[[code]]` on a named character
    # vector throws "subscript out of bounds" for a missing name instead of
    # returning NULL, so a `%||%` fallback would never run.
    color <- if (code %in% names(.TEMP_FLAG_COLORS))
                 unname(.TEMP_FLAG_COLORS[code])
              else "#666666"
    sprintf("<span style='color:%s; font-weight:600'>%d %s</span>",
            color, n, code)
  }, character(1))
  paste(parts, collapse = "  \u00b7  ")
}


#' Chooses which rows of one raw data identifier's line to draw in a flagged
#' timeseries plot. It works like the report overview's
#' `.ts_downsample_for_plot` (report_plots.R). The difference is that it picks
#' the rows before the datetime axis is built, so the expensive POSIXct
#' construction only runs on the kept rows.
#'
#' `finite` holds the positions in `sub` (the rows of this identifier) whose
#' sensor value is not NA, already computed by the caller; `v` is the full
#' vector of sensor values. At or below the cap, every finite row is kept. Above
#' it, the rows kept are an even stride across `finite` that includes both
#' endpoints, plus the rows with the minimum and maximum value. That way the
#' time span and the y-range survive. `sub` is in sheet order, which is time
#' order, so an even stride in rows is an even stride in time, and geom_line
#' orders by x anyway.
#' @keywords internal
#' @noRd
.decimate_flagged_line <- function(finite, v,
                                   cap = if (exists(".TS_PLOT_SAMPLE_CAP"))
                                           .TS_PLOT_SAMPLE_CAP else 2000L) {
  nf <- length(finite)
  if (nf <= cap) return(finite)
  sel <- finite[unique(round(seq(1, nf, length.out = cap)))]  # even stride, incl. ends
  ext <- c(which.min(v), which.max(v))  # NA-ignoring; both indices lie in `finite`
  sort(unique(c(sel, ext)))
}


#' Render one (rdi, sensor_col) plot to a PNG and return its path
#' alongside metadata. Skips silently (returns NULL) when the data
#' can't support a usable plot - caller drops the entry.
#' @keywords internal
#' @noRd
.render_flagged_ts_plot <- function(rdi, sensor_col, raw_ts, cols,
                              per_row_subset, tmpdir,
                              sensor_height = NA_real_,
                              regime_shifts = NULL,
                              dpi = NULL, rows = NULL, keep_plot = TRUE) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) return(NULL)

  if (is.na(cols$rdi) || !(sensor_col %in% names(raw_ts))) return(NULL)

  # The rows of this identifier. A caller drawing many sensors of one sheet works
  # them out once (`rows`); working them out here is a pass over the whole column.
  if (is.null(rows)) rows <- which(as.character(raw_ts[[cols$rdi]]) == as.character(rdi))
  if (!length(rows)) return(NULL)
  # Only the columns the line is made of, so a wide sheet is not copied whole.
  need <- unique(c(sensor_col, unlist(cols[c("year", "month", "day", "time")])))
  sub <- raw_ts[rows, intersect(names(raw_ts), need[!is.na(need)]), drop = FALSE]

  sensor_vals <- suppressWarnings(as.numeric(sub[[sensor_col]]))

  # Choose which rows of `sub` to draw as the background line before building
  # the (expensive) datetime axis over them. On a very large sheet, a single raw
  # data identifier can hold millions of measurements. Building POSIXct values
  # for all of them, formatting a hover string for each and passing them to
  # geom_line takes tens of seconds and a large temporary allocation, yet the
  # line never resolves finer than a pixel. The rows of `sub` are in sheet
  # order, which is time order for a logger export, so an even stride over the
  # rows is an even stride in time. `.decimate_flagged_line` keeps that stride
  # (both endpoints included) plus the rows with the minimum and maximum value,
  # so the y-range and any excursion survive. Below the cap it keeps every row.
  # The flagged points are drawn from `per_row_subset` further down, against the
  # full sheet, and are never touched here, so thinning the line cannot drop a
  # flag.
  finite <- which(!is.na(sensor_vals))
  if (length(finite) < 2L) return(NULL)
  draw_rows <- .decimate_flagged_line(finite, sensor_vals)

  ymd_ok <- !any(is.na(unlist(cols[c("year", "month", "day")])))
  if (ymd_ok) {
    time_v <- if (!is.na(cols$time)) sub[[cols$time]][draw_rows] else NULL
    dt <- .build_ts_datetime(sub[[cols$year]][draw_rows],
                               sub[[cols$month]][draw_rows],
                               sub[[cols$day]][draw_rows], time_v)
  } else {
    # When the year, month or day column is missing, the x-axis falls back to
    # the original row index, which keeps the gaps between the kept rows.
    dt <- as.POSIXct(draw_rows, origin = "1970-01-01", tz = "UTC")
  }
  v_draw <- sensor_vals[draw_rows]

  ok <- !is.na(dt) & !is.na(v_draw)
  if (sum(ok) < 2L) return(NULL)

  df_line <- data.frame(.dt = dt[ok], .v = v_draw[ok])
  # Hover text for each point in the interactive widget: the date and time, then
  # the value, which reads better than plotly's default of the raw `.dt` number.
  # The `text` aesthetic is only used by plotly, through ggplotly(): ggplot
  # warns "Ignoring unknown aesthetics: text" and the static PNG ignores it. The
  # text is built only for the decimated points.
  df_line$text <- sprintf("%s \u00b7 %.2f \u00b0C",
                          format(df_line$.dt, "%Y-%m-%d %H:%M"),
                          df_line$.v)

  # The vertical range of the data, used as the y-span of the vertical marker
  # lines below (flatline and regime shift). They are drawn with geom_segment
  # between these two values, because geom_vline exposes no hover text aesthetic
  # to ggplotly, while geom_segment does, so a `text` aesthetic can be attached
  # for the widget's hover.
  y_range <- suppressWarnings(range(df_line$.v, na.rm = TRUE))
  if (!all(is.finite(y_range))) y_range <- c(0, 1)

  # ---- Plot size, resolution and date axis, chosen by the time span.
  # A long record (e.g., several years at 15-minute intervals) squeezes about 5
  # days into one pixel on a narrow plot, so a longer span gets a wider plot and
  # a higher dpi to keep the line legible. The date axis changes with the span
  # as well: e.g., a 3-year span gets quarterly major labels (rotated 45 degrees
  # to fit) and monthly minor gridlines. A higher dpi makes the file about 1.5
  # times larger; rendering stays well under a second per plot.
  span_days <- as.numeric(difftime(max(df_line$.dt), min(df_line$.dt),
                                     units = "days"))
  if (!is.finite(span_days) || span_days < 0L) span_days <- 0L
  if      (span_days <  90)   { plot_w <-  9; plot_dpi <- 350
                                  break_major <- "1 month"
                                  break_minor <- "1 week"
                                  date_lbl    <- "%Y-%m-%d"
                                  rotate_x    <- 0
  } else if (span_days <  365) { plot_w <- 12; plot_dpi <- 400
                                  break_major <- "1 month"
                                  break_minor <- "1 week"
                                  date_lbl    <- "%Y-%m"
                                  rotate_x    <- 0
  } else                        { plot_w <- 14; plot_dpi <- 450
                                  break_major <- "3 months"
                                  break_minor <- "1 month"
                                  date_lbl    <- "%Y-%m"
                                  rotate_x    <- 45
  }
  # The app's check draws its previews at a lower resolution on the same canvas
  # size, so they look the same at a quarter of the file size. The workbook's
  # image keeps the dpi chosen above.
  if (!is.null(dpi)) plot_dpi <- dpi

  # Translate per_row records' raw-row indices into datetime + value.
  flagged_pts    <- NULL
  flatline_rects <- NULL
  if (nrow(per_row_subset) > 0L) {
    fr <- per_row_subset
    # `row` indexes the rows of the whole raw timeseries sheet, not only the
    # subset for this identifier. The date and time parts are taken from raw_ts
    # and combined into a date-time.
    n_ts <- nrow(raw_ts)
    in_range <- fr$row >= 1L & fr$row <= n_ts
    fr <- fr[in_range, , drop = FALSE]
    if (nrow(fr) > 0L && ymd_ok) {
      yr <- raw_ts[[cols$year]][fr$row]
      mo <- raw_ts[[cols$month]][fr$row]
      dy <- raw_ts[[cols$day]][fr$row]
      tv <- if (!is.na(cols$time)) raw_ts[[cols$time]][fr$row] else NULL
      fr$.dt <- .build_ts_datetime(yr, mo, dy, tv)
      fr$.v  <- suppressWarnings(as.numeric(fr$value))
      fr <- fr[!is.na(fr$.dt) & !is.na(fr$.v), , drop = FALSE]
      # Per-point hover text for the dynamic widget - flag code +
      # datetime + value.
      if (nrow(fr) > 0L) {
        fr$text <- sprintf("%s \u00b7 %s \u00b7 %.2f \u00b0C",
                            fr$flag_code,
                            format(fr$.dt, "%Y-%m-%d %H:%M"),
                            fr$.v)
      }

      # A flatline run is drawn as a translucent rectangle over its whole
      # length, so that a stuck run of, e.g., 13 hours is visible at any zoom.
      # The check gives one row per run, with note = "run length = N"; N is read
      # back out of the note and used to look up the timestamp of the end of the
      # run in raw_ts.
      #
      # The flatline rows also stay in the point overlay. Without them, the
      # colour legend would have no TEMP_FLATLINE_SUSPECTED entry and the blue
      # band would be unnamed. The point at the start of the run is also the
      # marker that is always visible for a run shorter than a day.
      fl_mask <- fr$flag_code == "TEMP_FLATLINE_SUSPECTED"
      if (any(fl_mask)) {
        fr_fl <- fr[fl_mask, , drop = FALSE]
        run_len <- suppressWarnings(as.integer(
          sub(".*run length\\s*=\\s*(\\d+).*", "\\1",
              as.character(fr_fl$note))))
        end_row <- fr_fl$row + ifelse(is.na(run_len) | run_len < 1L,
                                        0L, run_len - 1L)
        end_row <- pmin(end_row, n_ts)
        yr_e <- raw_ts[[cols$year]][end_row]
        mo_e <- raw_ts[[cols$month]][end_row]
        dy_e <- raw_ts[[cols$day]][end_row]
        tv_e <- if (!is.na(cols$time)) raw_ts[[cols$time]][end_row] else NULL
        fr_fl$.dt_end <- .build_ts_datetime(yr_e, mo_e, dy_e, tv_e)
        fr_fl <- fr_fl[!is.na(fr_fl$.dt_end), , drop = FALSE]
        if (nrow(fr_fl) > 0L) flatline_rects <- fr_fl
      }
      if (nrow(fr) > 0L) flagged_pts <- fr
    }
  }

  # The subtitle counts what was actually plotted, not the findings in
  # per_row_subset. Otherwise the caption could say "1 TEMP_SPIKE_SUSPECTED"
  # next to a plot with no orange dot. This happens when the year, month or day
  # of a flagged row cannot be read. The check still records the spike, because
  # it only needs the value, but the filter on `.dt` and `.v` above drops the
  # row, as a dot cannot be placed at an unknown date. Findings dropped this way
  # are still listed in the Temperature findings tab, so when N > 0 are dropped,
  # the subtitle adds "(+N not plotted: missing date)" to point the curator
  # there.
  drawn_subset <- if (!is.null(flagged_pts) && nrow(flagged_pts) > 0L)
                      flagged_pts
                    else per_row_subset[FALSE, , drop = FALSE]
  n_dropped <- nrow(per_row_subset) - nrow(drawn_subset)
  subtitle_txt <- .summarise_flagged_counts(drawn_subset)
  subtitle_md  <- .summarise_flagged_counts_md(drawn_subset)
  if (n_dropped > 0L) {
    drop_suffix_txt <- sprintf("  (+%d not plotted: missing date)",
                                n_dropped)
    drop_suffix_md  <- sprintf(
      "  <span style='color:#666; font-style:italic'>(+%d not plotted: missing date)</span>",
      n_dropped)
    subtitle_txt <- paste0(subtitle_txt, drop_suffix_txt)
    subtitle_md  <- paste0(subtitle_md,  drop_suffix_md)
  }
  has_ggtext   <- requireNamespace("ggtext", quietly = TRUE)

  # Plot title: the RDI and the sensor column. When SENSOR_HEIGHT is known, the
  # title also gives the depth band, so curators see at a glance which sensor
  # band the bounds were dispatched to.
  height_label <- if (!is.na(sensor_height)) {
    band <- if (sensor_height > 0)  "air"
            else if (sensor_height == 0) "surface"
            else                          "buried"
    sprintf("%+g cm, %s", sensor_height, band)
  } else NA_character_
  title_txt <- if (!is.na(height_label))
                  sprintf("%s  \u00b7  %s  \u00b7  %s", rdi, sensor_col, height_label)
                else sprintf("%s  \u00b7  %s", rdi, sensor_col)

  p <- ggplot2::ggplot(df_line, ggplot2::aes(x = .dt, y = .v))

  # The flatline rectangles are added before the line, so that they sit behind
  # it. The point at the start of each run (drawn with the same colour scale as
  # the other flag points, in the geom_point block further down) gives the
  # legend entry, and keeps a run shorter than a day visible when its rectangle
  # is only a few pixels wide.
  if (!is.null(flatline_rects)) {
    p <- p + ggplot2::geom_rect(
      data = flatline_rects,
      inherit.aes = FALSE,
      ggplot2::aes(xmin = .dt, xmax = .dt_end,
                    ymin = -Inf, ymax = Inf),
      fill = .TEMP_FLAG_COLORS[["TEMP_FLATLINE_SUSPECTED"]],
      alpha = 0.18
    )
    # A vertical line at the start of each flatline run, drawn with geom_segment
    # rather than geom_vline, so that the hover of the dynamic widget reads
    # "Flatline run start: <date>" instead of plotly's default "xintercept:
    # 1227225600", which is the date as epoch seconds. It also makes sure the
    # widget shows some marker: plotly::ggplotly does not reliably keep
    # geom_rect with inherit.aes = FALSE, and the shading disappears in the
    # widget on most browsers. The PNG keeps both, so it also shows the length
    # of the run.
    fl_seg <- data.frame(
      .dt   = flatline_rects$.dt,
      .ymin = y_range[1],
      .ymax = y_range[2],
      text  = sprintf("Flatline run start: %s",
                       format(flatline_rects$.dt, "%Y-%m-%d")),
      stringsAsFactors = FALSE
    )
    p <- p + ggplot2::geom_segment(
      data = fl_seg,
      inherit.aes = FALSE,
      ggplot2::aes(x = .dt, xend = .dt,
                    y = .ymin, yend = .ymax,
                    text = text),
      colour     = .TEMP_FLAG_COLORS[["TEMP_FLATLINE_SUSPECTED"]],
      linewidth  = 0.45,
      alpha      = 0.7
    )
  }
  p <- p +
    # The `text` aesthetic gives plotly its hover text for each point, through
    # ggplotly(tooltip = "text"). At build time ggplot warns "Ignoring unknown
    # aesthetics: text" but still draws the line.
    #
    # `group = 1` is required. Without it, ggplot takes `text` (different for
    # every row) as a grouping variable, so each point ends up in a group of its
    # own and geom_line() has nothing to connect. The static PNG then shows only
    # the points and segments, and the plotly trace is broken into pieces ([v0,
    # null, v1, null, ...]). Putting all rows in group 1 gives one connected
    # line.
    ggplot2::geom_line(ggplot2::aes(text = text, group = 1),
                        colour = "#374151", linewidth = 0.3, alpha = 0.65) +
    ggplot2::scale_x_datetime(
      date_breaks       = break_major,
      date_minor_breaks = break_minor,
      date_labels       = date_lbl
    ) +
    ggplot2::theme_minimal(base_size = 9) +
    ggplot2::theme(
      plot.title    = ggplot2::element_text(size = 11, face = "bold"),
      # ggtext::element_markdown when available so the subtitle's
      # "N FLAG_CODE" fragments can be coloured to match the flag's
      # palette entry. Falls back to plain grey text when ggtext isn't
      # installed.
      plot.subtitle = if (has_ggtext)
                          ggtext::element_markdown(size = 9)
                        else
                          ggplot2::element_text(size = 9,
                                                  colour = "#666666"),
      legend.position = "bottom",
      legend.key.size = ggplot2::unit(0.4, "cm"),
      axis.text.x   = ggplot2::element_text(
                        size  = 8,
                        angle = rotate_x,
                        hjust = if (rotate_x > 0) 1 else 0.5)
    ) +
    ggplot2::labs(x = NULL, y = "Temperature (\u00b0C)",
                  title = title_txt,
                  subtitle = if (has_ggtext) subtitle_md else subtitle_txt,
                  colour = "Code")
  if (!is.null(flagged_pts)) {
    # The points are small so that dense clusters do not blob together: a large
    # cluster of range violations at the temperature floor would look like a
    # solid mass at a larger size.
    #
    # Each flag has its own shape (.TEMP_FLAG_SHAPES). If, e.g., a spike dot
    # (orange) and a range dot (red) fall on the same date-time and value, the
    # geom drawn second covers the first and one colour disappears. With
    # different shapes both stay visible: the circle fills the centre and the
    # corners of the triangle stick out, so a row with both flags reads as a
    # circle inside a triangle. Rows with one flag are not affected.
    p <- p + ggplot2::geom_point(
      data = flagged_pts,
      ggplot2::aes(x = .dt, y = .v,
                    colour = flag_code, shape = flag_code,
                    text = text),
      size = 1.6, alpha = 0.85, stroke = 0.6
    ) + ggplot2::scale_colour_manual(
      values = .TEMP_FLAG_COLORS,
      breaks = names(.TEMP_FLAG_COLORS),
      drop = TRUE
    ) + ggplot2::scale_shape_manual(
      values = .TEMP_FLAG_SHAPES,
      breaks = names(.TEMP_FLAG_SHAPES),
      drop = TRUE
    ) + ggplot2::guides(
      # Enlarge the legend symbols so that the flag colours and shapes stay
      # readable at the small size used in the plot. `colour` and `shape` need
      # the same title and the same override.aes; otherwise ggplot splits them
      # into two legends.
      colour = ggplot2::guide_legend(
        title = "Code",
        override.aes = list(size = 3)
      ),
      shape  = ggplot2::guide_legend(
        title = "Code",
        override.aes = list(size = 3)
      )
    )
  }

  # Regime shifts: a magenta vertical line, with a label, at each detected shift
  # date. Magenta is deliberately different from the orange and red of the
  # flags, so that curators do not mistake it for a flag on a row: it marks a
  # change over time, not a single measurement.
  if (!is.null(regime_shifts) && nrow(regime_shifts) > 0L) {
    shift_pos <- as.POSIXct(regime_shifts$shift_date, tz = "UTC")
    # geom_segment is used instead of geom_vline so that the hover of the widget
    # can show "Regime shift: ~<date>" rather than the default "xintercept:
    # <epoch_seconds>". ggplotly with tooltip = "text" picks up the `text`
    # aesthetic.
    shift_seg <- data.frame(
      .dt   = shift_pos,
      .ymin = y_range[1],
      .ymax = y_range[2],
      text  = sprintf("Regime shift: ~%s",
                       format(regime_shifts$shift_date, "%Y-%m-%d")),
      stringsAsFactors = FALSE
    )
    # The dashed line is mapped to an aesthetic rather than set to a fixed
    # value, so it gets a legend entry of its own. Otherwise, the legend would
    # list the flag dots but not these lines. The legend key takes the magenta
    # of the layer.
    p <- p + ggplot2::geom_segment(
      data = shift_seg,
      inherit.aes = FALSE,
      ggplot2::aes(x = .dt, xend = .dt,
                    y = .ymin, yend = .ymax,
                    text = text, linetype = "Regime shift (around this date)"),
      colour    = "#A21CAF",      # magenta
      linewidth = 0.6, alpha = 0.9
    ) + ggplot2::scale_linetype_manual(
      name = NULL, values = c("Regime shift (around this date)" = "dashed"))
    # Each shift is labelled with its date. annotate("text", y = Inf) is dropped
    # when plotly::ggplotly converts the plot, because Inf does not translate to
    # plotly's coordinates reliably. The labels therefore use a data-bound geom
    # with a real y coordinate at the top of the data range, which converts
    # cleanly and looks the same in the PNG. The labels sit a little inside the
    # top of the range, so that ggrepel has room to move them into the panel; a
    # plain geom_text at y = max(value) is cut off at the panel edge.
    #
    # The tilde in front of the date marks it as approximate: the algorithm
    # picks one day from a comparison of 14-day and 30-day windows, so the real
    # change is "around" that date, not exact.
    y_top <- y_range[2]
    label_df <- data.frame(
      .dt   = shift_pos,
      .v    = y_top,
      label = sprintf("~%s",
                       format(regime_shifts$shift_date, "%Y-%m-%d")),
      stringsAsFactors = FALSE
    )
    if (requireNamespace("ggrepel", quietly = TRUE)) {
      # The labels are boxed (white fill, magenta border and magenta text) so
      # that the dates stay readable over any data background; plain text
      # disappears into dense oscillating lines. geom_label_repel moves
      # overlapping labels apart and keeps them inside the panel, without manual
      # offsets. segment.colour = NA hides the line from each label back to its
      # anchor, because the magenta vertical line is already at the right x
      # position.
      p <- p + ggrepel::geom_label_repel(
        data = label_df,
        inherit.aes = FALSE,
        ggplot2::aes(x = .dt, y = .v, label = label),
        colour          = "#A21CAF",
        fill            = "white",
        label.size      = 0.3,    # border thickness
        size            = 2.8,
        fontface        = "italic",
        direction       = "y",
        nudge_y         = -diff(y_range) * 0.04,
        box.padding     = 0.5,
        point.padding   = 0,
        segment.colour  = NA,
        max.overlaps    = Inf,
        seed            = 1L
      )
    } else {
      p <- p + ggplot2::geom_text(
        data = label_df,
        inherit.aes = FALSE,
        ggplot2::aes(x = .dt, y = .v, label = label),
        colour   = "#A21CAF",
        size     = 2.8,
        fontface = "italic",
        hjust    = -0.05,
        vjust    = -0.5
      )
    }
  }

  png_path <- file.path(tmpdir,
                         sprintf("%s.png",
                                 .slugify_for_filename(paste(rdi, sensor_col, sep = "_"))))
  device <- if (exists(".utf8_png_device", mode = "function"))
              .utf8_png_device()
            else NULL
  # .muffle_text_aes_warning silences the per-layer warning "Ignoring unknown
  # aesthetics: text". `text` is an aesthetic only for plotly, used by ggplotly
  # in the dynamic widget. The PNG renderer correctly ignores it, but ggplot
  # warns once per layer at build time. suppressWarnings alone misses some of
  # these warnings in recent ggplot versions, so the muffler uses
  # withCallingHandlers and the muffleWarning restart instead.
  ok_save <- tryCatch({
    .muffle_text_aes_warning({
      if (is.null(device)) {
        ggplot2::ggsave(png_path, p, width = plot_w, height = 3,
                         dpi = plot_dpi, units = "in", bg = "white")
      } else {
        ggplot2::ggsave(png_path, p, width = plot_w, height = 3,
                         dpi = plot_dpi, units = "in", bg = "white",
                         device = device)
      }
    })
    TRUE
  }, error = function(e) FALSE)
  if (!isTRUE(ok_save) || !file.exists(png_path)) return(NULL)

  list(
    rdi          = rdi,
    sensor_col   = sensor_col,
    path         = png_path,
    n_flags      = if (is.null(flagged_pts)) 0L else nrow(flagged_pts),
    summary      = subtitle_txt,
    summary_html = subtitle_md,
    width_in     = plot_w,
    height_in    = 3,
    dpi          = plot_dpi,
    # ggplot object kept for downstream plotly::ggplotly() conversion, and only
    # when asked for (the interactive widgets, which are off by default,
    # .review_ts_widgets). The object holds the function's frame, with a copy of
    # the sensor's rows, so keeping all of them kept a good part of the sheet in
    # memory for as long as the list lived (measured at 20 million rows: 1.7 GiB).
    ggplot       = if (isTRUE(keep_plot)) p else NULL
  )
}


#' Build the plot descriptors for the flagged timeseries of one dataset. Returns
#' a list of entries, each with `rdi`, `sensor_col`, `path`, `n_flags` and
#' `summary`. At most .TEMP_FLAG_PLOT_CAP_PER_DATASET plots are made. NULL when
#' no plot could be drawn.
#'
#' The workbook calls it for its own images: each plot gets the dpi that suits
#' its time span, and the ggplot objects are kept only when the interactive
#' widgets are on. The app's check calls it for its previews (ts_previews.R)
#' with a lower `dpi`, no objects kept, and two extra arguments. `deadline` is a
#' time, on the clock of `proc.time()[["elapsed"]]`, after which no further
#' sensor is started. `stats` is an environment that receives `planned` (the
#' sensors chosen, after the cap), `total` (the sensors with a finding, before
#' the cap), `failed`, and `errors` (the message of each plot that stopped with
#' an error). Without `stats`, such a plot gives a warning.
#' @keywords internal
#' @noRd
.build_flagged_ts_plots <- function(temperature_bundle, dataset_sheets, tmpdir,
                                      regime_shifts = NULL,
                                      cleaned_sheets = NULL,
                                      dpi = NULL, keep_plot = FALSE,
                                      deadline = NULL, stats = NULL) {
  note <- function(...) if (is.environment(stats)) list2env(list(...), envir = stats)
  note(planned = 0L, total = 0L, failed = 0L, errors = character(0))
  if (is.null(temperature_bundle) || is.null(temperature_bundle$per_row) ||
        nrow(temperature_bundle$per_row) == 0L) return(NULL)
  if (is.null(dataset_sheets) || length(dataset_sheets) == 0L) return(NULL)
  if (!requireNamespace("ggplot2", quietly = TRUE)) return(NULL)

  ts_name <- .find_ts_sheet_name(dataset_sheets)
  if (is.null(ts_name)) return(NULL)
  raw_ts  <- dataset_sheets[[ts_name]]
  # Plot from the date-cleaned sheet when there is one. The year, month and day
  # of the pre-canonicalisation snapshot can still hold raw Excel or epoch
  # serial numbers, which the datetime build cannot place. In multi-sensor
  # template submissions they are stored inconsistently per logger, so those
  # datasets would get no flagged plots. The cleaned sheet has uniform year,
  # month and day, and it is the frame that `per_row$row` already indexes, so it
  # can be plotted and its rows line up with the findings. Its row count does
  # not matter. A sheet that lost rows after loading (a shared day left out,
  # identical rows collapsed in clean) is still the one `per_row$row` counts,
  # and the raw sheet would put each finding on the wrong measurement.
  cleaned_ts <- if (!is.null(cleaned_sheets) &&
                    is.data.frame(cleaned_sheets[[ts_name]]) &&
                    nrow(cleaned_sheets[[ts_name]]) > 0L)
                  cleaned_sheets[[ts_name]] else NULL
  if (!is.null(cleaned_ts)) raw_ts <- cleaned_ts
  cols    <- .resolve_ts_columns(raw_ts)

  # Look up SENSOR_HEIGHT in the Metadata sheet, for the plot title. When there
  # is no Metadata sheet, the height is NA and the title leaves out the depth.
  # When the temperature helper function is not available, only the lookup by
  # RDI alone below is used.
  meta_name <- {
    nms  <- names(dataset_sheets)
    cano <- toupper(gsub("[^A-Za-z0-9]+", "_", nms))
    hit  <- which(cano == "METADATA")
    if (length(hit)) nms[hit[1]] else NA_character_
  }
  meta_df <- if (!is.na(meta_name)) dataset_sheets[[meta_name]] else NULL

  # The height is first looked up for the exact sensor, by matching the (RDI,
  # SENSOR_CODE) pair to a row of the Metadata sheet. In a wide-format TMS-4
  # file, e.g., the columns T1, T2 and T3 correspond to Metadata rows with those
  # SENSOR_CODE values. If that finds nothing, as in a long-format file where
  # sensor_col is the generic "clim_ts_values" and the RDI itself names the
  # sensor (e.g., "94100008_T1"), the first SENSOR_HEIGHT row of the RDI alone
  # is used. That gives long-format plots the height in their title too.
  strict_lookup <- if (!is.null(meta_df) &&
                         exists(".temp_sensor_height_lookup",
                                mode = "function")) {
                     .temp_sensor_height_lookup(meta_df)
                   } else {
                     function(rdi, sensor_col) NA_real_
                   }
  rdi_only_h_lookup <- {
    if (is.null(meta_df) || !is.data.frame(meta_df)) {
      function(rdi) NA_real_
    } else {
      rcol <- grep("^RAW_DATA_IDENTIFIER$", names(meta_df),
                    ignore.case = TRUE, value = TRUE)[1]
      hcol <- grep("^SENSOR_HEIGHT$", names(meta_df),
                    ignore.case = TRUE, value = TRUE)[1]
      if (is.na(rcol) || is.na(hcol)) {
        function(rdi) NA_real_
      } else {
        rv <- as.character(meta_df[[rcol]])
        hv <- suppressWarnings(as.numeric(meta_df[[hcol]]))
        function(rdi) {
          hits <- which(rv == as.character(rdi))
          if (length(hits) == 0L) return(NA_real_)
          hv[hits[1]]
        }
      }
    }
  }
  height_lookup <- function(rdi, sensor_col) {
    h <- strict_lookup(rdi, sensor_col)
    if (!is.na(h)) return(h)
    rdi_only_h_lookup(rdi)
  }

  pr <- temperature_bundle$per_row
  pair_keys <- paste(pr$rdi, pr$sensor_col, sep = "")
  pairs <- unique(data.frame(rdi = pr$rdi, sensor_col = pr$sensor_col,
                                 key = pair_keys, stringsAsFactors = FALSE))
  total <- nrow(pairs)
  capped <- total > .TEMP_FLAG_PLOT_CAP_PER_DATASET
  if (capped) {
    pairs <- pairs[seq_len(.TEMP_FLAG_PLOT_CAP_PER_DATASET), , drop = FALSE]
  }

  out <- list()
  manifest <- list()
  errs <- character(0)
  # The rows of each identifier, found once for the sheet: a sheet of millions of
  # rows is otherwise read through again for every sensor.
  rdi_names <- unique(as.character(pairs$rdi))
  rows_of <- if (!is.na(cols$rdi)) local({
    rdi_chr <- as.character(raw_ts[[cols$rdi]])
    lapply(rdi_names, function(r) which(rdi_chr == r))
  })
  for (i in seq_len(nrow(pairs))) {
    if (!is.null(deadline) && proc.time()[["elapsed"]] > deadline) {
      errs <- c(errs, "no time left to draw the rest")
      break
    }
    rdi <- pairs$rdi[i]
    sc  <- pairs$sensor_col[i]
    sub_pr <- pr[pr$rdi == rdi & pr$sensor_col == sc, , drop = FALSE]
    sensor_h <- height_lookup(rdi, sc)
    # Per-(rdi, sensor_col) regime shifts to overlay on the plot.
    sub_shifts <- if (!is.null(regime_shifts) && nrow(regime_shifts) > 0L)
                     regime_shifts[regime_shifts$rdi == rdi &
                                     regime_shifts$sensor_col == sc, ,
                                    drop = FALSE]
                   else NULL
    info <- tryCatch(
      # Wrap the whole build (not just ggsave): the "unknown aesthetics: text"
      # warning fires at layer construction inside .render_flagged_ts_plot.
      .muffle_text_aes_warning(
        .render_flagged_ts_plot(rdi, sc, raw_ts, cols, sub_pr, tmpdir,
                       sensor_height = sensor_h,
                       regime_shifts = sub_shifts,
                       dpi = dpi, keep_plot = keep_plot,
                       rows = if (!is.null(rows_of)) rows_of[[match(as.character(rdi), rdi_names)]])),
      error = function(e) {
        errs <<- c(errs, conditionMessage(e))
        # The app's check reports a failed plot on its own log line, and the
        # sensor's name is a submitted value, which stays out of the log.
        if (!is.environment(stats))
          warning(sprintf("[B5a] plot failed for %s/%s: %s",
                          rdi, sc, conditionMessage(e)))
        NULL
      }
    )
    if (!is.null(info)) {
      out[[length(out) + 1L]] <- info
      # `codes`: the findings this sensor has (the Findings tab's links to its plot).
      manifest[[length(manifest) + 1L]] <- data.frame(
        file = basename(info$path), rdi = as.character(rdi),
        sensor = as.character(sc), height = sensor_h,
        codes = paste(sort(unique(as.character(sub_pr$flag_code))), collapse = " "),
        stringsAsFactors = FALSE)
    }
  }
  note(planned = nrow(pairs), total = total, failed = nrow(pairs) - length(out), errors = errs)
  if (length(out) == 0L) return(NULL)
  # Sidecar manifest so a viewer (the app's Flagged-timeseries tab) can label
  # each plot with its RDI / sensor / placement without re-deriving it from the
  # slugified filename.
  try(utils::write.csv(do.call(rbind, manifest),
                       file.path(tmpdir, "_manifest.csv"), row.names = FALSE),
      silent = TRUE)
  attr(out, "capped") <- capped
  attr(out, "total") <- total
  out
}


#' Whether a sheet looks like a timeseries sheet. Such sheets are left out of
#' the for-review xlsx for three reasons: their row counts can reach Excel's
#' limit of 1,048,576 rows, writing them takes minutes, and submitters rarely
#' edit individual timeseries rows in Excel.
#'
#' Sheets whose name is METADATA or PEOPLE, starts with VEGETATION, SPECIES or
#' README, or contains HABITAT, PEATLAND or GROUNDWATER (e.g., APP HABITAT
#' TYPES, PEATLAND METADATA) are never classified as timeseries, whatever their
#' columns. A sheet named PEAT DATA is not covered by this guard.
#' The guard is needed because a Metadata sheet has both a `Raw_data_identifier`
#' column, the link to the timeseries, and a time-like column (`TIME_DIFFERENCE`
#' or a timezone offset). The column-based `is_timeseries_sheet()` therefore
#' mistakes it for a timeseries sheet. Without the guard, the Metadata sheet of
#' every submission would be silently left out of the for-review xlsx.
#'
#' For other sheet names (e.g., Raw_data_1, ts_data), the sheet is a timeseries
#' sheet when `is_timeseries_sheet()` in assemble_bexis.R says so from the
#' columns. Otherwise, or when that function is not available (e.g., in isolated
#' smoke tests), a fallback that looks only at the column names decides: a
#' time-like column plus a raw data identifier column or a synonym of it.
#' @keywords internal
#' @noRd
.looks_like_timeseries <- function(df, sheet_name = NULL) {
  if (is.null(df) || !is.data.frame(df) || ncol(df) < 3L) return(FALSE)

  # Name guard: a sheet with one of the known non-timeseries names is never a
  # timeseries sheet.
  if (!is.null(sheet_name)) {
    sname_upper <- toupper(trimws(sheet_name))
    if (grepl("^METADATA$", sname_upper) ||
        grepl("^PEOPLE$",   sname_upper) ||
        grepl("^VEGETATION", sname_upper) ||
        grepl("^SPECIES",    sname_upper) ||
        grepl("^README",     sname_upper) ||
        grepl("HABITAT",     sname_upper) ||
        grepl("PEATLAND",    sname_upper) ||
        grepl("GROUNDWATER", sname_upper)) {
      return(FALSE)
    }
  }

  if (exists("is_timeseries_sheet", mode = "function")) {
    if (isTRUE(is_timeseries_sheet(df))) return(TRUE)
  }
  # Fallback: the sheet has a time-like column and a raw data identifier column
  # or a synonym of it.
  nms <- toupper(gsub("\\*$", "", trimws(names(df))))
  has_time <- any(grepl("^TIME(\\b|$|_)", nms))
  has_id   <- any(grepl("^RAW_DATA_IDENTIFIER", nms)) ||
              any(nms %in% c("SENSOR", "LOGGER", "DEVICE_ID",
                              "DEVICE", "STATION"))
  has_time && has_id
}


# =============================================================================
# PUBLIC API
# =============================================================================

#' Write `<id>_for_review.xlsx` for one dataset.
#'
#' @param identifier        Dataset identifier.
#' @param dataset_sheets    Named list of the submitter's sheets, snapshotted
#'                          POST strip_instruction_rows (so template noise is
#'                          gone) but BEFORE any canonicalisation runs (so
#'                          values + column names are exactly what the
#'                          submitter wrote).
#' @param per_row_issues_all  Aggregate per-row issues for the whole batch
#'                          (output of `gather_per_row_issues()`).
#' @param output_dir        Reports root. File path will be
#'                          `<output_dir>/<verdict>/<identifier>/<identifier>_for_review.xlsx`
#'                          (or `<output_dir>/<identifier>/...` when verdict
#'                          is UNKNOWN).
#' @return Invisibly the path written, or NA on failure / empty input.
#' @noRd
export_annotated_one <- function(identifier,
                                  dataset_sheets,
                                  per_row_issues_all,
                                  output_dir,
                                  verdict       = "UNKNOWN",
                                  geo_result    = NULL,
                                  temp_bundle   = NULL,
                                  regime_bundle = NULL,
                                  schema        = NULL,
                                  advisories    = NULL,
                                  cleaned_sheets = NULL,
                                  dup_table     = NULL) {
  if (is.null(dataset_sheets) || length(dataset_sheets) == 0L) {
    return(invisible(NA_character_))
  }
  pr_one <- if (is.null(per_row_issues_all) ||
                nrow(per_row_issues_all) == 0L) {
    .empty_per_row_df()
  } else {
    per_row_issues_all[per_row_issues_all$identifier == identifier, ,
                        drop = FALSE]
  }

  # The workbook goes in the dataset's folder: `<output_dir>/<VERDICT>/<id>/`,
  # or `<output_dir>/<id>/` when the verdict is UNKNOWN (the caller gave none).
  # It is for curators, like the PDF report, so it sits next to
  # `<id>-report.pdf` and not inside `data/`. The top level of the folder is for
  # people; `data/` holds the machine-readable files (BEXIS zip, plain RDS,
  # transformations CSV, per-sheet CSVs), and `figures/` holds the plots the PDF
  # embeds.
  v <- toupper(as.character(verdict))
  ds_dir <- if (nzchar(v) && !identical(v, "UNKNOWN"))
              file.path(output_dir, v, identifier)
            else file.path(output_dir, identifier)
  if (!dir.exists(ds_dir)) dir.create(ds_dir, recursive = TRUE)
  path <- file.path(ds_dir, sprintf("%s_for_review.xlsx", identifier))

  # The flag codes that fired for this dataset. They are passed to
  # `.write_for_review_xlsx_styled()` so that it can add a "Flag glossary" tab
  # with only those codes, which means a submitter reads only the entries that
  # apply to their file. The glossary with every code,
  # FLAG_GLOSSARY_MASTER.xlsx, is a separate file that export_annotated_batch()
  # writes once per batch.
  fired_codes <- if (nrow(pr_one) > 0L) unique(pr_one$flag_code)
                 else character(0)

  advisories_df <- .build_advisories_df(advisories)

  # Decide which sheets go into the workbook. Every sheet that is present is
  # included, so that a curator never has to wonder where a sheet (e.g.,
  # Vegetation_data) went. The exception is the timeseries sheets. They are
  # always skipped, because of Excel's row limit and slow writing, and are
  # listed with that reason in the "Sheets not exported" notes block. All other
  # sheets are kept, with the columns _FLAGS_ and _MAX_SEVERITY_ added (empty
  # for a sheet without findings). A sheet with no findings and no
  # transformations is kept as well: leaving it out would hide, e.g., a partly
  # filled vegetation sheet in a submission where the other sheets are complete.
  #
  # The transformation log and the flag table still pull from `tx_records` for
  # the Transformations tab below.
  tx_records <- NULL
  if (exists("get_transformations", mode = "function")) {
    tx_records <- tryCatch(get_transformations(identifier),
                            error = function(e) NULL)
  }

  skipped_ts_names    <- character(0)
  skipped_clean_names <- character(0)   # kept so the code further down still works
  # The empty optional sheets left out, at load or assembly (omit_empty_optional).
  skipped_empty_names <- if (is.data.frame(tx_records) && nrow(tx_records))
    unique(stats::na.omit(tx_records$sheet[tx_records$stage %in% "omit_empty_optional"]))
    else character(0)
  augmented <- list()
  for (sname in names(dataset_sheets)) {
    sh <- dataset_sheets[[sname]]
    if (.looks_like_timeseries(sh, sheet_name = sname)) {
      skipped_ts_names <- c(skipped_ts_names, sname)
      next
    }
    augmented[[sname]] <- .augment_sheet_with_flags(sh, sname, pr_one)
  }
  # Built once the tabs are known: its "Sample rows" are the tabs' own row
  # numbers, and a sheet left out gets none.
  summary_df <- .build_summary_df(pr_one, tabs = .review_tab_header_rows(augmented),
                                  meta_ids = attr(geo_result, "meta_ids"))
  # The skipped timeseries sheets are listed in a separate table below the
  # findings on the Summary sheet. They are passed to the writer on their own
  # and not merged into the findings, so that a sheet left out for export
  # reasons is not mistaken for an issue that was found.

  # The Transformations table of this dataset: one row per record in the
  # transformation log. It holds the same data as Section 5 of the PDF, in a tab
  # of this workbook, so that the curator does not have to switch to the PDF to
  # see what was changed. It is empty when no transformation happened, and the
  # writers then skip the tab.
  transformations_df <- .build_transformations_df(tx_records)

  # The temperature findings are passed in by the caller, not read from a store
  # that lives in the R session. Otherwise the workbook would have an empty
  # temperature tab after a partial re-run in a new R session.
  temp_pr_bundle <- temp_bundle

  # A SCHEMA_EMPTY_COLUMN finding applies to a whole column, so it has no row to
  # highlight (row is NA in per_row_issues). This builds, for each sheet, a list
  # of the affected columns with their severity, so that the writer can colour
  # those column headers with the severity fill. That gives the curator a visual
  # cue on the sheet itself; otherwise these findings only appear in the Summary
  # tab.
  col_level_map <- list()
  if (nrow(pr_one) > 0L) {
    col_lv <- pr_one[is.na(pr_one$row) &
                      pr_one$flag_code == "SCHEMA_EMPTY_COLUMN" &
                      !is.na(pr_one$column) & nzchar(pr_one$column), ,
                     drop = FALSE]
    if (nrow(col_lv) > 0L) {
      # Key by canonical sheet name so the lookup at the data-sheet
      # writer (also keyed canonical via .canonical_sheet_name(sname))
      # matches regardless of which casing the validator emitted.
      col_level_map <- split(col_lv[, c("column", "severity")],
                              .canonical_sheet_name(col_lv$sheet))
    }
  }

  # Resolve Metadata sheet key (raw submitter casing - "Metadata",
  # "METADATA", etc. - normalised to UPPER_SNAKE for matching).
  meta_key <- {
    ks <- names(dataset_sheets)
    ns <- toupper(gsub("[^A-Za-z0-9]+", "_", ks))
    hit <- which(ns == "METADATA")
    if (length(hit)) ks[hit[1L]] else NA_character_
  }
  metadata_df <- if (!is.na(meta_key)) dataset_sheets[[meta_key]] else NULL

  if (requireNamespace("openxlsx", quietly = TRUE)) {
    .write_for_review_xlsx_styled(path, summary_df, augmented,
                                    skipped_ts_names    = skipped_ts_names,
                                    skipped_clean_names = skipped_clean_names,
                                    skipped_empty_names = as.character(skipped_empty_names),
                                    transformations_df  = transformations_df,
                                    advisories_df       = advisories_df,
                                    temperature_bundle  = temp_pr_bundle,
                                    regime_bundle       = regime_bundle,
                                    col_level_map       = col_level_map,
                                    verdict             = verdict,
                                    geo_result          = geo_result,
                                    metadata_df         = metadata_df,
                                    fired_codes         = fired_codes,
                                    pr_one              = pr_one,
                                    schema              = schema,
                                    dataset_sheets      = dataset_sheets,
                                    cleaned_sheets      = cleaned_sheets,
                                    dup_table           = dup_table)
  } else if (requireNamespace("writexl", quietly = TRUE)) {
    .write_for_review_xlsx_plain(path, summary_df, augmented,
                                   skipped_ts_names    = skipped_ts_names,
                                   skipped_clean_names = skipped_clean_names,
                                   transformations_df  = transformations_df,
                                   temperature_bundle  = temp_pr_bundle,
                                   regime_bundle       = regime_bundle,
                                   verdict             = verdict,
                                   fired_codes         = fired_codes)
  } else {
    warning(sprintf("export_annotated [%s]: neither openxlsx nor writexl ",
                    "available; skipping for-review xlsx."), identifier)
    return(invisible(NA_character_))
  }
  invisible(path)
}

#' Batch wrapper. Goes through every identifier with assembled data and writes
#' `<id>_for_review.xlsx` in its dataset folder under `output_dir`. Also writes
#' `FLAG_GLOSSARY_MASTER.xlsx`, the glossary of all flag codes, once into
#' `output_dir`, and removes any `_FLAGS_GLOSSARY` file left there by an older
#' run.
#'
#' @param identifiers       Character vector of dataset identifiers to write.
#' @param norm_orig         Per-dataset list of sheet lists (post-strip,
#'                          pre-canonicalise snapshot of norm$data).
#' @param mc_results        validate_microclimate_batch()$results.
#' @param sl_results        validate_sensor_length_batch()$results.
#' @param hb_results        validate_habitat_batch()$results.
#' @param schema_results    validate_schema_batch().
#' @param output_dir        Reports root (default "output/reports").
#' @return Named list of `(identifier -> path)` mappings.
#' @noRd
export_annotated_batch <- function(identifiers,
                                    norm_orig,
                                    mc_results       = NULL,
                                    sl_results       = NULL,
                                    hb_results       = NULL,
                                    schema_results   = NULL,
                                    crossref_results = NULL,
                                    ts_results       = NULL,
                                    temp_results     = NULL,
                                    temp_bundles     = NULL,
                                    regime_bundles   = NULL,
                                    geo_results      = NULL,
                                    report           = NULL,
                                    schema           = NULL,
                                    output_dir       = "output/reports",
                                    verdicts         = NULL,
                                    canonicalise_special_flags = NULL,
                                    cleaned_data     = NULL) {
  # Reload the transformation log from the manifest on disk when the log in
  # memory is empty. render_report_batch() empties the in-memory log
  # (.transform_env) for each dataset right after writing its TSV. By the time
  # this code runs, get_transformations(id) would therefore be empty for every
  # dataset, and the Transformations tab would never appear in the for-review
  # xlsx. Reading the manifest also works when the pipeline steps are reordered
  # or only part of a batch is re-run.
  if (exists("load_transformations_from_manifest", mode = "function") &&
      exists(".transform_env", mode = "environment")) {
    if (length(.transform_env$records) == 0L) {
      tryCatch(load_transformations_from_manifest(output_dir),
               error = function(e) {
                 warning(sprintf("load_transformations_from_manifest failed: %s",
                                 conditionMessage(e)))
               })
    }
  }

  per_row <- gather_per_row_issues(
    identifiers      = identifiers,
    mc_results       = mc_results,
    sl_results       = sl_results,
    hb_results       = hb_results,
    schema_results   = schema_results,
    crossref_results = crossref_results,
    ts_results       = ts_results,
    temp_results     = temp_results,
    geo_results      = geo_results,
    report           = report,
    norm_orig        = norm_orig,
    schema           = schema,
    canonicalise_special_flags = canonicalise_special_flags,
    cleaned_data     = cleaned_data
  )

  # Each for-review workbook (`<id>_for_review.xlsx`) has a "Flag glossary" tab
  # with only the codes that fired for its dataset. Here the unfiltered
  # glossary, with every known code, is written once per batch into
  # `output_dir`, the batch root (MDB_EXPORT in production), so there is one
  # reference to all flag codes next to the PASS, FAIL and REJECTED folders,
  # rather than inside the source tree.
  master_dir <- output_dir
  tryCatch(
    {
      master_path <- write_flag_glossary(master_dir)   # flag_codes = NULL -> all
      if (!is.na(master_path)) {
        # Rename the master so it's not confused with per-dataset files:
        # `FLAG_GLOSSARY_MASTER.xlsx` makes the "all flags, not filtered"
        # nature explicit. Fall back to the default name if the rename
        # fails (filesystem quirks, etc.).
        desired <- file.path(master_dir, "FLAG_GLOSSARY_MASTER.xlsx")
        if (grepl("\\.xlsx$", master_path) &&
            !identical(master_path, desired)) {
          if (file.exists(desired)) unlink(desired)
          if (file.rename(master_path, desired)) {
            master_path <- desired
          }
        }
      }
    },
    error = function(e) {
      warning(sprintf("Master glossary write failed: %s",
                      conditionMessage(e)))
    }
  )

  # Clean up the legacy batch-root glossary if it exists. This module
  # writes per-dataset glossaries only (plus the master above), so a
  # stale `output/reports/_FLAGS_GLOSSARY.xlsx` left over from an older
  # run is misleading - unlink quietly.
  for (legacy_name in c("_FLAGS_GLOSSARY.xlsx", "_FLAGS_GLOSSARY.tsv",
                         "_FLAGS_GLOSSARY.csv")) {
    legacy_path <- file.path(output_dir, legacy_name)
    if (file.exists(legacy_path)) unlink(legacy_path)
  }

  paths <- setNames(vector("list", length(identifiers)), identifiers)
  ntot  <- length(identifiers)
  t0    <- Sys.time()
  for (i in seq_along(identifiers)) {
    id <- identifiers[i]
    sheets <- norm_orig[[id]]
    if (is.null(sheets) || length(sheets) == 0L) {
      paths[[id]] <- NA_character_
      message(sprintf("  [for-review] %d/%d  %-30s SKIP (no data)",
                      i, ntot, id))
      next
    }
    v <- if (!is.null(verdicts) && id %in% names(verdicts))
           toupper(as.character(verdicts[[id]])) else "UNKNOWN"
    geo_r <- if (!is.null(geo_results) && id %in% names(geo_results))
               geo_results[[id]] else NULL
    tb <- if (!is.null(temp_bundles) && id %in% names(temp_bundles))
            temp_bundles[[id]] else NULL
    rb <- if (!is.null(regime_bundles) && id %in% names(regime_bundles))
            regime_bundles[[id]] else NULL
    # The copied pairs, one row each, for the "Identical measurements" tab.
    dpt <- if (!is.null(ts_results) && id %in% names(ts_results))
             ts_results[[id]]$dup_table else NULL
    # The date-cleaned sheets of this dataset (norm$data). The workbook uses
    # them for the flagged and copied-pair plots and for the date and time of
    # each finding in the Temperature findings tab. The checks ran on these
    # sheets, so `per_row$row` counts their rows, and the sheets as loaded can
    # still hold raw serial numbers in their date columns. NULL when there are
    # none; the sheets as loaded are then used.
    cs <- if (!is.null(cleaned_data) && id %in% names(cleaned_data))
            cleaned_data[[id]] else NULL
    # The advisories (automatic corrections) of this dataset, taken from its
    # error table, for the Summary rollup and the "Automatic corrections" sheet
    # of the review workbook. This is the same source as the advisory block in
    # Section 5 of the PDF. Like the PDF, the workbook is only written by a
    # build, hence after_build.
    adv_one <- if (!is.null(report) && id %in% names(report) &&
                   exists("build_error_table", mode = "function")) {
      et <- tryCatch(build_error_table(report[[id]], after_build = TRUE),
                     error = function(e) NULL)
      if (!is.null(et) && "Kind" %in% names(et) && nrow(et) > 0L)
        et[et$Kind == "advisory", , drop = FALSE] else NULL
    } else NULL
    t_one <- Sys.time()
    paths[[id]] <- tryCatch(
      export_annotated_one(id, sheets, per_row, output_dir,
                            verdict       = v,
                            geo_result    = geo_r,
                            temp_bundle   = tb,
                            regime_bundle = rb,
                            schema        = schema,
                            advisories    = adv_one,
                            cleaned_sheets = cs,
                            dup_table     = dpt),
      error = function(e) {
        warning(sprintf("export_annotated [%s]: %s",
                        id, conditionMessage(e)))
        NA_character_
      }
    )
  }
  paths
}


# =============================================================================
# WRITERS - openxlsx (styled) and writexl (plain fallback)
# =============================================================================

#' Layout of the styled for-review xlsx that .write_for_review_xlsx_styled(),
#' further down, writes with openxlsx (colour coding, freeze panes, header
#' style).
#'
#' Layout of the Summary sheet, from the top:
#'   Row 1            : verdict banner (PASS / FAIL / REJECTED, colour-coded)
#'   Row 2            : "About this file" note, saying that the workbook shows the file as it was sent, so that a submitter who opens it on its own knows what it is (pale grey, merged, wrapped; visible by default)
#'   Row 3            : "OVERVIEW" banner (bold, light-blue fill)
#'   Row 4            : overview line, e.g., "N findings across M sheets: X Critical, Y Major, Z Minor" (.review_overview_line)
#'   Row 5            : blank
#'   Row 6            : header of the findings table
#'   Rows 7..7+N-1    : the findings table, one row per (flag_code, sheet, column), coloured by severity
#'
#' With no findings, rows 4 and 5 hold only a "No findings to report" note in
#' place of the overview and the table, and nothing is frozen.
#'
#' After the table come these blocks, each followed by a blank row:
#'   - the automatic corrections, when there are any
#'   - the "Microclimate measurement checks" table, when the temperature checks ran
#'   - the "Location checks" table, when there is a geo_result
#'   - the "Sheets not exported" table, with one row per sheet, when a sheet was left out (e.g., a timeseries sheet or an empty optional sheet)
#'
#' When there are findings, rows 1 to 6 stay visible while scrolling (the freeze
#' is at row 7), so the verdict, the About note, the overview line and the
#' column headers are always in view.
#'
#' The sheets not exported have a block of their own, so that they do not read
#' as another finding to fix: they are notes on what the for-review file
#' deliberately does not contain.
#' @keywords internal
#' @noRd
# =============================================================================
# Helper: build the "Microclimate measurement checks" table for the Summary tab,
# a reference list of the measurement checks that shows, for each, whether it
# fired. For now it holds only the 4 temperature checks. A later
# measurement-level check (e.g., for humidity or soil moisture) would be added
# to this same table. The location checks have a table of their own, built by
# .build_geo_checks_df(). The other check families (schema, crossref,
# microclimate, sensor_length, habitat, etc.) are deliberately not listed. Their
# descriptions are in the flag glossary (the "Flag glossary" tab and
# FLAG_GLOSSARY_MASTER.xlsx), and listing them would only add noise to the
# Summary.
# @keywords internal
.build_checks_performed_df <- function(temperature_bundle = NULL) {
  # The Status column has three states:
  #   bundle is NULL       -> the temperature validator did not run: "TBD (temperature checks not run this session)"
  #   bundle present, 0    -> it ran and this check had no findings: "No findings"
  #   bundle present, >0   -> "Flagged - N of M row(s) = P%, across K sensor(s)" (for a flatline: "Flagged - N run(s) across K sensor(s)")
  #
  # The counts come from the uncapped summary (`bundle$summary`), not from
  # `bundle$per_row`, which is capped at .TEMP_PER_ROW_CAP and would undercount
  # when there are very many findings. `per_row` is still used for the example
  # values, because only the flagged rows carry the offending values; 3 examples
  # are enough, capped or not.
  temp_ran <- !is.null(temperature_bundle)
  tpr      <- if (temp_ran) temperature_bundle$per_row else NULL
  summ     <- if (temp_ran) temperature_bundle$summary else NULL
  n_scanned <- if (!is.null(summ)) summ$n_scanned else 0L

  # Fallback values, so that this helper also works when validate_temperature.R
  # is not loaded (e.g., when review_workbook.R is loaded on its own). They
  # duplicate the defaults; the authoritative constants are defined near the top
  # of validate_temperature.R.
  fl_len  <- if (exists(".TEMP_FLATLINE_RUN_LEN", inherits = TRUE))
               .TEMP_FLATLINE_RUN_LEN else 48L
  near_0  <- if (exists(".TEMP_FLATLINE_NEAR_ZERO_TOLERANCE_C", inherits = TRUE))
               .TEMP_FLATLINE_NEAR_ZERO_TOLERANCE_C else 2
  sp_d    <- if (exists(".TEMP_SPIKE_DELTA_C", inherits = TRUE))
               .TEMP_SPIKE_DELTA_C else 30

  # Local proportion formatter - mirrors .temp_fmt_pct() in
  # validate_temperature.R so the Summary block stays readable even if
  # that module wasn't sourced.
  fmt_pct <- function(num, denom) {
    if (is.null(denom) || is.na(denom) || denom <= 0L) return("n/a")
    pct <- 100 * num / denom
    if (pct >= 10)       sprintf("%.0f%%", pct)
    else if (pct >= 1)   sprintf("%.1f%%", pct)
    else if (pct >= 0.01) sprintf("%.2f%%", pct)
    else if (pct > 0)    "<0.01%"
    else                 "0%"
  }

  # Temperature: four rows with real content, including a count of 0 for one
  # that did not fire.
  .fill_temp_row <- function(fc, severity, desc, review) {
    by_flag <- if (!is.null(summ)) summ$by_flag[[fc]] else NULL
    # Row count semantics differ for flatline (runs, not rows). Everything
    # else is "rows affected".
    if (fc == "TEMP_FLATLINE_SUSPECTED") {
      n_rows    <- if (!is.null(by_flag)) by_flag$n_runs    else 0L
      n_sensors <- if (!is.null(by_flag)) by_flag$n_sensors else 0L
    } else {
      n_rows    <- if (!is.null(by_flag)) by_flag$n_rows    else 0L
      n_sensors <- if (!is.null(by_flag)) by_flag$n_sensors else 0L
    }
    hits <- if (!is.null(tpr) && nrow(tpr) > 0L)
              tpr[tpr$flag_code == fc, , drop = FALSE]
            else data.frame()
    example <- if (n_rows == 0L) "" else if (fc == "TEMP_FLATLINE_SUSPECTED") {
      longest <- if (!is.null(by_flag)) by_flag$longest_run else 0L
      sprintf("longest run: %d measurement(s)", longest)
    } else if (nrow(hits) > 0L) {
      uniq_vals <- utils::head(unique(hits$value), 3L)
      paste(formatC(uniq_vals, format = "g"), collapse = ", ")
    } else ""  # count > 0 but per_row was capped out - rare
    status <- if (!temp_ran)          "TBD (temperature checks not run this session)"
              else if (n_rows == 0L)  "No findings"
              else if (fc == "TEMP_FLATLINE_SUSPECTED")
                sprintf("Flagged - %d run(s) across %d sensor(s)",
                        n_rows, n_sensors)
              else
                sprintf("Flagged - %d of %d row(s) = %s, across %d sensor(s)",
                        n_rows, n_scanned, fmt_pct(n_rows, n_scanned),
                        n_sensors)
    data.frame(
      Flag        = fc,
      Severity    = severity,
      `What's checked`     = desc,
      Status      = status,
      Rows        = n_rows,
      Sensors     = n_sensors,
      Example     = example,
      `Manual review note` = review,
      stringsAsFactors = FALSE,
      check.names = FALSE
    )
  }

  # All four checks are listed here as MAJOR. That matches the glossary entries
  # in flags.R for TEMP_RANGE_UNUSUAL, TEMP_FAILURE_SENTINEL and
  # TEMP_FLATLINE_SUSPECTED, but TEMP_SPIKE_SUSPECTED is MINOR in flags.R. MAJOR
  # here means that the curator should look at the finding, not that it cannot
  # be recovered: the "Manual review note" column explains per check how to
  # judge it (e.g., a spike is advisory).
  temp_rows <- rbind(
    .fill_temp_row(
      "TEMP_RANGE_UNUSUAL", "MAJOR",
      paste("Values outside the per-sensor plausible range. Bounds",
            "depend on sensor type (air / surface / buried) and",
            "latitude (temperate / polar) - air-temperate is",
            "[-80, +60] \u00b0C, soil-buried-temperate is [-30, +50] \u00b0C,",
            "polar bands widen the lower bound. See the Allowed",
            "values tab and PDF Section 4 for per-sensor specifics."),
      paste("Confirm units are \u00b0C (not \u00b0F / K), decimal",
            "separator is '.', and no sentinel / placeholder values",
            "leaked into the data. Extreme but legitimate measurements",
            "(polar lows, sun-baked dark surfaces) are normal and",
            "no action is required - this finding is advisory.")),
    .fill_temp_row(
      "TEMP_FAILURE_SENTINEL", "MAJOR",
      "Known logger failure magic values (-9999, -999, -100, 9999, ...)",
      paste("Confirm these are sensor-failure placeholders (should be",
            "treated as missing data), not legitimate measurements that",
            "happen to land on a sentinel.")),
    .fill_temp_row(
      "TEMP_FLATLINE_SUSPECTED", "MAJOR",
      paste0("Air sensors only: >= ", fl_len,
              " consecutive identical measurements with |value| > ",
              near_0, " \u00b0C"),
      paste("Inspect for hardware failure or snow-buried deployment.",
            "Soil / surface / unknown-height sensors are excluded to",
            "avoid false positives on legitimate stable periods.")),
    .fill_temp_row(
      "TEMP_SPIKE_SUSPECTED", "MAJOR",
      paste0("|delta| > ", sp_d,
              " \u00b0C between adjacent measurements"),
      paste("Advisory only - spikes can be legitimate (direct sun",
            "on a dark surface, freeze/thaw events). Inspect in",
            "context of time-of-day + local weather."))
  )

  temp_rows
}


#' Build a "Location checks" reference table from a geo_result.
#'
#' Mirrors `.build_checks_performed_df()` for the five checks in
#' `validate_geo()`: one row per check, so that a curator or submitter sees at a
#' glance which checks passed, which found something, and at what severity. It
#' complements two other places. The per-site "Location review" tab is a
#' row-level audit of every site. The findings table on the Summary sheet is a
#' rollup per flag code, made from the records of `.geo_to_per_row()`.
#'
#' The Status column shows:
#'   * "Could not be run": this check's result or its `$status` is NULL, or `$status == "error"`. This happens when the whole set stopped with an error, or when this check's country outline did.
#'   * "No findings": `$status == "pass"`
#'   * "Flagged": `$status == "flag"`
#'   * "Not checked": `$status == "skip"`
#'
#' The Severity column is MAJOR for GEO_RANGE_VIOLATION, GEO_LATLON_SWAP and
#' GEO_COUNTRY_MISMATCH, and MINOR for GEO_SPATIAL_OUTLIER. For GEO_CRS_MISMATCH
#' it is the severity in `crs_plausibility$issues$mismatch$severity` (CRITICAL
#' or MAJOR, set in validate_geo.R), or MAJOR when that is missing. It is empty
#' for a check that did not fire. The findings table can differ for the range
#' check. There, `.geo_to_per_row()` makes every GEO_RANGE_VIOLATION record
#' Critical when any latitude is out of range or any coordinate is (0, 0), while
#' this table always shows MAJOR.
#'
#' `country_match` and `spatial_outliers` are read from
#' `geo_result$post_swap$...` whenever a swap was flagged. `geo_to_notes()` and
#' `.geo_to_per_row()` go through `.geo_effective()` instead, which uses the
#' post-swap result only for an impossible-as-submitted swap. So for an in-range
#' swap this table can disagree with the findings table.
#'
#' @param geo_result  validate_geo() output (or NULL).
#' @return Data frame with one row per check; NULL when geo_result is
#'         NULL (caller skips rendering entirely in that case).
#' @keywords internal
#' @noRd
.build_geo_checks_df <- function(geo_result = NULL) {
  if (is.null(geo_result) || length(geo_result) == 0L) return(NULL)

  make_row <- function(check, severity, status_text, n_sites, note) {
    data.frame(
      Check    = check,
      Status   = status_text,
      Severity = severity,
      `N sites affected` = as.integer(n_sites),
      Note     = note,
      stringsAsFactors = FALSE,
      check.names = FALSE
    )
  }
  # A check that stopped with an error (status "error", or no result at all
  # when the whole set stopped) was not run: say so, rather than giving it the
  # note of a check that found nothing.
  not_run <- function(result) is.null(result) || is.null(result$status) ||
    identical(result$status, "error")
  not_run_note <- "This check could not be run, so the sites have not been checked against it."
  fmt_status <- function(result) {
    if (not_run(result))                           "Could not be run"
    else if (identical(result$status, "pass"))     "No findings"
    else if (identical(result$status, "flag"))     "Flagged"
    else if (identical(result$status, "skip"))     "Not checked"
    else sprintf("Status: %s", result$status)
  }

  # 1. Coordinate range
  rng       <- geo_result$range
  rng_flag  <- !is.null(rng) && isTRUE(rng$status == "flag")
  rng_rows  <- if (rng_flag) {
    unique(c(rng$issues$out_of_range$lat_rows,
             rng$issues$out_of_range$lon_rows,
             rng$issues$zero_zero$rows))
  } else integer(0)
  rng_row <- make_row(
    "Coordinate range", if (rng_flag) "MAJOR" else "",
    fmt_status(rng), length(rng_rows),
    if (not_run(rng)) not_run_note else if (rng_flag) {
      "Lat outside [-90, 90], lon outside [-180, 180], or (0, 0) placeholder coordinates."
    } else {
      "All coordinates within valid WGS84 bounds."
    })

  # 2. Lat/lon swap (the rows of all groups in the result, each counted once)
  swap      <- geo_result$latlon_swap
  swap_flag <- !is.null(swap) && isTRUE(swap$status == "flag")
  swap_rows <- if (swap_flag) {
    unique(unlist(lapply(swap$issues, function(b) b$rows),
                   use.names = FALSE))
  } else integer(0)
  swap_row <- make_row(
    "Latitude / longitude orientation", if (swap_flag) "MAJOR" else "",
    fmt_status(swap), length(swap_rows),
    if (not_run(swap)) not_run_note else if (swap_flag) {
      "Swapping latitude and longitude produces a better fit against declared country polygons."
    } else {
      "No swap pattern detected."
    })

  # 3. CRS plausibility (severity-tiered: CRITICAL vs MAJOR)
  crs       <- geo_result$crs_plausibility
  crs_flag  <- !is.null(crs) && isTRUE(crs$status == "flag")
  crs_sev   <- if (crs_flag) {
    mm <- crs$issues$mismatch
    if (!is.null(mm$severity) && nzchar(mm$severity)) toupper(mm$severity)
    else "MAJOR"
  } else ""
  crs_row <- make_row(
    "Declared coordinate system (EPSG)", crs_sev, fmt_status(crs),
    if (crs_flag) 1L else 0L,
    if (not_run(crs)) not_run_note else if (crs_flag) {
      "Declared EPSG does not match the observed coordinate value range."
    } else {
      "Declared EPSG is consistent with the coordinate value range."
    })

  # 4. Country match (post-swap precedence)
  cm        <- if (!is.null(geo_result$post_swap$country_match)) {
                 geo_result$post_swap$country_match
               } else geo_result$country_match
  cm_flag   <- !is.null(cm) && isTRUE(cm$status == "flag")
  cm_rows   <- if (cm_flag) cm$outside_rows else integer(0)
  cm_note   <- if (not_run(cm)) not_run_note else if (cm_flag) {
    if (!is.null(cm$total_checked) && cm$total_checked > 0L) {
      sprintf("%d of %d site(s) fall inside a different country polygon than declared.",
              length(cm_rows), cm$total_checked)
    } else {
      sprintf("%d site(s) fall outside the declared country polygon.",
              length(cm_rows))
    }
  } else if (!is.null(cm_why <- .geo_country_not_checked(geo_result))) {
    # Compared nothing: not "all inside".
    paste0("Not checked: ", toupper(substr(cm_why, 1L, 1L)), substring(cm_why, 2L))
  } else {
    "All sites fall inside their declared country polygons."
  }
  cm_row <- make_row(
    "Country match", if (cm_flag) "MAJOR" else "",
    fmt_status(cm), length(cm_rows), cm_note)

  # 5. Spatial outliers (post-swap precedence)
  so        <- if (!is.null(geo_result$post_swap$spatial_outliers)) {
                 geo_result$post_swap$spatial_outliers
               } else geo_result$spatial_outliers
  so_flag   <- !is.null(so) && isTRUE(so$status == "flag")
  so_rows   <- if (so_flag) so$issues$outliers$rows else integer(0)
  so_row <- make_row(
    "Spatial consistency", if (so_flag) "MINOR" else "",
    fmt_status(so), length(so_rows),
    if (not_run(so)) not_run_note else if (so_flag) {
      sprintf("%d site(s) are unusually far from the spatial median of the submission.",
              length(so_rows))
    } else if (!is.null(so_why <- .geo_outlier_few_places(so))) {
      # Skipped for too few places: not "no sites are distant".
      so_why
    } else {
      "No sites are unusually distant from the spatial median."
    })

  # The Locations tab's names and order (.APP_GEO_CHECKS in app_server.R), so a
  # check carries one name wherever a submitter reads it.
  rbind(rng_row, crs_row, swap_row, cm_row, so_row)
}


#' Build a per-row geolocation-issue data.frame from a geo_result.
#'
#' Returns NULL when geo_result is absent / clean / lacks the fields
#' we need. Otherwise emits one row per METADATA site with:
#'   * META_ID, LATITUDE, LONGITUDE, EPSG, COUNTRY_CODE (declared)
#'   * DETECTED_COUNTRY (ISO-A2 from reverse-geocode, "(no polygon match)",
#'     or blank when sf/rnaturalearth unavailable)
#'   * COUNTRY_MATCH ("YES" / "NO" / "" when detection skipped)
#'   * LAT_OUT_OF_RANGE, LON_OUT_OF_RANGE ("YES" / "")
#'   * LATLON_SWAP_SUSPECTED ("YES" / "")
#'   * SPATIAL_OUTLIER_KM  (distance as text with one decimal when flagged, else "")
#'   * FINDING_SUMMARY     (concise human-readable "what's wrong")
#'   * SEVERITY            ("CRITICAL" / "MAJOR" / "MINOR" / "")
#' @keywords internal
#' @noRd
.build_geo_review_df <- function(geo_result, metadata_df) {
  if (is.null(geo_result) || is.null(metadata_df) ||
      !is.data.frame(metadata_df) || nrow(metadata_df) == 0L) return(NULL)

  # Locate the right columns in metadata_df (submitter casing varies).
  cols_norm <- toupper(gsub("[^A-Za-z0-9]+", "_", names(metadata_df)))
  pick <- function(target) {
    hit <- which(cols_norm == target)
    if (length(hit)) metadata_df[[hit[1L]]] else rep(NA, nrow(metadata_df))
  }
  meta_id <- pick("META_ID")
  lat     <- pick("LATITUDE")
  lon     <- pick("LONGITUDE")
  epsg    <- pick("EPSG")
  cc      <- pick("COUNTRY_CODE")

  n <- nrow(metadata_df)
  lat_oor  <- rep(FALSE, n); lon_oor  <- rep(FALSE, n)
  swap     <- rep(FALSE, n); cmismat  <- rep(FALSE, n)
  outlier  <- rep(NA_real_, n)
  detected <- rep(NA_character_, n)

  mark <- function(vec, rows) {
    if (is.null(rows) || !length(rows)) return(vec)
    idx <- as.integer(rows)
    idx <- idx[!is.na(idx) & idx >= 1L & idx <= length(vec)]
    vec[idx] <- TRUE
    vec
  }

  rng <- geo_result$range
  if (!is.null(rng) && !identical(rng$status, "pass")) {
    lat_oor <- mark(lat_oor, rng$issues$out_of_range$lat_rows)
    lon_oor <- mark(lon_oor, rng$issues$out_of_range$lon_rows)
    # zero_zero rows count as both lat and lon suspect
    zero_rows <- rng$issues$zero_zero$rows
    lat_oor <- mark(lat_oor, zero_rows)
    lon_oor <- mark(lon_oor, zero_rows)
  }

  swap_src <- geo_result$latlon_swap
  if (!is.null(swap_src) && !identical(swap_src$status, "pass") &&
      !is.null(swap_src$issues)) {
    for (nm in names(swap_src$issues)) {
      swap <- mark(swap, swap_src$issues[[nm]]$rows)
    }
  }

  # Country: use post_swap if available (validator's final call),
  # otherwise the pre-swap result.
  cm_src <- if (!is.null(geo_result$post_swap$country_match))
              geo_result$post_swap$country_match else
              geo_result$country_match
  if (!is.null(cm_src)) {
    cmismat <- mark(cmismat, cm_src$outside_rows)
    if (!is.null(cm_src$per_row_detected) &&
        length(cm_src$per_row_detected) > 0L) {
      for (key in names(cm_src$per_row_detected)) {
        r <- suppressWarnings(as.integer(key))
        if (!is.na(r) && r >= 1L && r <= n) {
          detected[r] <- cm_src$per_row_detected[[key]]
        }
      }
    }
  }

  so_src <- if (!is.null(geo_result$post_swap$spatial_outliers))
              geo_result$post_swap$spatial_outliers else
              geo_result$spatial_outliers
  if (!is.null(so_src) && !identical(so_src$status, "pass")) {
    oi <- so_src$issues$outliers
    if (!is.null(oi$rows) && !is.null(oi$distances_km)) {
      for (j in seq_along(oi$rows)) {
        r <- oi$rows[j]
        if (r >= 1L && r <= n) outlier[r] <- oi$distances_km[j]
      }
    }
  }

  has_any <- lat_oor | lon_oor | swap | cmismat | !is.na(outlier)
  if (!any(has_any)) return(NULL)   # clean dataset - don't emit the sheet

  issue_summary <- character(n)
  for (i in seq_len(n)) {
    parts <- character(0)
    if (lat_oor[i])          parts <- c(parts, "latitude out of range")
    if (lon_oor[i])          parts <- c(parts, "longitude out of range")
    if (swap[i])             parts <- c(parts, "lat/lon swap suspected")
    if (cmismat[i])          parts <- c(parts, "outside declared country")
    if (!is.na(outlier[i]))  parts <- c(parts,
                                         sprintf("spatial outlier (%.1f km)",
                                                 outlier[i]))
    issue_summary[i] <- paste(parts, collapse = "; ")
  }

  # The severity of each row is the worst one that applies:
  #   CRITICAL : a coordinate outside the valid range, or a (0, 0) coordinate
  #   MAJOR    : lat/lon swap or country mismatch (can be recovered; the curator decides)
  #   MINOR    : spatial outlier only (advisory; it may be correct)
  # Later assignments overwrite earlier ones, so a row with several findings
  # gets the worst severity. Range findings are graded differently elsewhere.
  # The per-check table on the Summary always shows MAJOR. The function
  # .geo_to_per_row() makes all range records of the dataset Critical when any
  # latitude is out of range or any coordinate is (0, 0), and Major otherwise.
  severity <- character(n)
  severity[!is.na(outlier)]    <- "MINOR"
  severity[swap | cmismat]     <- "MAJOR"
  severity[lat_oor | lon_oor]  <- "CRITICAL"

  yesmark <- function(b) ifelse(b, "YES", "")

  data.frame(
    META_ID               = as.character(meta_id),
    LATITUDE              = as.character(lat),
    LONGITUDE             = as.character(lon),
    EPSG                  = as.character(epsg),
    COUNTRY_CODE          = as.character(cc),
    DETECTED_COUNTRY      = ifelse(is.na(detected), "", detected),
    COUNTRY_MATCH         = ifelse(is.na(detected), "",
                                    ifelse(cmismat, "NO", "YES")),
    LAT_OUT_OF_RANGE      = yesmark(lat_oor),
    LON_OUT_OF_RANGE      = yesmark(lon_oor),
    LATLON_SWAP_SUSPECTED = yesmark(swap),
    SPATIAL_OUTLIER_KM    = ifelse(is.na(outlier), "",
                                    sprintf("%.1f", outlier)),
    FINDING_SUMMARY       = issue_summary,
    SEVERITY              = severity,
    stringsAsFactors = FALSE
  )
}


#' Write a geolocation review sheet into `wb`. Nothing is written when the
#' review table is empty (geo_result absent, clean, or metadata_df unavailable).
#' CRITICAL rows are tinted pale red, MAJOR rows pale orange and MINOR rows pale
#' yellow. This palette is the sheet's own and differs from the Summary findings
#' table's (.SEVERITY_FILL), where Minor is pale blue-grey.
#' @keywords internal
#' @noRd
.write_geo_review_sheet <- function(wb, geo_result, metadata_df, header_style) {
  review_df <- .build_geo_review_df(geo_result, metadata_df)
  if (is.null(review_df) || nrow(review_df) == 0L) return(invisible())

  sheet <- "Location review"
  openxlsx::addWorksheet(wb, sheet)

  # ---- Advisories header ------------------------------------------------
  # Without this, the tab would put the curator straight into the per-site table
  # with no explanation, and the curator would have to look up the reasons and
  # the fixes in Section 7 of the PDF ("Location checks"). The same advisories
  # are written above the table here, from the same function the PDF uses,
  # geo_to_notes(). The per-site table below is unchanged. Nothing is written
  # when geo_to_notes() gives no text (a clean dataset) or is not loaded (smoke
  # fixtures that load review_workbook.R on its own).
  notes <- if (exists("geo_to_notes", mode = "function")) {
              tryCatch(geo_to_notes(geo_result),
                        error = function(e) character(0))
            } else character(0)

  table_start_row <- 1L
  if (length(notes) > 0L) {
    # Header banner
    advisory_header_style <- openxlsx::createStyle(
      textDecoration = "bold", fontSize = 11,
      fontColour = "#7A3D00", fgFill = "#FFF4E0",
      border = "TopBottom", borderStyle = "thin"
    )
    advisory_body_style <- openxlsx::createStyle(
      fontSize = 10, fontColour = "#333333",
      wrapText = TRUE, valign = "top"
    )
    advisory_section_style <- openxlsx::createStyle(
      textDecoration = "bold", fontSize = 10,
      fontColour = "#1F2937", fgFill = "#F3F4F6"
    )

    n_cols <- 13L   # width matches review_df below
    .wb_write_data(wb, sheet,
                         "Location checks",
                         startRow = 1L, startCol = 1L)
    openxlsx::addStyle(wb, sheet, style = advisory_header_style,
                       rows = 1L, cols = seq_len(n_cols),
                       gridExpand = TRUE, stack = TRUE)
    openxlsx::mergeCells(wb, sheet, rows = 1L, cols = seq_len(n_cols))
    openxlsx::setRowHeights(wb, sheet, rows = 1L, heights = 22)

    # geo_to_notes() gives lines meant for the PDF's markdown renderer, so each
    # line is handled by its kind:
    #   * `== TITLE ==`          -> a bold section band (merged cells)
    #   * `| a | b | c |` rows   -> a real Excel table with one cell per column, not merged
    #   * `| :--- | ---: |` row  -> the table separator, dropped because Excel needs no alignment hints
    #   * `- bullet text`        -> a body row with a bullet in front
    #   * anything else          -> a plain body row
    # The markers of inline markdown (**bold**, *italic*) are removed, because
    # openxlsx cannot format part of a cell. Without this parsing, the markdown
    # table syntax of a country-match advisory would show up as raw text in an
    # Excel cell.
    .strip_md_inline <- function(x) {
      x <- gsub("\\*\\*(.+?)\\*\\*", "\\1", x)   # bold
      x <- gsub("(?<!\\*)\\*(?!\\*)(.+?)(?<!\\*)\\*(?!\\*)",
                 "\\1", x, perl = TRUE)           # italic
      x <- gsub("`(.+?)`", "\\1", x)              # inline code
      x
    }
    .parse_md_table_row <- function(ln) {
      # Trim leading/trailing pipes, split on |, trim each cell.
      ln <- trimws(ln)
      ln <- sub("^\\|", "", ln)
      ln <- sub("\\|$", "", ln)
      cells <- trimws(unlist(strsplit(ln, "\\|", fixed = FALSE)))
      vapply(cells, .strip_md_inline, character(1), USE.NAMES = FALSE)
    }
    .is_md_table_row <- function(ln) {
      ln <- trimws(ln)
      grepl("^\\|.+\\|$", ln)
    }
    .is_md_table_sep <- function(ln) {
      # Separator row looks like | --- | :--- | ---: | etc.
      grepl("^\\s*\\|?[\\s:\\-]+\\|[\\s:\\-]+(\\|[\\s:\\-]+)*\\|?\\s*$",
            ln, perl = TRUE)
    }
    # geo_to_notes() wraps long paragraphs at about 70 characters, which suits
    # the PDF but would turn every fragment into its own row in the xlsx. So
    # consecutive plain-text lines are joined back into one paragraph. A new
    # paragraph starts at:
    #   * a blank line
    #   * a section, table or bullet line (handled separately below)
    #   * a line that starts with a capitalised label and a colon, with more text after it on the same line, e.g., "Why: ..." or "Action: ..."
    # A label alone on its line does not start a new paragraph.
    .is_label_start <- function(ln) {
      grepl("^\\s*[A-Z][A-Za-z][A-Za-z ]*:\\s+\\S", ln)
    }
    .is_paragraph_special <- function(ln) {
      if (!nzchar(trimws(ln))) return(TRUE)
      if (grepl("^\\s*==\\s.+\\s==\\s*$", ln)) return(TRUE)
      if (.is_md_table_row(ln)) return(TRUE)
      if (grepl("^\\s*-\\s+", ln)) return(TRUE)
      FALSE
    }
    .collapse_wrapped_paragraphs <- function(lines) {
      out <- character(0)
      buf <- character(0)
      flush <- function() {
        if (length(buf) > 0L) {
          out <<- c(out, paste(trimws(buf), collapse = " "))
          buf <<- character(0)
        }
      }
      for (ln in lines) {
        if (.is_paragraph_special(ln)) {
          flush(); out <- c(out, ln); next
        }
        if (.is_label_start(ln) && length(buf) > 0L) flush()
        buf <- c(buf, ln)
      }
      flush()
      out
    }
    notes <- .collapse_wrapped_paragraphs(notes)

    table_header_style <- openxlsx::createStyle(
      textDecoration = "bold", fontSize = 10,
      fontColour = "#1F2937", fgFill = "#E8E8E8",
      border = "bottom", borderStyle = "thin", borderColour = "#888888",
      halign = "left", valign = "center"
    )
    table_cell_style <- openxlsx::createStyle(
      fontSize = 10, fontColour = "#333333",
      halign = "left", valign = "center"
    )

    cur <- 2L
    is_section_ln <- grepl("^\\s*==\\s.+\\s==\\s*$", notes)
    i <- 1L
    while (i <= length(notes)) {
      ln <- notes[i]
      if (!nzchar(trimws(ln))) { i <- i + 1L; next }

      # --- Section header ----------------------------------------------
      if (is_section_ln[i]) {
        title <- sub("^\\s*==\\s*(.+?)\\s*==\\s*$", "\\1", ln)
        title <- paste0(toupper(substring(tolower(title), 1, 1)),
                         substring(tolower(title), 2))
        .wb_write_data(wb, sheet, title,
                             startRow = cur, startCol = 1L)
        openxlsx::addStyle(wb, sheet, style = advisory_section_style,
                           rows = cur, cols = seq_len(n_cols),
                           gridExpand = TRUE, stack = TRUE)
        openxlsx::mergeCells(wb, sheet,
                             rows = cur, cols = seq_len(n_cols))
        openxlsx::setRowHeights(wb, sheet, rows = cur, heights = 18)
        cur <- cur + 1L
        i <- i + 1L
        next
      }

      # --- Markdown table (contiguous run of `| ... |` lines) ---------
      if (.is_md_table_row(ln)) {
        # Collect all consecutive table rows
        j <- i
        while (j <= length(notes) && .is_md_table_row(notes[j])) j <- j + 1L
        rows_raw <- notes[i:(j - 1L)]
        # First row is the header; second is the alignment separator;
        # the rest are body rows. Drop the separator if present.
        rows_keep <- rows_raw[!vapply(rows_raw, .is_md_table_sep,
                                        logical(1))]
        parsed <- lapply(rows_keep, .parse_md_table_row)
        n_table_cols <- max(vapply(parsed, length, integer(1)))
        # Pad shorter rows so the column count is uniform.
        parsed <- lapply(parsed, function(r) {
          if (length(r) < n_table_cols) c(r, rep("", n_table_cols - length(r)))
          else r
        })
        # Write header
        hdr <- parsed[[1L]]
        for (k in seq_along(hdr)) {
          .wb_write_data(wb, sheet, hdr[k],
                               startRow = cur, startCol = k)
        }
        openxlsx::addStyle(wb, sheet, style = table_header_style,
                           rows = cur, cols = seq_len(n_table_cols),
                           gridExpand = TRUE, stack = TRUE)
        openxlsx::setRowHeights(wb, sheet, rows = cur, heights = 18)
        cur <- cur + 1L
        # Write body rows
        for (br in parsed[-1L]) {
          for (k in seq_along(br)) {
            .wb_write_data(wb, sheet, br[k],
                                 startRow = cur, startCol = k)
          }
          openxlsx::addStyle(wb, sheet, style = table_cell_style,
                             rows = cur, cols = seq_len(n_table_cols),
                             gridExpand = TRUE, stack = TRUE)
          openxlsx::setRowHeights(wb, sheet, rows = cur, heights = 18)
          cur <- cur + 1L
        }
        # One blank spacer row after the table for visual breathing.
        cur <- cur + 1L
        i <- j
        next
      }

      # Row height for a wrapped paragraph in the merged advisory cell.
      # Excel wraps on the visible merged width; our 13-column merge is
      # very wide, so ~130 chars/line is a conservative estimate. 16 pt
      # per line. Floor at 22 pt so single-line paragraphs aren't squat.
      .wrap_height <- function(text) {
        max(22L, ceiling(nchar(text) / 130) * 16L)
      }

      # --- Bullet line ------------------------------------------------
      if (grepl("^\\s*-\\s+", ln)) {
        body <- .strip_md_inline(trimws(sub("^\\s*-\\s+", "", ln)))
        cell <- paste0("\u2022  ", body)
        .wb_write_data(wb, sheet, cell,
                             startRow = cur, startCol = 1L)
        openxlsx::addStyle(wb, sheet, style = advisory_body_style,
                           rows = cur, cols = seq_len(n_cols),
                           gridExpand = TRUE, stack = TRUE)
        openxlsx::mergeCells(wb, sheet,
                             rows = cur, cols = seq_len(n_cols))
        openxlsx::setRowHeights(wb, sheet, rows = cur,
                                  heights = .wrap_height(cell))
        cur <- cur + 1L
        i <- i + 1L
        next
      }

      # --- Plain paragraph line ---------------------------------------
      body <- .strip_md_inline(trimws(ln))
      .wb_write_data(wb, sheet, body,
                           startRow = cur, startCol = 1L)
      openxlsx::addStyle(wb, sheet, style = advisory_body_style,
                         rows = cur, cols = seq_len(n_cols),
                         gridExpand = TRUE, stack = TRUE)
      openxlsx::mergeCells(wb, sheet,
                           rows = cur, cols = seq_len(n_cols))
      openxlsx::setRowHeights(wb, sheet, rows = cur,
                                heights = .wrap_height(body))
      cur <- cur + 1L
      i <- i + 1L
    }
    # One blank row between the advisories block and the per-site table.
    table_start_row <- cur + 1L
  }

  .wb_write_data(wb, sheet, review_df,
                       startRow = table_start_row,
                       headerStyle = header_style)

  # Severity tinting - a light palette of this sheet's own, close to but not the
  # same as the Summary tab's .SEVERITY_FILL.
  # Row indexing adjusted for the optional advisories header above the table
  # (table_start_row may be > 1 when advisories are present).
  sev_fill <- c(
    CRITICAL = "#F8CBAD",   # pale red/orange (CRITICAL palette)
    MAJOR    = "#FCE4D6",   # pale orange
    MINOR    = "#FFF2CC"    # pale yellow
  )
  for (i in seq_len(nrow(review_df))) {
    sev <- review_df$SEVERITY[i]
    if (!(sev %in% names(sev_fill))) next
    st <- openxlsx::createStyle(fgFill = sev_fill[[sev]])
    openxlsx::addStyle(wb, sheet, style = st,
                       rows = table_start_row + i,
                       cols = seq_len(ncol(review_df)),
                       gridExpand = TRUE, stack = TRUE)
  }

  # Column widths, in the order of the table's columns (the summary column is
  # the widest).
  openxlsx::setColWidths(wb, sheet, cols = seq_len(ncol(review_df)),
                         widths = c(14, 12, 12, 8, 12, 14, 10, 10, 10, 14, 14, 50, 10))
  # Freeze BELOW the per-site table header (header is at table_start_row).
  openxlsx::freezePane(wb, sheet,
                       firstActiveRow = table_start_row + 1L)
  invisible()
}


.write_for_review_xlsx_styled <- function(path, summary_df, augmented_sheets,
                                            skipped_ts_names    = character(0),
                                            skipped_clean_names = character(0),
                                            skipped_empty_names = character(0),
                                            transformations_df  = NULL,
                                            advisories_df       = NULL,
                                            temperature_bundle  = NULL,
                                            regime_bundle       = NULL,
                                            col_level_map       = list(),
                                            verdict             = "UNKNOWN",
                                            geo_result          = NULL,
                                            metadata_df         = NULL,
                                            fired_codes         = character(0),
                                            pr_one              = NULL,
                                            schema              = NULL,
                                            dataset_sheets      = NULL,
                                            cleaned_sheets      = NULL,
                                            dup_table           = NULL) {
  wb <- openxlsx::createWorkbook()

  # Verdict banner styling - Excel-safe colours keyed to PASS/FAIL/REJECTED.
  # Kept inline (not a constant) because openxlsx styles don't survive
  # the workbook boundary and recreation at every call is cheap.
  .verdict_style <- function(v) {
    bg <- switch(toupper(v),
                  PASS     = "#C6EFCE",   # light green
                  FAIL     = "#FFC7CE",   # light red
                  REJECTED = "#FFD8A8",   # light amber
                                          # default (UNKNOWN): neutral grey
                  "#E0E0E0")
    fg <- switch(toupper(v),
                  PASS = "#006100", FAIL = "#9C0006",
                  REJECTED = "#7A3D00", "#333333")
    openxlsx::createStyle(
      textDecoration = "bold", fontSize = 14,
      fgFill = bg, fontColour = fg,
      halign = "center", valign = "center",
      border = "TopBottom", borderStyle = "medium"
    )
  }
  .verdict_text <- function(v) {
    # The banner is only "Verdict: <verdict>", which is cleaner than adding a
    # clause such as "ready for BEXIS intake" or "curator review required". How
    # the curator team handles the upload is already described in the PDF's
    # "What to do next" box.
    switch(toupper(v),
            PASS     = "Verdict: PASS",
            FAIL     = "Verdict: FAIL",
            REJECTED = "Verdict: REJECTED",
            sprintf("Verdict: %s", v))
  }
  header_style <- .make_review_header_style()
  notes_header_style <- openxlsx::createStyle(
    textDecoration = "bold",
    fontSize       = 11,
    fgFill         = "#E8E8E8"
  )
  overview_banner_style <- openxlsx::createStyle(
    textDecoration = "bold",
    fontSize       = 12,
    fgFill         = "#DDE8F5",   # soft blue - distinct from severity fills
    border         = "TopBottom",
    borderStyle    = "medium"
  )
  vitals_style <- openxlsx::createStyle(
    fontSize = 11,
    fgFill   = "#F4F8FC"
  )

  # ---- Summary sheet ------------------------------------------------------
  openxlsx::addWorksheet(wb, "Summary")
  # Summary tab layout:
  #   Row 1: verdict banner (colour-coded PASS/FAIL/REJECTED)
  #   Row 2: "About this file" note for the submitter, making very clear that the workbook shows the data before canonicalisation, as it was sent
  #   Row 3: OVERVIEW heading
  #   Row 4: overview line (finding counts)
  #   Row 5: blank spacer
  #   Row 6+: findings table
  # The verdict banner gives the curator a quick PASS or FAIL read. The About
  # note tells anyone (submitter or curator) who opens the workbook on its own
  # what it contains, before they read the PDF or the README.
  next_row <- 1L      # tracks next free row for trailing blocks
  summary_cols <- max(ncol(summary_df), 10L)

  # Row 1: verdict banner (always rendered, even on clean datasets).
  .wb_write_data(wb, "Summary", .verdict_text(verdict),
                       startRow = 1L, startCol = 1L)
  openxlsx::addStyle(wb, "Summary", style = .verdict_style(verdict),
                     rows = 1L, cols = seq_len(summary_cols),
                     gridExpand = TRUE, stack = TRUE)
  openxlsx::mergeCells(wb, "Summary", rows = 1L, cols = seq_len(summary_cols))
  openxlsx::setRowHeights(wb, "Summary", rows = 1L, heights = 26)

  # Row 2: the "About this file" note. The row is merged, wrapped and tall, so
  # that a submitter who opens the workbook on its own sees at once what it
  # contains and where the log of repairs is. It contains their own data, before
  # any repair; the log is in Section 5 of the PDF and in the transformations
  # CSV. The background is pale grey to set it apart from the data.
  #
  # Where the log is depends on who built the workbook. The app's download has
  # no transformations CSV, so a workbook built there names only Section 5. This
  # depends on .mdb_submitter_app, which the app's worker sets. A batch run
  # writes the CSV to the data/ folder next to this workbook and names it after
  # the dataset's own id. This prevents the note from printing a literal
  # "<id>-transformations.csv".
  wb_id <- sub("_for_review[.]xlsx$", "", basename(path))
  # The end of the "About this file" note says what the submitter should do with
  # the workbook. A file that passed has nothing to correct, but its findings
  # are still worth a look, so the note asks the submitter to check whether any
  # of them are of concern. A file that did not pass is to be corrected and
  # uploaded again. Choosing the ending by verdict prevents a file that passed
  # from being told to "correct your file and upload it again."
  about_use <- if (isTRUE(toupper(verdict) == "PASS"))
    "and check whether any of them are of concern."
  else "then correct your file and upload it again."
  # A sentence about the row numbers in the Summary, added only when the table
  # gives any. They are the row numbers of the tabs in this workbook
  # (.summary_sample_rows). These differ from those of the submitted file when
  # rows above them were removed or the column names were not in the first row.
  about_rows <- if (any(grepl("[0-9]", summary_df[["Sample rows"]] %||% character(0))))
    paste("The numbers under Sample rows are those of the tabs in this workbook, as",
          "Excel shows them on the left, and can differ from your own file's. ")
  else ""
  about_note <- paste0(
    "About this file: this review workbook shows your file as you ",
    "sent it - only the submission template's own instruction and example rows have ",
    "been removed. ", about_rows, "Any repairs to the data ",
    "(standardising values, encoding fixes, blank-value cleanup, ",
    "date rebuilding, etc.) are logged separately in the PDF report ",
    "(Section 5: Transformations applied)",
    if (.mdb_submitter_app()) ". "
    else sprintf(" and in data/%s-transformations.csv. ", wb_id),
    "Use it to see where each finding is, ", about_use
  )
  about_style <- openxlsx::createStyle(
    fgFill = "#F2F2F2", fontColour = "#333333",
    fontSize = 10, halign = "left", valign = "center",
    wrapText = TRUE, border = "TopBottom", borderColour = "#BBBBBB"
  )
  .wb_write_data(wb, "Summary", about_note,
                       startRow = 2L, startCol = 1L)
  openxlsx::addStyle(wb, "Summary", style = about_style,
                     rows = 2L, cols = seq_len(summary_cols),
                     gridExpand = TRUE, stack = TRUE)
  openxlsx::mergeCells(wb, "Summary", rows = 2L, cols = seq_len(summary_cols))
  openxlsx::setRowHeights(wb, "Summary", rows = 2L, heights = 60)

  if (nrow(summary_df) == 0L) {
    # Clean dataset - verdict banner + single cell with the good news.
    .wb_write_data(wb, "Summary",
                         data.frame(Note = "No findings to report - every row passes all checks."),
                         startRow = 4L,
                         headerStyle = header_style)
    next_row <- 6L
  } else {
    # The OVERVIEW heading goes in row 3, the overview line in row 4, and row 5
    # stays blank. The overview line counts the findings in the table below by
    # severity, and counts the automatic corrections apart, as many as the
    # corrections block below lists. See .review_overview_line(). How many rows
    # a finding touches is in its own "Rows affected" cell.
    vitals <- .review_overview_line(
      summary_df,
      n_corrections = if (is.null(advisories_df)) 0L else nrow(advisories_df))

    .wb_write_data(wb, "Summary", "OVERVIEW",
                         startRow = 3L, startCol = 1L)
    openxlsx::addStyle(wb, "Summary", style = overview_banner_style,
                       rows = 3L, cols = seq_len(ncol(summary_df)),
                       gridExpand = TRUE, stack = TRUE)
    .wb_write_data(wb, "Summary", vitals,
                         startRow = 4L, startCol = 1L)
    openxlsx::addStyle(wb, "Summary", style = vitals_style,
                       rows = 4L, cols = seq_len(ncol(summary_df)),
                       gridExpand = TRUE, stack = TRUE)
    # Merge banner + vitals cells across all columns for readability.
    openxlsx::mergeCells(wb, "Summary", rows = 3L, cols = seq_len(ncol(summary_df)))
    openxlsx::mergeCells(wb, "Summary", rows = 4L, cols = seq_len(ncol(summary_df)))

    # Flag table starts at row 6 (row 5 is blank spacing).
    table_start <- 6L
    .wb_write_data(wb, "Summary", .review_display(summary_df),
                         startRow = table_start,
                         headerStyle = header_style)
    for (i in seq_len(nrow(summary_df))) {
      bucket <- .severity_bucket(summary_df$Severity[i])
      if (is.na(bucket)) next
      sty <- openxlsx::createStyle(fgFill = .SEVERITY_FILL[[bucket]])
      openxlsx::addStyle(wb, "Summary", style = sty,
                         rows = table_start + i, cols = seq_len(ncol(summary_df)),
                         gridExpand = TRUE, stack = TRUE)
    }
    # A Description or Suggested action over several lines (a finding's list of
    # identifiers, one advice line per kind found) shows its line breaks only in
    # a wrapped cell. Its row reads from the top. Cells of one line are left as
    # they were.
    multi <- vapply(summary_df, function(v) is.character(v) & grepl("\n", v, fixed = TRUE),
                    logical(nrow(summary_df)))
    multi <- matrix(multi, nrow = nrow(summary_df))
    for (i in which(rowSums(multi) > 0L)) {
      openxlsx::addStyle(wb, "Summary", style = openxlsx::createStyle(valign = "top"),
                         rows = table_start + i, cols = seq_len(ncol(summary_df)),
                         gridExpand = TRUE, stack = TRUE)
      openxlsx::addStyle(wb, "Summary", style = openxlsx::createStyle(wrapText = TRUE),
                         rows = table_start + i, cols = which(multi[i, ]),
                         gridExpand = TRUE, stack = TRUE)
    }
    # Column widths are set by column name, so that a column added to
    # .build_summary_df cannot shift the widths of the others. This prevents,
    # e.g., adding Kind from giving Description the width of Sheet (20) and
    # Suggested action no width of its own. A column not listed gets 20. The
    # checks block below widens columns 3, 4 and 8.
    sum_widths <- c(`Flag code` = 30, Code = 30, Severity = 10, Kind = 14, Source = 22,
                    Description = 50, Sheet = 20, Column = 22, `Example value` = 26,
                    `Rows affected` = 12, `Sample rows` = 28, `Suggested action` = 50)
    w <- unname(sum_widths[names(summary_df)])
    w[is.na(w)] <- 20
    openxlsx::setColWidths(wb, "Summary",
                           cols = seq_len(ncol(summary_df)),
                           widths = w)
    # Freeze the panes below the table header (row 6), so that rows 1 to 6
    # (banner, About note, OVERVIEW heading, overview line, blank row and table
    # header) stay visible while scrolling.
    openxlsx::freezePane(wb, "Summary", firstActiveRow = table_start + 1L)
    next_row <- table_start + nrow(summary_df) + 2L   # last data row + blank spacer
  }

  # ---- Automatic corrections block (advisories rollup) -------------------
  # Changes the pipeline applied by itself (e.g., linking an owner, collapsing
  # duplicate rows, recovering dates). They are not problems to fix; the curator
  # only checks that they look sensible. The "Automatic corrections" sheet has
  # the full text; this is the short overview, where the "what changed" text is
  # cut short.
  if (!is.null(advisories_df) && nrow(advisories_df) > 0L) {
    .wb_write_data(wb, "Summary",
      sprintf(paste0("Automatic corrections (%d) - ",
                     "please verify. Full text on the 'Automatic corrections' sheet."),
              nrow(advisories_df)),
      startRow = next_row, startCol = 1L)
    openxlsx::addStyle(wb, "Summary", style = notes_header_style,
                       rows = next_row, cols = 1L, stack = TRUE)
    next_row <- next_row + 1L
    adv_sum <- advisories_df
    wc <- adv_sum[["What changed and what to do"]]
    adv_sum[["What changed and what to do"]] <-
      ifelse(!is.na(wc) & nchar(wc) > 140L, paste0(substr(wc, 1L, 137L), "..."), wc)
    adv_start <- next_row
    .wb_write_data(wb, "Summary", .review_display(adv_sum),
                        startRow = adv_start, headerStyle = header_style)
    for (i in seq_len(nrow(adv_sum))) {
      bucket <- .severity_bucket(adv_sum$Severity[i])
      if (is.na(bucket)) next
      openxlsx::addStyle(wb, "Summary",
        style = openxlsx::createStyle(fgFill = .SEVERITY_FILL[[bucket]]),
        rows = adv_start + i, cols = seq_len(ncol(adv_sum)),
        gridExpand = TRUE, stack = TRUE)
    }
    next_row <- next_row + nrow(adv_sum) + 2L
  }

  # ---- Microclimate measurement checks block (below the flags rollup) --
  # A reference table of the 4 temperature-value checks the pipeline runs. It is
  # only written when validate_temperature ran: if the module was not sourced,
  # no temperature_bundle is passed and the block is skipped entirely, rather
  # than showing TBD placeholders.
  if (!is.null(temperature_bundle)) {
    checks_df <- .build_checks_performed_df(temperature_bundle)
    .wb_write_data(wb, "Summary",
                         "Microclimate measurement checks - all findings require manual review",
                         startRow = next_row, startCol = 1L)
    openxlsx::addStyle(wb, "Summary", style = notes_header_style,
                       rows = next_row, cols = 1L, stack = TRUE)
    next_row <- next_row + 1L
    checks_start <- next_row
    .wb_write_data(wb, "Summary", .review_display(checks_df),
                         startRow = checks_start,
                         headerStyle = header_style)
    # Colour the Flag cell of each check row: the pale orange of MAJOR in the
    # findings table when the check fired, neutral grey when it did not.
    major_fill   <- .SEVERITY_FILL[["MAJOR"]] %||% "#FCE4D6"
    neutral_fill <- "#F5F5F5"
    for (i in seq_len(nrow(checks_df))) {
      fired <- isTRUE(!is.na(checks_df$Rows[i]) && checks_df$Rows[i] > 0L)
      fill  <- if (fired) major_fill else neutral_fill
      sty <- openxlsx::createStyle(fgFill = fill)
      openxlsx::addStyle(wb, "Summary", style = sty,
                         rows = checks_start + i,
                         cols = 1L,
                         gridExpand = TRUE, stack = TRUE)
    }
    # Widen "What's checked" + "Status" + "Manual review note" columns.
    openxlsx::setColWidths(wb, "Summary",
                           cols = c(3L, 4L, 8L),
                           widths = c(58, 40, 60))
    next_row <- checks_start + nrow(checks_df) + 2L    # +1 header +1 blank
  }

  # ---- Geolocation checks block -----------------------------------------
  # A Summary rollup of the location checks, next to:
  #   (a) the findings table above (detail per flag code, with sample rows)
  #   (b) the "Location review" tab (an audit of every site)
  # It answers at a glance whether every location check passed, which ones
  # fired, at what severity and for how many sites, without opening the Location
  # review tab. It is only written when geo_result is present.
  if (!is.null(geo_result)) {
    geo_checks_df <- .build_geo_checks_df(geo_result)
    if (!is.null(geo_checks_df) && nrow(geo_checks_df) > 0L) {
      .wb_write_data(wb, "Summary",
                           "Location checks - per-check rollup (see the \"Location review\" tab for per-site detail)",
                           startRow = next_row, startCol = 1L)
      openxlsx::addStyle(wb, "Summary", style = notes_header_style,
                         rows = next_row, cols = 1L, stack = TRUE)
      next_row <- next_row + 1L
      geo_start <- next_row
      .wb_write_data(wb, "Summary", geo_checks_df,
                           startRow = geo_start,
                           headerStyle = header_style)
      # Row fill by severity - same palette as the main flag table so
      # colours read consistently across Summary-tab blocks. Empty
      # severity (check passed) gets a neutral grey.
      for (i in seq_len(nrow(geo_checks_df))) {
        bucket <- .severity_bucket(geo_checks_df$Severity[i])
        fill <- if (is.na(bucket)) "#F5F5F5" else .SEVERITY_FILL[[bucket]]
        sty  <- openxlsx::createStyle(fgFill = fill)
        openxlsx::addStyle(wb, "Summary", style = sty,
                           rows = geo_start + i,
                           cols = seq_len(ncol(geo_checks_df)),
                           gridExpand = TRUE, stack = TRUE)
      }
      # There is deliberately no setColWidths() here. openxlsx column widths
      # apply to the whole sheet and the last call wins. Sizing the five
      # location columns, e.g., with c(22, 22, 10, 14, 80), would undo the
      # widening of columns 3 and 4 by the microclimate block, from 58 and 40
      # back down to 10 and 14. The microclimate "What's checked" and "Status"
      # cells would then be squashed into unreadable stubs. The widths already
      # set by the main flag summary and the microclimate block fit the location
      # table well enough: some cells are a little too wide, column 5 ("Note")
      # wraps, and nothing is hidden.
      next_row <- geo_start + nrow(geo_checks_df) + 2L
    }
  }

  # ---- Skipped-sheets notes block (standalone, below the flags table) ----
  # One table with a Reason column lists three kinds of sheets together: an
  # empty optional sheet with no data, which is left out; a TIMESERIES sheet
  # that is too large for Excel; and a clean sheet with no flags or
  # transformations recorded. The curator and the submitter see in one place
  # which sheets exist in the submission but are not in this file.
  ts_reason    <- "TIMESERIES-shaped sheet - skipped from this review workbook due to Excel's row-limit and write performance; the full data are exported to CSV separately (see the per-dataset CSV bundle). Its findings appear in section 4 of the PDF report (Check findings), with a per-column breakdown of counts and sample values, and in the Transformations tab below (for any rewrites such as Excel-date-formatted cell recovery or year pivots)."
  clean_reason <- "Clean sheet - it has no findings, and no transformations were applied to it, so it carries no review notes. Original cells unchanged from your submission."
  empty_reason <- "Empty - the sheet holds no data, so we left it out. It is optional, so nothing is missing."
  skipped_rows <- list()
  if (length(skipped_empty_names) > 0L) {
    skipped_rows[[length(skipped_rows) + 1L]] <- data.frame(
      Sheet  = skipped_empty_names,
      Reason = rep(empty_reason, length(skipped_empty_names)),
      stringsAsFactors = FALSE
    )
  }
  if (length(skipped_ts_names) > 0L) {
    skipped_rows[[length(skipped_rows) + 1L]] <- data.frame(
      Sheet  = skipped_ts_names,
      Reason = rep(ts_reason, length(skipped_ts_names)),
      stringsAsFactors = FALSE
    )
  }
  if (length(skipped_clean_names) > 0L) {
    skipped_rows[[length(skipped_rows) + 1L]] <- data.frame(
      Sheet  = skipped_clean_names,
      Reason = rep(clean_reason, length(skipped_clean_names)),
      stringsAsFactors = FALSE
    )
  }
  if (length(skipped_rows) > 0L) {
    .wb_write_data(wb, "Summary",
                         "Sheets not exported (for information, nothing to fix)",
                         startRow = next_row, startCol = 1L)
    openxlsx::addStyle(wb, "Summary", style = notes_header_style,
                       rows = next_row, cols = 1L, stack = TRUE)
    skipped_df <- do.call(rbind, skipped_rows)
    .wb_write_data(wb, "Summary", skipped_df,
                         startRow = next_row + 1L,
                         headerStyle = header_style)
  }

  # ---- Glossary tab ------------------------------------------------------
  # Only the codes that fired for this dataset are listed, so the submitter and
  # the curator see only the entries that apply to the submission. The glossary
  # is a tab of this workbook rather than a separate file, which is less
  # confusing. The batch-level master glossary with all known codes is still
  # written separately, by write_flag_glossary(), which the batch wrapper in
  # this file calls.
  #
  # The canonical glossary lists dual-tier codes as "CRITICAL/MAJOR" and colours
  # the row for the worst case. In this workbook that would not match the
  # Summary tab: e.g., the Summary says TS_DATE_USABILITY fired as MAJOR
  # (orange), but its Glossary row would read "CRITICAL/MAJOR" and be pink. So
  # the severity text and the row colour are overwritten with the tier that
  # actually fired for each code, taken from summary_df (the Summary table,
  # which holds the highest severity per group). The master glossary keeps the
  # dual-tier text, because it lists all known codes, not those of one dataset.
  if (length(fired_codes) > 0L) {
    gl_df <- .build_glossary_for_codes(fired_codes)
    if (!is.null(gl_df)) {
      # A general line given per severity is the one for the tier it fired at,
      # one row per text with its own tiers as severity, so those rows are
      # left out of the one-tier-per-code override below.
      gl_df <- .glossary_descriptions_fired(gl_df, summary_df[["Flag code"]],
                                            summary_df$Severity)
      fsm <- if (nrow(summary_df) > 0L) {
        first_idx <- !duplicated(summary_df[["Flag code"]])
        setNames(summary_df$Severity[first_idx],
                 summary_df[["Flag code"]][first_idx])
      } else character(0)
      fsm <- fsm[!names(fsm) %in% .glossary_per_severity_codes()]
      .add_glossary_sheet(wb, gl_df,
                          sheet_name         = "Glossary",
                          header_style       = header_style,
                          fired_severity_map = fsm)
    }
  }

  # ---- Allowed values tab -----------------------------------------------
  # Companion to the SCHEMA_LEVELS_VIOLATION findings. When a column has more
  # than 6 allowed values, the finding shows only the first 3, followed by "(N
  # total; see Allowed values tab)", so the Summary stays compact. This tab has
  # the full list of allowed values for each (sheet, column) that fired, so the
  # curator has the reference inside the same workbook. The tab is not written
  # when no such finding fired or no schema was passed to this function.
  if (!is.null(pr_one) && !is.null(schema)) {
    av_df <- .build_allowed_values_df(pr_one, schema)
    if (!is.null(av_df) && nrow(av_df) > 0L) {
      openxlsx::addWorksheet(wb, "Allowed values")
      .wb_write_data(wb, "Allowed values", av_df,
                           headerStyle = header_style)
      # Column widths: sheet 22, column 28, submitted 38, allowed 80
      # (full lists can run long; wrap on display).
      openxlsx::setColWidths(wb, "Allowed values",
                             cols = seq_len(ncol(av_df)),
                             widths = c(22, 28, 38, 80))
      # Wrap the long Allowed-values cells so the full list is visible
      # on row-height auto-resize (Excel default behaviour with wrap).
      wrap_style <- openxlsx::createStyle(wrapText = TRUE,
                                            valign  = "top")
      openxlsx::addStyle(wb, "Allowed values", style = wrap_style,
                         rows = seq.int(2L, 1L + nrow(av_df)),
                         cols = c(3L, 4L),
                         gridExpand = TRUE, stack = TRUE)
      openxlsx::freezePane(wb, "Allowed values", firstActiveRow = 2L)
    }
  }

  # ---- Identical measurements tab ----------------------------------------
  # Two rows, one for each sensor, for every pair of sensors of the
  # TS_DUPLICATE_SERIES finding (copied series) and for every timeframe of the
  # TS_DUPLICATE_TIMEFRAME finding (copied timeframe), with the pair's number on
  # both rows. Each row gives how many measurements the sensor has, how many of
  # them have the same value as the other sensor's, what share of its
  # measurements that is, and the day and time of the first and last of them,
  # together with the Finding labels and the times. This lets the copied
  # measurements be found in the file, while a sensor's own measurements at
  # other times are kept.
  if (is.data.frame(dup_table) && nrow(dup_table) > 0L) {
    tab <- "Identical measurements"
    openxlsx::addWorksheet(wb, tab)
    # The first two sentences say that a pair with several timeframes takes two
    # rows for each timeframe, numbered in the Timeframe column, and that the
    # Finding column states the check's own threshold.
    .wb_write_data(wb, tab, paste(
      "Each pair of sensors with identical measurements takes two rows, one for each sensor,",
      "with the same pair number; a pair with several timeframes takes two rows for each,",
      "numbered in the Timeframe column. The Finding column says which kind it is: the same",
      paste0("value at ", .DUP_PC, " or more of the times both sensors have a measurement"),
      "(TS_DUPLICATE_SERIES), or the same value for part of the time only, with different",
      "values at other shared times (TS_DUPLICATE_TIMEFRAME). For each sensor: how many",
      "measurements it has, how many of them have the same value as the other sensor's (for a",
      "timeframe, those in the timeframe), what share of its measurements that is (100% when",
      "all of them do), and the day and time of the first and last of them."),
      startRow = 1L, startCol = 1L)
    openxlsx::mergeCells(wb, tab, rows = 1L, cols = seq_len(ncol(dup_table)))
    openxlsx::addStyle(wb, tab, style = openxlsx::createStyle(wrapText = TRUE, valign = "top"),
                       rows = 1L, cols = 1L, stack = TRUE)
    openxlsx::setRowHeights(wb, tab, rows = 1L, heights = 64)
    .wb_write_data(wb, tab, dup_table, startRow = 3L, headerStyle = header_style)
    # The Finding labels are long sentences: wrapped, in a column of their own width.
    openxlsx::addStyle(wb, tab, style = openxlsx::createStyle(wrapText = TRUE, valign = "top"),
                       rows = seq_len(nrow(dup_table)) + 3L, cols = 2L, stack = TRUE)
    openxlsx::setColWidths(wb, tab, cols = seq_len(ncol(dup_table)),
                           widths = c(7, 44, 12, 34, 34, 15, 17, 17, 18, 18))
    openxlsx::freezePane(wb, tab, firstActiveRow = 4L)
  }

  # ---- Date findings tab -------------------------------------------------
  # Table companion to the TS_DATE_USABILITY, TS_YEAR_UNUSUAL and
  # DATE_ORDER_INVALID findings. For each of these flags that fired, it shows up
  # to 50 offending rows of the first timeseries sheet with the submitted date
  # values (YEAR, MONTH and DAY for TS_DATE_USABILITY, YEAR alone for
  # TS_YEAR_UNUSUAL, the assembled Date for DATE_ORDER_INVALID), plus what was
  # expected and why the rows were flagged. This lets the curator see what the
  # wrong data looks like, whereas the finding itself only says how many rows
  # were affected. It is skipped silently when none of these flags fired or no
  # sample rows could be derived.
  if (!is.null(pr_one) && !is.null(dataset_sheets)) {
    sections <- .build_date_issue_samples(pr_one, dataset_sheets)
    if (!is.null(sections) && length(sections) > 0L) {
      openxlsx::addWorksheet(wb, "Date findings")
      cur_row <- 1L

      heading_style <- openxlsx::createStyle(
        textDecoration = "bold", fontSize = 12,
        fgFill = "#DDE8F5",                 # match overview banner
        border = "TopBottom", borderStyle = "medium"
      )
      label_style <- openxlsx::createStyle(
        textDecoration = "bold", fontSize = 10,
        valign = "top"
      )
      body_style <- openxlsx::createStyle(
        fontSize = 10, wrapText = TRUE, valign = "top"
      )
      footer_style <- openxlsx::createStyle(
        textDecoration = "italic",
        fontSize = 9, fontColour = "#666666"
      )

      for (sec in sections) {
        # Section banner - code · sheet
        .wb_write_data(wb, "Date findings",
                             sprintf("%s  \u00b7  %s",
                                     sec$code, sec$sheet),
                             startRow = cur_row, startCol = 1L)
        openxlsx::addStyle(wb, "Date findings",
                           style = heading_style,
                           rows = cur_row, cols = 1L:6L,
                           gridExpand = TRUE, stack = TRUE)
        openxlsx::mergeCells(wb, "Date findings",
                             rows = cur_row, cols = 1L:6L)
        openxlsx::setRowHeights(wb, "Date findings",
                                 rows = cur_row, heights = 22)
        cur_row <- cur_row + 1L

        # The Expected and Why rows: the label goes in column 1 and the text in
        # columns 2 to 6. The Why label reads "Why we flagged it:", not "Why
        # this fired:".
        for (pair in list(c("Expected:", sec$expected),
                          c("Why we flagged it:", sec$why))) {
          .wb_write_data(wb, "Date findings", pair[1],
                               startRow = cur_row, startCol = 1L)
          .wb_write_data(wb, "Date findings", pair[2],
                               startRow = cur_row, startCol = 2L)
          openxlsx::addStyle(wb, "Date findings",
                             style = label_style,
                             rows = cur_row, cols = 1L, stack = TRUE)
          openxlsx::addStyle(wb, "Date findings",
                             style = body_style,
                             rows = cur_row, cols = 2L:6L,
                             gridExpand = TRUE, stack = TRUE)
          openxlsx::mergeCells(wb, "Date findings",
                               rows = cur_row, cols = 2L:6L)
          openxlsx::setRowHeights(wb, "Date findings",
                                   rows = cur_row, heights = 32)
          cur_row <- cur_row + 1L
        }

        # Footer above the table when truncated.
        shown <- nrow(sec$table)
        total <- sec$total
        if (total > shown) {
          .wb_write_data(wb, "Date findings",
                               sprintf("Showing first %d of %d flagged rows.",
                                       shown, total),
                               startRow = cur_row, startCol = 1L)
        } else {
          .wb_write_data(wb, "Date findings",
                               sprintf("Showing all %d flagged rows.", total),
                               startRow = cur_row, startCol = 1L)
        }
        openxlsx::addStyle(wb, "Date findings",
                           style = footer_style,
                           rows = cur_row, cols = 1L:6L,
                           gridExpand = TRUE, stack = TRUE)
        openxlsx::mergeCells(wb, "Date findings",
                             rows = cur_row, cols = 1L:6L)
        cur_row <- cur_row + 1L

        # Sample table.
        .wb_write_data(wb, "Date findings", sec$table,
                             startRow = cur_row,
                             headerStyle = header_style)
        cur_row <- cur_row + nrow(sec$table) + 2L  # +1 header, +1 spacer
      }

      # Widths fit the TS_DATE_USABILITY table: RDI 28, Sheet row 10, Y/M/D 10
      # each, Why 60. In the four-column TS_YEAR_UNUSUAL and DATE_ORDER_INVALID
      # tables, Why falls in column 4, which is 10 wide.
      openxlsx::setColWidths(wb, "Date findings",
                             cols = 1L:6L,
                             widths = c(28, 10, 10, 10, 10, 60))
    }
  }

  # ---- Timeseries findings tab -------------------------------------------
  # Visual companion to the Temperature findings tab. It has one plot per (RDI,
  # sensor column) pair that fired a temperature flag, with the flagged
  # measurements as coloured points on the line and any amplitude regime shift
  # of the sensor as a dashed vertical line. A curator sees where a series
  # flatlines or spikes instead of scanning row numbers.
  #
  # When the temperature checks ran and found nothing, the tab is still written,
  # with a notice that every sensor passed the four checks, because a tab with a
  # notice is more reassuring than no tab. When there are findings but no plot
  # could be drawn, the tab says so. Without temperature_bundle (the checks did
  # not run), there is no tab.
  if (!is.null(temperature_bundle) && !is.null(dataset_sheets)) {
    # The plots are also saved on disk, in <ds_dir>/figures/review-ts/, in two
    # subfolders:
    #   static/   the PNG files (full resolution for zooming in another viewer,
    #             each a single file that can be shared)
    #   dynamic/  the plotly HTML widget and its lib/ folder, only when the
    #             option mebr.review_ts_widgets is TRUE (see
    #             .review_ts_widgets()); nobody was given these files, so by
    #             default ggplotly() is not run and the folder is not created
    # The PNGs are also embedded in the workbook, so it stays self-contained;
    # the files on disk are an extra.
    review_root <- file.path(dirname(path), "figures", "review-ts")
    plot_persist_dir <- file.path(review_root, "static")
    html_persist_dir <- file.path(review_root, "dynamic")
    widgets_on <- .review_ts_widgets()
    dir.create(plot_persist_dir, recursive = TRUE, showWarnings = FALSE)
    if (widgets_on) dir.create(html_persist_dir, recursive = TRUE, showWarnings = FALSE)
    if (!dir.exists(plot_persist_dir)) {
      # Fall back to tempdir if the persist location can't be created
      # (very rare - permission issue). Plot still gets embedded.
      plot_persist_dir <- tempfile("b5a_plots_")
      dir.create(plot_persist_dir, recursive = TRUE, showWarnings = FALSE)
      on.exit(unlink(plot_persist_dir, recursive = TRUE), add = TRUE)
    } else {
      # Remove the PNG files of earlier runs. A sensor that fired flags last
      # time but not this time would otherwise leave a PNG in the folder that
      # matches no plot in the plots tab of this workbook.
      stale <- list.files(plot_persist_dir, pattern = "\\.png$",
                           full.names = TRUE)
      if (length(stale) > 0L) unlink(stale)
    }
    # Same cleanup for the HTML side. lib/ is regenerated by
    # htmltools::save_html so wiping the existing one prevents stale
    # plotly.js versions accumulating across runs. With the widgets off the
    # folder of an earlier run goes with it.
    if (dir.exists(html_persist_dir)) {
      if (widgets_on) {
        stale_html <- list.files(html_persist_dir, full.names = TRUE,
                                   include.dirs = TRUE)
        if (length(stale_html) > 0L) unlink(stale_html, recursive = TRUE)
      } else unlink(html_persist_dir, recursive = TRUE)
    }

    plots <- .build_flagged_ts_plots(temperature_bundle, dataset_sheets,
                                       plot_persist_dir,
                                       regime_shifts = regime_bundle$shifts,
                                       cleaned_sheets = cleaned_sheets,
                                       keep_plot = widgets_on)
    # Findings the plots would have shown. Without a plot they are still
    # findings: the glossary sends the reader to this tab to see them, so it
    # must not then say every sensor passed.
    has_ts_findings <-
      (!is.null(temperature_bundle$per_row) && NROW(temperature_bundle$per_row) > 0L) ||
      (is.data.frame(regime_bundle$shifts) && nrow(regime_bundle$shifts) > 0L)
    if ((is.null(plots) || length(plots) == 0L) && has_ts_findings) {
      openxlsx::addWorksheet(wb, "Timeseries findings")
      .wb_write_data(wb, "Timeseries findings",
                           "The plots could not be drawn",
                           startRow = 1L, startCol = 1L)
      openxlsx::addStyle(wb, "Timeseries findings",
                         style = openxlsx::createStyle(
                           textDecoration = "bold", fontSize = 12,
                           fontColour = "#7A3D00", fgFill = "#FFF4E0",
                           border = "TopBottom", borderStyle = "medium",
                           halign = "left", valign = "center"),
                         rows = 1L, cols = 1L:8L, gridExpand = TRUE, stack = TRUE)
      openxlsx::mergeCells(wb, "Timeseries findings", rows = 1L, cols = 1L:8L)
      openxlsx::setRowHeights(wb, "Timeseries findings", rows = 1L, heights = 26)
      .wb_write_data(wb, "Timeseries findings",
                           paste("This dataset has timeseries findings, but the",
                                 "plots of the sensors they are about could not",
                                 "be drawn. The Temperature findings tab lists",
                                 "each one, with the date and the value."),
                           startRow = 2L, startCol = 1L)
      openxlsx::addStyle(wb, "Timeseries findings",
                         style = openxlsx::createStyle(fontSize = 10,
                           fontColour = "#333333", wrapText = TRUE, valign = "top"),
                         rows = 2L, cols = 1L:8L, gridExpand = TRUE, stack = TRUE)
      openxlsx::mergeCells(wb, "Timeseries findings", rows = 2L, cols = 1L:8L)
      openxlsx::setRowHeights(wb, "Timeseries findings", rows = 2L, heights = 45)
      openxlsx::setColWidths(wb, "Timeseries findings", cols = 1L:8L, widths = 14)
    } else if (is.null(plots) || length(plots) == 0L) {
      # No flagged plots to render - emit a short reassurance tab so the
      # curator sees evidence the checks ran and found nothing rather
      # than wondering whether the tab silently failed.
      openxlsx::addWorksheet(wb, "Timeseries findings")
      reassure_style <- openxlsx::createStyle(
        textDecoration = "bold", fontSize = 12,
        fontColour = "#006100", fgFill = "#E6F4EA",
        border = "TopBottom", borderStyle = "medium",
        halign = "left", valign = "center"
      )
      body_style <- openxlsx::createStyle(
        fontSize = 10, fontColour = "#333333",
        wrapText = TRUE, valign = "top"
      )
      .wb_write_data(wb, "Timeseries findings",
                           "No temperature findings",
                           startRow = 1L, startCol = 1L)
      openxlsx::addStyle(wb, "Timeseries findings",
                         style = reassure_style,
                         rows = 1L, cols = 1L:8L,
                         gridExpand = TRUE, stack = TRUE)
      openxlsx::mergeCells(wb, "Timeseries findings",
                           rows = 1L, cols = 1L:8L)
      openxlsx::setRowHeights(wb, "Timeseries findings",
                               rows = 1L, heights = 26)
      .wb_write_data(wb, "Timeseries findings",
                           paste0("Every sensor passed the four ",
                                  "temperature checks (TEMP_RANGE_UNUSUAL, ",
                                  "TEMP_FAILURE_SENTINEL, ",
                                  "TEMP_FLATLINE_SUSPECTED, ",
                                  "TEMP_SPIKE_SUSPECTED). Plots are only ",
                                  "rendered for sensors with at least one ",
                                  "finding, so this tab stays empty when ",
                                  "the dataset is clean."),
                           startRow = 2L, startCol = 1L)
      openxlsx::addStyle(wb, "Timeseries findings",
                         style = body_style,
                         rows = 2L, cols = 1L:8L,
                         gridExpand = TRUE, stack = TRUE)
      openxlsx::mergeCells(wb, "Timeseries findings",
                           rows = 2L, cols = 1L:8L)
      openxlsx::setRowHeights(wb, "Timeseries findings",
                               rows = 2L, heights = 60)
      openxlsx::setColWidths(wb, "Timeseries findings",
                             cols = 1L:8L, widths = 14)
    } else {
      openxlsx::addWorksheet(wb, "Timeseries findings")
      cur <- 1L
      title_style <- openxlsx::createStyle(
        textDecoration = "bold", fontSize = 11,
        fgFill = "#DDE8F5",
        border = "TopBottom", borderStyle = "medium"
      )
      cap_note_style <- openxlsx::createStyle(
        textDecoration = "italic", fontSize = 9,
        fontColour = "#7A3D00", fgFill = "#FFF4E0"
      )

      # Up-top notice when we capped the plot count.
      if (isTRUE(attr(plots, "capped"))) {
        .wb_write_data(wb, "Timeseries findings",
                             sprintf("Showing first %d offending sensors. The Temperature findings tab carries the full per-row list.",
                                     .TEMP_FLAG_PLOT_CAP_PER_DATASET),
                             startRow = cur, startCol = 1L)
        openxlsx::addStyle(wb, "Timeseries findings",
                           style = cap_note_style,
                           rows = cur, cols = 1L:8L,
                           gridExpand = TRUE, stack = TRUE)
        openxlsx::mergeCells(wb, "Timeseries findings",
                             rows = cur, cols = 1L:8L)
        openxlsx::setRowHeights(wb, "Timeseries findings",
                                 rows = cur, heights = 22)
        cur <- cur + 2L
      }

      # ---- Marker-legend preamble ----------------------------------------
      # The same marker legend as at the top of the dynamic HTML widget, so that
      # a curator who only opens the workbook knows what each colour and symbol
      # means. The PNG alone does not explain the dashed magenta line and the
      # dates. The legend has a heading row and then one row per marker, with
      # the flag code in its colour in column A and a plain description merged
      # across columns B to H. The colours come from .TEMP_FLAG_COLORS, so the
      # legend follows a change of the palette. The regime shift marker uses the
      # magenta literal that is already written out in .render_flagged_ts_plot
      # for its geom_segment.
      legend_header_style <- openxlsx::createStyle(
        textDecoration = "bold", fontSize = 11,
        fontColour = "#1F2937", fgFill = "#F3F4F6",
        border = "TopBottom", borderStyle = "thin"
      )
      legend_desc_style <- openxlsx::createStyle(
        fontSize = 10, fontColour = "#333333",
        wrapText = TRUE, valign = "center"
      )
      # The shapes named in the descriptions below match .TEMP_FLAG_SHAPES. Each
      # flag type has its own shape, so a row that fires two flag types (e.g.,
      # TEMP_RANGE_UNUSUAL and TEMP_SPIKE_SUSPECTED at the same datetime and
      # value) shows both shapes at that point instead of one covering the
      # other.
      legend_entries <- list(
        list(code  = "TEMP_RANGE_UNUSUAL",
             color = .TEMP_FLAG_COLORS[["TEMP_RANGE_UNUSUAL"]],
             desc  = "Circle dot - value outside the per-sensor plausible range (band depends on sensor placement; see the Glossary tab)."),
        list(code  = "TEMP_FAILURE_SENTINEL",
             color = .TEMP_FLAG_COLORS[["TEMP_FAILURE_SENTINEL"]],
             desc  = "Diamond dot - known logger failure-sentinel value (-9999, -100, ...)."),
        list(code  = "TEMP_FLATLINE_SUSPECTED",
             color = .TEMP_FLAG_COLORS[["TEMP_FLATLINE_SUSPECTED"]],
             desc  = "Square dot at the run start + a translucent shaded span across the run + a vertical line at the same x."),
        list(code  = "TEMP_SPIKE_SUSPECTED",
             color = .TEMP_FLAG_COLORS[["TEMP_SPIKE_SUSPECTED"]],
             desc  = "Triangle dot - abrupt jump > 30 \u00b0C between adjacent measurements."),
        list(code  = "TS_REGIME_CHANGE_AMPLITUDE",
             color = "#A21CAF",
             desc  = "Dashed magenta vertical line + boxed date label - sustained shift in daily oscillation amplitude (sensor relocation, snow-cover transition, calibration change, ...). The date is the algorithm's best-estimate windowed midpoint, hence the leading '~'.")
      )
      .wb_write_data(wb, "Timeseries findings",
                           "Marker legend",
                           startRow = cur, startCol = 1L)
      openxlsx::addStyle(wb, "Timeseries findings",
                         style = legend_header_style,
                         rows = cur, cols = 1L:8L,
                         gridExpand = TRUE, stack = TRUE)
      openxlsx::mergeCells(wb, "Timeseries findings",
                           rows = cur, cols = 1L:8L)
      openxlsx::setRowHeights(wb, "Timeseries findings",
                               rows = cur, heights = 20)
      cur <- cur + 1L
      for (entry in legend_entries) {
        .wb_write_data(wb, "Timeseries findings", entry$code,
                             startRow = cur, startCol = 1L)
        # Per-entry coloured + bold style for the flag-code cell so
        # the marker swatch + name reads as one unit.
        code_style <- openxlsx::createStyle(
          textDecoration = "bold", fontSize = 10,
          fontColour = entry$color, valign = "center"
        )
        openxlsx::addStyle(wb, "Timeseries findings",
                           style = code_style,
                           rows = cur, cols = 1L,
                           gridExpand = TRUE, stack = TRUE)
        .wb_write_data(wb, "Timeseries findings", entry$desc,
                             startRow = cur, startCol = 2L)
        openxlsx::addStyle(wb, "Timeseries findings",
                           style = legend_desc_style,
                           rows = cur, cols = 2L:8L,
                           gridExpand = TRUE, stack = TRUE)
        openxlsx::mergeCells(wb, "Timeseries findings",
                             rows = cur, cols = 2L:8L)
        openxlsx::setRowHeights(wb, "Timeseries findings",
                                 rows = cur, heights = 28)
        cur <- cur + 1L
      }
      cur <- cur + 1L  # blank spacer row before first plot heading

      for (info in plots) {
        # Heading row - RDI · sensor · flag tally.
        title <- sprintf("%s  \u00b7  %s%s",
                          info$rdi, info$sensor_col,
                          if (nzchar(info$summary))
                            paste0("  \u00b7  ", info$summary)
                          else "")
        .wb_write_data(wb, "Timeseries findings", title,
                             startRow = cur, startCol = 1L)
        openxlsx::addStyle(wb, "Timeseries findings",
                           style = title_style,
                           rows = cur, cols = 1L:8L,
                           gridExpand = TRUE, stack = TRUE)
        openxlsx::mergeCells(wb, "Timeseries findings",
                             rows = cur, cols = 1L:8L)
        openxlsx::setRowHeights(wb, "Timeseries findings",
                                 rows = cur, heights = 22)
        cur <- cur + 1L

        # Embed the PNG at the width, height and dpi it was drawn with, so the
        # image is not scaled in the workbook (no loss from scaling down). The
        # dpi depends on the time span of the series: 350 for under 90 days, 400
        # for under a year and 450 for longer, so that the larger images are
        # easier to zoom in on for dense daily cycles.
        plot_w_in  <- info$width_in  %||% 9
        plot_h_in  <- info$height_in %||% 3
        plot_dpi   <- info$dpi       %||% 350
        openxlsx::insertImage(wb, "Timeseries findings", info$path,
                              startRow = cur, startCol = 1L,
                              width  = plot_w_in,
                              height = plot_h_in,
                              units  = "in",
                              dpi    = plot_dpi)
        # Image height ~3" at default row height ~15 px → ~16 rows; +3
        # for spacing before the next heading.
        cur <- cur + 19L
      }

      openxlsx::setColWidths(wb, "Timeseries findings",
                             cols = 1L:8L, widths = 14)

      # ---- Interactive HTML widget ---------------------------------------
      # The same plots as in the workbook tab, converted with plotly::ggplotly()
      # into one stacked HTML page per dataset:
      # <ds_dir>/figures/review-ts/dynamic/<id>_review-ts.html. A curator can
      # hover to read values, drag to zoom and double-click to reset, which
      # suits dense daily cycles better than the static PNGs. This needs the
      # plotly and htmltools packages and is skipped without a message when
      # either is missing. It is also skipped unless mebr.review_ts_widgets is
      # TRUE, because neither the app nor a download gave these pages to anyone
      # and they cost the build 0.3 to 5.7 s.
      if (widgets_on &&
          requireNamespace("plotly",   quietly = TRUE) &&
          requireNamespace("htmltools", quietly = TRUE)) {
        identifier_from_path <- sub("_for_review\\.xlsx$", "",
                                      basename(path))
        widgets <- list()
        for (info in plots) {
          if (is.null(info$ggplot)) next
          # The argument tooltip = "text" tells ggplotly to take the hover
          # labels only from the `text` aesthetic of the layers. So the data
          # line shows "<datetime> · <value> °C", flagged points show
          # "<flag_code> · <datetime> · <value>", flatline start segments show
          # "Flatline run start: <date>" and regime segments show "Regime shift:
          # ~<date>". This is more robust than changing the labels afterwards in
          # plotly_build()$x$data.
          ggplotly_err <- NULL
          # Skip the interactive conversion for very long series: ggplotly()
          # errors on them anyway and its native V8 allocations can crash the
          # worker at exit. The full-resolution PNG is embedded instead (below).
          n_pts <- tryCatch(nrow(info$ggplot$data), error = function(e) NA_integer_)
          w <- if (!is.na(n_pts) && n_pts > .TEMP_TS_WIDGET_MAX_POINTS) {
            ggplotly_err <- sprintf("series too long for an interactive view (%s points)",
                                    format(n_pts, big.mark = ","))
            NULL
          } else tryCatch(
            .muffle_text_aes_warning(plotly::ggplotly(info$ggplot,
                                                  tooltip      = "text",
                                                  dynamicTicks = TRUE)),
            error = function(e) {
              ggplotly_err <<- conditionMessage(e)
              warning(sprintf("[B5a HTML] ggplotly failed for %s/%s: %s - falling back to inline PNG",
                              info$rdi, info$sensor_col, ggplotly_err))
              NULL
            }
          )
          # Set the marker symbol of each trace. ggplotly translates the shape
          # aesthetic (`scale_shape_manual`) for the legend but silently drops
          # it on the plotted points. So every geom_point trace is drawn as a
          # circle, even though the legend shows the right symbols. The code
          # therefore walks the built trace list and sets marker.symbol from the
          # trace's `name`. ggplotly sets that name to the value of the colour
          # or shape mapping, which is the flag code. marker.symbol is a
          # standard plotly setting, so it keeps working when plotly is updated.
          if (!is.null(w)) {
            w <- tryCatch({
              built <- plotly::plotly_build(w)
              # Map our ggplot shape numbers to plotly's marker symbol
              # names. Keep in sync with .TEMP_FLAG_SHAPES.
              flag_to_symbol <- c(
                TEMP_RANGE_UNUSUAL      = "circle",
                TEMP_FAILURE_SENTINEL   = "diamond",
                TEMP_FLATLINE_SUSPECTED = "square",
                TEMP_SPIKE_SUSPECTED    = "triangle-up"
              )
              for (k in seq_along(built$x$data)) {
                tr <- built$x$data[[k]]
                # Only touch traces that draw markers (mode is "markers" or
                # "markers+lines"); the line and segment traces have no markers
                # and are left alone.
                mode_ok <- !is.null(tr$mode) &&
                            grepl("markers", tr$mode, fixed = TRUE)
                if (!mode_ok) next
                nm <- if (!is.null(tr$name)) as.character(tr$name)[1L]
                       else NA_character_
                sym <- flag_to_symbol[nm]
                if (!is.na(sym)) {
                  if (is.null(built$x$data[[k]]$marker)) {
                    built$x$data[[k]]$marker <- list()
                  }
                  built$x$data[[k]]$marker$symbol <- unname(sym)
                }
              }
              built
            }, error = function(e) {
              warning(sprintf("[B5a HTML] marker-symbol patch failed for %s/%s: %s",
                              info$rdi, info$sensor_col,
                              conditionMessage(e)))
              w
            })
          }
          # When no interactive widget could be made for a sensor, the static
          # PNG is embedded in the page as base64 instead. This happens when
          # ggplotly failed (e.g., with a "subscript out of bounds" error inside
          # plotly) or the series was too long, and only when the PNG exists and
          # the base64enc package is installed. Without this, that sensor would
          # silently be missing from the page, between two sensors that are
          # shown. A short note under the picture says why it is not
          # interactive.
          if (is.null(w) && !is.null(info$path) &&
                file.exists(info$path) &&
                requireNamespace("base64enc", quietly = TRUE)) {
            png_b64 <- tryCatch({
              raw_b <- readBin(info$path, "raw",
                                n = file.info(info$path)$size)
              paste0("data:image/png;base64,",
                     base64enc::base64encode(raw_b))
            }, error = function(e) NULL)
            if (!is.null(png_b64)) {
              w <- htmltools::tagList(
                htmltools::tags$img(src = png_b64,
                                     style = "max-width:100%;"),
                htmltools::tags$p(
                  style = "color:#9A3412; font-style:italic; font-size:90%;",
                  sprintf("(Static PNG shown: %s.)",
                          ggplotly_err %||% "interactive widget unavailable"))
              )
            }
          }
          if (is.null(w)) next
          # Per-plot heading + the interactive widget, wrapped in a div
          # for layout breathing room.
          # Use the HTML-span-coloured summary so the dynamic widget
          # gets the same per-flag colour cue as the static PNG's
          # markdown subtitle. htmltools::HTML lets the raw <span>
          # tags through unescaped.
          summary_node <- if (!is.null(info$summary_html) &&
                                nzchar(info$summary_html)) {
                             htmltools::tags$p(
                               style = "font-style:italic;",
                               htmltools::HTML(info$summary_html))
                           } else if (nzchar(info$summary)) {
                             htmltools::tags$p(
                               style = "color:#666; font-style:italic;",
                               info$summary)
                           } else NULL
          widgets[[length(widgets) + 1L]] <- htmltools::div(
            style = "margin-bottom: 24px;",
            htmltools::tags$h3(sprintf("%s  \u00b7  %s", info$rdi, info$sensor_col)),
            summary_node,
            w
          )
        }
        if (length(widgets) > 0L) {
          page <- htmltools::tagList(
            htmltools::tags$head(htmltools::tags$title(
              sprintf("%s \u00b7 Timeseries findings", identifier_from_path)
            )),
            htmltools::tags$h1(sprintf("Timeseries findings - %s",
                                        identifier_from_path)),
            htmltools::tags$p(
              style = "color:#444;",
              "Each plot below is interactive: ",
              htmltools::tags$strong("hover"), " to read values, ",
              htmltools::tags$strong("drag"), " to zoom, ",
              htmltools::tags$strong("double-click"), " to reset."
            ),
            # Inline legend for the markers used across all plots, including the
            # regime shift line. That line (a dashed magenta geom_segment with a
            # geom_text date label) is not part of the colour scale, so this
            # legend explains it whatever plotly's own legend shows.
            htmltools::tags$p(
              style = "color:#444; line-height:1.8;",
              htmltools::HTML(sprintf(paste0(
                "<strong>Marker legend:</strong><br>",
                # The shapes match .TEMP_FLAG_SHAPES: circle = RANGE_UNUSUAL,
                # diamond = SENTINEL, square = FLATLINE (which also has a
                # vertical-line marker), triangle = SPIKE_SUSPECTED. Each flag
                # has its own shape, so a row that fires two flags shows both
                # shapes at that point.
                "<span style='color:%s; font-weight:600'>&#9679; TEMP_RANGE_UNUSUAL</span> ",
                "- value outside the per-sensor plausible range. <br>",
                "<span style='color:%s; font-weight:600'>&#9670; TEMP_FAILURE_SENTINEL</span> ",
                "- known logger failure-sentinel value (-9999, -100, ...). <br>",
                "<span style='color:%s; font-weight:600'>&#9632; TEMP_FLATLINE_SUSPECTED</span> ",
                "- square dot at the run start + a vertical line at the same x. ",
                "Hover for the start date. (The static PNG also shades the full run as a translucent span; the widget below shows only the start-line.) <br>",
                "<span style='color:%s; font-weight:600'>&#9650; TEMP_SPIKE_SUSPECTED</span> ",
                "- abrupt jump &gt; 30 &deg;C between adjacent measurements. <br>",
                "<span style='color:#A21CAF; font-weight:600'>&#10072; TS_REGIME_CHANGE_AMPLITUDE</span> ",
                "- dashed magenta line at each detected sustained shift in daily oscillation amplitude (sensor relocation, snow-cover transition, calibration change, ...). ",
                "Hover for the ~estimated date. The static PNG also prints the date as a boxed label."),
                .TEMP_FLAG_COLORS[["TEMP_RANGE_UNUSUAL"]],
                .TEMP_FLAG_COLORS[["TEMP_FAILURE_SENTINEL"]],
                .TEMP_FLAG_COLORS[["TEMP_FLATLINE_SUSPECTED"]],
                .TEMP_FLAG_COLORS[["TEMP_SPIKE_SUSPECTED"]]))
            ),
            widgets
          )
          html_path <- file.path(html_persist_dir,
                                  sprintf("%s_review-ts.html",
                                          identifier_from_path))
          tryCatch({
            htmltools::save_html(page, html_path, libdir = "lib")
          }, error = function(e) {
            warning(sprintf("[B5a HTML] save_html failed for %s: %s",
                            identifier_from_path, conditionMessage(e)))
          })
        }
      }
    }
  }

  # ---- Plots of the copied pairs (for the app's Timeseries findings tab) ------
  # A plot is made for each pair of sensors of TS_DUPLICATE_SERIES and
  # TS_DUPLICATE_TIMEFRAME, up to .COPIED_PLOT_CAP (20) pairs, and kept next to
  # the plots above, in figures/review-ts/copied/ (copied_plots.R). The pairs
  # and their timeframes are the rows of `dup_table`, the table of the
  # "Identical measurements" tab, so nothing is detected again. The plots use
  # the cleaned sheets, which the checks ran on, or the submitted sheets when
  # there is no cleaned timeseries sheet. A plot that cannot be drawn is left
  # out; the workbook is still written. In the app, a check has already drawn
  # these plots (ts_previews.R) and kept the pictures. A pair that has a kept
  # picture is copied and one that has none is drawn, so the build never depends
  # on the kept pictures.
  tryCatch(
    .build_copied_pair_plots(
      dup_table,
      if (!is.null(cleaned_sheets) && length(find_ts_sheets(cleaned_sheets))) cleaned_sheets
      else dataset_sheets,
      file.path(dirname(path), "figures", "review-ts", "copied"),
      cache = .ts_preview_copied_cache()),
    error = function(e)
      warning(sprintf("[copied plots] %s", conditionMessage(e)), call. = FALSE))

  # ---- Automatic corrections tab -----------------------------------------
  # Curator-facing, flag-level view of the pipeline's automatic corrections
  # (advisories). Distinct from the granular "Transformations" tab: one row
  # per correction with the plain-language "what changed and what to do".
  if (!is.null(advisories_df) && nrow(advisories_df) > 0L) {
    openxlsx::addWorksheet(wb, "Automatic corrections")
    .wb_write_data(wb, "Automatic corrections", .review_display(advisories_df),
                        headerStyle = header_style)
    for (i in seq_len(nrow(advisories_df))) {
      bucket <- .severity_bucket(advisories_df$Severity[i])
      if (is.na(bucket)) next
      openxlsx::addStyle(wb, "Automatic corrections",
        style = openxlsx::createStyle(fgFill = .SEVERITY_FILL[[bucket]]),
        rows = 1L + i, cols = seq_len(ncol(advisories_df)),
        gridExpand = TRUE, stack = TRUE)
    }
    openxlsx::setColWidths(wb, "Automatic corrections",
                           cols = seq_len(ncol(advisories_df)),
                           widths = c(20, 30, 10, 22, 80))
    openxlsx::addStyle(wb, "Automatic corrections",
      style = openxlsx::createStyle(wrapText = TRUE, valign = "top"),
      rows = 2L:(1L + nrow(advisories_df)), cols = 5L, gridExpand = TRUE, stack = TRUE)
    openxlsx::freezePane(wb, "Automatic corrections", firstActiveRow = 2L)
  }

  # ---- Transformations tab -----------------------------------------------
  # Mirrors PDF Section 5: every transformation log record this dataset
  # accumulated, sortable by Stage / Sheet / Kind in Excel.
  if (!is.null(transformations_df) && nrow(transformations_df) > 0L) {
    openxlsx::addWorksheet(wb, "Transformations")
    .wb_write_data(wb, "Transformations", transformations_df,
                         headerStyle = header_style)
    # Sensible widths: stage 24, sheet 22, column 26, kind 14, original 28,
    # canonical 28, n rows 8, note 60.
    openxlsx::setColWidths(wb, "Transformations",
                           cols = seq_len(ncol(transformations_df)),
                           widths = c(24, 22, 26, 14, 28, 28, 8, 60))
    openxlsx::freezePane(wb, "Transformations", firstActiveRow = 2L)
  }

  # ---- Location review tab -----------------------------------------------
  # An exhaustive per-site geolocation review. The geolocation advisories in the
  # PDF report (Section 7) list at most about 10 affected rows, for readability;
  # this tab lists every site of the Metadata sheet, with the flagged ones
  # tinted by severity, so the submitter and the curator can see each one next
  # to its coordinates, country code, detected country and the specific issue
  # markers. It is only written when a Metadata sheet is present and at least
  # one site has a range, swap, country or spatial-outlier finding, because a
  # clean dataset does not need it.
  .write_geo_review_sheet(wb, geo_result, metadata_df, header_style)

  # ---- Temperature findings tab (per-row export) -------------------------
  # This tab lists the flagged measurements, one per row, up to the per-dataset
  # and per-flag caps set in validate_temperature.R. The reference table of what
  # is checked, with the note on manual review, is built by
  # .build_checks_performed_df() on the Summary tab. This tab only answers
  # "which rows are bad?".
  #
  # Layout, from the top:
  #   - an optional truncation banner, shown when the per-row export was capped (soft orange, as for Major)
  #   - the header row
  #   - one row per finding, with the columns Flag, RDI, Sensor_col, Sheet, Row, Date, Time, Value and Note
  #
  # This tab is also the one place with the full per-sensor temperature detail:
  # the per-row temperature flags (from temperature_bundle) and the per-sensor
  # amplitude regime shifts (from regime_bundle). The PDF report reduces the
  # regime shifts of many sensors to one summary line and points to this tab, so
  # both have to be listed here.
  temp_has_rows <- !is.null(temperature_bundle) &&
                     !is.null(temperature_bundle$per_row) &&
                     nrow(temperature_bundle$per_row) > 0L
  regime_shifts_df <- if (!is.null(regime_bundle)) regime_bundle$shifts else NULL
  regime_has_rows <- !is.null(regime_shifts_df) &&
                       is.data.frame(regime_shifts_df) &&
                       nrow(regime_shifts_df) > 0L

  if (temp_has_rows || regime_has_rows) {
    trunc <- if (!is.null(temperature_bundle)) temperature_bundle$truncation
             else NULL

    flag_to_bucket <- c(TEMP_RANGE_UNUSUAL         = "MAJOR",
                         TEMP_FAILURE_SENTINEL      = "MAJOR",
                         TEMP_FLATLINE_SUSPECTED    = "MAJOR",
                         TEMP_SPIKE_SUSPECTED       = "MINOR",
                         TS_REGIME_CHANGE_AMPLITUDE = "MAJOR")
    sev_rank <- c(TEMP_RANGE_UNUSUAL         = 1L,
                   TEMP_FAILURE_SENTINEL      = 2L,
                   TEMP_FLATLINE_SUSPECTED    = 3L,
                   TEMP_SPIKE_SUSPECTED       = 4L,
                   TS_REGIME_CHANGE_AMPLITUDE = 5L)

    # The per-row temperature detail, which is empty when only regime shifts
    # fired. Date and Time are taken for each flagged row from the YEAR, MONTH,
    # DAY and TIME columns of its timeseries sheet, because a row number alone
    # is hard to match to calendar time when spot-checking a sensor. The lookup
    # is done per sheet, so a submission with several timeseries sheets resolves
    # correctly.
    if (temp_has_rows) {
      tpr <- temperature_bundle$per_row
      n_pr <- nrow(tpr)
      pr_dates <- rep(NA_character_, n_pr)
      pr_times <- rep(NA_character_, n_pr)
      if (!is.null(dataset_sheets)) {
        for (sname in unique(tpr$sheet)) {
          if (is.na(sname) || !sname %in% names(dataset_sheets)) next
          # Use the cleaned sheet where there is one. The row numbers in per_row
          # count the rows of that sheet. A sheet that lost rows after loading
          # (e.g., a shared day that was left out, or identical rows collapsed
          # in the clean step) no longer lines up with the sheet as submitted.
          # Without this, the date and time would belong to another measurement.
          ts_df <- if (!is.null(cleaned_sheets) && is.data.frame(cleaned_sheets[[sname]]))
                     cleaned_sheets[[sname]] else dataset_sheets[[sname]]
          if (is.null(ts_df) || nrow(ts_df) == 0L) next
          scols <- .resolve_ts_columns(ts_df)
          if (any(is.na(unlist(scols[c("year", "month", "day")])))) next
          idx_in_pr <- which(tpr$sheet == sname)
          row_idx <- tpr$row[idx_in_pr]
          ok_idx <- !is.na(row_idx) & row_idx >= 1L & row_idx <= nrow(ts_df)
          if (!any(ok_idx)) next
          ri <- row_idx[ok_idx]
          yr <- suppressWarnings(as.integer(ts_df[[scols$year]][ri]))
          mo <- suppressWarnings(as.integer(ts_df[[scols$month]][ri]))
          dy <- suppressWarnings(as.integer(ts_df[[scols$day]][ri]))
          d_strs <- ifelse(is.na(yr) | is.na(mo) | is.na(dy),
                            NA_character_,
                            sprintf("%04d-%02d-%02d", yr, mo, dy))
          t_strs <- if (!is.na(scols$time)) {
                       as.character(ts_df[[scols$time]][ri])
                     } else rep(NA_character_, length(ri))
          pr_dates[idx_in_pr[ok_idx]] <- d_strs
          pr_times[idx_in_pr[ok_idx]] <- t_strs
        }
      }
      tpr_out <- data.frame(
        Flag       = tpr$flag_code,
        RDI        = tpr$rdi,
        Sensor_col = tpr$sensor_col,
        Sheet      = tpr$sheet,
        Row        = tpr$row,
        Date       = pr_dates,
        Time       = pr_times,
        Value      = tpr$value,
        Note       = ifelse(is.na(tpr$note), "", tpr$note),
        stringsAsFactors = FALSE
      )
    } else {
      tpr_out <- data.frame(
        Flag       = character(0),
        RDI        = character(0),
        Sensor_col = character(0),
        Sheet      = character(0),
        Row        = integer(0),
        Date       = character(0),
        Time       = character(0),
        Value      = numeric(0),
        Note       = character(0),
        stringsAsFactors = FALSE
      )
    }

    # Append the amplitude regime shifts, one row per detected shift, in the
    # same columns. Row is blank because a shift belongs to a sensor, not to a
    # single measurement; Value is the amplitude ratio; Note gives the daily
    # max-min before and after the shift and the ratio.
    if (regime_has_rows) {
      regime_out <- data.frame(
        Flag       = "TS_REGIME_CHANGE_AMPLITUDE",
        RDI        = regime_shifts_df$rdi,
        Sensor_col = regime_shifts_df$sensor_col,
        Sheet      = "TIMESERIES",
        Row        = NA_integer_,
        Date       = format(as.Date(regime_shifts_df$shift_date), "%Y-%m-%d"),
        Time       = "",
        Value      = round(regime_shifts_df$ratio, 1),
        Note       = sprintf(
          "amplitude regime shift: daily max-min %.2f -> %.2f C (%.1fx)",
          regime_shifts_df$baseline_amp_c,
          regime_shifts_df$post_amp_c,
          regime_shifts_df$ratio),
        stringsAsFactors = FALSE
      )
      tpr_out <- rbind(tpr_out, regime_out)
    }

    # Sort: by flag in the fixed order of sev_rank (range, sentinel, flatline,
    # spike, regime shift), then Sheet + Row for in-sheet chronology.
    ord <- order(sev_rank[tpr_out$Flag], tpr_out$Sheet, tpr_out$Row)
    tpr_out <- tpr_out[ord, , drop = FALSE]

    openxlsx::addWorksheet(wb, "Temperature findings")
    cur_row <- 1L

    # Truncation banner (only when capped).
    if (isTRUE(trunc$capped_total) ||
        length(trunc$truncated_flag_codes) > 0L) {
      msg <- sprintf(
        paste0("NOTICE: per-row export was truncated. Global cap = %d ",
               "rows per dataset; per-code budget = %d. Truncated ",
               "code(s): %s. Aggregated counts in the Summary ",
               "tab + the PDF report remain accurate; only this ",
               "per-row listing is capped."),
        trunc$cap_total %||% 10000L,
        trunc$cap_per_flag %||% 3000L,
        if (length(trunc$truncated_flag_codes) > 0L)
          paste(trunc$truncated_flag_codes, collapse = ", ") else "(none)")
      .wb_write_data(wb, "Temperature findings", msg,
                           startRow = cur_row, colNames = FALSE)
      truncation_banner_style <- openxlsx::createStyle(
        textDecoration = "bold",
        fontSize       = 10,
        fgFill         = "#FFE4B5",
        wrapText       = TRUE
      )
      openxlsx::addStyle(wb, "Temperature findings",
                         style = truncation_banner_style,
                         rows = cur_row,
                         cols = seq_len(ncol(tpr_out)),
                         gridExpand = TRUE, stack = TRUE)
      openxlsx::mergeCells(wb, "Temperature findings",
                           rows = cur_row,
                           cols = seq_len(ncol(tpr_out)))
      openxlsx::setRowHeights(wb, "Temperature findings",
                               rows = cur_row, heights = 45)
      cur_row <- cur_row + 2L   # one blank row after the banner
    }

    detail_start <- cur_row
    .wb_write_data(wb, "Temperature findings", .review_display(tpr_out),
                         startRow = cur_row,
                         headerStyle = header_style)
    # Colour Flag column by severity bucket.
    buckets <- flag_to_bucket[tpr_out$Flag]
    for (bkt in unique(buckets[!is.na(buckets)])) {
      rows_for_bkt <- which(buckets == bkt) + detail_start
      if (length(rows_for_bkt) == 0L) next
      sty <- openxlsx::createStyle(fgFill = .SEVERITY_FILL[[bkt]])
      openxlsx::addStyle(wb, "Temperature findings", style = sty,
                         rows = rows_for_bkt,
                         cols = 1L,
                         gridExpand = TRUE, stack = TRUE)
    }
    # Widths: Flag 28, RDI 28, Sensor_col 22, Sheet 18, Row 8,
    # Date 12, Time 10, Value 12, Note 36.
    openxlsx::setColWidths(wb, "Temperature findings",
                           cols = seq_len(ncol(tpr_out)),
                           widths = c(28, 28, 22, 18, 8, 12, 10, 12, 36))
    openxlsx::freezePane(wb, "Temperature findings",
                         firstActiveRow = detail_start + 1L)
  }

  # ---- Data sheets --------------------------------------------------------
  for (sname in names(augmented_sheets)) {
    df <- augmented_sheets[[sname]]
    if (is.null(df) || !is.data.frame(df) || nrow(df) == 0L) next

    # The tab is named with the canonical sheet name (upper case, e.g.,
    # METADATA), so the curator sees one naming convention across the Summary,
    # Glossary, Transformations and data tabs, whatever casing the submitter
    # used. Only the tab label is changed; column names and cell values keep the
    # submitter's spelling. Tabs such as METADATA and Metadata side by side
    # would look inconsistent and would not match the Summary text.
    sname_canonical <- .canonical_sheet_name(sname)
    # A submitter's sheet called "Summary", "Glossary" or "Transformations" has
    # a canonical name (e.g., SUMMARY) that differs from one of this workbook's
    # own tabs only in case, which openxlsx refuses. Without this, the whole
    # workbook was lost. .unique_tab_name() adds a suffix such as _SHEET in that
    # case.
    sname_safe      <- .unique_tab_name(.sanitise_sheet_name(sname_canonical),
                                        names(wb))
    openxlsx::addWorksheet(wb, sname_safe)
    # The column names go on row .REVIEW_TAB_HEADER_ROW, so data row k is row k
    # + 1 of the tab. The Summary's "Sample rows" count from this row, and the
    # styles below are placed relative to it.
    hdr_row <- .REVIEW_TAB_HEADER_ROW
    .wb_write_data(wb, sname_safe, df, startRow = hdr_row,
                        headerStyle = header_style)

    # Tint the column headers for SCHEMA_EMPTY_COLUMN flags. These flags are
    # about a whole column (row = NA). Without the tint they would appear only
    # in the Summary tab and give no cue on the data sheet itself.
    # col_level_map, built by the caller, holds a data frame of (column,
    # severity) rows for each sheet. It is keyed by the canonical sheet name, so
    # the lookup matches whatever casing the check used.
    col_lv_for_sheet <- col_level_map[[sname_canonical]]
    if (!is.null(col_lv_for_sheet) && nrow(col_lv_for_sheet) > 0L) {
      df_nms <- names(df)
      for (k in seq_len(nrow(col_lv_for_sheet))) {
        col_tag <- col_lv_for_sheet$column[k]
        col_idx <- which(toupper(df_nms) == toupper(col_tag))
        if (!length(col_idx)) next
        bucket <- .severity_bucket(col_lv_for_sheet$severity[k])
        if (is.na(bucket)) next
        faint_fill <- .SEVERITY_FILL_FAINT[[bucket]]
        if (is.null(faint_fill)) next
        # Tint the header cell (the column-name row) for each matching
        # column. Stacked on top of header_style so the bold/border stays.
        openxlsx::addStyle(
          wb, sname_safe,
          style = openxlsx::createStyle(fgFill = faint_fill,
                                          textDecoration = "bold",
                                          border         = "TopBottom",
                                          borderStyle    = "medium"),
          rows = hdr_row, cols = col_idx[1],
          gridExpand = TRUE, stack = TRUE
        )
      }
    }

    # Colour the _MAX_SEVERITY_ cell of each row by severity bucket, and tint
    # the rest of the row in a paler shade of the same colour. This lets a
    # curator scrolling through 1000+ rows spot the flagged rows at a glance.
    if ("_MAX_SEVERITY_" %in% names(df)) {
      sev_col_idx <- which(names(df) == "_MAX_SEVERITY_")
      n_cols <- ncol(df)
      for (i in seq_len(nrow(df))) {
        bucket <- .severity_bucket(df[["_MAX_SEVERITY_"]][i])
        if (is.na(bucket)) next
        strong_fill <- .SEVERITY_FILL[[bucket]]
        faint_fill  <- .SEVERITY_FILL_FAINT[[bucket]]
        # Faint row-wide fill
        if (!is.null(faint_fill)) {
          openxlsx::addStyle(
            wb, sname_safe,
            style = openxlsx::createStyle(fgFill = faint_fill),
            rows = hdr_row + i, cols = seq_len(n_cols),
            gridExpand = TRUE, stack = TRUE
          )
        }
        # Strong _MAX_SEVERITY_ cell fill (overrides the faint row fill
        # at this single cell thanks to stack = TRUE + later addition)
        openxlsx::addStyle(
          wb, sname_safe,
          style = openxlsx::createStyle(fgFill = strong_fill,
                                         textDecoration = "bold"),
          rows = hdr_row + i, cols = sev_col_idx,
          gridExpand = TRUE, stack = TRUE
        )
      }
    }
    openxlsx::freezePane(wb, sname_safe, firstActiveRow = hdr_row + 1L)
  }

  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
}

#' Plain writexl fallback for when openxlsx is not installed. It has no colour
#' and no frozen panes, but the data and flag columns are still present. The
#' sheets left out of the workbook (timeseries and clean sheets) are listed on a
#' minimal "Notes_sheets_skipped" sheet, because writexl cannot put several
#' blocks on one sheet.
#' @keywords internal
#' @noRd
.write_for_review_xlsx_plain <- function(path, summary_df, augmented_sheets,
                                           temperature_bundle = NULL,
                                           regime_bundle      = NULL,
                                          skipped_ts_names    = character(0),
                                          skipped_clean_names = character(0),
                                          transformations_df  = NULL,
                                          verdict             = "UNKNOWN",
                                          fired_codes         = character(0)) {
  parts <- list()
  # Prepend a 1-row Verdict sheet so the plain (writexl) output also
  # carries the PASS/FAIL signal, even without styling support.
  parts[["Verdict"]] <- data.frame(Verdict = toupper(verdict),
                                    stringsAsFactors = FALSE)
  if (nrow(summary_df) > 0L) parts[["Summary"]] <- .review_display(summary_df)
  # Flag glossary - same filtered view as the styled variant, minus
  # severity colouring (writexl has no style primitives). Severity
  # column still gets the per-dataset fired-tier overwrite so text
  # matches Summary even without colour.
  if (length(fired_codes) > 0L) {
    gl_df <- .build_glossary_for_codes(fired_codes)
    if (!is.null(gl_df)) {
      gl_df <- .glossary_descriptions_fired(gl_df, summary_df[["Flag code"]],
                                            summary_df$Severity)
      if (nrow(summary_df) > 0L) {
        first_idx <- !duplicated(summary_df[["Flag code"]])
        fsm <- setNames(summary_df$Severity[first_idx],
                        summary_df[["Flag code"]][first_idx])
        # Rows given per severity already carry their own tiers.
        fsm <- fsm[!names(fsm) %in% .glossary_per_severity_codes()]
        hit <- gl_df$flag_code %in% names(fsm)
        if (any(hit)) {
          gl_df$severity[hit] <- unname(fsm[gl_df$flag_code[hit]])
        }
      }
      parts[["Glossary"]] <- .glossary_display(gl_df)
    }
  }
  if (!is.null(transformations_df) && nrow(transformations_df) > 0L) {
    parts[["Transformations"]] <- transformations_df
  }
  if (length(skipped_ts_names) > 0L || length(skipped_clean_names) > 0L) {
    skipped_df <- rbind(
      if (length(skipped_ts_names)) data.frame(
        Sheet  = skipped_ts_names,
        Reason = "TIMESERIES-shaped sheet - too large for Excel",
        stringsAsFactors = FALSE) else NULL,
      if (length(skipped_clean_names)) data.frame(
        Sheet  = skipped_clean_names,
        Reason = "Clean sheet - no findings or transformations",
        stringsAsFactors = FALSE) else NULL
    )
    parts[["Notes_sheets_skipped"]] <- skipped_df
  }
  # Temperature findings - plain-writer variant: no colour, no truncation
  # banner, just the data frame. Preserves data fidelity if openxlsx is
  # missing. Includes both the per-row temperature flags and the
  # per-sensor amplitude-regime shifts (same as the styled writer), so
  # the tab the PDF points to is complete on this path too.
  ti_temp <- if (!is.null(temperature_bundle) &&
                 !is.null(temperature_bundle$per_row) &&
                 nrow(temperature_bundle$per_row) > 0L) {
    tpr <- temperature_bundle$per_row
    data.frame(
      Flag       = tpr$flag_code,
      RDI        = tpr$rdi,
      Sensor_col = tpr$sensor_col,
      Sheet      = tpr$sheet,
      Row        = tpr$row,
      Value      = tpr$value,
      Note       = ifelse(is.na(tpr$note), "", tpr$note),
      stringsAsFactors = FALSE)
  } else NULL
  ti_regime <- if (!is.null(regime_bundle) &&
                   is.data.frame(regime_bundle$shifts) &&
                   nrow(regime_bundle$shifts) > 0L) {
    rs <- regime_bundle$shifts
    data.frame(
      Flag       = "TS_REGIME_CHANGE_AMPLITUDE",
      RDI        = rs$rdi,
      Sensor_col = rs$sensor_col,
      Sheet      = "TIMESERIES",
      Row        = NA_integer_,
      Value      = round(rs$ratio, 1),
      Note       = sprintf(
        "amplitude regime shift: daily max-min %.2f -> %.2f C (%.1fx)",
        rs$baseline_amp_c, rs$post_amp_c, rs$ratio),
      stringsAsFactors = FALSE)
  } else NULL
  if (!is.null(ti_temp) || !is.null(ti_regime)) {
    parts[["Temperature findings"]] <- .review_display(rbind(ti_temp, ti_regime))
  }
  for (sname in names(augmented_sheets)) {
    df <- augmented_sheets[[sname]]
    if (is.null(df) || !is.data.frame(df) || nrow(df) == 0L) next
    parts[[.sanitise_sheet_name(sname)]] <- df
  }
  # Excel's cell limit, as the styled writer keeps it (.wb_write_data).
  writexl::write_xlsx(lapply(parts, .xlsx_fit_cells), path)
}
