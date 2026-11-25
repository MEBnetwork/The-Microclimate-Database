# =============================================================================
# app_your_file.R
# The "Your file" tab. It saves a data processor who is checking a finding from
# having to find and open the review workbook to see which rows the finding
# refers to. The tab shows the sheets of the submitter's file as sent, with the
# rows that have a finding marked, and the cards of the Findings tab link to the
# rows of their finding.
#
# The tab shows what export_annotated_one() writes as the data sheets of the
# review workbook: the sheets as loaded, without the template's own rows and
# notes and before any cleaning. The rows are marked the way the workbook marks
# them, by .augment_sheet_with_flags(): a row is tinted by its worst Critical,
# Major or Minor finding, and an Adjusted finding alone tints nothing. The
# per-row records are the workbook's too, from gather_per_row_issues(). The
# worker computes them at the end of a check, from the state it keeps in memory,
# and hands them to the app in the result list, like levels_info and
# flag_context.
#
# The table opens on the findings view. It shows the rows with a finding, and
# the columns with a finding plus the columns that identify a row, which are the
# sheet's first column and Raw_data_identifier. A Finding column shows a
# coloured severity label and "+N more". A control above the table has three
# steps (see .yf_view) that set how much of the sheet the table shows. "This
# finding" shows the rows and columns of the card a link came from
# (.yf_make_ctx), "All findings" is the view the table opens on, and "Whole
# sheet" shows every row and column, with the marks on. A link on a card starts
# on "This finding"; opening the tab directly offers only the other two.
#
# Row, Finding and the identifying columns stay fixed on the left when the table
# scrolls sideways. The panel under the table lists the findings of the selected
# row, and "How to fix" folds the card's own text out under a finding. The "What
# we found" column shows one line per finding (built in your_file_lines.R from
# the check's own facts). A finding whose line cannot be built keeps the review
# workbook's text and is counted as a fallback (attribute "fallbacks" of the
# payload, reported in the run log).
#
# Row numbers. The workbook's row k is Excel row k + 1 of its own tab. That is
# not the row of the submitter's file. The loader skips blank rows above the
# column names and between rows, and the strip step drops the template's
# instruction, example and note rows and renumbers the rest. So the Row column
# shows the row of the submitter's own Excel file, found by reading the sheet
# again the way the loader does and following each row through the same steps,
# in .yf_excel_rows(). It is used only when that reproduces the loaded sheet
# cell for cell. Otherwise the column says "Data row", which counts the rows of
# the sheet as loaded, without those blank and template rows, and a note on the
# sheet says so.
#
# Switch: options(mebr.app_your_file = FALSE), or the environment variable
# MEBR_APP_YOUR_FILE=0, read when the app starts. Off means no tab, no link on
# any card, and nothing is computed or kept for it.
#
# Findings on the VEGETATION_METADATA, VEGETATION_DATA and SPECIES_DETAILS
# sheets are not shown here for now (.YF_HIDDEN_FINDING_SHEETS), because the
# Findings tab and the report never show them either.
# =============================================================================


# ---- the switch -------------------------------------------------------------

# Is the tab on? The option wins when it is set; otherwise the environment
# variable, where 0, false, no and off switch it off; otherwise on. Anything
# else in the variable is taken as on, so a typo cannot hide the tab by accident
# (the same rule as MEBR_PARQUET_PROJECTED).
#' @noRd
.yf_enabled <- function() {
  opt <- getOption("mebr.app_your_file", NULL)
  if (!is.null(opt)) return(isTRUE(opt))
  env <- tolower(trimws(Sys.getenv("MEBR_APP_YOUR_FILE", "")))
  !(env %in% c("0", "false", "no", "off"))
}


# ---- the texts --------------------------------------------------------------

# Every text the tab shows is in .YF_TEXT or in one of the small functions below
# it, so the texts can be read in one place.

.YF_TAB <- "Your file"

# The display name of the tab the time series findings are on, as app_ui.R gives
# it. test-your-file.R fails if that name changes, so this one is changed with it.
.YF_TS_TAB <- "Timeseries findings"

.YF_TEXT <- list(
  intro = paste(
    "Your file as you sent it, with the rows that have a finding marked.",
    "Row numbers are the row numbers in Excel. Empty rows and columns are left out.",
    "Time series sheets are not shown here; their findings are on the",
    paste0(.YF_TS_TAB, " tab.")),
  # The same without the line on Excel row numbers, for a file with no Excel
  # rows to give (a csv or parquet file).
  intro_no_excel = paste(
    "Your file as you sent it, with the rows that have a finding marked.",
    "Empty rows and columns are left out.",
    "Time series sheets are not shown here; their findings are on the",
    paste0(.YF_TS_TAB, " tab.")),
  before_check = "Check your submission to see your file here.",
  # The sheets could not be read. Either no payload was made, because the file
  # was rejected or contained no dataset, or the payload has no sheets because
  # the loaded file had none. The payload is the data the tab is built from (see
  # .yf_payload).
  no_read = paste(
    "We could not read the sheets of your file, so there is nothing to show here.",
    "The message at the top of the page says why."),
  # The tab could not be built: the payload is NULL after a check that was not
  # rejected.
  build_error = paste(
    "We could not show your file for this check, because of an error on our side.",
    "Your findings are not affected: they are all on the Findings tab."),
  # The file has no sheets to show, e.g., because it has only timeseries sheets.
  no_sheets = paste(
    "This file has no sheets to show here. Time series sheets are not shown;",
    "their findings are on the", paste0(.YF_TS_TAB, " tab.")),
  # For a sheet without Excel rows because the file is not an Excel file (e.g.,
  # csv, parquet or ods).
  not_excel = paste(
    "Your file is not an Excel file, so it has no Excel row numbers:",
    "Data row counts the rows of this sheet in order, starting at 1."),
  # For an Excel sheet whose Excel row numbers could not be worked out.
  untraced = paste(
    "We could not work out the Excel row numbers of this sheet, so Data row counts",
    "its rows in order, starting at 1, leaving out blank rows."),
  sheet_label = "Sheet",
  click_hint = "Click a row to see its findings.",
  row_clean = "There is no finding on this row.",
  no_rows_shown = "No rows to show with these choices.",
  col_row = "Row",
  col_data_row = "Data row",
  # The heading of the column that shows each row's severity as a coloured label
  # (a pill).
  col_finding = "Finding",
  # The headings over the findings of one row.
  col_severity = "Severity",
  col_column = "Column",
  col_value = "In your file",
  col_what = "What we found",
  # The three steps of the control above the table. Each label is followed by
  # its number of rows in brackets.
  scope_this = "This finding",
  scope_all = "All findings",
  scope_sheet = "Whole sheet",
  # The start of the line over the control in a card's view: "From the card:
  # SENSOR_LENGTH_UNEXPECTED (Metadata, column Sensor_length)".
  from_card = "From the card:",
  # What a screen reader reads as the name of the
  # control's group, before "This finding (3), selected".
  scope_group = "What to show in the table",
  # What a flagged cell with nothing in it shows.
  empty_cell = "(empty)",
  # The card's own label for its advice. In the panel, it folds the card's text
  # out under the finding.
  how_to_fix = "How to fix",
  # The second link of a location finding.
  show_on_map = "Show on the map",
  # The tag on the finding a card link came from.
  this_finding = "this finding"
)

# Turns the words "Timeseries findings tab" in a text of the tab into a link
# that switches to that tab. The rest of the text is unchanged, and a text
# without those words is returned as it is. The result is one HTML string, so
# that the full stop after the link is not separated from it by the tag writer's
# line break.
#' @noRd
.yf_with_ts_link <- function(text) {
  words <- paste(.YF_TS_TAB, "tab")
  at <- regexpr(words, text, fixed = TRUE)[[1L]]
  if (at < 1L) return(text)
  shiny::HTML(paste0(htmltools::htmlEscape(substr(text, 1L, at - 1L)),
                     as.character(.app_ts_tab_link(words)),
                     htmltools::htmlEscape(substr(text, at + nchar(words), nchar(text)))))
}

# "Show this row in your file" / "Show these 2 rows in your file", with a
# thousands separator.
#' @noRd
.yf_link_text <- function(n) {
  n <- as.integer(n)
  if (n == 1L) return("Show this row in your file")
  sprintf("Show these %s rows in your file", format(n, big.mark = ",", trim = TRUE))
}

# The label of one sheet in the sheet picker (the drop-down above the table),
# e.g., "Metadata · 3 rows with a finding". A sheet whose findings are hidden
# for now (.YF_HIDDEN_FINDING_SHEETS) shows its name alone, because "no rows
# with a finding" would wrongly say it has none.
#' @noRd
.yf_sheet_choice <- function(name, n_flagged, hidden = FALSE) {
  if (isTRUE(hidden)) return(name)
  n_flagged <- as.integer(n_flagged)
  what <- if (n_flagged == 0L) "no rows with a finding"
          else if (n_flagged == 1L) "1 row with a finding"
          else sprintf("%s rows with a finding", format(n_flagged, big.mark = ",", trim = TRUE))
  sprintf("%s · %s", name, what)
}

# The label of one step of the control over the table, with its number of rows and
# a thousands separator: "This finding (3)", "All findings (5)", "Whole sheet
# (1,204)". `scope` is "this", "all" or "sheet".
#' @noRd
.yf_scope_label <- function(scope, n) {
  tx <- .YF_TEXT
  sprintf("%s (%s)", switch(scope, this = tx$scope_this, all = tx$scope_all, sheet = tx$scope_sheet),
          format(as.integer(n), big.mark = ",", trim = TRUE))
}

# The line over the control in a card's view: "From the card:
# SENSOR_LENGTH_UNEXPECTED (Metadata, column Sensor_length)", or, for a finding with
# no column, "From the card: CROSSREF_RDI_NOT_IN_TIMESERIES (Metadata)".
#' @noRd
.yf_from_card_text <- function(code, column, sheet) {
  where <- if (!is.null(column) && !is.na(column) && nzchar(column))
    sprintf("%s, column %s", sheet, column) else sheet
  sprintf("%s %s (%s)", .YF_TEXT$from_card, code, where)
}

# The text for the findings of one row, e.g., "Findings for row 8: meta_id 6,
# Raw_data_identifier DemoPlot6_Temperature (11 findings)". The row is named by
# the columns the table keeps fixed on the left, and `ident` holds the values of
# those columns (.yf_ident_text). It is "" when every one is empty, e.g.,
# "Findings for row 4 (2 findings)". The count reads "(1 finding)" for a single
# finding. Without Excel rows (`verified` is FALSE) it says "data row". A row
# with no finding has no count.
#' @noRd
.yf_row_heading <- function(row, verified, n = NULL, ident = "") {
  big <- function(x) format(x, big.mark = ",", trim = TRUE)
  sprintf("Findings for %s %s%s%s", if (verified) "row" else "data row", big(row),
          if (length(ident) && !is.na(ident) && nzchar(ident)) paste0(": ", ident) else "",
          if (is.null(n)) "" else sprintf(" (%s %s)", big(n), if (n == 1L) "finding" else "findings"))
}

# What a row says when it has more findings than
# the one its Finding cell shows: "+9 more".
#' @noRd
.yf_more_text <- function(n) sprintf("+%s more", format(as.integer(n), big.mark = ",", trim = TRUE))

# The link under the first findings of a row that
# has more: "Show the other 5".
#' @noRd
.yf_other_text <- function(n) sprintf("Show the other %s", format(as.integer(n), big.mark = ",", trim = TRUE))


# ---- the severity words -----------------------------------------------------

# The class the app gives a severity (app_ui.R: .sev.crit, .mini.major ...).
#' @noRd
.yf_sev_class <- function(sev) {
  b <- vapply(as.character(sev), function(s) .severity_bucket(s) %||% NA_character_, character(1),
              USE.NAMES = FALSE)
  c(CRITICAL = "crit", MAJOR = "major", MINOR = "minor", ADJUSTED = "adjusted")[b] |> unname()
}

# The word the app shows for a severity (Critical, Major, Minor, Adjusted).
#' @noRd
.yf_sev_word <- function(sev) {
  b <- vapply(as.character(sev), function(s) .severity_bucket(s) %||% NA_character_, character(1),
              USE.NAMES = FALSE)
  c(CRITICAL = "Critical", MAJOR = "Major", MINOR = "Minor", ADJUSTED = "Adjusted")[b] |> unname()
}


# ---- the sheet values, as text ----------------------------------------------

# A loaded sheet with every column as the text a cell would show: numbers
# without an exponent, dates as dates, an empty cell as NA. Names stay as sent.
#' @noRd
.yf_chr <- function(df) {
  out <- lapply(df, function(x) {
    if (is.character(x)) return(x)
    if (is.factor(x)) return(as.character(x))
    if (inherits(x, "POSIXt")) {
      secs <- suppressWarnings(as.numeric(format(x, "%H")) * 3600 +
                                 as.numeric(format(x, "%M")) * 60 + as.numeric(format(x, "%S")))
      f <- if (all(is.na(secs) | secs == 0)) "%Y-%m-%d" else "%Y-%m-%d %H:%M:%S"
      return(format(x, f))
    }
    if (inherits(x, "Date")) return(format(x, "%Y-%m-%d"))
    if (is.numeric(x)) {
      v <- trimws(format(x, digits = 15, scientific = FALSE, drop0trailing = TRUE))
      v[is.na(x)] <- NA_character_
      return(v)
    }
    as.character(x)
  })
  out <- as.data.frame(out, stringsAsFactors = FALSE, check.names = FALSE, optional = TRUE)
  names(out) <- names(df)
  out
}


# ---- the Excel row of each row ----------------------------------------------

# The Excel row of every row of one sheet as loaded, found by reading the sheet
# of `path` again the way the loader does (read_all_sheets(): read_excel() with
# the shared NA strings, then clean_ghosts()), and following each row through
# the strip steps of strip_instruction_rows() (the instruction row, the
# commentary rows, the template's example rows). readxl starts at the first
# non-empty row, and clean_ghosts() drops the rows that are empty, so the row of
# the file and the row of the loaded sheet part ways as soon as either happens.
#
# Only a result that reproduces `loaded` cell for cell is returned. Anything
# else (a sheet the steps change in a way not followed here, another reader)
# gives NULL, and the tab says so rather than guess.
#
# @param path   An .xlsx or .xls file.
# @param sheet  The sheet's name in that file.
# @param loaded The sheet as the pipeline holds it (norm_orig).
# @return An integer vector, one per row of `loaded`, or NULL.
#' @noRd
.yf_excel_rows_one <- function(path, sheet, loaded) {
  raw <- suppressMessages(readxl::read_excel(
    path, sheet = sheet, col_names = FALSE, col_types = "text",
    range = readxl::cell_limits(c(1L, 1L), c(NA, NA)), .name_repair = "minimal"))
  if (!nrow(raw)) return(NULL)
  filled <- Reduce(`|`, lapply(raw, function(x) !is.na(x)))
  hdr <- which(filled)[1]
  if (is.na(hdr)) return(NULL)
  df0 <- suppressMessages(readxl::read_excel(path, sheet = sheet, na = .na_strings,
                                             guess_max = .XLSX_GUESS_MAX))
  # The rows after the column names are the rows the loader read.
  if (nrow(df0) != nrow(raw) - hdr) return(NULL)
  d <- as.data.frame(df0, stringsAsFactors = FALSE, check.names = FALSE, optional = TRUE)
  names(d) <- names(df0)
  rownames(d) <- as.character(seq_len(nrow(d)))
  g <- suppressMessages(clean_ghosts(d))   # keeps the row names of the rows it keeps
  if (is.null(g)) return(NULL)
  xl <- hdr + as.integer(rownames(g))
  g <- .sanitize_loaded(g)
  rownames(g) <- NULL
  # The strip steps, in their order (strip_instruction_rows()).
  if (isTRUE(detect_instruction_row(g)$is_instruction)) {
    g <- g[-1, , drop = FALSE]; xl <- xl[-1]
  }
  cm <- detect_commentary_rows(g)
  if (any(cm)) { g <- g[!cm, , drop = FALSE]; xl <- xl[!cm] }
  ex <- .template_example_mask(g)
  if (any(ex)) { g <- g[!ex, , drop = FALSE]; xl <- xl[!ex] }
  # The proof: the same sheet, cell for cell.
  if (nrow(g) != nrow(loaded) || !identical(names(g), names(loaded))) return(NULL)
  same <- vapply(seq_along(g), function(j)
    identical(as.character(g[[j]]), as.character(loaded[[j]])), logical(1))
  if (!all(same)) return(NULL)
  as.integer(xl)
}

# The Excel rows of one sheet, from whichever of the run's files holds it: the
# first .xlsx or .xls that has a sheet of that name and gives the sheet back
# cell for cell. NULL when none does (a csv, a parquet, an .ods, a sheet the
# steps change otherwise).
#' @noRd
.yf_excel_rows <- function(paths, sheet, loaded) {
  paths <- as.character(paths)
  paths <- paths[!is.na(paths) & file.exists(paths) &
                   tolower(tools::file_ext(paths)) %in% c("xlsx", "xls")]
  want <- tolower(trimws(sheet))
  for (p in paths) {
    have <- tryCatch(readxl::excel_sheets(p), error = function(e) character(0))
    hit <- have[tolower(trimws(have)) == want]
    for (h in hit) {
      xl <- tryCatch(.yf_excel_rows_one(p, h, loaded), error = function(e) NULL)
      if (!is.null(xl)) return(xl)
    }
  }
  NULL
}


# ---- the payload the worker hands to the app --------------------------------

# The per-row records of the review workbook for one dataset: the same call as
# export_annotated_batch()'s, on the state the check keeps.
#' @noRd
.yf_per_row <- function(state, id) {
  pr <- gather_per_row_issues(
    identifiers      = id,
    mc_results       = state$mc_results,
    sl_results       = state$sl_results,
    hb_results       = state$hb_results,
    schema_results   = state$schema_results,
    crossref_results = state$crossref_results,
    ts_results       = state$ts_validate_results,
    temp_results     = NULL,
    geo_results      = state$geo_results,
    report           = state$batch_tr$report,
    norm_orig        = state$norm_orig,
    schema           = state$schema,
    canonicalise_special_flags = state$canonicalise_special_flags,
    cleaned_data     = state$norm$data)
  pr[pr$identifier == id, , drop = FALSE]
}

# The detail of a record as shown on its row: what .augment_sheet_with_flags()
# writes after "CODE [column]: ". The " Fix: ..." part is cut off for findings
# whose advice is written for the file itself (see .is_own_fix).
#' @noRd
.yf_row_text <- function(code, detail) {
  det <- as.character(detail)
  own <- which(.is_own_fix(code))
  if (length(own))
    det[own] <- vapply(det[own], function(d) as.character(.split_own_fix(d)$issue),
                       character(1), USE.NAMES = FALSE)
  det
}

# Which column of the sheet as sent a record's `column` names: the first whose
# name is the same once case, spaces and punctuation are set aside (the way the
# schema compares them), else NA.
#' @noRd
.yf_col_index <- function(sheet_names, column) {
  column <- as.character(column)
  out <- rep(NA_integer_, length(column))
  ok <- !is.na(column) & nzchar(column)
  if (!any(ok)) return(out)
  want <- normalise_colname(sheet_names)
  out[ok] <- match(normalise_colname(column[ok]), want)
  out
}

# The columns of the sheet as sent that one record's `column` names, as positions:
# one for most findings; several for a location finding, which names the
# latitude and longitude columns (and the country code column) in one record,
# written "Latitude, Longitude" (validate_geo.R, .geo_to_per_row). The whole text
# is tried first, so a column that has a comma in its own name is still found;
# otherwise each part between ", " is a column. None where nothing is named or
# found (a finding of the whole row).
#' @noRd
.yf_record_cols <- function(sheet_names, column) {
  column <- as.character(column)[1]
  if (is.na(column) || !nzchar(column)) return(integer(0))
  whole <- .yf_col_index(sheet_names, column)
  if (!is.na(whole)) return(as.integer(whole))
  parts <- trimws(strsplit(column, ", ", fixed = TRUE)[[1]])
  if (length(parts) < 2L) return(integer(0))
  hit <- .yf_col_index(sheet_names, parts)
  as.integer(unique(hit[!is.na(hit)]))
}

# The first single-quoted value of each detail: the value a schema finding names
# (a quote has no letter or digit on its outer side, as .extract_example_value
# reads it).
#' @noRd
.yf_quoted <- function(detail) {
  detail <- as.character(detail)
  m <- regmatches(detail, regexec("(?<![[:alnum:]])'([^']+)'(?![[:alnum:]])", detail, perl = TRUE))
  vapply(m, function(z) if (length(z) >= 2L) z[2] else NA_character_, character(1))
}

# Tells whether the rows of this sheet's schema records can be used as they are.
# A schema finding gives its row as the first row that holds its key (the key
# column of the sheet, which is its first column in the schema, see
# .schema_to_per_row). That is the right row only where the key is unique: the
# meta_id of the Metadata sheet, or a meta_id that the clean step renumbered by
# position (.meta_id_renumbered). Where the key repeats (e.g., survey_id on the
# Vegetation data sheet, with many rows for one survey_id), the row is the first
# row of that survey_id, not the row that holds the value the finding names, so
# the finding can end up on a wrong row. In a sample of 65 files, 3 had findings
# on a wrong row for this reason. Returns TRUE when the key is unique, or when
# the sheet has no schema result to say.
#' @noRd
.yf_key_names_row <- function(state, id, name, df) {
  sv <- state$schema_results[[paste0(id, "/", name)]]
  kc <- sv$key_col
  if (is.null(sv) || is.null(kc) || is.na(kc) || !kc %in% names(df)) return(TRUE)
  cleaned <- tryCatch(extract_data_list(state$norm)[[id]][[name]], error = function(e) NULL)
  if (isTRUE(.meta_id_renumbered(df, cleaned, kc))) return(TRUE)
  k <- trimws(as.character(df[[kc]]))
  !anyNA(k) && all(nzchar(k)) && !anyDuplicated(k)
}

# The schema records of a sheet whose key repeats, put on the rows that hold the
# value they name: each record is replaced by one on every row whose cell in its
# column is that value, and a record whose value is found nowhere (or names no
# value) is left out, since its row would be a guess. Other records are as they
# were.
#' @noRd
.yf_place_by_value <- function(rec, text) {
  if (!nrow(rec)) return(rec)
  sch <- startsWith(as.character(rec$flag_code), "SCHEMA_") & !is.na(rec$row)
  if (!any(sch)) return(rec)
  ci <- .yf_col_index(names(text), rec$column)
  tok <- tolower(trimws(.yf_quoted(rec$detail)))
  # The rows holding each value, once per column (a sheet of thousands of rows
  # has hundreds of records).
  rows_of <- lapply(stats::setNames(unique(stats::na.omit(ci)), unique(stats::na.omit(ci))),
                    function(j) split(seq_len(nrow(text)), tolower(trimws(text[[j]]))))
  hold <- lapply(which(sch), function(i) {
    if (is.na(ci[i]) || is.na(tok[i])) return(integer(0))
    as.integer(rows_of[[as.character(ci[i])]][[tok[i]]])
  })
  src <- which(sch)
  n_hold <- lengths(hold)
  moved <- rec[rep(src, n_hold), , drop = FALSE]
  moved$row <- as.integer(unlist(hold, use.names = FALSE))
  out <- rbind(rec[!sch, , drop = FALSE], moved)
  out <- out[!duplicated(paste(out$row, out$column, out$flag_code, out$severity, out$detail,
                               sep = "\r")), , drop = FALSE]
  rownames(out) <- NULL
  out
}

# The sheets whose findings the tab does not show, for now, by canonical sheet
# name. The Findings tab and the report never show them: translate_errors keeps
# the per-column findings of METADATA and PEOPLE only, so a tint or an outline
# here would point at something the submitter is told nothing about. The sheets
# themselves are still shown as sent. This is the one place that leaves them out:
# remove a name from this vector, or empty it, and the findings of that sheet are
# marked, listed and counted like those of any other sheet.
.YF_HIDDEN_FINDING_SHEETS <- c("VEGETATION_METADATA", "VEGETATION_DATA", "SPECIES_DETAILS")

# No findings: the frame of the payload's findings with no rows.
#' @noRd
.yf_no_findings <- function() {
  out <- data.frame(sheet = character(0), canon = character(0), row = integer(0),
                    excel_row = integer(0), sev = character(0), column = character(0),
                    code = character(0), text = character(0), built = logical(0),
                    stringsAsFactors = FALSE)
  out$cols <- list()
  out$show <- list()
  out$show_all <- logical(0)
  out
}

# Everything the tab needs for one dataset: the sheets as sent (the workbook's
# data sheets, time series sheets left out), each with the marks per row, and the
# findings that sit on a row. A dataset the check loaded no sheet of gives a
# payload with no sheets and unread = TRUE, which the tab says.
#
# sheets[[name]]: name, canon, n (rows), data (every column as text), excel
#   (the Excel row of each row, or NULL), excel_why (when excel is NULL:
#   "not_excel" for a file that is not an Excel file, "untraced" for an Excel
#   sheet whose rows could not be traced), tint (the _MAX_SEVERITY_ of each row,
#   "" for none), cells (row, col, sev: the cell a finding names), n_flagged.
# findings: sheet (as sent), canon, row (a row of the sheet as loaded), excel_row
#   (NA without Excel rows), sev (CRITICAL, MAJOR, MINOR, ADJUSTED), column, code, text,
#   cols (a list: the positions of the columns the finding names in the sheet as sent;
#   several for a location finding, none for a finding of the whole row).
#' @noRd
.yf_payload <- function(state, id, pr = NULL) {
  t0 <- Sys.time()
  sheets <- state$norm_orig[[id]]
  if (is.null(sheets) || !length(sheets))
    return(structure(list(id = id, sheets = list(), findings = .yf_no_findings(), unread = TRUE),
                     secs = 0))
  if (is.null(pr)) pr <- .yf_per_row(state, id)
  # The sheets after the clean step, which is what the checks read. The lines of
  # the "What we found" column take the measurement, the unit or the height from
  # them.
  cleaned_all <- tryCatch(extract_data_list(state$norm)[[id]], error = function(e) NULL)
  paths <- as.character(state$paths %||% character(0))
  # With no Excel file among the run's files there are no Excel rows to give
  # (a csv, parquet or ods file).
  not_excel <- length(paths) > 0L && !any(tolower(tools::file_ext(paths)) %in% c("xlsx", "xls"))
  shown <- list(); finds <- list()
  for (nm in names(sheets)) {
    df <- sheets[[nm]]
    if (!is.data.frame(df) || !nrow(df)) next
    # The review workbook leaves these out, because of Excel's row limit and the
    # time it takes to write them.
    if (.looks_like_timeseries(df, sheet_name = nm)) next
    n <- nrow(df)
    txt <- .yf_chr(df)
    # The records that sit on a row of this sheet, selected the way the review
    # workbook does it. Where the sheet's key cannot say which row a record is
    # on, the record is placed on the row that holds the value it names.
    ok <- pr$sheet == nm & !is.na(pr$row) & pr$row >= 1L & pr$row <= n
    rec <- pr[ok, , drop = FALSE]
    if (.canonical_sheet_name(nm) %in% .YF_HIDDEN_FINDING_SHEETS) rec <- rec[0, , drop = FALSE]
    if (nrow(rec) && !.yf_key_names_row(state, id, nm, df)) rec <- .yf_place_by_value(rec, txt)
    # The review workbook's own marks: _MAX_SEVERITY_ (an Adjusted finding alone
    # tints nothing). They are computed on a stand-in data frame with one
    # column, so that the sheet is not copied.
    aug <- .augment_sheet_with_flags(data.frame(.x = seq_len(n)), nm, rec)
    tint <- as.character(aug[["_MAX_SEVERITY_"]])
    excel <- .yf_excel_rows(paths, nm, df)
    # The columns of the sheet a record names: one, or several for a location
    # finding ("Latitude, Longitude").
    rcols <- lapply(as.character(rec$column), function(cn) .yf_record_cols(names(df), cn))
    cells <- if (nrow(rec)) {
      nc <- lengths(rcols)
      ca <- data.frame(row = rep(as.integer(rec$row), nc), col = as.integer(unlist(rcols)),
                       sev = rep(vapply(rec$severity, function(s) .severity_bucket(s) %||% NA_character_,
                                        character(1), USE.NAMES = FALSE), nc),
                       stringsAsFactors = FALSE)
      ca <- ca[!is.na(ca$col) & !is.na(ca$sev), , drop = FALSE]
      # The worst finding of a cell names its outline.
      if (nrow(ca)) {
        ca$rank <- match(ca$sev, .SEVERITY_LEVELS)
        ca <- ca[order(ca$rank), , drop = FALSE]
        ca <- ca[!duplicated(paste(ca$row, ca$col)), c("row", "col", "sev"), drop = FALSE]
      }
      ca
    } else data.frame(row = integer(0), col = integer(0), sev = character(0),
                      stringsAsFactors = FALSE)
    shown[[nm]] <- list(
      name = nm, canon = .canonical_sheet_name(nm), n = n,
      data = txt, excel = excel,
      excel_why = if (!is.null(excel)) NULL else if (not_excel) "not_excel" else "untraced",
      tint = tint, cells = cells, n_flagged = length(unique(rec$row)))
    if (nrow(rec)) {
      # The line of each record. Where the line cannot be built, the record
      # keeps the text it had before, and such records are counted
      # (.yf_fallbacks).
      k <- .yfl_context(state, id, nm, txt, if (is.list(cleaned_all)) cleaned_all[[nm]] else NULL)
      line <- .yf_lines(rec, k)
      fr <- data.frame(
        sheet = nm, canon = .canonical_sheet_name(nm), row = as.integer(rec$row),
        excel_row = if (!is.null(excel)) excel[as.integer(rec$row)] else NA_integer_,
        sev = vapply(rec$severity, function(s) .severity_bucket(s) %||% NA_character_,
                     character(1), USE.NAMES = FALSE),
        column = as.character(rec$column), code = as.character(rec$flag_code),
        text = ifelse(is.na(line), .yf_row_text(rec$flag_code, rec$detail), line),
        built = !is.na(line), stringsAsFactors = FALSE)
      fr$cols <- rcols
      # The columns "This finding" shows besides the ones the finding names: for a
      # repeated identifier, those where its rows differ (the card's "with different
      # Site_id, Elevation, ..."), or every column when they are not known.
      fr$show <- rep(list(integer(0)), nrow(fr))
      fr$show_all <- rep(FALSE, nrow(fr))
      for (i in which(fr$code == "CROSSREF_DUPLICATE_KEY")) {
        case <- .yfl_dup_case(k, fr$row[i])
        if (is.null(case)) fr$show_all[i] <- TRUE
        else fr$show[[i]] <- as.integer(stats::na.omit(.yf_col_index(names(df), case$differ)))
      }
      finds[[nm]] <- fr
    }
  }
  findings <- if (length(finds)) do.call(rbind, unname(finds)) else .yf_no_findings()
  rownames(findings) <- NULL
  structure(list(id = id, sheets = shown, findings = findings),
            secs = as.numeric(difftime(Sys.time(), t0, units = "secs")),
            fallbacks = .yf_fallbacks(findings))
}


# ---- which rows a card means --------------------------------------------------

# Returns the findings of `yf` that one card of the Findings tab stands for, as
# a data frame (possibly with no rows). A finding belongs to the card when it
# has the card's code and severity and sits on the card's sheet (the canonical
# sheet name used by the report). It must also have the card's column, with case
# and punctuation ignored. The column is not compared in three cases, because
# the card and the findings are written by different steps. A card with no
# column stands for the finding as a whole. A finding of the whole row (no
# column) belongs to a card of any column. For the codes in
# .YF_CARD_COLUMN_LOOSE the card names its column differently from its findings,
# e.g., a location card says "Latitude/Longitude", while its findings name the
# columns the file has.
#
# If a card in the timeseries section has no finding on its own sheet, it takes
# the matching findings from any sheet. An example is the pairs of sensors with
# the same measurements: they are on that card, but their rows are on the
# Metadata sheet. The same goes for the codes in .YF_CARD_ON_OTHER_SHEET, whose
# cards sit under another sheet than the one their rows are on.
#' @noRd
.yf_card_findings <- function(yf, sheet, code, column, severity) {
  f <- yf$findings
  if (is.null(f) || !nrow(f)) return(f[0, , drop = FALSE])
  nz <- function(x) { x <- as.character(x); x[is.na(x)] <- ""; x }
  col_card <- normalise_colname(nz(column))
  col_rec <- normalise_colname(nz(f$column))
  sev_card <- .severity_bucket(severity)
  loose <- isTRUE(code %in% .YF_CARD_COLUMN_LOOSE)
  keep <- f$code == code & (is.na(sev_card) | f$sev == sev_card) &
    (loose | !nzchar(col_card) | !nzchar(col_rec) | col_rec == col_card)
  canon <- .canonical_sheet_name(sheet)
  here <- keep & f$canon == canon
  if (!any(here) && (identical(canon, "TIMESERIES") || isTRUE(code %in% .YF_CARD_ON_OTHER_SHEET)))
    here <- keep
  f[here, , drop = FALSE]
}

# The findings whose card is listed under one sheet (the METADATA sheet of
# _FLAGS.csv) while their rows are on another (People). Such a card takes the
# records of the sheet the rows are on.
.YF_CARD_ON_OTHER_SHEET <- c("PEOPLE_LINKAGE_AUTOFILLED", "PEOPLE_LINKAGE_RECOVERED",
                             "CROSSREF_SURVEY_ID_PEOPLE_NOT_IN_META",
                             "CROSSREF_PEOPLE_META_ID_INVALID")

# The findings whose card names its column differently from its records, so the
# column is not compared: the code and severity say which card it is. The location
# findings (their card says "Latitude/Longitude", the records the columns the file
# has), the two corrections of a coordinate, the dates (the card says "START_DATE /
# END_DATE", the records the date columns) and the repeated identifier (the card
# names no column, the records the identifier and the Sensor_code).
.YF_CARD_COLUMN_LOOSE <- c("GEO_RANGE_VIOLATION", "GEO_LATLON_SWAP", "GEO_COUNTRY_MISMATCH",
                           "GEO_SPATIAL_OUTLIER", "GEO_DECIMAL_ADJUSTED", "GEO_SWAP_ADJUSTED",
                           "DATE_ORDER_INVALID", "METADATA_DATE_TS_MISMATCH",
                           "CROSSREF_DUPLICATE_KEY")

# The link under a card: "Show these 2 rows in your file", or NULL when the
# finding has no row on a sheet shown (a finding of the whole sheet or file, of
# a column, or of the time series). The link carries its finding as a key
# (.yf_key), which the server reads back with .yf_unkey.
#' @noRd
.yf_card_link <- function(yf, sheet, code, column, severity) {
  if (is.null(yf)) return(NULL)
  f <- .yf_card_findings(yf, sheet, code, column, severity)
  n <- length(unique(paste(f$sheet, f$row)))
  if (!n) return(NULL)
  shiny::tags$a(class = "yf-link", href = "#",
                `data-yf` = .yf_key(sheet, code, column, severity),
                shiny::icon("table-list"), " ", .yf_link_text(n))
}

# A card's finding as one string for a data attribute, and back.
#' @noRd
.yf_key <- function(sheet, code, column, severity) {
  p <- function(x) { x <- as.character(x); if (!length(x) || is.na(x)) "" else x }
  utils::URLencode(paste(p(sheet), p(code), p(column), p(severity), sep = "|"),
                   reserved = TRUE)
}
#' @noRd
.yf_unkey <- function(key) {
  parts <- strsplit(utils::URLdecode(as.character(key)), "|", fixed = TRUE)[[1]]
  parts <- c(parts, rep("", 4L - length(parts)))
  stats::setNames(as.list(parts[1:4]), c("sheet", "code", "column", "severity"))
}


# ---- the tab ------------------------------------------------------------------

# The tab itself, placed in app_ui.R directly after Findings: a title, the
# one-time styles and script, and the places the server fills.
#' @noRd
.yf_nav_panel <- function() {
  bslib::nav_panel(
    title = .YF_TAB, value = .YF_TAB,
    shiny::tags$style(shiny::HTML(.yf_css())),
    shiny::tags$script(shiny::HTML(.yf_js())),
    shiny::uiOutput("yf_panel"))
}

# Colours come from the app's own severity variables (--sev-*), which switch
# with the theme, so the light and dark themes need no rules of their own here.
#
# A row is coloured through two CSS variables on its <tr>: --yf-tint for the
# background and --yf-bar for the bar at the start of the row. One rule per
# state of the row is therefore enough, with no copy per severity. The selected
# row also gets a blue border. There are no stripes (the table has no stripe
# class, and every cell sets its own shadow) and no hover colour, which would
# cover the tint. The selected row keeps its tint and its dark text, because
# DataTables' own style for a selected row paints it blue with white text.
#
# The columns kept on the left (FixedColumns, which uses a sticky position) need
# a background of their own, because the cells that scroll sideways pass under
# them. A fixed cell is therefore the page's own background with the row's tint
# laid over it (the tints of the dark theme are see-through).
#' @noRd
.yf_css <- function() paste(
  # The link under a card sits on the line of "How to fix" while that is closed
  # (a browser without :has() puts it on the line below).
  ".flagx>details.fixx:has(+.yf-link):not([open]){display:inline-block;margin-right:20px;vertical-align:top;}",
  ".flagx>.yf-link{display:inline-block;vertical-align:top;margin:9px 0 2px;font-size:.8rem;",
  "font-weight:600;white-space:nowrap;cursor:pointer;}",
  # The link under a card to its plots on the Timeseries findings tab (app_ui.R)
  # follows the first link. The gap between the two is a right margin on the
  # first, so that it does not look like an indent when the second link wraps
  # onto the next line.
  ".flagx>.yf-link:has(+.ts-link){margin-right:20px;}",
  # The severity pills (the small coloured labels), in the severity's own
  # colours. The border keeps the pill visible on a row with the same tint.
  ".yf-pill{display:inline-block;font-size:.72rem;font-weight:600;line-height:1.45;padding:1px 9px;",
  "border-radius:999px;border:1px solid currentColor;white-space:nowrap;}",
  ".yf-pill.crit{background:var(--sev-crit-bg);color:var(--sev-crit-fg);}",
  # Major's text is the darker amber of the app's filled Major button, so it reaches
  # 4.5:1 on its pill (the paler amber of --sev-major-fg is 4.0:1 in the light theme).
  ".yf-pill.major{background:var(--sev-major-bg);color:var(--sev-major-solid);}",
  ".yf-pill.minor{background:var(--sev-minor-bg);color:var(--sev-minor-fg);}",
  ".yf-pill.adjusted{background:var(--sev-adjusted-bg);color:var(--sev-adjusted-fg);}",
  ".yf-more{margin-left:7px;font-size:.75rem;color:var(--bs-secondary-color);white-space:nowrap;}",
  ".yf-empty{font-style:italic;color:var(--bs-secondary-color);}",
  ".yf-tag{margin-left:7px;padding:0 6px;font-size:.7rem;white-space:nowrap;border-radius:4px;",
  "border:1px solid var(--bs-border-color);color:var(--bs-secondary-color);}",
  # The table: the tint and the bar of a row, and the selection border. The
  # border is the app's primary blue. In the dark theme that blue is as dark as
  # the page (a contrast of 1.3:1), so there the border is the app's lighter
  # blue for dark surfaces (4.3:1).
  "#yf_table{--yf-sel:var(--bs-primary);}",
  "[data-bs-theme=dark] #yf_table{--yf-sel:var(--bs-primary-text-emphasis);}",
  "#yf_table tr.yf-row-crit{--yf-tint:var(--sev-crit-bg);--yf-bar:var(--sev-crit-fg);}",
  "#yf_table tr.yf-row-major{--yf-tint:var(--sev-major-bg);--yf-bar:var(--sev-major-fg);}",
  "#yf_table tr.yf-row-minor{--yf-tint:var(--sev-minor-bg);--yf-bar:var(--sev-minor-fg);}",
  "#yf_table table.dataTable>tbody>tr[class*='yf-row-']>td{background-color:var(--yf-tint)!important;}",
  # A bar in the severity colour at the start of a tinted row, so that the three
  # severities can be told apart where the tint alone is faint (in the dark
  # theme).
  "#yf_table table.dataTable>tbody>tr>td{box-shadow:none!important;}",
  "#yf_table table.dataTable>tbody>tr>td:first-child{box-shadow:inset 4px 0 0 var(--yf-bar,transparent)!important;}",
  # The selected row: its own tint and dark text, a 2px border in the primary blue
  # all round it, and the bar still at the start (inside the border).
  "#yf_table table.dataTable>tbody>tr.selected>td{color:var(--bs-body-color)!important;",
  "box-shadow:inset 0 2px 0 0 var(--yf-sel),inset 0 -2px 0 0 var(--yf-sel)!important;}",
  "#yf_table table.dataTable>tbody>tr.selected>td:first-child{",
  "box-shadow:inset 2px 0 0 0 var(--yf-sel),inset 6px 0 0 0 var(--yf-bar,transparent),",
  "inset 0 2px 0 0 var(--yf-sel),inset 0 -2px 0 0 var(--yf-sel)!important;}",
  "#yf_table table.dataTable>tbody>tr.selected>td:last-child{",
  "box-shadow:inset -2px 0 0 0 var(--yf-sel),inset 0 2px 0 0 var(--yf-sel),",
  "inset 0 -2px 0 0 var(--yf-sel)!important;}",
  # The columns kept on the left: an opaque ground, the row's tint over it, and a thin
  # edge where the other columns pass under. Later than the rules above so it wins.
  "#yf_table table.dataTable>tbody>tr>td.dtfc-fixed-start,#yf_table table.dataTable>tbody>tr>td.dtfc-fixed-left{",
  "background-color:var(--bs-body-bg)!important;",
  "background-image:linear-gradient(var(--yf-tint,transparent),var(--yf-tint,transparent))!important;}",
  "#yf_table table.dataTable>thead>tr>th.dtfc-fixed-start,#yf_table table.dataTable>thead>tr>th.dtfc-fixed-left{",
  "background-color:var(--bs-body-bg)!important;}",
  "#yf_table .dtfc-left-top-blocker,#yf_table .dtfc-left-bottom-blocker{background-color:var(--bs-body-bg)!important;}",
  "#yf_table table.dataTable .yf-fixed-edge{border-right:1px solid var(--bs-border-color)!important;}",
  # The keyboard focus: a dashed line along the top and the bottom of the row, inside the
  # selection border. It is drawn on each cell, since the cells kept on the left sit over
  # a ring drawn on the row. The row's tint stays under the lines.
  "#yf_table table.dataTable>tbody>tr:focus{outline:none;}",
  "#yf_table table.dataTable>tbody>tr:focus-visible>td{",
  "background-image:repeating-linear-gradient(90deg,var(--bs-body-color) 0 6px,transparent 6px 10px),",
  "repeating-linear-gradient(90deg,var(--bs-body-color) 0 6px,transparent 6px 10px),",
  "linear-gradient(var(--yf-tint,transparent),var(--yf-tint,transparent))!important;",
  "background-size:100% 2px,100% 2px,100% 100%!important;",
  "background-position:0 4px,0 calc(100% - 4px),0 0!important;background-repeat:no-repeat!important;}",
  "#yf_table td.yf-cell-crit{outline:2px solid var(--sev-crit-fg);outline-offset:-2px;}",
  "#yf_table td.yf-cell-major{outline:2px solid var(--sev-major-fg);outline-offset:-2px;}",
  "#yf_table td.yf-cell-minor{outline:2px solid var(--sev-minor-fg);outline-offset:-2px;}",
  "#yf_table td.yf-cell-adjusted{outline:2px solid var(--sev-adjusted-fg);outline-offset:-2px;}",
  "#yf_table td.yf-rowno{font-variant-numeric:tabular-nums;color:var(--bs-secondary-color);}",
  "#yf_table td.yf-finding{white-space:nowrap;}",
  ".yf-controls{display:flex;flex-wrap:wrap;align-items:flex-end;gap:4px 24px;}",
  ".yf-controls .shiny-input-container{width:auto;margin-bottom:.5rem;}",
  # The line over the control in a card's view, and the control: one group of three
  # radio buttons drawn as joined buttons (Bootstrap's btn-check). The chosen one is
  # filled with the blue of the selected row, so it reads in both themes.
  ".yf-fromcard{margin:2px 0 6px;font-size:.85rem;color:var(--bs-secondary-color);overflow-wrap:anywhere;}",
  ".yf-scope{--yf-sel:var(--bs-primary);--yf-sel-fg:#fff;margin:2px 0 10px;max-width:100%;flex-wrap:wrap;}",
  "[data-bs-theme=dark] .yf-scope{--yf-sel:var(--bs-primary-text-emphasis);--yf-sel-fg:#0d1823;}",
  ".yf-scope>.btn{--bs-btn-padding-y:.3rem;--bs-btn-padding-x:.9rem;--bs-btn-font-size:.85rem;",
  "color:var(--bs-body-color);background-color:transparent;border-color:var(--bs-border-color);}",
  ".yf-scope>.btn:hover{background-color:var(--bs-tertiary-bg);color:var(--bs-body-color);}",
  ".yf-scope>.btn-check:checked+.btn,.yf-scope>.btn-check:checked+.btn:hover{",
  "background-color:var(--yf-sel);border-color:var(--yf-sel);color:var(--yf-sel-fg);}",
  ".yf-scope>.btn-check:focus-visible+.btn{outline:2px solid var(--bs-body-color);outline-offset:2px;box-shadow:none;}",
  ".yf-detail{margin-top:14px;}",
  ".yf-detail h6{margin-bottom:8px;overflow-wrap:anywhere;}",
  ".yf-detail td,.yf-detail th{vertical-align:top;font-size:.85rem;}",
  ".yf-detail td.yf-sevcell{white-space:normal;}",
  ".yf-detail td.yf-sevcell .yf-tag{display:inline-block;margin:2px 0 0 7px;}",
  ".yf-detail td.yf-valcell{min-width:6rem;overflow-wrap:anywhere;}",
  # The links of a finding sit side by side, each in one piece, and wrap under each other
  # when the window is narrow.
  ".yf-detail td.yf-fixcell .yf-links{display:flex;flex-wrap:wrap;gap:2px 14px;align-items:baseline;}",
  ".yf-detail td.yf-fixcell .yf-links>*{white-space:nowrap;}",
  # The links of a finding: "How to fix" is a button that looks like the app's links.
  ".yf-detail .yf-fix{display:inline;padding:0;border:0;background:none;font:inherit;font-weight:600;",
  "color:var(--bs-link-color);text-decoration:underline;cursor:pointer;}",
  ".yf-detail .yf-fix:hover{color:var(--bs-link-hover-color);}",
  ".yf-detail .yf-fix::after{content:' \\25BE';text-decoration:none;display:inline-block;}",
  ".yf-detail .yf-fix[aria-expanded=true]::after{content:' \\25B4';}",
  ".yf-detail .mebr-geo-link{font-weight:600;}",
  # The card folded out under a finding: the Findings tab's own card, set in a quiet box.
  ".yf-detail tr.yf-fold>td{padding:0 0 10px;border-top:0;}",
  ".yf-detail tr.yf-fold .flagx{margin:2px 0 0;padding:10px 14px;border:1px solid var(--bs-border-color);",
  "border-radius:6px;background:var(--bs-body-bg);}",
  ".yf-detail tr.yf-fold .flagx-where,.yf-detail tr.yf-fold .flagx-issue{font-size:.85rem;}",
  ".yf-other{margin:2px 0 4px;font-size:.85rem;}",
  ".yf-other a{font-weight:600;cursor:pointer;}",
  collapse = "\n")

# The page's own script for the tab.
#   * One delegated click handler for every link under a card tells the server
#     which finding was meant (Shiny input yf_show). Once the server has
#     switched the tab and the table is drawn, the handler puts the tab names at
#     the top of the screen (__yfLand). That way the reader sees where they are,
#     with the line over the control and the selected row below. The tab itself
#     is switched by the server (nav_select).
#   * The control over the table (radio buttons): its choice goes to the server
#     (Shiny input yf_scope), and the page is held where it is while the table is
#     drawn again (__yfHold): the old table goes first, so the page would be shorter
#     for a moment and the browser would move it up.
#   * "How to fix" under a finding: a button that folds the card's text out in the
#     row below it, one at a time (aria-expanded, aria-controls).
#   * After each draw of the table (__yfAfter, the table's callback): the selected
#     row is brought into view in the table, and in the whole-sheet view the table
#     is moved sideways to the column of the finding the card came from.
#   * The keyboard of the table: a row takes focus (one row at a time, tabindex 0),
#     Enter or Space selects it, and the arrow keys move to the next or previous row
#     and select it.
#' @noRd
.yf_js <- function() paste(
  "window.__yfReduced=function(){return !!(window.matchMedia&&matchMedia('(prefers-reduced-motion: reduce)').matches);};",
  # Wait for the tab to be shown and the table of click n to be drawn, then scroll.
  "window.__yfLand=function(n){var tries=0;",
  "(function go(){",
  "var nav=document.getElementById('details_tabs');",
  "var on=document.querySelector('#details_tabs a[data-value=\"Your file\"].active,#details_tabs button[data-value=\"Your file\"].active');",
  "if(nav&&on&&window.__yfDrawn===n){",
  # A moment for the table to settle in its place (a timer, not an animation frame,
  # which a window in the background never gets).
  "setTimeout(function(){",
  "try{nav.scrollIntoView({block:'start',behavior:window.__yfReduced()?'auto':'smooth'});}catch(x){nav.scrollIntoView();}",
  "},120);",
  # The table finishes its layout after it is drawn, which can move the page a little:
  # twice more, only if the tab names are no longer at the top.
  "var again=function(){var sc=window.__yfScroller(nav);",
  "var top=nav.getBoundingClientRect().top-(sc?sc.getBoundingClientRect().top:0);",
  "if(Math.abs(top)>3){try{nav.scrollIntoView({block:'start',behavior:'auto'});}catch(x){}}};",
  "setTimeout(again,900);setTimeout(again,1800);return;}",
  "if(tries++<80)setTimeout(go,80);",
  "})();};",
  # Keep the page where it is while the table and the panel are drawn again.
  # The page scrolls inside the app's main area (the layout is as tall as the window),
  # not always the window itself: the scroller is the nearest ancestor that scrolls.
  "window.__yfScroller=function(el){for(var p=el.parentElement;p;p=p.parentElement){",
  "var o=getComputedStyle(p).overflowY;",
  "if((o==='auto'||o==='scroll')&&p.scrollHeight>p.clientHeight)return p;}return null;};",
  "window.__yfHold=function(){",
  "var b=document.getElementById('yf_body');if(!b)return;",
  "var sc=window.__yfScroller(b),done=false;",
  "var y=sc?sc.scrollTop:window.pageYOffset,x=window.pageXOffset;",
  "b.style.minHeight=b.offsetHeight+'px';",
  "var rel=function(){if(done)return;done=true;b.style.minHeight='';",
  "if(sc){if(Math.abs(sc.scrollTop-y)>1)sc.scrollTop=y;}",
  "else if(Math.abs(window.pageYOffset-y)>1)window.scrollTo(x,y);};",
  "if(window.jQuery){jQuery(document).one('shiny:idle',function(){setTimeout(rel,150);});}",
  "setTimeout(rel,6000);};",
  "document.addEventListener('change',function(e){var t=e.target;",
  "if(!t||t.name!=='yf_scope_pick')return;",
  "window.__yfHold();",
  "if(window.Shiny&&Shiny.setInputValue)Shiny.setInputValue('yf_scope',t.value,{priority:'event'});});",
  "if(window.jQuery)jQuery(document).on('change','#yf_sheet',function(){window.__yfHold();});",
  "document.addEventListener('click',function(e){",
  "var el=e.target;if(!el||!el.closest)return;",
  # "How to fix": fold the card out under the finding, closing any other.
  "var fx=el.closest('.yf-fix');",
  "if(fx){e.preventDefault();",
  "var open=fx.getAttribute('aria-expanded')==='true',box=fx.closest('.yf-detail');",
  "if(box){var all=box.querySelectorAll('.yf-fix[aria-expanded=\"true\"]');",
  "for(var i=0;i<all.length;i++){all[i].setAttribute('aria-expanded','false');",
  "var r0=document.getElementById(all[i].getAttribute('aria-controls'));if(r0)r0.hidden=true;}}",
  "if(!open){fx.setAttribute('aria-expanded','true');",
  "var r1=document.getElementById(fx.getAttribute('aria-controls'));if(r1)r1.hidden=false;}",
  "return;}",
  # A link under a card on the Findings tab.
  "var a=el.closest('a.yf-link');if(!a)return;",
  "e.preventDefault();",
  "window.__myf=(window.__myf||0)+1;var n=window.__myf;",
  "if(window.Shiny&&Shiny.setInputValue)",
  "Shiny.setInputValue('yf_show',{key:a.getAttribute('data-yf'),n:n},{priority:'event'});",
  "window.__yfLand(n);",
  "});",
  # After a draw of the table: the selected row in view, and the column of the finding.
  "window.__yfAfter=function(api,n,focusCol,fixed){",
  "window.__yfDrawn=n;",
  "var go=function(){",
  "var wrap=api.table().container(),sb=wrap.querySelector('.dataTables_scrollBody');if(!sb)return;",
  "try{api.columns.adjust();}catch(x){}",
  "var tr=sb.querySelector('tbody tr.selected');",
  "if(tr){var tb=tr.getBoundingClientRect(),bb=sb.getBoundingClientRect();",
  "if(tb.top<bb.top||tb.bottom>bb.bottom)sb.scrollTop+=(tb.top-bb.top)-(sb.clientHeight-tb.height)/2;}",
  "var row=sb.querySelector('tbody tr');",
  "if(focusCol>=0&&row&&row.children[focusCol]){",
  "var w=0;for(var j=0;j<fixed&&j<row.children.length;j++)w+=row.children[j].offsetWidth;",
  "sb.scrollLeft=Math.max(0,row.children[focusCol].offsetLeft-w-8);}",
  # The last kept column gets an edge, so it is clear where the others pass under it.
  "var cells=wrap.querySelectorAll('tr');",
  "for(var k=0;k<cells.length;k++){var c=cells[k].children[fixed-1];if(c)c.classList.add('yf-fixed-edge');}",
  "};",
  "go();setTimeout(go,150);};",
  # The rows are DataTables rows: the DT package selects a row on its mousedown, so
  # the keys send that event to a row that is not selected yet.
  "window.__yfPick=function(tr){if(!tr||tr.classList.contains('selected'))return;",
  "tr.dispatchEvent(new MouseEvent('mousedown',{bubbles:true,cancelable:true,view:window}));};",
  "window.__yfFocus=function(tr){var rows=tr.parentNode.children;",
  "for(var i=0;i<rows.length;i++)rows[i].setAttribute('tabindex','-1');",
  "tr.setAttribute('tabindex','0');tr.focus();};",
  "document.addEventListener('keydown',function(e){",
  "var tr=e.target;if(!tr||tr.tagName!=='TR'||!tr.closest||!tr.closest('#yf_table tbody'))return;",
  "var k=e.key;",
  "if(k==='Enter'||k===' '||k==='Spacebar'){e.preventDefault();window.__yfPick(tr);return;}",
  "if(k==='ArrowDown'||k==='ArrowUp'){e.preventDefault();",
  "var nx=k==='ArrowDown'?tr.nextElementSibling:tr.previousElementSibling;",
  "if(nx&&nx.tagName==='TR'&&nx.querySelector('td.dataTables_empty')===null){window.__yfFocus(nx);window.__yfPick(nx);}}",
  "});",
  collapse = "\n")


# ---- what the table shows ---------------------------------------------------------

# The columns that identify a row: the sheet's first column, and
# Raw_data_identifier when the sheet has one (whatever its capitalisation).
#' @noRd
.yf_ident_cols <- function(sheet_names) {
  rdi <- which(tolower(trimws(sheet_names)) == "raw_data_identifier")[1]
  sort(unique(stats::na.omit(c(1L, rdi))))
}

# The values of the identifying columns of one row, for the heading of its findings:
# "meta_id 6, Raw_data_identifier DemoPlot6_Temperature". The column names are the
# file's own; a column with nothing in this row is left out; "" when none has.
#' @noRd
.yf_ident_text <- function(s, row) {
  nm <- names(s$data)
  parts <- vapply(.yf_ident_cols(nm), function(j) {
    v <- s$data[[j]][row]
    if (is.na(v) || !nzchar(trimws(v))) "" else sprintf("%s %s", nm[j], trimws(v))
  }, character(1))
  paste(parts[nzchar(parts)], collapse = ", ")
}

# The columns each finding of `f` names, as a list of positions in the sheet as sent
# (the payload's `cols`; worked out from the column's name for a payload without).
#' @noRd
.yf_f_cols <- function(f, sheet_names) {
  if ("cols" %in% names(f)) return(f$cols)
  lapply(as.character(f$column), function(cn) .yf_record_cols(sheet_names, cn))
}

# Which rows and columns of one sheet the table shows (positions in the sheet as
# loaded). Three scopes, the steps of the control over the table:
#   "this"   the finding of the card a link came from (`ctx`, when it is on this
#            sheet): its rows; the identifying columns and its own column(s), or
#            every column when it has none;
#   "all"    the findings view: the rows with a finding, and the columns with a
#            finding plus the ones that identify each row;
#   "sheet"  every row and every column, the marks on.
# A scope of "this" without a card on this sheet is "all". The identifying columns
# come first in every view, in the file's order among themselves, so they can stay
# fixed on the left with Row and Finding (`fixed` counts them); the rest follow in the
# file's order.
# @return list(rows, cols, narrow, scope, fixed): `narrow` is TRUE for "this".
#' @noRd
.yf_view <- function(yf, sheet, ctx = NULL, scope = "all") {
  s <- yf$sheets[[sheet]]
  nm <- names(s$data)
  f <- yf$findings[yf$findings$sheet == sheet, , drop = FALSE]
  has_ctx <- !is.null(ctx) && identical(ctx$sheet, sheet)
  scope <- if (identical(scope, "this") && has_ctx) "this"
           else if (identical(scope, "sheet")) "sheet" else "all"
  ident <- .yf_ident_cols(nm)
  own <- if (scope == "this") as.integer(ctx$cols) else integer(0)
  cols <- if (scope == "sheet") seq_along(nm)
          else if (scope == "this") { if (length(own)) sort(unique(c(ident, own))) else seq_along(nm) }
          else sort(unique(c(ident, stats::na.omit(unlist(.yf_f_cols(f, nm))))))
  rows <- if (scope == "sheet") seq_len(s$n)
          else if (scope == "this") sort(unique(ctx$rows[ctx$rows >= 1L & ctx$rows <= s$n]))
          else sort(unique(f$row[f$row >= 1L & f$row <= s$n]))
  list(rows = as.integer(rows), cols = as.integer(c(ident, setdiff(cols, ident))),
       narrow = scope == "this", scope = scope, fixed = length(ident))
}

# The marks of the rows shown: what the Finding cell says and the tint of the
# row. The Finding cell gives the severity of the row's worst finding and "+N
# more" for the others. For a row that holds the finding a card link came from
# (`ctx`, given only while "This finding" is the scope), it gives that finding's
# severity and "+N more" for the row's other findings. The tint is the review
# workbook's (`tint0`: the worst Critical, Major or Minor finding; an Adjusted
# finding alone tints nothing). The rows of the card's finding are tinted by
# that finding's severity instead.
# @param f    The findings of the sheet (row names are the findings' own ids).
# @param idx  The rows shown.
# @return list(html, tint), one per row shown.
#' @noRd
.yf_row_marks <- function(f, idx, tint0, ctx = NULL) {
  n <- length(idx)
  pos <- match(f$row, idx)
  ok <- !is.na(pos)
  rk <- match(f$sev, .SEVERITY_LEVELS)
  tot <- tabulate(pos[ok], nbins = n)
  worst <- rep(NA_integer_, n)
  for (r in rev(seq_along(.SEVERITY_LEVELS))) worst[pos[ok & !is.na(rk) & rk == r]] <- r
  sev <- worst
  more <- pmax(tot - 1L, 0L)
  tint <- .yf_sev_class(tint0)
  tint[is.na(tint)] <- ""
  if (!is.null(ctx) && length(ctx$ids)) {
    mine <- ok & as.integer(rownames(f)) %in% ctx$ids
    own_n <- tabulate(pos[mine], nbins = n)
    has <- own_n > 0L
    r0 <- match(ctx$sev, .SEVERITY_LEVELS)
    sev[has] <- r0
    more[has] <- tot[has] - own_n[has]
    tint[has] <- if (!is.na(r0) && .SEVERITY_LEVELS[r0] != "ADJUSTED") .yf_sev_class(ctx$sev) else ""
  }
  cls <- .yf_sev_class(.SEVERITY_LEVELS[sev])
  html <- sprintf("<span class=\"yf-pill %s\">%s</span>%s", cls,
                  .yf_sev_word(.SEVERITY_LEVELS[sev]),
                  ifelse(more > 0L, sprintf("<span class=\"yf-more\">%s</span>", .yf_more_text(more)), ""))
  html[is.na(sev)] <- ""
  list(html = html, tint = tint)
}

# The cells of one sheet's table: Row, Finding, the columns shown, then two hidden
# columns that say how to mark each row (its tint) and its cells (the outlines),
# for the table's createdRow below. Rows are positions in the sheet as loaded.
#' @noRd
.yf_table_frame <- function(s, f, view, ctx = NULL) {
  idx <- view$rows; cols <- view$cols
  d <- s$data[idx, cols, drop = FALSE]
  verified <- !is.null(s$excel)
  rowno <- if (verified) s$excel[idx] else idx
  marks <- .yf_row_marks(f, idx, s$tint[idx], if (isTRUE(view$narrow)) ctx)
  cellmap <- rep("", length(idx))
  if (nrow(s$cells) && length(idx)) {
    pos <- match(s$cells$row, idx)
    cpos <- match(s$cells$col, cols)
    ok <- !is.na(pos) & !is.na(cpos)
    if (any(ok)) {
      # The visible columns are counted from 0: Row, Finding, then the columns shown.
      byrow <- split(sprintf("\"%d\":\"%s\"", cpos[ok] + 1L, .yf_sev_class(s$cells$sev[ok])), pos[ok])
      cellmap[as.integer(names(byrow))] <- vapply(byrow, function(z)
        paste0("{", paste(z, collapse = ","), "}"), character(1))
    }
  }
  out <- cbind(stats::setNames(data.frame(rowno), "Row"),
               stats::setNames(data.frame(marks$html, stringsAsFactors = FALSE), .YF_TEXT$col_finding),
               d, stringsAsFactors = FALSE)
  names(out) <- c("Row", .YF_TEXT$col_finding, names(d))
  out[[".yf_tint"]] <- marks$tint
  out[[".yf_cells"]] <- cellmap
  out
}

# The table for one sheet: searchable, paged, the long cells cut in the display
# with the whole text on hover (as the Data tables tab does), the rows and cells
# marked from the two hidden columns, the column names fixed above a scrolling
# body (scrollY), Row, Finding and the identifying columns fixed on the left
# (FixedColumns), no stripes. A flagged cell with nothing in it says so. Rows take
# focus for the keyboard (see .yf_js).
#
# `selected` is the position in view$rows of the row to select (NA for none); its
# page is the one shown. After each draw the table's callback (.yf_js, __yfAfter)
# brings the selected row into view, and, in the whole-sheet view, moves the table
# sideways to the column of the card's finding. `jump` is the number of the card
# link this table answers, so the page can wait for it (__yfLand).
#' @noRd
.yf_datatable <- function(s, f, view, ctx = NULL, selected = NA_integer_, jump = 0L) {
  fr <- .yf_table_frame(s, f, view, ctx)
  k <- ncol(fr)
  verified <- !is.null(s$excel)
  names_shown <- c(if (verified) .YF_TEXT$col_row else .YF_TEXT$col_data_row,
                   .YF_TEXT$col_finding, names(s$data)[view$cols])
  data_cols <- if (k - 3L >= 2L) seq.int(2L, k - 3L) else integer(0)   # 0-based
  first <- if (length(selected) == 1L && !is.na(selected)) as.integer(selected) else NA_integer_
  page <- 25L
  fixed <- 2L + as.integer(view$fixed %||% 1L)      # Row, Finding, the identifying columns
  # In the whole-sheet view: the column of the card's finding that is not one of
  # the columns kept fixed on the left, as its position among the visible
  # columns, counted from 0.
  focus <- -1L
  if (identical(view$scope, "sheet") && !is.null(ctx) && identical(ctx$sheet, s$name) && length(ctx$cols)) {
    oc <- setdiff(ctx$cols, view$cols[seq_len(view$fixed %||% 1L)])
    at <- match(oc[1], view$cols)
    if (length(oc) && !is.na(at)) focus <- 1L + at
  }
  DT::datatable(
    fr, rownames = FALSE, class = "compact row-border", extensions = "FixedColumns",
    selection = list(mode = "single", target = "row",
                     selected = if (is.na(first)) NULL else first),
    colnames = c(names_shown, "", ""),
    # The Finding column and the two hidden columns carry markup and JSON, which
    # escaping would break.
    escape = c(1L, if (k - 2L >= 3L) seq.int(3L, k - 2L)),
    # (DT wraps the callback in function(table){ ... } itself.)
    callback = DT::JS(sprintf("window.__yfAfter(table,%d,%d,%d);",
                              as.integer(jump %||% 0L), focus, fixed)),
    options = list(
      pageLength = page, scrollX = TRUE, scrollY = "60vh", scrollCollapse = TRUE,
      fixedColumns = list(leftColumns = fixed),
      order = list(list(0L, "asc")),
      displayStart = if (is.na(first)) 0L else as.integer((first - 1L) %/% page * page),
      language = list(emptyTable = .YF_TEXT$no_rows_shown, zeroRecords = .YF_TEXT$no_rows_shown),
      columnDefs = list(
        list(targets = data_cols, render = DT::JS(
          "function(data, type, row, meta){",
          "if(type==='display' && typeof data==='string' && data.length>60){",
          "return '<span title=\"'+String(data).replace(/\"/g,'&quot;')+",
          "'\">'+data.substr(0,60)+'...</span>';}",
          "return data;}")),
        list(targets = 0L, className = "yf-rowno"),
        list(targets = 1L, className = "yf-finding", orderable = FALSE, searchable = FALSE),
        list(targets = c(k - 2L, k - 1L), visible = FALSE, searchable = FALSE)),
      createdRow = DT::JS(sprintf(paste0(
        "function(row, data){",
        "var t=data[%d];if(t)row.classList.add('yf-row-'+t);",
        "var c=data[%d];if(c){var m=JSON.parse(c);",
        "for(var j in m){var td=row.cells[parseInt(j)];if(td){td.classList.add('yf-cell-'+m[j]);",
        "if(!td.textContent.trim())td.innerHTML='<span class=\"yf-empty\">%s</span>';}}}",
        "}"), k - 2L, k - 1L, .YF_TEXT$empty_cell)),
      # One row takes the Tab key: the selected one, else the first.
      drawCallback = DT::JS(
        "function(){var rows=this.api().table().body().querySelectorAll('tr');",
        "var on=-1;for(var i=0;i<rows.length;i++){if(rows[i].classList.contains('selected')){on=i;break;}}",
        "if(on<0)on=0;",
        "for(var i=0;i<rows.length;i++)rows[i].setAttribute('tabindex',i===on?'0':'-1');}")))
}

# The key of the link (.yf_key) of the Findings tab card that a finding is on,
# or NA. `id` is the finding's place in yf$findings. `flags` is the findings
# list the cards are made from, with one row per card (sheet, column, flag_code,
# severity). A card is the right one when the findings it stands for
# (.yf_card_findings) include this finding; cards with the finding's own column
# are tried first.
#' @noRd
.yf_card_for <- function(yf, flags, id) {
  need <- c("sheet", "flag_code", "severity")
  if (is.null(flags) || !is.data.frame(flags) || !nrow(flags) || !all(need %in% names(flags)))
    return(NA_character_)
  f <- yf$findings[id, , drop = FALSE]
  code <- as.character(flags$flag_code)
  cand <- which(!is.na(code) & code == f$code)
  if (!length(cand)) return(NA_character_)
  nz <- function(x) { x <- as.character(x); x[is.na(x)] <- ""; x }
  col <- if ("column" %in% names(flags)) nz(flags$column) else rep("", nrow(flags))
  own <- nzchar(nz(f$column)) & normalise_colname(col[cand]) == normalise_colname(nz(f$column))
  for (i in cand[order(!own)]) {
    got <- .yf_card_findings(yf, flags$sheet[i], code[i], col[i], flags$severity[i])
    if (id %in% as.integer(rownames(got)))
      return(.yf_key(flags$sheet[i], code[i], col[i], flags$severity[i]))
  }
  NA_character_
}

# The card of the Findings tab for a finding's key (.yf_key), built by the same code
# as that card (.flag_card), without the link to the rows, and with its advice open.
# NULL when the findings list has no such card. `flags` is the list the Findings tab
# is made from (sheet, column, flag_code, severity, detail).
#' @noRd
.yf_fold_card <- function(flags, key, levels_info = NULL, flag_context = NULL) {
  need <- c("sheet", "flag_code", "severity")
  if (is.null(flags) || !is.data.frame(flags) || !nrow(flags) || !all(need %in% names(flags)))
    return(NULL)
  k <- .yf_unkey(key)
  if (!"column" %in% names(flags)) flags$column <- NA_character_
  nz <- function(x) { x <- as.character(x); x[is.na(x)] <- ""; x }
  # The card's section of the Findings tab, which is the findings on its sheet,
  # in the order that tab gives them. This way .flag_twins() marks the same
  # twins here as there. Twins are findings with the same column and code.
  sub <- .sort_by_severity(flags[flags$sheet == k$sheet, , drop = FALSE])
  i <- which(sub$flag_code == k$code & nz(sub$column) == k$column &
               as.character(sub$severity) == k$severity)[1]
  if (is.na(i)) return(NULL)
  .flag_card(sub, i, .flag_twins(sub)[i], levels_info, flag_context,
             rows_link = NULL, fix_open = TRUE)
}

# The findings of the selected row, under the table. They have a heading, which
# gives the row, the values of the columns that identify it and the number of
# findings. Below it is a table with the severity, the column, the value as
# sent, what we found, and "How to fix". "How to fix" is a button that folds the
# finding's card out in the row below it (.yf_fold_card), one card at a time. A
# location finding has a second link, to the map. In the view of a card (`ctx`),
# the finding the link came from is listed first, with a tag, and the others
# follow, worst first. Only the first five findings are listed; "Show the other
# N" lists the rest (`all`).
#' @noRd
.yf_row_findings <- function(yf, sheet, row, ctx = NULL, flags = NULL, all = FALSE,
                             levels_info = NULL, flag_context = NULL) {
  fs <- yf$findings
  f <- fs[fs$sheet == sheet & fs$row == row, , drop = FALSE]
  s <- yf$sheets[[sheet]]
  verified <- !is.null(s$excel)
  num <- if (verified) s$excel[row] else row
  ident <- .yf_ident_text(s, row)
  if (!nrow(f)) return(shiny::div(class = "yf-detail",
                                  shiny::tags$h6(.yf_row_heading(num, verified, ident = ident)),
                                  shiny::div(class = "text-muted", .YF_TEXT$row_clean)))
  ids <- as.integer(rownames(f))
  mine <- if (!is.null(ctx) && identical(ctx$sheet, sheet)) ids %in% ctx$ids else rep(FALSE, nrow(f))
  o <- order(!mine, match(f$sev, .SEVERITY_LEVELS))
  f <- f[o, , drop = FALSE]; ids <- ids[o]; mine <- mine[o]
  fcols <- .yf_f_cols(f, names(s$data))
  total <- nrow(f)
  shown <- if (isTRUE(all) || total <= 5L) seq_len(total) else seq_len(5L)
  # One cell's value as sent; "(empty)" for a blank. A finding that names several
  # columns (a location) gives their values in the columns' order, "46.5, 7.9".
  one_value <- function(j) {
    v <- s$data[[j]][row]
    if (is.na(v) || !nzchar(trimws(v))) return(shiny::span(class = "yf-empty", .YF_TEXT$empty_cell))
    if (nchar(v) > 120L) shiny::span(title = v, paste0(substr(v, 1L, 120L), "...")) else v
  }
  value_of <- function(cols) {
    cols <- as.integer(cols)
    if (!length(cols)) return("")
    if (length(cols) == 1L) return(one_value(cols))
    # One string of markup, so no space is drawn before a comma.
    esc <- function(x) htmltools::htmlEscape(x, attribute = TRUE)
    parts <- vapply(cols, function(j) {
      v <- s$data[[j]][row]
      if (is.na(v) || !nzchar(trimws(v)))
        sprintf("<span class=\"yf-empty\">%s</span>", esc(.YF_TEXT$empty_cell))
      else if (nchar(v) > 120L)
        sprintf("<span title=\"%s\">%s...</span>", esc(v), esc(substr(v, 1L, 120L)))
      else esc(v)
    }, character(1))
    shiny::HTML(paste(parts, collapse = ", "))
  }
  rows <- unlist(lapply(shown, function(i) {
    key <- .yf_card_for(yf, flags, ids[i])
    fold_id <- sprintf("yf_fold_%d", i)
    card <- if (!is.na(key)) .yf_fold_card(flags, key, levels_info, flag_context)
    main <- shiny::tags$tr(
      shiny::tags$td(class = "yf-sevcell",
        shiny::span(class = paste("yf-pill", .yf_sev_class(f$sev[i])), .yf_sev_word(f$sev[i])),
        if (mine[i]) shiny::span(class = "yf-tag", .YF_TEXT$this_finding)),
      shiny::tags$td(if (!is.na(f$column[i]) && nzchar(f$column[i])) f$column[i] else ""),
      shiny::tags$td(class = "yf-valcell", value_of(fcols[[i]])),
      shiny::tags$td(f$text[i]),
      shiny::tags$td(class = "yf-fixcell", shiny::div(class = "yf-links",
        if (!is.null(card))
          shiny::tags$button(type = "button", class = "yf-fix", `data-yf` = key,
                             `aria-expanded` = "false", `aria-controls` = fold_id,
                             .YF_TEXT$how_to_fix),
        if (isTRUE(f$code[i] %in% .GEO_ROW_FLAGS)) .geo_tab_link(.YF_TEXT$show_on_map))))
    fold <- if (!is.null(card))
      shiny::tags$tr(id = fold_id, class = "yf-fold", hidden = NA,
                     shiny::tags$td(colspan = 5, card))
    list(main, fold)
  }), recursive = FALSE)
  shiny::div(class = "yf-detail",
    shiny::tags$h6(.yf_row_heading(num, verified, total, ident)),
    # In a box that scrolls sideways if the window is too narrow for the table, so the
    # page itself never does.
    shiny::div(class = "table-responsive", shiny::tags$table(class = "table table-sm",
      shiny::tags$thead(shiny::tags$tr(
        shiny::tags$th(.YF_TEXT$col_severity), shiny::tags$th(.YF_TEXT$col_column),
        shiny::tags$th(.YF_TEXT$col_value), shiny::tags$th(.YF_TEXT$col_what),
        shiny::tags$th(""))),
      shiny::tags$tbody(rows))),
    if (length(shown) < total)
      shiny::div(class = "yf-other",
                 shiny::actionLink("yf_more", .yf_other_text(total - length(shown)))))
}


# ---- the finding a card link came from ---------------------------------------------

# Collects what the view needs to know about the finding a card link came from
# (`key` is the link's key, .yf_key), or returns NULL when the finding has no
# row. The result holds the finding's sheet (as sent), code, and the card's
# column and severity. It also holds `sev`, the severity bucket the rows are
# tinted by, and `rows`, the rows of the sheet that hold the finding, in order.
# `ids` is its places in yf$findings, and `cols` is the columns of the sheet it
# is about (several for a location finding; none means that every column is
# shown).
#' @noRd
.yf_make_ctx <- function(yf, key) {
  k <- .yf_unkey(key)
  f <- .yf_card_findings(yf, k$sheet, k$code, k$column, k$severity)
  if (!nrow(f)) return(NULL)
  sh <- f$sheet[1]
  fs <- f[f$sheet == sh, , drop = FALSE]
  s <- yf$sheets[[sh]]
  nm <- names(s$data)
  # The columns the findings name (outlined) and, for a repeated identifier, the ones
  # where its rows differ (shown, not outlined); every column when those are not
  # known (`show_all`), which is what an empty list of columns means for the view.
  extra <- if ("show" %in% names(fs)) unlist(fs$show) else integer(0)
  cols <- sort(unique(stats::na.omit(c(unlist(.yf_f_cols(fs, nm)), extra,
                                       .yf_record_cols(nm, k$column)))))
  if ("show_all" %in% names(fs) && any(fs$show_all)) cols <- integer(0)
  sev <- .severity_bucket(k$severity)
  list(sheet = sh, key = key, code = k$code, column = k$column, severity = k$severity,
       sev = if (is.na(sev)) fs$sev[1] else sev,
       rows = sort(unique(fs$row)), ids = as.integer(rownames(fs)), cols = as.integer(cols))
}


# ---- the server -------------------------------------------------------------------

# The control over the table: one group of radio buttons, drawn as joined buttons
# (Bootstrap's btn-check), so the arrow keys move within it and a screen reader
# reads, for instance, "This finding (3), selected". `choices` are the steps present
# ("this" only in a card's view), `selected` the one chosen, `counts` a named list of
# row counts.
#' @noRd
.yf_scope_control <- function(choices, selected, counts) {
  btns <- lapply(choices, function(ch) {
    id <- paste0("yf_scope_", ch)
    list(shiny::tags$input(type = "radio", class = "btn-check", name = "yf_scope_pick",
                           id = id, value = ch, autocomplete = "off",
                           checked = if (identical(ch, selected)) NA),
         shiny::tags$label(class = "btn", `for` = id, .yf_scope_label(ch, counts[[ch]])))
  })
  shiny::div(class = "btn-group yf-scope", role = "radiogroup",
             `aria-label` = .YF_TEXT$scope_group, unlist(btns, recursive = FALSE))
}

# The server side of the tab: the panel, the control over the table, the table,
# the row's findings, and the links under the cards. The view is kept in rv, the
# session's reactive state (see "Terms used in the code" in the README). It
# holds rv$yf_ctx, the finding a card link came from or NULL, and rv$yf_scope,
# which is "this", "all" or "sheet", the steps of the control. The selected row
# is kept as a row of the sheet (`picked`), not as a place in the table, so it
# stays selected when the table is drawn again for another scope.
#' @noRd
.yf_server <- function(input, output, session, rv) {
  reset_view <- function() { rv$yf_ctx <- NULL; rv$yf_scope <- "all" }
  picked <- shiny::reactiveVal(NULL)       # list(sheet, row) of the selected row, or NULL
  rendered <- new.env(parent = emptyenv()) # the rows of the table last drawn, for its events
  rendered$rows <- integer(0); rendered$sheet <- NULL

  # A new set of results starts a new view, because the old view belonged to the
  # old results.
  shiny::observeEvent(rv$your_file, { reset_view(); picked(NULL) }, ignoreNULL = FALSE)

  # A link under a card: that finding becomes the view, on its sheet, with its first
  # row selected.
  shiny::observeEvent(input$yf_show, {
    yf <- rv$your_file
    if (is.null(yf)) return()
    ctx <- .yf_make_ctx(yf, input$yf_show$key)
    if (is.null(ctx)) return()
    ctx$n <- as.integer(input$yf_show$n %||% 0L)
    rv$yf_scope <- "this"
    rv$yf_ctx <- ctx
    picked(list(sheet = ctx$sheet, row = ctx$rows[1]))
    shiny::updateSelectInput(session, "yf_sheet", selected = ctx$sheet)
    bslib::nav_select("details_tabs", .YF_TAB, session = session)
  })

  # The control over the table.
  shiny::observeEvent(input$yf_scope, {
    sc <- input$yf_scope
    if (is.character(sc) && length(sc) == 1L && sc %in% c("this", "all", "sheet")) rv$yf_scope <- sc
  })

  # Choosing another sheet resets the view, because the card's finding and the
  # step chosen belong to the previous sheet. A card link also changes the sheet
  # picker, but to the card's own sheet, which keeps the card.
  shiny::observeEvent(input$yf_sheet, {
    ctx <- rv$yf_ctx
    if (!is.null(ctx) && identical(ctx$sheet, input$yf_sheet)) return()
    rv$yf_ctx <- NULL; rv$yf_scope <- "all"; picked(NULL)
  }, ignoreInit = TRUE, priority = 10)   # before the control is drawn again for the sheet

  # The sheet being shown: the picker's, or the first before the picker exists.
  cur_sheet <- shiny::reactive({
    yf <- rv$your_file
    if (is.null(yf) || !length(yf$sheets)) return(NULL)
    sh <- input$yf_sheet
    if (is.null(sh) || !sh %in% names(yf$sheets)) sh <- names(yf$sheets)[1]
    sh
  })

  # The step in force: "This finding" only while a card's finding is on this sheet.
  scope <- shiny::reactive({
    sh <- cur_sheet(); ctx <- rv$yf_ctx
    sc <- rv$yf_scope %||% "all"
    if (identical(sc, "this") && !(!is.null(ctx) && identical(ctx$sheet, sh))) "all" else sc
  })

  # The rows and columns shown.
  view <- shiny::reactive({
    sh <- cur_sheet(); if (is.null(sh)) return(NULL)
    .yf_view(rv$your_file, sh, rv$yf_ctx, scope())
  })

  # The row to select in the table that is drawn: the one that was selected, if it is
  # in this view, else the first. None when nothing was selected (the findings view
  # opens with no row chosen). Reads `picked` without depending on it: a click on a row
  # must not draw the table again.
  target_row <- shiny::reactive({
    v <- view(); sh <- cur_sheet()
    if (is.null(v) || is.null(sh) || !length(v$rows)) return(NA_integer_)
    pk <- shiny::isolate(picked())
    if (is.null(pk) || !identical(pk$sheet, sh)) return(NA_integer_)
    if (pk$row %in% v$rows) as.integer(pk$row) else v$rows[1]
  })
  shiny::observe({
    tr <- target_row(); sh <- shiny::isolate(cur_sheet())
    picked(if (is.na(tr)) NULL else list(sheet = sh, row = tr))
  }, priority = 10)

  # A row chosen (or let go) in the table.
  shiny::observeEvent(input$yf_table_rows_selected, {
    sel <- input$yf_table_rows_selected
    if (!length(sel)) { picked(NULL); return() }
    r <- rendered$rows[sel[1]]
    if (is.na(r) || is.null(rendered$sheet)) return()
    picked(list(sheet = rendered$sheet, row = as.integer(r)))
  }, ignoreNULL = FALSE)

  output$yf_panel <- shiny::renderUI({
    yf <- rv$your_file
    if (is.null(yf)) {
      # After a check with no result for the tab: a rejected file, or a file with no dataset
      # in it (no verdict at all), has no sheets to show and the page's top message says why;
      # any other check that gave nothing is an error on our side.
      return(shiny::helpText(
        if (is.null(rv$verdicts)) .YF_TEXT$before_check
        else if (!length(rv$verdicts) || identical(.worst_verdict(rv$verdicts), "REJECTED"))
          .YF_TEXT$no_read
        else .YF_TEXT$build_error))
    }
    if (isTRUE(yf$unread)) return(shiny::helpText(.YF_TEXT$no_read))
    any_excel <- any(vapply(yf$sheets, function(s) !is.null(s$excel), logical(1)))
    intro <- shiny::p(class = "text-muted",
                      .yf_with_ts_link(if (any_excel || !length(yf$sheets)) .YF_TEXT$intro
                                       else .YF_TEXT$intro_no_excel))
    if (!length(yf$sheets))
      return(shiny::tagList(intro, shiny::helpText(.yf_with_ts_link(.YF_TEXT$no_sheets))))
    shiny::isolate({
      want <- rv$yf_ctx$sheet %||% input$yf_sheet
      if (is.null(want) || !want %in% names(yf$sheets)) want <- names(yf$sheets)[1]
      choices <- stats::setNames(
        names(yf$sheets),
        vapply(yf$sheets, function(s) .yf_sheet_choice(s$name, s$n_flagged,
          hidden = isTRUE(s$canon %in% .YF_HIDDEN_FINDING_SHEETS)), character(1)))
      shiny::tagList(intro,
        shiny::div(class = "yf-controls",
          shiny::selectInput("yf_sheet", .YF_TEXT$sheet_label, choices = choices,
                             selected = want, width = "360px")),
        shiny::uiOutput("yf_bar"),
        shiny::uiOutput("yf_rownote"),
        # The table and the panel under it, held at their height while they are drawn
        # again (.yf_js, __yfHold).
        shiny::div(id = "yf_body",
          shiny::div(id = "yf_table_wrap", class = "dt-wrap", DT::DTOutput("yf_table")),
          shiny::uiOutput("yf_detail")))
    })
  })

  # The line over the control in a card's view, and the control itself. Drawn again
  # for another sheet or another card, not for a click on the control: the choice
  # is read without a dependency, so the focus stays on the radio buttons when the
  # arrow keys move through them.
  output$yf_bar <- shiny::renderUI({
    sh <- cur_sheet(); if (is.null(sh)) return(NULL)
    s <- rv$your_file$sheets[[sh]]
    ctx <- rv$yf_ctx
    has_ctx <- !is.null(ctx) && identical(ctx$sheet, sh)
    chosen <- shiny::isolate(scope())
    counts <- list(this = if (has_ctx) length(ctx$rows) else 0L,
                   all = s$n_flagged, sheet = s$n)
    shiny::tagList(
      if (has_ctx) shiny::div(class = "yf-fromcard",
                              .yf_from_card_text(ctx$code, ctx$column, ctx$sheet)),
      .yf_scope_control(c(if (has_ctx) "this", "all", "sheet"), chosen, counts))
  })

  output$yf_rownote <- shiny::renderUI({
    sh <- cur_sheet(); if (is.null(sh)) return(NULL)
    s <- rv$your_file$sheets[[sh]]
    if (is.null(s$excel))
      shiny::p(class = "text-muted small",
               if (identical(s$excel_why, "not_excel")) .YF_TEXT$not_excel else .YF_TEXT$untraced)
  })

  output$yf_table <- DT::renderDT({
    sh <- cur_sheet(); shiny::req(sh)
    v <- view(); shiny::req(v)
    yf <- rv$your_file
    ctx <- rv$yf_ctx
    rendered$rows <- v$rows; rendered$sheet <- sh
    .yf_datatable(yf$sheets[[sh]], yf$findings[yf$findings$sheet == sh, , drop = FALSE], v,
                  if (v$narrow || identical(v$scope, "sheet")) ctx,
                  selected = match(target_row(), v$rows),
                  jump = ctx$n %||% 0L)
  })

  # "Show the other N" opens the rest of a row's findings; another row, another view.
  more_open <- shiny::reactiveVal(FALSE)
  shiny::observeEvent(list(picked(), cur_sheet(), rv$yf_ctx, rv$your_file),
                      more_open(FALSE), ignoreNULL = FALSE)
  shiny::observeEvent(input$yf_more, more_open(TRUE))

  output$yf_detail <- shiny::renderUI({
    sh <- cur_sheet(); shiny::req(sh)
    v <- view(); shiny::req(v)
    pk <- picked()
    if (is.null(pk) || !identical(pk$sheet, sh) || is.na(pk$row))
      return(shiny::helpText(.YF_TEXT$click_hint))
    .yf_row_findings(rv$your_file, sh, pk$row, ctx = if (v$narrow) rv$yf_ctx, flags = rv$flags,
                     all = more_open(), levels_info = rv$levels_info,
                     flag_context = rv$flag_context)
  })
}
