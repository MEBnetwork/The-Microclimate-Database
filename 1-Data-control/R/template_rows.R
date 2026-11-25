# =============================================================================
# template_rows.R
# The submission template's own example rows. Every version of the submission
# template comes filled in with an example: the Plot3 rows (Achillea millefolium
# and Trifolium repens on the Vegetation data sheet, a Plot3_1 logger with its
# measurements, two example people), the TMS-4 example of the multi-sensor
# versions, "..." placeholder rows and a few notes. Submitters often leave some
# of it in place. Before v0.9.97, the example rows of the vegetation and species
# sheets were then checked and packaged as data.
#
# A row is the template's own only when it is exactly the template's row: every
# cell equals the template's cell, column for column, allowing only what reading
# a file changes (spaces around a value, number formatting, a time of day read
# as a fraction of a day or as "12:00", line endings). A row with any other
# difference, such as one more filled cell or one changed cell, stays data.
#
# The rows are taken from the submission template itself, in every version we
# know: the four published in May 2023 (one sensor or multi-sensor loggers, the
# timeseries in one sheet or one sheet per logger), each as .xlsx, .ods, .csv
# and .txt, and the one the team handed out in July 2026. The template's
# instruction row (row 1 of most sheets) is not listed here:
# detect_instruction_row() finds it. Rows naming the network's own people (the
# May 2023 People examples) are not in the list (template_rows_data.R), so they
# are never left out, since such a row can be real.
#
# Where: in the load phase, strip_instruction_rows() leaves these rows out after
# its instruction-row and free-text passes, and before normalise_structure()
# decides whether a sheet is present or a separate file is a second copy.
# .sheet_data_rows() does not count them either, so the upload panel and the
# loader agree. Each sheet that loses rows gets a transformation record (stage
# drop_template_rows); a sheet that lost example rows also gets the Adjusted
# finding TEMPLATE_EXAMPLE_ROWS_REMOVED, which says how many and which. The
# template's notes, like its instruction row, get no finding.
# =============================================================================


#' The template's placeholder "..." (one character, the horizontal ellipsis).
#' @noRd
.TPL_ELLIPSIS <- intToUtf8(8230L)

#' A column name as the template rows are keyed: letters and digits only,
#' upper-cased ("Time (24h)" -> "TIME24H", "Raw_data_identifier*" ->
#' "RAWDATAIDENTIFIER"), so the header spellings of the template's versions and
#' of a converted file line up.
#' @noRd
.tpl_col_key <- function(nm) {
  toupper(gsub("[^[:alnum:]]+", "", as.character(nm)))
}

#' Is this keyed column a time of day (the timeseries' Time column), where a
#' fraction of a day, "12:00" and a time read as a date-time are one value?
#' @noRd
.tpl_is_time_key <- function(key) {
  startsWith(key, "TIME") & !startsWith(key, "TIMEDIFF") & !startsWith(key, "TIMEZONE")
}

#' A number as one text, whatever way it was written or read: 20, 20.0 and
#' "20" are "20".
#' @noRd
.tpl_num <- function(v, time_col = FALSE) {
  out <- ifelse(is.na(v), NA_character_, as.character(signif(v, 12)))
  if (isTRUE(time_col)) {
    t <- !is.na(v) & v >= 0 & v < 1
    out[t] <- sprintf("T%d", as.integer(round(v[t] * 86400)))
  }
  out
}

#' One column of cells as the comparison reads them: NA for an empty cell,
#' text trimmed (line endings made one), numbers in one form, a time of day as
#' "T<seconds>". `key` is the column's .tpl_col_key().
#' @noRd
.tpl_canon <- function(x, key = "") {
  n <- length(x)
  out <- rep(NA_character_, n)
  if (!n) return(out)
  time_col <- isTRUE(.tpl_is_time_key(key))
  if (inherits(x, "POSIXt")) {
    ok <- !is.na(x)
    day <- format(x[ok], "%Y-%m-%d", tz = "UTC")
    secs <- as.numeric(difftime(x[ok], as.POSIXct(day, tz = "UTC"), units = "secs"))
    # A time-only cell reads as a date-time on Excel's day zero.
    only_time <- day %in% c("1899-12-30", "1899-12-31")
    out[ok] <- ifelse(only_time, sprintf("T%d", as.integer(round(secs))),
                      format(x[ok], "%Y-%m-%d %H:%M:%S", tz = "UTC"))
    return(out)
  }
  if (inherits(x, "Date")) {
    ok <- !is.na(x); out[ok] <- format(x[ok]); return(out)
  }
  if (is.logical(x)) {
    ok <- !is.na(x); out[ok] <- ifelse(x[ok], "TRUE", "FALSE"); return(out)
  }
  if (is.numeric(x) && !inherits(x, "integer64")) return(.tpl_num(as.numeric(x), time_col))
  s <- as.character(x)
  s <- gsub("\r\n?", "\n", s)
  s <- trimws(s)
  s[!is.na(s) & !nzchar(s)] <- NA_character_
  ok <- !is.na(s)
  num <- ok & grepl("^[+-]?([0-9]+[.]?[0-9]*|[.][0-9]+)([eE][+-]?[0-9]+)?$", s)
  if (any(num)) out[num] <- .tpl_num(suppressWarnings(as.numeric(s[num])), time_col)
  hm <- ok & !num & grepl("^[0-9]{1,2}:[0-9]{2}(:[0-9]{2})?$", s)
  if (any(hm)) {
    p <- strsplit(s[hm], ":", fixed = TRUE)
    out[hm] <- vapply(p, function(z) {
      z <- as.integer(z); sprintf("T%d", z[1] * 3600L + z[2] * 60L + if (length(z) > 2) z[3] else 0L)
    }, character(1))
  }
  rest <- ok & !num & !hm
  out[rest] <- s[rest]
  out
}

#' One row's identity: its filled cells as "KEY=value", sorted, so two rows
#' with the same cells in any column order have the same identity.
#' @noRd
.tpl_row_identity <- function(keys, vals) {
  f <- !is.na(vals)
  if (!any(f)) return(NA_character_)
  paste(sort(paste0(keys[f], "\u001f", vals[f])), collapse = "\u001e")
}

# The canonical template rows, built once per session from .TEMPLATE_EXAMPLE_ROWS.
.tpl_env <- new.env(parent = emptyenv())

#' Rows as the comparison reads them. The result holds `ids` (the identity of
#' each row, in the order given), `kind` (what each row is) and `anchors`: for
#' the first filled column of each row, the values the template has in it. A
#' sheet is searched for candidate rows through these columns first. A row's
#' kind:
#'   "example"      the template's example data (Plot3, Achillea millefolium, ...)
#'   "placeholder"  the "..." row under the examples (every cell under 3 characters)
#'   "note"         one cell of text, such as "IMPORTANT GENERAL INFORMATION
#'                  [REMOVE WHEN SUBMITTING]:" under the Metadata examples
#' @noRd
.tpl_build_reference <- function(rows) {
  ids <- character(length(rows))
  kind <- character(length(rows))
  anchors <- list()
  for (k in seq_along(rows)) {
    cells <- rows[[k]]
    keys <- .tpl_col_key(names(cells))
    vals <- vapply(seq_along(cells), function(j) .tpl_canon(cells[[j]], keys[j]), character(1))
    ids[k] <- .tpl_row_identity(keys, vals)
    f <- which(!is.na(vals))
    kind[k] <- if (length(f) && all(nchar(vals[f]) < 3L)) "placeholder"
               else if (length(f) == 1L) "note" else "example"
    if (!length(f)) next
    a <- keys[f[1]]
    anchors[[a]] <- unique(c(anchors[[a]], vals[f[1]]))
  }
  list(ids = ids, kind = kind, anchors = anchors)
}

#' The template's example rows (.TEMPLATE_EXAMPLE_ROWS) as the comparison reads
#' them, built once.
#' @noRd
.tpl_reference <- function() {
  if (is.null(.tpl_env$ref)) .tpl_env$ref <- .tpl_build_reference(.TEMPLATE_EXAMPLE_ROWS)
  .tpl_env$ref
}

#' Which rows of a sheet are the template's own example rows, exactly.
#'
#' A sheet of any role is compared with the template's rows of every sheet: a
#' row equal to a template row cell for cell is the template's wherever it sits.
#' Candidate rows are found through one column first: the column of each
#' template row's first filled cell. A large timeseries therefore costs only
#' that column. On a sheet of more than 200,000 rows that column is compared as
#' read, without the trimming and number formatting used on smaller sheets, so
#' an identifier with stray spaces is not found and its row stays data.
#'
#' @param df  A sheet as loaded.
#' @param ref The rows to compare with (.tpl_build_reference); the template's
#'   example rows by default.
#' @return A logical vector, one per row: TRUE for a template row. Its
#'   attribute "match" gives, for each such row, the index of the row of `ref`
#'   it equals.
#' @noRd
.template_example_mask <- function(df, ref = .tpl_reference()) {
  if (!is.data.frame(df) || !nrow(df) || !ncol(df)) return(logical(if (is.data.frame(df)) nrow(df) else 0L))
  n <- nrow(df)
  keys <- .tpl_col_key(names(df))
  cand <- rep(FALSE, n)
  big <- n > 200000L
  for (a in intersect(names(ref$anchors), keys)) {
    vals <- ref$anchors[[a]]
    for (j in which(keys == a)) {
      x <- df[[j]]
      hit <- if (!big) .tpl_canon(x, a) %in% vals
             else if (is.numeric(x)) x %in% suppressWarnings(as.numeric(vals[!startsWith(vals, "T")]))
             else as.character(x) %in% vals
      cand <- cand | hit
    }
  }
  idx <- which(cand)
  if (!length(idx)) return(rep(FALSE, n))
  sub <- df[idx, , drop = FALSE]
  canon <- vapply(seq_along(sub), function(j) .tpl_canon(sub[[j]], keys[j]),
                  character(length(idx)))
  if (!is.matrix(canon)) canon <- matrix(canon, nrow = length(idx))
  hit <- vapply(seq_along(idx), function(r) {
    id <- .tpl_row_identity(keys, canon[r, ])
    if (is.na(id)) NA_integer_ else match(id, ref$ids)
  }, integer(1))
  out <- rep(FALSE, n)
  out[idx[!is.na(hit)]] <- TRUE
  attr(out, "match") <- hit[!is.na(hit)]
  out
}

#' What the rows left out were, for the note and the record: up to four distinct
#' identifying values (e.g., "Plot3, Achillea_millefolium, Trifolium_repens"),
#' followed by "..." when there are more. The "..." placeholder rows themselves
#' are not listed.
#' @noRd
.template_rows_label <- function(rows) {
  if (!is.data.frame(rows) || !nrow(rows)) return("")
  keys <- .tpl_col_key(names(rows))
  pick <- function(k) {
    j <- which(keys == k)
    if (!length(j)) return(character(0))
    v <- trimws(as.character(rows[[j[1]]]))
    v[!is.na(v) & nzchar(v) & v != .TPL_ELLIPSIS]
  }
  people <- if (any(keys == "FIRSTNAME") || any(keys == "LASTNAME")) {
    fn <- if (any(keys == "FIRSTNAME")) trimws(as.character(rows[[which(keys == "FIRSTNAME")[1]]])) else NA
    ln <- if (any(keys == "LASTNAME")) trimws(as.character(rows[[which(keys == "LASTNAME")[1]]])) else NA
    nm <- trimws(paste(ifelse(is.na(fn), "", fn), ifelse(is.na(ln), "", ln)))
    nm[nzchar(nm)]
  } else character(0)
  v <- unique(c(pick("RAWDATAIDENTIFIER"), pick("SITEID"), pick("SPECIESNAME"), people))
  if (!length(v)) return("")
  if (length(v) > 4L) v <- c(v[1:4], "...")
  paste(v, collapse = ", ")
}


# ---- What the run says about the rows left out --------------------------------

#' The sheets that lost template example rows: one entry per sheet, taken from
#' strip_instruction_rows()'s summary of the load_files() output (`raw`) and
#' named by the dataset normalise_structure() made of it (.dataset_id_of_entry).
#' A sheet whose dataset is not in `ids` is left out. A file that
#' normalise_structure() set aside as a collision is not left out by this: it
#' has the name of the dataset that was kept, so its sheets are listed under
#' that dataset.
#' @noRd
.template_rows_dropped <- function(stripped, raw, ids) {
  if (!is.data.frame(stripped) || !nrow(stripped) || !"kind" %in% names(stripped))
    return(list())
  s <- stripped[stripped$kind %in% "template_example", , drop = FALSE]
  out <- list()
  for (i in seq_len(nrow(s))) {
    key <- s$identifier[i]
    entry <- raw[[key]]
    id <- .dataset_id_of_entry(key, entry)
    if (!id %in% ids) next
    # A single table is the sheet its file name gives (TIMESERIES_X.csv is
    # the TIMESERIES sheet), as normalise_structure() names it.
    sheet <- s$sheet[i]
    if (is.data.frame(entry)) {
      base <- unname(strip_ext(key))
      pos <- regexpr("_", base, fixed = TRUE)
      sheet <- if (pos > 1L && pos < nchar(base)) substring(base, 1L, pos - 1L) else sheet
    }
    n_notes <- if ("n_notes" %in% names(s) && !is.na(s$n_notes[i])) as.integer(s$n_notes[i]) else 0L
    out[[length(out) + 1L]] <- list(id = id, sheet = sheet, file = s$file[i],
      multi = isTRUE(s$multi[i]), is_ts = isTRUE(s$is_ts[i]),
      n = as.integer(s$n_rows_removed[i]) - n_notes, n_notes = n_notes,
      detail = if (is.na(s$detail[i])) "" else s$detail[i])
  }
  out
}

#' The sheet the rows were on, as a submitter knows it: the template's sheet
#' name for the five sheets read by name, the sheet's own name for a timeseries
#' sheet of a workbook, "your timeseries file" for a timeseries file of its own.
#' @noRd
.template_rows_place <- function(e) {
  role <- toupper(trimws(e$sheet))
  if (role %in% .ROLE_SHEETS_BY_NAME)
    return(sprintf("on the %s sheet", .COPY_ROLE_LABELS[[role]]))
  if (!isTRUE(e$multi) && isTRUE(e$is_ts)) return("in your timeseries file")
  sprintf("on the '%s' sheet", e$sheet)
}

#' The note a submitter reads: "3 rows on the Vegetation data sheet are the
#' submission template's own example rows (Plot3, Achillea_millefolium,
#' Trifolium_repens); they were left out." The "..." placeholder rows count as
#' example rows; the template's notes do not (.template_rows_notes_note).
#' @noRd
.template_rows_note <- function(e) {
  what <- if (!is.na(e$detail) && nzchar(e$detail)) sprintf(" (%s)", e$detail) else ""
  if (identical(as.integer(e$n), 1L))
    sprintf("1 row %s is the submission template's own example row%s; it was left out.",
            .template_rows_place(e), what)
  else
    sprintf("%s rows %s are the submission template's own example rows%s; they were left out.",
            format(e$n, big.mark = ","), .template_rows_place(e), what)
}

#' The template's notes left out, for the record: "5 rows on the Metadata sheet
#' are the submission template's own notes; they were left out." They are the
#' template's instructions, as its instruction row is, so no finding is made of
#' them; before v0.9.97 most were left out as free-text rows, unrecorded.
#' @noRd
.template_rows_notes_note <- function(e) {
  k <- as.integer(e$n_notes %||% 0L)
  if (k == 1L)
    sprintf("1 row %s is one of the submission template's own notes; it was left out.",
            .template_rows_place(e))
  else
    sprintf("%d rows %s are the submission template's own notes; they were left out.",
            k, .template_rows_place(e))
}

#' The rule for which rows are left out, as the transformation record states it.
#' The description of TEMPLATE_EXAMPLE_ROWS_REMOVED in flags.R says the same in
#' its own text, so a change here needs the same change there.
#' @noRd
.TEMPLATE_ROWS_RULE <- paste("A row is left out only when every cell is exactly",
                             "as the submission template gives it.")

#' One transformation record per sheet that lost the template's rows. Called by
#' phase_clean right after it resets the log (the loader runs before that).
#' @noRd
.record_template_rows <- function(entries) {
  for (e in entries %||% list()) {
    if (is.null(e$id) || is.na(e$id)) next
    role <- toupper(trimws(e$sheet))
    n_all <- as.integer(e$n) + as.integer(e$n_notes %||% 0L)
    note <- c(if (e$n > 0L) .template_rows_note(e),
              if ((e$n_notes %||% 0L) > 0L) .template_rows_notes_note(e),
              .TEMPLATE_ROWS_RULE)
    record_transformation(e$id, stage = "drop_template_rows", kind = "drop_row",
      sheet = if (role %in% .ROLE_SHEETS_BY_NAME) .COPY_ROLE_LABELS[[role]] else e$sheet,
      original = sprintf("%d row%s of the submission template", n_all, if (n_all == 1L) "" else "s"),
      canonical = "0 rows", n_affected = n_all,
      sample = if (nzchar(e$detail %||% "")) e$detail else NA_character_,
      note = paste(note, collapse = " "))
  }
  invisible(NULL)
}

#' The Adjusted finding, one per sheet that lost example rows, in the shape the
#' validators return their findings in, so that phase_validate can merge it into
#' sl_results. The flag's column holds the report section the finding belongs
#' in: TIMESERIES for a timeseries sheet, PEOPLE for the People sheet and
#' METADATA for the rest, like the other notes about a whole sheet.
#' translate_errors reads that column and then leaves it blank. A sheet that
#' lost only the template's notes has its record but no finding.
#' @noRd
.template_rows_results <- function(entries) {
  out <- list()
  for (e in entries %||% list()) {
    if (is.null(e$id) || is.na(e$id) || !isTRUE(e$n > 0L)) next
    role <- toupper(trimws(e$sheet))
    section <- if (isTRUE(e$is_ts) && !role %in% .ROLE_SHEETS_BY_NAME) "TIMESERIES"
               else if (identical(role, "PEOPLE")) "PEOPLE" else "METADATA"
    fl <- make_flag("ADJUSTED", "template_example_rows", section,
                    .template_rows_note(e),
                    .flag_glossary_lookup("TEMPLATE_EXAMPLE_ROWS_REMOVED")$suggestion %||% NA_character_)
    prev <- out[[e$id]]$flags
    out[[e$id]] <- list(flags = if (is.null(prev)) fl else rbind(prev, fl),
                        per_row = data.frame(row = integer(0), detail = character(0),
                                             stringsAsFactors = FALSE))
  }
  out
}
