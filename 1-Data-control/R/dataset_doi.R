# The DOI question.
#
# A dataset has at most one DOI of its own, and a Metadata sheet often gives the
# DOI of a paper that used the data instead. When the file gives a valid DOI,
# the Review tab asks once per file whether one of the DOIs is the dataset's
# own.
#
# The answer decides nothing in the data: no cell is changed, the verdict is not
# touched, and it is not one of the Critical questions that clear a finding. It
# is required before the package is built. It reaches the report through the
# app's record of answers (submitter_confirmations), not through a config key of
# its own, so a changed answer never stops a resumed build. The PDF prints it as
# the "Dataset DOI" block and in section 6, "What you confirmed".
#
# This file holds the part the app and the PDF share: what counts as a DOI in the
# Metadata sheet, and the words of the question and of the PDF block. The card,
# the gate and the record are in app_server.R, beside the licence question.

# The Metadata columns the question reads: the schema's EXPERIMENT_DOI, and the
# DOI column that some files carry beside it (it is not in the schema and is
# kept as an extra column).
# TODO: Also read the DOI of the vegetation metadata, once the vegetation and
# species work is done.
.DOI_QUESTION_COLS <- c("EXPERIMENT_DOI", "DOI")

# What the record calls the question: the topic of its entry, and the PDF block's
# heading.
.APP_DOI_TOPIC <- "Dataset DOI"

#' The DOI in each cell, or NA.
#' A DOI is what the schema check reads as one: `.DOI_PATTERN` applied after
#' `.doi_for_check()`, which removes white space at both ends and a leading
#' `https://doi.org/` or `http://doi.org/`. A cell that is only a DOI, bare or
#' with that prefix, and a cell with a DOI and other text are read the same way.
#' The DOI is given only when it can be cut out exactly. This needs three
#' things. The DOI is the cell's first run of characters up to the first white
#' space. That run ends in a letter or a digit, so a comma, full stop or bracket
#' from the sentence is never guessed to belong to the DOI. And nothing else in
#' the cell looks like a DOI, so "10.1002/a; 10.1029/b" gives NA rather than a
#' guess. Anything else is NA, including text before the DOI ("doi:10.1002/a",
#' "see 10.1002/a"), because the schema check does not read those as DOIs
#' either. A cell of several DOIs is left to `.doi_cut_all()`, which calls this
#' function first and then splits cells whose parts are all valid DOIs.
#' @param x Character vector of cells.
#' @return Character vector, the same length.
#' @noRd
.doi_cut <- function(x) {
  s <- .doi_for_check(x)
  out <- rep(NA_character_, length(s))
  ok <- which(!is.na(s) & grepl(.DOI_PATTERN, s))
  if (!length(ok)) return(out)
  tok <- sub("(?s)^([^\\s\\p{Z}\\x{0085}]+).*$", "\\1", s[ok], perl = TRUE)
  rest <- substring(s[ok], nchar(tok) + 1L)
  exact <- grepl(.DOI_PATTERN, tok) & grepl("[A-Za-z0-9]$", tok) &
    !grepl("10\\.[0-9]{4,}/", rest)
  out[ok[exact]] <- tok[exact]
  out
}

#' The DOIs in each cell: a list, one character vector per cell (empty for a cell
#' that gives none).
#' A cell of several DOIs separated by white space ("https://doi.org/10.1002/a
#' https://doi.org/10.1029/b") is split into them when every part is a valid DOI by
#' the rules of `.doi_cut()` (the schema check's form, with or without the doi.org
#' prefix, ending in a letter or a digit); each is then one of the file's DOIs. A cell
#' where any part is not a valid DOI (a text beside them, a comma or bracket glued to
#' one) is read as `.doi_cut()` reads it: the one DOI that can be cut out exactly, or
#' none. A cell that is a single DOI is read the same way by both.
#' @param x Character vector of cells.
#' @return List of character vectors, the same length as `x`.
#' @noRd
.doi_cut_all <- function(x) {
  x <- as.character(x)
  one <- .doi_cut(x)
  out <- as.list(one)
  out <- lapply(out, function(v) if (is.na(v)) character(0) else v)
  # Only a cell with white space inside it can hold several.
  trimmed <- .trim_unicode_space(x)
  ws <- "[\\s\\p{Z}\\x{0085}]"
  many <- which(!is.na(trimmed) & grepl(ws, trimmed, perl = TRUE))
  for (i in many) {
    parts <- strsplit(trimmed[i], paste0(ws, "+"), perl = TRUE)[[1]]
    dois <- .strip_doi_url(parts)
    if (length(parts) > 1L && all(grepl(.DOI_PATTERN, dois) & grepl("[A-Za-z0-9]$", dois)))
      out[[i]] <- dois
  }
  out
}

#' The DOIs a Metadata sheet gives, with the rows that give each.
#'
#' Reads `EXPERIMENT_DOI` and, where the sheet has one, a `DOI` column
#' (`.DOI_QUESTION_COLS`). A cell of several DOIs gives each (`.doi_cut_all()`). Two
#' DOIs that differ only in capitals are one DOI (a DOI is not case sensitive), shown
#' as it first appears; a row that gives the same DOI twice, in one cell or in both
#' columns, counts once.
#' @param metadata_df The METADATA sheet, after CLEAN.
#' @return list(dois, columns): `dois` a data frame with the DOI and `n_rows`, in
#'   the order the file first gives them; `columns` the columns that hold a valid
#'   DOI. Both empty when the sheet gives none.
#' @noRd
detect_dataset_dois <- function(metadata_df) {
  none <- list(dois = data.frame(doi = character(0), n_rows = integer(0),
                                 stringsAsFactors = FALSE),
               columns = character(0))
  if (!is.data.frame(metadata_df) || !nrow(metadata_df)) return(none)
  hits <- list(); cols <- character(0)
  for (col in .DOI_QUESTION_COLS) {
    j <- find_col(metadata_df, col)
    if (is.na(j)) next
    v <- .doi_cut_all(metadata_df[[j]])
    n_each <- lengths(v)
    if (!any(n_each > 0L)) next
    cols <- c(cols, col)
    hits[[length(hits) + 1L]] <- data.frame(row = rep(seq_along(v), n_each),
                                            doi = unlist(v, use.names = FALSE),
                                            stringsAsFactors = FALSE)
  }
  if (!length(hits)) return(none)
  h <- do.call(rbind, hits)
  h$key <- tolower(h$doi)
  h <- h[order(h$row), , drop = FALSE]
  h <- h[!duplicated(h[c("row", "key")]), , drop = FALSE]
  keys <- unique(h$key)
  list(dois = data.frame(doi = h$doi[match(keys, h$key)],
                         n_rows = as.integer(table(factor(h$key, levels = keys))),
                         stringsAsFactors = FALSE),
       columns = cols)
}

#' The DOI question for one dataset of a pipeline state: what the cleaned Metadata
#' sheet gives (detect_dataset_dois), or an empty list when it gives no DOI or the
#' sheet is not there. Read in the app's worker from the state it keeps.
#' @param state A pipeline state.
#' @param id The dataset's identifier.
#' @noRd
.app_doi_detection <- function(state, id) {
  nd <- state$norm$data
  sheets <- if (!is.na(id) && id %in% names(nd)) nd[[id]] else NULL
  if (is.null(sheets) || !length(sheets)) return(list())
  mi <- which(toupper(gsub("[^A-Za-z0-9]+", "_", names(sheets))) == "METADATA")[1]
  if (is.na(mi)) return(list())
  det <- detect_dataset_dois(sheets[[mi]])
  if (nrow(det$dois)) det else list()
}

# ---- the words ----------------------------------------------------------------

# The answers as the record and the PDF block know them: "no", "yes", "unsure".
.DOI_KINDS <- c("no", "yes", "unsure")

# The question's title for `n` distinct DOIs.
#' @noRd
.doi_question_title <- function(n) {
  if (identical(as.integer(n), 1L)) "Is this DOI the DOI of this dataset itself?"
  else "Is one of these DOIs the DOI of this dataset itself?"
}

# The question's text for `n` distinct DOIs. The first sentence names no column, in
# every case: the DOIs are listed under it.
#' @noRd
.doi_question_body <- function(n) {
  n <- as.integer(n)
  paste(
    if (identical(n, 1L)) "Your Metadata sheet gives a DOI."
    else sprintf("Your Metadata sheet gives %s DOIs.",
                 format(n, big.mark = ",", scientific = FALSE, trim = TRUE)),
    "A DOI can belong to the dataset itself, or to a paper or analysis that used the data.",
    "If your dataset already has its own DOI, we use it and do not create a new one.")
}

# One DOI of the list, with the rows that give it: "10.1000/j.example.2020.100001
# (124 rows)".
#' @noRd
.doi_row_label <- function(doi, n_rows)
  vapply(seq_along(doi), function(i)
    sprintf("%s (%s)", doi[i], .licence_rows(as.integer(n_rows[i]))), character(1))

# The three answers, for one DOI and for several. The record repeats them.
#' @noRd
.doi_choices <- function(n) {
  if (identical(as.integer(n), 1L))
    c(no = "No, it belongs to a paper or analysis that used the data",
      yes = "Yes, it is the DOI of this dataset",
      unsure = "I am not sure")
  else
    c(no = "No, they belong to papers or analyses that used the data",
      yes = "Yes, one of them is the DOI of this dataset",
      unsure = "I am not sure")
}

# The label of the list under "Yes" when there are several DOIs.
.DOI_WHICH_LABEL <- "Which one?"

# The Review checklist's line while the question is open.
.DOI_CHECKLIST_TITLE <- "Tell us whether a DOI in your file is the DOI of this dataset"

# The line by the package button while the question is open.
.DOI_GATE_LINE <- paste("Please tell us about the DOI in your file on the Review tab",
                        "before you build the package.")

# The checklist's row once the question is answered, and the line under the open row.
.DOI_CHECKLIST_OPEN_SUB <- "Choose an answer below."
.DOI_CHECKLIST_DONE_TITLE <- "You've told us about the DOI in your file"
.DOI_CHECKLIST_DONE_SUB <- "We'll put your answer in your PDF report."

#' The PDF block's text for an answer, which the record's line repeats.
#' @param kind "yes", "no" or "unsure".
#' @param doi The DOI the submitter said is the dataset's own (for "yes").
#' @param n How many distinct DOIs the question offered.
#' @return One string, or NA for an answer it has no text for.
#' @noRd
.doi_block_text <- function(kind, doi = NA_character_, n = 1L) {
  kind <- as.character(kind %||% "")[1]
  if (is.na(kind) || !kind %in% .DOI_KINDS) return(NA_character_)
  n <- suppressWarnings(as.integer(n)[1])
  if (is.na(n)) n <- 1L
  switch(kind,
    yes = sprintf(paste("This dataset already has its own DOI, %s, as you confirmed.",
                        "The MDB team uses it in BExIS and does not create a new DOI."),
                  as.character(doi)[1]),
    no = if (n == 1L)
      paste("The DOI in this file belongs to a paper or analysis that used the data,",
            "as you confirmed. The dataset gets a new DOI in BExIS.")
    else
      paste("The DOIs in this file belong to papers or analyses that used the data,",
            "as you confirmed. The dataset gets a new DOI in BExIS."),
    unsure = paste("You were not sure whether a DOI in this file is the dataset's own DOI.",
                   "The MDB team checks this before creating a new DOI in BExIS."),
    NA_character_)
}

#' The Dataset DOI block of the PDF, as LaTeX: a box headed "Dataset DOI" holding
#' the text of the submitter's answer. Empty when the record holds no answer to the
#' question, or the file gives no valid DOI any more (a batch or command-line run
#' has no record; the block is for what the submitter was asked).
#' @param confs The app's record of answers (params$submitter_confirmations).
#' @param metadata_df The Metadata sheet the report is made from.
#' @return One string of LaTeX, "" for no block.
#' @noRd
.doi_pdf_block <- function(confs, metadata_df) {
  hit <- Filter(function(e) is.list(e) && identical(e[["topic"]], .APP_DOI_TOPIC),
                confs %||% list())
  if (!length(hit)) return("")
  e <- hit[[1]]
  now <- detect_dataset_dois(metadata_df)
  if (!nrow(now$dois)) return("")
  doi <- as.character(e[["doi"]] %||% NA_character_)[1]
  # An answer "yes" names a DOI the file must still give.
  if (identical(as.character(e[["doi_kind"]])[1], "yes") &&
      !(tolower(doi) %in% tolower(now$dois$doi))) return("")
  txt <- .doi_block_text(e[["doi_kind"]], doi, e[["doi_n"]])
  if (is.na(txt)) return("")
  # The DOI is long and has no space to break at: it gets break hints at its
  # delimiters, and the rest of the sentence is escaped as prose.
  if (!is.na(doi) && nzchar(doi)) {
    parts <- strsplit(txt, doi, fixed = TRUE)[[1]]
    shown <- latex_break_at_url_delims(latex_break_at_underscore(doi))
    txt <- paste0(latex_escape_inline(parts[1]), shown,
                  latex_escape_inline(paste(parts[-1], collapse = doi)))
  } else txt <- latex_escape_inline(txt)
  paste0("\\medskip\n",
         "\\begin{tcolorbox}[colback=black!3, colframe=black!25,\n",
         "                  boxrule=0.3pt, arc=2pt, left=6pt, right=6pt,\n",
         "                  top=4pt, bottom=4pt]\n",
         "\\small\n",
         "\\textbf{", .APP_DOI_TOPIC, "}\\par\\smallskip\n",
         txt, "\n",
         "\\end{tcolorbox}\n\n")
}
