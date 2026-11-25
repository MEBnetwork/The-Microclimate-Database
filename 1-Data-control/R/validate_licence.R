# =============================================================================
# validate_licence.R
# The licence a dataset is published under. MDB accepts three, in the words of
# the MDB data use policy
#
#   CC-BY  open, with credit to the data creators
#   CC0    open, no conditions
#   C      controlled access: anyone who wants to use the data needs the MDB
#          Committee's approval, and the Committee consults the owners on
#          every request
#
# BEXIS mints no DOI for anything but CC-BY and CC0, and does not take C at all,
# so C data passes the check but is kept in the MDB database only; the note on a
# passing C dataset says it gets no DOI. Every other licence (CC-BY-SA,
# CC-BY-NC, "No", "after validation", an empty cell) is brought back to one of
# the three by the submitter in the app, not refused.
#
# One piece per stage:
#
#   CLEAN     .licence_canonical(), run through .PRE_VALIDATION_REWRITES: a
#             version or a spelling of one of the three ("CC-BY 4.0", "cc0-1.0",
#             "CC BY", "CC-BY: Creative Commons Attribution 4.0 International")
#             is read as the licence itself, with a transformation record. Only
#             the licence's short name, with an optional version (and for CC-BY
#             its full name after a colon), never a guess: anything that adds a
#             condition (SA, ND, NC) is left alone.
#   VALIDATE  validate_licence(): every other value, and an empty licence, gets
#             one Critical LICENCE_NOT_ACCEPTED finding per distinct value. The
#             schema's own LEVELS check stands aside for this column (the
#             checked_by entry in .SCHEMA_RULE_OVERRIDES), so the same cells
#             never carry two findings, and a blank cell, which that check never
#             reports, is reported here.
#   APP       the same function returns one question per distinct value, with
#             the nearest of the three suggested (.licence_suggest) but never
#             chosen for the submitter. The answer comes back as
#             mdb_config(licence_answers =), and .apply_licence_answers()
#             (run_pipeline.R) writes it into the cells before validation.
# =============================================================================

.LICENCE_COL <- "LICENCE"

#' The three licences MDB accepts, in the order the app offers them.
#' @noRd
.LICENCE_ACCEPTED <- c("CC-BY", "CC0", "C")

#' A few words on what each licence means, as the app and the glossary say it.
#' For C, the text says what controlled access means in the terms of the MDB
#' data use policy; the consequence, that C data gets no DOI, is said by the
#' note on a passing C dataset (.licence_c_note).
#' @noRd
.LICENCE_MEANING <- c(
  "CC-BY" = "open, with credit to the data creators",
  "CC0"   = "open, no conditions",
  "C"     = paste("controlled access: anyone who wants to use the data needs the",
                  "MDB Committee's approval, and the Committee consults you on",
                  "every request"))

#' The answer key for the rows that give no licence at all. An empty name cannot
#' be looked up in a named vector, so the blank rows get a key of their own;
#' .apply_licence_answers() accepts "" as well.
#' @noRd
.LICENCE_BLANK_KEY <- "(empty)"

#' Why a licence is needed. This is said wherever a file gives none: in the
#' app's question, in the finding (and so in the PDF and the findings file), in
#' the review workbook's row note and in the record of what the submitter was
#' asked. An empty cell is most likely an oversight, so the submitter is told
#' that a licence is required, that the three options come from the MDB data use
#' policy, and where to ask.
#' @noRd
.LICENCE_BLANK_WHY <- paste(
  "Data cannot be submitted to MDB without a licence. Under the MDB data use",
  "policy, you can choose one of three: CC-BY, CC0 or C. If in doubt, contact",
  "the MDB team.")

# These patterns list the ways a submitter may write one of the three accepted
# licences (CC-BY, CC0 and C). A cell is upper-cased and trimmed, and a pattern
# must match all of it. The short name then replaces the cell, because MDB
# records the licence without its version.
#
# A pattern allows a space, underscore, hyphen or nothing inside the short name,
# an optional version (e.g., "v4") and an optional last word of the full name.
# CC-BY may also be followed by a colon and "Creative Commons Attribution", as
# in "CC-BY: Creative Commons Attribution 4.0". Anything else, e.g., a condition
# (SA, ND, NC), stays as written and is reported as LICENCE_NOT_ACCEPTED.
.LICENCE_VERSION_RX <- "([ _-]*V?[0-9]+([.][0-9]+)*)?"
.LICENCE_CC_BY_NAME_RX <- "([ ]*:[ ]*CREATIVE[ ]+COMMONS[ ]+ATTRIBUTION)?"
.LICENCE_FORMS <- c(
  "CC-BY" = paste0("^CC[ _-]*BY", .LICENCE_CC_BY_NAME_RX, .LICENCE_VERSION_RX,
                   "([ _-]*(INTERNATIONAL|GENERIC|UNPORTED))?$"),
  "CC0"   = paste0("^CC[ _-]*(0|ZERO)", .LICENCE_VERSION_RX,
                   "([ _-]*(UNIVERSAL|INTERNATIONAL))?$"),
  "C"     = "^C$")

#' Read a version or spelling of an accepted licence as the licence itself.
#'
#' Length-preserving, NA-preserving and idempotent, the three things
#' .PRE_VALIDATION_REWRITES asks of a transform. Anything that is not one of the
#' three is returned unchanged.
#' @param vals Character vector of LICENCE cells.
#' @return The same vector with the accepted spellings made canonical.
#' @keywords internal
#' @noRd
.licence_canonical <- function(vals) {
  out <- as.character(vals)
  key <- toupper(trimws(.licence_text(out)))
  for (lic in names(.LICENCE_FORMS)) {
    hit <- !is.na(key) & grepl(.LICENCE_FORMS[[lic]], key, perl = TRUE)
    out[hit] <- lic
  }
  out
}

#' The typographic dashes and quotes a licence picks up when it is pasted in
#' from a web page or a word processor. The hyphens and dashes U+2010 to U+2015
#' and the minus sign U+2212 are read as "-". The straight and curly quotes are
#' dropped, because they wrap a value rather than belong to it. They are built
#' from code points, so the source stays ASCII.
#' @noRd
.LICENCE_DASHES <- intToUtf8(c(0x2010:0x2015, 0x2212), multiple = TRUE)
#' @noRd
.LICENCE_QUOTES <- intToUtf8(c(0x22, 0x27, 0x2018, 0x2019, 0x201C, 0x201D),
                             multiple = TRUE)

#' The cell as text, as typed rather than as pasted: a non-breaking space
#' becomes an ordinary space, a typographic dash becomes "-" and quotes are
#' dropped. This makes a pasted "CC-BY 4.0" with a Unicode hyphen, or a quoted
#' "CC-BY", read as the licence it names. Each character is replaced as a fixed
#' string rather than with a pattern, so it works in any locale.
#' @keywords internal
#' @noRd
.licence_text <- function(vals) {
  v <- gsub(intToUtf8(0xA0), " ", as.character(vals), fixed = TRUE)
  for (d in .LICENCE_DASHES) v <- gsub(d, "-", v, fixed = TRUE)
  for (q in .LICENCE_QUOTES) v <- gsub(q, "", v, fixed = TRUE)
  v
}

#' TRUE where a LICENCE cell is empty.
#' @keywords internal
#' @noRd
.licence_blank <- function(vals) {
  v <- .licence_text(vals)
  is.na(v) | !nzchar(trimws(v))
}

#' The key that groups spellings of one value: upper-cased, trimmed, with each
#' run of white space reduced to one space. So "No" and "no " give one question,
#' and an answer to it is written to both. "" for an empty cell.
#' @keywords internal
#' @noRd
.licence_group_key <- function(vals) {
  v <- toupper(trimws(gsub("[[:space:]]+", " ", .licence_text(vals))))
  v[is.na(v)] <- ""
  v
}

#' TRUE where the cell holds one of the three, in any spelling CLEAN accepts.
#' @keywords internal
#' @noRd
.licence_accepted <- function(vals) {
  !.licence_blank(vals) & .licence_canonical(vals) %in% .LICENCE_ACCEPTED
}

#' The nearest of the three to a licence MDB does not accept, or NA.
#'
#' It is offered as a suggestion only; the app never picks it for the
#' submitter. In order: anything non-commercial is C, since neither open
#' licence allows that condition; a share-alike or no-derivatives CC-BY is
#' CC-BY, the same licence without the extra condition; public domain is CC0;
#' anything that keeps the data back ("No", "after validation", "contact the
#' authors") is C; an attribution licence written out is CC-BY. Nothing
#' recognisable, or an empty cell, gets no suggestion.
#' @param value One LICENCE cell.
#' @return "CC-BY", "CC0", "C" or NA_character_.
#' @keywords internal
#' @noRd
.licence_suggest <- function(value) {
  if (length(value) != 1L || .licence_blank(value)) return(NA_character_)
  canon <- .licence_canonical(value)
  if (canon %in% .LICENCE_ACCEPTED) return(canon)
  k <- paste0(" ", trimws(gsub("[^A-Z0-9]+", " ", toupper(.licence_text(value)))), " ")
  has <- function(rx) grepl(rx, k, perl = TRUE)
  # A condition can be written straight against the version ("CC BY-NC4.0"
  # reads " NC4 0 " here), so the digits after it belong to the same word.
  if (has(" NC[0-9]* | NON ?COMMERCIAL ")) return("C")
  if (has(" (SA|ND)[0-9]* |SHARE ?ALIKE|NO ?DERIV")) return("CC-BY")
  if (has(" CC ?(0|O|ZERO) | CC0| PUBLIC DOMAIN | ZERO ")) return("CC0")
  # Wording that removes a restriction (e.g., "no restrictions") contains "no"
  # but does not hold the data back. Open with no conditions at all is CC0, and
  # a lifted embargo alone says nothing about credit to the authors, so it gets
  # no suggestion.
  if (has(" (NO|WITHOUT|NOT) (ANY )?(RESTRICTION|LIMITATION|CONDITION)S? "))
    return("CC0")
  if (has(" (NO|WITHOUT|NOT) (ANY )?EMBARGO")) return(NA_character_)
  if (has(paste0(" NO | NOT | AFTER | VALIDATION | CONTACT | PERMISSION | REQUEST |",
                 " RESTRICTED | EMBARGO[A-Z]* | MORATORIUM | PRIVATE | CONFIDENTIAL |",
                 " COPYRIGHT | RESERVED | CLOSED "))) return("C")
  if (has(" BY | ATTRIBUTION ")) return("CC-BY")
  NA_character_
}

#' The note on what a C licence means for a submission, in plain words, or NULL
#' when no licence is C. C passes the check, so the note is not a finding: it is
#' what the submitter has to know before sending, and it is worded the same in
#' the app's banner and in the PDF's "What to do next" box. It says what
#' controlled access means and that the data gets no DOI, which submitters want
#' to know before choosing C.
#' @param values The licences a dataset carries (validate_licence's `values`, or
#'   the LICENCE column as packaged).
#' @param archive TRUE where the note sits beside a package that holds the
#'   encrypted archive, <id>-BEXIS.zip (the app's banner before and after a
#'   package build, the PDF of a built package). Next to a file with that name,
#'   a note saying C data gets no DOI could read as a contradiction,
#'   so the note then adds a sentence saying why the archive is there. The
#'   sentence says only what the project's own description of the archive says
#'   ("a formatted version of the data for MDB processing", build_abstract_tail):
#'   the MDB team needs it for every submission. The archive is not renamed.
#' @return A character string, or NULL.
#' @keywords internal
#' @noRd
.licence_c_note <- function(values, archive = FALSE) {
  v <- unique(.licence_canonical(as.character(values)))
  v <- v[!is.na(v) & nzchar(trimws(v))]
  if (!"C" %in% v) return(NULL)
  note <- if (length(v) == 1L)
    paste("Your data is licensed C (controlled access): anyone who wants to use",
          "it needs the MDB Committee's approval, and the Committee consults you",
          "on every request. It gets no DOI.")
  else
    paste("Part of your data is licensed C (controlled access): anyone who wants",
          "to use that part needs the MDB Committee's approval, and the Committee",
          "consults you on every request. That part gets no DOI.")
  # .
  if (isTRUE(archive))
    note <- paste(note, "The submission package contains the encrypted archive",
                  "(the file ending in -BEXIS.zip). This file can still be sent to the",
                  "MDB for further processing, regardless of the licence.")
  note
}

#' How many rows, in words.
#' @noRd
.licence_rows <- function(n) sprintf("%s row%s", format(n, big.mark = ","),
                                     if (n == 1L) "" else "s")


# The Metadata rows a People meta_id cell points to: "1-3, 5" -> 1, 2, 3, 5.
#' @noRd
.licence_meta_refs <- function(v) {
  v <- trimws(as.character(v))
  if (is.na(v) || !nzchar(v)) return(integer(0))
  out <- integer(0)
  for (p in trimws(strsplit(v, "[,;]")[[1]])) {
    m <- regmatches(p, regexec("^([0-9]+)[[:space:]]*-[[:space:]]*([0-9]+)$", p))[[1]]
    if (length(m) == 3L) {
      lo <- as.integer(m[2]); hi <- as.integer(m[3])
      if (hi >= lo && hi - lo < 10000L) { out <- c(out, seq.int(lo, hi)); next }
    }
    out <- c(out, suppressWarnings(as.integer(p)))
  }
  out[!is.na(out)]
}

# What the file says about the licence, for whoever answers the question: the
# Metadata rows grouped by the licence they give, with the people the People
# sheet links to them and their role. A file with CC-BY on one row and nothing
# on the other could not be answered from the question alone, by the submitter
# or by a data curator. NULL when the sheet is empty.
#' @noRd
.licence_overview <- function(metadata_df, people_df = NULL) {
  n <- nrow(metadata_df)
  if (!n) return(NULL)
  li <- find_col(metadata_df, .LICENCE_COL)
  vals <- if (is.na(li)) rep(NA_character_, n) else trimws(as.character(metadata_df[[li]]))
  shown <- ifelse(.licence_blank(vals), "(none given)", vals)
  mi <- find_col(metadata_df, "META_ID")
  ids <- if (is.na(mi)) NULL
         else suppressWarnings(as.integer(trimws(as.character(metadata_df[[mi]]))))
  by_meta_id <- !is.null(ids) && !anyNA(ids) && !anyDuplicated(ids)
  if (!by_meta_id) ids <- seq_len(n)
  # The Rows column names each row by its META_ID. When META_ID cannot be used,
  # it uses the row number as Excel shows it, where the row with the column
  # names is row 1 (.ROWS_NOTE), so the first Metadata row is 2. This prevents
  # the numbers from being one lower than the ones Excel shows. The People links
  # below are matched on `ids`: the META_IDs, or the data row numbers from 1
  # when META_ID cannot be used.
  at <- if (by_meta_id) ids else seq_len(n) + 1L
  who <- rep("", n)
  pm <- if (is.data.frame(people_df) && nrow(people_df)) find_col(people_df, "META_ID")
        else NA_integer_
  if (!is.na(pm)) {
    part <- function(col) {
      k <- find_col(people_df, col)
      x <- if (is.na(k)) rep("", nrow(people_df)) else trimws(as.character(people_df[[k]]))
      x[is.na(x) | toupper(x) == "NA"] <- ""
      x
    }
    nm <- trimws(gsub("[[:space:]]+", " ", paste(part("FIRSTNAME"), part("MIDDLENAME_INITIALS"),
                                         part("LASTNAME"))))
    alt <- part("COAUTHOR_NAME")
    nm[!nzchar(nm)] <- alt[!nzchar(nm)]
    # CLEAN writes the role in capitals ("OWNER/CONTACT"); shown as "Owner/Contact".
    role <- gsub("(^|[/, ;])([a-z])", "\\1\\U\\2", tolower(part("STATUS_TIMESERIES")),
                 perl = TRUE)
    lab <- ifelse(nzchar(role), sprintf("%s (%s)", nm, role), nm)
    refs <- lapply(people_df[[pm]], .licence_meta_refs)
    for (k in seq_len(n)) {
      hit <- nzchar(nm) & vapply(refs, function(r) ids[k] %in% r, logical(1))
      who[k] <- paste(unique(lab[hit]), collapse = "; ")
    }
  }
  who[!nzchar(who)] <- "No one linked"
  grp <- paste(shown, who, sep = "\r")
  keys <- unique(grp)
  out <- data.frame(
    Licence = shown[match(keys, grp)],
    Rows    = vapply(keys, function(g) .id_ranges(at[grp == g]), character(1)),
    People  = who[match(keys, grp)],
    stringsAsFactors = FALSE, row.names = NULL)
  names(out) <- c("Licence in your file",
                  if (by_meta_id) "Metadata rows (meta_id)"
                  else "Metadata rows (Excel row numbers)",
                  "People linked to these rows (role)")
  out
}


#' Check the LICENCE column of one METADATA sheet.
#'
#' One finding per distinct value MDB does not accept, an empty licence
#' included (two spellings that differ only in case or spacing are one value).
#' A sheet with no LICENCE column at all gives no licence on every row.
#'
#' @param metadata_df The METADATA sheet, after CLEAN.
#' @param identifier  Dataset identifier (unused; kept for the batch shape).
#' @param people_df   The PEOPLE sheet, for the overview shown with the question.
#' @return list(flags, per_row, detections, values): the Critical findings, one
#'   per-row record per affected cell for the review workbook, one question per
#'   distinct value for the app (value, key, n_rows, suggestion), and the
#'   accepted licences the sheet carries.
#' @keywords internal
#' @noRd
validate_licence <- function(metadata_df, identifier = NULL, people_df = NULL) {
  empty_pr <- data.frame(sheet = character(0), row = integer(0), column = character(0),
                         flag_code = character(0), severity = character(0),
                         detail = character(0), rdi = character(0),
                         stringsAsFactors = FALSE)
  out <- list(flags = data.frame(), per_row = empty_pr, detections = list(),
              values = character(0))
  if (is.null(metadata_df) || !is.data.frame(metadata_df) || nrow(metadata_df) == 0L)
    return(out)

  li <- find_col(metadata_df, .LICENCE_COL)
  vals <- if (is.na(li)) rep(NA_character_, nrow(metadata_df))
          else as.character(metadata_df[[li]])
  col_name <- if (is.na(li)) .LICENCE_COL else names(metadata_df)[li]
  ri <- find_col(metadata_df, "RAW_DATA_IDENTIFIER")
  rdis <- if (is.na(ri)) rep(NA_character_, nrow(metadata_df))
          else as.character(metadata_df[[ri]])

  ok <- .licence_accepted(vals)
  out$values <- unique(.licence_canonical(vals[ok]))
  bad <- which(!ok)
  if (!length(bad)) return(out)

  blank <- .licence_blank(vals)
  key <- .licence_group_key(vals)
  flags <- list(); per_row <- list(); dets <- list()
  for (k in unique(key[bad])) {
    rows <- bad[key[bad] == k]
    n <- length(rows)
    is_blank <- all(blank[rows])
    shown <- if (is_blank) "" else trimws(vals[rows[1]])
    sug <- if (is_blank) NA_character_ else .licence_suggest(shown)
    # The card does not name the nearest of the three. That suggestion is made
    # on the Review tab only, where the submitter chooses. It stays in the
    # detection (`sug`).
    desc <- if (is_blank)
      sprintf("Your file gives no licence on %s. %s", .licence_rows(n),
              .LICENCE_BLANK_WHY)
    else
      sprintf("Your file gives the licence '%s' on %s. MDB accepts CC-BY, CC0 or C.",
              shown, .licence_rows(n))
    flags[[length(flags) + 1L]] <- make_flag(
      severity = "CRITICAL", flag = "LICENCE_NOT_ACCEPTED", column = col_name,
      description = desc,
      suggestion = paste("Change the licence to CC-BY, CC0 or C. In the app you",
                         "can choose one on the Review tab instead."))
    per_row[[length(per_row) + 1L]] <- data.frame(
      sheet = "METADATA", row = rows, column = col_name,
      flag_code = "LICENCE_NOT_ACCEPTED", severity = "CRITICAL",
      detail = if (is_blank) paste("No licence given.", .LICENCE_BLANK_WHY)
               else sprintf("Licence '%s' is not one MDB accepts (CC-BY, CC0 or C).",
                            shown),
      rdi = rdis[rows], stringsAsFactors = FALSE)
    dets[[length(dets) + 1L]] <- list(
      value = shown, key = if (is_blank) .LICENCE_BLANK_KEY else shown,
      blank = is_blank, n_rows = n, suggestion = sug)
  }
  out$flags <- do.call(rbind, flags)
  out$per_row <- do.call(rbind, per_row)
  # Shown once, with the first question: it covers every row, answered or not.
  dets[[1]]$overview <- tryCatch(.licence_overview(metadata_df, people_df),
                                 error = function(e) NULL)
  out$detections <- dets
  out
}

#' Run validate_licence() over every dataset's METADATA sheet.
#' @param norm_data Named list of datasets (sheet lists).
#' @return list(results, detections, values), each keyed by dataset: results in
#'   the sl_results shape (flags + per_row), the app's questions, and the
#'   accepted licences each dataset carries.
#' @keywords internal
#' @noRd
validate_licence_batch <- function(norm_data) {
  out <- list(results = list(), detections = list(), values = list())
  for (id in names(norm_data)) {
    sheets <- norm_data[[id]]
    mi <- which(grepl("^metadata$", names(sheets), ignore.case = TRUE))
    if (!length(mi)) next
    sname <- names(sheets)[mi[1]]
    pi <- which(grepl("^people$", names(sheets), ignore.case = TRUE))
    people <- if (length(pi)) sheets[[pi[1]]] else NULL
    res <- tryCatch(validate_licence(sheets[[sname]], identifier = id,
                                     people_df = people),
                    error = function(e) {
                      .note_check_error("validate_licence", id, e)
                      warning(sprintf("validate_licence [%s]: %s", id,
                                      conditionMessage(e)))
                      NULL
                    })
    # A check that did not run is a Critical finding of its own, not "no licence
    # problem" (see check_not_run.R). Otherwise an unaccepted licence would pass
    # when this check stopped. The app asks no licence question then.
    if (is.null(res)) {
      out$results[[id]] <- .check_not_run_result(id, "licence", sname)
      next
    }
    if (nrow(res$per_row) > 0L) res$per_row$sheet <- sname
    out$results[[id]] <- list(flags = res$flags, per_row = res$per_row)
    if (length(res$detections)) out$detections[[id]] <- res$detections
    out$values[[id]] <- res$values
  }
  out
}
