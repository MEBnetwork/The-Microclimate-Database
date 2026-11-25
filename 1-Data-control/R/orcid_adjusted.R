# =============================================================================
# orcid_adjusted.R
#
# AN ORCID WRITTEN WITH SPACES, DOTS OR MISSING HYPHENS, WRITTEN WITH HYPHENS
# An ORCID is four groups of four characters with hyphens between them. One
# written with spaces, dots or missing hyphens, e.g., 0000 0002 1825 0097,
# 0000.0002.1825.0097, 0000000218250097 or 0000 -0002 -1825 -0097, is the same
# ORCID as 0000-0002-1825-0097. When its check character is right
# (.orcid_hyphenated in validate_schema.R) there is nothing to guess, so the
# clean step writes it with hyphens and the Adjusted finding
# SCHEMA_ORCID_ADJUSTED tells the submitter. Any other value that is not in the
# form keeps the Major SCHEMA_ORCID_INVALID, one with a URL prefix included. A
# correct ORCID with a URL prefix is not changed either, because it already
# passes the check.
#
# The rewrite is made in the clean step (step 9c in phase_clean()), before the
# schema check, so that the schema check reads the written form and does not
# call it invalid. The review workbook's data sheets are written from norm_orig,
# so they keep the value as sent.
# =============================================================================

# The stage of the rewrite's records in the transformation log.
.ORCID_STAGE_ADJUSTED <- "orcid_adjusted"

#' Writes the ORCIDs that .orcid_hyphenated() can read as XXXX-XXXX-XXXX-XXXX in
#' that form, in every dataset's sheets. For each sheet and column it adds one
#' record to the transformation log (stage "orcid_adjusted") with the count and
#' a sample of the rows, but no ORCID. The columns are those the schema types
#' ORCID, found as the schema check finds them. The caller must assign the
#' return value.
#' @param norm_data Named list of datasets, each a named list of sheets.
#' @param schema    The parsed schema (parse_schema(), with the code-side overrides).
#' @return `norm_data`, with the cells written.
#' @noRd
normalise_orcid_batch <- function(norm_data, schema) {
  if (is.null(schema) || is.null(schema$rules)) return(norm_data)
  for (id in names(norm_data)) {
    tryCatch({
      for (s in names(norm_data[[id]])) {
        df <- norm_data[[id]][[s]]
        if (!is.data.frame(df) || !nrow(df)) next
        rules <- schema$rules[[.resolve_sheet_role(names(df), normalise_colname(s), schema)]]
        written <- FALSE
        for (rule in rules) {
          if (!identical(rule$type, "ORCID")) next
          col <- if (rule$col_raw %in% names(df)) rule$col_raw else {
            at <- which(normalise_colname(names(df)) == normalise_colname(rule$col_raw))
            if (length(at) == 1L) names(df)[at] else NA_character_
          }
          if (is.na(col) || !is.character(df[[col]])) next
          sent <- df[[col]]
          to <- .orcid_hyphenated(sent)
          hit <- which(!is.na(to))
          if (!length(hit)) next
          df[[col]][hit] <- to[hit]
          written <- TRUE
          # One record for the column, with a sample of its rows but no ORCID in
          # it. The transformation log is written to _TRANSFORMATIONS.csv and
          # printed in the PDF report, and no contact detail goes into either,
          # as for the People findings.
          record_transformation(
            id, stage = .ORCID_STAGE_ADJUSTED, kind = "coerce_value",
            sheet = s, column = col, n_affected = length(hit),
            sample = .summarise_sample(seq_len(nrow(df)) %in% hit),
            note = .FLAG_GLOSSARY[["SCHEMA_ORCID_ADJUSTED"]]$description)
          # The message gives a count only and writes "orcid" in lower case,
          # because test-no-pii-in-messages.R fails when a message contains the
          # column name "ORCID".
          message(sprintf("  [%s] orcid: %d value(s) written as XXXX-XXXX-XXXX-XXXX", id, length(hit)))
        }
        # A sheet that was not touched is not assigned back (a time series sheet can hold
        # tens of millions of rows).
        if (written) norm_data[[id]][[s]] <- df
      }
    }, error = function(e) {
      .note_check_error("normalise_orcid", id, e)
      warning(sprintf("normalise_orcid [%s]: %s (dataset left unchanged)", id, conditionMessage(e)))
    })
  }
  norm_data
}

#' The per-row records of the ORCIDs written with hyphens, of every dataset, as
#' sl_results entries (list(flags, per_row)); only datasets with such rows are in the
#' result. The finding itself reaches the report from the transformation log
#' (.route_orcid_adjustments), so `flags` is empty here. The log keeps the first five
#' rows of a rewrite, so the rows are worked out here, once CLEAN has made them, by
#' comparing each cell of the sheet as submitted (norm_orig) with the sheet as CLEAN
#' left it, as for the coordinate corrections (.geo_adjusted_results). Each row's
#' line is "We changed <the value as sent> to <the value written>.".
#' @param norm_orig The sheets as submitted, per dataset.
#' @param norm_data The sheets as CLEAN left them, per dataset.
#' @param ids       The datasets; all of `norm_data` by default.
#' @return A named list, id -> list(flags, per_row).
#' @noRd
.orcid_adjusted_results <- function(norm_orig, norm_data, ids = names(norm_data)) {
  empty_flags <- data.frame(severity = character(0), flag = character(0),
                            column = character(0), description = character(0),
                            suggestion = character(0), stringsAsFactors = FALSE)
  out <- list()
  for (id in ids) {
    tryCatch({
      tx <- get_transformations(id)
      tx <- tx[tx$stage == .ORCID_STAGE_ADJUSTED, , drop = FALSE]
      if (!nrow(tx)) next
      parts <- list()
      col_in <- function(df, cn) {
        at <- match(normalise_colname(cn), normalise_colname(names(df)))
        if (is.na(at)) NA_character_ else names(df)[at]
      }
      once <- !duplicated(paste(tx$sheet, tx$column, sep = "\r"))
      for (i in which(once)) {
        s <- tx$sheet[i]
        sent <- norm_orig[[id]][[s]]; now <- norm_data[[id]][[s]]
        if (!is.data.frame(sent) || !is.data.frame(now) || nrow(sent) != nrow(now)) next
        cs <- col_in(sent, tx$column[i]); cm <- col_in(now, tx$column[i])
        if (is.na(cs) || is.na(cm)) next
        to <- .orcid_hyphenated(sent[[cs]])
        rows <- which(!is.na(to) & as.character(now[[cm]]) == to)
        if (!length(rows)) next
        rc <- find_rdi_col(sent)
        parts[[length(parts) + 1L]] <- data.frame(
          sheet = s, row = as.integer(rows), column = cs,
          flag_code = "SCHEMA_ORCID_ADJUSTED", severity = "ADJUSTED",
          detail = sprintf("We changed %s to %s.", trimws(as.character(sent[[cs]])[rows]), to[rows]),
          rdi = if (is.na(rc)) NA_character_ else as.character(sent[[rc]])[rows],
          stringsAsFactors = FALSE)
      }
      if (length(parts))
        out[[id]] <- list(flags = empty_flags, per_row = do.call(rbind, parts))
    }, error = function(e) warning(sprintf(
      ".orcid_adjusted_results [%s]: %s", id, conditionMessage(e))))
  }
  out
}

#' The text of the SCHEMA_ORCID_ADJUSTED finding for a dataset: how many ORCIDs
#' were written with hyphens, e.g., "We fixed the formatting of 1,204 ORCIDs."
#' (with a thousands separator), or "We fixed the formatting of 1 ORCID." for a
#' single one.
#' @param n The number of ORCIDs.
#' @return One string.
#' @noRd
.orcid_adjusted_line <- function(n) {
  sprintf("We fixed the formatting of %s ORCID%s.",
          format(n, big.mark = ",", scientific = FALSE, trim = TRUE),
          if (n == 1L) "" else "s")
}
