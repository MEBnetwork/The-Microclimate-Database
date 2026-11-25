# =============================================================================
# alias_adjusted_rows.R
#
# THE ROWS OF THE VALUES READ AS ANOTHER WORD (SCHEMA_ALIAS_ADJUSTED)
# When the alias table (.LEVEL_ALIASES), or the licence and species rewrites
# that run before it, read a value as another word of the submission template
# (e.g., "RH" as RELATIVE_HUMIDITY, "CC-BY 4.0" as CC-BY, "Not yet" as YES),
# this gives one Adjusted finding for each sheet and column. The finding is
# routed from the transformations log (.route_alias_adjustments). The log keeps
# only the first five rows of a rewrite, which is enough for the finding's card,
# but the Your file tab and the review workbook mark every rewritten row. Those
# rows are worked out here, once the clean step has made the rewrites, by
# comparing each cell of the sheet as submitted (norm_orig) with the sheet as
# the clean step left it, for the values the log says were rewritten. The
# coordinate and ORCID corrections do the same (.geo_adjusted_results,
# .orcid_adjusted_results).
# =============================================================================

#' The transformation records that make up the Adjusted finding
#' SCHEMA_ALIAS_ADJUSTED. They come from two places. One is the alias table
#' (stage "canonicalise_levels", note "via alias match"). The other is the
#' column rewrites that run before it: the licence forms and the "promised"
#' species answers (stage "canonicalise_special", on their own sheet and
#' column). Only records where the rewrite reads another word, not just another
#' way of writing the same one, are kept. For the column rewrites, the
#' template's value is written in capitals (YES, NO, CC-BY, CC0), however the
#' rewrite spelled it: the species rewrite says "Yes", the package says YES.
#' Both the card (.route_alias_adjustments) and the rows
#' (.alias_adjusted_results) use this function, so the two cannot disagree.
#' @param tx Transformation records (get_transformations()).
#' @return list(tx, rule_of): the records that make the finding, and for each the row
#'   of .alias_special_rules() whose rewrite wrote it (NA for an alias-table record).
#' @noRd
.alias_adjusted_records <- function(tx) {
  note <- as.character(tx$note)
  via_alias <- tx$stage == "canonicalise_levels" & !is.na(note) &
    grepl(.ALIAS_NOTE_MARK, note, fixed = TRUE)
  # The column rewrites that run before the alias table follow the same rule.
  # Their records are those of stage "canonicalise_special", on their own sheet
  # and column.
  rule_of <- .alias_special_rule_of(tx)
  via_special <- !is.na(rule_of)
  keep <- (via_alias | via_special) & .alias_is_adjusted(tx$original, tx$canonical)
  tx <- tx[keep, , drop = FALSE]
  rule_of <- rule_of[keep]
  special <- !is.na(rule_of)
  tx$canonical[special] <- toupper(tx$canonical[special])
  list(tx = tx, rule_of = rule_of)
}

#' The per-row records of the values read as another word, for every dataset, as
#' entries for sl_results (list(flags, per_row)), the per-dataset results that
#' phase_validate merges them into. Only datasets with such rows are in the
#' result. The finding itself reaches the report from the transformations log,
#' so `flags` is empty here. Each row's line reads "We changed 'RH' to
#' RELATIVE_HUMIDITY.": the value as submitted in single quotes and the
#' template's value bare, as on the card. A reason that the card gives (for the
#' species promises) stays on the card.
#' @param norm_orig The sheets as submitted, per dataset.
#' @param norm_data The sheets as CLEAN left them, per dataset.
#' @param ids       The datasets; all of `norm_data` by default.
#' @return A named list, id -> list(flags, per_row).
#' @noRd
.alias_adjusted_results <- function(norm_orig, norm_data, ids = names(norm_data)) {
  empty_flags <- data.frame(severity = character(0), flag = character(0),
                            column = character(0), description = character(0),
                            suggestion = character(0), stringsAsFactors = FALSE)
  out <- list()
  for (id in ids) {
    tryCatch({
      tx <- get_transformations(id)
      if (!nrow(tx)) next
      tx <- .alias_adjusted_records(tx)$tx
      if (!nrow(tx)) next
      sent_sheets <- norm_orig[[id]]; now_sheets <- norm_data[[id]]
      if (!is.list(sent_sheets) || !is.list(now_sheets)) next
      parts <- list()
      # Finds the sheet of a record by the name the sheets are held under,
      # otherwise by its canonical name. The record names the sheet as the step
      # was given it.
      sheet_in <- function(sheets, nm) {
        if (nm %in% names(sheets)) return(nm)
        canon <- vapply(names(sheets), .canonical_sheet_name, character(1), USE.NAMES = FALSE)
        hit <- names(sheets)[canon == .canonical_sheet_name(nm)]
        if (length(hit)) hit[1L] else NA_character_
      }
      col_in <- function(df, cn) {
        at <- match(normalise_colname(cn), normalise_colname(names(df)))
        if (is.na(at)) NA_character_ else names(df)[at]
      }
      for (i in seq_len(nrow(tx))) {
        ss <- sheet_in(sent_sheets, tx$sheet[i]); sn <- sheet_in(now_sheets, tx$sheet[i])
        if (is.na(ss) || is.na(sn)) next
        sent <- sent_sheets[[ss]]; now <- now_sheets[[sn]]
        if (!is.data.frame(sent) || !is.data.frame(now) || nrow(sent) != nrow(now)) next
        cs <- col_in(sent, tx$column[i]); cm <- col_in(now, tx$column[i])
        if (is.na(cs) || is.na(cm)) next
        was <- trimws(.yf_chr(sent[, cs, drop = FALSE])[[1]])
        is_now <- trimws(.yf_chr(now[, cm, drop = FALSE])[[1]])
        # The rows that held the value as submitted and now hold the template's
        # value.
        # Capitals are ignored when comparing the new value, because for the
        # column
        # rewrites the record holds the template's value in capitals.
        rows <- which(!is.na(was) & !is.na(is_now) & was == trimws(tx$original[i]) &
                      toupper(is_now) == toupper(trimws(tx$canonical[i])))
        if (!length(rows)) next
        rc <- find_rdi_col(sent)
        parts[[length(parts) + 1L]] <- data.frame(
          sheet = ss, row = as.integer(rows), column = cs,
          flag_code = "SCHEMA_ALIAS_ADJUSTED", severity = "ADJUSTED",
          detail = sprintf("We changed '%s' to %s.", was[rows], trimws(tx$canonical[i])),
          rdi = if (is.na(rc)) NA_character_ else as.character(sent[[rc]])[rows],
          stringsAsFactors = FALSE)
      }
      if (length(parts))
        out[[id]] <- list(flags = empty_flags, per_row = do.call(rbind, parts))
    }, error = function(e) warning(sprintf(
      ".alias_adjusted_results [%s]: %s", id, conditionMessage(e))))
  }
  out
}
