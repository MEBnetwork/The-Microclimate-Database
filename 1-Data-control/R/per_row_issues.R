# =============================================================================
# per_row_issues.R
#
# Aggregates per-row issue records from every validator into a single tidy
# data.frame keyed by (identifier, sheet, row, column). The for-review
# workbook consumes this aggregate to write the `_FLAGS_` + `_MAX_SEVERITY_`
# columns on each sheet, and the Summary sheet rolls up by (identifier,
# flag_code).
#
# Per-row contract:
#   - identifier (chr)  dataset id
#   - sheet      (chr)  sheet name as it appears in the submitter's file
#   - row        (int)  1-based row index within that sheet, counted after
#                       strip_instruction_rows() in ingest.R has removed the
#                       instruction rows. NA for dataset-scoped findings
#                       with no natural row index.
#   - column     (chr)  affected column name. NA when the finding is
#                       sheet-level.
#   - flag_code  (chr)  canonical glossary code (UPPER_SNAKE)
#   - severity   (chr)  CRITICAL | MAJOR | MINOR | ADJUSTED
#   - detail     (chr)  short human description (one-liner)
#
# Producer taxonomy:
#
#   Generic via .per_row_from_result()
#     Reads `$per_row` directly from every validator that has it. Today
#     this covers every validator in the main flow: microclimate,
#     sensor_length, sensor_height, soil_moisture_unit, date_order,
#     habitat, temperature, crossref (via its batch function's in-place
#     shaping), timeseries (same).
#
#   Custom
#     validate_schema exposes `.schema_to_per_row()` in validate_schema.R,
#     which flattens its nested `$details` tibbles into per-row records.
#     validate_geo exposes `.geo_to_per_row()` in validate_geo.R, which
#     walks the nested per-check structure (range / latlon_swap / crs /
#     country_match / spatial_outliers / post_swap) into per-row records.
#
#   Non-validator sources
#     .per_row_from_report()              - SCHEMA_EMPTY_COLUMN records
#                                           from the report tree of
#                                           translate_errors(): the columns
#                                           under MISSING.
#     .per_row_from_canonicalise_special() - TIMEZONE cross-reference
#                                           findings the clean step recorded
#                                           when it refused to rewrite a
#                                           value: from the argument
#                                           canonicalise_special_flags, else
#                                           from a session env in
#                                           clean_values.R.
#
# Adding a new validator: if its batch function puts a `$per_row` slot
# on each dataset's result conforming to the contract above, no change
# is needed here - just pass its results to `gather_per_row_issues()`
# and the generic picks them up.
# =============================================================================


#' Empty per-row issue data.frame with the canonical column set. Used as
#' a fallback and as the rbind template at the aggregation step.
#' @keywords internal
#' @noRd
.empty_per_row_df <- function() {
  data.frame(
    identifier = character(0),
    sheet      = character(0),
    row        = integer(0),
    column     = character(0),
    flag_code  = character(0),
    severity   = character(0),
    detail     = character(0),
    stringsAsFactors = FALSE
  )
}


#' Read per-row issues from any validator result that exposes a `$per_row`
#' data frame with the canonical (sheet, row, column, flag_code, severity,
#' detail) columns. Returns an empty frame when the result is NULL, has no
#' `$per_row`, or its `$per_row` is empty.
#'
#' @param identifier Dataset identifier.
#' @param result     A single-dataset validator result (or NULL).
#' @keywords internal
#' @noRd
.per_row_from_result <- function(identifier, result) {
  if (is.null(result) || is.null(result$per_row) ||
      nrow(result$per_row) == 0L) {
    return(.empty_per_row_df())
  }
  pr <- result$per_row
  data.frame(
    identifier = rep(identifier, nrow(pr)),
    sheet      = pr$sheet,
    row        = as.integer(pr$row),
    column     = pr$column,
    flag_code  = pr$flag_code,
    severity   = pr$severity,
    detail     = pr$detail,
    stringsAsFactors = FALSE
  )
}


#' The flags that have two kinds of per-row record: one record for the finding
#' itself (its description, with a sample of what was found) and one record for
#' each row the finding is about. The review workbook's Summary shows each such
#' flag as a single row, with the finding's own text and the count and numbers
#' of its rows, as it does for the flags that write their own advice
#' (.OWN_FIX_FLAGS). When only the row records exist,
#' .sl_bridge_unrecorded_flags() adds the record of the finding.
#' @noRd
.SUMMARY_LEAD_FLAGS <- c("CROSSREF_RDI_MULTISENSOR_UNRESOLVED", "CROSSREF_PEOPLE_LINKAGE_INCOMPLETE",
                         "CROSSREF_SPECIES_DATA_DECLARED_MISSING",
                         "CROSSREF_SURVEY_ID_PEOPLE_NOT_IN_META", "CROSSREF_DUPLICATE_META_ID",
                         "CROSSREF_PEOPLE_META_ID_INVALID", "METADATA_DATE_TS_MISMATCH")

#' Of those, the flags that have one finding per column (SPECIES_COMPOSITION and
#' SPECIES_TRAIT each have their own text). These are paired with their row
#' records by column too.
#' @noRd
.SUMMARY_LEAD_BY_COLUMN <- "CROSSREF_SPECIES_DATA_DECLARED_MISSING"

#' TRUE for each code whose record of the finding and records of its rows make one
#' row of the Summary: the findings with their own advice and .SUMMARY_LEAD_FLAGS.
#' @noRd
.merges_lead <- function(code) .is_own_fix(code) | as.character(code) %in% .SUMMARY_LEAD_FLAGS

#' Give each finding in the merged sl_results that has no per-row record one
#' sheet-level record, through .flag_rows_to_per_row(), which the timeseries
#' results already use for this. A finding in .SUMMARY_LEAD_FLAGS that has only
#' records of its rows gets one too. The sl_results are the results that
#' phase_validate() merges into one list per dataset. The review workbook's
#' Summary is built from per-row records, so without one a finding would reach
#' the PDF report and _FLAGS.csv but no sheet of the workbook. For example,
#' METADATA_DATE_TS_MISMATCH comes with one record per row but none for the
#' finding itself (validate_metadata_date_span). Automatic corrections get no
#' record, because the workbook lists them in their own block. The new records
#' have the same columns as the per_row they join, so the results can still be
#' combined with rbind().
#'
#' @param sl_results    The merged sl_results list, keyed by dataset.
#' @param default_sheet Sheet for the new records; the channel's checks are on
#'                      the Metadata sheet.
#' @return sl_results with the records added.
#' @keywords internal
#' @noRd
.sl_bridge_unrecorded_flags <- function(sl_results, default_sheet = "METADATA") {
  for (id in names(sl_results)) {
    res <- sl_results[[id]]
    if (is.null(res) || !is.data.frame(res$flags) || !nrow(res$flags)) next
    pr <- res$per_row
    has_pr <- is.data.frame(pr) && nrow(pr) > 0L
    br <- .flag_rows_to_per_row(id, res$flags, default_sheet)
    have <- if (has_pr) toupper(as.character(pr$flag_code)) else character(0)
    # The findings with rows (.SUMMARY_LEAD_FLAGS) keep their record of the
    # finding too. For those, only a record with no row counts as present, so
    # bridging twice adds it once.
    lead_have <- if (has_pr) toupper(as.character(pr$flag_code[is.na(pr$row)])) else character(0)
    have <- c(setdiff(have, .SUMMARY_LEAD_FLAGS), intersect(lead_have, .SUMMARY_LEAD_FLAGS))
    br <- br[!toupper(br$flag_code) %in% have & flag_kind(br$flag_code) == "issue",
             , drop = FALSE]
    if (!nrow(br)) next
    br$rdi <- NA_character_
    like <- if (has_pr) names(pr) else
      c("sheet", "row", "column", "flag_code", "severity", "detail", "rdi")
    br <- as.data.frame(
      stats::setNames(lapply(like, function(nm)
        if (nm %in% names(br)) br[[nm]] else rep(NA, nrow(br))), like),
      stringsAsFactors = FALSE)
    sl_results[[id]]$per_row <- if (has_pr) rbind(pr, br) else br
  }
  sl_results
}


#' Get per-row issues from the flags that canonicalise_special_columns() records
#' while cleaning. These are the TIMEZONE_CROSS_REFERENCE_* flags, raised when
#' the clean step does not remove a bracketed offset, e.g., "(UTC+1)", from a
#' TIMEZONE value, because the abbreviation and the offset disagree or one of
#' them cannot be checked. Uses `special_flags` when it holds records for this
#' dataset, otherwise the session environment in clean_values.R.
#'
#' @param identifier       Dataset identifier.
#' @param special_flags    Optional snapshot of
#'                         `canonicalise_levels_batch()$special_flags`.
#'                         A named list keyed by identifier, each entry
#'                         a list of per-flag records.
#' @keywords internal
#' @noRd
.per_row_from_canonicalise_special <- function(identifier,
                                                 special_flags = NULL) {
  # Resolve the per-identifier record set from either source.
  recs <- if (!is.null(special_flags) &&
              !is.null(special_flags[[identifier]])) {
    special_flags[[identifier]]
  } else if (exists("get_canonicalise_special_flags", mode = "function")) {
    get_canonicalise_special_flags(identifier)
  } else NULL

  if (is.null(recs)) return(.empty_per_row_df())
  # The records are either a data.frame, which is what
  # get_canonicalise_special_flags() returns from the session environment, or a
  # list of per-flag records, which is what the `special_flags` argument holds.
  if (is.data.frame(recs)) {
    if (nrow(recs) == 0L) return(.empty_per_row_df())
    df <- recs
  } else {
    if (length(recs) == 0L) return(.empty_per_row_df())
    df <- do.call(rbind, lapply(recs, as.data.frame, stringsAsFactors = FALSE))
  }
  data.frame(
    identifier = rep(identifier, nrow(df)),
    sheet      = df$sheet,
    row        = as.integer(df$row),
    column     = df$column,
    flag_code  = df$flag_code,
    severity   = df$severity,
    detail     = df$detail,
    stringsAsFactors = FALSE
  )
}


#' Extract SCHEMA_EMPTY_COLUMN records from the translate_errors report
#' tree. These empty-column findings live in
#' `report[[sheet]][[level]]$MISSING`; without this producer they never
#' reach the for-review workbook.
#' One record per (sheet, level, missing_column), row = NA, column = the
#' missing column name.
#'
#' @param id          Dataset identifier.
#' @param report_one  translate_errors report entry for this dataset
#'                    (named list keyed by sheet, each with Critical /
#'                    Major / Minor sub-lists).
#' @keywords internal
#' @noRd
.per_row_from_report <- function(id, report_one) {
  if (is.null(report_one) || length(report_one) == 0L) {
    return(.empty_per_row_df())
  }
  parts <- list()
  for (sheet in names(report_one)) {
    for (level in c("Critical", "Major", "Minor")) {
      entry <- report_one[[sheet]][[level]]
      if (is.null(entry)) next
      missing_cols <- entry$MISSING
      if (is.null(missing_cols) || length(missing_cols) == 0L) next
      # The glossary's general description of the flag for this severity, which
      # _FLAGS.csv and the review workbook's Summary show, rather than the
      # technical "Empty (all NA)" (which is used only if the glossary has no
      # description).
      line <- .glossary_description("SCHEMA_EMPTY_COLUMN", level) %||% "Empty (all NA)"
      parts[[length(parts) + 1L]] <- data.frame(
        identifier = rep(id, length(missing_cols)),
        sheet      = rep(sheet, length(missing_cols)),
        row        = rep(NA_integer_, length(missing_cols)),
        column     = as.character(missing_cols),
        flag_code  = rep("SCHEMA_EMPTY_COLUMN", length(missing_cols)),
        severity   = rep(toupper(level), length(missing_cols)),
        detail     = rep(line, length(missing_cols)),
        stringsAsFactors = FALSE
      )
    }
  }
  if (length(parts) == 0L) return(.empty_per_row_df())
  do.call(rbind, parts)
}


#' Aggregate per-row issues across every validator into one tidy
#' data.frame for the entire batch. Covers the three producer categories
#' documented at the top of this file.
#'
#' @param identifiers      Character vector of dataset identifiers to walk.
#' @param mc_results       validate_microclimate_batch()$results.
#' @param sl_results       sensor_length / sensor_height / soil_moisture /
#'                         date_order / logger_type merged result.
#' @param hb_results       validate_habitat_batch()$results.
#' @param schema_results   validate_schema_batch(); keyed by id/sheet.
#' @param crossref_results validate_crossref_batch() results.
#' @param ts_results       validate_timeseries + temperature merged.
#' @param temp_results     Reserved; the callers pass NULL, because the
#'   temperature
#'                         flags are merged into ts_results (in phase_validate, phases.R).
#' @param geo_results      validate_geo_batch() results.
#' @param report           batch_tr$report tree from translate_errors.
#' @param norm_orig        Snapshot of norm$data taken POST strip-
#'                         instruction-rows but BEFORE canonicalisation.
#'                         Used by the schema extractor to translate
#'                         key values back to row indices.
#' @param schema           Parsed schema (enables Allowed-values
#'                         enrichment on LEVELS violations).
#' @param cleaned_data     norm$data as validated (after CLEAN), optional.
#'                         Tells the schema extractor whether clean
#'                         renumbered a dataset's META_IDs, whose keys then
#'                         name their row by position (.meta_id_renumbered).
#' @return data.frame with the canonical per-row schema
#'         (see `.empty_per_row_df()`).
#' @noRd
gather_per_row_issues <- function(identifiers,
                                  mc_results       = NULL,
                                  sl_results       = NULL,
                                  hb_results       = NULL,
                                  schema_results   = NULL,
                                  crossref_results = NULL,
                                  ts_results       = NULL,
                                  temp_results     = NULL,
                                  geo_results      = NULL,
                                  report           = NULL,
                                  norm_orig        = NULL,
                                  schema           = NULL,
                                  canonicalise_special_flags = NULL,
                                  cleaned_data     = NULL) {
  if (length(identifiers) == 0L) return(.empty_per_row_df())

  # Validators whose batch function exposes `$per_row` directly.
  # geo_results is intentionally excluded here: its $per_row is not populated
  # at the validator level (its result is nested), so it is read below via
  # the custom .geo_to_per_row extractor instead.
  uniform_sources <- list(
    mc = mc_results, sl = sl_results, hb = hb_results,
    crossref = crossref_results, ts = ts_results, temp = temp_results
  )

  parts <- list()
  for (id in identifiers) {
    for (src in names(uniform_sources)) {
      res <- uniform_sources[[src]]
      if (is.null(res)) next
      part <- .per_row_from_result(id, res[[id]])
      # Adds one record for each Metadata row whose identifier has no
      # measurements.
      if (identical(src, "crossref")) {
        part <- tryCatch(.crossref_locate_rows(id, part, res[[id]],
                                               if (!is.null(norm_orig)) norm_orig[[id]] else NULL),
                         error = function(e) part)
        # Adds the Metadata rows that share an identifier (and Sensor_code) with
        # another row.
        part <- tryCatch(.crossref_locate_dup_rows(id, part, res[[id]],
                                                   if (!is.null(norm_orig)) norm_orig[[id]] else NULL),
                         error = function(e) part)
        # Adds the rows of the other findings that are about specific rows.
        part <- tryCatch(.crossref_locate_finding_rows(id, part, res[[id]],
                                                       if (!is.null(norm_orig)) norm_orig[[id]] else NULL),
                         error = function(e) part)
      }
      # Adds one record for each Metadata row of the sensors with the same
      # measurements (.dup_series_locate_rows).
      if (identical(src, "ts"))
        part <- tryCatch(.dup_series_locate_rows(id, part, res[[id]]$dup_marks,
                                                 if (!is.null(norm_orig)) norm_orig[[id]] else NULL),
                         error = function(e) part)
      if (nrow(part) > 0L) parts[[length(parts) + 1L]] <- part
    }

    # Custom extractors: schema (nested $details) and geo (nested
    # per-check structure). Both live in their respective validator files.
    if (!is.null(schema_results) && exists(".schema_to_per_row",
                                            mode = "function")) {
      sc_part <- .schema_to_per_row(
        id, schema_results,
        if (!is.null(norm_orig)) norm_orig[[id]] else NULL,
        schema = schema,
        cleaned_sheets = if (!is.null(cleaned_data)) cleaned_data[[id]] else NULL
      )
      if (nrow(sc_part) > 0L) parts[[length(parts) + 1L]] <- sc_part
    }
    if (!is.null(geo_results) && exists(".geo_to_per_row",
                                         mode = "function")) {
      ge_part <- .geo_to_per_row(id, geo_results[[id]])
      if (nrow(ge_part) > 0L) parts[[length(parts) + 1L]] <- ge_part
    }

    # Non-validator sources.
    if (!is.null(report)) {
      rp_part <- .per_row_from_report(id, report[[id]])
      if (nrow(rp_part) > 0L) parts[[length(parts) + 1L]] <- rp_part
    }
    cs_part <- .per_row_from_canonicalise_special(
      id, special_flags = canonicalise_special_flags
    )
    if (nrow(cs_part) > 0L) parts[[length(parts) + 1L]] <- cs_part
  }

  if (length(parts) == 0L) return(.empty_per_row_df())
  do.call(rbind, parts)
}


# Flag codes for which the app's Findings tab shows a per-flag context ("What we
# found": the offending value and why) beside the glossary description. Add a
# code to this list when .flag_context_for() can supply a context for it.
#' @noRd
.APP_CONTEXT_CODES <- c("SOIL_MOISTURE_UNIT_SUSPICIOUS", "SCHEMA_EMAIL_INVALID",
                        "CROSSREF_RDI_NOT_IN_TIMESERIES", "CROSSREF_RDI_NOT_IN_METADATA",
                        "CROSSREF_DUPLICATE_KEY", "TS_TIME_NOT_DISTINCT")

# The separator packed between examples in a context row's `examples` string. A
# control char (U+001F) so it never collides with example text; the app splits on
# the same char. intToUtf8() avoids putting a literal control byte in the source.
#' @noRd
.CTX_SEP <- intToUtf8(31L)

# One context row from a set of example strings (deduped, trimmed, capped).
#' @noRd
.context_row <- function(sheet, code, values, max_examples) {
  values <- unique(trimws(values[!is.na(values) & nzchar(values)]))
  if (!length(values)) return(NULL)
  data.frame(sheet = sheet, code = code, n = length(values),
             examples = paste(utils::head(values, max_examples), collapse = .CTX_SEP),
             note = NA_character_, stringsAsFactors = FALSE)
}

# The invalid email addresses on the People sheet, worked out again from the
# normalised data the run used, because neither the per-row gather nor the
# aggregated flag detail keeps the offending address, only the fact that an
# email was invalid. It applies the same test as check_email (.EMAIL_PATTERN)
# but keeps the address as submitted, so it can be shown. Returns a single
# context row (sheet "People"), or NULL.
#' @noRd
.email_offenders_for <- function(state, id, max_examples = 5L) {
  dl <- tryCatch(extract_data_list(state$norm), error = function(e) NULL)
  if (is.null(dl) || is.null(dl[[id]])) return(NULL)
  sheets <- dl[[id]]
  canon <- vapply(names(sheets), .canonical_sheet_name, character(1))
  pnm <- which(canon == "PEOPLE")[1]
  if (is.na(pnm)) return(NULL)
  ppl <- sheets[[pnm]]
  cols <- names(ppl)[normalise_colname(names(ppl)) %in% c("EMAIL", "SECOND_EMAIL")]
  if (!length(cols)) return(NULL)
  bad <- character(0)
  for (cc in cols) {
    v <- trimws(as.character(ppl[[cc]]))
    v <- v[!is.na(v) & nzchar(v)]
    if (length(v)) bad <- c(bad, v[!grepl(.EMAIL_PATTERN, v)])
  }
  .context_row("People", "SCHEMA_EMAIL_INVALID", bad, max_examples)
}

#' The context the app's Findings tab shows beside a flag's glossary
#' description. It is a few example strings for each sheet and code among
#' `codes`, so the submitter sees what was found, e.g., the offending unit and
#' the range of measurements, or an invalid email address. Each code takes its
#' examples from the source that suits it. The soil-moisture unit detail comes
#' from a per-row gather given only sl_results, which skips the microclimate and
#' timeseries scans and so stays fast on a very large file. The invalid emails
#' are worked out again, because the gather and the flag detail both drop them.
#' The caller calls this only when one of the codes has been raised. Returns a
#' data.frame(sheet, code, n, examples, note) with the examples separated by
#' .CTX_SEP, or NULL when there is no context.
#' @noRd
.flag_context_for <- function(state, id, codes = .APP_CONTEXT_CODES,
                              max_examples = 5L) {
  parts <- list()
  if ("SOIL_MOISTURE_UNIT_SUSPICIOUS" %in% codes) {
    pr <- tryCatch(gather_per_row_issues(
      identifiers = id, sl_results = state$sl_results,
      norm_orig = state$norm_orig, schema = state$schema),
      error = function(e) NULL)
    if (!is.null(pr) && nrow(pr)) {
      pr <- pr[pr$identifier == id &
                 pr$flag_code == "SOIL_MOISTURE_UNIT_SUSPICIOUS" &
                 !is.na(pr$detail) & nzchar(pr$detail), , drop = FALSE]
      for (sh in unique(pr$sheet)) {
        row <- .context_row(sh, "SOIL_MOISTURE_UNIT_SUSPICIOUS",
                            pr$detail[pr$sheet == sh], max_examples)
        if (!is.null(row)) parts[[length(parts) + 1L]] <- row
      }
    }
  }
  if ("SCHEMA_EMAIL_INVALID" %in% codes) {
    em <- tryCatch(.email_offenders_for(state, id, max_examples),
                   error = function(e) NULL)
    if (!is.null(em)) parts[[length(parts) + 1L]] <- em
  }
  if (any(c("CROSSREF_RDI_NOT_IN_TIMESERIES", "CROSSREF_RDI_NOT_IN_METADATA") %in% codes)) {
    um <- tryCatch(.unmatched_context_for(state, id), error = function(e) NULL)
    if (!is.null(um)) parts[[length(parts) + 1L]] <- um
  }
  if ("CROSSREF_DUPLICATE_KEY" %in% codes) {
    dk <- tryCatch(.dup_key_context_for(state, id), error = function(e) NULL)
    if (!is.null(dk)) parts[[length(parts) + 1L]] <- dk
  }
  # Every sensor whose measurements cannot be put in order within the day, each
  # with its kind and dates (from cadence_probe.R). The finding's description
  # lists at most 10 of them.
  if ("TS_TIME_NOT_DISTINCT" %in% codes) {
    tn <- tryCatch(.cad_time_kind_context(state, id), error = function(e) NULL)
    if (!is.null(tn)) parts[[length(parts) + 1L]] <- tn
  }
  if (!length(parts)) return(NULL)
  do.call(rbind, parts)
}

# The "What we found" list for CROSSREF_DUPLICATE_KEY: every repeated
# identifier, one line each, worded and ordered as the bullets of the
# description. The description shows ten; this list holds all of them. The
# context row is on the Metadata sheet, which is where the finding is.
#' @noRd
.dup_key_context_for <- function(state, id) {
  lines <- state$crossref_results[[id]]$dup_key
  if (!length(lines)) return(NULL)
  sheets <- tryCatch(names(extract_data_list(state$norm)[[id]]), error = function(e) character(0))
  mn <- grep("^metadata$", sheets, ignore.case = TRUE, value = TRUE)[1]
  data.frame(sheet = if (is.na(mn)) "Metadata" else mn, code = "CROSSREF_DUPLICATE_KEY",
             n = length(lines), examples = paste(lines, collapse = .CTX_SEP),
             note = NA_character_, stringsAsFactors = FALSE)
}

# ---- Identifiers on one side only: which rows -------------------------------
# Metadata rows whose identifier has no measurements, and measurements whose
# identifier has no Metadata row, are listed one by one under their finding in
# the app, with their position in the submitted file, so the submitter does not
# have to search. The row numbers are read again from the submitted file itself,
# because loading removes the instruction, note and template rows and renumbers
# the rest, so a row number taken from the loaded data could be wrong. Only an
# xlsx or xls file gives row numbers, and only when the file holds as many rows
# with the identifier as the loaded sheet does; otherwise the identifier is
# listed without them. A parquet file has no rows a submitter can open.

# What the row numbers in these lists are, said once above the list, so a row
# number can only be read one way: the submitted file's, as Excel numbers its
# rows, the row of column names included.
#' @noRd
.ROWS_NOTE <- paste("Row numbers are those of your file as you submitted it, as Excel shows them",
                    "on the left, where the row with the column names is row 1.")

# "row 18", "rows 5, 9, 13 and 17 to 29", "rows 2 to 1,153, ... and 4 more stretches".
#' @noRd
.row_stretches <- function(rows, max_n = 4L) {
  rows <- sort(unique(as.integer(rows)))
  if (!length(rows)) return("")
  big <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
  br <- c(0L, which(diff(rows) != 1L), length(rows))
  st <- vapply(seq_len(length(br) - 1L), function(i) {
    a <- rows[br[i] + 1L]; b <- rows[br[i + 1L]]
    if (a == b) big(a) else paste(big(a), "to", big(b))
  }, character(1))
  txt <- if (length(st) == 1L) st
         else if (length(st) <= max_n) paste(paste(st[-length(st)], collapse = ", "), "and", st[length(st)])
         else sprintf("%s and %s more stretch%s", paste(st[seq_len(max_n)], collapse = ", "),
                      big(length(st) - max_n), if (length(st) - max_n == 1L) "" else "es")
  paste(if (length(rows) == 1L) "row" else "rows", txt)
}

# The path of the submitted workbook a dataset came from, or NA. It is the run's
# input file (xlsx or xls) whose name without extension is the dataset's
# identifier (an upload of one workbook), and only if exactly one such file
# still exists.
#' @noRd
.submitted_path <- function(state, id) {
  paths <- as.character(state$paths %||% character(0))
  paths <- paths[!is.na(paths) & file.exists(paths)]
  hit <- paths[tools::file_path_sans_ext(basename(paths)) == id &
                 tolower(tools::file_ext(paths)) %in% c("xlsx", "xls")]
  if (length(hit) == 1L) hit else NA_character_
}

# The file rows (as Excel numbers them) of each of `ids` on one sheet of the
# submitted workbook: a named list, id -> rows. An identifier is left out when
# the file holds a different number of rows with it than the loaded sheet
# `loaded` does, so a row number is never a guess.
#' @noRd
.submitted_rows <- function(path, sheet, ids, loaded) {
  if (is.na(path) || !length(ids) || !is.data.frame(loaded)) return(list())
  if (!sheet %in% readxl::excel_sheets(path)) return(list())
  raw <- suppressMessages(readxl::read_excel(path, sheet = sheet, col_names = FALSE,
           col_types = "text", range = readxl::cell_limits(c(1L, 1L), c(NA, NA)),
           .name_repair = "minimal"))
  if (!nrow(raw)) return(list())
  # The header row is the first row, within the first 50 rows, that has a
  # Raw_data_identifier cell.
  hdr <- NA_integer_; col <- NA_integer_
  for (i in seq_len(min(nrow(raw), 50L))) {
    cells <- tolower(trimws(unlist(raw[i, ], use.names = FALSE)))
    j <- which(grepl("^raw[_. ]?data[_. ]?identifier", cells))
    if (length(j)) { hdr <- i; col <- j[1]; break }
  }
  if (is.na(hdr)) return(list())
  v <- trimws(as.character(raw[[col]]))
  rows <- seq_along(v)
  keep <- rows > hdr & !is.na(v) & v %in% ids
  in_file <- split(rows[keep], v[keep])
  lc <- find_rdi_col(loaded)
  if (is.na(lc)) return(list())
  n_loaded <- table(trimws(as.character(loaded[[lc]])))
  ok <- names(in_file)[vapply(names(in_file), function(x)
    identical(length(in_file[[x]]), as.integer(n_loaded[x])), logical(1))]
  in_file[ok]
}

# "16", "16 and 20", "16, 20 and 31".
#' @noRd
.and_join <- function(x) {
  x <- as.character(x)
  if (length(x) <= 1L) x else paste(paste(x[-length(x)], collapse = ", "), "and", x[length(x)])
}

# The meta_ids the submitter gave to each of `ids` on the loaded Metadata sheet,
# as submitted and before cleaning renumbers them: a named list, id -> meta_ids.
# Empty when the sheet's meta_ids cannot identify a row: one is blank, or one is
# used twice. The licence overview uses the same rule.
#' @noRd
.submitted_meta_ids <- function(md, ids) {
  if (!is.data.frame(md) || !nrow(md)) return(list())
  mi <- find_col(md, "META_ID"); rc <- find_rdi_col(md)
  if (is.na(mi) || is.na(rc)) return(list())
  m <- trimws(as.character(md[[mi]]))
  if (anyNA(m) || any(!nzchar(m)) || anyDuplicated(m)) return(list())
  r <- trimws(as.character(md[[rc]]))
  keep <- !is.na(r) & r %in% ids
  split(m[keep], r[keep])
}

# The first and last date of each of `ids`' measurements on one cleaned
# timeseries sheet: a named list, id -> c(first, last) as "YYYY-MM-DD".
# Measurements without a complete date are left out.
#' @noRd
.reading_spans <- function(df, ids) {
  if (!is.data.frame(df) || !nrow(df)) return(list())
  rc <- find_rdi_col(df)
  if (is.na(rc)) return(list())
  r <- trimws(as.character(df[[rc]]))
  idx <- which(!is.na(r) & r %in% ids)
  if (!length(idx)) return(list())
  up <- toupper(names(df))
  part <- function(key) { j <- which(up == key)[1]; if (is.na(j)) rep(NA, length(idx)) else df[[j]][idx] }
  d <- .cs_date(part("YEAR"), part("MONTH"), part("DAY"))
  ok <- !is.na(d)
  if (!any(ok)) return(list())
  lapply(split(d[ok], r[idx][ok]), function(x) format(range(x)))
}

# The "What we found" lists for CROSSREF_RDI_NOT_IN_TIMESERIES and
# CROSSREF_RDI_NOT_IN_METADATA. Each list has every identifier, in the order of
# the finding's groups (.UNMATCHED_TEXTS), worded like its bullet in the finding
# and followed by where it is in the submitted file. The finding itself shows at
# most 10 and says the rest are "all listed under this finding", so these lists
# have no cap. Both context rows are on the Metadata sheet, as both findings
# are.
#' @noRd
.unmatched_context_for <- function(state, id, max_examples = Inf) {
  u <- state$crossref_results[[id]]$unmatched
  so <- state$norm_orig[[id]]
  if (is.null(u) || is.null(so)) return(NULL)
  big <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
  mn <- if (!is.null(u$meta_sheet) && u$meta_sheet %in% names(so)) u$meta_sheet
        else grep("^metadata$", names(so), ignore.case = TRUE, value = TRUE)[1]
  if (is.na(mn)) return(NULL)
  path <- .submitted_path(state, id)
  ordered <- function(ids, txt, kinds, side) {
    t <- unname(txt[ids]); t[is.na(t)] <- ids[is.na(t)]
    k <- if (is.data.frame(kinds)) kinds$kind[match(ids, kinds$id)] else rep(NA_character_, length(ids))
    o <- order(match(k, names(.UNMATCHED_TEXTS[[side]]$kinds)))
    list(ids = trimws(ids[o]), txt = t[o])
  }
  parts <- list()
  if (length(u$meta_not_in_ts)) {
    m <- ordered(u$meta_not_in_ts, u$meta_text, u$meta_kinds, "meta")
    fr <- tryCatch(.submitted_rows(path, mn, m$ids, so[[mn]]), error = function(e) list())
    mid <- tryCatch(.submitted_meta_ids(so[[mn]], m$ids), error = function(e) list())
    ex <- vapply(seq_along(m$ids), function(i) {
      r <- fr[[m$ids[i]]]; k <- mid[[m$ids[i]]]
      where <- c(if (length(r)) .row_stretches(r),
                 if (length(k)) sprintf("meta_id%s %s", if (length(k) == 1L) "" else "s",
                                        .and_join(k)))
      if (!length(where)) return(m$txt[i])
      sprintf("%s: %s sheet, %s", m$txt[i], mn,
              if (length(where) == 2L) sprintf("%s (%s)", where[1], where[2]) else where)
    }, character(1))
    parts[[length(parts) + 1L]] <- data.frame(sheet = mn, code = "CROSSREF_RDI_NOT_IN_TIMESERIES",
      n = length(ex), examples = paste(ex[seq_len(min(length(ex), max_examples))], collapse = .CTX_SEP),
      note = if (length(fr)) .ROWS_NOTE else NA_character_, stringsAsFactors = FALSE)
  }
  if (length(u$ts_not_in_meta)) {
    t <- ordered(u$ts_not_in_meta, u$ts_text, u$ts_kinds, "ts")
    where <- stats::setNames(vector("list", length(t$ids)), t$ids)
    any_rows <- FALSE
    # The dates come from the cleaned sheet, whose Year, Month and Day are
    # read the same way for every format (a parquet or csv has no Excel rows,
    # but its measurements have dates).
    clean <- tryCatch(extract_data_list(state$norm)[[id]], error = function(e) NULL)
    for (s in intersect(u$ts_sheets %||% character(0), names(so))) {
      df <- so[[s]]; rc <- find_rdi_col(df)
      if (is.na(rc)) next
      n_on <- table(trimws(as.character(df[[rc]])))
      here <- intersect(t$ids, names(n_on))
      if (!length(here)) next
      fr <- tryCatch(.submitted_rows(path, s, here, df), error = function(e) list())
      if (length(fr)) any_rows <- TRUE
      span <- tryCatch(.reading_spans(if (!is.null(clean)) clean[[s]] else NULL, here),
                       error = function(e) list())
      for (x in here) {
        r <- fr[[x]]; sp <- span[[x]]
        # "measurements", not "readings".
        where[[x]] <- c(where[[x]], sprintf("%s measurement%s on the '%s' sheet%s%s", big(n_on[[x]]),
          if (n_on[[x]] == 1L) "" else "s", s,
          if (length(sp) == 2L) if (sp[1] == sp[2]) paste0(", on ", sp[1])
                                else sprintf(", from %s to %s", sp[1], sp[2]) else "",
          if (length(r)) paste0(", ", .row_stretches(r)) else ""))
      }
    }
    ex <- vapply(seq_along(t$ids), function(i) {
      w <- where[[t$ids[i]]]
      if (length(w)) paste0(t$txt[i], ": ", paste(w, collapse = "; ")) else t$txt[i]
    }, character(1))
    parts[[length(parts) + 1L]] <- data.frame(sheet = mn, code = "CROSSREF_RDI_NOT_IN_METADATA",
      n = length(ex), examples = paste(ex[seq_len(min(length(ex), max_examples))], collapse = .CTX_SEP),
      note = if (any_rows) .ROWS_NOTE else NA_character_, stringsAsFactors = FALSE)
  }
  if (!length(parts)) return(NULL)
  do.call(rbind, parts)
}

# The review workbook marks the Metadata rows whose identifier has no
# measurements: one per-row record for each such row on the loaded Metadata
# sheet (`sheets_orig`, the sheets the workbook writes), next to the one
# sheet-level record. The sheet-level record carries the finding's own text and
# advice, which the Summary shows in one row together with the count and numbers
# of those rows (.build_summary_df). Without it, the Summary would show the
# glossary's general text instead.
#
# Each row's mark is "'X' has no measurements in the time series sheet", where X
# is the identifier. When the finding names a likely partner for the identifier,
# a second sentence follows. It is, e.g., "The time series sheet has 'P', which
# looks like the same identifier written another way." or "..., which matches it
# apart from its capitals." The identifier comes first and keeps its quotes,
# because the Summary takes its Example value from the first quoted text in the
# mark.
#' @noRd
.crossref_locate_rows <- function(id, part, res, sheets_orig) {
  u <- res$unmatched
  if (is.null(u) || !length(u$meta_not_in_ts) || is.null(sheets_orig)) return(part)
  mn <- if (!is.null(u$meta_sheet) && u$meta_sheet %in% names(sheets_orig)) u$meta_sheet
        else grep("^metadata$", names(sheets_orig), ignore.case = TRUE, value = TRUE)[1]
  if (is.na(mn)) return(part)
  md <- sheets_orig[[mn]]
  rc <- find_rdi_col(md)
  if (is.na(rc)) return(part)
  ids <- trimws(as.character(md[[rc]]))
  want <- trimws(u$meta_not_in_ts)
  hit <- which(ids %in% want)
  if (!length(hit)) return(part)
  k <- u$meta_kinds
  at <- if (is.data.frame(k) && nrow(k)) match(ids[hit], trimws(k$id)) else rep(NA_integer_, length(hit))
  partner <- if (is.data.frame(k) && nrow(k)) k$partner[at] else rep(NA_character_, length(hit))
  kind <- if (is.data.frame(k) && nrow(k)) k$kind[at] else rep(NA_character_, length(hit))
  how <- ifelse(!is.na(kind) & kind == "capitals", "which matches it apart from its capitals.",
                "which looks like the same identifier written another way.")
  mark <- sprintf("'%s' has no measurements in the time series sheet", ids[hit])
  mark <- ifelse(is.na(partner), mark,
                 sprintf("%s. The time series sheet has '%s', %s", mark, partner, how))
  rows <- data.frame(identifier = id, sheet = mn, row = hit, column = rc,
                     flag_code = "CROSSREF_RDI_NOT_IN_TIMESERIES", severity = "CRITICAL",
                     detail = mark, stringsAsFactors = FALSE)
  rbind(part, rows[, names(part), drop = FALSE])
}


# The Metadata rows that share a Raw_data_identifier (together with the
# Sensor_code) with another row are marked too. Each gets one per-row record on
# the loaded Metadata sheet (`sheets_orig`, the sheets the workbook writes and
# the Your file tab shows), next to the one sheet-level record. The sheet-level
# record carries the finding's own text and advice, which the Summary shows in
# one row together with the count and numbers of those rows (the same pairing as
# .crossref_locate_rows). A row's mark is the finding's own bullet for its
# identifier (e.g., "Raw_data_identifier X: 2 Metadata rows, 2021-01-01 to
# 2021-06-30 ..."), so no new wording is needed.
#
# The rows are the ones the check found (`res$dup_rows`, positions in the sheet
# it read). They are used only when the submitted sheet has as many rows and the
# same identifier on each of them, so a mark is never put on a row where the
# duplicate was not found. The record's column names the identifier column and,
# where the sheet has one, the Sensor_code column, because the cells in those
# columns are the ones that repeat.
#' @noRd
.crossref_locate_dup_rows <- function(id, part, res, sheets_orig) {
  rows <- as.integer(res$dup_rows)
  if (!length(rows) || is.null(sheets_orig)) return(part)
  mn <- grep("^metadata$", names(sheets_orig), ignore.case = TRUE, value = TRUE)[1]
  if (is.na(mn)) return(part)
  md <- sheets_orig[[mn]]
  rc <- find_rdi_col(md)
  if (!is.data.frame(md) || is.na(rc)) return(part)
  if (!identical(nrow(md), as.integer(res$dup_meta_rows)) || any(rows > nrow(md))) return(part)
  ids <- trimws(as.character(md[[rc]]))[rows]
  if (!identical(tolower(ids), tolower(as.character(res$dup_row_ids)))) return(part)
  lines <- as.character(res$dup_key)
  line_ids <- as.character(res$dup_key_ids)
  detail <- vapply(ids, function(x) {
    own <- lines[length(line_ids) == length(lines) & line_ids %in% x]
    if (length(own)) paste(own, collapse = " ") else sprintf("Raw_data_identifier %s", x)
  }, character(1), USE.NAMES = FALSE)
  # The columns that make the key: the identifier, and the Sensor_code where the
  # sheet has one: their cells are the ones that repeat.
  sc <- find_sensor_col(md)
  key_cols <- c(rc, if (!is.na(sc)) sc)
  rec <- data.frame(identifier = id, sheet = mn, row = rows,
                    column = paste(key_cols, collapse = ", "),
                    flag_code = "CROSSREF_DUPLICATE_KEY", severity = "CRITICAL",
                    detail = detail, stringsAsFactors = FALSE)
  rbind(part, rec[, names(part), drop = FALSE])
}

# The rows of the findings for which validate_crossref() recorded specific rows
# (its `row_findings`): Metadata rows whose identifier is reused for several
# measurements that the columns of the timeseries sheet cannot tell apart; the
# rows nobody owns; the repeated META_ID; YES answers with no species data
# behind them; and People rows with a meta_id or SURVEY_ID that points nowhere.
#
# Each row gets one per-row record, on the sheet and column the finding names,
# with the finding's line for that row as its detail. The rows are those of the
# sheet the check read. They are used only when the submitted sheet has as many
# rows and, for the rows found by their identifier, the same identifier on each,
# so a mark is never put on a row where the problem was not found.
#' @noRd
.crossref_locate_finding_rows <- function(id, part, res, sheets_orig) {
  fl <- res$row_findings
  if (!length(fl) || is.null(sheets_orig)) return(part)
  out <- list()
  for (f in fl) {
    sent <- sheets_orig[[f$sheet]]
    if (!is.data.frame(sent) || !identical(nrow(sent), as.integer(f$n)) ||
        any(f$rows > nrow(sent))) next
    if (identical(f$verify, "rdi")) {
      rc <- find_rdi_col(sent)
      if (is.na(rc) ||
          !identical(tolower(trimws(as.character(sent[[rc]]))[f$rows]), tolower(f$check))) next
    }
    at <- match(normalise_colname(f$column), normalise_colname(names(sent)))
    out[[length(out) + 1L]] <- data.frame(
      identifier = id, sheet = f$sheet, row = f$rows,
      column = if (is.na(at)) f$column else names(sent)[at],
      flag_code = f$code, severity = f$severity,
      detail = rep(f$detail, length(f$rows)), stringsAsFactors = FALSE)
  }
  if (!length(out)) return(part)
  rbind(part, do.call(rbind, out)[, names(part), drop = FALSE])
}
