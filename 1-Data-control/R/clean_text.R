# =============================================================================
# clean_text.R
#
# Character-level cleaning passes that run upstream of every validator.
# Two independent passes, both operating on `norm$data[[id]][[sheet]]`:
#
#   1. NA sentinel coercion          ("NA" / "N/A" / "null" -> real NA)
#   2. Double-encoded UTF-8 repair   ("LÃ³pez" -> "López")
#
# Each pass has its own batch entry point (normalise_na_sentinels_batch,
# normalise_mojibake_batch). phase_clean() in phases.R calls them in the
# Clean phase, with other steps in between. Both emit transformation-log records
# per column mutated.
# =============================================================================


# =============================================================================
# SECTION 1 - NA SENTINEL COERCION
# =============================================================================

# Replace texts that stand for a missing value (NA sentinels) with a real NA in
# every sheet.
#
# Some submitters type "NA", "N/A", "#N/A" or "null" into Excel cells instead of
# leaving them blank. readxl and arrow read those cells as text, not as R's NA,
# so later checks see them as non-missing, non-numeric measurements and report
# findings that are not real.
#
# Example this prevents: in a long-form parquet file where every row of the
# Metadata column Sensor_length holds the text "NA", check_range_schema()
# reported a SCHEMA_RANGE_VIOLATION ("non-numeric: NA") for each row. Once the
# texts are real NAs, the check skips them, which is correct because an empty
# Sensor_length is legitimate for a point sensor. Checking whether a row should
# have had a value there is a separate concern that is not handled here.
#
# This is the first cleaning step of phase_clean() in phases.R. It runs after
# strip_instruction_rows() (in phase_load), so rows that are removed anyway are
# not scanned. It runs before the quality diagnostics
# (validate_quality_batch()), so those see real NAs.
#
# Each column with at least one replacement gets one transformations log record
# (stage "normalise_na_sentinels", kind "coerce_value"). Its original value is
# the sentinel texts found, without repeats, and its canonical value is NA.
# =============================================================================


# ---- Sentinel vocabulary ----------------------------------------------------
# The list is closed and case-sensitive. Whitespace around a value is trimmed
# before matching, so "  NA  " and "NA" both match. To recognise a new text, add
# it here instead of writing a separate matcher where the list is used.
#
# Not included deliberately:
#   ""         - empty strings are already converted to NA by most
#                readers; including them here would also flag any genuine
#                empty-string data (rare but legal) as "coerced".
#   "-"        - legitimate as a separator in free-text fields.
#   "?"        - sometimes meaningful (uncertain-but-present).
.NA_SENTINELS <- c(
  "NA", "N/A", "n/a", "N/a", "n/A",     # classic NA variants
  "#N/A", "#NA",                         # Excel error strings
  "NaN", "nan", "NAN",                   # numeric NaN as string
  "NULL", "null", "Null",                # DB / Python-style
  "None", "none", "NONE"                 # Python-style
)


# ---- Per-sheet helper -------------------------------------------------------
#' Replace NA-sentinel strings with real NA in one sheet.
#'
#' Goes through every character column. Cells that match one of the texts in
#' \code{.NA_SENTINELS} (after trimws) become NA. Each column with at least one
#' replacement gets one transformations log record.
#'
#' Large timeseries sheets are skipped to save time. Their measurement columns
#' are numeric, so they cannot hold the text "NA", and their text columns
#' (timestamps, identifiers) in practice never contain such texts. Scanning a
#' 40M-row timeseries sheet, without a single hit, costs about 45 s per dataset.
#'
#' A sheet is skipped only when it looks like a timeseries sheet
#' (\code{is_timeseries_sheet()}) and has at least
#' \code{.SENTINEL_SKIP_MIN_ROWS} rows. The row count is needed because a
#' long-form parquet file is split into sheets by its SheetName column, and the
#' Metadata sheet then keeps the inherited \code{RAW_DATA_IDENTIFIER} and
#' \code{TIME_DIFFERENCE} columns, which makes \code{is_timeseries_sheet()} TRUE
#' for a Metadata sheet of e.g. 576 rows. Without the row count, such a sheet
#' would be skipped and its sentinels (e.g., 288 \code{Sensor_shielding_type}
#' cells) would stay. If \code{is_timeseries_sheet()} is not loaded yet (e.g.,
#' in standalone smoke tests), every sheet is scanned.
#'
#' @param df          A data.frame.
#' @param identifier  Dataset identifier (for the transformation log).
#' @param sheet       Sheet name (for the transformation log).
#' @return            A data.frame with sentinels coerced to NA.
#' @keywords internal
#' @noRd

# Row-count gate for the TS-skip. Chosen so Metadata / People /
# VegetationMetadata (typically <1000 rows) always get scanned, and
# actual TS sheets (tens of thousands to tens of millions of rows)
# get skipped.
.SENTINEL_SKIP_MIN_ROWS <- 10000L

#' Is this column the COUNTRY_CODE column? Normalised like a schema name
#' (uppercase, whitespace -> underscore, trailing "*" stripped) so
#' "Country_code", "Country code", "COUNTRY_CODE*" all match.
#' @keywords internal
#' @noRd
.is_country_code_name <- function(nm) {
  gsub("\\s+", "_", toupper(trimws(sub("\\*$", "", nm)))) == "COUNTRY_CODE"
}

normalise_na_sentinels_one <- function(df, identifier, sheet) {
  if (is.null(df) || nrow(df) == 0L || ncol(df) == 0L) return(df)

  if (nrow(df) >= .SENTINEL_SKIP_MIN_ROWS &&
      exists("is_timeseries_sheet", mode = "function") &&
      isTRUE(is_timeseries_sheet(df))) {
    return(df)
  }

  for (col_name in names(df)) {
    x <- df[[col_name]]
    if (!is.character(x)) next

    # In COUNTRY_CODE, "NA" is the ISO 3166-1 alpha-2 code of Namibia, not a
    # missing value, so the bare "NA" is left out of the sentinel list for that
    # column. Every other sentinel (N/A, NULL, None, NaN, ...) is still
    # converted there. drop_na_ghost_rows() is careful in a similar way: an
    # identifier
    # such as "NA_PLOT01" is only dropped as a ghost row when it is not in the
    # Metadata sheet and the row has no date.
    col_sentinels <- if (.is_country_code_name(col_name))
      setdiff(.NA_SENTINELS, "NA") else .NA_SENTINELS

    mask <- !is.na(x) & trimws(x) %in% col_sentinels
    n_hit <- sum(mask)
    if (n_hit == 0L) next

    unique_hits <- unique(trimws(x[mask]))
    record_transformation(
      identifier = identifier,
      stage      = "normalise_na_sentinels",
      kind       = "coerce_value",
      sheet      = sheet,
      column     = col_name,
      original   = paste(unique_hits, collapse = ", "),
      canonical  = NA_character_,
      n_affected = n_hit,
      sample     = .summarise_sample(mask),
      note       = sprintf(
        "Replaced %d cell(s) containing literal NA-sentinel string(s) (%s) with real NA. Downstream type / range / levels checks now skip these rows correctly.",
        n_hit, paste(unique_hits, collapse = ", ")
      )
    )

    x[mask] <- NA_character_
    df[[col_name]] <- x
  }

  df
}


# ---- Batch wrapper ----------------------------------------------------------
#' Walk every sheet of every dataset in a normalised_data object.
#'
#' Mirrors the canonicalise_levels_batch() pattern: iterate identifiers,
#' iterate sheets, delegate per-sheet work.
#'
#' @param norm  A normalised_data object (or the inner data list directly).
#' @return      The same shape, with sentinel strings converted to NA.
#' @noRd
normalise_na_sentinels_batch <- function(norm) {
  data <- if (inherits(norm, "normalised_data")) norm$data else norm

  for (id in names(data)) {
    tryCatch({
    sheets <- data[[id]]
    if (is.null(sheets) || length(sheets) == 0L) next
    for (sn in names(sheets)) {
      sheets[[sn]] <- normalise_na_sentinels_one(sheets[[sn]], id, sn)
    }
    data[[id]] <- sheets
    }, error = function(e) {
      .note_check_error("normalise_na_sentinels", id, e)
      warning(sprintf(
      "normalise_na_sentinels [%s]: %s (dataset left unchanged)",
      id, conditionMessage(e)))
    })
  }

  if (inherits(norm, "normalised_data")) {
    norm$data <- data
    norm
  } else {
    data
  }
}


# =============================================================================
# SECTION 2 - DOUBLE-ENCODED UTF-8 REPAIR
# =============================================================================

# Detect and repair double-encoded UTF-8 text (mojibake) in the data itself.
#
# Some Excel files contain text that was UTF-8, was read as Latin-1
# (Windows-1252) somewhere in the submitter's tools, and was then saved as UTF-8
# again. Each byte of a non-ASCII character is then treated as a character of
# its own, which doubles the byte count. readxl returns what the file contains,
# so the damaged text arrives as it is:
#
#   'é' is the bytes C3 A9. Read as Latin-1 these are the characters 'Ã' and '©', and saving those as UTF-8 stores 'Ã©'.
#   '®' is the bytes C2 AE, which become 'Â®' in the same way.
#
# The damaged text ends up wherever the PDF report and the review workbook show
# text from the submitter, such as plot titles, the Metadata and People sheets
# and logger-type labels. The UTF-8-safe PNG device in report_plots.R only fixes
# mojibake that arises when a plot is drawn, so the data itself has to be
# repaired, here.
#
# Examples seen in practice: accented characters in names on the People sheet,
# and the METADATA.LOGGER_TYPE value 'Button (PendantÂ® MX Water)', which
# appeared in the title of a temperature plot.
#
# Detection: a character from U+00C2 to U+00DF followed by one from U+0080 to
# U+00BF (the comment on .MOJIBAKE_PATTERN below explains why).
#
# Repair: iconv(x, from = "UTF-8", to = "latin1") turns each character back into
# its Latin-1 byte, and Encoding(x) <- "UTF-8" then reads those bytes as UTF-8
# without changing them. For mojibake this gives back the original text. If a
# string has characters that do not exist in Latin-1 (e.g., Greek letters or
# emoji), iconv returns NA and the repair is skipped. The string is then left as
# it was submitted, because the module keeps the text as submitted rather than
# guessing.
#
# Position: step 3 of phase_clean() in phases.R, after the quality diagnostics
# and before canonicalise_levels_batch(), which canonicalises the values. It
# runs before the checks, so flag descriptions, plot titles and People roles all
# see the repaired text.
# =============================================================================


# The fingerprint of double-encoded UTF-8: a character from U+00C2 to U+00DF
# followed by one from U+0080 to U+00BF. This is the full signature of a 2-byte
# UTF-8 character (U+0080 to U+07FF) misread as Latin-1:
#
#   * The first byte of a 2-byte UTF-8 character is always 0xC2 to 0xDF, which Latin-1 shows as U+00C2 (Â) to U+00DF (ß).
#   * The second byte is always 0x80 to 0xBF, which Latin-1 shows as U+0080 to U+00BF.
#
# The cases seen so far (e.g., ® and the accented letters ó, á, í and Á) only
# use U+00C2 and U+00C3. The range goes up to U+00DF at almost no risk of false
# matches, because a character in U+0080 to U+00BF right after such a letter is
# itself very unusual, and it also covers Central European, Cyrillic and Greek
# text should it ever appear.
#
# Not caught:
#   * 3-byte UTF-8 mojibake (e.g., em dash, smart quotes, €, CJK). Its signature is three characters: one from U+00E0 to U+00EF, then two from U+0080 to U+00BF.
#   * Mojibake from Windows-1252, where the bytes 0x80 to 0x9F show as printable characters (e.g., € † … Š Œ Ž).
# TODO: Improve this feature to repair these two cases.
.MOJIBAKE_PATTERN <- "[\u00C2-\u00DF][\u0080-\u00BF]"


#' Does each string carry the fingerprint of double-encoded UTF-8?
#'
#' Returns a logical vector. An NA gives FALSE (not NA), and NULL or an empty
#' vector gives logical(0).
#' @keywords internal
#' @noRd
.looks_like_mojibake <- function(x) {
  if (is.null(x) || length(x) == 0L) return(logical(0))
  grepl(.MOJIBAKE_PATTERN, x, perl = TRUE)
}


#' Attempt to decode one UTF-8 layer. Returns the decoded string on success,
#' `NA_character_` when the decode would fail (chars outside Latin-1 range).
#' @keywords internal
#' @noRd
.decode_one_utf8_layer <- function(x) {
  # iconv with sub = NA makes out-of-Latin-1 chars trigger NA instead of
  # the "?" substitution marker. Marking Encoding afterwards tells R to
  # reinterpret the bytes as UTF-8 without another transformation pass.
  out <- iconv(x, from = "UTF-8", to = "latin1", sub = NA)
  Encoding(out[!is.na(out)]) <- "UTF-8"
  out
}


#' Shorten a paired (before, after) sample to a snippet around the first
#' mojibake match in `before`.
#'
#' The snippet is about 2 * `window` characters long, with an ellipsis at each
#' end that was cut; a short cell is returned whole. This keeps the
#' transformations log table readable when a cell holds over 1000 characters of
#' prose (an Experiment_design cell can have over 2000, and the full before and
#' after pair took up 2 PDF pages). The repaired character is always inside the
#' snippet, with enough text around it for a reader to see where it is, e.g.,
#' `...covering a 7Â°C span...` becomes `...covering a 7°C span...`.
#' @keywords internal
#' @noRd
.trim_mojibake_sample <- function(before, after, window = 40L) {
  if (is.null(before) || is.null(after) ||
      is.na(before)   || is.na(after)) return(list(b = before, a = after))
  # Strip names that leak through from x[commit_idx] subsetting -
  # downstream writers expect plain character, not named.
  before <- unname(before); after <- unname(after)
  nb <- nchar(before)
  if (nb <= 2L * window + 20L) return(list(b = before, a = after))

  m <- regexpr(.MOJIBAKE_PATTERN, before, perl = TRUE)
  if (m <= 0L) {
    # Defensive: the caller makes sure `before` has a match. If the pattern ever
    # changed and no longer matched, the sample is just cut to 2 * window
    # characters, so it stays short.
    return(list(
      b = paste0(substring(before, 1L, 2L * window), "\u2026"),
      a = paste0(substring(after,  1L, 2L * window), "\u2026")
    ))
  }

  match_len <- attr(m, "match.length")   # 2 for 2-byte fingerprint
  start_b   <- max(1L, m - window)
  end_b     <- min(nb, m + match_len - 1L + window)
  b_snip    <- substring(before, start_b, end_b)

  # Each mojibake pair in `before` is one character in `after`. To cut the same
  # part of the text from `after`, the end is moved back by (match_len minus 1)
  # for every match inside the snippet of `before`. Everything before the first
  # match is identical in both strings, so the start is the same.
  win_matches <- gregexpr(.MOJIBAKE_PATTERN, b_snip, perl = TRUE)[[1]]
  n_in_win    <- if (any(win_matches > 0L)) length(win_matches) else 0L
  shift       <- n_in_win * (match_len - 1L)

  start_a <- start_b
  end_a   <- min(nchar(after), end_b - shift)
  a_snip  <- substring(after, start_a, end_a)

  lead    <- if (start_b > 1L) "\u2026" else ""
  trail_b <- if (end_b < nb) "\u2026" else ""
  trail_a <- if (end_a < nchar(after)) "\u2026" else ""

  list(
    b = paste0(lead, b_snip, trail_b),
    a = paste0(lead, a_snip, trail_a)
  )
}


#' Repair the mojibake in a character vector.
#'
#' Entries without mojibake are returned unchanged, including NA and empty
#' strings. Returns a list with:
#'   * `repaired` - the character vector with the repairs made
#'   * `n_repaired` - the number of cells that were changed
#'   * `sample_before` / `sample_after` - up to 3 paired samples for the transformations log record, each shortened by `.trim_mojibake_sample()` so that long text cells do not make the log or the PDF table too long.
#' @keywords internal
#' @noRd
.repair_mojibake_vec <- function(x) {
  n <- length(x)
  repaired <- x
  changed_mask <- rep(FALSE, n)

  na_mask  <- is.na(x)
  candidates <- !na_mask & .looks_like_mojibake(x)
  if (!any(candidates)) {
    return(list(repaired = repaired, n_repaired = 0L,
                sample_before = character(0), sample_after = character(0)))
  }

  # Only the candidates are decoded, and only one layer. Text that was
  # mis-encoded more than once is rare, and it is left as submitted: after one
  # decode it still has the fingerprint, so the safety checks below reject it.
  decoded <- .decode_one_utf8_layer(x[candidates])

  # Safety gates - only commit when:
  #   * decode succeeded (non-NA)
  #   * decoded string is non-empty (sanity)
  #   * decoded string is VALID UTF-8 (no malformed sequences)
  #   * decoded string no longer carries the fingerprint (otherwise
  #     we'd be leaving mojibake behind or this wasn't actually
  #     mojibake - preserve instead of half-fixing)
  decode_ok <- !is.na(decoded) & nzchar(decoded) &
    validUTF8(decoded) & !.looks_like_mojibake(decoded)

  commit_idx <- which(candidates)[decode_ok]
  if (length(commit_idx) == 0L) {
    return(list(repaired = repaired, n_repaired = 0L,
                sample_before = character(0), sample_after = character(0)))
  }

  repaired[commit_idx] <- decoded[decode_ok]
  changed_mask[commit_idx] <- TRUE

  n_repaired <- length(commit_idx)
  n_sample   <- min(3L, n_repaired)
  sample_before <- utils::head(x[commit_idx], n_sample)
  sample_after  <- utils::head(repaired[commit_idx], n_sample)

  # Shorten each paired sample to the text around the repaired character. Short
  # cells are kept whole; long prose cells (2000+ characters) come back as
  # `...context ABC...` / `...context XYZ...` snippets. unname() removes the
  # names that Map/vapply inherit from the x[commit_idx] subsetting, because the
  # code that uses the samples expects plain character vectors.
  trimmed <- Map(.trim_mojibake_sample,
                 unname(sample_before), unname(sample_after))
  sample_before <- unname(vapply(trimmed, function(t) t$b, character(1)))
  sample_after  <- unname(vapply(trimmed, function(t) t$a, character(1)))

  list(repaired = repaired, n_repaired = n_repaired,
       sample_before = sample_before, sample_after = sample_after)
}


#' Repair mojibake in every character column of one sheet.
#'
#' Non-character columns (numeric, Date, POSIXct, logical) pass through
#' untouched. Factor columns get repaired at their levels (preserving the
#' factor structure). One transformation record per column repaired.
#'
#' @param df          A data.frame (one sheet).
#' @param sheet       Sheet name (for the transformation record).
#' @param identifier  Dataset identifier. Pass NULL to skip transformation
#'                    logging (useful for isolated testing).
#' @return List with `df` (possibly mutated) and `cols_repaired` (character
#'   vector of column names touched, for debugging / test assertions).
#' @noRd
normalise_mojibake_one <- function(df, sheet, identifier = NULL) {
  if (is.null(df) || !is.data.frame(df) || ncol(df) == 0L) {
    return(list(df = df, cols_repaired = character(0)))
  }

  cols_repaired <- character(0)
  for (col_name in names(df)) {
    col <- df[[col_name]]
    is_fct <- is.factor(col)
    # Only character and factor columns are repaired; all other types (e.g.,
    # numeric, Date, POSIXct, logical, list) are skipped.
    if (!(is.character(col) || is_fct)) next

    if (is_fct) {
      lvls_result <- .repair_mojibake_vec(levels(col))
      if (lvls_result$n_repaired == 0L) next
      levels(col) <- lvls_result$repaired
      df[[col_name]] <- col
      cols_repaired <- c(cols_repaired, col_name)
      if (!is.null(identifier) &&
          exists("record_transformation", mode = "function")) {
        record_transformation(
          identifier = identifier,
          stage      = "normalise_mojibake",
          kind       = "coerce_value",
          sheet      = sheet,
          column     = col_name,
          original   = paste(lvls_result$sample_before, collapse = " | "),
          canonical  = paste(lvls_result$sample_after,  collapse = " | "),
          n_affected = lvls_result$n_repaired,
          sample     = paste(lvls_result$sample_before, collapse = "; "),
          note       = sprintf(paste0("Repaired double-encoded UTF-8 ",
                                        "mojibake in factor column '%s' on ",
                                        "sheet '%s': %d level(s) decoded ",
                                        "(e.g. '%s' \u2192 '%s'). Source ",
                                        "data contained bytes of UTF-8 ",
                                        "chars misread as Latin-1; one ",
                                        "decode layer recovers the ",
                                        "original text."),
                                col_name, sheet,
                                lvls_result$n_repaired,
                                lvls_result$sample_before[1],
                                lvls_result$sample_after[1])
        )
      }
      next
    }

    res <- .repair_mojibake_vec(col)
    if (res$n_repaired == 0L) next
    df[[col_name]] <- res$repaired
    cols_repaired <- c(cols_repaired, col_name)
    if (!is.null(identifier) &&
        exists("record_transformation", mode = "function")) {
      record_transformation(
        identifier = identifier,
        stage      = "normalise_mojibake",
        kind       = "coerce_value",
        sheet      = sheet,
        column     = col_name,
        original   = paste(res$sample_before, collapse = " | "),
        canonical  = paste(res$sample_after,  collapse = " | "),
        n_affected = res$n_repaired,
        sample     = paste(res$sample_before, collapse = "; "),
        note       = sprintf(paste0("Repaired double-encoded UTF-8 ",
                                      "mojibake in column '%s' on sheet ",
                                      "'%s': %d cell(s) decoded (e.g. ",
                                      "'%s' \u2192 '%s'). Source data ",
                                      "contained bytes of UTF-8 chars ",
                                      "misread as Latin-1; one decode ",
                                      "layer recovers the original text."),
                              col_name, sheet, res$n_repaired,
                              res$sample_before[1], res$sample_after[1])
      )
    }
  }

  list(df = df, cols_repaired = cols_repaired)
}


#' Batch wrapper - iterate every dataset's sheets.
#'
#' @param norm_data  Named list as held in `norm$data`.
#' @return The mutated norm_data.
#' @noRd
normalise_mojibake_batch <- function(norm_data) {
  if (is.null(norm_data) || length(norm_data) == 0L) return(norm_data)
  for (id in names(norm_data)) {
    tryCatch({
    sheets <- norm_data[[id]]
    if (is.null(sheets) || length(sheets) == 0L) next
    for (sname in names(sheets)) {
      res <- normalise_mojibake_one(sheets[[sname]], sname, id)
      norm_data[[id]][[sname]] <- res$df
    }
    }, error = function(e) {
      .note_check_error("normalise_mojibake", id, e)
      warning(sprintf(
      "normalise_mojibake [%s]: %s (dataset left unchanged)",
      id, conditionMessage(e)))
    })
  }
  norm_data
}
