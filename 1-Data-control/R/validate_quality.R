# =============================================================================
# validate_quality.R
#
# Seven cheap sheet-level data-quality diagnostics:
#   - too_few_rows       CRITICAL   (0-1 rows)
#   - duplicate_colname  CRITICAL   (exact duplicate column names)
#   - all_na             CRITICAL   (columns that are entirely NA, also called ghost columns)
#   - high_na            MINOR      (>50% NA)
#   - mistyped_numeric   MAJOR      (character columns that look numeric)
#   - duplicate_rows     MAJOR      (identical data rows)
#   - whitespace         MINOR      (leading or trailing whitespace)
#
# The diagnostics are advisory. Their result is not used for the verdict or for
# the findings the submitter sees. validate_quality_batch() prints a summary to
# the console, and phase_clean() in phases.R then discards the result.
#
# Entry points:
#   validate_one(df, label)         - per-sheet check, returns structured flags
#   validate_quality_batch(norm)    - batch wrapper keyed by "id/SheetName"
#
# Depends on make_flag() in flags.R and extract_data_list() in ingest.R.
# =============================================================================


#' Run quality checks on a single data.frame.
#'
#' Returns structured flags with severity levels rather than a flat
#' character vector. Each flag is a row in a data.frame with columns:
#' severity, flag, column, description, suggestion.
#'
#' @param df     A data.frame.
#' @param label  Optional label; validate_one() does not use it.
#' @return A list with $n_rows, $n_cols, $flags (data.frame),
#'         $n_critical, $n_major, $n_minor, $passed (logical).
#' @noRd
validate_one <- function(df, label = "unknown") {
  
  flags <- list()
  
  # -- CRITICAL: fewer than 2 rows (empty or header-only) ---------------------
  if (nrow(df) < 2) {
    flags[[length(flags) + 1]] <- make_flag(
      "CRITICAL", "too_few_rows", NA_character_,
      sprintf("Only %d row(s)", nrow(df)),
      "Check if the file was truncated or the header was parsed incorrectly"
    )
  }
  
  # -- CRITICAL: duplicate column names ---------------------------------------
  dup_cols <- names(df)[duplicated(names(df))]
  if (length(dup_cols) > 0) {
    for (dc in unique(dup_cols)) {
      flags[[length(flags) + 1]] <- make_flag(
        "CRITICAL", "duplicate_colname", dc,
        sprintf("Column name '%s' appears %d times", dc, sum(names(df) == dc)),
        "Rename or remove duplicate columns in the source file"
      )
    }
  }
  
  # -- CRITICAL: columns that are entirely NA ---------------------------------
  # The scan goes one column at a time instead of using `colSums(!is.na(df)) ==
  # 0`, which builds a logical matrix of the whole sheet at once (~384 MB for a
  # timeseries sheet of 8M rows). Here only one column's is.na() result exists
  # at a time.
  all_na_mask <- vapply(df, function(x) all(is.na(x)), logical(1))
  na_cols     <- names(df)[all_na_mask]
  for (col in na_cols) {
    flags[[length(flags) + 1]] <- make_flag(
      "CRITICAL", "all_na", col,
      "Column is entirely NA",
      "Check if column was populated; may be a ghost column"
    )
  }

  # -- MINOR: columns with high NA fraction (>50% but not all NA) -------------
  # A column that is more than half NA, but not entirely NA, is flagged. The
  # threshold (more than 50%) is deliberately broad so that partly filled
  # columns are pointed out for the curator to check. A column that is entirely
  # NA was already raised to CRITICAL above.
  na_fracs <- vapply(df, function(x) mean(is.na(x)), numeric(1))
  high_na  <- names(na_fracs)[na_fracs > 0.5 & na_fracs < 1]
  for (col in high_na) {
    flags[[length(flags) + 1]] <- make_flag(
      "MINOR", "high_na", col,
      sprintf("%.0f%% NA", na_fracs[col] * 100),
      "Verify if missing data is expected or a loading issue"
    )
  }
  
  # -- MAJOR: numeric columns stored as character (parsing went wrong) --------
  char_cols <- names(df)[vapply(df, is.character, logical(1))]
  for (col in char_cols) {
    vals <- na.omit(df[[col]])
    if (length(vals) > 0) {
      # The pattern is tested on the distinct values only, and the result is
      # mapped back to all rows with match(). This gives the same share as
      # mean(grepl(pattern, trimws(vals))) without running the regex on every
      # row of a large character column with few distinct values (e.g.,
      # Raw_data_identifier or TIME in a timeseries sheet of 41 million rows).
      u  <- unique(vals)
      gu <- grepl("^-?\\d+[.,]?\\d*$", trimws(u))
      numeric_frac <- mean(gu[match(vals, u)])
      if (numeric_frac > 0.8) {
        flags[[length(flags) + 1]] <- make_flag(
          "MAJOR", "mistyped_numeric", col,
          sprintf("%.0f%% of values look numeric but column is character", numeric_frac * 100),
          "Likely a decimal separator or NA-string issue; check source data"
        )
      }
    }
  }
  
  # -- MAJOR: duplicate rows --------------------------------------------------
  # Uses data.table::duplicated() for speed on large sheets (already a dependency)
  n_dup <- sum(duplicated(data.table::as.data.table(df)))
  if (n_dup > 0) {
    flags[[length(flags) + 1]] <- make_flag(
      "MAJOR", "duplicate_rows", NA_character_,
      sprintf("%d duplicate row(s) (%.1f%%)", n_dup, 100 * n_dup / nrow(df)),
      "Check if duplicates are real or a loading artefact"
    )
  }
  
  # -- MINOR: leading/trailing whitespace in character columns ----------------
  for (col in char_cols) {
    vals <- na.omit(df[[col]])
    # Checking only the distinct values finds whitespace exactly when checking
    # every row would, and avoids running trimws() on every row of a large
    # character column.
    if (length(vals) > 0) {
      u <- unique(vals)
      if (any(u != trimws(u))) {
        flags[[length(flags) + 1]] <- make_flag(
          "MINOR", "whitespace", col,
          "Leading or trailing whitespace detected",
          "Apply trimws() to this column"
        )
      }
    }
  }
  
  # -- Assemble result --------------------------------------------------------
  if (length(flags) == 0) {
    flag_df <- data.frame(
      severity = character(), flag = character(), column = character(),
      description = character(), suggestion = character(),
      stringsAsFactors = FALSE
    )
  } else {
    flag_df <- do.call(rbind, flags)
  }
  
  n_crit  <- sum(flag_df$severity == "CRITICAL")
  n_major <- sum(flag_df$severity == "MAJOR")
  n_minor <- sum(flag_df$severity == "MINOR")
  
  list(
    n_rows     = nrow(df),
    n_cols     = ncol(df),
    flags      = flag_df,
    n_critical = n_crit,
    n_major    = n_major,
    n_minor    = n_minor,
    passed     = n_crit == 0 && n_major == 0
  )
}


# ---- batch quality diagnostics ------------------------------------------------
#' Run validate_one() on every sheet of a normalised_data object.
#' Diagnostic only: the results are printed and logged, not added to L.ERRORS.
#'
#' @param norm  A normalised_data object (or raw nested list).
#' @return Invisibly returns the full results list, keyed by "id/sheet".
#' @noRd
validate_quality_batch <- function(norm) {
  data <- extract_data_list(norm)
  
  results <- list()
  n_total <- sum(vapply(data, length, integer(1)))
  i <- 0L
  
  for (id in names(data)) {
    tryCatch({
    sheets <- data[[id]]
    for (sn in names(sheets)) {
      i   <- i + 1L
      key <- paste0(id, "/", sn)
      message(sprintf("  [quality] %d/%d  %s (%d rows)",
                      i, n_total, key, nrow(sheets[[sn]])))
      results[[key]] <- validate_one(sheets[[sn]], label = key)
    }
    }, error = function(e) warning(sprintf(
      "validate_quality [%s]: %s (dataset skipped)",
      id, conditionMessage(e))))
  }
  
  # Summary
  has_flags <- vapply(results, function(r) nrow(r$flags) > 0, logical(1))
  n_crit   <- sum(vapply(results, `[[`, integer(1), "n_critical"))
  n_major  <- sum(vapply(results, `[[`, integer(1), "n_major"))
  n_minor  <- sum(vapply(results, `[[`, integer(1), "n_minor"))
  
  message(sprintf(
    "[quality] %d/%d sheets flagged (%d CRITICAL, %d MAJOR, %d MINOR)",
    sum(has_flags), length(results), n_crit, n_major, n_minor
  ))
  
  # Print flagged sheets (CRITICAL and MAJOR only - skip MINOR-only sheets)
  if (any(has_flags)) {
    for (key in names(which(has_flags))) {
      r <- results[[key]]
      if (r$n_critical > 0 || r$n_major > 0) {
        message(sprintf("  %s: %d CRIT / %d MAJOR / %d MINOR",
                        key, r$n_critical, r$n_major, r$n_minor))
      }
    }
  }
  
  invisible(results)
}
