# =============================================================================
# assemble_bexis.R
#
# Step 1 of BEXIS export: assemble a normalised_data dataset into the DATA
# list structure BEXIS reads, ready for encryption and submission.
#
# Input:  one element of normalised_data$data (a named list of data.frames)
# Output: list(METADATA, PEOPLE, TIMESERIES, [VEGETATION.METADATA],
#              [VEGETATION.DATA], [SPECIES.DETAILS])
#
# The TIMESERIES table is pivoted to long format with columns:
#   RAW_DATA_IDENTIFIER, YEAR, MONTH, DAY, TIME, SENSOR_ID, CTS_VALUES
#
# Timeseries sheets are detected by their columns (a Raw_data_identifier column
# plus a Time-like column), not by sheet name.
#
# Pipeline position:
#   ingest.R -> validate_schema.R -> validate_geo.R -> validate_crossref.R ->
#   assemble_bexis.R
#
# Dependencies: tidyr (pivot_longer), data.table (rbindlist)
# =============================================================================

# Assembly deps (tidyr, data.table) are declared in DESCRIPTION Imports.


# =============================================================================
# SHARED CONSTANTS
# =============================================================================

# Regular expression for the time-of-day column, applied to a column name that
# is already upper-cased, trimmed and stripped of a trailing asterisk. It
# matches "TIME" alone, or "TIME" followed by a character that is not a letter,
# e.g., "TIME 24H", "TIME_UTC+1" or "TIME(UTC)". It does not match names that
# start with TIME and continue with letters, such as "TIMEZONE" or "TIMESTAMP".
# Sheet detection, column-name normalisation and several checks use this one
# pattern, so they agree on which column is the time.
.TIME_COL_PATTERN <- "^TIME($|[^A-Z])"


# =============================================================================
# SHEET DETECTION
# =============================================================================

# Column names accepted as the Raw_data_identifier column of a timeseries sheet
# that has no such column. A synonym is accepted only if all its non-blank
# values also appear in the Raw_data_identifier column of the Metadata sheet.
# The check is done by .resolve_rdi() below.
#
# If more than one synonym column passes this check on the same sheet, the sheet
# is rejected, because there is no way to tell which column is meant and we do
# not guess.
#
# The synonyms are not listed in the schema workbook (columns_v3.xlsx). An
# accepted one is renamed to the canonical name RAW_DATA_IDENTIFIER, which is
# the name used in the BEXIS export.
.RDI_SYNONYMS <- c("SENSOR", "LOGGER", "DEVICE_ID", "DEVICE", "STATION")

#' Does a data.frame carry actual data?
#'
#' Returns FALSE for NULL, a non-data.frame, zero columns, zero rows, or a
#' data.frame in which every cell is NA. assemble_bexis() uses it to decide
#' whether an optional sheet is included in the assembled DATA or left out. The
#' optional sheets are VEGETATION.METADATA, VEGETATION.DATA and SPECIES.DETAILS,
#' and BEXIS needs no padding for an empty one.
#'
#' "Empty" covers both shapes a submitter can plausibly produce:
#'   * Zero data rows (the sheet has only the header row)
#'   * N rows but every cell NA (some older export tools write a one-row
#'     template as a placeholder)
#'
#' A sheet with at least one non-NA cell counts as having data and is kept.
#' Checking that the sheets fit together is not done here: validate_crossref
#' reports a Vegetation data row whose SURVEY_ID is missing from Vegetation
#' metadata (CROSSREF_SURVEY_ID_DATA_NOT_IN_META). Requiring both vegetation
#' sheets to be present is deliberately not done (see section 2 of
#' validate_crossref.R).
#' @keywords internal
#' @noRd
.sheet_has_data <- function(df) {
  if (is.null(df) || !is.data.frame(df)) return(FALSE)
  if (ncol(df) == 0L || nrow(df) == 0L) return(FALSE)
  isTRUE(tryCatch(any(!is.na(df)), error = function(e) FALSE))
}


#' Test whether a data.frame looks like a timeseries sheet (strict).
#'
#' The data.frame must have both a Raw_data_identifier column and a Time-like
#' column. classify_sheets() uses this test, so sheets that already follow the
#' canonical schema are accepted with no further processing.
#'
#' A sheet that has a Time column but a synonym (Sensor, Logger, ...) instead of
#' Raw_data_identifier is not detected here. It is handled afterwards by
#' try_accept_timeseries_synonyms(), which needs a Metadata sheet to
#' cross-reference.
#'
#' @param df  A data.frame.
#' @return    Logical.
#' @noRd
is_timeseries_sheet <- function(df) {
  if (is.null(df) || ncol(df) < 3) return(FALSE)
  nms <- toupper(gsub("\\*$", "", trimws(names(df))))
  has_rdi  <- any(grepl("^RAW_DATA_IDENTIFIER", nms))
  has_time <- any(grepl(.TIME_COL_PATTERN, nms))
  has_rdi && has_time
}

#' Test whether a sheet has a Time-like column (shape fragment).
#'
#' Used by the synonym-acceptance path to decide whether a skipped sheet is
#' even worth checking for an RDI synonym: if there's no Time column, it's
#' not data-shaped in the first place.
#' @keywords internal
#' @noRd
.has_time_column <- function(df) {
  if (is.null(df) || ncol(df) < 3) return(FALSE)
  nms <- toupper(gsub("\\*$", "", trimws(names(df))))
  any(grepl(.TIME_COL_PATTERN, nms))
}

#' Find which columns could be RDI synonyms on a sheet.
#'
#' Returns the indices of columns whose normalised name is in .RDI_SYNONYMS.
#' Case-insensitive, trailing-asterisk stripped, trimmed. Empty vector if
#' none.
#' @keywords internal
#' @noRd
.find_rdi_synonym_cols <- function(df) {
  if (is.null(df) || ncol(df) == 0L) return(integer(0))
  nms <- toupper(gsub("\\*$", "", trimws(names(df))))
  which(nms %in% .RDI_SYNONYMS)
}

#' Extract the metadata sheet's Raw_data_identifier values for cross-ref.
#'
#' The Metadata sheet's identifier column is the first one whose upper-cased,
#' trimmed, asterisk-stripped name starts with RAW_DATA_IDENTIFIER, the same
#' rule as for data sheets here. validate_crossref's `find_rdi_col()` uses a
#' looser pattern that also accepts spaces or dots between the words. Returns a
#' character vector of unique, upper-cased, trimmed values; empty vector if the
#' column is absent or all-NA.
#' @keywords internal
#' @noRd
.metadata_rdi_values <- function(meta_df) {
  if (is.null(meta_df) || ncol(meta_df) == 0L) return(character(0))
  nms <- toupper(gsub("\\*$", "", trimws(names(meta_df))))
  idx <- which(grepl("^RAW_DATA_IDENTIFIER", nms))
  if (length(idx) == 0L) return(character(0))
  raw <- trimws(as.character(meta_df[[idx[1]]]))
  raw <- raw[!is.na(raw) & nzchar(raw)]
  unique(toupper(raw))
}

#' Decide whether every value of one synonym candidate column also appears in
#' the Metadata sheet's Raw_data_identifier values. Returns TRUE or FALSE. A
#' candidate column that is empty after trimming returns FALSE, because there is
#' nothing to cross-reference, and so does an empty list of Metadata
#' identifiers.
#' @keywords internal
#' @noRd
.synonym_values_subset <- function(df, col_idx, meta_rdi_values) {
  raw <- trimws(as.character(df[[col_idx]]))
  raw <- raw[!is.na(raw) & nzchar(raw)]
  if (length(raw) == 0L) return(FALSE)
  if (length(meta_rdi_values) == 0L) return(FALSE)
  uvals <- unique(toupper(raw))
  all(uvals %in% meta_rdi_values)
}

#' Resolve the RDI column for a timeseries-shaped sheet.
#'
#' Returns a list(status, column, detail) where status is one of:
#'   * "canonical"            already has Raw_data_identifier - no rename
#'   * "synonym_accepted"     exactly one synonym cross-refs 100% to meta
#'   * "synonym_no_metadata"  candidate(s) present but no meta to check
#'   * "synonym_no_crossref"  candidate(s) present, none passes cross-ref
#'   * "synonym_ambiguous"    multiple synonyms pass cross-ref, so the sheet is
#'                            rejected rather than guessed
#'   * "none"                 no canonical and no synonym column found
#'
#' `column` is the column NAME (as it appears in `df`) when
#' status %in% {"canonical", "synonym_accepted"}, NULL otherwise.
#' `detail` carries the accepted synonym list for "synonym_ambiguous", or
#' the candidate list for "synonym_no_crossref" / "synonym_no_metadata"
#' (for the rejection diagnostic to report).
#' @keywords internal
#' @noRd
.resolve_rdi <- function(df, meta_df) {
  # Canonical wins unconditionally; no cross-ref needed.
  nms <- toupper(gsub("\\*$", "", trimws(names(df))))
  canonical_idx <- which(grepl("^RAW_DATA_IDENTIFIER", nms))
  if (length(canonical_idx)) {
    return(list(status = "canonical",
                column = names(df)[canonical_idx[1]],
                detail = NULL))
  }

  synonym_idx <- .find_rdi_synonym_cols(df)
  if (length(synonym_idx) == 0L) {
    return(list(status = "none", column = NULL, detail = NULL))
  }
  synonym_names <- names(df)[synonym_idx]

  meta_rdi <- .metadata_rdi_values(meta_df)
  if (length(meta_rdi) == 0L) {
    return(list(status = "synonym_no_metadata", column = NULL,
                detail = synonym_names))
  }

  ok <- vapply(synonym_idx, function(i) .synonym_values_subset(df, i, meta_rdi),
               logical(1))
  if (!any(ok)) {
    return(list(status = "synonym_no_crossref", column = NULL,
                detail = synonym_names))
  }
  if (sum(ok) > 1L) {
    return(list(status = "synonym_ambiguous", column = NULL,
                detail = synonym_names[ok]))
  }
  list(status = "synonym_accepted",
       column = synonym_names[ok],
       detail = NULL)
}

#' Second-pass synonym acceptance for timeseries sheets.
#'
#' Runs on the sheets that classify_sheets() left in \code{roles$skipped} and
#' rescues those that use an RDI synonym instead of Raw_data_identifier. A sheet
#' is rescued only if it has a Time-like column and exactly one synonym column
#' whose values all appear in the Metadata sheet's Raw_data_identifier column.
#'
#' For each rescued sheet:
#'   - The synonym column is renamed to RAW_DATA_IDENTIFIER in the returned `sheets`, so later steps (normalise_ts_colnames, pivot_timeseries, assemble_bexis) see the canonical name.
#'   - A transformation-log record is written (when `identifier` is given).
#'
#' @param sheets       Named list of data.frames (a renamed copy is returned in
#'   `sheets`).
#' @param roles        Output of classify_sheets().
#' @param identifier   Dataset identifier for the transformation log.
#' @return A list(sheets, roles, unrescued) where:
#'   * sheets   - the sheet list, with the RDI columns renamed.
#'   * roles    - the updated roles, with rescued sheets moved from
#'                $skipped to $timeseries.
#'   * unrescued - named list from sheet name to resolution detail, for
#'                 the sheets that look like timeseries sheets with an RDI
#'                 synonym column but did not pass the check.
#'                 build_rejection_diagnostic() uses it to give a precise
#'                 near-miss message instead of the generic
#'                 "no timeseries sheet detected".
#' @noRd
try_accept_timeseries_synonyms <- function(sheets, roles,
                                           identifier = NULL) {
  unrescued <- list()
  if (length(roles$skipped) == 0L) {
    return(list(sheets = sheets, roles = roles, unrescued = unrescued))
  }
  meta_df <- if (!is.null(roles$metadata)) sheets[[roles$metadata]] else NULL

  newly_accepted <- character(0)
  for (s in roles$skipped) {
    df <- sheets[[s]]
    if (!.has_time_column(df)) next  # not even data-shaped
    resolved <- .resolve_rdi(df, meta_df)
    if (resolved$status == "synonym_accepted") {
      old_name <- resolved$column
      names(sheets[[s]])[names(sheets[[s]]) == old_name] <- "RAW_DATA_IDENTIFIER"
      newly_accepted <- c(newly_accepted, s)
      if (!is.null(identifier) &&
          exists("record_transformation", mode = "function")) {
        record_transformation(
          identifier = identifier,
          stage      = "classify_sheets",
          kind       = "rename",
          sheet      = s,
          column     = "RAW_DATA_IDENTIFIER",
          original   = old_name,
          canonical  = "RAW_DATA_IDENTIFIER",
          n_affected = 1L,
          note       = sprintf(paste0("Accepted '%s' as Raw_data_identifier; ",
                                       "all unique values in this column ",
                                       "cross-reference to METADATA."),
                                old_name)
        )
      }
      message(sprintf(
        "  [%s] Accepted '%s' as Raw_data_identifier (100%% cross-ref to Metadata).",
        s, old_name))
    } else if (resolved$status %in% c("synonym_no_metadata",
                                       "synonym_no_crossref",
                                       "synonym_ambiguous")) {
      unrescued[[s]] <- resolved
    }
    # status == "none": nothing to rescue, skip silently (sheet is just
    # unclassified, not a near-miss).
  }

  if (length(newly_accepted) > 0L) {
    roles$timeseries <- c(roles$timeseries, newly_accepted)
    roles$skipped    <- setdiff(roles$skipped, newly_accepted)
  }

  list(sheets = sheets, roles = roles, unrescued = unrescued)
}


# Sheet names classify_sheets() skips outright (matched on the upper-cased
# name): template scaffolding and the peatland add-on sheets. Their columns are
# not tested here, but they stay in `skipped`, where
# try_accept_timeseries_synonyms() can still accept one that has a Time column
# and an RDI synonym column. validate_timeseries.R reads the same list to keep
# these sheets out of its checks.
.SHEETS_SKIPPED_BY_NAME <- c("^README$", "^APP HABITAT TYPES$",
                             "^PEATLAND METADATA$", "^GROUNDWATER AND PEAT DATA$")

#' Classify all sheets in a dataset into roles.
#'
#' Returns a named list with:
#'   $metadata   - name of the Metadata sheet (or NULL)
#'   $people     - name of the People sheet (or NULL)
#'   $timeseries - character vector of timeseries sheet names
#'   $veg_meta   - name of Vegetation metadata sheet (or NULL)
#'   $veg_data   - name of Vegetation data sheet (or NULL)
#'   $species    - name of Species details sheet (or NULL)
#'   $skipped    - character vector of sheets skipped by name or not recognised
#'   $reclassified - data.frame (sheet, to) of the sheets whose role the
#'                 submitter corrected, or NULL
#'
#' @param sheets  Named list of data.frames.
#' @return        Named list of classifications.
#' @noRd
classify_sheets <- function(sheets, columns_def = NULL, reclassify = NULL) {
  nms <- names(sheets)
  nms_upper <- toupper(nms)

  # --- Name-based detection for structural sheets ---
  find_sheet <- function(pattern) {
    idx <- grep(pattern, nms_upper)
    if (length(idx) > 0) nms[idx[1]] else NULL
  }

  meta     <- find_sheet("^METADATA$")
  people   <- find_sheet("^PEOPLE$")
  veg_meta <- find_sheet("^VEGETATION METADATA$")
  veg_data <- find_sheet("^VEGETATION DATA$")
  species  <- find_sheet("^SPECIES DETAILS$")

  # --- Submitter-confirmed role corrections ---
  # `reclassify` is a named character vector: names are sheet names in the
  # submission, values are the schema role the submitter confirmed
  # (VEGETATION_METADATA, VEGETATION_DATA, METADATA, PEOPLE, SPECIES_DETAILS).
  # It overrides the name-based slot for those sheets, which handles a single
  # mislabelled sheet and a swap of two sheets. detect_sheet_role_mismatches
  # finds the candidates. Nothing is applied here without an explicit confirmed
  # map, so the pipeline never silently restructures a file.
  reclassified <- NULL
  if (length(reclassify)) {
    slots <- list(metadata = meta, people = people, veg_meta = veg_meta,
                  veg_data = veg_data, species = species)
    role_to_slot <- c(METADATA = "metadata", PEOPLE = "people",
                      VEGETATION_METADATA = "veg_meta",
                      VEGETATION_DATA = "veg_data", SPECIES_DETAILS = "species")
    reclassify <- reclassify[names(reclassify) %in% nms &
                             reclassify %in% names(role_to_slot)]
    if (length(reclassify)) {
      # Clear each reassigned sheet from whatever slot its name put it in.
      for (sh in names(reclassify))
        for (k in names(slots)) if (identical(slots[[k]], sh)) slots[[k]] <- NULL
      # Assign each to the confirmed role's slot.
      for (sh in names(reclassify))
        slots[[role_to_slot[[reclassify[[sh]]]]]] <- sh
      meta <- slots$metadata; people <- slots$people; veg_meta <- slots$veg_meta
      veg_data <- slots$veg_data; species <- slots$species
      reclassified <- data.frame(sheet = names(reclassify),
                                 to = unname(reclassify), stringsAsFactors = FALSE)
    }
  }

  known_names <- c(meta, people, veg_meta, veg_data, species)

  # --- Sheets to skip by name (never timeseries, never exported) ---
  skip_idx <- unlist(lapply(.SHEETS_SKIPPED_BY_NAME,
                            function(p) grep(p, nms_upper)))
  skipped_by_name <- nms[skip_idx]

  # --- Column-based detection for timeseries ---
  candidates <- setdiff(nms, c(known_names, skipped_by_name))
  ts_sheets <- character(0)
  unknown   <- character(0)

  for (s in candidates) {
    if (is_timeseries_sheet(sheets[[s]])) {
      ts_sheets <- c(ts_sheets, s)
    } else {
      unknown <- c(unknown, s)
    }
  }

  list(
    metadata   = meta,
    people     = people,
    timeseries = ts_sheets,
    veg_meta   = veg_meta,
    veg_data   = veg_data,
    species    = species,
    skipped    = c(skipped_by_name, unknown),
    reclassified = reclassified
  )
}


# =============================================================================
# COLUMN NAME NORMALISATION
# =============================================================================

#' Normalise column names for a timeseries data.frame to the names BEXIS
#' expects.
#'
#' - Uppercases all names
#' - Strips trailing asterisk (Raw_data_identifier*)
#' - Renames the TIME-like column to "TIME" (only the first one, with a warning,
#'   when there are several)
#'
#' @param df  A data.frame.
#' @return    The same data.frame with normalised column names.
#' @noRd
normalise_ts_colnames <- function(df) {
  nms <- toupper(trimws(names(df)))
  nms <- gsub("\\*$", "", nms)
  time_idx <- grep(.TIME_COL_PATTERN, nms)
  if (length(time_idx) == 1L) {
    nms[time_idx] <- "TIME"
  } else if (length(time_idx) > 1L) {
    # Multiple TIME-like columns - rename only the first to avoid
    # duplicate column names that would break the pivot.
    warning(sprintf("Multiple TIME-like columns found: %s - only renaming first",
                    paste(nms[time_idx], collapse = ", ")))
    nms[time_idx[1]] <- "TIME"
  }
  names(df) <- nms
  df
}


#' Normalise column names for a structural sheet (Metadata, People, etc.).
#'
#' - Uppercases all names
#' - Strips trailing asterisk
#'
#' @param df  A data.frame.
#' @return    The same data.frame with normalised column names.
#' @noRd
normalise_struct_colnames <- function(df) {
  nms <- toupper(trimws(names(df)))
  nms <- gsub("\\*$", "", nms)
  names(df) <- nms
  df
}


# =============================================================================
# DATE COMPONENT TYPE GUARD
# =============================================================================

# The wide range of accepted values of each date component.
# check_date_components(), .classify_date_component() and validate_timeseries()
# all use it, so they agree on what is valid.
#
# There is no 2-digit-year pivot. A pivot like lubridate's (0 to 68 become
# 2000s, 69 to 99 become 1900s) would turn YEAR=21 into 2021, which suits a
# submitter's two-digit shorthand. But it would also turn YEAR=1 to 12 into 2001
# to 2012, and those are MONTH values entered in the YEAR column by mistake. No
# lower bound on a 2-digit range separates the two cases without a hand-picked
# cutoff. So a value outside the range is set to NA instead of guessed, and
# reported in the transformation log and in the TS_DATE_USABILITY finding.
.DATE_COMPONENT_RANGES <- list(
  YEAR  = c(1950L, 2100L),
  MONTH = c(1L, 12L),
  DAY   = c(1L, 31L)
)

# The narrower range of values we expect. A value inside .DATE_COMPONENT_RANGES
# but outside this range is unusual but plausible. The row passes the validity
# check and is kept, so no data is lost, but it deserves a look because it may
# be a typo or a genuine very old or far-future record. validate_timeseries
# reports such a YEAR as TS_YEAR_UNUSUAL (Major).
#
# The expected YEAR range is 2000 to 2040, a margin around the years the
# submitted data cover. A YEAR in 1950 to 1999 or 2041 to 2100 is still kept but
# gets the Major finding. This lets the submitter confirm it is not a typo; a
# long record from a logger archive reaching back to the 1990s is legitimate.
#
# MONTH and DAY have the same tight and wide ranges, because a month or day is
# either valid or not; there is no unusual-but-plausible month. They stay in the
# list so that the lookup works the same for every column.
.DATE_COMPONENT_TIGHT_RANGES <- list(
  YEAR  = c(2000L, 2040L),
  MONTH = c(1L, 12L),
  DAY   = c(1L, 31L)
)


#' Would this date-component value survive check_date_components()?
#'
#' Read-only counterpart to `check_date_components()`, with no warnings and no
#' transformation records. It returns the `ok` part of
#' `.classify_date_component()`, which validate_timeseries() calls directly
#' because it also needs the integer values and the NA mask.
#'
#' @param x         Column vector (any type). NA in -> FALSE out.
#' @param col_name  "YEAR", "MONTH", or "DAY".
#' @return          Logical vector (same length as x).
#' @keywords internal
#' @noRd
.is_valid_date_component <- function(x, col_name) {
  .classify_date_component(x, col_name)$ok
}


#' Classify a YEAR, MONTH or DAY column in one pass.
#'
#' Returns which values are valid, the integer version of the column, and which
#' cells were NA originally. validate_timeseries() needs all three for each
#' YEAR, MONTH and DAY column of every timeseries sheet, on a hot path. Working
#' them out separately would take four or more full scans of the column: one for
#' .is_valid_date_component (a coercion and 3 comparisons), one for is.na() on
#' the invalid-NA count, one for .is_unusual_date_component (another coercion
#' and 3 comparisons) and one for the subset of non-NA bad values. On a
#' timeseries sheet of 40 million rows this adds up. Computing them once keeps
#' it to about two scans (is.na and as.integer); the rest are cheap comparisons
#' on integers already in memory.
#'
#' @param x         Column vector (any type).
#' @param col_name  "YEAR", "MONTH", or "DAY".
#' @return A list:
#'   * `ok`       logical, same length as x; TRUE where the value passes the
#'                wide validity gate. FALSE for NA inputs, date-class columns
#'                (POSIXct/Date/POSIXlt), values that cannot be converted to an
#'                integer, and out-of-range integers. Same as the result of
#'                `.is_valid_date_component()`.
#'   * `int`      integer vector, same length as x, or NULL when x is
#'                date-class or col_name is unknown (the whole column is then
#'                invalid).
#'   * `na_mask`  logical, same length as x; TRUE where x was originally NA
#'                (distinct from "coerced to NA": a character cell "hello"
#'                gives na_mask = FALSE but int = NA).
#' @keywords internal
#' @noRd
.classify_date_component <- function(x, col_name) {
  n <- length(x)
  vr <- .DATE_COMPONENT_RANGES[[col_name]]
  na_mask <- is.na(x)
  if (is.null(vr)) {
    return(list(ok = rep(FALSE, n), int = NULL, na_mask = na_mask))
  }
  if (inherits(x, "POSIXct") || inherits(x, "POSIXlt") || inherits(x, "Date")) {
    return(list(ok = rep(FALSE, n), int = NULL, na_mask = na_mask))
  }
  x_int <- suppressWarnings(as.integer(x))
  ok <- !is.na(x_int) & x_int >= vr[1] & x_int <= vr[2]
  list(ok = ok, int = x_int, na_mask = na_mask)
}


#' Does this day exist in its month? 30 February, 31 April and 29 February
#' outside a leap year do not exist. Two checks use this test so that they agree
#' on which dates are valid: TS_DATE_USABILITY (validate_timeseries) counts such
#' a row as unusable, and the copied-timeframe check (.dup_stamp_keys) leaves it
#' out. The inputs are integers that already pass the wide range check
#' (.classify_date_component). An NA month or day gives NA; an NA year is
#' treated as a non-leap year.
#' @param y,m,d Integer vectors of one length: year, month (1 to 12), day (1 to 31).
#' @return Logical, one per element.
#' @keywords internal
#' @noRd
.ymd_day_exists <- function(y, m, d) {
  y <- as.integer(y); m <- as.integer(m); d <- as.integer(d)
  leap <- (y %% 4L == 0L & y %% 100L != 0L) | y %% 400L == 0L
  dim <- c(31L, 28L, 31L, 30L, 31L, 30L, 31L, 31L, 30L, 31L, 30L, 31L)[m]
  dim[!is.na(m) & m == 2L & !is.na(leap) & leap] <- 29L
  d <= dim
}


#' Is this date-component value "unusual but plausible"?
#'
#' TRUE when x passes .is_valid_date_component (inside the wide gate,
#' row will be kept) BUT lies outside the tight expected range. For
#' YEAR this means `[1950, 1999] U [2041, 2100]`. For MONTH/DAY the
#' tight range equals the wide range, so this predicate always returns
#' FALSE - there's no "MONTH=3 but unusual" semantic.
#'
#' Not called in the package: validate_timeseries() works out TS_YEAR_UNUSUAL
#' from the integers of .classify_date_component() and
#' .DATE_COMPONENT_TIGHT_RANGES instead, with the same definition: values that
#' pass the drop-a-row gate but look typo-adjacent enough to deserve curator
#' confirmation.
#'
#' @param x         Column vector.
#' @param col_name  "YEAR", "MONTH", or "DAY".
#' @return          Logical vector (same length as x).
#' @keywords internal
#' @noRd
.is_unusual_date_component <- function(x, col_name) {
  wide  <- .DATE_COMPONENT_RANGES[[col_name]]
  tight <- .DATE_COMPONENT_TIGHT_RANGES[[col_name]]
  if (is.null(wide) || is.null(tight)) return(rep(FALSE, length(x)))
  if (inherits(x, "POSIXct") || inherits(x, "POSIXlt") || inherits(x, "Date")) {
    return(rep(FALSE, length(x)))
  }
  x_int <- suppressWarnings(as.integer(x))
  in_wide  <- !is.na(x_int) & x_int >= wide[1]  & x_int <= wide[2]
  in_tight <- !is.na(x_int) & x_int >= tight[1] & x_int <= tight[2]
  in_wide & !in_tight
}


#' Check and coerce a YEAR, MONTH, or DAY column to integer.
#'
#' Problem: readxl reads a cell with date formatting as POSIXct even when the
#' value typed in is a small integer (e.g., MONTH = 1 stored with a custom date
#' format). Mapping that date back to the original integer is ambiguous, because
#' it depends on the cell format, the Excel date system (1900 or 1904) and the
#' timezone. A wrong guess would silently corrupt the data (e.g., shift a month
#' by one).
#'
#' Most of these columns are already recovered earlier, in phase_clean by
#' recover_ts_date_components_batch(). It rebuilds each component from its own
#' column, so that it reproduces what the cell shows in Excel. This function is
#' the fallback for the columns that recovery declined:
#'   - POSIXct/Date columns: set to NA and recorded in the transformation log.
#'     This prevents a crash when the date is built from YEAR, MONTH and DAY with
#'     as.Date(), and avoids silent corruption.
#'   - Numeric columns: converted to integer (a fraction is truncated, e.g., 3.7 becomes 3) with a range check.
#'   - Character/factor columns: converted to integer with a range check.
#'
#' Example failure mode: MONTH and DAY arriving as POSIXct, YEAR as a mix of
#' numbers and Excel date serials.
#'
#' @param x           Column vector (any type).
#' @param col_name    "YEAR", "MONTH", or "DAY" (for messages and range).
#' @param identifier  Dataset identifier (for messages).
#' @return            Integer vector (same length as x).  Invalid values → NA.
#' @keywords internal
#' @noRd
check_date_components <- function(x, col_name, identifier = "unknown") {

  vr <- .DATE_COMPONENT_RANGES[[col_name]]
  if (is.null(vr)) {
    warning(sprintf("[%s] check_date_components: unknown component '%s'",
                    identifier, col_name))
    return(suppressWarnings(as.integer(x)))
  }

  original_class <- class(x)[1]
  n <- length(x)
  na_before <- sum(is.na(x))

  # --- POSIXct / Date: flag and set to NA ---
  # One aggregated record (not per-value - there'd be thousands of unique
  # POSIXct timestamps in a typical corrupt sheet).
  if (inherits(x, "POSIXct") || inherits(x, "POSIXlt") || inherits(x, "Date")) {
    n_nna <- sum(!is.na(x))
    warning(sprintf(
      paste0("[%s] %s: column is %s (date-formatted in Excel), not numeric. ",
             "%d non-NA values set to NA. ",
             "The original integers cannot be reliably recovered - ",
             "submitter should re-export with YEAR/MONTH/DAY as plain numbers."),
      identifier, col_name, original_class, n_nna))
    if (n_nna > 0L && exists("record_transformation", mode = "function")) {
      record_transformation(
        identifier = identifier,
        stage      = "check_date_components",
        kind       = "coerce_value",
        sheet      = "TIMESERIES",
        column     = col_name,
        original   = sprintf("<%s column>", original_class),
        canonical  = NA_character_,
        n_affected = n_nna,
        sample     = NA_character_,
        note       = sprintf(
          "%s column is date-formatted in Excel (%s); %d value(s) set to NA. Correct YEAR, MONTH and DAY in your file to plain whole numbers and upload it again.",
          col_name, original_class, n_nna
        )
      )
    }
    return(rep(NA_integer_, n))
  }

  # --- Numeric / character / other: coerce to integer ---
  # Numeric columns that look like Excel date serials are detected before the
  # per-value loop below. This prevents a YEAR column with one fractional serial
  # per day (e.g., about 864 distinct values such as 45270.47, 45271.47) from
  # getting one record per value and growing the Transformations section of the
  # PDF report to 60+ pages.
  is_excel_serial_like <- is.numeric(x) && !all(is.na(x)) &&
    (max(abs(x), na.rm = TRUE) > 9999 || any(x %% 1 != 0, na.rm = TRUE))

  x_int <- suppressWarnings(as.integer(x))
  n_coerced_na <- sum(is.na(x_int)) - na_before
  if (n_coerced_na > 0) {
    warning(sprintf("[%s] %s: %d non-integer value(s) coerced to NA (was %s)",
                    identifier, col_name, n_coerced_na, original_class))
  }

  # --- Range check ----------------------------------------------------------
  # There is no 2-digit-year pivot for YEAR (see .DATE_COMPONENT_RANGES). A
  # value outside the published range is set to NA and recorded in the
  # transformation log (kind = "coerce_value"). The records are grouped in two
  # ways:
  #   - Excel-serial-like numeric columns: one record for the whole column,
  #     because a column with one serial per day would otherwise give one
  #     record per serial.
  #   - Plain integer or character columns: one record per distinct invalid
  #     value, so the submitter sees each value explicitly, e.g., "21" and
  #     "3000" (12 distinct bad values give 12 records).
  out_of_range <- !is.na(x_int) & (x_int < vr[1] | x_int > vr[2])
  if (any(out_of_range)) {
    n_bad <- sum(out_of_range)
    warning(sprintf("[%s] %s: %d value(s) out of range [%d, %d] set to NA",
                    identifier, col_name, n_bad, vr[1], vr[2]))

    if (exists("record_transformation", mode = "function")) {
      if (is_excel_serial_like) {
        record_transformation(
          identifier = identifier,
          stage      = "check_date_components",
          kind       = "coerce_value",
          sheet      = "TIMESERIES",
          column     = col_name,
          original   = "<Excel date serials>",
          canonical  = NA_character_,
          n_affected = n_bad,
          sample     = NA_character_,
          note       = sprintf(
            "%s column appears to be date-formatted in Excel (numeric serials); %d value(s) set to NA. Correct YEAR, MONTH and DAY in your file to plain whole numbers and upload it again.",
            col_name, n_bad
          )
        )
      } else {
        bad_idx <- which(out_of_range)
        bad_vals <- x_int[bad_idx]
        for (orig_val in unique(bad_vals)) {
          mask <- bad_vals == orig_val
          global_idx <- bad_idx[mask]
          sample_str <- .format_row_index_sample(global_idx, k = 5L)
          record_transformation(
            identifier = identifier,
            stage      = "check_date_components",
            kind       = "coerce_value",
            sheet      = "TIMESERIES",
            column     = col_name,
            original   = as.character(orig_val),
            canonical  = NA_character_,
            n_affected = length(global_idx),
            sample     = sample_str,
            note       = sprintf(
              "%s=%d set to NA (out of range [%d, %d]). No 2-digit-year pivot applied.",
              col_name, orig_val, vr[1], vr[2]
            )
          )
        }
      }
    }
    x_int[out_of_range] <- NA_integer_
  }
  x_int
}


# `.format_row_index_sample()` lives in flags.R - see the
# "Sample-formatter helpers" block there.

# =============================================================================
# TIMESERIES PIVOT
# =============================================================================

#' Pivot timeseries data from wide to long format.
#'
#' Pivots the wide sensor columns into long form, in this order:
#'   1. Key columns (RAW_DATA_IDENTIFIER, YEAR, MONTH, DAY, TIME) stay fixed
#'   2. All other columns pivot into SENSOR_ID + CTS_VALUES, converted to numeric
#'   3. YEAR/MONTH/DAY are range-checked and TIME is put in HH:MM:SS form
#'   4. Rows are sorted by RDI/date/time
#'   5. If >1 unique SENSOR_ID, RAW_DATA_IDENTIFIER gets a _SENSOR_ID suffix
#'
#' @param df_ts  A data.frame with normalised (uppercased) column names.
#' @param identifier  Character string for messages.
#' @return       A data.frame in long format.
#' @noRd

# The timeseries key columns; everything else is a value column to pivot. Shared
# by pivot_timeseries, the "value cols" progress message, and the rejection
# diagnostic's "no value columns" check so the diagnostic can never disagree with
# what the assembler actually decides.
.TS_KEY_COLS <- c("RAW_DATA_IDENTIFIER", "YEAR", "MONTH", "DAY", "TIME")

pivot_timeseries <- function(df_ts, identifier = "unknown") {

  key_cols   <- .TS_KEY_COLS
  present    <- intersect(key_cols, names(df_ts))
  value_cols <- setdiff(names(df_ts), key_cols)

  if (!"RAW_DATA_IDENTIFIER" %in% present) {
    warning(sprintf("[%s] No RAW_DATA_IDENTIFIER in timeseries", identifier))
    return(NULL)
  }

  missing_keys <- setdiff(key_cols, present)
  if (length(missing_keys) > 0) {
    warning(sprintf("[%s] Missing key columns in timeseries: %s",
                    identifier, paste(missing_keys, collapse = ", ")))
  }

  if (length(value_cols) == 0) {
    warning(sprintf("[%s] No value columns in timeseries after removing keys",
                    identifier))
    return(NULL)
  }

  # --- Pivot ---
  df_long <- tidyr::pivot_longer(
    df_ts,
    cols      = tidyr::all_of(value_cols),
    names_to  = "SENSOR_ID",
    values_to = "CTS_VALUES"
  )

  # --- Coerce ---
  # Fix comma-as-decimal (European locale issue, e.g., "22,6486" -> "22.6486").
  # TODO: Consider moving this fix upstream to the loader.
  if (is.character(df_long$CTS_VALUES)) {
    # `chartr()` is dramatically faster than `gsub()` for single-char
    # substitution on the 8M-row TIMESERIES (no regex engine, no capture
    # buffers) and propagates NA correctly. We still need the count for
    # the message, hence the one pre-scan via `grepl(..., fixed=TRUE)`.
    has_comma <- grepl(",", df_long$CTS_VALUES, fixed = TRUE)
    if (any(has_comma, na.rm = TRUE)) {
      n_comma <- sum(has_comma, na.rm = TRUE)
      sample_before <- utils::head(unique(df_long$CTS_VALUES[which(has_comma)]), 3L)
      df_long$CTS_VALUES <- chartr(",", ".", df_long$CTS_VALUES)
      message(sprintf("[%s] Fixed %d comma-decimal values in CTS_VALUES",
                      identifier, n_comma))
      # This rewrites measurements, so it is recorded in the transformation log
      # as one aggregated record.
      if (exists("record_transformation", mode = "function")) {
        record_transformation(
          identifier = identifier,
          stage      = "pivot_timeseries",
          kind       = "coerce_value",
          sheet      = "TIMESERIES",
          column     = "CTS_VALUES",
          original   = paste(sample_before, collapse = ", "),
          canonical  = paste(chartr(",", ".", sample_before), collapse = ", "),
          n_affected = n_comma,
          sample     = paste(sample_before, collapse = ", "),
          note       = sprintf(paste0(
            "Rewrote %d European decimal-comma measurement value(s) to a dot ",
            "decimal (e.g. '22,6' -> '22.6') so they parse as numeric."), n_comma)
        )
      }
    }
  }

  n_before_na <- sum(is.na(df_long$CTS_VALUES))
  suppressWarnings(
    df_long$CTS_VALUES <- as.numeric(df_long$CTS_VALUES)
  )
  n_after_na  <- sum(is.na(df_long$CTS_VALUES))
  n_coerced   <- n_after_na - n_before_na
  if (n_coerced > 0) {
    warning(sprintf("[%s] %d CTS_VALUES coerced to NA (non-numeric strings in value column)",
                    identifier, n_coerced))
  }
  df_long$SENSOR_ID             <- as.character(df_long$SENSOR_ID)
  df_long$RAW_DATA_IDENTIFIER   <- as.character(df_long$RAW_DATA_IDENTIFIER)

  # --- Date component type guard ---
  # This catches a YEAR, MONTH or DAY column that is POSIXct or character, e.g.,
  # MONTH or DAY arriving as POSIXct from Excel date formatting, before it
  # crashes later steps such as the sort and the date construction in
  # plot_timeseries. It also range-checks numeric columns, e.g., MONTH = 45000
  # is a misread Excel serial.
  date_components <- c("YEAR", "MONTH", "DAY")
  for (dc in intersect(date_components, names(df_long))) {
    df_long[[dc]] <- check_date_components(df_long[[dc]], dc, identifier)
  }

  # --- Canonicalise TIME to HH:MM:SS ---
  # phase_clean has normally done this already (canonicalise_time_batch), so
  # most rows come back as "unchanged" and add no transformation-log records.
  # The call is kept as a second line of defence, for two cases.
  # pivot_timeseries can be called with a `df_ts` that did not go through
  # phase_clean, e.g., from other entry points, from the console or with
  # smoke-test fixtures. And a TIME column that canonicalise_time_batch did not
  # cover would still need this pass; it picks sheets by their columns, not by
  # their name.
  if ("TIME" %in% names(df_long) && exists("canonicalise_time", mode = "function")) {
    ct <- canonicalise_time(df_long$TIME, identifier = identifier)
    df_long$TIME <- ct$values

    if (exists("record_transformation", mode = "function") &&
        !is.null(ct$log) && nrow(ct$log) > 0L) {
      # ct$log already excludes "unchanged" and "na_input" rows. Group by
      # status and emit one summary record per status.
      for (st in unique(ct$log$status)) {
        sub <- ct$log[ct$log$status == st, , drop = FALSE]
        sample_str <- .format_row_index_sample(sub$index)
        # First sub-row's note is representative for status-grouped records.
        rep_note <- sub$note[1]
        rep_orig <- sub$original[1]
        rep_canon <- sub$canonical[1]

        record_transformation(
          identifier = identifier,
          stage      = "canonicalise_time",
          kind       = "canonicalise",
          sheet      = "TIMESERIES",
          column     = "TIME",
          original   = if (st == "canonicalised") "various submitter forms" else rep_orig,
          canonical  = if (st == "canonicalised") "HH:MM:SS" else NA_character_,
          n_affected = nrow(sub),
          sample     = sample_str,
          note       = sprintf("status=%s; example: '%s' -> %s%s",
                               st, rep_orig,
                               if (is.na(rep_canon)) "NA" else paste0("'", rep_canon, "'"),
                               if (nzchar(rep_note)) paste0("; ", rep_note) else "")
        )
      }
    }
  }

  # --- Sort ---
  sort_cols <- intersect(c("RAW_DATA_IDENTIFIER", "YEAR", "MONTH", "DAY", "TIME"),
                         names(df_long))
  # order() on character key columns (RAW_DATA_IDENTIFIER, TIME) falls back to a
  # slow locale-collation shell sort: about 74 s on a 9M-row timeseries, the
  # biggest cost of the whole assemble phase. Converting each character key to a
  # factor lets order() radix-sort the integer codes instead, in about a second.
  # The row order is exactly the same, because the factor levels are sorted in
  # the same locale order. Numeric keys are left as they are.
  sort_keys <- lapply(df_long[sort_cols],
                      function(col) if (is.character(col)) factor(col) else col)
  df_long <- df_long[do.call(order, sort_keys), ]

  # --- Multi-sensor suffix ---
  n_sensors <- length(unique(df_long$SENSOR_ID))
  if (n_sensors > 1) {
    df_long$RAW_DATA_IDENTIFIER <- paste0(
      df_long$RAW_DATA_IDENTIFIER, "_", df_long$SENSOR_ID
    )
    message(sprintf("[%s] %d sensor types detected - appended SENSOR_ID suffix to RAW_DATA_IDENTIFIER",
                    identifier, n_sensors))
  }

  as.data.frame(df_long)
}


# =============================================================================
# MULTI-SENSOR RDI RECONCILIATION
# =============================================================================

#' Reconcile reused metadata RAW_DATA_IDENTIFIERs with pivot-suffixed timeseries
#' RDIs (per-sensor unique key).
#'
#' Some submissions reuse one RAW_DATA_IDENTIFIER across several sensors on the
#' same logger. The unique key is then RAW_DATA_IDENTIFIER + SENSOR_CODE, not
#' the identifier alone. `pivot_timeseries` turns the wide value columns into a
#' long SENSOR_ID column and appends "_<SENSOR_ID>" to the timeseries RDI. A
#' metadata RDI "LOGGER1" (used twice) then no longer matches the timeseries
#' RDIs "LOGGER1_TEMPERATURE" and "LOGGER1_SOIL_MOISTURE". Without this
#' function, `add_ts_derived_cols` could only fall back on stripping the suffix,
#' which leaves MICROCLIMATE_MEASUREMENT NA where the logger has several
#' different measurements.
#'
#' This function makes the two sides consistent: where the timeseries RDI was
#' suffixed with the SENSOR_ID, the same suffix is added to the matching
#' metadata rows. Both sides then carry one unique per-sensor RDI, and every
#' per-sensor field joins cleanly.
#'
#' It is strictly guarded: a logger's metadata RDI is rewritten only if the
#' SENSOR_IDs in the timeseries for that logger match the metadata sensor keys
#' for that logger one to one. The sensor key is SENSOR_CODE (compared
#' case-insensitively with SENSOR_ID); if SENSOR_CODE is absent or does not
#' match one to one, MICROCLIMATE_MEASUREMENT is tried instead. If neither
#' matches exactly, the metadata is left as it is (the `add_ts_derived_cols`
#' fallback and the `validate_crossref` pre-verdict check deal with it). So the
#' function never introduces a guessed mapping, and it changes nothing for
#' datasets whose metadata RDIs are already unique per row.
#'
#' @param df_ts        Long-format TIMESERIES (post-pivot); must carry
#'                     RAW_DATA_IDENTIFIER + SENSOR_ID.
#' @param df_metadata  METADATA data.frame (normalised column names).
#' @param identifier   Dataset label for messages.
#' @return df_metadata with reused RDIs suffixed to match the timeseries where
#'   safe; unchanged otherwise.
#' @keywords internal
#' @noRd
reconcile_multisensor_rdi <- function(df_ts, df_metadata,
                                      identifier = "unknown") {

  if (is.null(df_metadata) || !is.data.frame(df_metadata) ||
      !"RAW_DATA_IDENTIFIER" %in% names(df_metadata) ||
      is.null(df_ts) || !"RAW_DATA_IDENTIFIER" %in% names(df_ts) ||
      !"SENSOR_ID" %in% names(df_ts)) {
    return(df_metadata)
  }

  meta_rdi <- as.character(df_metadata$RAW_DATA_IDENTIFIER)

  # Only reused RDIs are candidates: a unique-per-row metadata RDI already
  # matches the (possibly-suffixed) timeseries directly, so there is nothing
  # to reconcile. This is what makes the function a strict no-op for the
  # single-sensor and pre-suffixed-metadata datasets.
  reused <- unique(meta_rdi[duplicated(meta_rdi)])
  reused <- reused[!is.na(reused) & nzchar(trimws(reused))]
  if (length(reused) == 0L) return(df_metadata)

  # Distinct (timeseries RDI, SENSOR_ID) pairs - cheaply, without a full
  # unique() over the multi-million-row long frame. Each distinct RDI carries
  # exactly one SENSOR_ID (the RDI *is* base + "_" + SENSOR_ID), so the first
  # occurrence's SENSOR_ID is representative.
  first_idx <- !duplicated(df_ts$RAW_DATA_IDENTIFIER)
  ts_rdi    <- as.character(df_ts$RAW_DATA_IDENTIFIER[first_idx])
  ts_sensor <- as.character(df_ts$SENSOR_ID[first_idx])
  # The base logger RDI is the timeseries RDI with the exact "_<SENSOR_ID>"
  # suffix removed. A greedy strip of the last "_..." would be wrong, because
  # SENSOR_ID may itself contain "_" (e.g., "SOIL_MOISTURE").
  sfx        <- paste0("_", ts_sensor)
  has_suffix <- !is.na(ts_sensor) & nzchar(ts_sensor) & endsWith(ts_rdi, sfx)
  ts_base    <- ifelse(has_suffix,
                       substr(ts_rdi, 1L, nchar(ts_rdi) - nchar(sfx)),
                       ts_rdi)

  # Candidate metadata sensor-key columns, in preference order.
  key_cols <- intersect(c("SENSOR_CODE", "MICROCLIMATE_MEASUREMENT"),
                        names(df_metadata))
  if (length(key_cols) == 0L) return(df_metadata)

  new_rdi        <- meta_rdi     # rewritten in place where safe
  reconciled     <- character(0) # loggers we fixed (for the log)
  n_rows_touched <- 0L

  for (r in reused) {
    m_rows  <- which(meta_rdi == r)
    t_rows  <- which(ts_base == r & has_suffix)
    if (length(t_rows) == 0L) next
    sens_ts <- ts_sensor[t_rows]
    if (anyDuplicated(toupper(sens_ts))) next        # ambiguous timeseries side
    if (length(m_rows) != length(sens_ts)) next      # the counts must be equal

    matched <- NULL
    for (kc in key_cols) {
      keys <- trimws(as.character(df_metadata[[kc]][m_rows]))
      if (any(is.na(keys) | !nzchar(keys))) next
      if (anyDuplicated(toupper(keys))) next          # ambiguous metadata side
      map_idx <- match(toupper(keys), toupper(sens_ts))
      if (anyNA(map_idx)) next
      if (length(unique(map_idx)) != length(sens_ts)) next
      matched <- sens_ts[map_idx]  # timeseries spelling, aligned to metadata rows
      break
    }
    if (is.null(matched)) next

    # Suffix each metadata row's RDI with the timeseries SENSOR_ID spelling so
    # the two sides carry byte-identical unique keys.
    new_rdi[m_rows] <- paste0(r, "_", matched)
    reconciled      <- c(reconciled, r)
    n_rows_touched  <- n_rows_touched + length(m_rows)
  }

  if (length(reconciled) == 0L) return(df_metadata)

  df_metadata$RAW_DATA_IDENTIFIER <- new_rdi

  message(sprintf(paste0(
    "  [%s] Reconciled %d reused metadata identifier(s) into per-sensor keys ",
    "(%d row(s)) to match the timeseries"),
    identifier, length(reconciled), n_rows_touched))

  if (exists("record_transformation", mode = "function")) {
    sample_r    <- reconciled[1]
    sample_rows <- which(meta_rdi == sample_r)
    record_transformation(
      identifier = identifier,
      stage      = "reconcile_multisensor_rdi",
      kind       = "coerce_value",
      sheet      = "METADATA",
      column     = "RAW_DATA_IDENTIFIER",
      original   = sample_r,
      canonical  = paste(new_rdi[sample_rows], collapse = ", "),
      n_affected = n_rows_touched,
      sample     = paste(utils::head(reconciled, 5L), collapse = ", "),
      note       = sprintf(paste0(
        "%d Metadata identifier(s) were reused across several sensors on the ",
        "same logger. We added the sensor to each one (for example '%s' ",
        "became %s) so every Metadata row and its timeseries share one unique ",
        "identifier. The logger code and every other value are unchanged."),
        length(reconciled), sample_r,
        paste(new_rdi[sample_rows], collapse = " and "))
    )
  }

  df_metadata
}


# =============================================================================
# DERIVED COLUMNS
# =============================================================================

#' Build a Date vector from YEAR/MONTH/DAY component columns.
#'
#' Pure helper shared by `add_ts_derived_cols()` (TIMESERIES) and
#' `add_veg_meta_date()` (VEGETATION.METADATA) - both build a DATE column
#' from three integer components in the exact same way; this consolidation
#' is the one place to edit if the format ever changes.
#'
#' Strategy: build the date only for rows where all three components are non-NA,
#' format them with sprintf and parse them with an explicit `%Y-%m-%d`. This
#' avoids the hard error `as.Date()` raises when its default-format parse fails
#' on the first value, and it avoids silent wrong-day shifts from
#' locale-dependent parsing. Invalid combinations (e.g., Feb 30) become NA
#' instead of aborting.
#'
#' @param df          Source data.frame.
#' @param year_col    Name of the year component column.
#' @param month_col   Name of the month component column.
#' @param day_col     Name of the day component column.
#' @param identifier  Dataset label for messages.
#' @param label       Human-readable label for warnings (e.g.
#'                    "TIMESERIES$DATE" or "VEGETATION.METADATA$DATE").
#' @return            The input data.frame with a `DATE` column appended.
#'                    Always returns a Date column, NA-filled when
#'                    components are missing or invalid.
#' @keywords internal
#' @noRd
build_date_from_components <- function(df, year_col, month_col, day_col,
                                       identifier = "unknown",
                                       label      = "DATE") {
  date_cols <- c(year_col, month_col, day_col)
  if (!all(date_cols %in% names(df))) {
    missing <- setdiff(date_cols, names(df))
    warning(sprintf("[%s] Cannot build %s: missing %s",
                    identifier, label, paste(missing, collapse = ", ")))
    df$DATE <- as.Date(NA)
    return(df)
  }

  good <- !is.na(df[[year_col]]) & !is.na(df[[month_col]]) & !is.na(df[[day_col]])
  date_vec <- rep(as.Date(NA), nrow(df))
  if (any(good)) {
    yi <- as.integer(df[[year_col]][good])
    mi <- as.integer(df[[month_col]][good])
    di <- as.integer(df[[day_col]][good])
    # A logger records thousands of measurements per day, so a real timeseries
    # has only a few thousand distinct dates across millions of rows. Each
    # distinct (year, month, day) is parsed once and mapped back to the rows,
    # instead of formatting and parsing one string per row (as.Date over the
    # full column took about 40% of the whole assemble phase). The result is the
    # same: DATE depends only on the three integers, and the delimited key tells
    # every combination apart, so invalid ones (e.g., Feb 30, month 0) still
    # parse to NA. The whole column is built and assigned once, which also
    # avoids the slow tibble slice-assign `df$DATE[good] <-`.
    combo <- paste(yi, mi, di, sep = "-")
    u     <- which(!duplicated(combo))
    u_date <- suppressWarnings(
      as.Date(sprintf("%04d-%02d-%02d", yi[u], mi[u], di[u]), format = "%Y-%m-%d")
    )
    date_vec[good] <- u_date[match(combo, combo[u])]
  }
  df$DATE <- date_vec
  if (any(good)) {
    # Invalid component combinations (e.g. Feb 30) survive `good` but fail
    # parsing -> NA. Detect via "good but DATE NA" - single mask scan,
    # avoids re-running is.na on three component columns.
    n_bad <- sum(good & is.na(df$DATE))
    if (n_bad > 0) {
      warning(sprintf("[%s] %d row(s) have invalid %s/%s/%s combinations -> DATE=NA",
                      identifier, n_bad, year_col, month_col, day_col))
    }
  }
  df
}


#' Add DATE and MICROCLIMATE_MEASUREMENT columns to TIMESERIES.
#'
#' BEXIS ingestion requires these two derived columns in TIMESERIES,
#' pre-calculated for SQL. They are produced here deterministically, as part of
#' assembly, rather than as a side effect of drawing a plot.
#'
#' DATE is built from YEAR/MONTH/DAY. MICROCLIMATE_MEASUREMENT is joined from
#' METADATA on RAW_DATA_IDENTIFIER. Where the TIMESERIES RDI of a multi-sensor
#' dataset has a _SENSOR_ID suffix that the METADATA RDI lacks, the join falls
#' back to a match on the RDI with that suffix removed.
#'
#' @param df_ts       Long-format TIMESERIES (post-pivot).
#' @param df_metadata METADATA data.frame with RAW_DATA_IDENTIFIER and
#'                    MICROCLIMATE_MEASUREMENT columns.
#' @param identifier  Dataset label for messages.
#' @return            df_ts with DATE + MICROCLIMATE_MEASUREMENT columns
#'                    appended.
#' @keywords internal
#' @noRd
add_ts_derived_cols <- function(df_ts, df_metadata, identifier = "unknown") {

  # --- DATE ---
  df_ts <- build_date_from_components(df_ts, "YEAR", "MONTH", "DAY",
                                      identifier = identifier,
                                      label      = "TIMESERIES$DATE")

  # --- MICROCLIMATE_MEASUREMENT (join from METADATA) ---
  need_cols <- c("RAW_DATA_IDENTIFIER", "MICROCLIMATE_MEASUREMENT")
  if (is.null(df_metadata) || !all(need_cols %in% names(df_metadata))) {
    missing <- setdiff(need_cols, names(df_metadata))
    warning(sprintf("[%s] Cannot join MICROCLIMATE_MEASUREMENT: METADATA missing %s",
                    identifier, paste(missing, collapse = ", ")))
    df_ts$MICROCLIMATE_MEASUREMENT <- NA_character_
    return(df_ts)
  }

  meta_lookup <- unique(df_metadata[, need_cols, drop = FALSE])
  meta_lookup$RAW_DATA_IDENTIFIER <- as.character(meta_lookup$RAW_DATA_IDENTIFIER)
  # df_ts$RAW_DATA_IDENTIFIER is already character - pivot_timeseries coerces
  # it. Skipping the redundant pass here saves a full 8M-row
  # vector copy on the worst datasets.

  df_ts$MICROCLIMATE_MEASUREMENT <-
    meta_lookup$MICROCLIMATE_MEASUREMENT[
      match(df_ts$RAW_DATA_IDENTIFIER, meta_lookup$RAW_DATA_IDENTIFIER)
    ]

  # Multi-sensor fallback: if the direct RDI match failed, the timeseries RDI
  # may carry a "_<SENSOR_ID>" suffix the metadata RDI lacks. A reused metadata
  # RDI is handled upstream by reconcile_multisensor_rdi (it adds the suffix to
  # the metadata RDI, so the direct match above already succeeds); this fallback
  # covers multi-sensor datasets with one metadata row per logger.
  #
  # Two safeguards:
  #   1. Only the exact SENSOR_ID suffix is stripped. SENSOR_ID may itself
  #      contain "_" (e.g., "SOIL_MOISTURE"), and a greedy strip would leave
  #      "LOGGER1_SOIL", which has no match.
  #   2. A base RDI is accepted only when METADATA gives that logger a single
  #      MICROCLIMATE_MEASUREMENT. If it has several different ones, no match
  #      is guessed: taking the first metadata row would silently tag every
  #      relative-humidity or dew-point row as TEMPERATURE. Such rows stay NA
  #      and surface as a flag.
  na_mask <- is.na(df_ts$MICROCLIMATE_MEASUREMENT)
  if (any(na_mask) && "SENSOR_ID" %in% names(df_ts)) {
    idx  <- which(na_mask)
    sens <- as.character(df_ts$SENSOR_ID[idx])
    rdi  <- as.character(df_ts$RAW_DATA_IDENTIFIER[idx])
    sfx  <- paste0("_", sens)
    base_rdi <- ifelse(nzchar(sens) & endsWith(rdi, sfx),
                       substr(rdi, 1L, nchar(rdi) - nchar(sfx)),
                       rdi)
    # Per base RDI, the single measurement if unambiguous, else NA.
    meas_by_rdi <- tapply(
      meta_lookup$MICROCLIMATE_MEASUREMENT,
      meta_lookup$RAW_DATA_IDENTIFIER,
      function(v) { u <- unique(v[!is.na(v)]); if (length(u) == 1L) u else NA_character_ }
    )
    resolved <- meas_by_rdi[base_rdi]
    keep     <- !is.na(resolved)
    if (any(keep)) {
      df_ts$MICROCLIMATE_MEASUREMENT[idx[keep]] <- as.character(resolved[keep])
    }
  }

  n_unmatched <- sum(is.na(df_ts$MICROCLIMATE_MEASUREMENT))
  if (n_unmatched > 0) {
    # This uses message() rather than warning(). Most unmatched rows have an
    # identifier missing from METADATA, which validate_crossref reports as the
    # Critical finding CROSSREF_RDI_NOT_IN_METADATA (setdiff(ts_ids, meta_ids));
    # rows whose METADATA row has a blank MICROCLIMATE_MEASUREMENT, or whose
    # multi-sensor logger the fallback above left unresolved, are counted here
    # too but are not part of that finding. A warning would end up in the
    # warnings() log at the end of the run, among warnings that are really
    # unexpected, where it would compete for the curator's attention. A message
    # still shows the per-dataset progress during the run without adding to that
    # log. Identifiers that differ only in letter case between TIMESERIES and
    # METADATA can leave tens of thousands of rows unmatched this way; for those
    # the Critical finding is still raised and the verdict reflects it.
    message(sprintf("  [%s] %d TIMESERIES rows have no MICROCLIMATE_MEASUREMENT match in METADATA (also flagged via CROSSREF_RDI_NOT_IN_METADATA)",
                     identifier, n_unmatched))
  }

  df_ts
}


#' Add DATE column to VEGETATION.METADATA.
#'
#' @param df_veg     VEGETATION.METADATA data.frame.
#' @param identifier Dataset label for messages.
#' @return           df_veg with DATE column appended.
#' @keywords internal
#' @noRd
add_veg_meta_date <- function(df_veg, identifier = "unknown") {
  if (is.null(df_veg) || !is.data.frame(df_veg)) return(df_veg)
  build_date_from_components(
    df_veg,
    year_col   = "OBSERVATION_DATE_YEAR",
    month_col  = "OBSERVATION_DATE_MONTH",
    day_col    = "OBSERVATION_DATE_DAY",
    identifier = identifier,
    label      = "VEGETATION.METADATA$DATE"
  )
}


# =============================================================================
# SCHEMA COLUMN PADDING
# =============================================================================

# Maps the names of the assembled DATA elements to the values of the Sheet
# column in the schema workbook (columns_v3.xlsx). DATA names use dots, the
# workbook uses underscores.
.SCHEMA_SHEET_MAP <- c(
  METADATA            = "METADATA",
  PEOPLE              = "PEOPLE",
  VEGETATION.METADATA = "VEGETATION_METADATA",
  VEGETATION.DATA     = "VEGETATION_DATA",
  SPECIES.DETAILS     = "SPECIES_DETAILS"
)

#' Pad a data.frame with missing schema columns (filled with NA).
#'
#' BEXIS ingestion requires every schema-defined column to be present in
#' the output, even if the submitter omitted it. This helper adds any
#' missing columns (as NA) in the schema-defined order, while keeping any
#' extra submitter columns at the end.
#'
#' @param df           Source data.frame (post-normalise_struct_colnames).
#' @param schema_sheet Sheet name in columns.xlsx (e.g. "METADATA").
#' @param columns_def  Pre-read Columns_definition data.frame, with
#'                     columns Sheet and Column.
#' @param identifier   Dataset label for messages.
#' @return             df with schema columns added where missing.
#' @keywords internal
#' @noRd
pad_schema_columns <- function(df, schema_sheet, columns_def,
                               identifier = "unknown") {
  if (is.null(df) || !is.data.frame(df))     return(df)
  if (is.null(columns_def))                  return(df)

  schema_cols <- columns_def$Column[columns_def$Sheet == schema_sheet]
  schema_cols <- schema_cols[!is.na(schema_cols) & nzchar(schema_cols)]
  if (length(schema_cols) == 0) return(df)

  # --- 1. Canonicalise existing column names to schema form ----------------
  # Submitted columns often have names like "SURVEY ID" or "COVER E3: TREE
  # LAYER" (spaces, colons), while the schema uses "SURVEY_ID" and
  # "COVER_E3_TREE_LAYER" (underscores). This step renames them to the schema
  # spelling (see also normalise_colname() in validate_schema.R, which must be
  # sourced before this runs). Otherwise, the schema name would count as missing
  # and be padded with NA while the original column is kept, and the sheet would
  # end up with the same data under two column names.
  if (exists("normalise_colname", mode = "function")) {
    schema_norm <- normalise_colname(schema_cols)
    df_norm     <- normalise_colname(names(df))

    renames <- character(0)  # old -> new
    for (i in seq_along(schema_cols)) {
      sc <- schema_cols[i]; sn <- schema_norm[i]
      if (sc %in% names(df)) next             # already exact match, nothing to do
      hit <- which(df_norm == sn)
      if (length(hit) == 1L) {
        old_name <- names(df)[hit]
        names(df)[hit] <- sc
        df_norm[hit] <- sn
        renames[old_name] <- sc
        # Record the rename in the transformation log. record_transformation()
        # is only called if it exists, so this file also works in tests that do
        # not load transformation_log.R.
        if (exists("record_transformation", mode = "function")) {
          record_transformation(
            identifier = identifier,
            stage      = "pad_schema_columns",
            kind       = "rename",
            sheet      = schema_sheet,
            column     = sc,
            original   = old_name,
            canonical  = sc,
            n_affected = 1L,
            note       = "renamed submitter column to schema form"
          )
        }
      } else if (length(hit) > 1L) {
        # Ambiguous: several existing columns normalise to the same schema name.
        # They are not merged: a warning is raised and all the originals are
        # kept so that someone can sort it out by hand. The schema column itself
        # is then padded with NA in step 2.
        warning(sprintf(
          "[%s] %s: %d existing columns normalise to schema name '%s': %s. ",
          identifier, schema_sheet, length(hit), sc,
          paste(names(df)[hit], collapse = ", ")),
          "Leaving columns as-is - resolve manually.")
      }
    }
    if (length(renames) > 0) {
      message(sprintf(
        "[%s] %s: renamed %d column(s) to schema form: %s",
        identifier, schema_sheet, length(renames),
        paste(sprintf("'%s' -> '%s'", names(renames), unname(renames)),
              collapse = ", ")))
    }
  }

  # --- 2. Pad any still-missing schema columns with NA_character_ ----------
  missing <- setdiff(schema_cols, names(df))
  if (length(missing) > 0) {
    # Use NA_character_ (not bare NA, which is logical). readxl returns
    # character for empty/unknown cells, and carrying character NA through the
    # pipeline keeps downstream comparisons type-for-type.
    for (col in missing) {
      df[[col]] <- NA_character_
      if (exists("record_transformation", mode = "function")) {
        record_transformation(
          identifier = identifier,
          stage      = "pad_schema_columns",
          kind       = "pad",
          sheet      = schema_sheet,
          column     = col,
          original   = NA_character_,
          canonical  = NA_character_,
          n_affected = 1L,
          note       = "padded schema column with NA_character_"
        )
      }
    }
    message(sprintf("[%s] %s: padded %d missing schema column(s): %s",
                    identifier, schema_sheet, length(missing),
                    paste(missing, collapse = ", ")))
  }

  # --- 3. Reorder: schema columns first (in schema order), then extras -----
  extras <- setdiff(names(df), schema_cols)
  df[, c(schema_cols, extras), drop = FALSE]
}


# =============================================================================
# MAIN ASSEMBLY FUNCTION
# =============================================================================

#' Assemble a single dataset for BEXIS export.
#'
#' Takes one element of normalised_data$data (a named list of sheet
#' data.frames) and produces the DATA list in the structure BEXIS reads.
#'
#' @param sheets      Named list of data.frames (one identifier from
#'                    normalised_data$data).
#' @param identifier  Character string identifying this dataset (for messages).
#' @param columns_def Optional pre-read Columns_definition data.frame from
#'                    columns.xlsx. If provided, structural sheets are padded
#'                    with any missing schema columns (filled with NA), which
#'                    BEXIS ingestion requires.
#' @return A named list with METADATA, PEOPLE, TIMESERIES, and optionally
#'   VEGETATION.METADATA, VEGETATION.DATA, SPECIES.DETAILS. Returns NULL on
#'   critical failure (missing Metadata/People/timeseries, or timeseries sheets
#'   with no value columns).
#' @noRd
assemble_bexis <- function(sheets, identifier = "unknown",
                           columns_def = NULL) {

  # --- Classify sheets ---
  # Sheet-role corrections the submitter confirmed, if any: a named vector of
  # sheet name -> role, which the app sets after the submitter confirms them on
  # the Sheets tab. It is NULL unless set, and without it no sheet is
  # reassigned, so a submission is never restructured on its own.
  reclassify <- getOption("mebr.sheet_reclassify", NULL)
  roles <- classify_sheets(sheets, columns_def = columns_def, reclassify = reclassify)

  # A sheet packaged under a confirmed corrected role gets a note, so the
  # submitter sees what happened.
  if (!is.null(roles$reclassified) &&
      exists("record_transformation", mode = "function")) {
    pretty <- function(x) {
      m <- c(VEGETATION_METADATA = "Vegetation metadata",
             VEGETATION_DATA = "Vegetation data", METADATA = "Metadata",
             PEOPLE = "People", SPECIES_DETAILS = "Species details")
      if (x %in% names(m)) unname(m[[x]]) else x
    }
    for (i in seq_len(nrow(roles$reclassified))) {
      rc <- roles$reclassified[i, ]
      record_transformation(
        identifier, stage = "reclassify_sheet", kind = "rename",
        sheet = rc$sheet, column = NA_character_,
        original = rc$sheet, canonical = pretty(rc$to), n_affected = 1L,
        note = sprintf(paste("You confirmed that your '%s' sheet is %s, so we packaged",
                             "it as %s."), rc$sheet, pretty(rc$to), pretty(rc$to)))
    }
  }

  # --- Second pass: try to rescue "skipped" sheets whose identifier
  # column is a synonym (Sensor / Logger / ...) rather than the
  # canonical Raw_data_identifier. Acceptance requires a Metadata sheet
  # and a 100% cross-reference of the synonym's values to METADATA's
  # Raw_data_identifier values. See .resolve_rdi() for the full gate.
  rescue <- try_accept_timeseries_synonyms(sheets, roles, identifier)
  sheets <- rescue$sheets
  roles  <- rescue$roles

  if (length(roles$skipped) > 0) {
    message(sprintf("[%s] Skipped sheets: %s",
                    identifier, paste(roles$skipped, collapse = ", ")))
  }

  # --- Validate required sheets ---
  if (is.null(roles$metadata)) {
    warning(sprintf("[%s] SKIP - no Metadata sheet found", identifier))
    return(NULL)
  }
  if (is.null(roles$people)) {
    warning(sprintf("[%s] SKIP - no People sheet found", identifier))
    return(NULL)
  }
  if (length(roles$timeseries) == 0) {
    warning(sprintf("[%s] SKIP - no timeseries sheets detected", identifier))
    return(NULL)
  }

  # --- Extract and normalise structural sheets ---
  df_metadata <- normalise_struct_colnames(sheets[[roles$metadata]])
  df_people   <- normalise_struct_colnames(sheets[[roles$people]])

  # --- Collect, normalise, and backfill RDI for timeseries sheets ---
  #   In the separated-sheets format, RAW_DATA_IDENTIFIER is often only in row 1 of a sheet, or not at all, and the sheet name acts as the identifier. NA values are filled with the first non-NA identifier of that sheet, or with the sheet name if the whole column is NA.
  ts_list <- lapply(roles$timeseries, function(s) {
    df <- normalise_ts_colnames(sheets[[s]])
    if ("RAW_DATA_IDENTIFIER" %in% names(df)) {
      rdi <- df$RAW_DATA_IDENTIFIER
      na_mask <- is.na(rdi) | trimws(as.character(rdi)) %in% c("", "NA")
      if (any(na_mask)) {
        first_val <- rdi[!na_mask][1]
        from_sheet_name <- is.na(first_val)
        fill_val  <- if (!from_sheet_name) first_val else s
        df$RAW_DATA_IDENTIFIER[na_mask] <- fill_val
        message(sprintf("  [%s] Backfilled %d/%d NA RDI values with '%s'",
                        s, sum(na_mask), length(rdi), fill_val))
        # Traceability: the RAW_DATA_IDENTIFIER is the metadata<->timeseries join
        # key, so inferring it (especially from the tab name) must be logged.
        if (exists("record_transformation", mode = "function")) {
          record_transformation(
            identifier = identifier,
            stage      = "backfill_rdi",
            kind       = "coerce_value",
            sheet      = s,
            column     = "RAW_DATA_IDENTIFIER",
            original   = NA_character_,
            canonical  = fill_val,
            n_affected = sum(na_mask),
            sample     = fill_val,
            note       = sprintf(
              "Filled %d blank Raw_data_identifier cell(s) with '%s', inferred from %s.%s",
              sum(na_mask), fill_val,
              if (from_sheet_name) "the SHEET NAME (the column was entirely blank)"
              else "the sheet's first non-blank value",
              if (from_sheet_name)
                " Confirm this is the intended identifier." else "")
          )
        }
      }
    }
    df
  })

  # rbind with fill for potential column mismatches between sheets
  df_ts <- data.table::rbindlist(ts_list, fill = TRUE, use.names = TRUE)
  df_ts <- as.data.frame(df_ts)

  message(sprintf("[%s] Timeseries: %d sheet(s), %d rows, value cols: %s",
                  identifier, length(roles$timeseries), nrow(df_ts),
                  paste(setdiff(names(df_ts), .TS_KEY_COLS), collapse = ", ")))

  # --- Pivot ---
  df_ts <- pivot_timeseries(df_ts, identifier)
  if (is.null(df_ts)) return(NULL)

  # --- Reconcile reused metadata RDIs with the pivot-suffixed timeseries RDIs
  #     (per-sensor unique key) so the metadata<->timeseries join is exact.
  #     Nothing changes unless a logger's metadata RDI is reused and its sensor
  #     keys match the timeseries SENSOR_IDs one to one. This runs before
  #     add_ts_derived_cols so that its direct RDI join succeeds. ---
  df_metadata <- reconcile_multisensor_rdi(df_ts, df_metadata, identifier)

  # --- Derived TIMESERIES columns: DATE + MICROCLIMATE_MEASUREMENT ---
  df_ts <- add_ts_derived_cols(df_ts, df_metadata, identifier)

  # --- Assemble output ---
  DATA <- list(
    METADATA   = df_metadata,
    PEOPLE     = df_people,
    TIMESERIES = df_ts
  )

  # --- Vegetation (optional, included when available) ---
  # An empty optional sheet (VEGETATION.METADATA, VEGETATION.DATA,
  # SPECIES.DETAILS) is left out of the assembled DATA instead of being padded
  # to the full schema, because BEXIS needs no padding for an optional sheet
  # without data. "Empty" means zero rows, or at least one row in which every
  # cell is NA; both are a placeholder sheet the submitter did not fill in. Each
  # omission is recorded in the transformation log, so the curator can see it.
  optional_specs <- list(
    list(role = "veg_meta", data_name = "VEGETATION.METADATA",
         transformer = function(df) add_veg_meta_date(
                                       normalise_struct_colnames(df),
                                       identifier)),
    list(role = "veg_data", data_name = "VEGETATION.DATA",
         transformer = function(df) normalise_struct_colnames(df)),
    list(role = "species",  data_name = "SPECIES.DETAILS",
         transformer = function(df) normalise_struct_colnames(df))
  )
  for (spec in optional_specs) {
    sheet_key <- roles[[spec$role]]
    if (is.null(sheet_key)) next
    raw_df <- sheets[[sheet_key]]
    if (.sheet_has_data(raw_df)) {
      DATA[[spec$data_name]] <- spec$transformer(raw_df)
    } else if (exists("record_transformation", mode = "function")) {
      # A sheet the loader dropped as empty never reaches here; it is recorded
      # at load (.record_empty_sheets). This is a sheet emptied after loading.
      .record_empty_optional_sheet(identifier, sheet_key,
                                   if (is.data.frame(raw_df)) nrow(raw_df) else 0L,
                                   at_load = FALSE)
    }
  }

  # --- Pad with missing schema columns (BEXIS requires all cols present) ---
  if (!is.null(columns_def)) {
    for (nm in intersect(names(DATA), names(.SCHEMA_SHEET_MAP))) {
      DATA[[nm]] <- pad_schema_columns(
        DATA[[nm]],
        schema_sheet = .SCHEMA_SHEET_MAP[[nm]],
        columns_def  = columns_def,
        identifier   = identifier
      )
    }
  }

  DATA
}


# =============================================================================
# BATCH WRAPPER
# =============================================================================

#' Assemble all datasets in a normalised_data object for BEXIS export.
#'
#' @param norm          A normalised_data object (with $data slot).
#' @param columns_path  Optional path to columns.xlsx. If provided (or
#'                      \code{columns_def} is provided), structural sheets are
#'                      padded with NA for any missing schema columns.
#' @param columns_def   Optional pre-read Columns_definition data.frame. If
#'                      NULL but \code{columns_path} is provided, it is read
#'                      here (once per batch).
#' @return              A named list of DATA lists (one per identifier).
#'                      Failed assemblies are NULL with warnings.
#' @noRd
assemble_bexis_batch <- function(norm, columns_path = NULL,
                                 columns_def = NULL) {
  # Read the schema workbook once per batch (as translate_errors_batch does),
  # not once per dataset.
  if (is.null(columns_def) && !is.null(columns_path)) {
    columns_def <- readxl::read_excel(columns_path,
                                      sheet = "Columns_definition",
                                      col_types = "text")
    columns_def <- columns_def[!is.na(columns_def$Sheet) &
                                 !is.na(columns_def$Column), ]
  }

  data_list <- extract_data_list(norm)
  ids <- names(data_list)
  results <- setNames(vector("list", length(ids)), ids)

  for (id in ids) {
    # Per-dataset guard: a single dataset that blows up in assembly (an OOM on a
    # giant pivot, an unexpected sheet shape) must not abort the whole batch. On
    # error the result is NULL, which is exactly the "assembly failed" sentinel
    # the n_fail counter below and the downstream rejection-PDF path already
    # handle.
    res <- tryCatch(
      assemble_bexis(data_list[[id]], identifier = id,
                     columns_def = columns_def),
      error = function(e) {
        .note_check_error("assemble_bexis", id, e)
        warning(sprintf("assemble_bexis [%s]: %s (dataset not assembled)",
                        id, conditionMessage(e)))
        NULL
      }
    )
    # NOTE: results[[id]] <- NULL would DELETE the element from the list.
    # results[id] <- list(NULL) correctly stores NULL.
    results[id] <- list(res)
  }

  n_ok   <- sum(!vapply(results, is.null, logical(1)))
  n_fail <- sum(vapply(results, is.null, logical(1)))
  message(sprintf("\nassemble_bexis_batch: %d succeeded, %d failed out of %d",
                  n_ok, n_fail, length(ids)))
  if (n_fail > 0) {
    failed <- ids[vapply(results, is.null, logical(1))]
    message("  Failed: ", paste(failed, collapse = ", "))
  }

  results
}
