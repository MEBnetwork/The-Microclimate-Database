# =============================================================================
# validate_timeseries.R
#
# Checks on the timeseries sheets of one dataset, run before the sheets are
# assembled. The first is TS_DATE_USABILITY, based on the fraction of rows with
# a valid YEAR, MONTH and DAY. It gives a Major finding as soon as any row would
# be dropped, and a Critical one when the usable fraction falls below
# .TS_DATE_USABILITY_THRESHOLD, which fails the BEXIS gate through
# any_critical_error() in report_helpers.R.
# TS_YEAR_UNUSUAL, TS_TIME_MISSING and TS_TIME_UNPARSEABLE are checked here too.
# The scan for conflicting measurements at one timestamp is also here, but the
# TS_VALUE_CONFLICT finding itself is built in ts_conflict_step.R.
#
# The sheets to check are chosen by .ts_check_sheets(). It starts from
# find_ts_sheets() in validate_crossref.R, which takes any sheet with a
# Raw_data_identifier column except Metadata, and leaves out the sheets that are
# not timeseries. Before assembly the timeseries sheet is usually named
# something like "Raw time series data", not "TIMESERIES". Column names are
# matched case-insensitively, because submitters write "Year", "Month" and
# "Day", and normalise_ts_colnames() in assemble_bexis.R only upper-cases them
# later.
# =============================================================================


# CRITICAL when usable fraction is below this threshold; MAJOR when any row
# would be dropped but fraction >= threshold.
.TS_DATE_USABILITY_THRESHOLD <- 0.90

# Thresholds for TS_TIME_UNPARSEABLE, based on the share of TIME values that can
# be read, counted on the values as submitted (the clean step reads them first
# and empties the ones it cannot read; see .time_read_note). Fewer than 50%
# readable is Critical, because the time of day is then so unreliable that
# downstream joins and hourly aggregations become risky. From 50% to under 90%
# readable is Major: most of the data is fine, but the gaps matter. At 90% or
# more, any value the app cannot read makes it Minor. validate_timeseries() then
# raises the tier to `unread_severity` (what TS_TIME_NOT_DISTINCT would give the
# emptied rows) when that is higher. When every value is readable there is no
# finding.
.TS_TIME_PARSEABLE_CRITICAL_THRESHOLD <- 0.50
.TS_TIME_PARSEABLE_MAJOR_THRESHOLD    <- 0.90

# The pattern that tells which column names are Time columns is reused from
# assemble_bexis.R when it is available. .temp_value_cols() in
# validate_temperature.R does the same, so that both stay in lockstep.
.TS_TIME_COL_PATTERN_FALLBACK <- "^TIME($|[^A-Z])"
.ts_time_col_pattern <- function() {
  if (exists(".TIME_COL_PATTERN", inherits = TRUE)) .TIME_COL_PATTERN
  else .TS_TIME_COL_PATTERN_FALLBACK
}

# The "no findings" result: a data frame with the columns of a finding and no
# rows. It is built once here, so that loops over many datasets do not rebuild
# it every time. validate_timeseries() returns it; cadence_probe.R,
# ts_conflict_step.R and phases.R use it too.
.TS_EMPTY_FLAGS <- data.frame(
  severity    = character(0),
  flag        = character(0),
  column      = character(0),
  description = character(0),
  suggestion  = character(0),
  stringsAsFactors = FALSE
)


# ---- Helpers -----------------------------------------------------------------

# Case-insensitive column fetch. Returns NULL when the column is absent so
# callers can treat "missing" and "present but invalid" identically.
# @keywords internal
.get_col_ci <- function(df, name_upper) {
  hit <- which(toupper(names(df)) == name_upper)
  if (length(hit) == 0L) return(NULL)
  df[[hit[1]]]
}

# Per-sheet TIME-column status. Returns a list with:
#   $has_time           TRUE if a Time-like column exists on the sheet
#   $col                actual column name (NA when absent)
#   $n_total_nonempty   number of cells that aren't NA / blank string
#                       (the denominator for the parseable fraction)
#   $n_parseable        number of those cells that canonicalise_time() could
#                       parse to HH:MM:SS
#   $sample_unparseable up to 5 distinct unparseable example values for
#                       the flag description
# @keywords internal
.ts_time_status_one_sheet <- function(df) {
  pat <- .ts_time_col_pattern()
  hits <- which(grepl(pat, toupper(names(df))) &
                  !toupper(names(df)) %in%
                    c("TIMEZONE", "TIME_DIFFERENCE", "TIME_DIFF",
                      "TIMEDIFFERENCE", "TIMESTAMP"))
  if (length(hits) == 0L) {
    return(list(has_time = FALSE, col = NA_character_,
                n_total_nonempty = 0L, n_parseable = 0L,
                sample_unparseable = character(0)))
  }
  col <- names(df)[hits[1]]
  vals <- df[[col]]
  # Every test below depends on the value alone, so it runs on the distinct
  # values, each weighted by how often it occurs. This check runs on every
  # file, and after CLEAN a Time column holds at most 86400 distinct times of
  # day however many rows it has: trimming and parsing every row instead cost
  # about 7 seconds and 470 MB per 20 million rows. x[!duplicated(x)] rather
  # than unique(x) keeps the class of an hms column (see canonicalise_time).
  u   <- vals[!duplicated(vals)]
  cnt <- tabulate(match(vals, u), nbins = length(u))
  orig_chr <- as.character(u)
  non_empty <- !is.na(u) & !is.na(orig_chr) & nzchar(trimws(orig_chr))
  if (!any(non_empty)) {
    return(list(has_time = TRUE, col = col,
                n_total_nonempty = 0L, n_parseable = 0L,
                sample_unparseable = character(0)))
  }
  # Use canonicalise_time() when it is available, as it is in the package. When
  # this file is sourced on its own for the smoke test fixtures, fall back to a
  # simple HH:MM(:SS) regex.
  parsed <- if (exists("canonicalise_time", mode = "function")) {
    canonicalise_time(u)$values
  } else {
    ifelse(grepl("^\\d{1,2}:\\d{2}(:\\d{2})?$", trimws(orig_chr)),
           trimws(orig_chr), NA_character_)
  }
  parseable <- !is.na(parsed) & non_empty
  # u is in order of first appearance, so this is the same sample, in the same
  # order, as taking it over every row.
  sample_un <- utils::head(unique(orig_chr[non_empty & !parseable]), 5L)
  list(has_time           = TRUE,
        col                = col,
        n_total_nonempty   = sum(cnt[non_empty]),
        n_parseable        = sum(cnt[parseable]),
        sample_unparseable = sample_un)
}

# Which sheets the timeseries checks read.
# find_ts_sheets() takes every sheet with a Raw_data_identifier column. That
# suits cross-referencing identifiers but is too loose here: submitters also put
# an identifier column on a Species details, a Vegetation or a DOI sheet.
# Without the selection below, such a sheet would draw a Critical
# TS_TIME_MISSING, plus a TS_DATE_USABILITY for dates it never had, although it
# holds no series at all.
#
# So a candidate sheet is left out when either of these holds:
#   * classify_sheets() gives it another role by its name (Metadata, People,
#     Vegetation metadata, Vegetation data, Species details) or skips it by
#     name (.SHEETS_SKIPPED_BY_NAME). The assembler never packages such a sheet
#     as a timeseries, whatever its columns.
#   * it has no date or time column and holds no number outside its identifier
#     column, e.g., a DOI listed per identifier. Such a sheet carries no
#     measurements, so leaving it out of the package loses nothing.
#
# This is not the assembler's own test. The assembler (is_timeseries_sheet)
# wants an identifier and a Time column, and leaves out every other sheet
# without a message, so a test as strict as that would hide exactly the sheets
# TS_TIME_MISSING exists to report. A sheet with measurements stays here even
# when its dates sit in a column the app does not recognise (e.g., 'Datum') or
# were left blank and dropped when the file was loaded: the build would leave
# its sensors out, so this is reported.
# @keywords internal
.ts_check_sheets <- function(sheets) {
  cand <- if (exists("find_ts_sheets", mode = "function")) find_ts_sheets(sheets)
          else character(0)
  if (length(cand) == 0L) return(cand)
  roles <- classify_sheets(sheets)
  skip_rx <- paste(.SHEETS_SKIPPED_BY_NAME, collapse = "|")
  by_name <- c(roles$metadata, roles$people, roles$veg_meta, roles$veg_data,
               roles$species, names(sheets)[grepl(skip_rx, toupper(names(sheets)))])
  cand <- setdiff(cand, by_name)
  cand[vapply(cand, function(s) {
    df <- sheets[[s]]
    .ts_has_time_axis(df) || .ts_holds_readings(df)
  }, logical(1))]
}

# Does any column other than the identifier hold a number? A numeric column
# with a value in it counts, and so does a text column in which some value
# reads as a number (a comma as the decimal mark allowed). A DOI such as
# "10.5281/zenodo.1" does not read as one. Only called for a sheet with no
# date or time column, which is rare, so it reads every distinct value.
# @keywords internal
.ts_holds_readings <- function(df) {
  if (is.null(df) || !is.data.frame(df)) return(FALSE)
  rdi <- find_rdi_col(df)
  for (nm in setdiff(names(df), rdi)) {
    x <- df[[nm]]
    if (is.factor(x)) x <- as.character(x)
    if (is.numeric(x)) {
      if (any(!is.na(x))) return(TRUE)
    } else if (is.character(x)) {
      u <- unique(x[!is.na(x)])
      if (length(u) &&
          any(is.finite(suppressWarnings(
            as.numeric(sub(",", ".", trimws(u), fixed = TRUE))))))
        return(TRUE)
    }
  }
  FALSE
}

# Does the sheet carry any date or time column? A Time column (the same
# matcher the Time checks use), any of YEAR / MONTH / DAY, or a column named
# Date, Datetime or Timestamp. Names are compared upper-cased, trimmed and
# without a trailing asterisk.
# @keywords internal
.ts_has_time_axis <- function(df) {
  if (is.null(df) || !is.data.frame(df)) return(FALSE)
  nmu <- toupper(gsub("[*]$", "", trimws(names(df))))
  any(.tsc_is_time_col(nmu)) ||
    any(nmu %in% c("YEAR", "MONTH", "DAY")) ||
    any(grepl("^(DATE|DATETIME|TIMESTAMP)($|[^A-Z])", nmu))
}

# Does `v` look like Excel date serials? That is the case for numbers with a
# fractional part (45270.4722 is a date-and-time cell) or with a huge magnitude
# (above 9999, well above any plausible 4-digit YEAR typo). This catches cells
# that readxl turned into a number instead of a POSIXct because of a custom date
# format. The check is kept at file scope so that .describe_column_issue() and
# any later code that handles Excel serials share it and do not drift apart.
# @keywords internal
.looks_like_excel_serial <- function(v) {
  if (!is.numeric(v) || length(v) == 0L) return(FALSE)
  v <- v[!is.na(v)]
  if (length(v) == 0L) return(FALSE)
  max(abs(v)) > 9999 || any(v %% 1 != 0)
}

# Builds the phrase for one column (YEAR, MONTH or DAY) inside the description
# of a TS_DATE_USABILITY finding. It takes one of three paths, tried in this
# order:
#
#   1. The column is a date type (POSIXct, POSIXlt or Date: an Excel cell
#      formatted as a date), or its invalid values look like Excel date serials.
#      Raw numbers from a date type (e.g., "-2208988800") would tell the submitter
#      nothing, so the phrase explains the problem and the fix. When a numeric
#      column holds serial-like values (e.g., "45270.47"), it counts them and
#      shows a few, with the same fix.
#   2. Every invalid value is NA: the phrase is "(all NA)", with no sample.
#   3. Otherwise the phrase shows up to k unique invalid values, sorted
#      numerically when they are numbers, followed by the number of NA cells
#      if some invalid rows were blank.
#
# `bad_vals` holds only the invalid values that are not NA. The caller filters
# them and caps them at 50 unique values. `n_na` is the real number of invalid
# rows that are NA, across all timeseries sheets. They are kept apart so that
# the cap cannot distort the NA count.
#
# `ymd_recovery_diag` (optional) is the note that the year, month and day
# recovery in clean_dates.R left for this column, as returned by
# get_ymd_recovery_diagnostic(). When it is present and its reason is one that
# .format_ymd_recovery_fragment() knows, the phrase for path 1 is built from it
# instead of the generic "date-formatted in Excel" text. The phrase then gives
# cell counts, sample times or out-of-range values, and the likely cause.
# @keywords internal
.describe_column_issue <- function(col_name, n_invalid, bad_vals, n_na,
                                   is_datelike = FALSE, k = 5L,
                                   ymd_recovery_diag = NULL) {
  if (n_invalid == 0L) return(NULL)

  if (isTRUE(is_datelike) || .looks_like_excel_serial(bad_vals)) {
    # If the year, month and day recovery left a note for this column, use the
    # phrase built from it instead of the generic wording. Without a note, e.g.,
    # because the recovery did not run or the column was numeric and never
    # reached its date-type check, fall back to the generic wording.
    ymd_recovery_fragment <- .format_ymd_recovery_fragment(ymd_recovery_diag)
    if (!is.null(ymd_recovery_fragment)) {
      return(sprintf("%s %d invalid (%s)",
                      col_name, n_invalid, ymd_recovery_fragment))
    }
    # Without a note: when the column is numeric and some invalid values look
    # like Excel date serials, count them and show examples taken from bad_vals,
    # so the submitter sees concrete values. Otherwise fall through to the
    # generic date-formatted-in-Excel text below.
    if (is.numeric(bad_vals) && length(bad_vals) > 0L) {
      bad_nn <- bad_vals[!is.na(bad_vals)]
      if (length(bad_nn) > 0L) {
        serial_mask <- abs(bad_nn) > 9999 | bad_nn %% 1 != 0
        n_serial   <- sum(serial_mask)
        if (n_serial > 0L) {
          # Show the curator up to 3 unique serial-like values. Fractional
          # serials are rounded to 2 decimals so the text stays short (45270.47
          # rather than 45270.4722222).
          uniq_serial   <- unique(bad_nn[serial_mask])
          sample_serial <- utils::head(uniq_serial, 3L)
          sample_str    <- paste(
            ifelse(sample_serial %% 1 == 0,
                   format(sample_serial, scientific = FALSE),
                   format(round(sample_serial, 2L), nsmall = 2L,
                           scientific = FALSE)),
            collapse = ", "
          )
          n_plain <- length(bad_nn) - n_serial
          if (n_plain == 0L) {
            return(sprintf(paste0("%s %d invalid (all %d values are ",
                                    "Excel date serials, e.g. %s; column ",
                                    "is date-formatted in Excel - ",
                                    "re-export YEAR/MONTH/DAY as plain ",
                                    "integers)"),
                            col_name, n_invalid, n_serial, sample_str))
          }
          return(sprintf(paste0("%s %d invalid (%d values are Excel date ",
                                  "serials, e.g. %s; %d additional values ",
                                  "are plain integers out of range; ",
                                  "column is date-formatted in Excel ",
                                  "- re-export YEAR/MONTH/DAY as ",
                                  "plain integers)"),
                          col_name, n_invalid, n_serial, sample_str, n_plain))
        }
      }
    }
    # Path 1 - generic boilerplate.
    return(sprintf(
      "%s %d invalid (column is date-formatted in Excel; re-export YEAR/MONTH/DAY as plain integers)",
      col_name, n_invalid
    ))
  }

  uniq <- unique(bad_vals)

  if (length(uniq) == 0L) {
    return(sprintf("%s %d invalid (all NA)", col_name, n_invalid))
  }

  # Sort numerically when possible for readable "1, 2, 3, 4, 5" output
  # instead of lexical "1, 10, 11, 12, 2".
  if (length(uniq) > 1L) {
    as_num <- suppressWarnings(as.numeric(uniq))
    uniq <- if (!any(is.na(as_num))) uniq[order(as_num)] else sort(uniq)
  }

  head_uniq  <- head(uniq, k)
  sample_txt <- paste(head_uniq, collapse = ", ")
  if (length(uniq) > k) {
    sample_txt <- sprintf("%s (+%d more unique)",
                          sample_txt, length(uniq) - k)
  }
  if (n_na > 0L) {
    sample_txt <- sprintf("%s; %d NA", sample_txt, n_na)
  }
  sprintf("%s %d invalid (sample: %s)", col_name, n_invalid, sample_txt)
}


# Turns the note that the year, month and day recovery (clean_dates.R) left for
# a column into one phrase for the description of a TS_DATE_USABILITY finding.
# The note's `reason` is one of three, and each has its own phrase:
# - non_midnight: some cells hold a time of day other than midnight, so the
#   column holds datetimes, not whole numbers.
# - out_of_range: the whole numbers that the date cells stand for fall outside
#   the allowed range.
# - all_na: the column is a date type but has no filled cell.
# For any other reason it returns NULL, which the caller reads as "no note, use
# the generic text".
# @keywords internal
.format_ymd_recovery_fragment <- function(ymd_recovery_diag) {
  if (is.null(ymd_recovery_diag) || !is.list(ymd_recovery_diag)) return(NULL)
  reason <- ymd_recovery_diag$reason
  if (is.null(reason) || !nzchar(reason)) return(NULL)

  switch(reason,
    non_midnight = {
      sample <- paste(ymd_recovery_diag$sample_times, collapse = ", ")
      sprintf(paste0("%d of %d cells carry a non-midnight time-of-day ",
                      "(e.g. %s) - column contains actual datetimes, ",
                      "not integer values; re-export with YEAR/MONTH/DAY ",
                      "as plain integers"),
              ymd_recovery_diag$n_nonmidnight, ymd_recovery_diag$n_nonna, sample)
    },
    out_of_range = {
      vr <- ymd_recovery_diag$range
      sample <- paste(ymd_recovery_diag$sample_out_of_range, collapse = ", ")
      sprintf(paste0("%d of %d cells recover to integers outside the ",
                      "plausible range [%d, %d] (e.g. %s); column type is ",
                      "%s but values do not look like simple integer-in-",
                      "date-cell encoding; re-export as plain integers"),
              ymd_recovery_diag$n_out_of_range, ymd_recovery_diag$n_nonna,
              vr[1], vr[2], sample, ymd_recovery_diag$class_label)
    },
    all_na = {
      sprintf(paste0("column type is %s but every non-NA cell is absent; ",
                      "re-export with YEAR/MONTH/DAY as plain integers"),
              ymd_recovery_diag$class_label)
    },
    NULL
  )
}


# =============================================================================
# (RDI, timestamp) VALUE-CONFLICT DETECTION
# =============================================================================
# One shared definition of a "conflict", so that the places using it cannot
# drift apart. It is used by ts_conflict_step.R, which builds the
# TS_VALUE_CONFLICT finding (Critical or Major), and by campaign_split.R, which
# counts the conflicts of one identifier.
#
# A conflict is one (Raw_data_identifier, YEAR, MONTH, DAY, TIME) key with two
# or more different non-NA values in a measurement column. The long-format
# timeseries then holds two different measurements for one sensor at one
# instant, which is the signature of two physical streams merged under one
# identifier (e.g., 8 and 8.5 at one timestamp). Repeated timestamps that agree,
# or where the extra copy is NA, are plain redundancy and are not conflicts.

#' Time-like column matcher. It uses the canonical Time pattern
#' (.TIME_COL_PATTERN) from assemble_bexis.R when that is available, so that the
#' three timeseries scanners stay in lockstep.
#' @keywords internal
#' @noRd
.tsc_is_time_col <- function(nm_upper) {
  patt <- if (exists(".TIME_COL_PATTERN", inherits = TRUE)) .TIME_COL_PATTERN
          else "^TIME($|[^A-Z])"
  grepl(patt, nm_upper) &
    !(nm_upper %in% c("TIMEZONE", "TIME_DIFFERENCE", "TIME_DIFF",
                      "TIMEDIFFERENCE", "TIMESTAMP"))
}

#' Conflicting (RDI, timestamp) groups within ONE timeseries sheet.
#'
#' @param df          One TS data.frame (long format: an RDI column + Y/M/D/TIME
#'   keys + one or more value columns).
#' @param rdi_filter  Optional character vector; restrict the scan to these RDIs
#'   (campaign_split.R passes one identifier, through .ts_value_conflicts).
#' @return data.frame(rdi, stamp, value_col, n_distinct, spread, vmax, n_stamps,
#'   sample), the .TS_CONFLICT_COLS below - one row per conflicted (RDI,
#'   timestamp, value column); n_distinct and sample are left NA. Empty when the
#'   sheet is not in a scannable long shape (no RDI column / no value column) or
#'   has no conflict.
#' @keywords internal
#' @noRd
.TS_CONFLICT_COLS <- c("rdi", "stamp", "value_col", "n_distinct",
                       "spread", "vmax", "n_stamps", "sample")

#' One timeseries sheet in the form the scan needs. This holds the keys, which
#' are the identifier, Year, Month, Day and Time of each row that has an
#' identifier (filtered by `rdi_filter`), the value columns, and which rows were
#' kept. NULL when the sheet cannot be scanned: no identifier column, no value
#' column or no row.
#' @keywords internal
#' @noRd
.tsc_sheet_keys <- function(df, rdi_filter = NULL) {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0L) return(NULL)

  # Use find_rdi_col(), the same loose matcher as find_ts_sheets(), which
  # matches "raw[_. ]data[_. ]ident". A sheet chosen as a timeseries sheet is
  # then never treated here as having no identifier column. A strict
  # ^RAW_DATA_IDENTIFIER$ would miss a column named with a space or a dot, which
  # find_ts_sheets() accepts.
  rci_name <- if (exists("find_rdi_col", mode = "function")) {
    find_rdi_col(df)
  } else {
    grep("raw[_. ]data[_. ]ident", names(df), ignore.case = TRUE, value = TRUE)[1]
  }
  if (is.na(rci_name)) return(NULL)           # wide sheet or no identifier column: cannot be scanned

  nm_upper <- toupper(names(df))
  yi <- which(nm_upper == "YEAR")[1]
  mi <- which(nm_upper == "MONTH")[1]
  di <- which(nm_upper == "DAY")[1]
  ti <- which(.tsc_is_time_col(nm_upper))[1]

  value_cols <- if (exists(".temp_value_cols", mode = "function")) {
    .temp_value_cols(df)
  } else {
    excl <- nm_upper %in% c("RAW_DATA_IDENTIFIER", "YEAR", "MONTH", "DAY") |
            .tsc_is_time_col(nm_upper)
    names(df)[!excl]
  }
  # Never scan the (loosely-found) RDI column itself as a measurement - its name
  # may not be the exact RAW_DATA_IDENTIFIER that .temp_value_cols excludes.
  value_cols <- setdiff(value_cols, rci_name)
  if (!length(value_cols)) return(NULL)

  rdi <- as.character(df[[rci_name]])
  keep <- !is.na(rdi)
  if (!is.null(rdi_filter)) keep <- keep & rdi %in% rdi_filter
  if (!any(keep)) return(NULL)

  rdik <- rdi[keep]
  # The timestamp parts are kept as separate columns and grouped on directly,
  # not pasted into one key over the whole series, because a paste over tens of
  # millions of rows is much slower. The key is pasted only for the conflicting
  # rows, in .tsc_conflicts_in().
  list(rdi = rdik,
       y  = if (!is.na(yi)) df[[yi]][keep] else rep("", length(rdik)),
       m  = if (!is.na(mi)) df[[mi]][keep] else rep("", length(rdik)),
       d  = if (!is.na(di)) df[[di]][keep] else rep("", length(rdik)),
       tm = if (!is.na(ti)) as.character(df[[ti]])[keep] else rep("", length(rdik)),
       value_cols = value_cols, keep = keep, df = df)
}

.ts_value_conflicts_one_sheet <- function(df, rdi_filter = NULL) {
  empty <- data.frame(rdi = character(0), stamp = character(0),
                      value_col = character(0), n_distinct = integer(0),
                      spread = numeric(0), vmax = numeric(0),
                      n_stamps = integer(0), sample = character(0),
                      stringsAsFactors = FALSE)
  k <- .tsc_sheet_keys(df, rdi_filter)
  if (is.null(k)) return(empty)
  out <- list()
  for (vc in k$value_cols) {
    val <- suppressWarnings(as.numeric(k$df[[vc]][k$keep]))
    ok  <- !is.na(val)
    if (!any(ok)) next
    dt <- data.table::data.table(rdi = k$rdi[ok], y = k$y[ok], m = k$m[ok],
                                 d = k$d[ok], tm = k$tm[ok], val = val[ok])
    res_vc <- .tsc_conflicts_in(dt, vc)
    if (!is.null(res_vc)) out[[length(out) + 1L]] <- res_vc
  }
  if (!length(out)) return(empty)
  do.call(rbind, out)
}

#' The conflicting (RDI, timestamp) groups of one value column, from a table of
#' (rdi, y, m, d, tm, val) rows. NULL when there is none.
#' @keywords internal
#' @noRd
.tsc_conflicts_in <- function(dt, vc) {
  keys <- c("rdi", "y", "m", "d", "tm")
  {
    # Fast grouped pass that runs entirely in C (data.table's GForce): per (RDI,
    # timestamp), the lowest value, the highest value and the number of rows.
    agg <- dt[, list(mn = min(val), mx = max(val), n = .N), by = keys]
    nst <- agg[, list(n_stamps = .N), by = "rdi"]
    # Two or more different values at one timestamp is the same as max > min.
    # min() and max() do no arithmetic, so values stored as equal never count as
    # a conflict by mistake.
    conf <- agg[agg$mx > agg$mn]
    if (!nrow(conf)) return(NULL)
    # Neither n_distinct nor sample is computed for every conflicting group.
    #
    # Computing them takes an R function call per group (sort, unique, head and
    # paste), which data.table cannot speed up. This was acceptable while few
    # groups conflict, but a badly conflicted dataset can have a very large
    # share of its groups in conflict, and that is exactly the input the check
    # exists for. There, computing them for every group took most of the time of
    # the clean phase.
    #
    # Nothing uses n_distinct, so it is NA_integer_. It stays in the frame so
    # that the columns still match .TS_CONFLICT_COLS.
    #
    # sample holds the example values quoted in the finding. It cannot be filled
    # here, because the rows to quote are chosen after
    # .tcs_exclude_time_artifacts() has dropped the time-artifact stamps.
    # .tcs_fill_example_sample() in ts_conflict_step.R fills it afterwards, only
    # for the rows the finding quotes.
    res_vc <- as.data.frame(conf)
    res_vc$n_distinct <- NA_integer_
    res_vc$sample     <- NA_character_
    res_vc$value_col <- vc
    res_vc$spread    <- res_vc$mx - res_vc$mn
    res_vc$vmax      <- pmax(abs(res_vc$mn), abs(res_vc$mx))
    res_vc$n_stamps  <- nst$n_stamps[match(res_vc$rdi, nst$rdi)]
    res_vc$stamp     <- paste(res_vc$y, res_vc$m, res_vc$d, res_vc$tm, sep = "|")
    res_vc[, .TS_CONFLICT_COLS]
  }
}

#' The conflicting measurements of one dataset over all its timeseries sheets:
#' one row per raw data identifier (RDI), timestamp and value column with two or
#' more different values. These become the finding TS_VALUE_CONFLICT.
#'
#' A conflict is one RDI with two or more different values in the same value
#' column at the same timestamp. Since v0.9.97 this also holds when the values
#' sit on two timeseries sheets, whether the sheets hold the same timeseries
#' twice or one logger split over several sheets (see
#' test-ts-conflict-sheets.R). This prevents such a dataset from being packaged
#' with every timestamp twice, with two values, and no flag to say so. Values
#' that are not numbers are left out.
#'
#' Only an RDI that appears on two or more timeseries sheets can have a conflict
#' across sheets. So every sheet is scanned on its own, and only the shared
#' identifiers are scanned again over all the sheets together, because scanning
#' everything together would be much slower. A dataset with one timeseries sheet
#' goes straight to .ts_value_conflicts_one_sheet. `rdi_filter`, when given,
#' limits the scan to those identifiers. Across sheets, the timestamp parts
#' (Year, Month, Day and time) are compared as text, because one sheet's Year
#' can be a number where another's is text.
#' @keywords internal
#' @noRd
.ts_value_conflicts <- function(sheets, rdi_filter = NULL) {
  empty <- data.frame(rdi = character(0), stamp = character(0),
                      value_col = character(0), n_distinct = integer(0),
                      spread = numeric(0), vmax = numeric(0),
                      n_stamps = integer(0), sample = character(0),
                      stringsAsFactors = FALSE)
  if (is.data.frame(sheets)) sheets <- list(Data = sheets)
  if (is.null(sheets) || length(sheets) == 0L) return(empty)
  ts_names <- if (exists("find_ts_sheets", mode = "function")) {
    find_ts_sheets(sheets)
  } else names(sheets)
  if (!length(ts_names)) return(empty)
  if (length(ts_names) == 1L)
    return(.ts_value_conflicts_one_sheet(sheets[[ts_names]], rdi_filter = rdi_filter))
  # The identifiers on two or more timeseries sheets.
  ids <- lapply(ts_names, function(nm) {
    df <- sheets[[nm]]
    rci <- if (is.data.frame(df) && nrow(df)) {
      if (exists("find_rdi_col", mode = "function")) find_rdi_col(df)
      else grep("raw[_. ]data[_. ]ident", names(df), ignore.case = TRUE, value = TRUE)[1]
    } else NA_character_
    if (is.na(rci)) character(0) else {
      v <- unique(as.character(df[[rci]])); v[!is.na(v)]
    }
  })
  seen <- unlist(ids, use.names = FALSE)
  shared <- unique(seen[duplicated(seen)])
  if (!is.null(rdi_filter)) shared <- intersect(shared, rdi_filter)
  per <- lapply(ts_names, function(nm)
    .ts_value_conflicts_one_sheet(sheets[[nm]], rdi_filter = rdi_filter))
  per <- per[vapply(per, function(p) nrow(p) > 0L, logical(1))]
  per <- if (length(per)) do.call(rbind, per) else empty
  if (!length(shared)) return(per)
  per <- per[!per$rdi %in% shared, , drop = FALSE]
  chr <- function(x) { x <- as.character(x); x[is.na(x)] <- ""; x }
  ks <- Filter(Negate(is.null), lapply(ts_names, function(nm) {
    k <- .tsc_sheet_keys(sheets[[nm]], shared)
    if (!is.null(k)) for (f in c("y", "m", "d", "tm")) k[[f]] <- chr(k[[f]])
    k
  }))
  out <- if (nrow(per)) list(per) else list()
  for (vc in unique(unlist(lapply(ks, `[[`, "value_cols")))) {
    parts <- lapply(ks, function(k) {
      if (!vc %in% k$value_cols) return(NULL)
      val <- suppressWarnings(as.numeric(k$df[[vc]][k$keep]))
      ok <- !is.na(val)
      if (!any(ok)) return(NULL)
      data.table::data.table(rdi = k$rdi[ok], y = k$y[ok], m = k$m[ok],
                             d = k$d[ok], tm = k$tm[ok], val = val[ok])
    })
    parts <- Filter(Negate(is.null), parts)
    if (!length(parts)) next
    res_vc <- .tsc_conflicts_in(data.table::rbindlist(parts), vc)
    if (!is.null(res_vc)) out[[length(out) + 1L]] <- res_vc
  }
  if (!length(out)) return(empty)
  do.call(rbind, out)
}

#' Summarises a set of conflicts for the wording of the TS_VALUE_CONFLICT
#' description (built by `.tcs_build_flag()` in ts_conflict_step.R): how many
#' conflicting rows there are and which RDIs carry them. It never decides the
#' verdict. It does not split conflicts by the size of the difference, because
#' the values are compared exactly as they are.
#' @keywords internal
#' @noRd
.ts_conflict_summary <- function(conf) {
  empty <- list(n = 0L, rdis = character(0), n_rdi = 0L)
  if (is.null(conf) || nrow(conf) == 0L) return(empty)
  if (!("rdi" %in% names(conf))) return(empty)
  rdis <- sort(unique(as.character(conf$rdi)))
  list(n = nrow(conf), rdis = rdis, n_rdi = length(rdis))
}


# =============================================================================
# SINGLE-DATASET TIMESERIES VALIDATION
# =============================================================================

#' Validate TIMESERIES-level usability for one dataset.
#'
#' Walks every sheet that `.ts_check_sheets()` keeps. These are the sheets with
#' a Raw_data_identifier column, minus those that are not timeseries. It counts
#' the rows with a valid YEAR, MONTH and DAY with `.classify_date_component()`
#' and emits at most one TS_DATE_USABILITY finding:
#'
#'   - 100% valid rows                           -> no finding
#'   - <100% and >= .TS_DATE_USABILITY_THRESHOLD -> Major (informational)
#'   - <  .TS_DATE_USABILITY_THRESHOLD           -> Critical (blocks BEXIS)
#'
#' It also emits TS_YEAR_UNUSUAL and the two Time checks (TS_TIME_MISSING,
#' TS_TIME_UNPARSEABLE), which run whatever the dates look like.
#'
#' The TS_DATE_USABILITY description gives the number of invalid values per
#' column and a few examples, so the submitter can see the cause at a glance.
#' For example, when MONTH values sit in the YEAR column, it reads "YEAR 12
#' invalid (sample: 1, 2, 3, 4, 5 (+7 more unique))".
#'
#' @param sheets      Named list of data.frames for one identifier (as
#'                    produced by normalise_structure).
#' @param identifier  Dataset identifier (for messages).
#' @param ymd_recovery_diagnostics The year, month and day recovery notes for this dataset (or NULL).
#' @param time_readability What the TIME step read as submitted, by sheet (`.time_read_note`), or NULL: a
#'   sheet it noted is counted from the note, any other from its own TIME column.
#' @param unread_severity The severity TS_TIME_NOT_DISTINCT would have given the rows the TIME step
#'   emptied because the written time could not be read (the cadence probe's `unread_severity`), or NA
#'   or NULL for none. TS_TIME_UNPARSEABLE is never lower than it.
#' @return list($flags = data.frame of make_flag() rows).
#' @noRd
validate_timeseries <- function(sheets, identifier = "unknown",
                                 ymd_recovery_diagnostics = NULL,
                                 time_readability = NULL,
                                 unread_severity = NULL) {

  if (is.data.frame(sheets)) sheets <- list(Data = sheets)
  if (is.null(sheets) || length(sheets) == 0L) {
    return(list(flags = .TS_EMPTY_FLAGS))
  }

  # Before assembly, the timeseries sheets are the sheets with a
  # Raw_data_identifier column, except Metadata, minus those that are not
  # timeseries (see .ts_check_sheets). After assembly there is a single sheet
  # literally named "TIMESERIES", which also has an identifier column, so the
  # same helper works before and after assembly.
  ts_sheet_names <- .ts_check_sheets(sheets)

  if (length(ts_sheet_names) == 0L) {
    return(list(flags = .TS_EMPTY_FLAGS))
  }

  # TS_VALUE_CONFLICT is not computed here. phase_clean (ts_conflict_step.R)
  # detects the conflicts, resolves them without losing data, and freezes the
  # block-or-pass severity, based on the magnitude before any lossy fix.
  # phase_validate then adds the frozen finding to the `$flags` of this result.
  # Computing it here too would emit it twice. It would also ignore the frozen
  # severity, so an automatic fix could turn a blocking conflict into a passing
  # one. `vc_flags` stays the empty data frame so that the exit for no rows
  # below is unchanged.
  vc_flags <- .TS_EMPTY_FLAGS

  # ---- Aggregate row-level validity across every sheet .ts_check_sheets keeps
  # Excel cells formatted as dates are the most common problem after mis-mapped
  # columns. Whether a column is a date type is recorded once per column, so the
  # finding can explain the type instead of showing raw serials (e.g., 45270.47
  # for an Excel date, -2208988800 for a POSIXct epoch offset).
  is_datelike <- function(x) {
    inherits(x, "POSIXct") || inherits(x, "POSIXlt") || inherits(x, "Date")
  }

  n_total         <- 0L
  n_fully_valid   <- 0L
  # Rows whose YEAR, MONTH and DAY are each valid but together make no date are
  # unusable too, e.g., 30 February, 31 April or 29 February outside a leap
  # year. A valid date is read in the same way as in the copied-timeframe check
  # (.ymd_day_exists(), .dup_stamp_keys()).
  n_no_such_day   <- 0L
  no_such_day_eg  <- character(0)
  n_year_invalid  <- 0L
  n_month_invalid <- 0L
  n_day_invalid   <- 0L
  # Count the YEAR values that pass the wide validity range [1950, 2100] but
  # fall outside the tight expected range [2000, 2040]. These rows are kept, so
  # no data is lost, but the submitter should check that they are not typos.
  n_year_unusual          <- 0L
  unusual_year_values     <- list()
  # Per-column NA count across all invalid rows. Tracked separately from
  # the `bad_*_values` lists so the head-50 cap on sample values can't
  # leak into or overwrite the real NA total.
  n_year_na   <- 0L
  n_month_na  <- 0L
  n_day_na    <- 0L
  bad_year_values  <- list()
  bad_month_values <- list()
  bad_day_values   <- list()
  year_datelike   <- FALSE
  month_datelike  <- FALSE
  day_datelike    <- FALSE

  # The maximum number of unique non-NA invalid values kept per column on each
  # sheet. .describe_column_issue() shows only the first few (k = 5), so the cap
  # just keeps memory use low on very large sheets.
  k_sample_cap <- 50L

  for (sname in ts_sheet_names) {
    df <- sheets[[sname]]
    if (is.null(df) || !is.data.frame(df)) next
    n <- nrow(df)
    if (n == 0L) next

    year_vec  <- .get_col_ci(df, "YEAR")
    month_vec <- .get_col_ci(df, "MONTH")
    day_vec   <- .get_col_ci(df, "DAY")

    if (!is.null(year_vec)  && is_datelike(year_vec))  year_datelike  <- TRUE
    if (!is.null(month_vec) && is_datelike(month_vec)) month_datelike <- TRUE
    if (!is.null(day_vec)   && is_datelike(day_vec))   day_datelike   <- TRUE

    # Classify each date column once. The integer version of the column and the
    # mask of cells that were NA are reused by all the counters below (validity,
    # NA count, unusual range, sample of invalid values). On a timeseries of 40
    # million rows this saves about 4 scans of the whole column, per column and
    # per sheet.
    n_all_false_na <- rep(FALSE, n)
    yr <- if (is.null(year_vec))
            list(ok = rep(FALSE, n), int = NULL, na_mask = n_all_false_na)
          else .classify_date_component(year_vec,  "YEAR")
    mo <- if (is.null(month_vec))
            list(ok = rep(FALSE, n), int = NULL, na_mask = n_all_false_na)
          else .classify_date_component(month_vec, "MONTH")
    da <- if (is.null(day_vec))
            list(ok = rep(FALSE, n), int = NULL, na_mask = n_all_false_na)
          else .classify_date_component(day_vec,   "DAY")
    year_ok <- yr$ok; month_ok <- mo$ok; day_ok <- da$ok

    n_total         <- n_total + n
    # A DAY that is 1 to 31 but not a day of its month is unusable as well. Only a
    # DAY above 28 can be one, so only those rows are looked at.
    all_ok <- year_ok & month_ok & day_ok
    late   <- which(all_ok & da$int > 28L)
    gone   <- late[!.ymd_day_exists(yr$int[late], mo$int[late], da$int[late])]
    if (length(gone)) {
      all_ok[gone]  <- FALSE
      n_no_such_day <- n_no_such_day + length(gone)
      if (length(no_such_day_eg) < 3L)
        no_such_day_eg <- utils::head(unique(c(no_such_day_eg, sprintf(
          "%d %s %d", da$int[gone], month.name[mo$int[gone]], yr$int[gone]))), 3L)
    }
    n_fully_valid   <- n_fully_valid + sum(all_ok)
    n_year_invalid  <- n_year_invalid  + sum(!year_ok)
    n_month_invalid <- n_month_invalid + sum(!month_ok)
    n_day_invalid   <- n_day_invalid   + sum(!day_ok)

    # Count the invalid rows whose cell is NA in the submitted column, using the
    # NA mask (na_mask) from .classify_date_component(). An absent column counts
    # as all NA, as it does in the validity check.
    n_year_na  <- n_year_na  + if (is.null(year_vec))  sum(!year_ok)  else sum(!year_ok  & yr$na_mask)
    n_month_na <- n_month_na + if (is.null(month_vec)) sum(!month_ok) else sum(!month_ok & mo$na_mask)
    n_day_na   <- n_day_na   + if (is.null(day_vec))   sum(!day_ok)   else sum(!day_ok   & da$na_mask)

    # Unusual but valid YEAR: inside the wide range and outside the tight
    # expected range. This uses the integers already in yr$int, which avoids
    # calling .is_unusual_date_component() and its second conversion and range
    # comparison. Only a YEAR column that is not a date type (numbers or text)
    # can be unusual, since a date-type column is already marked invalid as a
    # whole above.
    if (!is.null(yr$int)) {
      tr_year <- .DATE_COMPONENT_TIGHT_RANGES[["YEAR"]]
      yr_unusual_mask <- year_ok &
        !(yr$int >= tr_year[1] & yr$int <= tr_year[2])
      n_year_unusual <- n_year_unusual + sum(yr_unusual_mask)
      if (any(yr_unusual_mask)) {
        unusual_year_values[[sname]] <- head(
          unique(year_vec[yr_unusual_mask]), k_sample_cap)
      }
    }

    # Non-NA sample values for the flag description. Date-class columns
    # are handled by `.describe_column_issue()`'s is_datelike path.
    # `!year_ok & !yr$na_mask` = invalid AND originally non-NA.
    if (!is.null(year_vec)  && !is_datelike(year_vec)) {
      bad_year_values[[sname]] <- head(
        unique(year_vec[!year_ok & !yr$na_mask]), k_sample_cap)
    }
    if (!is.null(month_vec) && !is_datelike(month_vec)) {
      bad_month_values[[sname]] <- head(
        unique(month_vec[!month_ok & !mo$na_mask]), k_sample_cap)
    }
    if (!is.null(day_vec)   && !is_datelike(day_vec)) {
      bad_day_values[[sname]] <- head(
        unique(day_vec[!day_ok & !da$na_mask]), k_sample_cap)
    }
  }

  if (n_total == 0L) {
    return(list(flags = vc_flags))
  }

  n_row_invalid <- n_total - n_fully_valid

  # There is no early exit here when every date is valid (no row invalid and no
  # year unusual). Such an exit would also skip the two Time checks at the end,
  # so on a file with clean dates neither would run. A second timeseries sheet
  # without a Time column would then pass with no finding, and the build would
  # leave its sensors out, since the assembler reads a sheet as a timeseries
  # only when it has a Time column. The date findings below are each guarded by
  # their own count, so clean dates still produce none.

  flags <- .TS_EMPTY_FLAGS

  # ---- Flag construction (3-tier severity) ---------------------------------
  fraction_valid <- n_fully_valid / n_total
  is_critical    <- fraction_valid < .TS_DATE_USABILITY_THRESHOLD
  severity       <- if (is_critical) "CRITICAL" else "MAJOR"

  # Prefer the year, month and day recovery notes passed in as a parameter;
  # callers that do not pass them get the notes kept in the session environment.
  # A NULL for a column means no note was recorded for it, because it is not a
  # date-type candidate or the recovery did not run.
  ymd_recovery_year_diag  <- NULL
  ymd_recovery_month_diag <- NULL
  ymd_recovery_day_diag   <- NULL
  if (!is.null(ymd_recovery_diagnostics) && !is.null(ymd_recovery_diagnostics[[identifier]])) {
    ymd_recovery_year_diag  <- ymd_recovery_diagnostics[[identifier]][["YEAR"]]
    ymd_recovery_month_diag <- ymd_recovery_diagnostics[[identifier]][["MONTH"]]
    ymd_recovery_day_diag   <- ymd_recovery_diagnostics[[identifier]][["DAY"]]
  } else if (exists("get_ymd_recovery_diagnostic", mode = "function")) {
    ymd_recovery_year_diag  <- get_ymd_recovery_diagnostic(identifier, "YEAR")
    ymd_recovery_month_diag <- get_ymd_recovery_diagnostic(identifier, "MONTH")
    ymd_recovery_day_diag   <- get_ymd_recovery_diagnostic(identifier, "DAY")
  }

  # Per-component phrase; only mention columns that actually had issues.
  component_parts <- c(
    .describe_column_issue("YEAR",  n_year_invalid,
                           unlist(bad_year_values,  use.names = FALSE),
                           n_na = n_year_na,  is_datelike = year_datelike,
                           ymd_recovery_diag = ymd_recovery_year_diag),
    .describe_column_issue("MONTH", n_month_invalid,
                           unlist(bad_month_values, use.names = FALSE),
                           n_na = n_month_na, is_datelike = month_datelike,
                           ymd_recovery_diag = ymd_recovery_month_diag),
    .describe_column_issue("DAY",   n_day_invalid,
                           unlist(bad_day_values,   use.names = FALSE),
                           n_na = n_day_na,   is_datelike = day_datelike,
                           ymd_recovery_diag = ymd_recovery_day_diag)
  )
  # Rows with a day that does not exist in its month have no single column to
  # blame, so they get a sentence of their own after the per-column phrases.
  # These rows count as unusable. The sentence joins the example dates with
  # "and", and is in the singular for one row.
  component_parts <- component_parts[!is.na(component_parts)]
  component_txt <- paste(component_parts, collapse = "; ")
  per_column <- if (length(component_parts)) sprintf("Per-column: %s.", component_txt) else ""
  no_day_txt <- if (n_no_such_day > 0L)
    sprintf("%s %s a day that does not exist in its month (for example %s).",
            format(n_no_such_day, big.mark = ",", scientific = FALSE, trim = TRUE),
            if (n_no_such_day == 1L) "row has" else "rows have",
            if (length(no_such_day_eg) > 1L)
              paste(paste(no_such_day_eg[-length(no_such_day_eg)], collapse = ", "), "and",
                    no_such_day_eg[length(no_such_day_eg)])
            else no_such_day_eg)
  else ""
  tail_txt <- paste(c(per_column, no_day_txt)[nzchar(c(per_column, no_day_txt))], collapse = " ")

  pct_invalid  <- sprintf("%.1f%%", (1 - fraction_valid) * 100)
  pct_valid    <- sprintf("%.1f%%", fraction_valid * 100)
  pct_threshold <- sprintf("%.0f%%", .TS_DATE_USABILITY_THRESHOLD * 100)

  description <- if (is_critical) {
    sprintf(
      paste0("Only %d of %d TIMESERIES rows (%s) have usable ",
             "YEAR+MONTH+DAY components; threshold for submission is %s. %s"),
      n_fully_valid, n_total, pct_valid, pct_threshold, tail_txt
    )
  } else {
    sprintf(
      paste0("%s of TIMESERIES rows (%d of %d) have invalid ",
             "YEAR+MONTH+DAY components and will be dropped during assembly. %s"),
      pct_invalid, n_row_invalid, n_total, tail_txt
    )
  }
  description <- trimws(description)

  suggestion <- paste0(
    "Check that YEAR is a 4-digit integer in [1950, 2100], MONTH is 1-12, ",
    "and DAY is 1-31 on every row. Common causes: the YEAR column ",
    "accidentally contains MONTH values, MONTH/DAY columns swapped, ",
    "date-formatted Excel cells, or a separator error making numeric ",
    "parsing fail."
  )

  # TS_DATE_USABILITY is emitted only when at least one row would be dropped.
  # When the only problem is a YEAR inside the wide range but outside the tight
  # one (TS_YEAR_UNUSUAL, nothing dropped), this block is skipped and the set of
  # findings stays empty until the unusual-year block below.
  if (n_row_invalid > 0L) {
    flags <- rbind(flags,
                   make_flag(severity,
                              "TS_DATE_USABILITY",
                              "YEAR/MONTH/DAY",
                              description,
                              suggestion))
  }

  # ---- TS_YEAR_UNUSUAL ----------------------------------------------------
  # Always Major: these rows are kept, because the YEAR is valid under the wide
  # range [1950, 2100], but a YEAR outside the tight expected range [2000, 2040]
  # is worth a check by the submitter. A common cause is a typo (e.g., 2020
  # typed as 2080) in a dataset that otherwise looks clean.
  if (n_year_unusual > 0L) {
    uy_sample <- utils::head(sort(unique(unlist(unusual_year_values,
                                                 use.names = FALSE))), 5L)
    uy_tight  <- .DATE_COMPONENT_TIGHT_RANGES$YEAR
    uy_wide   <- .DATE_COMPONENT_RANGES$YEAR
    uy_desc <- sprintf(paste0("%d of %d TIMESERIES rows carry a YEAR ",
                                 "value that is valid (within [%d, %d]) ",
                                 "but outside the tight expected range ",
                                 "[%d, %d]. Sample unusual value(s): %s. ",
                                 "These rows are kept - confirm they ",
                                 "aren't typos (e.g. 1998 entered as 1898, ",
                                 "2020 entered as 2080) or legitimate ",
                                 "historical / future-calibration records ",
                                 "you can vouch for."),
                        n_year_unusual, n_total,
                        uy_wide[1],  uy_wide[2],
                        uy_tight[1], uy_tight[2],
                        paste(uy_sample, collapse = ", "))
    uy_sugg <- paste0("Check the flagged YEAR values against your ",
                       "submission's source data. If they are typos, fix ",
                       "at the source and re-export. If they are ",
                       "legitimate (long-term monitoring stations with ",
                       "pre-2000 records, etc.), no action needed; the ",
                       "rows pass the check and will be loaded.")
    flags <- rbind(flags,
                   make_flag("MAJOR",
                              "TS_YEAR_UNUSUAL",
                              "YEAR",
                              uy_desc,
                              uy_sugg))
  }

  # ---- TS_TIME_MISSING / TS_TIME_UNPARSEABLE ----------------------------
  # Per-sheet check: every TS sheet should carry a Time-like column (the
  # SoilTemp template default is "Time (24H)"; submitters sometimes
  # rename or omit it). Aggregate across sheets so a dataset with split
  # TS sheets gets a single rollup flag rather than one per sheet.
  time_status_per_sheet <- lapply(
    sheets[ts_sheet_names], .ts_time_status_one_sheet)

  any_missing  <- !vapply(time_status_per_sheet,
                            function(s) s$has_time, logical(1))
  missing_sheets <- ts_sheet_names[any_missing]
  if (length(missing_sheets) > 0L) {
    # The description is written in plain words, because the PDF report and
    # _FLAGS.csv show it exactly as written. The app reads the sheet names back
    # out of the phrase "without a Time column: <sheets>."
    # (.app_time_missing_sheets), so that phrase has to stay as it is.
    miss_desc <- sprintf(paste0("Timeseries sheet(s) without a Time ",
                                "column: %s. Without a time of day, ",
                                "measurements from the same sensor on the ",
                                "same date cannot be told apart. The ",
                                "column is named 'Time' (or 'Time (24H)', ",
                                "as in the submission template) and holds ",
                                "the time of each measurement as HH:MM or ",
                                "HH:MM:SS."),
                        paste(missing_sheets, collapse = ", "))
    # This wording, "no more than, ideally, 4 hours apart", is the same as in
    # the flag glossary and in TS_TIME_NOT_DISTINCT.
    miss_sugg <- paste0("Add a Time column to the named sheet(s) and ",
                         "fill it with the time-of-day for each measurement ",
                         "(HH:MM:SS preferred, HH:MM accepted). The submission ",
                         "template expects measurements no more than, ideally, 4 hours ",
                         "apart, so each record needs its own time of day.")
    flags <- rbind(flags,
                   make_flag("CRITICAL",
                              "TS_TIME_MISSING",
                              "TIME",
                              miss_desc,
                              miss_sugg))
  }

  # Pool the readable-TIME counts over the sheets that have a Time column. The
  # sheets listed as missing above are left out of the denominator, because they
  # already have a finding of their own.
  with_time <- time_status_per_sheet[
    vapply(time_status_per_sheet, function(s) s$has_time, logical(1))]
  if (length(with_time) > 0L) {
    # TIME is counted as submitted. The clean step empties every TIME it cannot
    # read before this check runs, so the cleaned column holds only readable
    # times and blanks, and this check would never find an unreadable one. The
    # step therefore noted, for each sheet, how many cells it read and how many
    # it could not (.time_read_note), and a sheet with such a note is counted
    # from the note. A sheet without one (a caller that did no cleaning first)
    # is counted from the column it is given.
    from_note <- lapply(names(with_time), function(sn) time_readability[[sn]])
    names(from_note) <- names(with_time)
    pick <- function(sn, noted, own) {
      n <- from_note[[sn]]
      if (is.list(n)) noted(n) else own(with_time[[sn]])
    }
    n_total_t  <- sum(vapply(names(with_time), function(sn)
      pick(sn, function(n) n$n_total, function(s) s$n_total_nonempty), numeric(1)))
    n_parse_t  <- sum(vapply(names(with_time), function(sn)
      pick(sn, function(n) n$n_total - n$n_unreadable, function(s) s$n_parseable), numeric(1)))
    sample_un  <- utils::head(unique(unlist(lapply(names(with_time), function(sn)
      pick(sn, function(n) n$sample, function(s) s$sample_unparseable)),
      use.names = FALSE)), 5L)

    if (n_total_t > 0L) {
      pct_parse <- n_parse_t / n_total_t
      n_unparse <- n_total_t - n_parse_t
      # Fewer than 50% readable is Critical, fewer than 90% is Major, and 90% or
      # more with at least one value the app cannot read is Minor.
      tier <- if (pct_parse < .TS_TIME_PARSEABLE_CRITICAL_THRESHOLD)
                "CRITICAL"
              else if (pct_parse < .TS_TIME_PARSEABLE_MAJOR_THRESHOLD)
                "MAJOR"
              else if (n_unparse > 0L) "MINOR"
              else NA_character_
      # Take the higher of that severity and the one TS_TIME_NOT_DISTINCT would
      # have given the rows the clean step emptied. A measurement whose time
      # cannot be read cannot be told apart from another measurement of the same
      # sensor on that day, however small the share of unreadable times is. The
      # tiers are those of TS_TIME_NOT_DISTINCT itself (.cad_tnd_tier), worked
      # out by the cadence probe.
      if (!is.na(tier) && !is.null(unread_severity) && length(unread_severity) == 1L)
        tier <- .max_severity(c(tier, unread_severity))
      if (!is.na(tier)) {
        sample_str <- if (length(sample_un) > 0L)
                         sprintf(" Example unparseable value(s): %s.",
                                 paste(sprintf("'%s'", sample_un),
                                       collapse = ", "))
                       else ""
        ub_desc <- sprintf(paste0("%d of %d TIME values (%.1f%%) could ",
                                    "not be parsed to HH:MM:SS. A wide ",
                                    "range of input formats is accepted ",
                                    "(HH:MM, HH:MM:SS, ",
                                    "HH.MM.SS, decimal-hour numerics, ",
                                    "Excel time cells), but the values ",
                                    "in this submission don't match any ",
                                    "of them.%s"),
                            n_unparse, n_total_t,
                            100 * (1 - pct_parse), sample_str)
        ub_sugg <- paste0("Re-export the TIME column in HH:MM or ",
                           "HH:MM:SS text format. Common causes: ",
                           "Excel auto-formatted the cells as a custom ",
                           "date-time, the column is mixed text + ",
                           "numeric, or a sentinel string ('not ",
                           "recorded') leaked into the data.")
        flags <- rbind(flags,
                       make_flag(tier,
                                  "TS_TIME_UNPARSEABLE",
                                  "TIME",
                                  ub_desc,
                                  ub_sugg))
      }
    }
  }

  list(flags = rbind(vc_flags, flags))
}


# =============================================================================
# BATCH VALIDATION
# =============================================================================

#' Run TIMESERIES validation across all datasets in a normalised_data object.
#'
#' @param norm    A normalised_data object, or a raw nested list.
#' @param verbose Logical; print per-dataset progress (default TRUE).
#' @param ymd_recovery_diagnostics The year, month and day recovery notes of the clean phase, by dataset.
#' @param time_readability What the clean phase's TIME step read as submitted, by dataset and sheet
#'   (`.time_read_note`): how many TIME cells it read and how many it could not. TS_TIME_UNPARSEABLE
#'   counts these; NULL counts the column each sheet has now.
#' @param unread_severity Named character vector, by dataset: the severity TS_TIME_NOT_DISTINCT would have
#'   given the rows the TIME step emptied because the written time could not be read (the cadence probe's
#'   `unread_severity`). TS_TIME_UNPARSEABLE is never lower than it; NULL for none.
#' @return A named list keyed by identifier with validate_timeseries()
#'   results. Has attribute "summary" - a data.frame overview.
#' @noRd
validate_timeseries_batch <- function(norm, verbose = TRUE,
                                      ymd_recovery_diagnostics = NULL,
                                      time_readability = NULL,
                                      unread_severity = NULL) {

  data_list <- extract_data_list(norm)

  results      <- list()
  summary_rows <- list()

  for (id in names(data_list)) {
    sheets <- data_list[[id]]

    if (verbose) message(sprintf("  [ts-valid] %-40s", id), appendLF = FALSE)

    res <- tryCatch(
      validate_timeseries(sheets, identifier = id,
                           ymd_recovery_diagnostics = ymd_recovery_diagnostics,
                           time_readability = time_readability[[id]],
                           unread_severity = if (id %in% names(unread_severity)) unread_severity[[id]]),
      error = function(e) {
        .note_check_error("validate_timeseries", id, e)
        warning(sprintf("validate_timeseries [%s]: %s", id, e$message))
        list(flags = data.frame(
          severity    = "CRITICAL",
          flag        = "ts_valid_error",
          column      = NA_character_,
          description = paste("TIMESERIES check error:", e$message),
          suggestion  = "Check dataset structure",
          stringsAsFactors = FALSE
        ))
      }
    )
    # Populate `$per_row` in the uniform shape so per_row_issues.R can
    # read TIMESERIES findings via the generic `.per_row_from_result()`.
    res$per_row <- .flag_rows_to_per_row(
      id = id, flags = res$flags, default_sheet = "TIMESERIES"
    )
    results[[id]] <- res

    n_flags <- nrow(res$flags)
    if (verbose) {
      if (n_flags == 0L) {
        message(" OK")
      } else {
        sev_tbl <- table(res$flags$severity)
        sev_str <- paste(names(sev_tbl), sev_tbl, sep = ":", collapse = " ")
        message(" ", n_flags, " flag(s) [", sev_str, "]")
      }
    }

    summary_rows[[length(summary_rows) + 1]] <- data.frame(
      identifier = id,
      n_flags    = n_flags,
      stringsAsFactors = FALSE
    )
  }

  summary_df <- if (length(summary_rows) > 0L) {
    do.call(rbind, summary_rows)
  } else {
    data.frame(identifier = character(0), n_flags = integer(0),
               stringsAsFactors = FALSE)
  }
  rownames(summary_df) <- NULL
  attr(results, "summary") <- summary_df
  results
}


# =============================================================================
# BATCH MANIFEST
# =============================================================================

#' Write `_TS_VALIDATION.csv` to `reports_dir`.
#'
#' One row per finding of any severity (Critical, Major or Minor) across all
#' datasets, or only the header when no dataset has a finding. Mirrors the shape
#' of `_REJECTIONS.csv` and `_TRANSFORMATIONS.csv`. The underscore prefix sorts
#' it to the top of folder listings, and every batch run overwrites it, so it
#' reflects the latest state and not earlier findings.
#'
#' @param results     Output of `validate_timeseries_batch()`.
#' @param reports_dir Destination folder (created if needed). Defaults
#'                    to `"output/reports"` to match the other manifests.
#' @return Invisibly, the character path of the written manifest.
#' @noRd
write_ts_validation_manifest <- function(results,
                                         reports_dir = "output/reports") {
  if (!dir.exists(reports_dir)) {
    dir.create(reports_dir, recursive = TRUE)
  }
  manifest_path <- file.path(reports_dir, "_TS_VALIDATION.csv")
  now <- format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")

  rows <- list()
  if (!is.null(results) && length(results) > 0L) {
    for (id in names(results)) {
      flags <- results[[id]]$flags
      if (is.null(flags) || !is.data.frame(flags) || nrow(flags) == 0L) next
      for (i in seq_len(nrow(flags))) {
        rows[[length(rows) + 1L]] <- data.frame(
          identifier   = id,
          severity     = flags$severity[i],
          flag         = flags$flag[i],
          column       = flags$column[i],
          description  = flags$description[i],
          suggestion   = flags$suggestion[i],
          generated_at = now,
          stringsAsFactors = FALSE
        )
      }
    }
  }

  manifest <- if (length(rows) == 0L) {
    data.frame(identifier = character(0), severity = character(0),
               flag = character(0), column = character(0),
               description = character(0), suggestion = character(0),
               generated_at = character(0),
               stringsAsFactors = FALSE)
  } else {
    do.call(rbind, rows)
  }
  rownames(manifest) <- NULL

  tryCatch(
    {
      if (requireNamespace("readr", quietly = TRUE)) {
        readr::write_excel_csv(manifest, manifest_path, na = "")
      } else {
        utils::write.csv(manifest, manifest_path, row.names = FALSE, na = "")
      }
    },
    error = function(e) {
      warning(sprintf("Failed to write TS validation manifest at %s: %s",
                      manifest_path, conditionMessage(e)))
    }
  )
  invisible(manifest_path)
}
