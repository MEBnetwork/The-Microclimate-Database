# =============================================================================
# canonicalise_time.R
#
# canonicalise_time() converts the values of the TIME column of a timeseries
# sheet to one text format, "HH:MM:SS". It is a pure function: it uses only base
# R, calls no other file of the package and has no side effects.
#
# Usage:
#   canonicalise_time(x, identifier = "unknown")
#       -> list(values = character vector of "HH:MM:SS" or NA,
#               log    = data.frame(identifier, index, original, original_class,
#                                   status, canonical, note))
#
# Status codes (only the first three get a row in the log):
#   "canonicalised"  parsed and rewritten to HH:MM:SS
#   "unparseable"    could not be parsed, so the value is set to NA
#   "out_of_range"   parsed, but hour, minute or second is outside 0-23 / 0-59
#   "unchanged"      already in HH:MM:SS form
#   "na_input"       the input was NA or empty; it stays NA
#
# Each input class (POSIXct, Date, hms/difftime, numeric, character) has its own
# vectorised path. In the character path, the formats are found with grepl() on
# the whole vector and converted in batches. A loop over single values took 1 to
# 3 minutes on sheets of 8 million rows.
#
# Dependencies: base R only.
# =============================================================================


# -----------------------------------------------------------------------------
# Public API
# -----------------------------------------------------------------------------

#' Detect and convert an integer "seconds since midnight" TIME column.
#'
#' Some loggers write TIME as a whole number of seconds since midnight (0, 900,
#' 1800, ... 85500 for a 15-minute grid) instead of HH:MM. A single value is
#' ambiguous (900 could also be read as "09:00"), so the test is made on the
#' whole column. It cannot be part of canonicalise_time, which converts one
#' value at a time, so canonicalise_time_sheet in clean_dates.R runs it on the
#' column first. It is a pure function: no I/O, no state.
#'
#' The column is converted only if all of these hold, otherwise it is left
#' untouched. It has at least 5 non-NA values, because fewer are too few to
#' judge a column. Every non-NA value is a whole number from 0 to 86399. The
#' maximum is above 2359, which no valid HHMM is. At least half of the distinct
#' values are impossible as HHMM, with an hour above 23 or a minute above 59.
#' The last two conditions keep a genuine HHMM integer column (all values up to
#' 2359) from being rewritten. The conversion is exact: seconds map straight to
#' HH:MM:SS.
#'
#' @param x TIME column (numeric, or character holding only integers).
#' @return list(recovered = logical). When TRUE, also: `values` (character
#'   HH:MM:SS, NA where x was NA or is not a number, so any text in the column
#'   becomes NA), `n` (count of non-NA values converted), `sample` (a few "in ->
#'   out" examples), `detail` (one-line log note).
#' @noRd
recover_seconds_since_midnight <- function(x) {
  no <- list(recovered = FALSE)
  if (is.null(x) || length(x) == 0L) return(no)
  # POSIXct and Date values are already real times, and hms and difftime values
  # already hold the seconds since midnight, which canonicalise_time() converts
  # exactly in its difftime branch. This test is only for plain numbers
  # (numeric, or text that reads as numbers), where seconds and HHMM cannot be
  # told apart per value.
  if (inherits(x, c("POSIXct", "POSIXt", "Date", "difftime", "hms"))) return(no)
  v  <- suppressWarnings(as.numeric(x))
  nn <- !is.na(v)
  if (sum(nn) < 5L) return(no)               # too few to judge a column signature
  vv <- v[nn]
  if (any(vv != floor(vv)) || any(vv < 0) || any(vv > 86399)) return(no)
  u <- unique(vv)
  if (max(u) <= 2359) return(no)             # could still be HHMM -> leave it
  frac_break <- mean((u %/% 100) > 23 | (u %% 100) > 59)
  if (frac_break < 0.5) return(no)           # too few are impossible as HHMM

  hh <- as.integer(vv %/% 3600)
  mm <- as.integer((vv %% 3600) %/% 60)
  ss <- as.integer(vv %% 60)
  out <- rep(NA_character_, length(x))
  out[nn] <- sprintf("%02d:%02d:%02d", hh, mm, ss)

  ex  <- utils::head(sort(u), 3L)
  exi <- as.integer(ex)
  smp <- paste(sprintf("%d->%02d:%02d:%02d", exi,
                       exi %/% 3600L, (exi %% 3600L) %/% 60L, exi %% 60L),
               collapse = ", ")
  list(recovered = TRUE, values = out, n = sum(nn), sample = smp,
       detail = sprintf(paste0("integer seconds since midnight (0..%d) -> ",
                               "HH:MM:SS; %d value(s), %.0f%% impossible as HH:MM"),
                        max(vv), sum(nn), 100 * frac_break))
}

#' Detect and convert a TIME column stored as an Excel day fraction (0 to 1).
#'
#' Excel stores a time of day as a fraction of a 24-hour day: 0 = midnight, 0.5
#' = noon, 0.25 = 06:00. When such a cell is read as text it arrives as
#' "0.0104166666666667". The per-value conversion cannot tell it from an
#' ambiguous 2-part dotted value, so it becomes NA. A single value is ambiguous
#' too: 0.5 could be the decimal hour 0.5, which is 00:30. So, like
#' recover_seconds_since_midnight, this is decided for the whole column, in
#' canonicalise_time_sheet in clean_dates.R, before the per-value conversion.
#'
#' The column is converted only if all of these hold. At least 5 values are
#' numeric, every numeric value is in [0, 1), at least 5 of them are distinct,
#' and the maximum is at least 0.04. The distinct count and the maximum make
#' sure the values form a real series of times, not a constant or a cluster near
#' midnight. Values confined to [0, 1) can only be day fractions, because a
#' decimal-hour column would exceed 1 for any time after 01:00. Only the numeric
#' positions are rewritten. Non-numeric values (e.g., HH:MM text in a mixed
#' column) are left untouched for the per-value conversion.
#'
#' @param x TIME column (numeric, or character holding only numbers).
#' @return list(recovered = logical). When TRUE, also: `values` (character
#'   HH:MM:SS, NA where x was NA), `n`, `sample`, `detail`.
#' @noRd
recover_excel_day_fraction <- function(x) {
  no <- list(recovered = FALSE)
  if (is.null(x) || length(x) == 0L) return(no)
  # Real time classes already encode the time; only untyped numeric/character
  # columns are genuinely ambiguous.
  if (inherits(x, c("POSIXct", "POSIXt", "Date", "difftime", "hms"))) return(no)
  v  <- suppressWarnings(as.numeric(x))
  nn <- !is.na(v)
  if (sum(nn) < 5L) return(no)
  vv <- v[nn]
  if (any(vv < 0) || any(vv >= 1)) return(no)   # not all a fraction of a day
  u <- unique(vv)
  if (length(u) < 5L) return(no)                # need a real spread, not a constant
  if (max(u) < 0.04) return(no)                 # all near midnight -> too ambiguous

  secs <- as.integer(round(vv * 86400))
  secs[secs >= 86400L] <- 0L                    # just below 1 rounds to 86400
  # Start from the original values, so that non-numeric values (e.g., "08:00"
  # text in a mixed column) pass through unchanged, and overwrite only the
  # numeric day-fraction positions.
  out <- as.character(x)
  out[nn] <- sprintf("%02d:%02d:%02d",
                     secs %/% 3600L, (secs %% 3600L) %/% 60L, secs %% 60L)

  ex  <- utils::head(sort(u), 3L)
  exs <- as.integer(round(ex * 86400))
  smp <- paste(sprintf("%.4f->%02d:%02d:%02d", ex,
                       exs %/% 3600L, (exs %% 3600L) %/% 60L, exs %% 60L),
               collapse = ", ")
  list(recovered = TRUE, values = out, n = sum(nn), sample = smp,
       detail = sprintf(paste0("Excel day-fraction (0..1) -> HH:MM:SS; ",
                               "%d value(s), %d distinct, max=%.4f"),
                        sum(nn), length(u), max(vv)))
}

#' Detect and convert a TIME column of integers that hold HHMM without a colon
#' (e.g., 815 -> "08:15:00", 1230 -> "12:30:00", 2345 -> "23:45:00"). Like
#' recover_seconds_since_midnight and recover_excel_day_fraction, this is
#' decided for the whole column, before the per-value conversion, by
#' canonicalise_time_sheet in clean_dates.R. This is because a single 815 could
#' also be the decimal hour 8.15. Without it, every value of 24 or more would
#' become NA: as numbers they are read as decimal hours, and as text they match
#' no format.
#'
#' The column is converted only if all of these hold. At least 5 values are
#' numeric, and at least 5 of them are distinct. All are whole numbers from 0 to
#' 2359. Every one is a valid HHMM, with an hour up to 23 and minutes up to 59.
#' At least half of the values are 24 or more, which is impossible for a decimal
#' hour in the range 0 to 23. The last test separates the two cases. An
#' integer-hourly column {0, 1, ..., 23} is a valid decimal-hour column (00:00
#' to 23:00) and is left alone. An HHMM grid ({0, 15, 30, 45, 100, ..., 2345})
#' is mostly 24 or more and is converted. Because of these conditions it never
#' applies together with the seconds test (maximum above 2359) or the
#' day-fraction test (all values below 1). Only the numeric positions are
#' rewritten; mixed HH:MM text is left untouched.
#'
#' @param x TIME column (numeric, or character holding only numbers).
#' @return list(recovered = logical); when TRUE also values / n / sample / detail.
#' @noRd
recover_hhmm_integer <- function(x) {
  no <- list(recovered = FALSE)
  if (is.null(x) || length(x) == 0L) return(no)
  if (inherits(x, c("POSIXct", "POSIXt", "Date", "difftime", "hms"))) return(no)
  v  <- suppressWarnings(as.numeric(x))
  nn <- !is.na(v)
  if (sum(nn) < 5L) return(no)
  vv <- v[nn]
  if (any(vv != floor(vv)) || any(vv < 0) || any(vv > 2359)) return(no)
  u <- unique(vv)
  if (length(u) < 5L) return(no)                 # need a real spread, not a constant
  hh <- as.integer(vv %/% 100L)
  mm <- as.integer(vv %% 100L)
  if (any(hh > 23L) || any(mm > 59L)) return(no) # structurally not HHMM
  frac_impossible <- mean(vv >= 24)              # impossible as an in-range decimal hour
  if (frac_impossible < 0.5) return(no)          # ambiguous / likely integer-hourly (0..23)

  out <- as.character(x)                          # NON-DESTRUCTIVE base
  out[nn] <- sprintf("%02d:%02d:00", hh, mm)

  ex  <- utils::head(sort(u), 3L)
  exi <- as.integer(ex)
  smp <- paste(sprintf("%d->%02d:%02d:00", exi, exi %/% 100L, exi %% 100L),
               collapse = ", ")
  list(recovered = TRUE, values = out, n = sum(nn), sample = smp,
       detail = sprintf(paste0("colon-less HHMM integer -> HH:MM:SS; %d value(s), ",
                               "%d distinct, %.0f%% impossible as decimal hours"),
                        sum(nn), length(u), 100 * frac_impossible))
}

#' Canonicalise a TIMESERIES$TIME vector to "HH:MM:SS" format.
#'
#' Handles the TIME formats found in submitted files. As text, it reads
#' HH:MM:SS, HH:MM, H:M, HH, dot-separated (HH.MM.SS) and 12-hour with AM/PM. It
#' also reads 24:00 as end of day, a full date-time written as text, and HH:MM
#' with a stray timestamp in the seconds field (the seconds become 00). Numbers
#' are read as decimal hours. Other accepted classes are hms/difftime, POSIXct
#' (an Excel time cell or modern) and Date. Anything else is set to NA and
#' recorded in the log with status "unparseable" or "out_of_range".
#'
#' Pure function: no side effects, no I/O, no global state.
#'
#' @param x           Input vector. Any class supported above.
#' @param identifier  Optional dataset identifier (passed to the log).
#' @return list(values, log) - values is a character vector the same length
#'   as x; log is a data.frame with one row per non-trivial transformation
#'   (i.e. excluding "unchanged" and "na_input" rows).
#' @noRd
canonicalise_time <- function(x, identifier = "unknown") {

  n <- length(x)
  if (n == 0L) {
    return(list(values = character(0), log = .empty_canon_log()))
  }

  originals_chr  <- .as_char_vec(x)
  original_class <- class(x)[1]

  # Fast path with unique() and match() for inputs with many repeated values.
  # The result depends only on the value, and TIME columns have few distinct
  # values (at most 86400 distinct HH:MM:SS times) but can have tens of millions
  # of rows. So the distinct values are converted once and the results (values,
  # status, notes) are copied to every row by position. The output values and
  # the per-row log are byte-identical to converting each row. Without this, a
  # TIME column of 41.7 million rows took about 75 s. The gate skips this for
  # small inputs and for inputs with many distinct values, where the cost of
  # unique() and match() would not pay off.
  #
  # x[!duplicated(x)] is used instead of unique(x) because unique() drops the
  # class of an hms/difftime column (it returns a bare numeric), which would
  # send the distinct values through the numeric branch. Subsetting with `[`
  # keeps the class and gives the same first-occurrence order as unique(), so
  # the difftime branch is used.
  if (n > 10000L && length(ux <- x[!duplicated(x)]) <= n %/% 2L) {
    cu   <- .canonicalise_time_core(ux)
    idx  <- match(x, ux)
    core <- list(values = cu$values[idx],
                 status = cu$status[idx],
                 notes  = cu$notes[idx])
  } else {
    core <- .canonicalise_time_core(x)
  }

  # Anything still NA in `status` is a bug - defensive fallback.
  status <- core$status
  status[is.na(status)] <- "unparseable"

  list(values = core$values,
       log    = .build_log(originals_chr, original_class, status, core$values,
                           core$notes, identifier))
}


# Per-element canonicalisation core: dispatch on input class and return the
# parallel (values, status, notes) vectors. No log, no I/O, no global state.
# Wrapped by canonicalise_time(), which adds the unique+match fast path and
# builds the log. Split out so the fast path can run the core over the distinct
# values only.
.canonicalise_time_core <- function(x) {
  n <- length(x)
  # Per-element output vectors. values defaults to NA and gets overwritten
  # where canonicalisation succeeds.
  values <- rep(NA_character_, n)
  status <- rep(NA_character_, n)
  notes  <- rep("",            n)

  na_mask <- is.na(x)
  status[na_mask] <- "na_input"

  if (inherits(x, "POSIXt")) {
    .vec_posixct(x, na_mask, values, status, notes) -> upd
    values <- upd$values; status <- upd$status; notes <- upd$notes

  } else if (inherits(x, "Date")) {
    keep <- !na_mask
    values[keep] <- "00:00:00"
    status[keep] <- "canonicalised"
    notes[keep]  <- "Date class with no time component -> 00:00:00"

  } else if (inherits(x, "difftime")) {
    # hms and difftime values already hold the seconds since midnight, so they
    # are formatted directly. is.numeric() is FALSE for hms and difftime values,
    # so without this branch they would fall to the unsupported-class branch
    # below and every value would become NA.
    upd <- .vec_seconds_of_day(as.numeric(x, units = "secs"),
                               na_mask, values, status, notes)
    values <- upd$values; status <- upd$status; notes <- upd$notes

  } else if (is.numeric(x) || is.integer(x)) {
    upd <- .vec_numeric(as.numeric(x), na_mask, values, status, notes)
    values <- upd$values; status <- upd$status; notes <- upd$notes

  } else if (is.character(x) || is.factor(x)) {
    s <- if (is.factor(x)) as.character(x) else x
    upd <- .vec_character(s, na_mask, values, status, notes)
    values <- upd$values; status <- upd$status; notes <- upd$notes

  } else {
    keep <- !na_mask
    status[keep] <- "unparseable"
    notes[keep]  <- sprintf("Unsupported input class: %s",
                            paste(class(x), collapse = "/"))
  }

  list(values = values, status = status, notes = notes)
}


# -----------------------------------------------------------------------------
# Seconds-of-day path (hms / difftime)
# -----------------------------------------------------------------------------

# Convert a numeric vector of "seconds since midnight" to HH:MM:SS. Whole
# numbers in [0, 86399] become times; anything else (fractional or out of the
# day) is marked out_of_range. Vectorised; no I/O.
.vec_seconds_of_day <- function(secs, na_mask, values, status, notes) {
  keep   <- !na_mask & !is.na(secs)
  good   <- keep & (secs == floor(secs)) & secs >= 0 & secs <= 86399
  badrng <- keep & !good
  if (any(good)) {
    sg <- secs[good]
    values[good] <- sprintf("%02d:%02d:%02d",
                            as.integer(sg %/% 3600),
                            as.integer((sg %% 3600) %/% 60),
                            as.integer(sg %% 60))
    status[good] <- "canonicalised"
    notes[good]  <- "seconds since midnight (hms/difftime) -> HH:MM:SS"
  }
  if (any(badrng)) {
    status[badrng] <- "out_of_range"
    notes[badrng]  <- "seconds since midnight outside 0..86399 or non-integer"
  }
  list(values = values, status = status, notes = notes)
}


# -----------------------------------------------------------------------------
# POSIXct vectorised path
# -----------------------------------------------------------------------------

.vec_posixct <- function(x, na_mask, values, status, notes) {
  keep <- !na_mask
  if (!any(keep)) return(list(values = values, status = status, notes = notes))

  # Without a tzone attribute, format() uses the time zone of the machine, which
  # gives different results on different machines. So the attribute is used
  # whenever it is set (readxl always sets "UTC", so the normal data flow is
  # unaffected). When it is missing, the function falls back to the machine's
  # time zone but warns, so the missing time zone is not hidden. Making sure a
  # time zone is present is the job of the METADATA$TIMEZONE validation
  # upstream, not of this function.
  tz <- attr(x, "tzone")
  if (is.null(tz) || !nzchar(tz[1L])) {
    warning(sprintf(
      paste0("canonicalise_time: POSIXct input has no tzone attribute; ",
             "format() will use the system TZ ('%s'), which can differ ",
             "across machines. Set tz= explicitly when constructing POSIXct ",
             "to avoid cross-machine inconsistency."),
      Sys.timezone()
    ))
    fmt <- format(x[keep], "%H:%M:%S")
  } else {
    fmt <- format(x[keep], "%H:%M:%S", tz = tz)
  }
  valid <- !is.na(fmt) & .is_valid_hms_vec(fmt)

  keep_idx     <- which(keep)
  valid_idx    <- keep_idx[valid]
  invalid_idx  <- keep_idx[!valid]

  values[valid_idx] <- fmt[valid]
  status[valid_idx] <- "canonicalised"
  notes[valid_idx]  <- "POSIXct -> HH:MM:SS via format()"

  if (length(invalid_idx)) {
    values[invalid_idx] <- NA_character_
    status[invalid_idx] <- "unparseable"
    notes[invalid_idx]  <- "POSIXct value yielded invalid HH:MM:SS"
  }
  list(values = values, status = status, notes = notes)
}


# -----------------------------------------------------------------------------
# Numeric / integer vectorised path
# -----------------------------------------------------------------------------

.vec_numeric <- function(xn, na_mask, values, status, notes) {
  keep        <- !na_mask
  finite_mask <- keep & is.finite(xn)
  in_range    <- finite_mask & xn >= 0 & xn < 24

  # Non-finite (Inf / NaN that survived na_mask)
  nonfin <- keep & !is.finite(xn)
  if (any(nonfin)) {
    values[nonfin] <- NA_character_
    status[nonfin] <- "unparseable"
    notes[nonfin]  <- "Non-finite numeric value"
  }

  # Out of [0, 24)
  oor <- finite_mask & !in_range
  if (any(oor)) {
    values[oor] <- NA_character_
    status[oor] <- "out_of_range"
    notes[oor]  <- sprintf("Numeric hour %.4f outside [0, 24)", xn[oor])
  }

  # In range - vectorised decimal-hour -> HH:MM:SS
  if (any(in_range)) {
    secs <- as.integer(round(xn[in_range] * 3600))
    hh <- secs %/% 3600L
    rem <- secs %% 3600L
    mm <- rem %/% 60L
    ss <- rem %% 60L
    # Pathological: 23.99999 * 3600 rounds to 86400, giving hh=24L. Demote
    # those to out_of_range rather than emitting an invalid "24:00:00".
    overflow <- hh >= 24L
    if (any(overflow)) {
      ofl_idx <- which(in_range)[overflow]
      values[ofl_idx] <- NA_character_
      status[ofl_idx] <- "out_of_range"
      notes[ofl_idx]  <- sprintf("Numeric hour %.6f rounded to >=24h",
                                 xn[ofl_idx])
      in_range[ofl_idx] <- FALSE
    }
    if (any(in_range)) {
      keep_idx <- which(in_range)
      ok_secs  <- as.integer(round(xn[keep_idx] * 3600))
      hh2 <- ok_secs %/% 3600L
      mm2 <- (ok_secs %% 3600L) %/% 60L
      ss2 <- ok_secs %% 60L
      out <- sprintf("%02d:%02d:%02d", hh2, mm2, ss2)
      values[keep_idx] <- out
      status[keep_idx] <- "canonicalised"
      notes[keep_idx]  <- sprintf("Numeric hour %.4f -> %s", xn[keep_idx], out)
    }
  }
  list(values = values, status = status, notes = notes)
}


# -----------------------------------------------------------------------------
# Character vectorised path: bucket-by-format
# -----------------------------------------------------------------------------

.vec_character <- function(s_raw, na_mask, values, status, notes) {

  # Trim once; remember which were modified by trimming
  s        <- trimws(s_raw)
  was_trim <- !na_mask & (s != s_raw)

  # Empty / "NA" / "N/A" -> na_input
  empty_mask <- !na_mask &
                (!nzchar(s) | toupper(s) %in% c("NA", "N/A"))
  status[empty_mask] <- "na_input"

  remaining <- !na_mask & !empty_mask

  # ---- Pattern EOD: end-of-day "24:00" / "24:00:00" -> "00:00:00" ----------
  # ISO 8601 allows 24:00 as an end-of-day marker (the same moment as 00:00 the
  # next day), and some loggers write the day's last stamp this way. As a time
  # of day it becomes 00:00:00 (the sheet's Y/M/D columns carry the date).
  # Otherwise the strict HH:MM and HH:MM:SS patterns below would reject hour 24
  # as out_of_range and the measurement would become NA.
  m <- remaining & grepl("^24:00(:00)?$", s)
  if (any(m)) {
    values[m] <- "00:00:00"
    status[m] <- "canonicalised"
    notes[m]  <- "End-of-day 24:00 -> 00:00:00"
    remaining[m] <- FALSE
  }

  # ---- Pattern DT: a full date-time string, keep only the time of day ------
  # Some exports drop an Excel/ISO datetime into the TIME cell, e.g.
  # "1899-12-31 00:15:00" (Excel's zero-date epoch) or
  # "2022-06-20 08:30". The date part is irrelevant in a TIME column (the sheet
  # carries its own Y/M/D), so keep the HH:MM(:SS).
  dt_re <- "^\\d{4}-\\d{1,2}-\\d{1,2}[ T](\\d{1,2}):(\\d{1,2})(?::(\\d{1,2}))?$"
  m <- remaining & grepl(dt_re, s, perl = TRUE)
  if (any(m)) {
    rm     <- regmatches(s[m], regexec(dt_re, s[m], perl = TRUE))
    h      <- as.integer(vapply(rm, `[`, character(1), 2L))
    mm     <- as.integer(vapply(rm, `[`, character(1), 3L))
    ss_raw <- vapply(rm, `[`, character(1), 4L)
    ss     <- ifelse(nzchar(ss_raw), suppressWarnings(as.integer(ss_raw)), 0L)
    valid  <- !is.na(h) & !is.na(mm) & !is.na(ss) &
              h >= 0L & h <= 23L & mm >= 0L & mm <= 59L & ss >= 0L & ss <= 59L
    idx <- which(m)
    .apply_pattern(idx, valid, sprintf("%02d:%02d:%02d", h, mm, ss),
                   note_canon = "Datetime string in the TIME cell -> kept the time of day",
                   note_oor   = "Datetime string time components outside range",
                   values, status, notes) -> upd
    values <- upd$values; status <- upd$status; notes <- upd$notes
    remaining[m] <- FALSE
  }

  # ---- Pattern A: already-canonical HH:MM:SS ------------------------------
  m <- remaining & grepl("^\\d{2}:\\d{2}:\\d{2}$", s)
  if (any(m)) {
    valid <- m & .is_valid_hms_vec(s)
    invalid <- m & !valid
    # Valid: status depends on whether trimming changed the string
    same_str <- valid & !was_trim
    diff_str <- valid &  was_trim
    values[same_str] <- s[same_str]
    status[same_str] <- "unchanged"
    values[diff_str] <- s[diff_str]
    status[diff_str] <- "canonicalised"
    notes[diff_str]  <- "Trimmed surrounding whitespace"
    # Invalid HMS components
    if (any(invalid)) {
      values[invalid] <- NA_character_
      status[invalid] <- "out_of_range"
      notes[invalid]  <- "HH:MM:SS string outside valid ranges"
    }
    remaining[m] <- FALSE
  }

  # ---- Pattern B: H:M:S unpadded (1- or 2-digit) --------------------------
  # Catches "1:5:9", "01:5:09", "8:00:00" - anything HMS-shaped not already
  # caught by the strict 2-digit pattern above.
  m <- remaining & grepl("^\\d{1,2}:\\d{1,2}:\\d{1,2}$", s)
  if (any(m)) {
    parts <- strsplit(s[m], ":", fixed = TRUE)
    h  <- as.integer(vapply(parts, `[`, character(1), 1L))
    mm <- as.integer(vapply(parts, `[`, character(1), 2L))
    ss <- as.integer(vapply(parts, `[`, character(1), 3L))
    valid <- !is.na(h) & !is.na(mm) & !is.na(ss) &
             h  >= 0L & h  <= 23L &
             mm >= 0L & mm <= 59L &
             ss >= 0L & ss <= 59L
    idx <- which(m)
    .apply_pattern(idx, valid, sprintf("%02d:%02d:%02d", h, mm, ss),
                   note_canon = "Zero-padded H:M:S",
                   note_oor   = "H:M:S components outside range",
                   values, status, notes) -> upd
    values <- upd$values; status <- upd$status; notes <- upd$notes
    remaining[m] <- FALSE
  }

  # ---- Pattern B2: HH:MM with a full timestamp in the seconds field -------
  # Some exports write a full UNIX timestamp in the seconds position, e.g.,
  # "00:00:1596232800". This is not random corruption: the 10-digit number
  # decodes (as seconds since 1970) to the time of the same measurement. In a
  # file of about 2 million rows, its minute matched the HH:MM part in every
  # row, and its date matched the row's own date in 93% of them (the rest were
  # midnight time-zone crossings). So the HH:MM is the real (15-minute) time of
  # the measurement, and the seconds field is not a value from 0 to 59. The
  # HH:MM is kept and the seconds are set to 00. The true seconds could be
  # decoded from the timestamp, but 00 is set for simplicity, since the shift is
  # under one minute on 15-minute data. The seconds field needs 5 or more digits
  # (not 3 or 4), so that a genuine typo like "12:30:100" stays unparseable
  # instead of being silently truncated.
  m <- remaining & grepl("^\\d{1,2}:\\d{1,2}:\\d{5,}$", s)
  if (any(m)) {
    parts <- strsplit(s[m], ":", fixed = TRUE)
    h  <- as.integer(vapply(parts, `[`, character(1), 1L))
    mm <- as.integer(vapply(parts, `[`, character(1), 2L))
    valid <- !is.na(h) & !is.na(mm) &
             h  >= 0L & h  <= 23L &
             mm >= 0L & mm <= 59L
    idx <- which(m)
    .apply_pattern(idx, valid, sprintf("%02d:%02d:00", h, mm),
                   note_canon = paste("The seconds position held a full",
                     "date-and-time stamp instead of a 0 to 59 value (an export",
                     "glitch); kept the hour and minute and set seconds to 00.",
                     "The shift is under one minute."),
                   note_oor   = "HH:MM (with a stray timestamp in seconds) components outside range",
                   values, status, notes) -> upd
    values <- upd$values; status <- upd$status; notes <- upd$notes
    remaining[m] <- FALSE
  }

  # ---- Pattern C: HH:MM (no seconds) --------------------------------------
  m <- remaining & grepl("^\\d{1,2}:\\d{1,2}$", s)
  if (any(m)) {
    parts <- strsplit(s[m], ":", fixed = TRUE)
    h  <- as.integer(vapply(parts, `[`, character(1), 1L))
    mm <- as.integer(vapply(parts, `[`, character(1), 2L))
    valid <- !is.na(h) & !is.na(mm) &
             h  >= 0L & h  <= 23L &
             mm >= 0L & mm <= 59L
    idx <- which(m)
    .apply_pattern(idx, valid, sprintf("%02d:%02d:00", h, mm),
                   note_canon = "HH:MM -> HH:MM:SS",
                   note_oor   = "HH:MM components outside range",
                   values, status, notes) -> upd
    values <- upd$values; status <- upd$status; notes <- upd$notes
    remaining[m] <- FALSE
  }

  # ---- Pattern D: 12-hour AM/PM ------------------------------------------
  ampm_re <- "^(\\d{1,2}):(\\d{1,2})(?::(\\d{1,2}))?\\s*([AaPp])\\.?\\s*[Mm]\\.?$"
  m <- remaining & grepl(ampm_re, s, perl = TRUE)
  if (any(m)) {
    rm  <- regmatches(s[m], regexec(ampm_re, s[m], perl = TRUE))
    h12 <- as.integer(vapply(rm, `[`, character(1), 2L))
    mm  <- as.integer(vapply(rm, `[`, character(1), 3L))
    ss_raw <- vapply(rm, `[`, character(1), 4L)
    ss  <- ifelse(nzchar(ss_raw), suppressWarnings(as.integer(ss_raw)), 0L)
    ampm <- toupper(vapply(rm, `[`, character(1), 5L))
    valid <- !is.na(h12) & !is.na(mm) & !is.na(ss) &
             h12 >= 1L & h12 <= 12L &
             mm  >= 0L & mm  <= 59L &
             ss  >= 0L & ss  <= 59L
    h24 <- ifelse(ampm == "A",
                  ifelse(h12 == 12L, 0L, h12),
                  ifelse(h12 == 12L, 12L, h12 + 12L))
    idx <- which(m)
    .apply_pattern(idx, valid, sprintf("%02d:%02d:%02d", h24, mm, ss),
                   note_canon = "12-hour -> 24-hour",
                   note_oor   = "12-hour components outside range",
                   values, status, notes) -> upd
    values <- upd$values; status <- upd$status; notes <- upd$notes
    remaining[m] <- FALSE
  }

  # ---- Pattern E: Pure integer-hour string ("8", "08", "23") --------------
  m <- remaining & grepl("^\\d{1,2}$", s)
  if (any(m)) {
    h <- as.integer(s[m])
    valid <- !is.na(h) & h >= 0L & h <= 23L
    idx <- which(m)
    .apply_pattern(idx, valid, sprintf("%02d:00:00", h),
                   note_canon = "Integer-hour string -> HH:00:00",
                   note_oor   = "Integer-hour string outside [0, 23]",
                   values, status, notes) -> upd
    values <- upd$values; status <- upd$status; notes <- upd$notes
    remaining[m] <- FALSE
  }

  # ---- Pattern F: Dot-separated H.M.S (three parts only, "11.50.00") ----
  # A three-part dotted value can only be hours, minutes and seconds (one
  # submitted timeseries is written this way). A two-part dotted value ("8.5",
  # "11.50") is ambiguous and is handled by Pattern G below.
  m <- remaining & grepl("^\\d{1,2}\\.\\d{1,2}\\.\\d{1,2}$", s)
  if (any(m)) {
    parts_list <- strsplit(s[m], ".", fixed = TRUE)
    h  <- as.integer(vapply(parts_list, `[`, character(1), 1L))
    mm <- as.integer(vapply(parts_list, `[`, character(1), 2L))
    ss <- as.integer(vapply(parts_list, `[`, character(1), 3L))
    valid <- !is.na(h) & !is.na(mm) & !is.na(ss) &
             h  >= 0L & h  <= 23L &
             mm >= 0L & mm <= 59L &
             ss >= 0L & ss <= 59L
    idx <- which(m)
    .apply_pattern(idx, valid, sprintf("%02d:%02d:%02d", h, mm, ss),
                   note_canon = "Dot-separated H.M.S -> HH:MM:SS",
                   note_oor   = "Dot-separated H.M.S components outside range",
                   values, status, notes) -> upd
    values <- upd$values; status <- upd$status; notes <- upd$notes
    remaining[m] <- FALSE
  }

  # ---- Pattern G: ambiguous 2-part dotted ("8.5", "11.50") --------------
  # A two-part dotted string could mean hours and minutes, where the dot
  # replaces the colon ("8.5" is 08:05), or a decimal hour ("8.5" is 08:30). The
  # data seen so far has no examples either way, so there is no basis to pick
  # one. Rather than convert it silently either way, the value is flagged as
  # unparseable, with a note that points the submitter to an unambiguous format.
  # A number (8.5 as a numeric value, not text) is always a decimal hour and is
  # handled by the numeric path.
  m <- remaining & grepl("^\\d{1,2}\\.\\d+$", s)
  if (any(m)) {
    values[m] <- NA_character_
    status[m] <- "unparseable"
    notes[m]  <- paste0("Ambiguous 2-part dotted value: '", s[m],
                        "' could be positional H.M (e.g. 8:05) or decimal ",
                        "hour (e.g. 8.5h = 8:30). Use HH:MM:SS, HH:MM, or ",
                        "the 3-part dotted form (HH.MM.SS) instead.")
    remaining[m] <- FALSE
  }

  # ---- Anything still un-bucketed is unparseable --------------------------
  if (any(remaining)) {
    values[remaining] <- NA_character_
    status[remaining] <- "unparseable"
    notes[remaining]  <- sprintf("No matching format for string: %s",
                                 s_raw[remaining])
  }

  list(values = values, status = status, notes = notes)
}


# -----------------------------------------------------------------------------
# Helpers
# -----------------------------------------------------------------------------

# Puts the result of one pattern into the output vectors (values, status, notes)
# at the rows idx and returns the updated vectors: rows where valid is TRUE
# become "canonicalised" with the converted time, the others become
# "out_of_range" with NA. This keeps the code of each pattern short.
.apply_pattern <- function(idx, valid, canonical_vec,
                           note_canon, note_oor,
                           values, status, notes) {
  v_idx <- idx[valid]
  i_idx <- idx[!valid]
  if (length(v_idx)) {
    values[v_idx] <- canonical_vec[valid]
    status[v_idx] <- "canonicalised"
    notes[v_idx]  <- note_canon
  }
  if (length(i_idx)) {
    values[i_idx] <- NA_character_
    status[i_idx] <- "out_of_range"
    notes[i_idx]  <- note_oor
  }
  list(values = values, status = status, notes = notes)
}

# Vectorised HH:MM:SS-string validity check: TRUE iff the string parses to
# H in [0,23], M in [0,59], S in [0,59].
.is_valid_hms_vec <- function(s) {
  ok <- !is.na(s) & nzchar(s) & grepl("^\\d{1,2}:\\d{1,2}:\\d{1,2}$", s)
  out <- rep(FALSE, length(s))
  if (!any(ok)) return(out)
  parts <- strsplit(s[ok], ":", fixed = TRUE)
  h  <- as.integer(vapply(parts, `[`, character(1), 1L))
  m  <- as.integer(vapply(parts, `[`, character(1), 2L))
  ss <- as.integer(vapply(parts, `[`, character(1), 3L))
  out[ok] <- !is.na(h) & !is.na(m) & !is.na(ss) &
             h  >= 0L & h  <= 23L &
             m  >= 0L & m  <= 59L &
             ss >= 0L & ss <= 59L
  out
}

# Vectorised "to character" coercion preserving useful representations of
# date/time inputs for the log.
.as_char_vec <- function(x) {
  if (is.null(x))       return(character(0))
  if (inherits(x, "POSIXt")) return(format(x, "%Y-%m-%d %H:%M:%S"))
  if (inherits(x, "Date"))   return(format(x))
  as.character(x)
}

# Build the log data.frame from parallel vectors, keeping only rows whose
# status is informative ("canonicalised", "unparseable", "out_of_range").
.build_log <- function(originals_chr, original_class, status, canonical,
                       notes, identifier) {
  keep <- status %in% c("canonicalised", "unparseable", "out_of_range")
  if (!any(keep)) return(.empty_canon_log())
  data.frame(
    identifier     = identifier,
    index          = which(keep),
    original       = originals_chr[keep],
    original_class = original_class,
    status         = status[keep],
    canonical      = canonical[keep],
    note           = notes[keep],
    stringsAsFactors = FALSE
  )
}

.empty_canon_log <- function() {
  data.frame(
    identifier     = character(0),
    index          = integer(0),
    original       = character(0),
    original_class = character(0),
    status         = character(0),
    canonical      = character(0),
    note           = character(0),
    stringsAsFactors = FALSE
  )
}
