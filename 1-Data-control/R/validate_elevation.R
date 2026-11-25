# =============================================================================
# validate_elevation.R
#
# Is this elevation possible in the country the submitter declared?
#
# The schema's global range (columns_v3: -435 to 8000 m) catches an elevation
# that is impossible anywhere on Earth. It cannot catch one that is impossible
# in the declared country. A German site at 6644 m is inside the global range
# but far above Germany's highest point (2962 m).
#
# This happens in practice: a dataset whose elevations were all 100 times too
# large is only partly caught by the global range. The country check catches
# more of them, with values like 6644 and 7268, which are ordinary numbers until
# the country code turns out to be DE.
#
# The check has two passes. Pass 1 compares each row with the window of its
# country. Pass 2 checks whether the whole ELEVATION column is scaled by a power
# of ten (see .el_detect_scale).
#
# Design:
# - It is independent of the geolocation checks. Coordinates and elevation must
#   not be assumed wrong together: an elevation can be corrupt with perfectly
#   good coordinates and the reverse. So the check reads COUNTRY_CODE and
#   ELEVATION only, and never LATITUDE / LONGITUDE. It is deliberately not a
#   point-in-polygon test against a terrain model.
# - Pass 1 skips a country with no entry in the table, as validate_sensor_length
#   skips an unrecognised device. The table covers the countries in the
#   submissions so far. Extending it is a CSV edit (country_elevation.csv) with
#   no code change.
# - A generous margin (see .EL_MARGIN_*) sits on top of the published extremes,
#   so that a site near a summit, a rounding difference, or an error in our own
#   table does not give a false alarm. The check is meant to catch corruption
#   like the 100-times-too-large values above, not to police a few hundred
#   metres.
#
# The severity is Major, matching ELEVATION's level in columns_v3 and the other
# advisory metadata checks. It appears in the report and does not block.
#
# Pipeline position: phase_validate (phases.R) merges the results into the
# shared per-dataset results (sl_results) with merge_sh_into_sl, as it does for
# the validators before it.
# =============================================================================


# =============================================================================
# CONSTANTS
# =============================================================================

.EL_COUNTRY_COL <- "COUNTRY_CODE"
.EL_VALUE_COL   <- "ELEVATION"
.EL_RDI_COL     <- "RAW_DATA_IDENTIFIER"

# The margin added above a country's highest point and below its lowest. It is
# deliberately generous: the published extremes are exact, but a site can sit
# close to a summit, elevations get rounded, and the table is written by hand
# from reference figures. What the margin lets through is a matter of a few
# hundred metres, whereas the errors worth catching are out by thousands.
.EL_MARGIN_ABS_M <- 200      # at least this much headroom above the summit
.EL_MARGIN_FRAC  <- 0.05     # ... or 5% of it, whichever is larger
.EL_MARGIN_LOW_M <- 100      # headroom below the lowest point

# Fallback window for a country the table does not list. Mirrors ELEVATION's
# RANGE rule in columns_v3.xlsx; a test asserts the two still agree, because
# this is a copy and copies drift.
.EL_GLOBAL_WINDOW <- c(-435, 8000)

# Whole-column scale detection (pass 2). If a single divisor makes every value
# of a column plausible, the column is corrupted as a unit, usually because a
# decimal separator was lost on export. The thresholds tell that apart from a
# few bad rows. Requiring that most of the column is already impossible stops a
# handful of typos from being read as a systematic scaling, which would wrongly
# implicate rows that are fine.
.EL_SCALE_FACTORS       <- c(10, 100, 1000)
.EL_SCALE_MIN_ROWS      <- 5      # too few values to call a pattern
.EL_SCALE_MIN_BAD_FRAC  <- 0.5    # at least half must be impossible as submitted
.EL_SCALE_MIN_GOOD_FRAC <- 0.95   # ... and the divisor must fix essentially all

.EL_CSV_CANDIDATES <- c(
  file.path("assets",        "country_elevation.csv")
)

.validate_elevation_env <- new.env(parent = emptyenv())


# =============================================================================
# LOOKUP
# =============================================================================

#' Load the country elevation table (country_elevation.csv).
#'
#' A missing file is not an error: without the table validate_elevation()
#' returns no findings at all, not even from the whole-column check (pass 2),
#' which does still run for a country that is merely unlisted.
#'
#' @keywords internal
#' @noRd
.load_country_elevation <- function(path = NULL) {
  use_cache <- is.null(path)
  if (use_cache && !is.null(.validate_elevation_env$table)) {
    return(.validate_elevation_env$table)
  }
  empty <- data.frame(country_code = character(0), min_m = numeric(0),
                      max_m = numeric(0), stringsAsFactors = FALSE)
  if (is.null(path)) {
    path <- .mebr_find_asset("country_elevation.csv", .EL_CSV_CANDIDATES)
    if (is.na(path)) {
      .validate_elevation_env$table <- empty
      return(empty)
    }
  }
  # colClasses / na.strings both matter here: Namibia's ISO code is "NA", and
  # read.csv's defaults would turn that code into a missing value.
  csv <- utils::read.csv(path, stringsAsFactors = FALSE, fileEncoding = "UTF-8",
                         colClasses = "character", na.strings = character(0))
  required <- c("country_code", "min_m", "max_m")
  if (!all(required %in% names(csv))) {
    stop("[validate_elevation] CSV missing required columns: ",
         paste(setdiff(required, names(csv)), collapse = ", "))
  }
  csv$country_code <- toupper(trimws(csv$country_code))
  csv$min_m <- suppressWarnings(as.numeric(csv$min_m))
  csv$max_m <- suppressWarnings(as.numeric(csv$max_m))
  if (anyDuplicated(csv$country_code)) {
    stop("[validate_elevation] duplicate country code(s): ",
         paste(unique(csv$country_code[duplicated(csv$country_code)]),
               collapse = ", "))
  }
  bad <- is.na(csv$min_m) | is.na(csv$max_m) | csv$min_m > csv$max_m
  if (any(bad)) {
    stop("[validate_elevation] min_m/max_m must be numbers with min <= max; ",
         "bad rows: ", paste(csv$country_code[bad], collapse = ", "))
  }
  if (use_cache) .validate_elevation_env$table <- csv
  csv
}


#' Is a whole ELEVATION column scaled by a single power of ten?
#'
#' Pass 2, the only part of this module that looks at the column as a whole
#' rather than row by row. It catches a value that is unremarkable on its own:
#' 722 m is an ordinary elevation in Germany, and the only reason to doubt it is
#' that the 142 values beside it are impossible and one divisor fixes all 144 at
#' once.
#' It deliberately does not reason from the coordinates ("the coordinates needed
#' a decimal restore, so the elevation probably did too"): that would couple two
#' columns that are judged separately, and the evidence is already inside the
#' elevation column. It also keeps working when the coordinates are fine.
#'
#' @param el   numeric elevations (NA allowed).
#' @param lo,hi per-row plausibility window (same length as el).
#' @return list(factor, n_bad, frac_bad, frac_good_after) or NULL.
#' @keywords internal
#' @noRd
.el_detect_scale <- function(el, lo, hi) {
  keep <- !is.na(el) & !is.na(lo) & !is.na(hi)
  n <- sum(keep)
  if (n < .EL_SCALE_MIN_ROWS) return(NULL)
  e <- el[keep]; l <- lo[keep]; h <- hi[keep]

  bad <- e < l | e > h
  frac_bad <- mean(bad)
  if (frac_bad < .EL_SCALE_MIN_BAD_FRAC) return(NULL)

  # Smallest divisor that works, i.e. the least aggressive correction that fits.
  for (f in sort(.EL_SCALE_FACTORS)) {
    ok <- mean((e / f) >= l & (e / f) <= h)
    if (ok >= .EL_SCALE_MIN_GOOD_FRAC) {
      return(list(factor = f, n_bad = sum(bad), frac_bad = frac_bad,
                  frac_good_after = ok))
    }
  }
  NULL
}


#' The allowed windows of the distinct country codes `keys`, as a list named by
#' code (NULL for a country not in the table).
#' @keywords internal
#' @noRd
.el_windows <- function(keys, tbl = NULL) {
  u <- unique(keys)
  wins <- lapply(u, function(k) .el_window(k, tbl))
  names(wins) <- u
  wins
}

#' Works out the whole-column scale of `el` with .el_detect_scale. `keys` are
#' the country codes of the rows, upper case and trimmed. Each row uses the
#' window of its country, or the global window where its country is not listed.
#' validate_elevation() and the Your file tab's line for
#' ELEVATION_SCALE_SUSPECTED both call it, so both read the same scale.
#' @param wins The windows of the distinct keys (.el_windows), when already worked out.
#' @return list(factor, n_bad, frac_bad, frac_good_after) or NULL.
#' @keywords internal
#' @noRd
.el_scale_hit <- function(el, keys, tbl = NULL, wins = NULL) {
  if (is.null(wins)) wins <- .el_windows(keys, tbl)
  lo <- vapply(keys, function(k) {
    w <- wins[[k]]; if (is.null(w)) .EL_GLOBAL_WINDOW[1] else w[1] }, numeric(1))
  hi <- vapply(keys, function(k) {
    w <- wins[[k]]; if (is.null(w)) .EL_GLOBAL_WINDOW[2] else w[2] }, numeric(1))
  .el_detect_scale(el, lo, hi)
}

#' The allowed elevation window for one country code, margin included.
#' @return numeric(2) lower/upper, or NULL when the country is not in the table.
#' @keywords internal
#' @noRd
.el_window <- function(cc, tbl = NULL) {
  if (is.null(tbl)) tbl <- .load_country_elevation()
  if (!nrow(tbl)) return(NULL)
  if (length(cc) != 1L || is.na(cc) || !nzchar(trimws(cc))) return(NULL)
  i <- match(toupper(trimws(cc)), tbl$country_code)
  if (is.na(i)) return(NULL)
  hi <- tbl$max_m[i] + max(.EL_MARGIN_ABS_M, .EL_MARGIN_FRAC * abs(tbl$max_m[i]))
  lo <- tbl$min_m[i] - .EL_MARGIN_LOW_M
  c(lo, hi)
}


# =============================================================================
# PUBLIC API
# =============================================================================

#' Flag elevations that are impossible for the declared country.
#'
#' @param metadata_df METADATA data.frame.
#' @param identifier  Dataset id (accepted for symmetry; unused).
#' @return list(flags, per_row), the shape merge_sh_into_sl expects.
#' @noRd
validate_elevation <- function(metadata_df, identifier = NULL) {
  empty <- list(
    flags = data.frame(severity = character(0), flag = character(0),
                       column = character(0), description = character(0),
                       suggestion = character(0), stringsAsFactors = FALSE),
    per_row = data.frame(sheet = character(0), row = integer(0),
                         column = character(0), flag_code = character(0),
                         severity = character(0), detail = character(0),
                         rdi = character(0), stringsAsFactors = FALSE))

  if (is.null(metadata_df) || !is.data.frame(metadata_df) ||
      nrow(metadata_df) == 0L) return(empty)

  el_idx <- find_col(metadata_df, .EL_VALUE_COL)
  cc_idx <- find_col(metadata_df, .EL_COUNTRY_COL)
  if (is.na(el_idx) || is.na(cc_idx)) return(empty)

  el <- suppressWarnings(as.numeric(as.character(metadata_df[[el_idx]])))
  cc <- as.character(metadata_df[[cc_idx]])
  rdi_idx <- find_col(metadata_df, .EL_RDI_COL)
  rdis <- if (is.na(rdi_idx)) rep(NA_character_, length(el))
          else as.character(metadata_df[[rdi_idx]])

  tbl <- .load_country_elevation()
  if (!nrow(tbl)) return(empty)

  # Resolve the window once per distinct country code, not once per row.
  keys <- toupper(trimws(ifelse(is.na(cc), "", cc)))
  wins <- .el_windows(keys, tbl)

  hit <- rep(FALSE, length(el))
  side <- rep(NA_character_, length(el))
  for (i in seq_along(el)) {
    if (is.na(el[i])) next
    w <- wins[[keys[i]]]
    if (is.null(w)) next
    if (el[i] > w[2]) { hit[i] <- TRUE; side[i] <- "above" }
    else if (el[i] < w[1]) { hit[i] <- TRUE; side[i] <- "below" }
  }
  idx <- which(hit)

  # ---- Pass 2: is the whole column scaled? --------------------------------
  # Runs whatever pass 1 found, including when it found nothing, and uses the
  # global window where the country is unlisted so it still works there.
  scale_hit <- .el_scale_hit(el, keys, tbl, wins)

  # The rows that only pass 2 flags: every row with an elevation that pass 1 did
  # not flag, rows of a country not in the table included. Pass 2 flags them
  # because the rest of the column shows the divisor; most of them are plausible
  # on their own.
  scale_idx <- integer(0)
  if (!is.null(scale_hit)) scale_idx <- setdiff(which(!is.na(el)), idx)

  if (!length(idx) && !length(scale_idx)) return(empty)

  if (!length(idx)) {
    per_row <- empty$per_row
  } else {
  per_row <- data.frame(
    sheet     = "METADATA",
    row       = as.integer(idx),
    column    = .EL_VALUE_COL,
    flag_code = "ELEVATION_IMPLAUSIBLE_FOR_COUNTRY",
    severity  = "MAJOR",
    detail    = vapply(idx, function(i) {
      j <- match(keys[i], tbl$country_code)
      sprintf(paste0("ELEVATION %s m is %s anything in %s, whose land runs from ",
                     "%s m to %s m (%s to %s)."),
              format(el[i]), if (identical(side[i], "above")) "above" else "below",
              keys[i], format(tbl$min_m[j]), format(tbl$max_m[j]),
              tbl$lowest_point[j] %||% "its lowest point",
              tbl$highest_point[j] %||% "its highest point")
    }, character(1)),
    rdi       = rdis[idx],
    stringsAsFactors = FALSE)
  }

  flags <- if (length(idx)) .el_summary_flag(el, keys, side, idx, rdis, tbl)
           else empty$flags

  # Pass 2 adds to pass 1; it never replaces or suppresses it.
  if (!is.null(scale_hit)) {
    flags <- rbind(flags, .el_scale_flag(el, scale_hit, rdis))
    if (length(scale_idx)) {
      per_row <- rbind(per_row, data.frame(
        sheet     = "METADATA",
        row       = as.integer(scale_idx),
        column    = .EL_VALUE_COL,
        flag_code = "ELEVATION_SCALE_SUSPECTED",
        severity  = "MAJOR",
        detail    = sprintf(paste0("ELEVATION %s m is possible on its own, but ",
                                   "%.0f%% of this column is not, and dividing ",
                                   "every value by %g makes the whole column ",
                                   "sensible. This row is very likely scaled ",
                                   "the same way (%s m)."),
                            format(el[scale_idx]), 100 * scale_hit$frac_bad,
                            scale_hit$factor,
                            format(round(el[scale_idx] / scale_hit$factor, 2))),
        rdi       = rdis[scale_idx],
        stringsAsFactors = FALSE))
    }
  }

  list(flags = flags, per_row = per_row)
}


#' Batch wrapper, shaped like validate_sensor_length_batch.
#' @noRd
validate_elevation_batch <- function(norm_data) {
  if (is.null(norm_data) || length(norm_data) == 0L) return(list(results = list()))
  results <- setNames(vector("list", length(norm_data)), names(norm_data))
  for (id in names(norm_data)) {
    sheets <- norm_data[[id]]
    res <- NULL
    if (!is.null(sheets) && length(sheets)) {
      nms <- names(sheets)
      mi <- which(grepl("^metadata$", nms, ignore.case = TRUE))
      if (length(mi)) {
        res <- tryCatch(validate_elevation(sheets[[nms[mi[1]]]], identifier = id),
                        error = function(e) {
                          .note_check_error("validate_elevation", id, e)
                          warning(sprintf("validate_elevation [%s]: %s (skipped)",
                                          id, conditionMessage(e)))
                          NULL
                        })
        if (!is.null(res) && nrow(res$per_row)) res$per_row$sheet <- nms[mi[1]]
      }
    }
    results[[id]] <- res %||% validate_elevation(NULL)
  }
  list(results = results)
}


# =============================================================================
# FLAG BUILDER
# =============================================================================

#' @keywords internal
#' @noRd
.el_summary_flag <- function(el, keys, side, idx, rdis, tbl) {
  ccs <- unique(keys[idx])
  parts <- vapply(ccs, function(k) {
    sel <- idx[keys[idx] == k]
    j <- match(k, tbl$country_code)
    vals <- sort(unique(el[sel]), decreasing = TRUE)
    sprintf("%d row%s in %s (allowed %s to %s m; found %s)",
            length(sel), if (length(sel) == 1L) "" else "s", k,
            format(tbl$min_m[j]), format(tbl$max_m[j]),
            paste(formatC(utils::head(vals, 5), format = "g"), collapse = ", "))
  }, character(1))

  sample_str <- if (exists(".format_rdi_sample", mode = "function"))
    .format_rdi_sample(rdis[idx], n_rows = length(idx)) else ""

  desc <- sprintf(paste0("ELEVATION is outside what the declared country can ",
                         "reach: %s. The value is a plausible elevation in ",
                         "general, which is why the ordinary range check does ",
                         "not catch it, but not in this country. %s"),
                  paste(parts, collapse = "; "), sample_str)

  sugg <- paste(
    "Check ELEVATION and COUNTRY_CODE together, since either could be the",
    "one that is wrong. A whole column that is out by a factor of ten or a",
    "hundred usually means a decimal separator was lost. A single odd row is",
    "more often a typo, or a site that belongs to a different country than",
    "the one on the row.")

  make_flag(severity = "MAJOR", flag = "ELEVATION_IMPLAUSIBLE_FOR_COUNTRY",
            column = .EL_VALUE_COL, description = desc, suggestion = sugg)
}


#' @keywords internal
#' @noRd
.el_scale_flag <- function(el, hit, rdis) {
  ok <- !is.na(el)
  desc <- sprintf(paste0("The whole ELEVATION column looks scaled. %.0f%% of ",
                         "its values are impossible where they claim to be, and ",
                         "dividing every value by %g makes %.0f%% of them ",
                         "sensible (for example %s becomes %s). That pattern is ",
                         "a decimal separator lost on export rather than a set ",
                         "of separate mistakes, which means rows that look ",
                         "reasonable on their own are affected too."),
                  100 * hit$frac_bad, hit$factor, 100 * hit$frac_good_after,
                  format(max(el[ok])),
                  format(round(max(el[ok]) / hit$factor, 2)))

  sugg <- paste(
    "Check how ELEVATION was exported. A comma decimal separator dropped on",
    "the way out of a spreadsheet multiplies every value by a power of ten.",
    "If that is what happened, correct the column in your file and upload it",
    "again; the whole column needs correcting, not only the rows flagged",
    "individually. If the",
    # The last sentence does not tell the submitter to "say so when you submit
    # and we will record them unchanged", because there is no place to say so.
    "values really are as intended, nothing needs to change, and this finding",
    "does not block your submission.")

  make_flag(severity = "MAJOR", flag = "ELEVATION_SCALE_SUSPECTED",
            column = .EL_VALUE_COL, description = desc, suggestion = sugg)
}
