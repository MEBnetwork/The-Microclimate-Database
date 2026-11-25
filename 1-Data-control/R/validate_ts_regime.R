# =============================================================================
# validate_ts_regime.R
#
# Detects sustained step changes in the daily amplitude of a temperature
# sensor's timeseries (the highest minus the lowest measurement of a day). In
# this file such a step change is called a regime shift. It often means that the
# sensor was physically moved, e.g., a buried soil sensor dug up by wildlife, a
# logger knocked over by livestock, or an undocumented remount during the
# deployment. An example is a buried sensor at -15 cm with daily swings of about
# 5 °C for half a year, followed by swings of 30 °C or more and peaks of +50 °C.
# A buried sensor cannot physically show that.
#
# For each raw data identifier (RDI) that the Metadata sheet lists as
# TEMPERATURE, each of its value columns is checked. A column that the Metadata
# sheet says is another measurement is skipped. The daily amplitude is smoothed
# with a centered 7-day median, so that a single extreme day (e.g., one storm)
# does not trigger a shift.
#
# For each candidate day, the median smoothed amplitude of the days before it is
# compared with that of the days from it onwards. The ratio between the two, in
# either direction, must reach the threshold, and the larger of the two
# amplitudes must reach the minimum amplitude. The window sizes, the threshold
# and the minimum are the .REGIME_* settings below. Shifts are then picked
# largest ratio first, skipping any too close to one already picked, up to a
# maximum per sensor (.regime_detect_shifts).
#
# A series with fewer days of data than the two windows together is skipped
# without a message, because it is too short for a defensible call.
#
# A day is the YEAR, MONTH and DAY of a measurement as submitted. TIME is not
# used to assign it, and time zones are not converted. When the dates are in
# local time (the usual case), each day runs from local midnight to local
# midnight, which is what a daily amplitude needs. A constant offset between UTC
# and local time shifts every day's amplitude alike, so it cannot create a
# regime shift, because the windows before and after are measured the same way.
# Only a time zone change during the series (e.g., daylight saving time, or a
# relocation) could perturb a few days, well below the ratio threshold.
#
# The severity is always Major. A regime shift is informational: recalibration,
# a deliberate redeployment or an instrument upgrade can cause one too, so the
# reviewer should always look at it and never reject the file automatically.
#
# This check runs in the validation phase (step 8b in phases.R), after the
# temperature and value range checks. Its flags are added to the same
# ts_validate_results entry as the temperature flags.
#
# The returned `shifts` table is passed on to .render_flagged_ts_plot()
# (review_workbook.R), which draws a magenta vertical line at each shift date,
# so that the reviewer sees the regime shifts next to the other flag markers on
# the plot.
# =============================================================================


# =============================================================================
# CONFIGURATION
# =============================================================================

# Days of data needed before a candidate shift to establish a stable baseline.
# Two weeks is enough to describe the variation of the daily amplitude at any
# sub-daily logging interval, without false alarms on noisy first days.
.REGIME_BASELINE_MIN_DAYS <- 14L

# Days of data from a candidate shift onwards that are needed to confirm that
# the change lasts. This catches sustained relocations and rejects single-day
# spikes and weather events.
.REGIME_POST_MIN_DAYS <- 30L

# Width in days of the smoothing window: a 7-day centered median. It suppresses
# single-day weather extremes that would otherwise trigger false shifts.
.REGIME_SMOOTH_WINDOW_DAYS <- 7L

# The smallest ratio between the smoothed daily amplitudes before and after a
# candidate day that counts as a shift. It works in either direction: max(after
# / before, before / after) must be at least this value.
#
# - An increase in amplitude suggests the sensor was exposed, dug up or knocked
#   over (more interaction with the environment).
# - A decrease suggests the sensor failed, got stuck at a fixed value or was
#   buried deeper (less interaction). E.g., a failure that cuts the daily
#   swings from about 30 °C to about 1 °C gives a ratio of about 30.
#
# A ratio of 5 is low enough to catch a relocation, e.g., a dug-up sensor with a
# ratio of about 6. It is high enough to ignore the seasonal change from winter
# to summer, which grows the amplitude by about 2 to 3 times over weeks and is
# smoothed further by the 7-day median. The largest ratio is picked first
# (.regime_detect_shifts), so a failure with a ratio of about 30 takes
# precedence over a seasonal change within 30 days of it.
.REGIME_RATIO_THRESHOLD <- 5

# The smallest amplitude (in °C) that the larger of the two smoothed amplitudes,
# before and after a candidate day, must reach for a shift to count. This
# prevents noise around 0 from producing large ratios on sensors whose daily
# cycle is flat on purpose (e.g., deep soil sensors). 0.5 °C is below any real
# daily cycle.
.REGIME_BASELINE_MIN_AMP_C <- 0.5

# The most regime shifts reported for one sensor. They are picked largest ratio
# first, and each must be at least .REGIME_SHIFT_EXCLUSION_DAYS days from every
# shift already picked. The cap keeps the list of shifts in the finding, and the
# lines on the plot, bounded on noisy datasets. A sensor with 10 quasi-shifts a
# year is better described as 'this sensor is broken' than by 10 separate dates.
.REGIME_MAX_SHIFTS_PER_SENSOR <- 6L

# The minimum number of days between two reported shifts. Without it, the
# consecutive days around one step change would each be reported as a shift.
# Comparing the windows before and after a day gives elevated ratios for about
# baseline_min_days days around any real shift, so the exclusion zone must be at
# least that wide to merge them.
.REGIME_SHIFT_EXCLUSION_DAYS <- 30L

# Empty flags and shifts tables, with the same columns as filled ones. They are
# returned when nothing is found, and flags are added to the empty one.
.REGIME_EMPTY_FLAGS <- data.frame(
  severity    = character(0),
  flag        = character(0),
  column      = character(0),
  description = character(0),
  suggestion  = character(0),
  stringsAsFactors = FALSE
)

.REGIME_EMPTY_SHIFTS <- data.frame(
  rdi        = character(0),
  sensor_col = character(0),
  shift_date = as.Date(character(0)),
  baseline_amp_c = numeric(0),
  post_amp_c     = numeric(0),
  ratio          = numeric(0),
  stringsAsFactors = FALSE
)


# =============================================================================
# HELPERS
# =============================================================================

#' Daily amplitude (maximum minus minimum) of one sensor's measurements. Returns
#' a data.frame with the columns `date` and `amp_c`, sorted by date, with one
#' row per calendar day that has at least one measurement that is not NA.
#' @keywords internal
#' @noRd
.regime_daily_amplitude <- function(dates, values) {
  ok <- !is.na(dates) & !is.na(values)
  if (!any(ok)) return(data.frame(date = as.Date(character(0)),
                                    amp_c = numeric(0),
                                    stringsAsFactors = FALSE))
  d <- dates[ok]
  v <- values[ok]
  by_day <- split(v, d)
  amp <- vapply(by_day,
                 function(vv) {
                   r <- range(vv, na.rm = TRUE, finite = TRUE)
                   if (any(!is.finite(r))) NA_real_ else r[2] - r[1]
                 },
                 numeric(1))
  out <- data.frame(date = as.Date(names(by_day)),
                     amp_c = unname(amp),
                     stringsAsFactors = FALSE)
  out[order(out$date), , drop = FALSE]
}


#' Daily maximum and minimum per (rdi, day) for every value column at once: the
#' vectorised data.table core of the daily-amplitude path. Returns a keyed
#' data.table with the columns rdi, daykey, mx1..mxk and mn1..mnk. Here mx<j>
#' and mn<j> are the daily maximum and minimum of value_cols[j] over the rows in
#' `keep`, and the daily amplitude is mx<j> - mn<j>. The generic names mx and mn
#' cannot collide with a sensor column. test-reading-regressions.R checks the columns
#' of the result with no value column and with one.
#' @keywords internal
#' @noRd
.regime_daily_amplitude_dt <- function(rdi_vec, daykey, df, value_cols, keep) {
  vk <- length(value_cols)
  # A sheet with no value column (every one was empty and left out when the file
  # was loaded) has no amplitude to take, so the table has only its two key
  # columns. Otherwise, paste0("mx", seq_len(0)) gives "mx", not nothing, so the
  # names below would be four for a table of two and the check would stop with
  # "Can't assign 4 names".
  if (vk == 0L) {
    empty <- data.table::data.table(rdi = character(0), daykey = integer(0))
    data.table::setkey(empty, rdi, daykey)
    return(empty)
  }
  dt <- data.table::data.table(rdi = rdi_vec[keep], daykey = daykey[keep])
  for (vc in value_cols) {
    data.table::set(dt, j = vc,
                    value = suppressWarnings(as.numeric(df[[vc]][keep])))
  }
  # The daily maximum and minimum are taken in one grouped pass. A day with only
  # NA gives a maximum of -Inf and a minimum of Inf, so its amplitude is not
  # finite. The caller drops such days, which matches the per-sensor
  # .regime_daily_amplitude(): only days with at least one non-NA measurement
  # are used.
  daily <- suppressWarnings(dt[, c(lapply(.SD, max, na.rm = TRUE),
                                   lapply(.SD, min, na.rm = TRUE)),
                               by = list(rdi, daykey), .SDcols = value_cols])
  data.table::setnames(daily, c("rdi", "daykey",
    paste0("mx", seq_len(vk)), paste0("mn", seq_len(vk))))
  data.table::setkey(daily, rdi, daykey)
  daily
}


#' Centered rolling median over a fixed window. The result is as long as the
#' input, with NA at the edges where the window is incomplete. This is
#' deliberately conservative: a shift near the early edge of a series can be
#' missed, but one is never made up from a partial window.
#' @keywords internal
#' @noRd
.regime_rolling_median <- function(x, window) {
  n <- length(x)
  if (n == 0L || window < 1L) return(rep(NA_real_, n))
  half <- (window - 1L) %/% 2L
  out <- rep(NA_real_, n)
  for (i in seq_len(n)) {
    lo <- i - half
    hi <- i + half
    if (lo < 1L || hi > n) next
    out[i] <- stats::median(x[lo:hi], na.rm = TRUE)
  }
  out
}


#' Detect all sustained amplitude shifts in a daily amplitude series. Returns
#' NULL when no shift reaches the ratio threshold, or a data.frame with one row
#' per detected shift (columns `idx`, `shift_date`, `baseline_amp`, `post_amp`
#' and `ratio`), sorted earliest first. `idx` is the row of `daily_df` that
#' holds the candidate day.
#'
#' At each candidate day `i`, the median smoothed amplitude of the
#' `baseline_min_days` days before it is compared with that of the
#' `post_min_days` days from it onwards, as the ratio max(after / before, before
#' / after). Comparing two local windows, rather than a baseline accumulated
#' from day 1, prevents a real shift in the middle of the dataset from
#' contaminating the baseline and masking itself. The ratio works in both
#' directions, so an increase in amplitude (a sensor exposed) and a decrease (a
#' sensor failed or stuck) count as the same kind of change.
#'
#' The shifts are then picked greedily: repeatedly, the largest remaining ratio
#' that is at least `exclusion_days` away from every shift already picked, until
#' no candidate above the threshold remains or `max_shifts` are picked. The
#' exclusion zone merges the cluster of high ratios that the comparison produces
#' around any real shift.
#'
#' The minimum amplitude `baseline_min_amp` applies to the larger of `before`
#' and `after`, to make sure there is a signal to compare with. If `after` drops
#' to nearly zero (a failed sensor), that is the signal to catch.
#' @keywords internal
#' @noRd
.regime_detect_shifts <- function(daily_df,
                                    baseline_min_days = .REGIME_BASELINE_MIN_DAYS,
                                    post_min_days     = .REGIME_POST_MIN_DAYS,
                                    smooth_window     = .REGIME_SMOOTH_WINDOW_DAYS,
                                    ratio_threshold   = .REGIME_RATIO_THRESHOLD,
                                    baseline_min_amp  = .REGIME_BASELINE_MIN_AMP_C,
                                    exclusion_days    = .REGIME_SHIFT_EXCLUSION_DAYS,
                                    max_shifts        = .REGIME_MAX_SHIFTS_PER_SENSOR) {
  n <- nrow(daily_df)
  if (n < (baseline_min_days + post_min_days)) return(NULL)

  smoothed <- .regime_rolling_median(daily_df$amp_c, smooth_window)
  if (all(is.na(smoothed))) return(NULL)

  # 1. Score every candidate day.
  candidates <- list()
  eps <- 0.05  # avoid 0/0 for genuinely-zero windows
  for (i in seq.int(baseline_min_days + 1L, n - post_min_days)) {
    bw_start <- i - baseline_min_days
    before <- stats::median(smoothed[bw_start:(i - 1L)], na.rm = TRUE)
    after  <- stats::median(smoothed[i:(i + post_min_days - 1L)],
                              na.rm = TRUE)
    if (is.na(before) || is.na(after)) next
    if (max(before, after) < baseline_min_amp) next
    r <- max(after / max(before, eps), before / max(after, eps))
    if (r < ratio_threshold) next
    candidates[[length(candidates) + 1L]] <- data.frame(
      idx          = i,
      shift_date   = daily_df$date[i],
      baseline_amp = before,
      post_amp     = after,
      ratio        = r,
      stringsAsFactors = FALSE
    )
  }
  if (length(candidates) == 0L) return(NULL)
  cand <- do.call(rbind, candidates)

  # 2. Greedy selection: largest ratio first, exclude neighbours.
  cand <- cand[order(cand$ratio, decreasing = TRUE), , drop = FALSE]
  selected_idx <- integer(0)
  for (k in seq_len(nrow(cand))) {
    this_idx <- cand$idx[k]
    if (length(selected_idx) > 0L &&
        any(abs(this_idx - selected_idx) < exclusion_days)) next
    selected_idx <- c(selected_idx, this_idx)
    if (length(selected_idx) >= max_shifts) break
  }
  out <- cand[cand$idx %in% selected_idx, , drop = FALSE]
  out <- out[order(out$idx), , drop = FALSE]
  rownames(out) <- NULL
  out
}


# =============================================================================
# PUBLIC API
# =============================================================================

#' Scan a single dataset for amplitude regime shifts in temperature sensors.
#'
#' @param sheets        Named list of the dataset's sheets (one entry of
#'                      norm$data).
#' @param metadata_df   The dataset's Metadata sheet, used to keep only the
#'                      RDIs whose measurement type is TEMPERATURE, as
#'                      validate_temperature does.
#' @param identifier    The dataset id. It is not used.
#' @return list(flags = data.frame of make_flag() rows, one row per
#'              sensor with a detected shift,
#'         shifts = data.frame of (rdi, sensor_col, shift_date,
#'              baseline_amp_c, post_amp_c, ratio), one row per
#'              detected shift, used to draw the shift lines on the plots).
#' @noRd
validate_ts_regime <- function(sheets, metadata_df, identifier = "unknown") {
  empty_result <- function() {
    list(flags = .REGIME_EMPTY_FLAGS, shifts = .REGIME_EMPTY_SHIFTS)
  }
  if (is.null(sheets) || length(sheets) == 0L) return(empty_result())

  ts_sheet_names <- if (exists("find_ts_sheets", mode = "function")) {
    find_ts_sheets(sheets)
  } else character(0)
  if (length(ts_sheet_names) == 0L) return(empty_result())

  # Filter to temperature RDIs only (mirrors validate_temperature scope).
  temp_info <- if (exists(".temp_find_rdis", mode = "function")) {
    .temp_find_rdis(metadata_df)
  } else list(rdis = character(0))
  temp_rdis <- temp_info$rdis
  if (length(temp_rdis) == 0L) return(empty_result())

  # Per-(RDI, sensor_col) measurement lookup so we don't analyse non-
  # temperature columns on a wide-format TS sheet.
  measurement_lookup <- if (exists(".temp_sensor_measurement_lookup",
                                    mode = "function")) {
    .temp_sensor_measurement_lookup(metadata_df)
  } else function(rdi, sensor_col) NA_character_

  flags <- .REGIME_EMPTY_FLAGS
  shifts <- list()

  for (sname in ts_sheet_names) {
    df <- sheets[[sname]]
    if (is.null(df) || ncol(df) == 0L || nrow(df) == 0L) next

    # RDI column locator (same contract as validate_temperature).
    rdi_col_idx <- if (exists(".temp_find_rdi_col", mode = "function")) {
      .temp_find_rdi_col(df)
    } else NA_integer_
    if (is.na(rdi_col_idx)) next

    # Find the YEAR, MONTH and DAY columns by reusing an existing helper.
    cols <- if (exists(".resolve_ts_columns", mode = "function")) {
      .resolve_ts_columns(df)
    } else list(year = NA, month = NA, day = NA, time = NA)
    if (any(is.na(unlist(cols[c("year", "month", "day")])))) next

    yr <- suppressWarnings(as.integer(df[[cols$year]]))
    mo <- suppressWarnings(as.integer(df[[cols$month]]))
    dy <- suppressWarnings(as.integer(df[[cols$day]]))
    ymd_ok <- !is.na(yr) & !is.na(mo) & !is.na(dy)
    if (!any(ymd_ok)) next

    rdi_vec <- as.character(df[[rdi_col_idx]])

    value_cols <- if (exists(".temp_value_cols", mode = "function")) {
      .temp_value_cols(df)
    } else setdiff(names(df),
                    c(names(df)[rdi_col_idx],
                      cols$year, cols$month, cols$day, cols$time))

    # --- VECTORISED daily amplitude ------------------------------------------
    # One integer day key (YEAR * 10000 + MONTH * 100 + DAY) and one data.table
    # group-by on RDI and day give the daily maximum and minimum of every sensor
    # in a single pass. The day keys are turned into dates only in the small
    # daily table of each sensor. This avoids building a Date for every row and
    # scanning the whole timeseries again for every (RDI, value column) pair,
    # which would dominate the validation time of a very large dataset (681 s of
    # 836 s for 41.7 million rows). The daily amplitudes are the same as those
    # of .regime_daily_amplitude(), so the detector (.regime_detect_shifts) and
    # every flag it produces are unchanged.
    keep <- ymd_ok & (rdi_vec %in% temp_rdis)
    if (!any(keep)) next
    vk <- length(value_cols)
    if (vk == 0L) next   # no measurements on this sheet, so no amplitude to follow
    daykey <- yr * 10000L + mo * 100L + dy
    daily <- .regime_daily_amplitude_dt(rdi_vec, daykey, df, value_cols, keep)

    for (this_rdi in temp_rdis) {
      # Pick this identifier's rows from the small daily table. The loop
      # variable is `this_rdi`, not `rdi`, because `rdi` is the column name:
      # with a keyed `daily[.(rdi)]`, data.table would read `rdi` as the column
      # and join the table with itself, a cartesian blow-up. Comparing with `==`
      # on the keyed column still uses the index.
      sub <- daily[rdi == this_rdi]
      if (!nrow(sub)) next
      for (j in seq_len(vk)) {
        vc <- value_cols[j]
        # Skip a value column that the Metadata sheet says is not a temperature;
        # a column it does not describe is kept.
        sensor_mc <- measurement_lookup(this_rdi, vc)
        if (!is.na(sensor_mc) && sensor_mc != "TEMPERATURE") next

        # The daily amplitude is the maximum minus the minimum of the finite
        # measurements. Days without a finite measurement (where the difference
        # is not finite) are dropped.
        amp  <- sub[[paste0("mx", j)]] - sub[[paste0("mn", j)]]
        good <- is.finite(amp)
        if (!any(good)) next
        daily_df <- data.frame(
          date  = as.Date(as.character(sub$daykey[good]), format = "%Y%m%d"),
          amp_c = amp[good], stringsAsFactors = FALSE)
        daily_df <- daily_df[order(daily_df$date), , drop = FALSE]
        sensor_shifts <- .regime_detect_shifts(daily_df)
        if (is.null(sensor_shifts) || nrow(sensor_shifts) == 0L) next

        # Add every detected shift to the shifts table for all sensors. Each row
        # drives one magenta line on the B5a plot.
        for (k in seq_len(nrow(sensor_shifts))) {
          shifts[[length(shifts) + 1L]] <- data.frame(
            rdi             = this_rdi,
            sensor_col      = vc,
            shift_date      = sensor_shifts$shift_date[k],
            baseline_amp_c  = sensor_shifts$baseline_amp[k],
            post_amp_c      = sensor_shifts$post_amp[k],
            ratio           = sensor_shifts$ratio[k],
            stringsAsFactors = FALSE
          )
        }

        # Each sensor (RDI and value column) gets one flag, whose description
        # lists every shift in date order, so the reviewer sees one row per
        # sensor instead of one per shift. Each date has a "~" in front because
        # it is picked from a comparison of the 14 days before it with the 30
        # days from it onwards, so the actual change happened around that date.
        n_shifts <- nrow(sensor_shifts)
        shift_lines <- vapply(seq_len(n_shifts), function(k) {
          dirn <- if (sensor_shifts$post_amp[k] >
                        sensor_shifts$baseline_amp[k]) "increase"
                  else "decrease"
          sprintf("~%s: daily max-min %s from ~%.1f to ~%.1f \u00b0C (%.1fx)",
                  format(sensor_shifts$shift_date[k], "%Y-%m-%d"),
                  dirn,
                  sensor_shifts$baseline_amp[k],
                  sensor_shifts$post_amp[k],
                  sensor_shifts$ratio[k])
        }, character(1))
        desc <- sprintf(paste0("%s / %s shows %d sustained amplitude ",
                                 "regime shift%s (dates are ~estimates ",
                                 "from windowed comparison): %s. Common ",
                                 "causes: sensor physically relocated, ",
                                 "dug up by wildlife, knocked over, snow-",
                                 "cover transition, calibration change, ",
                                 "or sensor failure (a stuck value)."),
                         this_rdi, vc, n_shifts,
                         if (n_shifts == 1L) "" else "s",
                         paste(shift_lines, collapse = "; "))
        sugg <- paste0("Inspect the timeseries plot for this sensor on ",
                        "the 'Timeseries findings' tab - magenta vertical ",
                        "lines mark each detected shift. Confirm against ",
                        "site logbooks (was the sensor moved, ",
                        "recalibrated, or replaced near those dates?) ",
                        "and against expected seasonal patterns (snow ",
                        "cover onset / melt naturally compresses or ",
                        "expands daily amplitude on near-surface and ",
                        "buried sensors). If documented or seasonal, no ",
                        "action needed; if unexplained, consider trimming ",
                        "affected periods from the dataset.")
        flags <- rbind(flags,
                       make_flag("MAJOR",
                                  "TS_REGIME_CHANGE_AMPLITUDE",
                                  vc,
                                  desc,
                                  sugg))
      }
    }
  }

  shifts_df <- if (length(shifts) > 0L) do.call(rbind, shifts)
               else .REGIME_EMPTY_SHIFTS
  list(flags = flags, shifts = shifts_df)
}


#' Run regime-change detection across every dataset in a list of datasets keyed
#' by identifier (norm$data; a normalised_data object itself is not unwrapped).
#' Returns list(results = list keyed by identifier).
#' @noRd
validate_ts_regime_batch <- function(norm_data, verbose = TRUE) {
  if (is.null(norm_data) || length(norm_data) == 0L) {
    return(list(results = list()))
  }
  results <- list()
  ids <- names(norm_data)
  n   <- length(ids)
  for (i in seq_along(ids)) {
    id <- ids[i]
    sheets <- norm_data[[id]]
    if (is.null(sheets)) {
      results[[id]] <- list(flags = .REGIME_EMPTY_FLAGS,
                             shifts = .REGIME_EMPTY_SHIFTS)
      if (verbose) message(sprintf("  [regime] %d/%d  %-30s SKIP",
                                     i, n, id))
      next
    }
    meta_name <- {
      cano <- toupper(gsub("[^A-Za-z0-9]+", "_", names(sheets)))
      hit <- which(cano == "METADATA")
      if (length(hit)) names(sheets)[hit[1]] else NA_character_
    }
    meta_df <- if (!is.na(meta_name)) sheets[[meta_name]] else NULL
    res <- tryCatch(validate_ts_regime(sheets, meta_df, id),
                    error = function(e) {
                      .note_check_error("validate_ts_regime", id, e)
                      warning(sprintf("[regime] %s: %s", id,
                                      conditionMessage(e)))
                      list(flags = .REGIME_EMPTY_FLAGS,
                           shifts = .REGIME_EMPTY_SHIFTS)
                    })
    results[[id]] <- res
    if (verbose) {
      n_flags <- if (is.null(res$flags)) 0L else nrow(res$flags)
      tag <- if (n_flags == 0L) "OK" else sprintf("%d shift(s)", n_flags)
      message(sprintf("  [regime] %d/%d  %-30s %s", i, n, id, tag))
    }
  }
  list(results = results)
}
