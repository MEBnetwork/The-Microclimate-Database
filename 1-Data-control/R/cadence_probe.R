# =============================================================================
# cadence_probe.R
#
# The cadence probe is a read-only pass over the raw timeseries structure. It
# runs in phase_clean (phases.R) before the byte-identical duplicate rows are
# collapsed (step 7d). It produces three findings about the time structure and
# a classification of the time problems of each sensor (identified by its raw
# data identifier, RDI). The TS_VALUE_CONFLICT step needs that classification,
# so that a broken TIME column is reported as a TIME problem and not counted as
# a value conflict.
#
# The findings (their severities are set by the constants below):
#   * TS_TIME_NOT_DISTINCT: a sensor logs more than one measurement per day,
#     but the rows cannot be put in order within the day because the time of
#     day is missing or always 00:00, or the row has no usable date
#     (.CAD_TIME_KINDS). It fires whether or not the repeated measurements
#     differ, because identical repeats cannot be put in order either. That is
#     why the probe must run before step 7d, which would collapse identical
#     repeats to one row per day and hide the problem.
#   * TS_INTERVAL_TOO_LONG: the typical (median) gap between a sensor's
#     consecutive distinct timestamps is longer than the 4 hours the SoilTemp
#     template gives as a maximum. The median is used, never a single large
#     gap, so that isolated legitimate gaps in a deployment do not trigger it.
#     A sensor with any time artifact (see below) is not judged.
#   * TS_SERIES_TOO_SHORT: the readable dates of a sensor span less than one
#     month.
#
# A row on a day with more than one measurement whose time cannot be put in
# order is called a time artifact in the code. Its reason is A1 (the time is
# always 00:00), A2 (the time is blank) or A3 (the date is unreadable). The
# classification per sensor is passed on, so the conflict step can subtract the
# time-artifact timestamps from its conflict count.
#
# Helpers from other files: find_ts_sheets and find_rdi_col
# (validate_crossref.R), .tsc_is_time_col (validate_timeseries.R), each with a
# fallback when it is not loaded, and make_flag (flags.R).
#
# Entry points:
#   cadence_probe_dataset(sheets, id) returns a list with flags,
#     unread_severity, rdi_stats, time_kinds and summary
#   cadence_probe_batch(norm) returns a named list, one entry per dataset
# =============================================================================

# data.table is imported via NAMESPACE (import(data.table)); no library() needed.

# ---- tunable policy ---------------------------------------------------------
# TS_TIME_NOT_DISTINCT uses two limits, as the conflict step does: a systematic
# problem blocks (Critical) and a localised one is advisory. The finding is
# Critical when the affected rows exceed either limit. The limits are separate
# constants from the conflict step's, so the two checks can be changed
# independently.
.CADENCE_DATASET_TOL <- 0.01   # >1% of a dataset's TS rows affected -> CRITICAL
.CADENCE_SENSOR_TOL  <- 0.05   # >5% of any one sensor's rows affected -> CRITICAL

# TS_INTERVAL_TOO_LONG is a note that does not block (Minor). The rule that the
# interval may not exceed 4 hours is applied leniently: rare sparse datasets
# (e.g., from Antarctica) are accepted, and the finding should not reject or
# discourage submitters. It is kept as an informational flag, so that a coarse
# interval stays visible internally, and it never affects the verdict. If the
# policy tightens, change the severity here to "MAJOR" or "CRITICAL"; it is a
# one-line change by design.
.CADENCE_INTERVAL_SEVERITY <- "MINOR"
.CADENCE_MAX_INTERVAL_SECS <- 4 * 3600   # 4 hours, the template's suggested maximum

# TS_SERIES_TOO_SHORT covers the template's other bound on a series: a
# timeseries needs to be at least one month long, here 30 days. It is judged per
# sensor, on the span from its first to its last readable date. Like
# TS_INTERVAL_TOO_LONG it is a note that does not block (Minor), because short
# series are still accepted. The severity can be changed here.
.CADENCE_MIN_SERIES_DAYS <- 30L
.CADENCE_SERIES_SEVERITY <- "MINOR"

# ---- small vectorised predicates --------------------------------------------
.cad_is_blank_time <- function(tm) is.na(tm) | tm %in% c("", "NA", "na")
.cad_is_midnight   <- function(tm) tm %in% c("00:00:00", "0:00:00", "00:00")

# A row's time cannot be put in order when it is blank, when its date is
# unreadable, or when it is a 00:00 placeholder on a sensor whose only distinct
# time is 00:00. The last case is rdi_ntd == 1, where rdi_ntd is the sensor's
# number of distinct times. A repeated timestamp on such a row is then a problem
# with the time, not a conflict between values. The probe (per row) and the
# conflict step, when it sets time artifacts aside (per conflicting timestamp),
# both call this function, so they always agree on which rows are affected.
.cad_time_unusable <- function(tm, date_na, rdi_ntd) {
  .cad_is_blank_time(tm) | date_na | (.cad_is_midnight(tm) & rdi_ntd == 1L)
}

# Turns a time string into the number of seconds since midnight, or NA when the
# time is blank or cannot be read (e.g., 24:00:00). The TIME step
# (canonicalise_time.R) has already rewritten the times as "HH:MM:SS" ("HH:MM"
# is read too). It works on the whole vector at once.
#
# The times of a series repeat a lot (e.g., a 15-minute series has 96 distinct
# time strings in millions of rows), so each distinct string is read once and
# the result is mapped back to every row with match(). This gives the same
# result as reading every row, but uses a fraction of the memory on a very large
# file (e.g., on 16.8M rows, reading every row took 3.1 GB of extra peak memory,
# and this way takes 0.5 GB).
.cad_time_secs <- function(tm) {
  u <- unique(tm)
  .cad_time_secs_raw(u)[match(tm, u)]
}

# The reading itself, on the strings it is given (all of them, or the distinct ones).
.cad_time_secs_raw <- function(tm) {
  out <- rep(NA_real_, length(tm))
  ok  <- !is.na(tm) & grepl("^[0-9]{1,2}:[0-9]{1,2}(:[0-9]{1,2})?$", tm)
  if (!any(ok)) return(out)
  parts <- tstrsplit(tm[ok], ":", fixed = TRUE, fill = "0")
  h <- suppressWarnings(as.integer(parts[[1]]))
  m <- suppressWarnings(as.integer(parts[[2]]))
  s <- if (length(parts) >= 3L) suppressWarnings(as.integer(parts[[3]])) else 0L
  secs <- h * 3600 + m * 60 + s
  secs[h > 23L | m > 59L | s > 59L] <- NA_real_   # reject impossible clock values
  out[ok] <- secs
  out
}

.cad_int <- function(x) suppressWarnings(as.integer(x))

# Day number, in days since 1970-01-01, for integer year, month and day columns;
# NA when they do not make a valid date. It is computed once for each distinct
# combination of year, month and day and then joined back to the rows, so a very
# large sheet, e.g., 40 million rows, never calls as.Date() and sprintf() per
# row.
.cad_daynum_lookup <- function(dt) {
  ud <- unique(dt[, .(y, m, d)])
  # Year 1899 is the Excel-epoch sentinel (1899-12-31), not a real date, so it
  # is treated as unreadable.
  ok <- !is.na(ud$y) & !is.na(ud$m) & !is.na(ud$d) &
        ud$y >= 1000 & ud$y <= 3000 & ud$y != 1899L & ud$m >= 1 & ud$m <= 12 &
        ud$d >= 1 & ud$d <= 31
  ud[, daynum := NA_real_]
  if (any(ok))
    ud[ok, daynum := as.numeric(as.Date(sprintf("%04d-%02d-%02d", y, m, d)))]
  ud
}

# ---- time and RDI column detection (reuses helpers from other files) -------
.cad_is_time_col <- function(nmu) {
  if (exists(".tsc_is_time_col", mode = "function")) return(.tsc_is_time_col(nmu))
  grepl("^TIME($|[^A-Z])", nmu) &
    !(nmu %in% c("TIMEZONE", "TIME_DIFFERENCE", "TIME_DIFF",
                 "TIMEDIFFERENCE", "TIMESTAMP"))
}

.cad_rdi_col <- function(df) {
  if (exists("find_rdi_col", mode = "function")) return(find_rdi_col(df))
  grep("raw[_. ]data[_. ]ident", names(df), ignore.case = TRUE, value = TRUE)[1]
}

# ---- per-sheet extraction: one long data.table of (rdi, y, m, d, tm) ---------
# The probe is about the time structure, not the measurements, so only the key
# columns are kept (raw data identifier, year, month, day and time). That is why
# it stays cheap on very large files. A sheet without a time column is skipped,
# because the cadence cannot be judged without a time of day. TS_TIME_MISSING
# already flags it.
#
# `unread` (optional) is the TIME step's note for this sheet (.time_read_note):
# the rows whose written time it could not read and emptied. These rows are
# marked in the `unread` column, so the probe can leave them out of "time of day
# missing". The note is only used when the sheet has the same number of rows as
# when the note was made; otherwise no row is marked and all rows count as
# before.
.cad_extract_sheet <- function(df, unread = NULL) {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0L) return(NULL)
  rci <- .cad_rdi_col(df)
  if (is.na(rci)) return(NULL)
  nmu <- toupper(names(df))
  ti <- which(.cad_is_time_col(nmu))[1]
  if (is.na(ti)) return(NULL)                      # no TIME column -> TS_TIME_MISSING's job
  yi <- which(nmu == "YEAR")[1]; mi <- which(nmu == "MONTH")[1]
  di <- which(nmu == "DAY")[1]

  rdi  <- as.character(df[[rci]])
  keep <- !is.na(rdi)
  if (!any(keep)) return(NULL)
  n <- sum(keep)
  was_unread <- rep(FALSE, nrow(df))
  if (is.list(unread) && identical(as.integer(unread$n_rows), nrow(df)))
    was_unread[unread$idx[unread$idx >= 1L & unread$idx <= nrow(df)]] <- TRUE
  data.table(
    rdi = rdi[keep],
    y   = if (!is.na(yi)) .cad_int(df[[yi]][keep]) else rep(NA_integer_, n),
    m   = if (!is.na(mi)) .cad_int(df[[mi]][keep]) else rep(NA_integer_, n),
    d   = if (!is.na(di)) .cad_int(df[[di]][keep]) else rep(NA_integer_, n),
    tm  = as.character(df[[ti]][keep]),
    unread = was_unread[keep]
  )
}

# ---- the probe: one dataset --------------------------------------------------
#' @return list(
#'   flags      = data.frame(make_flag rows) - TS_TIME_NOT_DISTINCT / TS_INTERVAL_TOO_LONG / TS_SERIES_TOO_SHORT,
#'   unread_severity = the severity TS_TIME_NOT_DISTINCT would give the rows the TIME step emptied as unreadable (.cad_unread_severity), or NA,
#'   rdi_stats  = data.table, one row per RDI: the per-RDI aggregate + A1/A2/A3 classification + is_time_artifact + n_artifact_rows (the set the conflict step subtracts), threaded downstream,
#'   time_kinds = data.table, one row per RDI and kind of un-orderable row (.cad_time_kinds), behind TS_TIME_NOT_DISTINCT's text and the app's list under it,
#'   summary    = one-row data.table for the batch manifest)
#' @noRd
cadence_probe_dataset <- function(sheets, id = "unknown", unreadable = NULL) {
  empty <- list(flags = if (exists(".TS_EMPTY_FLAGS")) .TS_EMPTY_FLAGS else
                        make_flag(character(0), character(0), character(0),
                                  character(0), character(0)),
                unread_severity = NA_character_,
                rdi_stats = data.table(), time_kinds = data.table(), summary = data.table(
                  identifier = id, n_artifact_rdis = 0L, n_artifact_rows = 0L,
                  n_interval_rdis = 0L))
  if (is.data.frame(sheets)) sheets <- list(Data = sheets)
  if (is.null(sheets) || !length(sheets)) return(empty)
  ts_names <- if (exists("find_ts_sheets", mode = "function")) find_ts_sheets(sheets)
              else names(sheets)
  if (!length(ts_names)) return(empty)

  parts <- lapply(ts_names, function(nm) .cad_extract_sheet(sheets[[nm]], unreadable[[nm]]))
  parts <- parts[!vapply(parts, is.null, logical(1))]
  if (!length(parts)) return(empty)
  dt <- rbindlist(parts, use.names = TRUE)
  if (!nrow(dt)) return(empty)

  # Day-number (for date-usability + interval), joined from the unique-date table.
  ud <- .cad_daynum_lookup(dt)
  dt[ud, daynum := i.daynum, on = c("y", "m", "d")]
  dt[, tsec := .cad_time_secs(tm)]
  dt[, blank_time := .cad_is_blank_time(tm)]
  dt[, midnight   := .cad_is_midnight(tm)]
  dt[, date_na    := is.na(daynum)]

  # The number of distinct times of each sensor (n_time_distinct) is joined back
  # to its rows, so that it can be decided per row whether a 00:00 time is
  # genuine. A 00:00 time is a time artifact only when it is the sensor's only
  # distinct time. A sensor that logs at both 00:00 and 12:00 has genuine
  # midnight measurements, so its 00:00 rows must not be counted as artifacts.
  # Blank times and unreadable dates can never be put in order, whatever other
  # times the sensor has.
  ntd <- dt[, .(rdi_ntd = uniqueN(tm)), by = rdi]
  dt[ntd, rdi_ntd := i.rdi_ntd, on = "rdi"]
  dt[, unusable_time := .cad_time_unusable(tm, date_na, rdi_ntd)]

  # A multi-reading day is a day on which a sensor (rdi) has more than one row.
  # An artifact row is a row on such a day whose own time cannot be put in
  # order. These are the rows the conflict step must not count as value
  # conflicts.
  dt[, day_n := .N, by = .(rdi, daynum)]
  dt[, on_multi_day := day_n > 1L]
  dt[, artifact_row := on_multi_day & unusable_time]
  # Rows that the TIME step emptied because the submitter wrote a time that
  # could not be read are reported by TS_TIME_UNPARSEABLE, not here as "time of
  # day missing". They stay artifact rows, so the conflict step still sets them
  # aside, but this finding does not count or list them. A row with no date is
  # still reported here as "No date", whatever its time says. The rows are
  # counted in n_unread_rows. The severity TS_TIME_NOT_DISTINCT would have given
  # them (`unread_severity`) is the lowest severity TS_TIME_UNPARSEABLE can
  # have, so the dataset's verdict is what it was before these rows were
  # reported separately.
  dt[, reported_row := artifact_row & !(unread & blank_time & !date_na)]
  # The reason for each artifact row, which drives the finding's wording: A3 if
  # the date is unreadable, otherwise A2 if the time is blank, otherwise A1 (a
  # constant 00:00 time).
  dt[, art_reason := fifelse(!artifact_row, NA_character_,
                     fifelse(date_na,    "A3_unparsed_date",
                     fifelse(blank_time, "A2_blank_time", "A1_constant_time")))]

  # ---- per-RDI aggregate (rdi_stats) -----------------------------------------
  # The entries are plain counts, sums, means and ranges per sensor; some wrap
  # an expression or suppressWarnings(), so data.table evaluates this step per
  # group without GForce. date_min and date_max feed the series-length check;
  # dom_reason is computed vectorised below.
  rs <- dt[, list(
    n_rows          = .N,
    n_days          = uniqueN(daynum),
    n_multi_days    = uniqueN(daynum[on_multi_day]),
    n_time_distinct = rdi_ntd[1],
    frac_time_0000  = mean(midnight),
    frac_time_na    = mean(blank_time),
    frac_date_na    = mean(date_na),
    n_artifact_rows = sum(artifact_row),
    n_reported_rows = sum(reported_row),
    n_unread_rows   = sum(artifact_row & !reported_row),
    date_min       = suppressWarnings(min(daynum, na.rm = TRUE)),
    date_max        = suppressWarnings(max(daynum, na.rm = TRUE))
  ), by = rdi]
  # The most common artifact reason of each RDI, computed vectorised: a grouped
  # .N plus the first row after ordering, all at C level. Calling
  # which.max(table()) inside `by = rdi` instead would run R code once per
  # group, a pattern that is slow on a file of 40 million rows.
  dom <- dt[artifact_row == TRUE, .N, by = .(rdi, art_reason)]
  setorder(dom, rdi, -N)
  dom <- dom[, .(dom_reason = art_reason[1L]), by = rdi]
  rs[, dom_reason := NA_character_]
  rs[dom, dom_reason := i.dom_reason, on = "rdi"]

  rs[, rows_per_day := n_rows / pmax(n_days, 1L)]
  rs[, is_time_artifact := n_artifact_rows > 0L]
  rs[, artifact_type := fifelse(is_time_artifact, dom_reason, NA_character_)]
  # The span from the first to the last readable date, both days included,
  # decides series_too_short. A sensor with no readable date (NA date_min) is
  # not judged here, and its dates are flagged by other findings.
  rs[, series_days := fifelse(is.finite(date_min) & is.finite(date_max),
                              date_max - date_min + 1, NA_real_)]
  rs[, series_too_short := !is.na(series_days) & series_days < .CADENCE_MIN_SERIES_DAYS]
  # The typical interval of each sensor decides interval_too_long. The conflict
  # step also reads it: it keeps a sensor with a time artifact or a too long
  # interval out of its NA-collapse step (.tcs_cadence_critical_rdis in
  # ts_conflict_step.R).
  .cad_add_interval_stats(rs, dt)

  base <- if (exists(".TS_EMPTY_FLAGS")) .TS_EMPTY_FLAGS else
          make_flag(character(0), character(0), character(0), character(0), character(0))[0, ]

  time_kinds <- .cad_time_kinds(dt, rs)
  f_tnd   <- .cad_flag_time_not_distinct(rs, time_kinds)
  f_int   <- .cad_flag_interval_too_long(rs)
  f_short <- .cad_flag_series_too_short(rs)
  n_interval_rdis <- sum(rs$interval_too_long, na.rm = TRUE)
  flags <- rbind(base, f_tnd, f_int, f_short)

  list(
    flags     = flags,
    # The severity TS_TIME_NOT_DISTINCT would have given the rows the TIME step emptied
    # because the written time could not be read (NA when there are none): the floor
    # TS_TIME_UNPARSEABLE takes for its own severity (validate_timeseries).
    unread_severity = .cad_unread_severity(rs),
    rdi_stats = rs,
    # TS_TIME_NOT_DISTINCT per sensor and kind, for the app's list under the
    # finding (.cad_time_kind_context).
    time_kinds = time_kinds,
    summary   = data.table(
      identifier      = id,
      n_artifact_rdis = sum(rs$is_time_artifact),
      n_artifact_rows = sum(rs$n_artifact_rows[rs$is_time_artifact]),
      n_interval_rdis = n_interval_rdis))
}

# ---- TS_TIME_NOT_DISTINCT rollup flag ---------------------------------------
# The three kinds of measurement that cannot be put in order: the time of day is
# missing, the sensor's only time is 00:00, or the row has no usable date. Each
# row of this table is one kind, in the order the finding lists them.
#
# `reason` is the key: the value cadence_probe_dataset() above stores in
# art_reason for each such timeseries row. `name` is the heading the finding
# puts the kind's sensors under and the start of its line of advice (e.g., "Time
# of day missing"). `line` is how the app's list under the finding names the
# kind (e.g., "time of day missing").
#
# Each timeseries row gets one kind only. The probe checks for no usable date
# first, then a blank time, then 00:00, so a row without a usable date counts as
# "No date" whatever its time says. A sensor with rows of two kinds is listed
# under both.
.CAD_TIME_KINDS <- data.frame(
  reason = c("A2_blank_time", "A1_constant_time", "A3_unparsed_date"),
  name   = c("Time of day missing", "Time of day always 00:00", "No date"),
  line   = c("time of day missing", "time of day always 00:00", "no date"),
  stringsAsFactors = FALSE)

# Returns one row per sensor and kind of row that cannot be put in order: the
# number of such measurements (n), the first and last day they fall on (NA for
# "No date"), and the example the advice quotes, the day with the most of them,
# the earliest if several tie (ex_day, ex_n).
#
# For "No date" it also holds what the rows contain instead of a date: nd_gap,
# which of Year, Month and Day are empty in most of them ("YMD" for all three,
# "" for none), with nd_n rows; when all three are filled but make no date
# (e.g., Month 13, Day 320), the most common such values (nd_y, nd_m, nd_d) with
# nd_vn rows.
#
# The rows are first counted per distinct year, month and day, so a very large
# file costs time per distinct date, not per row. Sensors come in the order of
# the file (rs), kinds in the order of the finding.
#' @noRd
.cad_time_kinds <- function(dt, rs) {
  a <- dt[reported_row == TRUE, .(n = .N), by = .(rdi, kind = art_reason, daynum)]
  if (!nrow(a)) return(data.table(rdi = character(0), kind = character(0), n = integer(0),
                                  first = numeric(0), last = numeric(0), ex_day = numeric(0),
                                  ex_n = integer(0), nd_gap = character(0), nd_n = integer(0),
                                  nd_y = integer(0), nd_m = integer(0), nd_d = integer(0),
                                  nd_vn = integer(0)))
  setorder(a, rdi, kind, -n, daynum)
  k <- a[, .(n = sum(n), first = min(daynum), last = max(daynum),
             ex_day = daynum[1L], ex_n = n[1L]), by = .(rdi, kind)]
  k[, `:=`(nd_gap = NA_character_, nd_n = NA_integer_, nd_y = NA_integer_,
           nd_m = NA_integer_, nd_d = NA_integer_, nd_vn = NA_integer_)]
  nd <- dt[reported_row == TRUE & art_reason == "A3_unparsed_date", .N, by = .(rdi, y, m, d)]
  if (nrow(nd)) {
    nd[, gap := paste0(fifelse(is.na(y), "Y", ""), fifelse(is.na(m), "M", ""),
                       fifelse(is.na(d), "D", ""))]
    g <- nd[, .(N = sum(N)), by = .(rdi, gap)]
    setorder(g, rdi, -N)
    g <- g[, .(nd_gap = gap[1L], nd_n = N[1L]), by = rdi]
    setorder(nd, rdi, -N)
    v <- nd[gap == "", .(nd_y = y[1L], nd_m = m[1L], nd_d = d[1L], nd_vn = N[1L]), by = rdi]
    g <- merge(g, v, by = "rdi", all.x = TRUE)
    g[, kind := "A3_unparsed_date"]
    k[g, `:=`(nd_gap = i.nd_gap, nd_n = i.nd_n, nd_y = i.nd_y, nd_m = i.nd_m,
              nd_d = i.nd_d, nd_vn = i.nd_vn), on = c("rdi", "kind")]
  }
  k[order(match(kind, .CAD_TIME_KINDS$reason), match(rdi, rs$rdi))]
}

# The example sentence for the "No date" advice. Normally it names a sensor
# whose rows have no Year, Month or Day at all, which is the most common case.
# Where the rows hold part of a date, the sentence names only the missing parts
# (e.g., "without a Day"); where all three are filled but make no date, it gives
# the values. The example is the first sensor that shows what most of the "No
# date" rows show. A sentence that gives the values carries the attribute
# "not_a_date", because the advice before it then asks to correct the date
# instead of adding it.
#' @noRd
.cad_no_date_example <- function(k) {
  if (!NROW(k) || !"nd_gap" %in% names(k) || all(is.na(k$nd_gap))) return(NULL)
  tot <- tapply(k$nd_n, k$nd_gap, sum)
  # Among equals, the case where all three are empty comes first.
  cand <- names(tot)[tot == max(tot)]
  gap <- if ("YMD" %in% cand) "YMD" else cand[1L]
  w <- which(k$nd_gap == gap)[1L]
  if (!nzchar(gap)) {
    if (is.na(k$nd_vn[w])) return(NULL)
    return(structure(
      sprintf("%s has %s with Year %d, Month %d and Day %d, which is not a date.",
              k$rdi[w], .cad_measurements(k$nd_vn[w]), k$nd_y[w], k$nd_m[w], k$nd_d[w]),
      not_a_date = TRUE))
  }
  parts <- c(Y = "Year", M = "Month", D = "Day")[strsplit(gap, "")[[1]]]
  what <- if (length(parts) == 1L) parts
          else paste(paste(parts[-length(parts)], collapse = ", "), "or", parts[length(parts)])
  sprintf("%s has %s without a %s.", k$rdi[w], .cad_measurements(k$nd_n[w]), what)
}

# "1 measurement", "1,234 measurements".
#' @noRd
.cad_measurements <- function(n)
  paste(format(n, big.mark = ",", scientific = FALSE, trim = TRUE),
        ifelse(n == 1, "measurement", "measurements"))

# A day number as "2019-06-01".
#' @noRd
.cad_day <- function(daynum) format(as.Date(daynum, origin = "1970-01-01"))

# The finding's "How to fix": one line per kind found, each with an example from
# the file. The example is the first sensor listed under that kind, on its day
# with the most such measurements; for "No date" it comes from
# .cad_no_date_example(). The result is NA when no kind is known, so that the
# glossary's advice is shown. For "No date", the line asks to correct the date
# when the example's Year, Month and Day make no date, and to add the date when
# the example's rows leave one of them empty. The verb goes with the example the
# line quotes, which is what most of the kind's rows show.
#' @noRd
.cad_time_kind_advice <- function(kinds) {
  if (is.null(kinds) || !NROW(kinds)) return(NA_character_)
  K <- .CAD_TIME_KINDS
  text <- character(0); prefix <- character(0)
  for (i in seq_len(nrow(K))) {
    w <- which(kinds$kind == K$reason[i])[1L]
    if (is.na(w)) next
    id <- kinds$rdi[w]
    nd_ex <- if (K$reason[i] == "A3_unparsed_date")
      .cad_no_date_example(kinds[kinds$kind == "A3_unparsed_date", , drop = FALSE])
    text <- c(text, switch(K$reason[i],
      A2_blank_time = sprintf(paste0(
        "add the time of day to these rows. For example, %s has %s on %s without a ",
        "time of day."), id, .cad_measurements(kinds$ex_n[w]), .cad_day(kinds$ex_day[w])),
      A1_constant_time = sprintf(paste0(
        "the times were probably lost when the file was put together; add the real ",
        "times. For example, %s has %s on %s, all at 00:00."),
        id, .cad_measurements(kinds$ex_n[w]), .cad_day(kinds$ex_day[w])),
      A3_unparsed_date = paste(
        if (isTRUE(attr(nd_ex, "not_a_date"))) "correct the date in these rows. For example,"
        else "add the date to these rows. For example,",
        as.character(nd_ex %||%
          sprintf("%s has %s without a Year, Month or Day.", id, .cad_measurements(kinds$n[w]))))))
    prefix <- c(prefix, K$name[i])
  }
  .advice_lines(text, prefix, about = "measurements")
}

# The lines the app lists under the finding, one per sensor and kind: "{id}:
# {kind}, {n} measurements, {first date} to {last date}". A kind that falls on a
# single day reads "on {date}", and one without dates reads "dates unknown". The
# app draws each line's bullet itself, as a list item.
#' @noRd
.cad_time_kind_lines <- function(kinds) {
  if (is.null(kinds) || !NROW(kinds)) return(character(0))
  first <- ifelse(is.na(kinds$first), NA_character_, .cad_day(kinds$first))
  last  <- ifelse(is.na(kinds$last), NA_character_, .cad_day(kinds$last))
  span  <- ifelse(is.na(first), "dates unknown",
           ifelse(first == last, paste("on", first), paste(first, "to", last)))
  sprintf("%s: %s, %s, %s", kinds$rdi,
          .CAD_TIME_KINDS$line[match(kinds$kind, .CAD_TIME_KINDS$reason)],
          .cad_measurements(kinds$n), span)
}

# The same list as a context row for the app (.flag_context_for), from the
# probe's result kept in the run's state.
#' @noRd
.cad_time_kind_context <- function(state, id, max_examples = 2000L) {
  lines <- .cad_time_kind_lines(state$cadence_results[[id]]$time_kinds)
  if (!length(lines)) return(NULL)
  data.frame(sheet = "TIMESERIES", code = "TS_TIME_NOT_DISTINCT", n = length(lines),
             examples = paste(utils::head(lines, max_examples), collapse = .CTX_SEP),
             note = NA_character_, stringsAsFactors = FALSE)
}

# The severity TS_TIME_NOT_DISTINCT gives a set of affected rows: CRITICAL when
# they are more than .CADENCE_DATASET_TOL of the dataset's rows or more than
# .CADENCE_SENSOR_TOL of any one sensor's rows, otherwise MAJOR. The finding
# uses this function for the rows it counts, and the probe uses it for the rows
# the TIME step emptied (`unread_severity`), so both use the same limits.
# TS_TIME_UNPARSEABLE takes `unread_severity` as the lowest severity it can
# have.
# @param ds_frac The affected rows as a share of all the dataset's rows.
# @param sens_frac The share of its rows affected, for each sensor that has any.
.cad_tnd_tier <- function(ds_frac, sens_frac)
  if (isTRUE(ds_frac > .CADENCE_DATASET_TOL) || isTRUE(any(sens_frac > .CADENCE_SENSOR_TOL)))
    "CRITICAL" else "MAJOR"

# The severity TS_TIME_NOT_DISTINCT would have given the rows the TIME step
# emptied because the written time could not be read, if it had counted only
# those rows. These are the rows on a day where the same sensor has other
# measurements, so they cannot be told apart. It uses the same tiers as the
# finding and is NA when there are no such rows. TS_TIME_UNPARSEABLE takes it as
# the lowest severity it can have.
.cad_unread_severity <- function(rs) {
  if (!"n_unread_rows" %in% names(rs)) return(NA_character_)
  un <- rs[n_unread_rows > 0L]
  if (!nrow(un)) return(NA_character_)
  .cad_tnd_tier(sum(un$n_unread_rows) / max(sum(rs$n_rows), 1L),
                un$n_unread_rows / pmax(un$n_rows, 1L))
}

.cad_flag_time_not_distinct <- function(rs, kinds) {
  # The rows this finding counts and lists are the artifact rows less those the TIME
  # step emptied because the submitter wrote a time it could not read (n_reported_rows,
  # set by the probe); a table without that column counts every artifact row.
  if (!"n_reported_rows" %in% names(rs)) {
    rs <- data.table::copy(rs)
    rs[, n_reported_rows := n_artifact_rows]
  }
  art <- rs[n_reported_rows > 0L]
  if (!nrow(art)) return(NULL)

  n_rows_total <- sum(rs$n_rows)
  ds_frac  <- sum(art$n_reported_rows) / max(n_rows_total, 1L)
  sens_frac <- art$n_reported_rows / pmax(art$n_rows, 1L)
  severity <- .cad_tnd_tier(ds_frac, sens_frac)
  is_critical <- identical(severity, "CRITICAL")

  # The text says how much is affected, and so why the finding has this
  # severity: the share of the dataset's measurements and the largest share of
  # one sensor's, each against its own limit (the two above). Each share is
  # rounded towards its own limit, so that a printed percentage never
  # contradicts the severity: 0.99% prints as 0.9%, not 1.0% beside "no more
  # than 1%", and 1.01% prints as 1.1%. A share under its limit is never rounded
  # up because the other share made the finding Critical.
  up <- isTRUE(is_critical)
  pct <- function(x, gate) {
    if (x > 0 && x < 0.001) return("under 0.1%")
    v <- 100 * x
    sprintf("%.1f%%", if (x > gate) ceiling(v * 10 - 1e-9) / 10 else floor(v * 10 + 1e-9) / 10)
  }
  big <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
  n_aff <- sum(art$n_reported_rows)
  s_max <- pct(max(sens_frac), .CADENCE_SENSOR_TOL)
  # The opening uses the word "measurements", and what is wrong with the rows is
  # said in the group headings below it, not in the opening.
  share <- sprintf(paste0(
    "About %s of the dataset's %s measurements %s affected (%s), and %s of one sensor's, ",
    "which is %s."),
    big(n_aff), big(n_rows_total), if (n_aff == 1) "is" else "are", pct(ds_frac, .CADENCE_DATASET_TOL),
    if (startsWith(s_max, "under")) s_max else paste("up to", s_max),
    if (up) "more than 1% of the dataset or 5% of a sensor, so this finding is Critical"
    else paste("no more than 1% of the dataset and no more than 5% of any one sensor's",
               "measurements, so this finding is Major"))
  n_s <- nrow(art)
  # "within that day" and "no more than, ideally, 4 hours apart".
  opening <- paste(
    sprintf(paste("%s %s more than one measurement on the same day that cannot be put",
                  "in order within that day."),
            if (n_s == 1L) "1 sensor" else paste(big(n_s), "sensors"),
            if (n_s == 1L) "has" else "have"),
    share,
    paste("The submission template expects each measurement to have its own time of",
          "day, no more than, ideally, 4 hours apart."))
  # The sensors are listed under one heading per kind found, at most 10 in all
  # (.bullet_groups). The heading is shown for a single kind too, because the
  # opening does not say what is wrong with the sensors.
  groups <- lapply(seq_len(nrow(.CAD_TIME_KINDS)), function(i) {
    ids <- if (NROW(kinds)) kinds$rdi[kinds$kind == .CAD_TIME_KINDS$reason[i]] else character(0)
    hd <- paste0(.CAD_TIME_KINDS$name[i], " ({n}):")
    .bullet_group(hd, ids, alone = sub("{n}", big(length(ids)), hd, fixed = TRUE))
  })
  desc <- .bullet_groups(opening, groups)
  make_flag(severity, "TS_TIME_NOT_DISTINCT", "TIME", desc, .cad_time_kind_advice(kinds))
}

# ---- per-RDI nominal cadence (median gap between distinct timestamps) --------
# Adds median_gap_secs and interval_too_long to rs by reference, so rs is
# changed in place. This is done only for sensors whose time is usable (not a
# time-artifact sensor). The median gap is used because it is robust to
# isolated, legitimate deployment gaps: one such gap must not make the interval
# look too long.
.cad_add_interval_stats <- function(rs, dt) {
  rs[, median_gap_secs := NA_real_]
  rs[, interval_too_long := FALSE]
  usable <- rs[is_time_artifact == FALSE, rdi]
  if (!length(usable)) return(invisible(rs))
  u <- dt[rdi %in% usable & !is.na(daynum) & !is.na(tsec),
          .(tsnum = daynum * 86400 + tsec), by = rdi]
  u <- unique(u, by = c("rdi", "tsnum"))
  if (nrow(u) < 2L) return(invisible(rs))
  setorder(u, rdi, tsnum)
  u[, gap := tsnum - shift(tsnum), by = rdi]
  g <- u[!is.na(gap), .(median_gap_secs = as.numeric(median(gap))), by = rdi]
  rs[g, median_gap_secs := i.median_gap_secs, on = "rdi"]
  rs[, interval_too_long := !is.na(median_gap_secs) &
       median_gap_secs > .CADENCE_MAX_INTERVAL_SECS]
  invisible(rs)
}

# ---- TS_INTERVAL_TOO_LONG rollup flag ---------------------------------------
.cad_flag_interval_too_long <- function(rs) {
  bad <- rs[interval_too_long == TRUE]
  if (!nrow(bad)) return(NULL)
  worst_h <- bad$median_gap_secs / 3600
  hmin <- round(min(worst_h), 1L); hmax <- round(max(worst_h), 1L)
  gap_txt <- if (hmin == hmax) sprintf("about %.1f hours", hmin)
             else sprintf("about %.1f to %.1f hours", hmin, hmax)
  desc <- sprintf(paste0(
    "%d sensor(s) record measurements less often than every 4 hours. The ",
    "typical gap between measurements is %s (median gap per sensor). Sensor(s): %s. ",
    "The submission template suggests a maximum of 4 hours between measurements, ",
    "but sparser series are still accepted."),
    nrow(bad), gap_txt, .cad_rdi_list(bad$rdi))
  sugg <- paste0(
    "This note is for information only and does not affect acceptance. If the ",
    "sampling interval looks unexpected, double-check it against your records.")
  make_flag(.CADENCE_INTERVAL_SEVERITY, "TS_INTERVAL_TOO_LONG", "TIME", desc, sugg)
}

# ---- TS_SERIES_TOO_SHORT rollup flag ----------------------------------------
# The template's minimum duration: each sensor's measurements should span at
# least one month from first to last. Only readable dates are used; unreadable
# dates are flagged by other findings.
.cad_flag_series_too_short <- function(rs) {
  bad <- rs[series_too_short == TRUE]
  if (!nrow(bad)) return(NULL)
  days <- bad$series_days
  dmin <- as.integer(min(days)); dmax <- as.integer(max(days))
  span_txt <- if (dmin == dmax) sprintf("about %d day(s)", dmin)
              else sprintf("about %d to %d days", dmin, dmax)
  desc <- sprintf(paste0(
    "%d sensor(s) record a time series shorter than one month. The measurements span ",
    "%s (first to last measurement). Sensor(s): %s. The submission template suggests ",
    "each time series be at least one month long, but shorter series are still ",
    "accepted."),
    nrow(bad), span_txt, .cad_rdi_list(bad$rdi))
  sugg <- paste0(
    "This note is for information only and does not affect acceptance. If the ",
    "short duration looks unexpected, double-check the deployment length ",
    "against your records.")
  make_flag(.CADENCE_SERIES_SEVERITY, "TS_SERIES_TOO_SHORT", "YEAR/MONTH/DAY", desc, sugg)
}

.cad_rdi_list <- function(rdis) {
  rdis <- unique(rdis)
  shown <- paste(utils::head(rdis, 5L), collapse = ", ")
  if (length(rdis) > 5L) sprintf("%s and %d more", shown, length(rdis) - 5L) else shown
}

# ---- batch -------------------------------------------------------------------
#' Run the cadence probe across every dataset in a normalised_data object.
#' @param unreadable The TIME step's note of the rows it emptied because the written time could not be read, by dataset and sheet (.time_read_note); NULL for none.
#' @return named list keyed by identifier: each entry is cadence_probe_dataset()'s
#'   result. Attribute "summary" holds the per-dataset rollup data.table.
#' @noRd
cadence_probe_batch <- function(norm, verbose = TRUE, unreadable = NULL) {
  data_list <- if (exists("extract_data_list", mode = "function")) extract_data_list(norm)
               else if (!is.null(norm$data)) norm$data else norm
  results  <- list()
  summ     <- list()
  for (id in names(data_list)) {
    res <- tryCatch(
      cadence_probe_dataset(data_list[[id]], id = id, unreadable = unreadable[[id]]),
      error = function(e) {
        .note_check_error("cadence_probe", id, e)
        warning(sprintf("cadence_probe [%s]: %s", id, conditionMessage(e)))
        NULL
      })
    if (is.null(res)) next
    results[[id]] <- res
    summ[[length(summ) + 1L]] <- res$summary
    if (verbose && nrow(res$flags)) {
      sev <- paste(res$flags$flag, res$flags$severity, sep = ":", collapse = " ")
      message(sprintf("  [cadence] %-40s %s", id, sev))
    }
  }
  attr(results, "summary") <- if (length(summ)) rbindlist(summ) else data.table()
  results
}
