# =============================================================================
# Two sensors with the same measurements
# =============================================================================
# This file raises TS_DUPLICATE_SERIES: two series (the measurements of one
# Raw_data_identifier in one value column) that are equal at nearly every
# timestamp they share. Two separate sensors almost never record the same
# series, even though a TMS4 records in steps of 0.0625 degrees. Thousands of
# identical measurements in a row usually mean that one series is a copy and
# that one of the two Metadata descriptions is wrong.
#
# A pair counts only when the two series share at least 100 timestamps
# (.DUP_MIN_OVERLAP), are equal on at least 99% of them (.DUP_MIN_EQUAL), and
# take at least 10 different values on that overlap (.DUP_MIN_DISTINCT). Without
# the last condition, two sensors stuck on 0, or on a failure code, would look
# like copies. Equality is judged on the overlap, not over the whole length,
# because a copy can be a part of the series it was taken from. The equal
# measurements must vary too: at least 100 of them must differ from their most
# common value, and together they must have at least 10 different values.
#
# Only measurements are compared: on the template's layout, the clim_ts_values
# column alone. Other numeric columns there (e.g., a row counter "no", a day of
# year, or a date) depend on the time only, so they are the same for every
# logger. A sheet without clim_ts_values has one column per sensor, with the
# date and time columns left out. A counter that is still among the columns is
# caught in another way: a pair whose equal values rise at every step is never
# counted. The steps follow the order in which the timestamps first appear in
# the file, so this works only on a sheet sorted by time.
#
# Comparing every pair in full would take time that grows with the square of the
# number of sensors. So candidate pairs are first found on a sample of up to
# 3,000 timestamps (.DUP_N_PROBES), and only those are compared in full. A pair
# becomes a candidate in one of two ways.
#
# First, the two series are equal on at least 90% of the sampled timestamps they
# share (.DUP_MIN_PROBE_EQUAL) and on at least 3 of them. A few equal samples
# are not enough: different sensors at one site agree now and then, so nearly
# every pair on a file with many sensors would become a candidate (e.g., 252 of
# 325 pairs). Samples whose value is held by more than 25 series at that
# timestamp (.DUP_MAX_GROUP) count as neither equal nor shared, because such a
# value is too common to point at a copy. With 3 equal samples needed, a copy of
# less than about one in a thousand timestamps can be missed.
# Second, series whose samples are all the same are candidates however many
# there are. Otherwise, 26 copies of one series would be left out, because every
# value they share is held by more than 25 series. They are found by a
# fingerprint of their samples, taken before the too-common samples are left
# out, and each is paired only with the first series with the same fingerprint.
#
# The samples are spread by the golden ratio along the list of timestamps,
# numbered in the order they first appear in the file, rather than at a fixed
# stride. In a file in time order, a fixed stride could keep landing on the same
# quarter of every hour and never see a sensor that records once an hour.

# The fewest timestamps a series must have, and must share with another series,
# before the two can count as copies.
.DUP_MIN_OVERLAP  <- 100L
# The fewest distinct values that a series, and the measurements it shares with
# another series, must have; fewer reads as a flat or stuck sensor.
.DUP_MIN_DISTINCT <- 10L
# The share of the shared timestamps at which the two series must have equal
# values.
.DUP_MIN_EQUAL    <- 0.99
# Timestamps sampled to find candidate pairs.
.DUP_N_PROBES     <- 3000L
# A value shared by more series than this at one moment is too common to point
# at a copy (a cold night with every sensor on 0.0), so it is not counted.
.DUP_MAX_GROUP    <- 25L
# A candidate pair must have equal values at this share of the sampled
# timestamps that both series have, not counting the too-common values set
# above. A copy is equal at all of them; the margin allows for the sampling.
.DUP_MIN_PROBE_EQUAL <- 0.9

#' The value columns of a timeseries sheet that hold measurements. These are
#' clim_ts_values if the sheet has that column, otherwise every value column
#' that is not a date or time column, judged by class or by name.
#' @keywords internal
#' @noRd
.dup_reading_cols <- function(df, value_cols) {
  lv <- value_cols[tolower(trimws(value_cols)) == "clim_ts_values"]
  if (length(lv)) return(lv)
  # Each column is taken with [[ rather than df[value_cols]. A parquet file
  # written from a data.table is read back as a data.table, where df[value_cols]
  # is a join. This prevents the whole check from stopping (CHECK_NOT_RUN). The
  # loader now hands over plain data frames (.plain_frame), and this code works
  # with either class.
  dated <- vapply(value_cols, function(v) inherits(df[[v]], c("POSIXt", "Date", "difftime")),
                  logical(1))
  part <- grepl("^(DOY|JULIAN|DATE|HOUR|MINUTE|SECOND|WEEK)", toupper(trimws(value_cols)))
  value_cols[!dated & !part]
}

#' Builds the series of a dataset's timeseries sheets. A series is the
#' measurements of one Raw_data_identifier in one value column. Returns NULL
#' when no timeseries sheet has measurements, otherwise a list with:
#' - `s`: a data.table with columns sr (the series id), sid (the timestamp id,
#'   one per distinct date and time as written) and val (the measurement), keyed
#'   on sr and sid. A timestamp at which a series has two different measurements
#'   is left out. TS_VALUE_CONFLICT reports those.
#' - `series`: the identifier and value column of each sr.
#' - `tkey`, `day`, `has_time`: the readable time and the day of each timestamp
#'   id, NA where they cannot be read, and whether the file gives times at all
#'   (see .dup_stamp_keys and .dup_stamp_days). `tkey` gives the first and last
#'   time of a pair's measurements.
#' - `rank`, only with `chrono`: the place of each readable timestamp id in time
#'   order, which the search for a copied timeframe
#'   (validate_duplicate_timeframe.R) needs to know which measurements follow
#'   each other.
#' The matching itself uses the ids, which stay on the dates and times as
#' written.
#' @keywords internal
#' @noRd
.dup_series_table <- function(sheets, chrono = FALSE) {
  if (is.data.frame(sheets)) sheets <- list(Data = sheets)
  ts_names <- if (exists("find_ts_sheets", mode = "function")) find_ts_sheets(sheets)
              else names(sheets)
  parts <- list()
  for (nm in ts_names) {
    k <- .tsc_sheet_keys(sheets[[nm]])
    if (is.null(k)) next
    for (vc in .dup_reading_cols(k$df, k$value_cols)) {
      val <- suppressWarnings(as.numeric(k$df[[vc]][k$keep]))
      ok <- !is.na(val)
      if (!any(ok)) next
      parts[[length(parts) + 1L]] <- data.table::data.table(
        rdi = k$rdi[ok], col = vc, y = k$y[ok], m = k$m[ok], d = k$d[ok],
        tm = k$tm[ok], val = val[ok])
    }
  }
  if (!length(parts)) return(NULL)
  # When the sheets store a timestamp part with different types, it is converted
  # to text on every sheet. A Year that is a number on one sheet and text on
  # another then counts as the same year, and a Month "06" as month 6. This is
  # done only in that case, because converting every sheet to text costs seconds
  # per million rows.
  for (kc in c("y", "m", "d", "tm")) {
    if (length(unique(vapply(parts, function(p) class(p[[kc]])[1], character(1)))) > 1L)
      for (i in seq_along(parts)) {
        v <- as.character(parts[[i]][[kc]])
        if (kc != "tm") {
          n <- suppressWarnings(as.numeric(v))
          v[!is.na(n)] <- as.character(n[!is.na(n)])
        }
        data.table::set(parts[[i]], j = kc, value = v)
      }
  }
  dt <- data.table::rbindlist(parts)
  rm(parts)
  dt[, sid := .GRP, by = c("y", "m", "d", "tm")]
  dt[, sr := .GRP, by = c("rdi", "col")]
  series <- dt[!duplicated(dt$sr), c("sr", "rdi", "col")]
  # This works out the day of each timestamp id, which is used to say when a
  # pair's shared measurements were taken (.dup_series_pairs).
  stamps <- dt[!duplicated(dt$sid), c("sid", "y", "m", "d", "tm")]
  s <- dt[, c("sr", "sid", "val")]
  rm(dt)
  data.table::setkeyv(s, c("sr", "sid"))
  # This keeps one measurement per series and timestamp, because two different
  # measurements at one timestamp of a series say nothing about a copy. Repeats
  # are rare, so only the repeated keys are looked at.
  again <- duplicated(s, by = c("sr", "sid"))
  if (any(again)) {
    rk <- unique(s[again, c("sr", "sid")])
    differ <- s[rk, on = c("sr", "sid")][, list(mn = min(val), mx = max(val)),
                                         by = c("sr", "sid")]
    differ <- differ[differ$mn != differ$mx, c("sr", "sid")]
    s <- s[!again]
    if (nrow(differ)) s <- s[!differ, on = c("sr", "sid")]
    data.table::setkeyv(s, c("sr", "sid"))
  }
  keys <- .dup_stamp_keys(stamps)
  list(s = s, series = series, day = .dup_stamp_days(stamps), tkey = keys$key,
       has_time = keys$has_time,
       rank = if (chrono) match(keys$key, sort(unique(keys$key[!is.na(keys$key)]))))
}

#' The readable time of every timestamp id of a series table, indexed by the id.
#' It is a number that sorts in time order: the day (an integer yyyymmdd) times
#' 100,000 plus the seconds of the day. It is NA for a timestamp that the dates
#' and times of the file do not give. YEAR, MONTH and DAY must pass the check
#' that TS_DATE_USABILITY applies (.classify_date_component), and the day must
#' exist (30 February does not). A TIME that is written must be readable by
#' canonicalise_time(), the reader that TS_TIME_UNPARSEABLE uses. It also reads
#' "2:00 PM", a time stored as a fraction of a day and the other forms the clean
#' step reads.
#' A file with no written time at all (daily data) has no time to read: its
#' timestamps are ordered by day, with `has_time` FALSE. In a file that has
#' times, a row without one cannot be put in time order and is NA as well.
#' @param stamps A data.table (sid, y, m, d, tm), one row per timestamp id.
#' @return list(key, has_time).
#' @keywords internal
#' @noRd
.dup_stamp_keys <- function(stamps) {
  key <- rep(NA_real_, if (nrow(stamps)) max(stamps$sid) else 0L)
  if (!nrow(stamps)) return(list(key = key, has_time = FALSE))
  y <- .classify_date_component(stamps$y, "YEAR")
  m <- .classify_date_component(stamps$m, "MONTH")
  d <- .classify_date_component(stamps$d, "DAY")
  ok <- y$ok & m$ok & d$ok
  # A day that exists in its month: the reading TS_DATE_USABILITY uses too.
  if (any(ok)) ok[ok] <- .ymd_day_exists(y$int[ok], m$int[ok], d$int[ok])
  tm <- as.character(stamps$tm)
  written <- !is.na(tm) & nzchar(trimws(tm))
  has_time <- any(written & ok)
  sec <- rep(0, nrow(stamps))
  if (has_time) {
    ut <- unique(tm[written & ok])
    ct <- canonicalise_time(ut)$values
    read <- suppressWarnings(as.numeric(substr(ct, 1L, 2L)) * 3600 +
                             as.numeric(substr(ct, 4L, 5L)) * 60 +
                             as.numeric(substr(ct, 7L, 8L)))
    sec <- read[match(tm, ut)]
    ok <- ok & !is.na(sec)
  }
  if (any(ok)) {
    day <- as.numeric(y$int[ok]) * 10000 + as.numeric(m$int[ok]) * 100 + as.numeric(d$int[ok])
    key[stamps$sid[ok]] <- day * 1e5 + sec[ok]
  }
  list(key = key, has_time = has_time)
}

#' The day of every timestamp id of a series table, as an integer yyyymmdd
#' indexed by the id (NA without a year, month and day). A number, not a Date:
#' only a pair's first and last day become dates (.dup_key_date), so a file with
#' millions of timestamps converts two values per pair, not every timestamp.
#' @keywords internal
#' @noRd
.dup_stamp_days <- function(stamps) {
  num <- function(x) if (is.numeric(x)) suppressWarnings(as.integer(x))
                     else suppressWarnings(as.integer(as.character(x)))
  key <- num(stamps$y) * 10000L + num(stamps$m) * 100L + num(stamps$d)
  day <- rep(NA_integer_, if (nrow(stamps)) max(stamps$sid) else 0L)
  day[stamps$sid] <- key
  day
}

#' A yyyymmdd key (or several) as a Date (NA when it is not a valid date).
#' @keywords internal
#' @noRd
.dup_key_date <- function(k) {
  k <- as.numeric(k)
  s <- ifelse(is.na(k), NA_character_,
              sprintf("%04d-%02d-%02d", as.integer(k %/% 10000), as.integer((k %/% 100) %% 100),
                      as.integer(k %% 100)))
  as.Date(s, format = "%Y-%m-%d", optional = TRUE)
}

#' Gives the first and last readable time among the timestamps of a pair's
#' shared measurements. For each end it gives the day as a Date and the second
#' of the day (NA without a time in the file). `tk` holds their readable times
#' (.dup_stamp_keys) and `days` their days as written. Everything is NA when no
#' time can be read. It is also NA when a day as written lies before the first
#' or after the last readable one, because the first or last day would then be
#' wrong (e.g., when the last day is a date that does not exist).
#' @param tk The readable time key of each shared timestamp (NA where not).
#' @param days The day of each shared timestamp as an integer yyyymmdd (NA where
#'   there is none).
#' @param has_time Whether the file gives times at all.
#' @return list(first, first_sec, last, last_sec).
#' @keywords internal
#' @noRd
.dup_span <- function(tk, days, has_time) {
  no <- list(first = as.Date(NA), first_sec = NA_real_, last = as.Date(NA), last_sec = NA_real_)
  tk <- tk[!is.na(tk)]; days <- days[!is.na(days)]
  if (!length(tk) || !length(days)) return(no)
  lo <- min(tk); hi <- max(tk)
  if (lo %/% 1e5 != min(days) || hi %/% 1e5 != max(days)) return(no)
  list(first = .dup_key_date(lo %/% 1e5), first_sec = if (isTRUE(has_time)) lo %% 1e5 else NA_real_,
       last = .dup_key_date(hi %/% 1e5), last_sec = if (isTRUE(has_time)) hi %% 1e5 else NA_real_)
}

#' Finds the pairs of series in `sheets` that have the same measurements.
#' Returns a data.frame with one row per pair, or zero rows when there is none.
#' Its columns:
#' - rdi_a, rdi_b: each side's identifier; col_a, col_b: each side's value
#'   column.
#' - overlap: the shared timestamps; equal: how many of them hold equal values.
#' - n_a, n_b: each series' length; n_distinct: the distinct values on the
#'   overlap.
#' - first, last: the day of the first and last shared timestamp, NA without a
#'   readable one; first_sec, last_sec: their second of the day, NA when the
#'   file gives no time.
#' @keywords internal
#' @noRd
.dup_series_pairs <- function(sheets, min_overlap = .DUP_MIN_OVERLAP,
                              min_distinct = .DUP_MIN_DISTINCT,
                              min_equal = .DUP_MIN_EQUAL,
                              n_probes = .DUP_N_PROBES, max_group = .DUP_MAX_GROUP,
                              min_probe_equal = .DUP_MIN_PROBE_EQUAL,
                              tb = .dup_series_table(sheets)) {
  none <- data.frame(rdi_a = character(0), col_a = character(0),
                     rdi_b = character(0), col_b = character(0),
                     overlap = integer(0), equal = integer(0), n_a = integer(0),
                     n_b = integer(0), n_distinct = integer(0), first = as.Date(character(0)),
                     first_sec = numeric(0), last = as.Date(character(0)),
                     last_sec = numeric(0), stringsAsFactors = FALSE)
  if (is.null(tb)) return(none)
  s <- tb$s
  st <- s[, list(n = .N, nd = length(unique(val))), by = "sr"]
  ok <- st$sr[st$n >= min_overlap & st$nd >= min_distinct]
  if (length(ok) < 2L) return(none)
  s <- s[s$sr %in% ok]
  if (!identical(data.table::key(s), c("sr", "sid"))) data.table::setkeyv(s, c("sr", "sid"))
  # Candidate pairs are found on a sample of timestamps spread over the dataset,
  # in two ways. One is pairs of series that have the same value on every
  # sampled timestamp (by fingerprint, below). The other is pairs that have the
  # same value at the same timestamp on most of the sampled timestamps they both
  # have, not counting a cell (series, timestamp) whose value is too common at
  # that timestamp.
  sids <- sort(unique(s$sid))
  probes <- if (length(sids) <= n_probes) sids
            else sort(unique(sids[1L + floor(((seq_len(n_probes) * 0.6180339887498949) %% 1) *
                                              length(sids))]))
  p <- s[s$sid %in% probes]
  # Series equal on every sampled timestamp, by a fingerprint of their samples
  # (two that differ can share one; the full comparison below tells them apart).
  p[, `:=`(fs = as.numeric(sid), vs = val * sid)]
  fp <- p[, list(n = .N, a = sum(fs), b = sum(val), c = sum(vs)), by = "sr"]
  h <- paste(fp$n, fp$a, fp$b, fp$c)
  dh <- duplicated(h)
  cand <- data.table::data.table(sr = fp$sr[match(h[dh], h)], i.sr = fp$sr[dh])
  p[, k := .N, by = c("sid", "val")]
  p <- p[p$k <= max_group]
  pj <- p[p$k >= 2L, c("sr", "sid", "val")]
  pr <- if (nrow(pj)) pj[pj, on = c("sid", "val"), allow.cartesian = TRUE, nomatch = NULL]
  if (NROW(pr)) {
    pr <- pr[pr$sr < pr$i.sr]
    cc <- pr[, list(eq = .N), by = c("sr", "i.sr")]
    cc <- cc[cc$eq >= 3L]
    if (nrow(cc)) {
      # This works out the sampled timestamps that each candidate pair shares,
      # from a table of which series has which sampled timestamp, working on a
      # block of pairs at a time.
      seen <- matrix(FALSE, length(ok), length(probes))
      seen[cbind(match(p$sr, ok), match(p$sid, probes))] <- TRUE
      ia <- match(cc$sr, ok); ib <- match(cc$i.sr, ok)
      both <- integer(nrow(cc))
      for (blk in split(seq_along(ia), ceiling(seq_along(ia) / 2000L)))
        both[blk] <- as.integer(rowSums(seen[ia[blk], , drop = FALSE] & seen[ib[blk], , drop = FALSE]))
      cand <- unique(rbind(cand, cc[cc$eq >= min_probe_equal * both, c("sr", "i.sr")]))
    }
  }
  if (!nrow(cand)) return(none)
  # The candidate pairs are sorted in the order the series (an identifier with
  # its value column) first appear in the file, each pair with the earlier
  # series first. So the finding, which lists every pair however many there are,
  # keeps a sensor's pairs with the sensors that come after it together.
  cand <- cand[order(cand$sr, cand$i.sr)]
  # Each candidate in full, on every timestamp the two share.
  out <- list()
  for (i in seq_len(nrow(cand))) {
    a <- s[list(cand$sr[i]), c("sid", "val")]; b <- s[list(cand$i.sr[i]), c("sid", "val")]
    m <- a[b, on = "sid", nomatch = NULL]
    if (nrow(m) < min_overlap) next
    eq <- sum(m$val == m$i.val)
    nd <- data.table::uniqueN(m$val)
    if (eq / nrow(m) < min_equal || nd < min_distinct) next
    # The equal measurements must vary: at least min_overlap of them must differ
    # from their most common value, and there must be at least min_distinct
    # distinct values. They must also not rise at every step in the order of the
    # timestamp ids, which is the order the timestamps first appear in the file.
    e <- m$val[m$val == m$i.val]
    if (length(e) - max(tabulate(match(e, unique(e)))) < min_overlap ||
        data.table::uniqueN(e) < min_distinct || !is.unsorted(e, strictly = TRUE)) next
    # The first and last time of the shared measurements, for the finding.
    sp <- .dup_span(tb$tkey[m$sid], tb$day[m$sid], tb$has_time)
    out[[length(out) + 1L]] <- data.frame(
      rdi_a = tb$series$rdi[match(cand$sr[i], tb$series$sr)],
      col_a = tb$series$col[match(cand$sr[i], tb$series$sr)],
      rdi_b = tb$series$rdi[match(cand$i.sr[i], tb$series$sr)],
      col_b = tb$series$col[match(cand$i.sr[i], tb$series$sr)],
      overlap = nrow(m), equal = as.integer(eq), n_a = nrow(a), n_b = nrow(b),
      n_distinct = as.integer(nd),
      first = sp$first, first_sec = sp$first_sec, last = sp$last, last_sec = sp$last_sec,
      stringsAsFactors = FALSE)
  }
  if (!length(out)) return(none)
  res <- do.call(rbind, out)
  # The number of different value columns among the series. The finding uses it
  # to decide whether to name the column next to each identifier.
  attr(res, "n_cols") <- length(unique(tb$series$col))
  res
}

#' Whether the Metadata rows of two identifiers are the same apart from the
#' identifier itself and the row number (META_ID): TRUE, FALSE, or NA when an
#' identifier has no row or several. The finding says "entered twice" for TRUE
#' and "one is a copy" otherwise.
#' @keywords internal
#' @noRd
.dup_meta_same <- function(md, rdi_a, rdi_b) {
  if (!is.data.frame(md) || !nrow(md)) return(NA)
  ri <- find_col(md, "RAW_DATA_IDENTIFIER")
  if (is.na(ri)) return(NA)
  ids <- as.character(md[[ri]])
  ia <- which(ids == rdi_a); ib <- which(ids == rdi_b)
  if (length(ia) != 1L || length(ib) != 1L) return(NA)
  skip <- toupper(gsub("[^A-Za-z0-9]+", "_", names(md))) %in% c("RAW_DATA_IDENTIFIER", "META_ID")
  a <- vapply(md[ia, !skip, drop = FALSE], function(x) as.character(x)[1], character(1))
  b <- vapply(md[ib, !skip, drop = FALSE], function(x) as.character(x)[1], character(1))
  identical(unname(ifelse(is.na(a), "", a)), unname(ifelse(is.na(b), "", b)))
}

#' A measurement as a sentence names it: the canonical "SOIL_MOISTURE" becomes
#' "Soil moisture"; a value written another way is shown as written.
#' @keywords internal
#' @noRd
.dup_measurement_words <- function(x) {
  canon <- grepl("^[A-Z][A-Z0-9_]*$", x)
  x[canon] <- .capitalise_first(tolower(gsub("_", " ", x[canon], fixed = TRUE)))
  x
}

#' A height as the finding names it, in centimetres with its sign: "+100 cm",
#' "-6 cm", "0 cm". A height that is not a number is shown as written.
#' @keywords internal
#' @noRd
.dup_height_words <- function(x) {
  n <- suppressWarnings(as.numeric(x))
  # Each number is formatted on its own, because format() gives all numbers of a
  # vector the same number of decimals.
  num <- vapply(n, format, character(1), scientific = FALSE, drop0trailing = TRUE, trim = TRUE)
  ifelse(is.na(n), x, paste0(ifelse(!is.na(n) & n > 0, "+", ""), num, " cm"))
}

#' Finds the Metadata rows of one sensor. `find(rdi, col)` gives `rows`, the
#' rows of the identifier `rdi` and, on a sheet with a column per sensor, of its
#' value column `col`. A row matches by Sensor_code, by measurement, or by an
#' identifier with the column's name added (e.g., "L1_T1"), tried in that order,
#' the same ways the build matches them (reconcile_multisensor_rdi,
#' add_ts_derived_cols). `specific` is TRUE when one of those matched; otherwise
#' `rows` are all the rows of the identifier, which cannot be told apart. This
#' is shared by .dup_sensor_words (the text of the finding's bullet) and
#' .dup_series_locate_rows (the rows that are marked), so the two cannot
#' disagree about which row is which sensor.
#' @param md  The Metadata sheet.
#' @param ids Its Raw_data_identifier column.
#' @keywords internal
#' @noRd
.dup_row_finder <- function(md, ids) {
  get <- function(nm) {
    i <- find_col(md, nm)
    if (is.na(i)) rep(NA_character_, nrow(md)) else trimws(as.character(md[[i]]))
  }
  ids <- trimws(as.character(ids))
  key <- function(x) toupper(gsub("[[:space:]]+", "_", trimws(x)))
  kcode <- key(get("SENSOR_CODE")); kmeas <- key(get("MICROCLIMATE_MEASUREMENT"))
  function(rdi, col) {
    rdi <- trimws(as.character(rdi)); col <- as.character(col); kcol <- key(col)
    own <- ids == rdi & !is.na(ids)
    rows <- which(own & !is.na(kcode) & kcode == kcol)
    if (!length(rows)) rows <- which(own & !is.na(kmeas) & kmeas == kcol)
    if (!length(rows)) rows <- which(ids == paste0(rdi, "_", col))
    specific <- length(rows) > 0L
    if (!specific) rows <- which(own)
    list(rows = rows, specific = specific)
  }
}

#' What Metadata says about the sensor of each series, for the finding's bullet,
#' e.g., "Temperature, +100 cm". The rows are found with .dup_row_finder. Where
#' the rows disagree, each value is given, joined by "or". A measurement or
#' height missing from every row is "measurement unknown" or "sensor height
#' unknown", and an identifier with no Metadata row at all is "not in Metadata"
#' (which CROSSREF_RDI_NOT_IN_METADATA reports).
#' @keywords internal
#' @noRd
.dup_sensor_words <- function(md, rdi, col) {
  ri <- if (is.data.frame(md) && nrow(md)) find_col(md, "RAW_DATA_IDENTIFIER") else NA_integer_
  if (is.na(ri)) return(rep("not in Metadata", length(rdi)))
  get <- function(nm) {
    i <- find_col(md, nm)
    if (is.na(i)) rep(NA_character_, nrow(md)) else trimws(as.character(md[[i]]))
  }
  meas <- get("MICROCLIMATE_MEASUREMENT"); hgt <- get("SENSOR_HEIGHT")
  find <- .dup_row_finder(md, md[[ri]])
  vapply(seq_along(rdi), function(k) {
    rows <- find(rdi[k], col[k])$rows
    if (!length(rows)) return("not in Metadata")
    said <- function(v, what, words) {
      v <- unique(v[rows][!is.na(v[rows]) & nzchar(v[rows])])
      if (length(v)) paste(words(v), collapse = " or ") else paste(what, "unknown")
    }
    paste0(said(meas, "measurement", .dup_measurement_words), ", ",
           said(hgt, "sensor height", .dup_height_words))
  }, character(1))
}

#' The key that names one pair of series, in mdb_config(dup_series_not_copies =)
#' and in the app's answers: "A|clim_ts_values|B|clim_ts_values", each side its
#' identifier and its value column, in the order the finding lists them.
#' @keywords internal
#' @noRd
.dup_pair_key <- function(rdi_a, col_a, rdi_b, col_b)
  paste(rdi_a, col_a, rdi_b, col_b, sep = "|")

#' TRUE for each pair of `p` the submitter told us is not a copy: a key in
#' `not_copies` names it, either side first. A key is "A|colA|B|colB", as
#' .dup_pair_key() writes it (the app sends these), or "A|B" for every pair of
#' those two identifiers whatever the columns, which is easier to write by hand
#' for a batch run.
#' @keywords internal
#' @noRd
.dup_pairs_answered <- function(p, not_copies) {
  hit <- logical(nrow(p))
  not_copies <- as.character(not_copies %||% character(0))
  not_copies <- not_copies[!is.na(not_copies) & nzchar(not_copies)]
  if (!length(not_copies) || !nrow(p)) return(hit)
  parts <- strsplit(not_copies, "|", fixed = TRUE)
  full <- not_copies[lengths(parts) == 4L]
  hit <- .dup_pair_key(p$rdi_a, p$col_a, p$rdi_b, p$col_b) %in% full |
         .dup_pair_key(p$rdi_b, p$col_b, p$rdi_a, p$col_a) %in% full
  for (x in parts[lengths(parts) == 2L])
    hit <- hit | (p$rdi_a == x[1] & p$rdi_b == x[2]) | (p$rdi_a == x[2] & p$rdi_b == x[1])
  hit
}

# The texts of the two findings. What we suspect for each kind of pair is one
# sentence when the finding holds one kind (for one pair, or with "in each pair"
# for several), and one clause per kind when it holds more, joined as "in some
# pairs ...; in others ...". The sentences for several pairs of one kind
# (.DUP_SUSPECT_EACH) are written out in full; the Major names no kind and uses
# none of these texts (.dup_series_text).
.DUP_SUSPECT_ONE <- c(
  copy  = paste("We suspect that the measurements of one sensor were copied under the",
                "Raw_data_identifier of the other, for example when the data were put together",
                "in a spreadsheet, so that one sensor's own measurements for the times they",
                "share are missing:"),
  # The phrase "the same apart from the Raw_data_identifier and meta_id" is
  # worded the same here, in the plural form and in the clause.
  twice = paste("We suspect that one sensor was entered twice, under two Raw_data_identifiers",
                "whose Metadata rows are the same apart from the Raw_data_identifier and meta_id:"),
  cols  = paste("We suspect that one column of measurements of a Raw_data_identifier was",
                "copied into another of its columns:"))
.DUP_SUSPECT_EACH <- c(
  copy  = paste("We suspect that, in each pair, the measurements of one sensor were copied under",
                "the Raw_data_identifier of the other, for example when the data were put",
                "together in a spreadsheet, so that one sensor's own measurements for the times",
                "they share are missing:"),
  twice = paste("We suspect that, in each pair, one sensor was entered twice, under two",
                "Raw_data_identifiers whose Metadata rows are the same apart from the",
                "Raw_data_identifier and meta_id:"),
  cols  = paste("We suspect that, in each pair, one column of measurements of a",
                "Raw_data_identifier was copied into another of its columns:"))
.DUP_SUSPECT_CLAUSE <- c(
  copy  = paste("the measurements of one sensor were copied under the Raw_data_identifier of the",
                "other, for example when the data were put together in a spreadsheet"),
  twice = paste("one sensor was entered twice, under two Raw_data_identifiers whose Metadata rows",
                "are the same apart from the Raw_data_identifier and meta_id"),
  cols  = paste("one column of measurements of a Raw_data_identifier was copied into another of",
                "its columns"))
# The line that both findings end with, under the list of pairs. It says where
# the measurements are and where each sensor is described. The "identifiers and
# columns" form is used when a pair is two columns of one identifier, which the
# bullets then name as "X, column c".
.DUP_WHERE_ONE <- paste("These measurements are on the time series sheet, under the",
                        "Raw_data_identifiers listed above; each sensor is described on its",
                        "Metadata row.")
.DUP_WHERE_COLS <- paste("These measurements are on the time series sheet, under the",
                         "Raw_data_identifiers and columns listed above; each sensor is",
                         "described on its Metadata row.")
# The line used when every pair is two columns of one identifier, in both
# findings.
.DUP_WHERE_COLS_ONLY <- paste("These measurements are on the time series sheet, in the columns",
                              "named above; each sensor is described on its Metadata row.")
#' The line a finding ends with under its list of pairs. `cols` is TRUE for each
#' pair of two columns of one identifier. The line is the "columns named above"
#' line when every pair is such a pair, the "identifiers and columns" line when
#' some are, and the line without columns when none is.
#' @keywords internal
#' @noRd
.dup_where_line <- function(cols) {
  if (length(cols) && all(cols)) .DUP_WHERE_COLS_ONLY
  else if (any(cols)) .DUP_WHERE_COLS else .DUP_WHERE_ONE
}
# The Major finding's "How to fix" is this text alone, because nothing in the
# file needs to change.
.DUP_MAJOR_FIX <- paste("Nothing to change in your file: your answer is recorded in the report.",
                        "If a pair turns out to be a copy after all, please correct your file and",
                        "upload it again.")
# The advice lines of the Critical finding. The glossary's "How to fix" has the
# same words, as one labelled paragraph per case, and a test keeps the two
# equal. The advice says which sensor keeps the measurements (the one that
# recorded them), that the other sensor gets its own measurements for those
# times, and how to tell the two apart.
.DUP_FIX_COPY <- paste(
  "For each pair, please find out which of the two sensors actually recorded these",
  "measurements, for example by comparing them with the original data file of each logger. Keep",
  "the measurements under that sensor's Raw_data_identifier. For the other sensor, replace the",
  "copied measurements with its own measurements for those times, under the Raw_data_identifier",
  "on its Metadata row. If its own measurements are unavailable: when the copied measurements are",
  "all it has, remove them and its Metadata row, as a Metadata row without measurements also",
  "blocks the submission; otherwise remove only the copied ones, and keep the rest of its",
  "measurements and its Metadata row.")
# The advice texts for the other two kinds of pair. .DUP_FIX_COLS starts with
# its own label ("Two columns of one identifier:"), so it keeps the label also
# when it is the only kind of pair in the finding.
.DUP_FIX_TWICE <- paste("The same sensor appears to have been entered twice: the two Metadata rows",
                        "are the same apart from the Raw_data_identifier and meta_id, and so are the",
                        "measurements. Please keep one of the two Raw_data_identifiers, for example",
                        "the one your original data file uses, and remove the measurements and the",
                        "Metadata row of the other.")
.DUP_FIX_COLS  <- paste("Two columns of one identifier: please find out which of the two columns",
                        "holds its own sensor's measurements, for example by comparing them with the",
                        "original data file of the logger. In the other column, replace the copied",
                        "measurements with that column's own measurements for those times. If that",
                        "column's own measurements are unavailable, remove only the copied",
                        "measurements from that column; if the column then has no measurements left",
                        "at all, remove its Metadata row as well.")
# The line that comes after the advice for each kind of pair and before the
# Review tab line. Only the loggers' original files or the people who collected
# the data can settle the question, so the line does not refer the submitter to
# the MDB team. The text keeps its name, but it no longer takes an address.
.dup_fix_contact <- function()
  paste("If you cannot tell the measurements of the two sensors apart, you may need to",
        "consult the original files of the two loggers, or whoever was responsible for",
        "the data's collection.")
# The last line of the Critical's advice: the way out for a pair that is real.
.DUP_FIX_REVIEW <- paste("If both sensors really recorded these values, please say so for that",
                         "pair on the Review tab: the finding then becomes Major and no longer",
                         "blocks the submission.")

#' A finding's opening, up to the list of pairs: for `n` pairs of the kinds
#' `kinds` ("copy", "twice", "cols", in that order), at `severity`. The
#' Critical says what we suspect; the Major, for pairs the submitter confirmed
#' are not copies, says that, and names no kind.
#' @keywords internal
#' @noRd
.dup_series_text <- function(n, kinds, severity = "CRITICAL") {
  big <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
  one <- identical(as.integer(n), 1L)
  # The opening states the check's own threshold rather than "nearly every one".
  # The number is built from .DUP_MIN_EQUAL, so the text follows the check if
  # the threshold changes.
  pc <- paste0(format(round(100 * .DUP_MIN_EQUAL, 2), trim = TRUE), "%")
  # The opening says that the sensors have "the same measurements" and gives the
  # exact value after the colon. This keeps it from reading like the
  # copied-timeframe finding, whose opening says "exactly the same
  # measurements".
  seen <- if (one)
    paste0("Two sensors have the same measurements: exactly the same value at ", pc,
           " or more of the times they both have a measurement.")
  else paste0(big(n), " pairs of sensors have the same measurements: in each pair, ",
              "exactly the same value at ", pc, " or more of the times the two both have a measurement.")
  # For one pair and for several, the Major opens as the Critical does for that
  # number of pairs and then goes on in the Major's own words, with nothing
  # added.
  if (identical(severity, "MAJOR"))
    return(paste(seen, "Such a match usually means one sensor's measurements were copied under the",
                 "other sensor's Raw_data_identifier, but you confirmed that the sensors really",
                 "recorded these values:"))
  kinds <- intersect(c("copy", "twice", "cols"), kinds)
  suspect <- if (length(kinds) == 1L) {
    if (one) .DUP_SUSPECT_ONE[[kinds]] else .DUP_SUSPECT_EACH[[kinds]]
  } else {
    cl <- unname(.DUP_SUSPECT_CLAUSE[kinds])
    # "in others" for the second thing, "in still others" for the third, not a
    # second "in others".
    joins <- c("in others", "in still others")[seq_len(length(cl) - 1L)]
    sprintf("We suspect %s things, listed separately below: in some pairs %s:",
            .number_word(length(cl)), paste(c(cl[1], paste(joins, cl[-1])), collapse = "; "))
  }
  paste(seen, "Two separate sensors almost never do that.", suspect)
}

#' A share of a sensor's measurements, as the findings word it: "less than 1%"
#' under 1%, otherwise a whole percentage that is never rounded up to 100%: a
#' part of a series is not all of it.
#' @param k,n How many measurements, of how many.
#' @keywords internal
#' @noRd
.dup_pct <- function(k, n) {
  x <- 100 * k / n
  ifelse(x < 1, "less than 1%", sprintf("%d%%", pmin(99L, as.integer(round(x)))))
}

#' A day as the findings write it: "4 November 2021".
#' @param d A Date.
#' @keywords internal
#' @noRd
.dup_day_text <- function(d)
  sprintf("%d %s %d", as.integer(format(d, "%d")),
          month.name[as.integer(format(d, "%m"))], as.integer(format(d, "%Y")))

#' A time of day as the findings write it: hours and minutes ("04:00"), with
#' seconds only when they are not zero ("04:00:30").
#' @param sec Seconds since midnight.
#' @keywords internal
#' @noRd
.dup_time_text <- function(sec) {
  sec <- as.numeric(sec)
  h <- sec %/% 3600; m <- (sec %% 3600) %/% 60; s <- sec %% 60
  ifelse(is.na(sec), NA_character_,
         ifelse(s == 0, sprintf("%02d:%02d", as.integer(h), as.integer(m)),
                sprintf("%02d:%02d:%02d", as.integer(h), as.integer(m), as.integer(s))))
}

# The note added when the file gives no time of day for the measurements.
.DUP_NO_TIME <- "your file gives dates only, no time of day"

#' Where the measurements of a pair begin and end, as the findings word it. This
#' reads e.g., "from 13 June 2023 at 12:00 to 26 June 2023 at 19:00", or for one
#' day "on 7 November 2021 from 04:00 to 23:55". The ends are included. Hours
#' and minutes are shown, with seconds only when they are not zero. When the
#' file gives no time for these measurements (`*_sec` NA), only the days are
#' given, e.g., "from 13 June 2023 to 26 June 2023", followed by the note
#' .DUP_NO_TIME. For one day without a time the phrase is "on 7 November 2021",
#' with the same note.
#' @param first,last The first and last day (Date, NA when unknown).
#' @param first_sec,last_sec Their seconds of the day (NA when the file gives no time).
#' @return list(span, note): the phrase without its lead, and the note ("" when
#'   there is none); `span` is "" when a day is not known.
#' @keywords internal
#' @noRd
.dup_when_parts <- function(first, first_sec, last, last_sec) {
  unknown <- is.na(first) | is.na(last)
  timed <- !is.na(first_sec) & !is.na(last_sec)
  d1 <- ifelse(unknown, "", .dup_day_text(first)); d2 <- ifelse(unknown, "", .dup_day_text(last))
  t1 <- .dup_time_text(first_sec); t2 <- .dup_time_text(last_sec)
  same <- !unknown & first == last
  span <- ifelse(unknown, "",
          ifelse(timed,
            ifelse(same, sprintf("on %s from %s to %s", d1, t1, t2),
                   sprintf("from %s at %s to %s at %s", d1, t1, d2, t2)),
            ifelse(same, sprintf("on %s", d1), sprintf("from %s to %s", d1, d2))))
  list(span = span, note = ifelse(unknown | timed, "", .DUP_NO_TIME))
}

#' The phrase of .dup_when_parts with its note in brackets, behind `lead` (", "
#' in a pair's bullet, " " after a sentence), or "" when a day is not known.
#' @keywords internal
#' @noRd
.dup_when_phrase <- function(first, first_sec, last, last_sec, lead = " ") {
  w <- .dup_when_parts(first, first_sec, last, last_sec)
  ifelse(!nzchar(w$span), "",
         paste0(lead, w$span, ifelse(nzchar(w$note), paste0(" (", w$note, ")"), "")))
}

#' A first or last day and time for the review workbook's tab: "2023-06-13
#' 12:00", "2023-06-13 (date only)" when the file gives no time for these
#' measurements, "" when the day is not known.
#' @param day A Date. @param sec Seconds of the day, NA without a time.
#' @keywords internal
#' @noRd
.dup_when_cell <- function(day, sec)
  ifelse(is.na(day), "",
         ifelse(is.na(sec), paste0(format(day, "%Y-%m-%d"), " (date only)"),
                paste(format(day, "%Y-%m-%d"), .dup_time_text(sec))))

#' How much of each sensor's measurements the shared ones are: "These are all the
#' measurements of both sensors." when the shared measurements are all of both,
#' "These are all the measurements of B, and 33% of the 3,000 measurements of A."
#' when one series lies inside the other, and "These are 32% of the 1,000
#' measurements of A and 32% of the 1,000 measurements of B." otherwise.
#' @param na,nb The sensors as the finding names them.
#' @param shared How many measurements are shared.
#' @param n_a,n_b Each sensor's measurements.
#' @param each TRUE for the copied timeframe's bullet: when both sensors have
#'   the same number of measurements, "These are 32% of the 1,000 measurements
#'   of each sensor." The copied-series finding keeps the form with both sensors
#'   named.
#' @keywords internal
#' @noRd
.dup_share_text <- function(na, nb, shared, n_a, n_b, each = FALSE) {
  big <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
  whole_a <- shared >= n_a; whole_b <- shared >= n_b
  same <- isTRUE(each) & n_a == n_b
  ifelse(whole_a & whole_b, "These are all the measurements of both sensors.",
  ifelse(whole_a, sprintf("These are all the measurements of %s, and %s of the %s measurements of %s.",
                          na, .dup_pct(shared, n_b), big(n_b), nb),
  ifelse(whole_b, sprintf("These are all the measurements of %s, and %s of the %s measurements of %s.",
                          nb, .dup_pct(shared, n_a), big(n_a), na),
  ifelse(same, sprintf("These are %s of the %s measurements of each sensor.",
                       .dup_pct(shared, n_a), big(n_a)),
         sprintf("These are %s of the %s measurements of %s and %s of the %s measurements of %s.",
                 .dup_pct(shared, n_a), big(n_a), na, .dup_pct(shared, n_b), big(n_b), nb)))))
}

#' Builds the TS_DUPLICATE_SERIES findings for one dataset's sheets, and the
#' pairs the app asks the submitter about. The description lists every pair
#' with, for each sensor, its measurement and height from Metadata, which can
#' show the mix-up. "How to fix" has one line for each kind of pair found: a
#' copy, the same sensor entered twice (Metadata the same apart from the
#' identifier and meta_id), or two columns of one identifier.
#' A pair that the submitter confirmed is not a copy moves from the Critical
#' finding to a Major one with the same code. These pairs are in `not_copies`,
#' as keys that .dup_pairs_answered reads. The Major finding lists only those
#' pairs: two sensors under one snow cover can record the same values, and only
#' the submitter knows. The app asks per pair, since a file can hold a real copy
#' and such a pair at once. The other pairs stay Critical.
#' The two findings have their own texts (.dup_series_text). The Critical says
#' what we suspect for the kinds of pair it holds. The Major says that the
#' submitter confirmed the sensors recorded these values, in one list, with
#' nothing to change in the file.
#'
#' @param timeframe TRUE to add the pairs that share a timeframe of consecutive
#'   measurements and differ outside it (TS_DUPLICATE_TIMEFRAME, a Major finding
#'   of its own, validate_duplicate_timeframe.R): its row joins `flags`, its two
#'   rows per pair follow the others on `table`, and its marks join `marks`
#'   (with a `flag_code` column that says which finding a mark belongs to). The
#'   pipeline asks for them; the copied-series findings alone are the default.
#' @param id The dataset, for the record kept when the timeframe check stops
#'   with an error (check_errors.R).
#' @return A list: `flags`, the Critical row and the Major row (make_flag) for
#'   the pairs that have them, or NULL when there is no pair; and `question`,
#'   one entry per pair still Critical, for the app's question: its `key`
#'   (.dup_pair_key), the two sensors as the record names them (`a`, `b`) and
#'   the pair's bullet as the description gives it (`pair`, without the "• ");
#'   `marks`, what the review workbook marks on the Metadata rows
#'   (.dup_series_marks); and `table`, two rows per pair (one for each sensor)
#'   for the review workbook's "Identical measurements" tab.
#' @keywords internal
#' @noRd
.dup_series_findings <- function(sheets, not_copies = NULL, timeframe = FALSE,
                                 id = NULL) {
  tb <- .dup_series_table(sheets, chrono = isTRUE(timeframe))
  p <- .dup_series_pairs(sheets, tb = tb)
  res <- .dup_series_findings_of(sheets, p, not_copies)
  if (!isTRUE(timeframe)) return(res)
  # This adds the pairs that share only a timeframe (TS_DUPLICATE_TIMEFRAME, in
  # validate_duplicate_timeframe.R), found from the same series table and other
  # than the pairs found above. If that check fails, the copied-series findings
  # are kept and a CHECK_NOT_RUN finding is added for the timeframe check,
  # because a file counts as checked only when every check has run.
  st <- tryCatch(.dup_timeframe_findings(sheets, tb, p), error = function(e) {
    message("    copied timeframe check failed: ", conditionMessage(e))
    .note_check_error("duplicate_timeframe", id, e)
    # Said in the findings, not only on the console.
    list(flags = .check_not_run_flag("copied_timeframe", "RAW_DATA_IDENTIFIER"),
         table = NULL, marks = NULL)
  })
  .dup_merge_timeframe(res, st)
}

#' The copied-series findings for the pairs `p` (.dup_series_pairs), as
#' .dup_series_findings returns them.
#' @keywords internal
#' @noRd
.dup_series_findings_of <- function(sheets, p, not_copies = NULL) {
  none <- list(flags = NULL, question = list())
  if (!nrow(p)) return(none)
  mi <- grep("^metadata$", names(sheets), ignore.case = TRUE)[1]
  md <- if (!is.na(mi)) sheets[[mi]] else NULL
  # Two columns of one identifier are two sensors, never one entered twice.
  cols <- p$rdi_a == p$rdi_b
  twice <- !cols &
           mapply(function(a, b) isTRUE(.dup_meta_same(md, a, b)), p$rdi_a, p$rdi_b)
  several <- isTRUE(attr(p, "n_cols") > 1L) || length(unique(c(p$col_a, p$col_b))) > 1L
  name <- function(rdi, col) if (several) sprintf("%s, column %s", rdi, col) else rdi
  who <- function(rdi, col) sprintf("%s (%s)", name(rdi, col), .dup_sensor_words(md, rdi, col))
  big <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
  # Each pair's bullet says when the shared measurements were taken and how much
  # of each sensor's measurements they are: the whole series or a part of it. A
  # part is never rounded up to 100%. The copied-timeframe finding words these
  # parts the same way, with .dup_pct, .dup_when_phrase and .dup_share_text. A
  # bullet reads e.g., "1,000 measurements at the same times, all of them the
  # same in both sensors, from ... to ....", or "995 of them" when not all are
  # the same.
  pct <- .dup_pct
  when <- .dup_when_phrase(p$first, p$first_sec, p$last, p$last_sec, ", ")
  na <- name(p$rdi_a, p$col_a); nb <- name(p$rdi_b, p$col_b)
  share <- .dup_share_text(na, nb, p$overlap, p$n_a, p$n_b)
  # "On the same days" for a file that gives dates only, otherwise "at the same
  # times" (also when no day is known).
  at <- ifelse(!is.na(p$first) & is.na(p$first_sec), "on the same days", "at the same times")
  pairs <- sprintf("%s and %s: %s measurements %s, %s the same in both sensors%s. %s",
                   who(p$rdi_a, p$col_a), who(p$rdi_b, p$col_b), big(p$overlap), at,
                   ifelse(p$equal == p$overlap, "all of them", paste(big(p$equal), "of them")),
                   when, share)
  no <- .dup_pairs_answered(p, not_copies)
  kind <- ifelse(cols, "cols", ifelse(twice, "twice", "copy"))
  flag <- function(sel, severity) {
    found <- c(copy = any(sel & !cols & !twice), twice = any(sel & twice), cols = any(sel & cols))
    lead <- .dup_series_text(sum(sel), names(found)[found], severity)
    # Every pair is listed. The Critical lists them under a heading per kind
    # when it holds more than one, in the order of the advice lines; one kind
    # keeps its list without a heading. The Major keeps one list whatever the
    # kinds: the submitter confirmed none of them is a copy.
    heads <- c(copy = "Copied ({n}):", twice = "Entered twice ({n}):",
               cols = "Two columns of one identifier ({n}):")
    desc <- if (identical(severity, "MAJOR"))
      .bullet_groups(lead, list(.bullet_group("", pairs[sel])), cap = NULL)
    else .bullet_groups(lead, lapply(names(heads), function(k)
      .bullet_group(heads[[k]], pairs[sel & kind == k])), cap = NULL)
    # Where the measurements are, on a line of its own under the list: the "columns
    # named above" line when every pair listed is two columns of one identifier.
    desc <- paste(desc, .dup_where_line(cols[sel]), sep = "\n")
    # The submitter confirmed these pairs, so nothing needs changing: the
    # Major's advice is the single line defined above, without numbered advice
    # or a closing line.
    if (identical(severity, "MAJOR"))
      return(make_flag(severity, "TS_DUPLICATE_SERIES", "RAW_DATA_IDENTIFIER", desc,
                       .DUP_MAJOR_FIX))
    # The advice has one text for each kind of pair found, saying which sensor
    # it means. The two-columns text carries its label itself, so it gets no
    # prefix. After these texts come the contact line, which says whom to ask
    # when the sensors cannot be told apart, and then the way out for a pair
    # that is real, as the closing line, which is never numbered. One sensor
    # entered twice has no "which of the two recorded it" to find out, and
    # keeping either identifier is fine, so a finding that holds only that kind
    # has no contact line. The advice covers only the shared times: a sensor can
    # have measurements of its own at other times, which its Metadata row still
    # describes.
    advice <- .advice_lines(
      text = c(copy = .DUP_FIX_COPY, twice = .DUP_FIX_TWICE, cols = .DUP_FIX_COLS)[found],
      prefix = NA, about = "measurements",
      closing = c(if (any(found[c("copy", "cols")])) .dup_fix_contact(), .DUP_FIX_REVIEW))
    make_flag(severity, "TS_DUPLICATE_SERIES", "RAW_DATA_IDENTIFIER", desc, advice)
  }
  # The rows of the review workbook's "Identical measurements" tab: two rows per
  # pair, one for each sensor, both with the pair's number. Each row gives the
  # sensor's number of measurements, how many of them have the same value as the
  # other sensor's, what share of its measurements that is, and the day and time
  # of the first and last of those measurements, so they can be found in the
  # file. The count is of the measurements with the same value; it differs from
  # the count of times both sensors have a measurement only below 100%, and then
  # matches the mark. The sensor is named, and its Metadata row described, as in
  # the finding. "Pair" counts pairs of sensors; the "Timeframe" column is for
  # the copied timeframes and is empty here. The share is "100%" when the shared
  # measurements are all of the sensor's measurements, not "100% (all)".
  share_cell <- function(k, n) ifelse(k >= n, "100%", pct(k, n))
  pair_of <- rep(seq_len(nrow(p)), each = 2L)
  is_a <- rep(c(TRUE, FALSE), times = nrow(p))
  side <- function(a, b) ifelse(is_a, a[pair_of], b[pair_of])
  n_own <- side(p$n_a, p$n_b)
  table <- data.frame(
    Pair = pair_of,
    Finding = ifelse(no, .DUP_TABLE_SERIES_MAJOR, .DUP_TABLE_SERIES_CRITICAL)[pair_of],
    Timeframe = "",
    Raw_data_identifier = side(na, nb),
    `Measurement and height (Metadata)` = side(.dup_sensor_words(md, p$rdi_a, p$col_a),
                                               .dup_sensor_words(md, p$rdi_b, p$col_b)),
    `Its measurements` = n_own,
    `Same value as the other sensor` = p$equal[pair_of],
    `Share of its measurements` = share_cell(p$equal[pair_of], n_own),
    From = .dup_when_cell(p$first, p$first_sec)[pair_of],
    To = .dup_when_cell(p$last, p$last_sec)[pair_of],
    check.names = FALSE, stringsAsFactors = FALSE)
  list(flags = rbind(if (any(!no)) flag(!no, "CRITICAL"), if (any(no)) flag(no, "MAJOR")),
       table = table,
       question = lapply(which(!no), function(i) list(
         key = .dup_pair_key(p$rdi_a[i], p$col_a[i], p$rdi_b[i], p$col_b[i]),
         a = name(p$rdi_a[i], p$col_a[i]), b = name(p$rdi_b[i], p$col_b[i]),
         pair = pairs[i])),
       marks = .dup_series_marks(p$rdi_a, p$rdi_b, name(p$rdi_a, p$col_a), name(p$rdi_b, p$col_b),
                                 cols, ifelse(no, "MAJOR", "CRITICAL"),
                                 overlap = p$overlap, equal = p$equal,
                                 first = p$first, first_sec = p$first_sec,
                                 last = p$last, last_sec = p$last_sec,
                                 # The value columns tell the rows of a sensor
                                 # apart only in a file with several value
                                 # columns.
                                 col_a = if (several) p$col_a else rep(NA_character_, nrow(p)),
                                 col_b = if (several) p$col_b else rep(NA_character_, nrow(p))))
}

# The Finding column of the tab says which finding a pair belongs to and states
# the rule in words, e.g., "at 99% or more of the shared times" or "for part of
# the time only". The percentage is built from the check's own threshold
# (.DUP_MIN_EQUAL).
.DUP_PC <- paste0(format(round(100 * .DUP_MIN_EQUAL, 2), trim = TRUE), "%")
.DUP_TABLE_SERIES_CRITICAL <- paste0("TS_DUPLICATE_SERIES, Critical: the same value at ", .DUP_PC,
                                     " or more of the shared times")
.DUP_TABLE_SERIES_MAJOR    <- paste0("TS_DUPLICATE_SERIES, Major: the same value at ", .DUP_PC,
                                     " or more of the shared times; you confirmed both sensors ",
                                     "recorded it")
.DUP_TABLE_TIMEFRAME       <- "TS_DUPLICATE_TIMEFRAME, Major: the same value for part of the time only"

#' The marks that the review workbook puts on the Metadata rows of the pairs
#' (see .dup_series_locate_rows). Each sensor of each pair gets one text, at the
#' severity of the pair's finding. That is Major once the submitter has answered
#' that the sensors are not copies. The text reads e.g., "On the time series
#' sheet, '{a}' has the same value as '{b}' at all 1,000 times they both have a
#' measurement, from 1 June 2023 at 00:00 to 12 July 2023 at 15:00." A file that
#' gives dates only says days: "on all 400 days they both have a measurement,
#' from 1 January 2022 to 4 February 2023 (your file gives dates only, no time
#' of day)". The mark of a pair at Major also carries the answer: "...; you
#' confirmed on the Review tab that both sensors really recorded these values."
#' A mark names the period and the count of its own pair, so a sensor in two
#' pairs gets two marks. Both sides of a pair are marked, each naming the other.
#' Where the file has a column per sensor, a mark goes on the Metadata rows of
#' its own sensor (.dup_row_finder), not on the identifier's other sensors that
#' are not in the pair. Two columns of one identifier whose Metadata rows cannot
#' be told apart are a single row, which is marked once, with the first column
#' naming the second. The second column's mark (`twin`) is then left out. The
#' sensors are named as the finding names them ("X, column c" where a file has
#' several value columns).
#' @param rdi_a,rdi_b   The identifiers of each pair (whose Metadata rows are marked).
#' @param name_a,name_b The sensors of each pair as the finding names them.
#' @param cols          TRUE for a pair of two columns of one identifier.
#' @param severity      The severity of each pair's finding.
#' @param overlap,equal The times both sensors of each pair have a measurement,
#'   and how many of them hold the same value.
#' @param first,first_sec,last,last_sec Where the pair's measurements begin and
#'   end (.dup_span).
#' @param col_a,col_b   The value column of each side, NA for a file with one
#'   value column (every row of the identifier is then the sensor's).
#' @return A data.frame (rdi, text, severity, col, twin), one row per mark, in
#'   the order the pairs come; NULL without a pair.
#' @keywords internal
#' @noRd
.dup_series_marks <- function(rdi_a, rdi_b, name_a, name_b, cols, severity,
                              overlap, equal, first, first_sec, last, last_sec,
                              col_a = rep(NA_character_, length(rdi_a)), col_b = col_a) {
  if (!length(rdi_a)) return(NULL)
  big <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
  when <- .dup_when_phrase(first, first_sec, last, last_sec, ", ")
  times <- ifelse(equal == overlap, paste("all", big(overlap)),
                  sprintf("%s of the %s", big(equal), big(overlap)))
  # The answer is in a confirmed pair's mark: the mark of a pair at Major says the
  # submitter confirmed it.
  answer <- ifelse(severity == "MAJOR",
                   "; you confirmed on the Review tab that both sensors really recorded these values", "")
  # A file that gives dates only has days, not times: "on all 400 days they both
  # have a measurement, from 1 January 2022 to 4 February 2023 (your file gives
  # dates only, no time of day)". The same condition as the bullet's "on the same
  # days".
  dates_only <- !is.na(first) & is.na(first_sec)
  mark <- function(from, to)
    sprintf("On the time series sheet, '%s' has the same value as '%s' %s %s %s they both have a measurement%s%s.",
            from, to, ifelse(dates_only, "on", "at"), times,
            ifelse(dates_only, "days", "times"), when, answer)
  i <- seq_along(rdi_a)
  e <- rbind(data.frame(i = i, rdi = rdi_a, text = mark(name_a, name_b), col = col_a,
                        severity = severity, twin = FALSE, stringsAsFactors = FALSE),
             data.frame(i = i, rdi = rdi_b, text = mark(name_b, name_a), col = col_b,
                        severity = severity, twin = cols, stringsAsFactors = FALSE))
  e <- e[order(e$i), , drop = FALSE]
  data.frame(rdi = e$rdi, text = e$text, severity = e$severity, col = e$col, twin = e$twin,
             stringsAsFactors = FALSE)
}

#' Marks the Metadata rows of the pairs that TS_DUPLICATE_SERIES and
#' TS_DUPLICATE_TIMEFRAME found, in the same way as the crossref findings mark
#' theirs (.crossref_locate_rows). Every row of the Metadata sheet as submitted
#' (`sheets_orig`, which the workbook writes) whose Raw_data_identifier is in a
#' pair gets one per-row record, and a repeated identifier marks all its rows.
#' In a file with a column per sensor, only the rows of the pair's own sensor
#' are marked, where Metadata says which row is which (.dup_row_finder).
#' The finding itself stays recorded on the timeseries sheet, like every other
#' timeseries finding: the Summary lists it as Sheet TIMESERIES, Sheet-level.
#' The marks only put its text on the Metadata rows (the `_FLAGS_` column) and
#' do not make a Summary row of their own (.build_summary_df leaves out the
#' records of .DUP_FLAG_CODES that have a row).
#' @param id          Dataset identifier.
#' @param part        The dataset's per-row records from the time series channel.
#' @param marks       .dup_series_marks(), kept on the validator's result.
#' @param sheets_orig The dataset's sheets as submitted.
#' @return `part` with the marks added.
#' @keywords internal
#' @noRd
.dup_series_locate_rows <- function(id, part, marks, sheets_orig) {
  if (is.null(marks) || !nrow(marks) || is.null(sheets_orig)) return(part)
  mn <- grep("^metadata$", names(sheets_orig), ignore.case = TRUE, value = TRUE)[1]
  if (is.na(mn)) return(part)
  md <- sheets_orig[[mn]]
  rc <- find_rdi_col(md)
  if (is.na(rc)) return(part)
  ids <- trimws(as.character(md[[rc]]))
  find <- .dup_row_finder(md, ids)
  mcol  <- if ("col" %in% names(marks)) marks$col else rep(NA_character_, nrow(marks))
  mtwin <- if ("twin" %in% names(marks)) marks$twin else rep(FALSE, nrow(marks))
  # Which finding a mark belongs to: the copied timeframes' marks
  # (.dup_merge_timeframe) say so; every other mark is the copied series'.
  mcode <- if ("flag_code" %in% names(marks)) marks$flag_code
           else rep("TS_DUPLICATE_SERIES", nrow(marks))
  found <- lapply(seq_len(nrow(marks)), function(k) {
    # The rows of the mark's own sensor where Metadata tells the columns apart; a
    # sensor's other rows are not in the pair. Otherwise every row of the
    # identifier, as a repeated identifier marks all its rows.
    f <- if (is.na(mcol[k])) NULL else find(marks$rdi[k], mcol[k])
    hit <- if (is.null(f)) which(ids == trimws(marks$rdi[k])) else f$rows
    # The second of two columns of one identifier is a mark of its own only on
    # a row of its own; where the rows cannot be told apart the first column's
    # mark is the one mark on the identifier's rows.
    if (isTRUE(mtwin[k]) && !isTRUE(f$specific)) return(NULL)
    if (!length(hit)) return(NULL)
    data.frame(identifier = id, sheet = mn, row = hit, column = rc,
               flag_code = mcode[k], severity = marks$severity[k],
               detail = marks$text[k], stringsAsFactors = FALSE)
  })
  rows <- do.call(rbind, found)
  if (is.null(rows) || !nrow(rows)) return(part)
  rbind(part, rows[, names(part), drop = FALSE])
}

# The findings whose marks sit on the Metadata rows while the finding itself is
# recorded on the time series sheet: a per-row record of these codes is a mark,
# not a finding of its own, in the review workbook's Summary.
.DUP_FLAG_CODES <- c("TS_DUPLICATE_SERIES", "TS_DUPLICATE_TIMEFRAME")

#' The TS_DUPLICATE_SERIES rows alone (.dup_series_findings), or NULL.
#' @keywords internal
#' @noRd
.dup_series_flag <- function(sheets, not_copies = NULL)
  .dup_series_findings(sheets, not_copies)$flags
