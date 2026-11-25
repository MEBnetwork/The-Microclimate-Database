# =============================================================================
# Two sensors with the same measurements for part of the time
# =============================================================================
# This file raises TS_DUPLICATE_TIMEFRAME, a Major finding: two sensors have the
# same measurements at the same times for a run of consecutive measurements.
# TS_DUPLICATE_SERIES (validate_duplicate_series.R) finds two series that are
# equal at nearly every time they share, so it misses a copy of only part of a
# series inside a longer overlap. Two separate sensors almost never record the
# same run, so finding one under two sensors points to a copy.
#
# A run of consecutive shared timestamps on which the two series are equal is a
# copied timeframe when it has:
#   - at least 200 measurements (.TIMEFRAME_MIN_RUN),
#   - at least 20 different values (.TIMEFRAME_MIN_DISTINCT),
#   - at least 100 measurements that differ from the run's most common value,
#   - that most common value on no more than half of the run.
# These numbers were set so that the check gave no false alarm on the
# submissions we had at the time.
# The last three conditions keep out a stuck sensor, snow cover and saturation,
# which sit on one value for as long as the weather lasts. Every run of a pair
# is judged by the rule, and every run that passes is reported, not only the
# longest. Otherwise, a long flat run in snow, which fails the rule, could hide
# a copy elsewhere in the same pair, and the submitter would learn of the next
# copied timeframe only after fixing the file and uploading it again.
#
# Two kinds of pair are not checked. A pair in which exactly one sensor is a dew
# point is left out, because a dew point equals the air temperature whenever the
# air is saturated, and no run length tells such a run apart from a copy. A
# sensor counts as a dew point when "dew" appears in its measurement or height
# in Metadata (.dup_sensor_words), so a dew point under another name is not
# recognised. A pair that TS_DUPLICATE_SERIES already reports, or whose two
# series are in one group of such pairs (.dup_groups), is left to that finding.
#
# A run ends at a gap in either sensor. A gap is a step between two of a
# sensor's own measurements that is longer than 24 times that sensor's median
# step (.COPIED_RUN_GAP_STEPS). Without this, a run could continue across a gap
# of weeks in one sensor and be reported as ending weeks too late (e.g., on 12
# January instead of 10 November). The gaps are found in each sensor's own
# measurements, not in the times the two share, because those follow the slower
# sensor, and a hole that is long for the faster one can look short there. Each
# piece that a gap cuts off is judged by the rule on its own, so a piece shorter
# than the minimum is dropped.
#
# The plots of the copied pairs find gaps with the same function
# (.copied_segments in copied_plots.R), but at 3 steps. This check uses 24,
# because at 3 a copy into a sensor with many short holes would be cut into
# pieces too short to pass (e.g., copies of about 700 measurements in series
# with 50 or more holes of 16 hours). With 24 such a run stays one timeframe,
# which the plot then shades in several blocks.
#
# Only measurements with a valid date count: YEAR, MONTH and DAY must form a
# valid date and TIME, when written, must be readable, by the same reading the
# date and time checks use (.dup_stamp_keys). Rows that cannot be read are left
# out and keep their own findings (TS_DATE_USABILITY, TS_TIME_UNPARSEABLE). In a
# file that has times, a row without a time is left out as well, because it
# cannot be put in time order; a file without times (daily data) is ordered by
# day. A left-out row inside a copied timeframe does not break it unless it
# leaves a gap, and every count in the finding is of the counted measurements
# only.
#
# Cost: comparing every pair in full would take time that grows with the square
# of the number of sensors, as for the copied series. So the check first picks
# candidate pairs, and only those are compared in full. A candidate pair shares
# at least one window: 50 consecutive measurements of one series
# (.TIMEFRAME_WINDOW) that start at a place in time order that is a multiple of
# 25 (.TIMEFRAME_ANCHOR). The place of a timestamp is its rank among all the
# readable timestamps of the dataset. A window whose measurements change by no
# more than 0.0001 from one to the next (.TIMEFRAME_FLAT_STEP) is dropped,
# because a stuck sensor would share its window with every other sensor in that
# state.
#
# Each window gets a key of two sums: the sum of its measurements, each rounded
# to 4 decimals, and the same sum weighted by each measurement's place in time
# order (taken modulo 8191, plus 1, so that the sums stay exact whole numbers).
# Two series whose windows start at the same place and have the same key share
# that window. Two different windows can share a key by chance; the full
# comparison of each candidate sorts that out. A key held by more than 25 series
# (.TIMEFRAME_MAX_GROUP) links the first series to each of the others instead of
# every pair, so that a large group gives one candidate pair per series.
#
# When a file has more than 30,000 candidate pairs (.TIMEFRAME_MAX_CANDIDATES),
# only the 30,000 that share the most windows are compared. This is one of the
# limits set for the current server. The file then also gets the Critical
# TS_DUPLICATE_TIMEFRAME_NOT_RUN, which blocks the submission because the file
# has not been fully checked.
#
# Two windows share a key only when both series have their measurements at the
# same places in time order, so a copy between two sensors that record at
# different rates during the copied timeframe is not found.
# TODO: Improve the search so that it also finds such a copy.

# The limits for a run of equal measurements (the rule at the top of this file).
# They are its length, its number of different values, its number of
# measurements that differ from its most common value, and the share that value
# may have.
.TIMEFRAME_MIN_RUN      <- 200L
.TIMEFRAME_MIN_DISTINCT <- 20L
.TIMEFRAME_MIN_APART    <- 100L
.TIMEFRAME_MAX_MODE     <- 0.5
# The settings of the search for candidate pairs:
# - the number of measurements per window
# - the spacing of window starts, in time order
# - the most series that may share a window before it is linked as a star. This
#   has its own constant, set to the same 25 as .DUP_MAX_GROUP in the
#   copied-series search, where a sampled value held by more series than that is
#   not counted.
# - the largest step in a window that still counts as "no change"
# - the most candidate pairs compared in full in a dataset. Beyond that, only
#   the pairs sharing the most windows are compared, and the check says so
#   (.dup_timeframe_not_run_flag).
.TIMEFRAME_WINDOW         <- 50L
.TIMEFRAME_ANCHOR         <- 25L
.TIMEFRAME_MAX_GROUP      <- 25L
.TIMEFRAME_FLAT_STEP      <- 1e-4
.TIMEFRAME_MAX_CANDIDATES <- 30000L
# A run of equal measurements ends where either sensor has a step between two of
# its own consecutive measurements that is longer than this many times its
# median step. This is, e.g., 24 hours for an hourly sensor, 6 hours at 15
# minutes and 4 days at 4-hourly. The plots of the copied pairs break a line at
# 3 steps (.COPIED_GAP_STEPS), so a timeframe with a few short holes is shaded
# in several blocks.
.COPIED_RUN_GAP_STEPS     <- 24

#' The fingerprint of each window of WINDOW consecutive measurements
#' (.TIMEFRAME_WINDOW), for the windows that start at the rows in `anchor`. It
#' is a pair of sums: the measurements added up (rounded to four decimals), and
#' the same measurements each multiplied by its place in time order (modulo
#' 8191, plus 1) before adding. Two windows with the same measurements at the
#' same places give the same pair, to the last digit, because the sums are
#' integers below 2^53 added by an exact rolling sum. Two windows that differ
#' share the pair only by coincidence, which the full comparison later rules
#' out.
#' @param ch,val The place in time order and the measurement of every row of the
#'   series table.
#' @param anchor The rows where a window starts.
#' @return list(f1, f2), one value per anchor.
#' @keywords internal
#' @noRd
.timeframe_fingerprints <- function(ch, val, anchor) {
  K <- .TIMEFRAME_WINDOW
  v <- round(val * 1e4)
  v[!is.finite(v)] <- 0
  f1 <- data.table::frollsum(v, K, algo = "exact", align = "left")[anchor]
  v <- v * ((ch %% 8191L) + 1L)
  f2 <- data.table::frollsum(v, K, algo = "exact", align = "left")[anchor]
  list(f1 = f1, f2 = f2)
}

#' The pairs of series that share a window of consecutive measurements.
#' @param s A data.table (sr, ch, val) keyed on sr and ch: a series id, the place
#'   of the timestamp in time order and the measurement.
#' @return A data.table (sra, srb, n_win), sra < srb: the windows each pair shares.
#' @keywords internal
#' @noRd
.timeframe_candidates <- function(s) {
  none <- data.table::data.table(sra = integer(0), srb = integer(0), n_win = integer(0))
  K <- .TIMEFRAME_WINDOW
  n_by <- s[, list(n = .N), by = "sr"]
  nser <- rep(n_by$n, n_by$n)
  pos <- sequence(n_by$n)
  # Windows of K measurements of one series that start on an anchor place.
  anchor <- which(pos + K - 1L <= nser & s$ch %% .TIMEFRAME_ANCHOR == 0L)
  rm(nser, pos)
  if (!length(anchor)) return(none)
  # Windows with no step above .TIMEFRAME_FLAT_STEP (practically one value) are
  # dropped: a stuck sensor, or a sensor idle in the snow, would share such a
  # window with every other sensor in that state.
  d <- abs(diff(s$val))
  cum <- cumsum(c(0L, as.integer(is.na(d) | d > .TIMEFRAME_FLAT_STEP)))
  rm(d)
  anchor <- anchor[cum[anchor + K - 1L] - cum[anchor] > 0L]
  rm(cum)
  if (!length(anchor)) return(none)
  fp <- .timeframe_fingerprints(s$ch, s$val, anchor)
  w <- data.table::data.table(sr = s$sr[anchor], ch0 = s$ch[anchor], f1 = fp$f1, f2 = fp$f2)
  rm(fp)
  w[, g := .GRP, by = c("ch0", "f1", "f2")]
  w[, ng := .N, by = "g"]
  w <- w[w$ng >= 2L]
  if (!nrow(w)) return(none)
  parts <- list()
  small <- w[w$ng <= .TIMEFRAME_MAX_GROUP, c("sr", "g")]
  if (nrow(small)) {
    pr <- small[small, on = "g", allow.cartesian = TRUE, nomatch = NULL]
    pr <- pr[pr$sr < pr$i.sr]
    if (nrow(pr)) parts[[1L]] <- pr[, list(n_win = .N), by = c("sr", "i.sr")]
  }
  # A window held by more series than the limit above is linked as a star: its
  # first series is paired with each of the others, instead of every pair among
  # them.
  big <- w[w$ng > .TIMEFRAME_MAX_GROUP, c("sr", "g")]
  if (nrow(big)) {
    big[, ctr := min(sr), by = "g"]
    bp <- big[big$sr != big$ctr]
    if (nrow(bp)) {
      bp <- bp[, list(n_win = .N), by = c("ctr", "sr")]
      data.table::setnames(bp, c("ctr", "sr"), c("sr", "i.sr"))
      parts[[length(parts) + 1L]] <- bp[, c("sr", "i.sr", "n_win"), with = FALSE]
    }
  }
  if (!length(parts)) return(none)
  pp <- data.table::rbindlist(parts)
  pp <- pp[, list(n_win = sum(n_win)), by = c("sr", "i.sr")]
  data.table::setnames(pp, c("sr", "i.sr"), c("sra", "srb"))
  pp[, c("sra", "srb", "n_win"), with = FALSE]
}

#' Joins nodes into groups through edges: `a[i]` and `b[i]` are the two ends of
#' edge i, and nodes connected through edges end up in the same group. Returns a
#' data.frame (node, group).
#' @keywords internal
#' @noRd
.dup_groups <- function(a, b) {
  nodes <- sort(unique(c(a, b)))
  parent <- seq_along(nodes)
  find <- function(i) {
    while (parent[i] != i) { parent[i] <<- parent[parent[i]]; i <- parent[i] }
    i
  }
  ia <- match(a, nodes); ib <- match(b, nodes)
  for (k in seq_along(ia)) {
    ra <- find(ia[k]); rb <- find(ib[k])
    if (ra != rb) parent[rb] <- ra
  }
  data.frame(node = nodes, group = vapply(seq_along(nodes), find, integer(1)))
}

#' Every run of consecutive shared timestamps on which two series are equal and
#' that counts as a copied timeframe (the rule at the top of this file), in time
#' order. A run ends where either series has a gap: two shared timestamps in a
#' row that lie in different stretches of either series (`stretch`, from
#' .copied_segments) are not consecutive.
#' @param s The series table (sr, ch, val), keyed on sr and ch.
#' @param sra,srb The two series.
#' @param stretch A function of a series that gives the stretch (an integer, 1 for
#'   the first in time) each of its measurements in `s` belongs to.
#' @return list(runs, n_a, n_b, shared, equal), or NULL when no run passes. `runs`
#'   is a matrix (len, first_ch, last_ch), one row per run; `shared` is how many
#'   timestamps the two series share and `equal` how many of them hold the same
#'   value.
#' @keywords internal
#' @noRd
.timeframe_pair_runs <- function(s, sra, srb, stretch) {
  a <- s[list(sra), c("ch", "val")]
  b <- s[list(srb), c("ch", "val")]
  m <- a[b, on = "ch", nomatch = NULL]
  if (nrow(m) < .TIMEFRAME_MIN_RUN) return(NULL)
  eqv <- m$val == m$i.val
  if (sum(eqv) < .TIMEFRAME_MIN_RUN) return(NULL)
  # Cutting a run at a gap only makes it shorter: with no run of the minimum length
  # in a row there is nothing to cut, and the stretches are not looked at.
  r <- rle(eqv)
  if (!any(r$values & r$lengths >= .TIMEFRAME_MIN_RUN)) return(NULL)
  seg_a <- stretch(sra)[match(m$ch, a$ch)]
  seg_b <- stretch(srb)[match(m$ch, b$ch)]
  # A run starts where the equality changes or where either series starts a new
  # stretch; its length is the distance to the next start.
  n <- length(eqv)
  starts <- which(c(TRUE, eqv[-1L] != eqv[-n] | seg_a[-1L] != seg_a[-n] | seg_b[-1L] != seg_b[-n]))
  lens <- diff(c(starts, n + 1L))
  long <- which(eqv[starts] & lens >= .TIMEFRAME_MIN_RUN)
  runs <- list()
  for (k in long) {
    st <- starts[k]; en <- st + lens[k] - 1L
    rv <- m$val[st:en]
    len <- en - st + 1L
    top <- max(tabulate(match(rv, unique(rv))))
    if (data.table::uniqueN(rv) < .TIMEFRAME_MIN_DISTINCT || len - top < .TIMEFRAME_MIN_APART ||
        top / len > .TIMEFRAME_MAX_MODE) next
    runs[[length(runs) + 1L]] <- c(len = len, first_ch = m$ch[st], last_ch = m$ch[en])
  }
  if (!length(runs)) return(NULL)
  list(runs = do.call(rbind, runs), n_a = nrow(a), n_b = nrow(b), shared = nrow(m),
       equal = sum(eqv))
}

#' Which of the runs to list when several sensors share one timeframe. A group
#' of sensors that all have that timeframe is listed once per member, each
#' against the group's first sensor in the file, however large the group. A pair
#' of two other members is left out when the group's first sensor has the
#' timeframe with both of them, because that pair follows from those two. A pair
#' stays when it is not in a group. It also stays when the first sensor does not
#' share the timeframe with both of its sensors, e.g., a sensor outside a group
#' of copied series that shares the timeframe with two sensors of the group.
#' @param sra,srb The two series of each run, sra < srb.
#' @param key The timeframe of each run (its first and last place in time).
#' @return A logical vector: TRUE for a run to list.
#' @keywords internal
#' @noRd
.timeframe_listed <- function(sra, srb, key) {
  keep <- rep(TRUE, length(sra))
  for (idx in split(seq_along(sra), key)) {
    if (length(idx) < 3L) next
    a <- sra[idx]; b <- srb[idx]
    g <- .dup_groups(a, b)
    comp <- g$group[match(a, g$node)]
    for (cg in unique(comp)) {
      e <- which(comp == cg)
      f <- min(a[e])
      with_first <- b[e][a[e] == f]
      drop <- e[a[e] != f & a[e] %in% with_first & b[e] %in% with_first]
      keep[idx[drop]] <- FALSE
    }
  }
  keep
}

#' The copied timeframes in a dataset, for pairs of series that are not copied
#' series. Returns a data.frame with one row per timeframe (a pair with several
#' timeframes has a row for each), and zero rows when there is none. Its
#' columns:
#' - rdi_a, col_a, rdi_b, col_b: the identifier and value column of each sensor
#' - run: the measurements in the timeframe; n_a, n_b: each sensor's
#'   measurements with a valid date
#' - shared: the times the two share; equal: how many of them hold the same
#'   value
#' - first, last: the day the timeframe begins and ends; first_sec, last_sec:
#'   the second of the day, NA when the file gives no time
#' The attribute `capped` is c(total, used) when the file had more candidate
#' pairs than .TIMEFRAME_MAX_CANDIDATES and only `used` of them were compared.
#' @param tb The series table made with `chrono = TRUE` (.dup_series_table).
#' @param copied The copied-series pairs (.dup_series_pairs): they and the pairs
#'   inside a group of them are left to that finding.
#' @param md The Metadata sheet, which says which sensor is a dew point.
#' @keywords internal
#' @noRd
.dup_timeframe_pairs <- function(tb, copied, md = NULL) {
  capped <- NULL
  none <- data.frame(rdi_a = character(0), col_a = character(0),
                     rdi_b = character(0), col_b = character(0),
                     run = integer(0), n_a = integer(0), n_b = integer(0),
                     shared = integer(0), equal = integer(0),
                     first = as.Date(character(0)), first_sec = numeric(0),
                     last = as.Date(character(0)), last_sec = numeric(0),
                     stringsAsFactors = FALSE)
  done <- function(x) { attr(x, "capped") <- capped; x }
  if (is.null(tb) || is.null(tb$rank)) return(done(none))
  # Only the measurements with a readable date and time (tb$rank is NA for the
  # others), and a run of .TIMEFRAME_MIN_RUN needs that many in each series.
  rk <- tb$rank[tb$s$sid]
  sel <- !is.na(rk)
  n_ser <- tb$s[sel, list(n = .N), by = "sr"]
  keep <- n_ser$sr[n_ser$n >= .TIMEFRAME_MIN_RUN]
  if (length(keep) < 2L) return(done(none))
  sel <- sel & tb$s$sr %in% keep
  s <- data.table::data.table(sr = tb$s$sr[sel], ch = rk[sel], val = tb$s$val[sel])
  rm(sel, rk)
  data.table::setkeyv(s, c("sr", "ch"))
  # Two timestamps that are the same instant written in two ways share one
  # place. If a series has two different measurements at that place, the series
  # says nothing there; if it has the same measurement twice, it keeps it once.
  if (anyDuplicated(s, by = c("sr", "ch"))) {
    ext <- s[, list(mn = min(val), mx = max(val)), by = c("sr", "ch")]
    ext <- ext[ext$mn == ext$mx]
    s <- ext[, list(sr, ch, val = mn)]
    data.table::setkeyv(s, c("sr", "ch"))
  }
  cand <- .timeframe_candidates(s)
  if (!nrow(cand)) return(done(none))
  # Pairs that are already copied series are left out. So are pairs of two
  # series from one group of copied series: such a pair can be missing from the
  # copied-series list (e.g., a group of more than 25 identical series is paired
  # only with its first series), and it is left to that finding as well.
  if (nrow(copied)) {
    key <- function(rdi, col) paste(rdi, col, sep = "\u001f")
    sr_of <- function(rdi, col)
      tb$series$sr[match(key(rdi, col), key(tb$series$rdi, tb$series$col))]
    g <- .dup_groups(sr_of(copied$rdi_a, copied$col_a), sr_of(copied$rdi_b, copied$col_b))
    ga <- g$group[match(cand$sra, g$node)]; gb <- g$group[match(cand$srb, g$node)]
    cand <- cand[is.na(ga) | is.na(gb) | ga != gb]
    if (!nrow(cand)) return(done(none))
  }
  # No silent cap: the pairs that share the most windows are compared, and the
  # file says how many were not.
  if (nrow(cand) > .TIMEFRAME_MAX_CANDIDATES) {
    capped <- c(total = nrow(cand), used = .TIMEFRAME_MAX_CANDIDATES)
    cand <- cand[order(-cand$n_win)][seq_len(.TIMEFRAME_MAX_CANDIDATES)]
  }
  # In the order the sensors come in the file, as the copied series are listed.
  cand <- cand[order(cand$sra, cand$srb)]
  # The gaps of a series (found by .copied_segments, on the times in seconds)
  # are steps longer than .COPIED_RUN_GAP_STEPS times the series' own median
  # step. Each series has its own gaps, not the pair's shared ones. When one
  # sensor has a hole and the other samples less often, the shared times show no
  # hole, but a run must still not continue across it. The gaps of a series are
  # worked out when a pair containing it has a run to cut, and once for each
  # series.
  at <- sort(unique(tb$tkey[!is.na(tb$tkey)]))
  day <- at %/% 1e5
  ud <- unique(day)
  secs <- as.numeric(.dup_key_date(ud))[match(day, ud)] * 86400 + at %% 1e5
  rm(day, ud)
  made <- new.env()
  stretch <- function(ser_id) {
    key <- as.character(ser_id)
    if (is.null(made[[key]]))
      made[[key]] <- .copied_segments(secs[s[list(ser_id), ch]], .COPIED_RUN_GAP_STEPS)
    made[[key]]
  }
  res <- lapply(seq_len(nrow(cand)),
                function(i) .timeframe_pair_runs(s, cand$sra[i], cand$srb[i], stretch))
  hit <- which(!vapply(res, is.null, logical(1)))
  if (!length(hit)) return(done(none))
  ser <- function(sr, v) tb$series[[v]][match(sr, tb$series$sr)]
  pr <- data.frame(
    sra = cand$sra[hit], srb = cand$srb[hit],
    rdi_a = ser(cand$sra[hit], "rdi"), col_a = ser(cand$sra[hit], "col"),
    rdi_b = ser(cand$srb[hit], "rdi"), col_b = ser(cand$srb[hit], "col"),
    n_a = vapply(res[hit], function(r) as.integer(r$n_a), integer(1)),
    n_b = vapply(res[hit], function(r) as.integer(r$n_b), integer(1)),
    shared = vapply(res[hit], function(r) as.integer(r$shared), integer(1)),
    equal = vapply(res[hit], function(r) as.integer(r$equal), integer(1)),
    n_runs = vapply(res[hit], function(r) nrow(r$runs), integer(1)),
    stringsAsFactors = FALSE)
  # A pair of a dew point and another measurement is left out: the two are equal
  # whenever the air is saturated, for as long as that lasts, and the scan found
  # no run length that tells this apart from a copy. Only the Metadata tells
  # whether one of the two is a dew point.
  w <- .dup_sensor_words(md, c(pr$rdi_a, pr$rdi_b), c(pr$col_a, pr$col_b))
  dew <- grepl("dew", tolower(w), fixed = TRUE)
  is_dew <- dew[seq_len(nrow(pr))] != dew[nrow(pr) + seq_len(nrow(pr))]
  if (all(is_dew)) return(done(none))
  pr <- pr[!is_dew, , drop = FALSE]
  res <- res[hit][!is_dew]
  # One row for each timeframe of each pair.
  out <- pr[rep(seq_len(nrow(pr)), pr$n_runs), , drop = FALSE]
  rr <- do.call(rbind, lapply(res, function(r) r$runs))
  out$run <- as.integer(rr[, "len"])
  out$first_ch <- as.integer(rr[, "first_ch"]); out$last_ch <- as.integer(rr[, "last_ch"])
  # A group of sensors that share one timeframe is listed once per member.
  listed <- .timeframe_listed(out$sra, out$srb, paste(out$first_ch, out$last_ch))
  out <- out[listed, , drop = FALSE]
  out <- out[order(out$sra, out$srb, out$first_ch), , drop = FALSE]
  # Where each timeframe begins and ends: the readable time of its first and last
  # place in time order.
  k1 <- at[out$first_ch]; k2 <- at[out$last_ch]
  out$first <- .dup_key_date(k1 %/% 1e5)
  out$last <- .dup_key_date(k2 %/% 1e5)
  out$first_sec <- if (isTRUE(tb$has_time)) k1 %% 1e5 else rep(NA_real_, nrow(out))
  out$last_sec <- if (isTRUE(tb$has_time)) k2 %% 1e5 else rep(NA_real_, nrow(out))
  out <- out[, names(none), drop = FALSE]
  rownames(out) <- NULL
  attr(out, "n_cols") <- length(unique(tb$series$col))
  done(out)
}

# The texts of the finding. The opening sentence says what separates this
# finding from TS_DUPLICATE_SERIES: the two sensors have the same measurements
# for part of the time only, and their values differ at the other shared times.
# For one pair it gives that sentence, and for several pairs it gives the number
# of pairs and goes on with "at the other shared times of each pair, the two
# sensors' values differ"; the suspicion sentence then says "in each pair". When
# there are more timeframes than pairs, it adds "in {m} timeframes", m being all
# the timeframes. Two columns of one identifier get their own suspicion
# sentences.
.TIMEFRAME_SPLIT      <- "at their other shared times, their values differ"
.TIMEFRAME_SPLIT_EACH <- "at the other shared times of each pair, the two sensors' values differ"
# The most timeframes of a pair that are listed on a line each under the pair. A
# pair with more timeframes gets one line that gives the period they cover.
.TIMEFRAME_LIST_MAX   <- 3L
.timeframe_opening <- function(n_pairs, n_frames, cols = c("none", "all", "some")) {
  cols <- match.arg(cols)
  big <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
  each <- n_pairs > 1L
  in_m <- if (n_frames > n_pairs) paste0(", in ", big(n_frames), " timeframes") else ""
  first <- if (!each)
    paste0("For part of the time only, two sensors have exactly the same measurements", in_m,
           "; ", .TIMEFRAME_SPLIT, ".")
  else paste0("For part of the time only, ", big(n_pairs), " pairs of sensors have exactly the ",
              "same measurements", in_m, "; ", .TIMEFRAME_SPLIT_EACH, ".")
  what <- switch(cols,
    none = "part of one sensor's measurements was copied under the Raw_data_identifier of the other",
    all  = paste("part of the measurements of one column was copied into another column of the",
                 "same Raw_data_identifier"),
    some = paste("part of one sensor's measurements was copied under the Raw_data_identifier, or",
                 "into the column, of the other"))
  suspect <- paste0("We suspect that", if (each) ", in each pair," else "", " ", what,
                    ", but we cannot be certain.")
  paste(first, suspect,
        paste0("Please check the following ", if (n_frames == 1L) "timeframe" else "timeframes", ":"))
}
# The advice shown with the finding; the flag glossary uses the same text. Its
# sentence "If its own measurements are unavailable" uses the wording of the
# copied-series advice (.DUP_FIX_COPY).
.TIMEFRAME_FIX <- paste(
  "Please find out whether one of the two sensors recorded these measurements and the other holds",
  "a copy of them, for example by comparing them with the original data file of each logger. If",
  "so, keep the measurements under the sensor that recorded them, and replace the copied",
  "measurements of the other sensor with its own measurements for those times. If its own",
  "measurements are unavailable, remove only the copied measurements, and keep the rest of its",
  "measurements and its Metadata row. If both sensors really recorded these values, you can leave",
  "them as they are: this finding does not block the submission, and there is nothing to answer for",
  "it.")
# Text: the advice when every pair is two columns of one identifier.
.TIMEFRAME_FIX_COLS <- paste(
  "Please find out whether one of the two columns holds a copy of the other's measurements, for",
  "example by comparing them with the original data file of the logger. If so, replace the copied",
  "measurements in that column with its own measurements for those times. If its own measurements",
  "are unavailable, remove only the copied ones, and keep the rest of the column and its Metadata",
  "row. If both sensors really recorded these values, you can leave them as they are: this finding",
  "does not block the submission, and there is nothing to answer for it.")

# The note for a file with more candidate pairs than the check compares in one
# run. A file is fully checked only when every check has run, so this finding is
# Critical and blocks the submission. It asks the submitter to contact the MDB
# team and gives the run's reference from .mdb_run_reference(). The reference is
# left out where there is none, as in a batch run (see .timeframe_not_run_fix).
# A check that stops with an error is a different finding, CHECK_NOT_RUN
# (check_not_run.R), which names the check. The card shows only this text.
# The last sentence of the note is true where the note is shown: the
# copied-series check runs before the timeframe check, on its own candidates,
# and has no cap. The percentage in it is that check's own threshold
# (.DUP_MIN_EQUAL).
.timeframe_series_ran <- function()
  paste0("The check for two sensors with the same value at ", .DUP_PC,
         " or more of their shared times was run on every pair.")
.timeframe_not_run_partial <- function(total, used) {
  big <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
  paste0("Your file has more pairs of sensors that look alike (", big(total), ") than the check for ",
         "two sensors that have exactly the same measurements for part of the time compares in one ",
         "run (", big(used), "), so ", big(total - used), " pairs have not been checked. Until they ",
         "have, your file has not been fully checked, so the submission is blocked. ",
         .timeframe_series_ran())
}
# The advice is the same sentence as CHECK_NOT_RUN's, with the contact address
# and the run's reference. The address is the one setting .mdb_contact(), which
# is read when the finding is made.
.timeframe_not_run_fix <- function()
  .check_not_run_fix()

#' The TS_DUPLICATE_TIMEFRAME_NOT_RUN finding: the file had more candidate pairs
#' than the check compares. `total` is the number of candidate pairs and `used`
#' the number compared. It is Critical, and its own advice (.OWN_FIX_FLAGS)
#' carries the contact address and the run's reference.
#' @keywords internal
#' @noRd
.dup_timeframe_not_run_flag <- function(total, used) {
  make_flag("CRITICAL", "TS_DUPLICATE_TIMEFRAME_NOT_RUN", "RAW_DATA_IDENTIFIER",
            .timeframe_not_run_partial(total, used), .timeframe_not_run_fix())
}

#' The bullet of each pair in the copied-timeframe finding. A pair with one
#' timeframe gets one line, e.g., "{A} ({...}) and {B} ({...}): 320 consecutive
#' measurements, all of them the same in both sensors, from 13 June 2023 at
#' 12:00 to 26 June 2023 at 19:00. These are 32% of the 1,000 measurements of
#' each sensor." A pair with two or three timeframes gets a line for the pair
#' and a line for each timeframe under it ("First timeframe: ..."). A pair with
#' more than three gets one line with the spread of its timeframes, their days
#' only.
#' @param q The timeframes, one row each, grouped by pair and in time order.
#' @param pid The pair of each row (1, 2, ...).
#' @param who_a,who_b,na,nb The sensors of each row: with their Metadata words, and as
#'   the finding names them.
#' @return One string per pair; those of two or three timeframes have line breaks.
#' @keywords internal
#' @noRd
.timeframe_pair_bullets <- function(q, pid, who_a, who_b, na, nb) {
  big <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
  when <- .dup_when_phrase(q$first, q$first_sec, q$last, q$last_sec, ", ")
  share <- .dup_share_text(na, nb, q$run, q$n_a, q$n_b, each = TRUE)
  line <- sprintf("%s consecutive measurements, all of them the same in both sensors%s. %s",
                  big(q$run), when, share)
  ordinal <- c("First", "Second", "Third")
  rows_of <- split(seq_along(pid), factor(pid, levels = seq_len(max(pid, 0L))))
  vapply(rows_of, function(i) {
    m <- length(i); i1 <- i[1L]
    head <- paste0(who_a[i1], " and ", who_b[i1])
    if (m == 1L) return(paste0(head, ": ", line[i1]))
    if (m <= .TIMEFRAME_LIST_MAX)
      return(paste(c(sprintf("%s, %s timeframes:", head, big(m)),
                     sprintf("%s timeframe: %s", ordinal[seq_len(m)], line[i])), collapse = "\n"))
    d1 <- q$first[i1]; d2 <- q$last[i[m]]
    between <- if (!is.na(d1) && !is.na(d2))
      sprintf(", between %s and %s", .dup_day_text(d1), .dup_day_text(d2)) else ""
    tot <- sum(q$run[i]); n_a <- q$n_a[i1]; n_b <- q$n_b[i1]
    together <- if (n_a == n_b)
      sprintf("%s of the measurements of each sensor", .dup_pct(tot, n_a))
    else sprintf("%s of the measurements of %s and %s of the measurements of %s",
                 .dup_pct(tot, n_a), na[i1], .dup_pct(tot, n_b), nb[i1])
    sprintf(paste0("%s: %s timeframes, each of %s or more consecutive measurements that are the ",
                   "same in both sensors%s; together %s. Each timeframe is listed on the Identical ",
                   "measurements sheet of the review workbook."),
            head, big(m), big(.TIMEFRAME_MIN_RUN), between, together)
  }, character(1), USE.NAMES = FALSE)
}

#' The TS_DUPLICATE_TIMEFRAME finding for one dataset. It has the same three
#' parts that .dup_series_findings returns for the copied series: the rows for
#' the flags data frame, what the review workbook marks on the Metadata rows,
#' and its rows on the "Identical measurements" tab.
#' @param sheets The dataset's sheets.
#' @param tb The series table (.dup_series_table, with `chrono = TRUE`).
#' @param p The copied-series pairs (.dup_series_pairs).
#' @return list(flags, table, marks), or NULL when there is nothing to report.
#' @keywords internal
#' @noRd
.dup_timeframe_findings <- function(sheets, tb, p) {
  mi <- grep("^metadata$", names(sheets), ignore.case = TRUE)[1]
  md <- if (!is.na(mi)) sheets[[mi]] else NULL
  q <- .dup_timeframe_pairs(tb, p, md)
  capped <- attr(q, "capped")
  not_run <- if (!is.null(capped))
    .dup_timeframe_not_run_flag(capped[["total"]], capped[["used"]])
  if (!nrow(q)) return(if (!is.null(not_run)) list(flags = not_run, table = NULL, marks = NULL))
  cols <- q$rdi_a == q$rdi_b
  several <- isTRUE(attr(q, "n_cols") > 1L) || length(unique(c(q$col_a, q$col_b))) > 1L
  name <- function(rdi, col) if (several) sprintf("%s, column %s", rdi, col) else rdi
  who <- function(rdi, col) sprintf("%s (%s)", name(rdi, col), .dup_sensor_words(md, rdi, col))
  big <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
  na <- name(q$rdi_a, q$col_a); nb <- name(q$rdi_b, q$col_b)
  # The timeframes in q are grouped by pair, in time order
  # (.dup_timeframe_pairs). This works out three values for each timeframe: pid,
  # the pair it belongs to; nth, its number within the pair; and of, how many
  # timeframes the pair has.
  pid <- match(paste(q$rdi_a, q$col_a, q$rdi_b, q$col_b, sep = "\u001f"),
               unique(paste(q$rdi_a, q$col_a, q$rdi_b, q$col_b, sep = "\u001f")))
  per_pair <- tabulate(pid)
  nth <- sequence(per_pair); of <- per_pair[pid]
  n_pairs <- length(per_pair)
  cols_pair <- cols[!duplicated(pid)]
  pairs <- .timeframe_pair_bullets(q, pid, who(q$rdi_a, q$col_a), who(q$rdi_b, q$col_b), na, nb)
  opening <- .timeframe_opening(n_pairs, nrow(q),
                                if (all(cols_pair)) "all" else if (any(cols_pair)) "some" else "none")
  # The closing line of the description (.dup_where_line, shared with the copied
  # series) depends on the pairs. It reads "the columns named above" when every
  # pair is two columns of one identifier, has another wording when only some
  # are, and the usual one when none is.
  desc <- paste(.bullet_groups(opening, list(.bullet_group("", pairs)), cap = NULL),
                .dup_where_line(cols_pair), sep = "\n")
  flag <- rbind(make_flag("MAJOR", "TS_DUPLICATE_TIMEFRAME", "RAW_DATA_IDENTIFIER", desc,
                          if (all(cols_pair)) .TIMEFRAME_FIX_COLS else .TIMEFRAME_FIX), not_run)
  # Two rows per timeframe on the "Identical measurements" tab, one for each
  # sensor, with the number of the pair on both and "2 of 16" for the timeframe;
  # the measurements with the same value are the run.
  share_cell <- function(k, n) ifelse(k >= n, "100%", .dup_pct(k, n))
  row_of <- rep(seq_len(nrow(q)), each = 2L)
  is_a <- rep(c(TRUE, FALSE), times = nrow(q))
  side <- function(a, b) ifelse(is_a, a[row_of], b[row_of])
  n_own <- side(q$n_a, q$n_b)
  table <- data.frame(
    Pair = pid[row_of],
    Finding = .DUP_TABLE_TIMEFRAME,
    Timeframe = sprintf("%s of %s", big(nth[row_of]), big(of[row_of])),
    Raw_data_identifier = side(na, nb),
    `Measurement and height (Metadata)` = side(.dup_sensor_words(md, q$rdi_a, q$col_a),
                                               .dup_sensor_words(md, q$rdi_b, q$col_b)),
    `Its measurements` = n_own,
    `Same value as the other sensor` = q$run[row_of],
    `Share of its measurements` = share_cell(q$run[row_of], n_own),
    From = .dup_when_cell(q$first, q$first_sec)[row_of],
    To = .dup_when_cell(q$last, q$last_sec)[row_of],
    check.names = FALSE, stringsAsFactors = FALSE)
  list(flags = flag, table = table,
       marks = .dup_timeframe_marks(q$rdi_a, q$rdi_b, na, nb, cols, q$run, q$first, q$first_sec,
                                    q$last, q$last_sec,
                                    col_a = if (several) q$col_a else rep(NA_character_, nrow(q)),
                                    col_b = if (several) q$col_b else rep(NA_character_, nrow(q)),
                                    pid = pid))
}

#' The marks the review workbook puts on the Metadata rows of the copied
#' timeframes (see .dup_series_locate_rows). Each sensor in a timeframe gets one
#' mark, e.g., "On the time series sheet, '{a}' has the same value as '{b}' at
#' every time they both have a measurement from 13 June 2023 at 12:00 to 26 June
#' 2023 at 19:00 (320 consecutive measurements); at their other shared times,
#' their values differ." A run counts only the times both sensors have a
#' measurement. For a timeframe within one day, the period reads "on 7 November
#' 2021 from 04:00 to 23:55". When the file gives no time, the two brackets
#' become one: "(320 consecutive measurements; your file gives dates only, no
#' time of day)". The marks are per timeframe, not per sensor, because the times
#' differ, so a sensor in two timeframes gets two marks, up to three timeframes
#' per pair. A pair with more timeframes gets one mark for each sensor: "On the
#' time series sheet, '{a}' has the same value as '{b}' in 16 timeframes between
#' 5 June 2023 and 28 January 2024 (4,800 measurements in all); at their other
#' shared times, their values differ. Each timeframe is listed on the Identical
#' measurements sheet." The arguments are those of .dup_series_marks; `run` is
#' each timeframe's measurements and `pid` its pair.
#' @return A data.frame (rdi, text, severity, col, twin, flag_code), one row per
#'   mark, in the order the timeframes come.
#' @keywords internal
#' @noRd
.dup_timeframe_marks <- function(rdi_a, rdi_b, name_a, name_b, cols, run, first, first_sec,
                                 last, last_sec,
                                 col_a = rep(NA_character_, length(rdi_a)), col_b = col_a,
                                 pid = seq_along(rdi_a)) {
  big <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
  w <- .dup_when_parts(first, first_sec, last, last_sec)
  span <- ifelse(nzchar(w$span), paste0(" ", w$span), "")
  count <- ifelse(nzchar(w$note),
                  sprintf(" (%s consecutive measurements; %s)", big(run), w$note),
                  sprintf(" (%s consecutive measurements)", big(run)))
  # A file that gives dates only has days, not times: "on every day they both have a
  # measurement from 11 April 2022 to 26 November 2022 (230 consecutive measurements;
  # your file gives dates only, no time of day); ...".
  every <- ifelse(nzchar(w$note), "on every day", "at every time")
  one <- function(from, to)
    sprintf("On the time series sheet, '%s' has the same value as '%s' %s they both have a measurement%s%s; %s.",
            from, to, every, span, count, .TIMEFRAME_SPLIT)
  i <- seq_along(rdi_a)
  e <- rbind(data.frame(i = i, rdi = rdi_a, text = one(name_a, name_b), col = col_a,
                        twin = FALSE, stringsAsFactors = FALSE),
             data.frame(i = i, rdi = rdi_b, text = one(name_b, name_a), col = col_b,
                        twin = cols, stringsAsFactors = FALSE))
  # A pair with more than three timeframes: one mark for each sensor, at the place
  # of the pair's first timeframe.
  m <- tabulate(pid)[pid]
  many <- m > .TIMEFRAME_LIST_MAX
  if (any(many)) {
    rows_of <- split(seq_along(pid), pid)[as.character(unique(pid[many]))]
    first_of <- vapply(rows_of, function(i) i[1L], integer(1), USE.NAMES = FALSE)
    last_of <- vapply(rows_of, function(i) i[length(i)], integer(1), USE.NAMES = FALSE)
    total <- vapply(rows_of, function(i) sum(run[i]), numeric(1), USE.NAMES = FALSE)
    k <- m[first_of]
    between <- ifelse(is.na(first[first_of]) | is.na(last[last_of]), "",
                      sprintf(" between %s and %s", .dup_day_text(first[first_of]),
                              .dup_day_text(last[last_of])))
    many_one <- function(from, to)
      sprintf(paste0("On the time series sheet, '%s' has the same value as '%s' in %s timeframes%s ",
                     "(%s measurements in all); %s. Each timeframe is listed on the ",
                     "Identical measurements sheet."),
              from, to, big(k), between, big(total), .TIMEFRAME_SPLIT)
    f <- first_of
    extra <- rbind(data.frame(i = f, rdi = rdi_a[f], text = many_one(name_a[f], name_b[f]),
                              col = col_a[f], twin = FALSE, stringsAsFactors = FALSE),
                   data.frame(i = f, rdi = rdi_b[f], text = many_one(name_b[f], name_a[f]),
                              col = col_b[f], twin = cols[f], stringsAsFactors = FALSE))
    e <- rbind(e[!many[e$i], , drop = FALSE], extra)
  }
  e <- e[order(e$i), , drop = FALSE]
  data.frame(rdi = e$rdi, text = e$text, severity = "MAJOR", col = e$col, twin = e$twin,
             flag_code = "TS_DUPLICATE_TIMEFRAME", stringsAsFactors = FALSE)
}

#' Adds the copied timeframes (`st`, from .dup_timeframe_findings) to the
#' copied-series findings (`res`, from .dup_series_findings_of). The timeframe
#' flag row goes after the flag rows of `res`, its timeframes are numbered on
#' after the pairs of `res` on the "Identical measurements" tab, and its marks
#' go after the marks of `res`. Each mark says which finding it belongs to.
#' @keywords internal
#' @noRd
.dup_merge_timeframe <- function(res, st) {
  if (is.null(st)) return(res)
  res$flags <- rbind(res$flags, st$flags)
  if (is.data.frame(st$table) && nrow(st$table)) {
    st$table$Pair <- st$table$Pair + if (is.data.frame(res$table)) max(res$table$Pair) else 0L
    res$table <- rbind(res$table, st$table)
  }
  if (is.data.frame(res$marks)) res$marks$flag_code <- "TS_DUPLICATE_SERIES"
  if (is.data.frame(st$marks) && nrow(st$marks)) res$marks <- rbind(res$marks, st$marks)
  res
}
