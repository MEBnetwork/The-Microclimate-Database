# =============================================================================
# Repeated identifiers: why an identifier is on several Metadata rows, and one
# logger used in several campaigns
# =============================================================================
# CROSSREF_DUPLICATE_KEY says that an identifier (together with its Sensor_code)
# is on more than one Metadata row. The measurements link to Metadata by the
# identifier alone, so the check cannot tell which row a measurement belongs to.
# This file works out why each identifier repeats and, for one cause (one logger
# used in several campaigns), lets the app fix the file if the submitter agrees.
#
# .campaign_cases() sorts the repeated keys of one dataset into the kinds below
# and gives each the first kind that applies. These are settled by the Metadata
# rows alone:
# - exact: the rows are the same in every column.
# - meta_id_only: the rows differ only in META_ID.
# - several_codes: the identifier is also on rows with another Sensor_code.
# - no_dates: a row has no complete start or end date.
# - same_dates: the rows have the same start and end dates.
# - overlap: a row starts before an earlier one ends (starting on the day it
#   ends does not count).
# The other kinds read the measurements and place each in the row whose dates it
# falls between:
# - spelling: the time series sheet also writes the identifier another way
#   (e.g., other capitals), which a rename would miss.
# - no_readings: a row has no measurements in its dates.
# - outside: some measurements are outside every row's dates or lack a date.
# - no_time: the clean step found measurements that cannot be put in order
#   within their day (TS_TIME_NOT_DISTINCT, TS_TIME_UNPARSEABLE).
# - two_values: at some date and time the identifier has two different values
#   (TS_VALUE_CONFLICT).
# - shared_day: none of the above, but one campaign ends on the day the next
#   starts and some measurements fall on that day (a logger read out and set out
#   that day).
# - campaigns: none of the above: one logger used in several campaigns.
#
# Only campaigns and shared_day get the campaign question on the Review tab. It
# offers to give each campaign its own identifier, <id>_1, <id>_2, ... in date
# order, and the first campaign is renamed too. For shared_day, the question
# asks one more thing, once for the whole file: whether the measurements of the
# shared day go with the earlier campaign, with the later one, or are left out.
# Left out means they are deleted, the earlier campaign ends the day before and
# the later one starts the day after. Every other kind has to be settled by the
# submitter in the file. A repeated row is never removed, because it may stand
# for a sensor whose measurements are missing from the file. A two_values case
# where the moments with two values are a quarter or more of the measurements is
# listed as probably two sensors, and its advice does not mention the app
# (.dup_key_group).
#
# Two values at one moment, and measurements that cannot be put in order within
# the day, are checked by the clean step on the whole logger
# (ts_conflict_step.R, cadence_probe.R). After a split, the same measurements
# could be a larger share of one campaign and become CRITICAL, so an identifier
# with either problem is not offered the campaign question. The clean step's
# results are passed in as `frozen` (.campaign_frozen). Without them, no_time is
# never found, and conflicts are looked for in the cleaned sheets, which miss
# the moments set to NA.
#
# phases.R works out the cases once per dataset and passes them to the Review
# question (detect_campaign_split) and to the cross-reference check that builds
# the finding's text. The rename (.apply_campaign_split, run_pipeline.R) works
# them out again from the data, so it does what the question offered as long as
# the data are unchanged.

# A measurement may fall this many days outside a Metadata row's dates and still
# count as inside them (because of a time-zone shift, or an end date given as
# the last full day). This applies only to a measurement that is inside no row's
# own dates and within this distance of exactly one row.
.CAMPAIGN_TOLERANCE_DAYS <- 1L

# The answers to the shared-day question (mdb_config(campaign_shared_day =)):
# the readings of the day one campaign ends and the next starts go with the
# earlier campaign, with the later one, or are left out.
.CAMPAIGN_SHARED_DAY <- c("earlier", "later", "remove")

# The kinds the Review question asks about. A shared-day case is renamed only
# when the shared-day question is answered too.
.CAMPAIGN_ASKED <- c("campaigns", "shared_day")

#' A date from Year, Month and Day columns; NA where any part is missing or the
#' date does not exist.
#' @keywords internal
#' @noRd
.cs_date <- function(y, m, d) {
  num <- function(x) suppressWarnings(as.integer(as.numeric(as.character(x))))
  y <- num(y); m <- num(m); d <- num(d)
  out <- rep(as.Date(NA), length(y))
  ok <- !is.na(y) & !is.na(m) & !is.na(d)
  out[ok] <- as.Date(sprintf("%04d-%02d-%02d", y[ok], m[ok], d[ok]), format = "%Y-%m-%d")
  out
}

#' Which Metadata period each measurement falls in: 0 for none, -1 for more than
#' one. A measurement is matched against each period's own dates first. Only a
#' measurement that is in none may then fall up to .CAMPAIGN_TOLERANCE_DAYS
#' outside a period, and only when exactly one period is that close.
#' @keywords internal
#' @noRd
.cs_which_period <- function(dates, p0, p1) {
  inside <- function(tol) {
    hit <- vapply(seq_along(p0), function(p) !is.na(dates) & dates >= p0[p] - tol &
                    dates <= p1[p] + tol, logical(length(dates)))
    if (!is.matrix(hit)) hit <- matrix(hit, ncol = length(p0))
    hit
  }
  strict <- inside(0L); n <- rowSums(strict)
  out <- ifelse(n == 1L, max.col(strict, ties.method = "first"), ifelse(n > 1L, -1L, 0L))
  loose <- inside(.CAMPAIGN_TOLERANCE_DAYS)
  near <- out == 0L & rowSums(loose) == 1L
  out[near] <- max.col(loose, ties.method = "first")[near]
  as.integer(out)
}

#' For readings inside more than one period's own dates (the day one campaign
#' ends and the next starts; periods never overlap otherwise), the first and the
#' last of those periods: a two-column integer matrix, NA for a reading inside
#' fewer than two.
#' @keywords internal
#' @noRd
.cs_shared_periods <- function(dates, p0, p1) {
  hit <- vapply(seq_along(p0), function(p) !is.na(dates) & dates >= p0[p] & dates <= p1[p],
                logical(length(dates)))
  if (!is.matrix(hit)) hit <- matrix(hit, ncol = length(p0))
  two <- rowSums(hit) > 1L
  cbind(earlier = ifelse(two, max.col(hit, ties.method = "first"), NA_integer_),
        later = ifelse(two, max.col(hit, ties.method = "last"), NA_integer_))
}

#' The sheets that hold readings, by the rule the cross-reference and time
#' checks use (.ts_check_sheets): a Species details or Vegetation sheet with an
#' identifier column is not one.
#' @keywords internal
#' @noRd
.cs_sheets <- function(sheets) {
  tryCatch(.ts_check_sheets(sheets), error = function(e) find_ts_sheets(sheets))
}

#' What the clean step found for one dataset, per identifier. This covers the
#' moments with two values (a named integer: identifier -> moments) and the
#' identifiers with measurements that cannot be put in order within their day
#' (no time, 00:00 as the only time, or no readable date). For each identifier
#' with two values it also gives the moment of its widest spread (`example`:
#' rdi, stamp, value_col), which the finding quotes as its example, the way
#' TS_VALUE_CONFLICT quotes its two-sensor case. The clean step can set the
#' values of such a moment to NA, so the sheets as submitted (`orig`,
#' state$norm_orig) come along, to read the values from.
#' @keywords internal
#' @noRd
.campaign_frozen <- function(state, id) {
  res <- state$ts_conflict_results[[id]]$residual
  cad <- state$cadence_results[[id]]$rdi_stats
  conflict <- integer(0)
  example <- NULL
  if (NROW(res)) {
    u <- unique(data.frame(rdi = trimws(as.character(res$rdi)), stamp = as.character(res$stamp),
                           stringsAsFactors = FALSE))
    conflict <- c(table(u$rdi))
    example <- .cs_widest(res)
  }
  no_time <- if (NROW(cad) && "is_time_artifact" %in% names(cad))
    unique(trimws(as.character(cad$rdi[cad$is_time_artifact %in% TRUE]))) else character(0)
  out <- list(conflict = conflict, no_time = no_time)
  if (!is.null(example)) {
    out$example <- example
    if (!is.null(state$norm_orig[[id]])) out$orig <- state$norm_orig[[id]]
  }
  out
}

#' Per identifier, the conflicting moment with the widest spread: a data.frame
#' (rdi, stamp, value_col), NULL when the conflicts carry no spread or value
#' column to choose by.
#' @keywords internal
#' @noRd
.cs_widest <- function(conf) {
  if (!NROW(conf) || !all(c("rdi", "stamp", "value_col", "spread") %in% names(conf))) return(NULL)
  d <- data.frame(rdi = trimws(as.character(conf$rdi)), stamp = as.character(conf$stamp),
                  value_col = as.character(conf$value_col),
                  spread = suppressWarnings(as.numeric(conf$spread)), stringsAsFactors = FALSE)
  d <- d[order(d$rdi, -d$spread), , drop = FALSE]
  d <- d[!duplicated(d$rdi), c("rdi", "stamp", "value_col"), drop = FALSE]
  rownames(d) <- NULL
  d
}

#' The values of column `vc` on some rows of one sheet that fall on the date
#' and time of `stamp` ("year|month|day|time", as the conflict scan writes it).
#' @keywords internal
#' @noRd
.cs_values_at <- function(df, rows, stamp, vc) {
  parts <- strsplit(as.character(stamp), "|", fixed = TRUE)[[1]]
  if (length(parts) < 3L || !is.data.frame(df) || !isTRUE(vc %in% names(df)) || !length(rows))
    return(numeric(0))
  day <- .cs_date(parts[1], parts[2], parts[3])
  tm <- if (length(parts) >= 4L) parts[4] else ""
  if (is.na(day)) return(numeric(0))
  up <- toupper(names(df))
  part <- function(key) { j <- which(up == key)[1]; if (is.na(j)) rep(NA, length(rows)) else df[[j]][rows] }
  d <- .cs_date(part("YEAR"), part("MONTH"), part("DAY"))
  rows <- rows[!is.na(d) & d == day]
  ti <- which(.tsc_is_time_col(up))[1]
  # The sheets as submitted write the time their own way ("5" for 05:00:00),
  # so it is read the way clean reads it.
  t <- if (is.na(ti)) rep("", length(rows))
       else if (!length(rows)) character(0)
       else tryCatch(canonicalise_time(df[[ti]][rows])$values, error = function(e) as.character(df[[ti]][rows]))
  v <- suppressWarnings(as.numeric(as.character(df[[vc]][rows[!is.na(t) & t == tm]])))
  v[!is.na(v)]
}

#' The example the finding quotes from a conflicting moment's values: the
#' smallest and the largest, with the date and the time as the check reads
#' them (2013-11-01, 05:00:00). NULL with fewer than two values.
#' @keywords internal
#' @noRd
.cs_example_of <- function(vals, stamp) {
  vals <- sort(unique(vals))
  if (length(vals) < 2L) return(NULL)
  parts <- strsplit(as.character(stamp), "|", fixed = TRUE)[[1]]
  list(values = c(vals[1], vals[length(vals)]), date = format(.cs_date(parts[1], parts[2], parts[3])),
       time = if (length(parts) >= 4L) parts[4] else "")
}

#' The example of an identifier's conflicting moment `ex` (rdi, stamp,
#' value_col) read from its own readings (`r`, from .cs_readings), so no sheet
#' is scanned again. NULL when the cleaned sheets no longer hold the values.
#' @keywords internal
#' @noRd
.cs_conflict_example <- function(sheets, r, ex) {
  if (is.null(ex) || !NROW(ex) || !NROW(r)) return(NULL)
  parts <- strsplit(as.character(ex$stamp[1]), "|", fixed = TRUE)[[1]]
  if (length(parts) < 3L) return(NULL)
  r <- r[!is.na(r$date) & r$date == .cs_date(parts[1], parts[2], parts[3]), , drop = FALSE]
  vals <- unlist(lapply(unique(r$sheet), function(s)
    .cs_values_at(sheets[[s]], r$row[r$sheet == s], ex$stamp[1], as.character(ex$value_col[1]))))
  .cs_example_of(vals, ex$stamp[1])
}

#' The same examples read from the sheets as submitted (`orig`), for the
#' identifiers whose values clean set to NA: one pass over each sheet for all
#' of them. A named list, identifier -> example.
#' @keywords internal
#' @noRd
.cs_orig_examples <- function(orig, ex) {
  vals <- list()
  if (!length(orig) || !NROW(ex)) return(list())
  for (nm in names(orig)) {
    df <- orig[[nm]]
    if (!is.data.frame(df) || !nrow(df)) next
    rc <- find_rdi_col(df)
    if (is.na(rc)) next
    # Trimmed per distinct value: a sheet can hold 50M readings.
    r <- as.character(df[[rc]])
    u <- unique(r)
    u <- u[!is.na(u) & trimws(u) %in% ex$rdi]
    idx <- which(r %in% u)
    if (!length(idx)) next
    by_id <- split(idx, trimws(r[idx]))
    for (k in seq_len(nrow(ex)))
      vals[[ex$rdi[k]]] <- c(vals[[ex$rdi[k]]], .cs_values_at(df, by_id[[ex$rdi[k]]], ex$stamp[k],
                                                             as.character(ex$value_col[k])))
  }
  out <- lapply(seq_len(nrow(ex)), function(k) .cs_example_of(vals[[ex$rdi[k]]], ex$stamp[k]))
  names(out) <- ex$rdi
  out
}

#' The readings of some identifiers on every timeseries sheet: sheet, row (in
#' the cleaned sheet), identifier and date.
#' @keywords internal
#' @noRd
.cs_readings <- function(sheets, ids) {
  parts <- list()
  for (nm in .cs_sheets(sheets)) {
    df <- sheets[[nm]]
    rc <- find_rdi_col(df)
    if (is.na(rc) || !length(setdiff(.temp_value_cols(df), rc))) next
    # The whole identifier column is read, but Year, Month and Day only for the
    # wanted identifiers' rows, and each date is worked out once per distinct
    # day, not once per row, because a file with 50M measurements has only a few
    # thousand distinct days. Reading the rows with .tsc_sheet_keys, the key
    # reader of the value-conflict scan, took 4.5 min and 15 GB extra memory.
    # The identifiers are matched exactly, because that is how the measurements
    # link to Metadata. A value written another way (e.g., other capitals) is
    # not matched here; when no earlier kind applies, .campaign_cases() finds it
    # as the spelling kind.
    r <- df[[rc]]
    if (is.factor(r)) r <- as.character(r)
    idx <- which(!is.na(r) & r %in% ids)
    if (!length(idx)) next
    up <- toupper(names(df))
    part_of <- function(key) {
      j <- which(up == key)[1]
      if (is.na(j)) rep("", length(idx)) else df[[j]][idx]
    }
    kd <- data.table::data.table(y = part_of("YEAR"), m = part_of("MONTH"), d = part_of("DAY"))
    kd[, ymd_g := .GRP, by = c("y", "m", "d")]
    ud <- kd[!duplicated(kd$ymd_g)]          # row i holds group i
    parts[[nm]] <- data.frame(sheet = nm, row = idx, rdi = as.character(r[idx]),
                              date = .cs_date(ud$y, ud$m, ud$d)[kd$ymd_g], stringsAsFactors = FALSE)
  }
  if (!length(parts)) return(data.frame(sheet = character(0), row = integer(0),
                                        rdi = character(0), date = as.Date(character(0))))
  do.call(rbind, unname(parts))
}

#' The new identifiers of a logger's campaigns: every campaign gets its own,
#' <id>_1, <id>_2, ... in date order, the first one included. A name the file
#' already uses (`taken`) gets a letter instead, <id>_1a, then <id>_1b.
#' @param id    The identifier.
#' @param n     How many campaigns.
#' @param taken Every identifier the file already uses, and names already given.
#' @return Character, one new identifier per campaign, in date order.
#' @keywords internal
#' @noRd
.campaign_names <- function(id, n, taken) {
  out <- character(0)
  for (p in seq_len(n)) {
    base <- paste0(id, "_", p); new <- base; k <- 1L
    while (new %in% taken) { new <- paste0(base, letters[k]); k <- k + 1L }
    taken <- c(taken, new); out <- c(out, new)
  }
  out
}

#' Every key (the Raw_data_identifier plus its Sensor_code, if the sheet has
#' one) that is on more than one Metadata row, as a list of cases sorted into
#' kinds by their likely cause (see the header). A case holds the identifier,
#' the Sensor_code, the Metadata rows (positions in the cleaned sheet), their
#' periods and sites, the columns in which the rows differ, and the kind. For
#' the kinds the Review question asks about ("campaigns" and "shared_day") it
#' also holds the plan: per campaign, in date order, the new identifier, its
#' Metadata row and its measurements. The list is empty when no key repeats.
#' `frozen` is what clean found for the dataset (.campaign_frozen); when it is
#' NULL, the conflicts are looked for in the cleaned sheets instead.
#' @keywords internal
#' @noRd
.campaign_cases <- function(sheets, frozen = NULL) {
  if (is.data.frame(sheets) || !length(sheets)) return(list())
  mn <- grep("^metadata$", names(sheets), ignore.case = TRUE, value = TRUE)[1]
  meta <- if (!is.na(mn)) sheets[[mn]] else NULL
  if (!is.data.frame(meta) || nrow(meta) < 2L) return(list())
  rc <- find_rdi_col(meta)
  if (is.na(rc)) return(list())
  sc <- find_sensor_col(meta)
  rdi <- trimws(as.character(meta[[rc]]))
  code <- if (!is.na(sc)) trimws(as.character(meta[[sc]])) else rep(NA_character_, nrow(meta))
  key <- if (!is.na(sc)) paste(rdi, code, sep = "|") else rdi
  has <- !is.na(meta[[rc]]) & nzchar(rdi)
  reps <- unique(key[has][duplicated(key[has])])
  if (!length(reps)) return(list())

  g <- function(nm) { j <- find_col(meta, nm); if (is.na(j)) rep(NA, nrow(meta)) else meta[[j]] }
  start <- .cs_date(g("START_DATE_YEAR"), g("START_DATE_MONTH"), g("START_DATE_DAY"))
  end <- .cs_date(g("END_DATE_YEAR"), g("END_DATE_MONTH"), g("END_DATE_DAY"))
  site <- as.character(g("SITE_ID"))
  mi <- find_col(meta, "META_ID")
  skip <- c(match(rc, names(meta)), mi)
  ts_raw <- unique(unlist(lapply(.cs_sheets(sheets), function(nm) {
    r <- find_rdi_col(sheets[[nm]])
    if (is.na(r)) character(0) else as.character(unique(sheets[[nm]][[r]]))
  })))
  ts_raw <- ts_raw[!is.na(ts_raw)]
  ts_low <- tolower(trimws(ts_raw))
  ts_ids <- unique(trimws(ts_raw))
  taken <- unique(c(rdi[has], ts_ids))
  rows_of <- split(which(has), key[has])
  other <- setdiff(seq_along(meta), skip)

  # First the kinds that the Metadata alone settles. The measurements are then
  # read only for the identifiers that need them, and indexed once by
  # identifier. With 2,070 repeated keys over 50M measurements, a scan per key
  # took 18 minutes per call.
  out <- lapply(reps, function(k) {
    idx <- rows_of[[k]]
    id <- rdi[idx[1]]
    o <- idx[order(start[idx])]
    varies <- vapply(other, function(j) {
      v <- meta[[j]][idx]; length(unique(ifelse(is.na(v), "\r", as.character(v)))) > 1L
    }, logical(1))
    p0 <- start[o]; p1 <- end[o]
    kind <- if (!any(varies)) {
      if (is.na(mi) || length(unique(as.character(meta[[mi]][idx]))) == 1L) "exact" else "meta_id_only"
    } else if (!is.na(sc) && length(unique(code[rdi == id & has])) > 1L) {
      "several_codes"
    } else if (anyNA(p0) || anyNA(p1)) {
      "no_dates"
    } else if (length(unique(paste(p0, p1))) == 1L) {
      "same_dates"
    } else if (any(as.numeric(p0[-1]) < cummax(as.numeric(p1))[-length(p1)])) {
      "overlap"
    } else NA_character_
    list(id = id, code = code[idx[1]], rows = o, start = start[o], end = end[o],
         site = site[o], differ = names(meta)[other][varies], plan = NULL, kind = kind)
  })
  open_cases <- which(vapply(out, function(cs) is.na(cs$kind), logical(1)))
  if (!length(open_cases)) return(out)
  rd <- .cs_readings(sheets, unique(vapply(out[open_cases], `[[`, "", "id")))
  by_id <- split(seq_len(nrow(rd)), rd$rdi)
  for (i in open_cases) {
    case <- out[[i]]; id <- case$id; o <- case$rows; p0 <- case$start; p1 <- case$end
    r <- rd[by_id[[id]] %||% integer(0), , drop = FALSE]
    inside <- .cs_which_period(r$date, p0, p1)
    n_per <- vapply(seq_along(o), function(p) sum(inside == p), integer(1))
    # A date inside two periods (-1) can only be the day one campaign ends and
    # the next starts (e.g., a logger read out and set out again that day),
    # because stricter overlaps are caught above. These measurements are not
    # counted as "outside": the dates cannot place them.
    case$n_outside <- sum(inside == 0L & !is.na(r$date))
    case$n_shared <- sum(inside == -1L)
    case$shared_days <- sort(unique(r$date[inside == -1L]))
    case$n_nodate <- sum(is.na(r$date))
    case$empty <- which(n_per == 0L)
    # A campaign with no readings of its own may still have readings on the days
    # it shares with its neighbours: then it is not without readings, only the
    # dates cannot place them.
    sh_i <- which(inside == -1L)
    case$empty_shared <- if (length(sh_i) && length(case$empty))
      case$empty[vapply(case$empty, function(p)
        any(r$date[sh_i] >= p0[p] & r$date[sh_i] <= p1[p], na.rm = TRUE), logical(1))]
      else integer(0)
    # Readings matched by exact spelling only, so another spelling of the
    # identifier (case, spaces) would keep its readings out of the rename.
    others <- unique(ts_raw[ts_raw != id & ts_low == tolower(id)])
    spelled <- length(others) > 0L
    case$spellings <- others
    cf <- if (is.null(frozen)) .ts_value_conflicts(sheets, rdi_filter = id) else NULL
    n_conf <- if (is.null(frozen)) nrow(cf)
              else sum(frozen$conflict[names(frozen$conflict) == id])
    case$conflict_share <- if (nrow(r)) n_conf / nrow(r) else 0
    case$n_conflict <- as.integer(n_conf)
    case$n_measurements <- nrow(r)
    # The shared-day kind is tested after what clean found: when clean found two
    # values at one moment or measurements with no time of day, the question is
    # held back, whatever the dates say.
    kind <- if (spelled) "spelling"
            else if (length(case$empty)) "no_readings"
            else if (case$n_outside > 0L || case$n_nodate > 0L) "outside"
            else if (id %in% frozen$no_time) "no_time"
            else if (n_conf > 0L) "two_values"
            else if (case$n_shared > 0L) "shared_day"
            else "campaigns"
    # The finding quotes one moment with two values from the file: the widest
    # spread, read from this identifier's readings.
    if (kind == "two_values") {
      ex <- if (is.null(frozen)) .cs_widest(cf)
            else if (!is.null(frozen$example)) frozen$example[frozen$example$rdi == id, , drop = FALSE]
      case$conflict_example <- tryCatch(.cs_conflict_example(sheets, r, ex), error = function(e) NULL)
      if (is.null(case$conflict_example) && NROW(ex)) case$conflict_at <- ex[1, , drop = FALSE]
    }
    if (kind %in% .CAMPAIGN_ASKED) {
      # plan[[k]] is for period k (.campaign_names).
      nm <- .campaign_names(id, length(o), taken)
      taken <- c(taken, nm)
      case$plan <- lapply(seq_along(o), function(p)
        list(new = nm[p], meta_row = o[p], ts = r[inside == p, c("sheet", "row")]))
      case$n_readings <- n_per
      # The readings of the shared days, with the two periods each falls in;
      # where they go is the submitter's answer (.apply_campaign_split).
      if (kind == "shared_day") {
        sh <- which(inside == -1L)
        sp <- .cs_shared_periods(r$date[sh], p0, p1)
        case$shared <- data.frame(sheet = r$sheet[sh], row = r$row[sh], date = r$date[sh],
                                  earlier = sp[, "earlier"], later = sp[, "later"],
                                  stringsAsFactors = FALSE)
      }
    }
    case$kind <- kind
    out[[i]] <- case
  }
  # Where the clean step cannot tell which value of a conflicting moment to
  # keep, it sets both to NA (TS_CONFLICT_NA_COLLAPSED, e.g., two different,
  # plausible temperatures at one timestamp). Those values are then gone from
  # the cleaned sheets, so when no example was found there (`conflict_at` set
  # above), the example the finding quotes is read from the sheets as submitted
  # (frozen$orig, only there when `frozen` is given). The conditions for the NA
  # are under EXPORT-CLEANUP NA-COLLAPSE in ts_conflict_step.R.
  want <- which(vapply(out, function(cs) !is.null(cs$conflict_at), logical(1)))
  if (length(want) && length(frozen$orig)) {
    ex <- do.call(rbind, lapply(out[want], `[[`, "conflict_at"))
    got <- tryCatch(.cs_orig_examples(frozen$orig, ex), error = function(e) list())
    for (i in want) out[[i]]$conflict_example <- got[[out[[i]]$id]]
  }
  out
}

# The kinds of CROSSREF_DUPLICATE_KEY as the finding groups them, in the order
# the finding lists them. Each kind has a heading for the description and a line
# of "How to fix" ("Prefix: text"; .advice_lines drops the prefix when only one
# kind is found). "exact" holds both the exact copies and the copies with
# another meta_id, because cleaning renumbers meta_id and the two then read the
# same. "two_sensors" is "two_values" at a quarter or more of the logger's
# measurements (n_conf / measurements >= 0.25), which reads as two sensors under
# one name rather than as campaigns.
.DUP_KEY_GROUPS <- list(
  campaigns = c(
    heading = paste("Same Raw_data_identifier for periods that follow each other, so one logger used in",
                    "several campaigns ({n}):"),
    advice = paste("One logger in several campaigns: give each campaign its own Raw_data_identifier (for",
                   "example %s and %s), in Metadata and in the measurements of its period. The app can do",
                   "this for you: answer the question on the Review tab.")),
  # The advice first gives the choice (the shared day's measurements go with one
  # of the two campaigns, or are left out) and then our suggestion, the earlier
  # campaign, as the Review tab marks the earlier campaign as suggested.
  shared_day = c(
    heading = paste("One logger used in several campaigns, with measurements on the day one campaign ends",
                    "and the next starts ({n}):"),
    advice = paste("A day shared by two campaigns: give each campaign its own Raw_data_identifier, and put",
                   "the measurements of the shared day with one of the two campaigns, or leave them out.",
                   "We suggest that measurements on the day one campaign ends and the next starts belong to",
                   "the earlier campaign: put them under the Raw_data_identifier of the earlier campaign. The",
                   "app can do both: answer the questions on the Review tab.")),
  outside = c(
    heading = paste("One logger used in several campaigns, but some measurements fall outside every",
                    "campaign's dates ({n}):"),
    advice = paste("Measurements outside the campaigns: correct their dates, or the start and end dates of",
                   "the rows, so every measurement falls in one campaign. Then give each campaign its own",
                   "Raw_data_identifier; after you upload the corrected file, the app can do that on the",
                   "Review tab.")),
  no_time = c(
    heading = "One logger used in several campaigns, but some measurements have no time of day ({n}):",
    advice = paste("No time of day: add the times first. Then give each campaign its own Raw_data_identifier;",
                   "after you upload the corrected file, the app can do that on the Review tab.")),
  two_values = c(
    heading = "One logger used in several campaigns, but some moments have two different values ({n}):",
    advice = paste("Two values at one moment: settle those first (see the finding TS_VALUE_CONFLICT). Then",
                   "give each campaign its own Raw_data_identifier; after you upload the corrected file, the",
                   "app can do that on the Review tab.")),
  no_readings = c(
    heading = "Rows without measurements in the file ({n}):",
    advice = paste("Rows without measurements: the measurements may not have made it into the file. Add",
                   "them under the campaign's own Raw_data_identifier or, if the sensor recorded nothing in",
                   "that period, remove the row.")),
  same_dates = c(
    heading = "Same Raw_data_identifier and dates, but other metadata differs ({n}):",
    advice = paste("Same dates, other metadata differs: if the rows describe two sensors, give each its own",
                   "Raw_data_identifier, in Metadata and in its measurements. If they describe one sensor,",
                   "keep the row with the correct values.")),
  exact = c(
    heading = "Different meta_ids with otherwise identical metadata ({n}):",
    advice = paste("Different meta_ids with otherwise identical metadata: an extra row may describe another",
                   "sensor whose measurements are missing from the file. If so, give that row the sensor's",
                   "own Raw_data_identifier and add its measurements. If not, remove the duplicated row(s).")),
  overlap = c(
    heading = "Same Raw_data_identifier for periods that overlap ({n}):",
    advice = paste("Periods that overlap: one sensor cannot be in two campaigns at the same time, so these",
                   "are probably two sensors. Give each its own Raw_data_identifier, in Metadata and in its",
                   "measurements.")),
  two_sensors = c(
    heading = paste("Same Raw_data_identifier on several rows, and often two measurements with different",
                    "values at the same date and time ({n}):"),
    advice = paste("Two values at the same date and time, at least once in every four measurements: one",
                   "sensor cannot record two values at one moment, so these are probably two sensors stored",
                   "under one Raw_data_identifier. Give each sensor its own Raw_data_identifier, in Metadata",
                   "and in its measurements.")),
  no_dates = c(
    heading = "Same Raw_data_identifier on several rows, and a row has no complete start or end date ({n}):",
    advice = paste("No complete dates: fill in the start and end dates (year, month and day) on these",
                   "Metadata rows, so each measurement can be placed in one row. If the rows are for",
                   "different sensors, give each its own Raw_data_identifier.")),
  spelling = c(
    heading = paste("Same Raw_data_identifier on several rows, and the time series sheet also writes it",
                    "differently ({n}):"),
    advice = paste("Written differently: write the Raw_data_identifier exactly the same way on both sheets,",
                   "capitals and spaces included. After you upload the corrected file, the app can settle",
                   "the repeated rows.")),
  several_codes = c(
    heading = "Same Raw_data_identifier and Sensor_code on several rows ({n}):",
    advice = paste("Same Sensor_code on several rows: if the logger was used in several campaigns, give each",
                   "campaign its own Raw_data_identifier, in Metadata and in the measurements of its period.")))

#' The group of .DUP_KEY_GROUPS a case is listed under.
#' @keywords internal
#' @noRd
.dup_key_group <- function(cs) {
  k <- cs$kind
  if (identical(k, "meta_id_only")) "exact"
  else if (identical(k, "two_values") && isTRUE(cs$conflict_share >= 0.25)) "two_sensors"
  else k
}

#' The finding's first line: how many identifiers repeat, and why that matters.
#' @keywords internal
#' @noRd
.dup_key_opening <- function(n_id) {
  sprintf(paste("%s Raw_data_identifier%s %s on more than one row of the Metadata sheet. The measurements",
                "link to Metadata by Raw_data_identifier alone, so the check cannot tell which row they",
                "belong to."),
          format(n_id, big.mark = ",", scientific = FALSE, trim = TRUE),
          if (n_id == 1L) "" else "s", if (n_id == 1L) "appears" else "appear")
}

#' The CROSSREF_DUPLICATE_KEY finding for one dataset's cases (.campaign_cases).
#' It has the opening, then one bullet per repeated identifier, "•
#' Raw_data_identifier X: ...", grouped by kind (at most 10 shown, the rest
#' counted), and "How to fix" with one line per kind found. The rows are named
#' by their dates and site because the check does not keep the row numbers of
#' the submitted file.
#'
#' There is one bullet per logger and kind. Sensor_codes of a logger that repeat
#' for the same reason on the same dates and sites share one bullet, which names
#' the codes. Codes that repeat for another reason, or on other dates, get their
#' own bullet, which also names the code.
#'
#' @return list(description, advice, lines, ids): the description and "How to
#'   fix" (NA without cases), every bullet without its "• ", in the order of the
#'   description, for the app's list under the finding, and the identifier each
#'   bullet is about, in the same order.
#' @keywords internal
#' @noRd
.dup_key_finding <- function(cases) {
  if (!length(cases))
    return(list(description = NA_character_, advice = NA_character_, lines = character(0),
                ids = character(0)))
  big <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
  and_list <- function(x) if (length(x) <= 1L) x
                          else paste(paste(x[-length(x)], collapse = ", "), "and", x[length(x)])
  n_of <- function(n, what) sprintf("%s %s%s", big(n), what, if (n == 1) "" else "s")
  period <- function(cs, i) ifelse(is.na(cs$start[i]) | is.na(cs$end[i]), "without complete dates",
                                   paste(format(cs$start[i]), "to", format(cs$end[i])))
  periods <- function(cs, i = seq_along(cs$rows))
    and_list(paste0(period(cs, i), ifelse(is.na(cs$site[i]), "", paste0(" (site ", cs$site[i], ")"))))
  days_txt <- function(d) {
    d <- format(sort(unique(d)))
    if (length(d) > 3L) sprintf("%s and %d other days", paste(d[1:3], collapse = ", "), length(d) - 3L)
    else and_list(d)
  }
  shared_day_txt <- function(cs) if (length(cs$shared_days) > 1L)
    "the days on which one campaign ends and the next starts" else "the day one campaign ends and the next starts"
  value <- function(v) format(v, digits = 15, scientific = FALSE, trim = TRUE)
  differ_txt <- function(d) if (length(d) > 4L)
    sprintf("%s and %d other columns", paste(d[1:4], collapse = ", "), length(d) - 4L) else and_list(d)
  # "one without a complete end date", "both without complete start and end dates".
  no_dates_txt <- function(cs) {
    s <- is.na(cs$start); e <- is.na(cs$end); n <- length(cs$rows)
    what <- ifelse(s & e, "complete start and end dates",
                   ifelse(s, "a complete start date", "a complete end date"))[s | e]
    tb <- table(factor(what, levels = unique(what)))
    if (length(tb) == 1L && sum(s | e) == n)
      return(sprintf("%s without %s", if (n == 2L) "both" else "all", names(tb)))
    and_list(sprintf("%s without %s", vapply(as.integer(tb), .number_word, ""), names(tb)))
  }
  # Each spelling quoted, a space at either end said in words: 'X ' (with a
  # trailing space).
  spellings_txt <- function(x) {
    lab <- vapply(x, function(s) {
      lead <- grepl("^[[:space:]]", s); trail <- grepl("[[:space:]]$", s)
      paste0("'", s, "'",
             if (lead && trail) " (with a leading and a trailing space)"
             else if (trail) " (with a trailing space)"
             else if (lead) " (with a leading space)" else "")
    }, "", USE.NAMES = FALSE)
    if (length(lab) > 3L) sprintf("%s and %d other spellings", paste(lab[1:3], collapse = ", "), length(lab) - 3L)
    else and_list(lab)
  }
  bullet <- function(cs) {
    n <- length(cs$rows)
    codes <- cs$codes %||% character(0)
    named <- length(codes) > 0L && !anyNA(codes) &&
      (length(codes) > 1L || identical(cs$kind, "several_codes") || isTRUE(cs$name_code))
    who <- if (named) sprintf("Raw_data_identifier %s with Sensor_code%s %s", cs$id,
                              if (length(codes) > 1L) "s" else "", and_list(codes))
           else sprintf("Raw_data_identifier %s", cs$id)
    # "{n} Metadata rows" is given in every bullet that counts rows, so a
    # submitter or curator knows which rows to look for: first for the four
    # campaign kinds, then wherever applicable. Only the spelling kind counts no
    # rows.
    rows <- sprintf("%d Metadata rows%s", n, if (named && length(codes) > 1L) " each" else "")
    dated <- paste0(rows, ", ", periods(cs))
    body <- switch(.dup_key_group(cs),
      campaigns = , overlap = , no_time = , several_codes = dated,
      shared_day = sprintf("%s; %s on %s", dated, n_of(cs$n_shared %||% 0L, "measurement"),
                           days_txt(cs$shared_days)),
      outside = {
        n_out <- cs$n_outside %||% 0L; n_nd <- cs$n_nodate %||% 0L; n_sh <- cs$n_shared %||% 0L
        sprintf("%s; %s", dated, and_list(c(
          if (n_out > 0L) paste(n_of(n_out, "measurement"), "outside these dates"),
          if (n_nd > 0L) paste(n_of(n_nd, "measurement"), "without a complete date"),
          if (n_sh > 0L) sprintf("%s on %s, %s", n_of(n_sh, "measurement"), days_txt(cs$shared_days),
                                 shared_day_txt(cs)))))
      },
      two_values = , two_sensors = {
        k <- cs$n_conflict %||% 0L; ex <- cs$conflict_example
        paste0(dated, ". ",
               sprintf(paste("On the time series sheet, %s has two measurements with different values at the",
                             "same date and time %s, out of %s."),
                       cs$id, if (k == 1) "once" else paste(big(k), "times"),
                       n_of(cs$n_measurements %||% 0L, "measurement")),
               if (!is.null(ex)) sprintf(" For example, both %s and %s on %s%s.", value(ex$values[1]),
                                         value(ex$values[2]), ex$date,
                                         if (nzchar(ex$time)) paste(" at", ex$time) else ""))
      },
      no_readings = {
        # A campaign whose measurements all fall on days it shares with its
        # neighbouring campaigns does have measurements, but the dates cannot
        # place them. The text says that instead of saying the campaign has
        # none.
        e_sh <- intersect(cs$empty, cs$empty_shared %||% integer(0))
        e <- setdiff(cs$empty, e_sh)
        one <- function(x) length(x) == 1L
        paste(c(dated,
                if (length(e) && length(e) == n) "none of them has measurements in the file"
                else if (length(e)) sprintf("the row%s for %s %s no measurements in the file",
                                            if (one(e)) "" else "s", periods(cs, e), if (one(e)) "has" else "have"),
                if (length(e_sh))
                  sprintf("the row%s for %s %s no measurements of %s own: all fall on days %s with the campaign before or after",
                          if (one(e_sh)) "" else "s", periods(cs, e_sh), if (one(e_sh)) "has" else "have",
                          if (one(e_sh)) "its" else "their", if (one(e_sh)) "it shares" else "they share")),
              collapse = "; ")
      },
      same_dates = paste0(sprintf("%s, %s %s", rows, if (n == 2L) "both" else "all", period(cs, 1L)),
                          if (length(cs$differ)) paste0(", with different ", differ_txt(cs$differ)) else ""),
      exact = rows,
      no_dates = sprintf("%s, %s", rows, no_dates_txt(cs)),
      spelling = sprintf("also written %s on the time series sheet", spellings_txt(cs$spellings %||% character(0))),
      dated)
    paste0(who, ": ", body)
  }
  sig <- vapply(cases, function(x) paste(x$id, .dup_key_group(x),
                                         paste(format(x$start), format(x$end), x$site, collapse = ";"),
                                         sep = "|"), "")
  entries <- lapply(split(cases, factor(sig, levels = unique(sig))), function(g) {
    cs <- g[[1]]
    cs$codes <- unique(vapply(g, function(x) as.character(x$code %||% NA_character_), ""))
    cs
  })
  e_ids <- vapply(entries, `[[`, "", "id")
  for (i in seq_along(entries)) entries[[i]]$name_code <- sum(e_ids == e_ids[i]) > 1L
  grp <- vapply(entries, .dup_key_group, "")
  lines <- vapply(entries, bullet, "", USE.NAMES = FALSE)
  kinds <- names(.DUP_KEY_GROUPS)
  # A lone kind keeps its heading: this finding has no sentence of its own for
  # one kind, and without the heading the description would not say why the
  # identifiers repeat.
  groups <- lapply(kinds, function(g) {
    h <- .DUP_KEY_GROUPS[[g]][["heading"]]
    .bullet_group(h, lines[grp == g], alone = gsub("{n}", big(sum(grp == g)), h, fixed = TRUE))
  })
  description <- .bullet_groups(.dup_key_opening(length(unique(e_ids))), groups)
  found <- kinds[kinds %in% grp]
  adv <- vapply(found, function(g) .DUP_KEY_GROUPS[[g]][["advice"]], "")
  if ("campaigns" %in% found) {
    # The example names are the ones the app would give the first such logger.
    cs1 <- entries[[which(grp == "campaigns")[1]]]
    nm <- vapply(cs1$plan %||% list(), `[[`, "", "new")
    if (length(nm) < 2L) nm <- paste0(cs1$id, c("_1", "_2"))
    adv[["campaigns"]] <- sprintf(adv[["campaigns"]], nm[1], nm[2])
  }
  at <- regexpr(": ", adv, fixed = TRUE)
  list(description = description,
       advice = .advice_lines(substring(adv, at + 2L), prefix = substr(adv, 1L, at - 1L),
                              about = "identifiers"),
       lines = lines[order(match(grp, kinds))],
       # The identifier each of those lines is about, in the same order.
       ids = e_ids[order(match(grp, kinds))])
}

#' The CROSSREF_DUPLICATE_KEY description alone (.dup_key_finding).
#' @keywords internal
#' @noRd
.dup_key_description <- function(cases) .dup_key_finding(cases)$description

#' The finding when its cases cannot be worked out: the opening and the
#' repeated identifiers, without kinds, and no advice of its own (the
#' glossary's general advice is shown).
#' @keywords internal
#' @noRd
.dup_key_plain <- function(ids) {
  ids <- unique(ids[!is.na(ids)])
  lines <- sprintf("Raw_data_identifier %s", ids)
  list(description = .bullet_groups(.dup_key_opening(length(ids)), list(.bullet_group("", lines))),
       advice = NA_character_, lines = lines, ids = ids)
}

#' The Review question's cases for one dataset: each identifier that is one
#' logger used in several campaigns, with its campaigns (dates, site, number of
#' measurements) and the identifier each campaign would get. The list is empty
#' when there is nothing to ask. This only detects: the answer comes back as
#' mdb_config(campaign_split =) and is applied by .apply_campaign_split() before
#' validation, so an answered identifier is no longer detected. Measurements on
#' a day that two campaigns of a logger share are left out of the campaign
#' counts. They are given as `n_shared` and `shared_days`, and the question asks
#' where they go, through mdb_config(campaign_shared_day =).
#' @keywords internal
#' @noRd
detect_campaign_split <- function(sheets, identifier = NULL, frozen = NULL,
                                  cases = .campaign_cases(sheets, frozen)) {
  cases <- Filter(function(cs) cs$kind %in% .CAMPAIGN_ASKED, cases)
  lapply(cases, function(cs) list(
    id = cs$id, sensor_code = cs$code,
    campaigns = data.frame(start = format(cs$start), end = format(cs$end), site = cs$site,
                           readings = cs$n_readings,
                           identifier = vapply(cs$plan, function(p) p$new, ""),
                           stringsAsFactors = FALSE),
    n_shared = as.integer(cs$n_shared %||% 0L),
    shared_days = if (identical(cs$kind, "shared_day")) format(cs$shared_days) else character(0)))
}

#' Move a Metadata row's start or end date from `from` to `to`: its
#' <prefix>_YEAR, _MONTH and _DAY columns, each written in the column's own
#' type (a month written "07" stays two digits), with a transformation record
#' naming the columns that changed. `which` is "start" or "end", for the record.
#' @keywords internal
#' @noRd
.cs_set_date <- function(meta, sheet, row, prefix, from, to, id, rdi, which) {
  parts <- c(YEAR = as.integer(format(to, "%Y")), MONTH = as.integer(format(to, "%m")),
             DAY = as.integer(format(to, "%d")))
  changed <- character(0)
  for (nm in names(parts)) {
    j <- find_col(meta, paste0(prefix, "_", nm))
    if (is.na(j)) next
    old <- meta[[j]]
    if (is.factor(old)) old <- as.character(old)
    v <- parts[[nm]]
    if (identical(suppressWarnings(as.integer(as.character(old[row]))), v)) next
    new <- if (is.character(old)) {
      o <- trimws(old[row])
      if (!is.na(o) && nchar(o) == 2L && startsWith(o, "0") && v < 10L) sprintf("%02d", v) else as.character(v)
    } else if (is.integer(old)) v else as.numeric(v)
    meta[[j]] <- old
    meta[[j]][row] <- new
    changed <- c(changed, names(meta)[j])
  }
  if (length(changed))
    record_transformation(id, stage = "campaign_shared_day", kind = "coerce_value",
      sheet = sheet, column = paste(changed, collapse = ", "), n_affected = 1L,
      original = format(from), canonical = format(to),
      # The word "measurements" is the one the shared-day question uses.
      note = sprintf(paste0("Moved the %s date of a campaign of %s from %s to %s, so that no campaign ",
                            "claims the day whose measurements were left out, as the submitter chose in the app."),
                     which, rdi, format(from), format(to)))
  meta
}

#' Give each campaign of the identifiers the submitter confirmed its own
#' identifier, <id>_1, <id>_2, ... in date order, on its Metadata row and on the
#' measurements within its dates. This is applied after clean and before
#' validation, like the unit answers (run_pipeline.R). The cases are worked out
#' again here from the data, with the same function the question used, so the
#' rename matches what was asked about. An identifier that is no longer a
#' settled campaign case is left alone.
#'
#' `shared_day` is the answer for the measurements on a day one campaign ends
#' and the next starts: "earlier", "later" or "remove", one answer for the whole
#' file. Without it, a logger with such measurements is left alone. With
#' "earlier" or "later", those measurements take that campaign's identifier and
#' only Raw_data_identifier values change. With "remove", they are left out, and
#' in the Metadata the earlier campaign then ends the day before and the later
#' one starts the day after. Either way, no Metadata row is added or removed.
#' @keywords internal
#' @noRd
.apply_campaign_split <- function(state, answers, shared_day = NULL) {
  answers <- unique(trimws(as.character(answers)))
  answers <- answers[!is.na(answers) & nzchar(answers)]
  if (!length(answers)) return(state)
  if (!(length(shared_day) == 1L && shared_day %in% .CAMPAIGN_SHARED_DAY)) shared_day <- NULL
  asked <- if (is.null(shared_day)) "campaigns" else .CAMPAIGN_ASKED
  norm <- state$norm
  dl <- extract_data_list(norm)
  big <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
  for (id in names(dl)) {
    sheets <- dl[[id]]
    todo <- Filter(function(cs) cs$kind %in% asked && cs$id %in% answers,
                   .campaign_cases(sheets, tryCatch(.campaign_frozen(state, id), error = function(e) NULL)))
    if (!length(todo)) next
    mn <- grep("^metadata$", names(sheets), ignore.case = TRUE, value = TRUE)[1]
    rc <- find_rdi_col(sheets[[mn]])
    drop <- list()   # sheet -> rows left out, removed last so the positions hold
    for (cs in todo) {
      sd <- cs$shared
      # The period each shared-day reading goes with (an index into cs$rows),
      # or none when they are left out.
      to <- if (!NROW(sd) || identical(shared_day, "remove")) integer(0)
            else if (identical(shared_day, "earlier")) sd$earlier else sd$later
      days_txt <- function(d) {
        d <- format(sort(unique(d)))
        if (length(d) == 1L) d else paste(paste(d[-length(d)], collapse = ", "), "and", d[length(d)])
      }
      for (i in seq_along(cs$plan)) {
        p <- cs$plan[[i]]
        mine <- if (length(to)) which(to == i) else integer(0)
        ts <- if (length(mine)) rbind(p$ts, sd[mine, c("sheet", "row"), drop = FALSE]) else p$ts
        sheets[[mn]][[rc]] <- as.character(sheets[[mn]][[rc]])
        sheets[[mn]][[rc]][p$meta_row] <- p$new
        # The wording follows the campaign question: Raw_data_identifier and
        # measurements.
        note <- sprintf(paste0("Gave the campaign from %s to %s%s its own Raw_data_identifier, %s, on its ",
                               "Metadata row and its %s measurement%s%s. Confirmed by the submitter in the app."),
                        format(cs$start[i]), format(cs$end[i]),
                        if (is.na(cs$site[i])) "" else paste0(" (site ", cs$site[i], ")"),
                        p$new, big(nrow(ts)), if (nrow(ts) == 1L) "" else "s",
                        if (length(mine)) sprintf(", %s of them on %s, which it shares with the campaign %s",
                                                  big(length(mine)), days_txt(sd$date[mine]),
                                                  if (identical(shared_day, "earlier")) "after" else "before")
                        else "")
        record_transformation(id, stage = "campaign_split", kind = "coerce_value",
          sheet = mn, column = "RAW_DATA_IDENTIFIER", n_affected = 1L,
          original = cs$id, canonical = p$new, note = note)
        for (s in unique(ts$sheet)) {
          tc <- find_rdi_col(sheets[[s]])
          sheets[[s]][[tc]] <- as.character(sheets[[s]][[tc]])
          sheets[[s]][[tc]][ts$row[ts$sheet == s]] <- p$new
          record_transformation(id, stage = "campaign_split", kind = "coerce_value",
            sheet = s, column = "RAW_DATA_IDENTIFIER", n_affected = sum(ts$sheet == s),
            original = cs$id, canonical = p$new, note = note)
        }
      }
      # Shared-day readings placed with a campaign were renamed with it above.
      if (!NROW(sd) || !identical(shared_day, "remove")) next
      for (s in unique(sd$sheet)) {
        on_s <- sd$sheet == s
        drop[[s]] <- c(drop[[s]], sd$row[on_s])
        record_transformation(id, stage = "campaign_shared_day", kind = "drop_row",
          sheet = s, column = "RAW_DATA_IDENTIFIER", n_affected = sum(on_s),
          original = cs$id, canonical = NA_character_,
          # The word "measurements" is the one the shared-day question uses.
          note = sprintf("Left out the %s measurement%s of %s on %s, %s, as the submitter chose in the app.",
                         big(sum(on_s)), if (sum(on_s) == 1L) "" else "s", cs$id, days_txt(sd$date[on_s]),
                         if (length(unique(sd$date[on_s])) > 1L)
                           "the days on which one campaign ends and the next starts"
                         else "the day one campaign ends and the next starts"))
      }
      # The earlier campaign now ends the day before, the later one starts the
      # day after, so no Metadata period claims the day that was left out.
      b <- unique(sd[, c("date", "earlier", "later")])
      for (j in seq_len(nrow(b))) {
        sheets[[mn]] <- .cs_set_date(sheets[[mn]], mn, cs$rows[b$earlier[j]], "END_DATE",
                                     b$date[j], b$date[j] - 1L, id, cs$id, "end")
        sheets[[mn]] <- .cs_set_date(sheets[[mn]], mn, cs$rows[b$later[j]], "START_DATE",
                                     b$date[j], b$date[j] + 1L, id, cs$id, "start")
      }
    }
    for (s in names(drop)) {
      gone <- unique(drop[[s]])
      if (length(gone)) sheets[[s]] <- sheets[[s]][-gone, , drop = FALSE]
    }
    dl[[id]] <- sheets
  }
  if (inherits(norm, "normalised_data")) norm$data <- dl else norm <- dl
  state$norm <- norm
  state
}
