# =============================================================================
# ts_conflict_step.R
#
# Decides whether a dataset with TS_VALUE_CONFLICT is blocked (Critical) or
# passes (Major). The conflict means two different values for one sensor at one
# timestamp. This runs in phase_clean after the timeseries duplicate-row
# collapse (step 7d) and the META_ID renumbering (step 8). The severity is
# frozen here and only emitted in phase_validate, so an automatic correction can
# never turn a block into a pass.
#
# ts_conflict_step_dataset() works in these steps:
#   1. Detect the conflicts.
#   2. Set sensor-failure values (e.g., -9999) to NA where they collide with a real temperature, and detect again.
#   3. Leave out timestamps that clash only because their time is blank or unusable.
#   4. Freeze the severity.
#   5. On a Major dataset only, set both values of an ambiguous pair to NA.
#
# The fractions behind the severity count conflicting timestamps once across
# value columns, over the timeseries rows after the collapse. The batch wrapper
# adds a fail-closed layer: any error freezes the severity as Critical.
#
# Depends (run time): .ts_value_conflicts / .ts_conflict_summary / .TS_EMPTY_FLAGS
# (validate_timeseries.R), find_ts_sheets / find_rdi_col (validate_crossref.R),
# .cad_time_unusable / .cad_int (cadence_probe.R), make_flag (flags.R).
# =============================================================================

# data.table is imported via NAMESPACE (import(data.table)); no library() needed.

# ---- severity policy ---------------------------------------------------------
# The result is CRITICAL when either limit is exceeded, counted on the conflicts
# that remain after the lossless corrections. These constants are the step's
# own: they parallel the cadence probe's limits but are independent of them.
.TS_CONFLICT_DATASET_TOL <- 0.01   # >1% of the dataset's TS rows in conflict
.TS_CONFLICT_SENSOR_TOL  <- 0.05   # >5% of any one sensor's rows in conflict

# ---- post-collapse row totals (the fraction DENOMINATOR) --------------------
# These counts are taken on the same sheets that .ts_value_conflicts scans (all
# sheets with a Raw_data_identifier column), after the duplicate-row collapse,
# never from the cadence probe's counts, which are taken before it. Only the
# identifier column is used, which keeps this cheap on very large files.
.tcs_row_totals <- function(sheets) {
  ts_names <- if (exists("find_ts_sheets", mode = "function")) find_ts_sheets(sheets)
              else names(sheets)
  parts <- list()
  for (nm in ts_names) {
    df <- sheets[[nm]]
    if (is.null(df) || !is.data.frame(df) || !nrow(df)) next
    rci <- if (exists("find_rdi_col", mode = "function")) find_rdi_col(df)
           else grep("raw[_. ]data[_. ]ident", names(df), ignore.case = TRUE, value = TRUE)[1]
    if (is.na(rci)) next
    rdi <- as.character(df[[rci]]); rdi <- rdi[!is.na(rdi)]
    if (length(rdi)) parts[[length(parts) + 1L]] <- data.table(rdi = rdi)
  }
  if (!length(parts))
    return(list(dataset = 0L, per_rdi = data.table(rdi = character(0), rows = integer(0))))
  all <- rbindlist(parts)
  list(dataset = nrow(all), per_rdi = all[, .(rows = .N), by = rdi])
}

# ---- parse a "y|m|d|tm" stamp into its fields (empty tm safe) ----------------
# The stamp's fields are cut out by position with regular expressions rather
# than with tstrsplit(), because a stamp whose time is missing ends in "|",
# which tstrsplit() would drop, shifting the fields.
.tcs_stamp_fields <- function(stamp) {
  data.table(
    cy  = sub("^([^|]*)\\|.*$", "\\1", stamp),
    cm  = sub("^[^|]*\\|([^|]*)\\|.*$", "\\1", stamp),
    cd  = sub("^(?:[^|]*\\|){2}([^|]*)\\|.*$", "\\1", stamp, perl = TRUE),
    ctm = sub("^(?:[^|]*\\|){3}(.*)$", "\\1", stamp, perl = TRUE))
}

# A stamp's date is unreadable when the year is not between 1000 and 3000, the
# month is not between 1 and 12 or the day is not between 1 and 31. This is the
# test of .cad_daynum_lookup (cadence_probe.R), except that .cad_daynum_lookup
# also treats the year 1899 (the Excel epoch placeholder) as unreadable.
.tcs_date_na <- function(cy, cm, cd) {
  y <- .cad_int(cy); m <- .cad_int(cm); d <- .cad_int(cd)
  !(!is.na(y) & !is.na(m) & !is.na(d) &
    y >= 1000 & y <= 3000 & m >= 1 & m <= 12 & d >= 1 & d <= 31)
}

# ---- step 0.5: subtract time-artifact stamps from the conflict set -----------
# Drops the conflicting timestamps whose collision is caused by an unusable
# time, not by different values. For each conflicting (RDI, stamp), the stamp is
# parsed, the sensor's number of distinct times is looked up, and the stamp is
# dropped when the shared unusable-time test says the collision is a time
# artifact. Stamps are matched exactly on (RDI, stamp), so a day with both
# artifact stamps and genuine-time stamps keeps its real conflicts.
.tcs_exclude_time_artifacts <- function(conf, rdi_stats) {
  if (!nrow(conf)) return(list(residual = conf, n_excluded_stamps = 0L))
  keys <- unique(conf[, .(rdi, stamp)])
  fld  <- .tcs_stamp_fields(keys$stamp)
  keys[, date_na := .tcs_date_na(fld$cy, fld$cm, fld$cd)]
  keys[, tm := fld$ctm]
  # The number of distinct times of each sensor comes from the cadence probe. A
  # sensor the probe does not know, e.g., one on a sheet without a time that the
  # probe skipped, gets a large value, so that the 00:00 rule cannot fire. Only
  # stamps with a blank time or a broken date are then excluded.
  ntd <- if (!is.null(rdi_stats) && nrow(rdi_stats))
           rdi_stats[, .(rdi, rdi_ntd = n_time_distinct)] else
           data.table(rdi = character(0), rdi_ntd = integer(0))
  keys[ntd, rdi_ntd := i.rdi_ntd, on = "rdi"]
  keys[is.na(rdi_ntd), rdi_ntd := 999L]
  keys[, artifact := .cad_time_unusable(tm, date_na, rdi_ntd)]

  excl <- keys[artifact == TRUE, .(rdi, stamp)]
  if (!nrow(excl)) return(list(residual = conf, n_excluded_stamps = 0L))
  residual <- conf[!excl, on = c("rdi", "stamp")]
  list(residual = residual, n_excluded_stamps = nrow(excl))
}

# ---- freeze the dual-gate severity on a residual conflict set ----------------
.tcs_freeze_severity <- function(residual, row_totals) {
  if (is.null(residual) || !nrow(residual))
    return(list(severity = NA_character_, n_residual_stamps = 0L,
                dataset_frac = 0, sensor_fracs = data.table(
                  rdi = character(0), n_stamps = integer(0), rows = integer(0),
                  frac = numeric(0))))
  # Numerator = distinct conflicting timestamps, deduped across value columns.
  per <- unique(residual[, .(rdi, stamp)])[, .(n_stamps = .N), by = rdi]
  per[row_totals$per_rdi, rows := i.rows, on = "rdi"]
  per[is.na(rows), rows := 0L]
  per[, frac := fifelse(rows > 0L, n_stamps / rows, 1)]

  n_res    <- sum(per$n_stamps)
  ds_rows  <- max(row_totals$dataset, 1L)
  ds_frac  <- n_res / ds_rows
  critical <- ds_frac > .TS_CONFLICT_DATASET_TOL | any(per$frac > .TS_CONFLICT_SENSOR_TOL)
  list(severity     = if (isTRUE(critical)) "CRITICAL" else "MAJOR",
       n_residual_stamps = n_res,
       dataset_frac = ds_frac,
       sensor_fracs = per[order(-frac)])
}

# ---- RDI -> LOGGER_CODE map from METADATA (per-logger conflict grouping) ------
# Maps each Raw_data_identifier (RDI) to its LOGGER_CODE in the Metadata sheet.
# A logger (e.g., a TMS-4) carries several sensors, each with its own RDI, on
# one clock, so .tcs_build_flag reports a conflict per logger with its affected
# sensors listed. The map is empty when the Metadata sheet has no LOGGER_CODE
# column, and the finding then lists the sensors without grouping them.
.tcs_rdi_logger_map <- function(meta) {
  none <- setNames(character(0), character(0))
  if (is.null(meta) || !is.data.frame(meta) || !nrow(meta)) return(none)
  rci <- grep("^RAW_DATA_IDENTIFIER$", names(meta), ignore.case = TRUE, value = TRUE)[1]
  lcc <- grep("^LOGGER_CODE$",         names(meta), ignore.case = TRUE, value = TRUE)[1]
  if (is.na(rci) || is.na(lcc)) return(none)
  rdi <- trimws(as.character(meta[[rci]])); lg <- trimws(as.character(meta[[lcc]]))
  keep <- !is.na(rdi) & nzchar(rdi) & !duplicated(rdi)
  m <- lg[keep]; m[is.na(m) | !nzchar(m)] <- NA_character_
  setNames(m, rdi[keep])
}

# ---- frozen TS_VALUE_CONFLICT flag (message built once, at freeze) -----------
# Fills in `sample` for one residual row: the three smallest distinct values
# found on the timeseries sheets for its RDI, timestamp and value column, comma
# separated, or NA when none is found.
#
# The scan, .ts_value_conflicts, leaves `sample` empty. Building it for every
# conflicting group would be slow, as a large file can have millions of them,
# and the rows the finding quotes are only known after
# .tcs_exclude_time_artifacts() has run. Filling it at scan time for, e.g., the
# groups with the largest spread could leave NA in the finding when those groups
# are then excluded. So it is filled only for the rows that are quoted, by
# .tcs_fill_example_sample.
#' @noRd
.tcs_sample_for_row <- function(row, sheets) {
  parts <- strsplit(as.character(row$stamp), "|", fixed = TRUE)[[1]]
  if (length(parts) < 4L) return(NA_character_)
  vc <- as.character(row$value_col)
  # The values are collected from every timeseries sheet: since v0.9.97 a
  # conflict can be one measurement given on two sheets (see
  # .ts_value_conflicts), so the first sheet that holds it has only one of the
  # values.
  found <- numeric(0)
  for (nm in if (exists("find_ts_sheets", mode = "function")) find_ts_sheets(sheets)
             else names(sheets)) {
    df <- sheets[[nm]]
    if (is.null(df) || !is.data.frame(df) || !nrow(df) || !(vc %in% names(df))) next
    rci <- if (exists("find_rdi_col", mode = "function")) find_rdi_col(df)
           else grep("raw[_. ]data[_. ]ident", names(df), ignore.case = TRUE, value = TRUE)[1]
    if (is.na(rci)) next
    nmu <- toupper(names(df))
    yi <- which(nmu == "YEAR")[1]; mi <- which(nmu == "MONTH")[1]
    di <- which(nmu == "DAY")[1];  ti <- which(.tsc_is_time_col(nmu))[1]
    hit <- as.character(df[[rci]]) == as.character(row$rdi) &
      (if (!is.na(yi)) as.character(df[[yi]]) == parts[1] else TRUE) &
      (if (!is.na(mi)) as.character(df[[mi]]) == parts[2] else TRUE) &
      (if (!is.na(di)) as.character(df[[di]]) == parts[3] else TRUE) &
      (if (!is.na(ti)) as.character(df[[ti]]) == parts[4] else TRUE)
    hit[is.na(hit)] <- FALSE
    if (!any(hit)) next
    v <- suppressWarnings(as.numeric(df[[vc]][hit]))
    found <- c(found, v[!is.na(v)])
  }
  if (!length(found)) return(NA_character_)
  paste(utils::head(sort(unique(found)), 3), collapse = ", ")
}

# Fill the sample on the rows .tcs_build_flag() will quote (the finding's example
# and the examples of each case of its advice, .tcs_cases), leaving the rest NA.
#' @noRd
.tcs_fill_example_sample <- function(residual, sheets, rows_per_rdi = NULL) {
  if (is.null(residual) || !nrow(residual) || !("spread" %in% names(residual)))
    return(residual)
  i <- which.max(residual$spread)
  if (!length(i)) return(residual)
  cs <- .tcs_cases(residual, .tcs_two_sensor_ids(residual, rows_per_rdi))
  for (j in unique(c(i, unlist(lapply(cs, `[[`, "example"))))) {
    residual$sample[j] <- tryCatch(.tcs_sample_for_row(residual[j, ], sheets),
                                   error = function(e) NA_character_)
  }
  residual
}

# The identifiers that look like two sensors stored under one name. They get
# their own sentence in the TS_VALUE_CONFLICT description and their own advice
# case, "two_sensors". An identifier counts when its moments (dates and times)
# with conflicting values number at least a quarter of its timeseries rows,
# counted after the clean phase has merged exact copies (e.g., 1 moment on 4
# rows, but not 1 on 5). When two sensors' series are merged in full under one
# identifier, each moment has two rows, so there is about one conflicting moment
# for every two rows.
# The check counts moments, not rows of the conflict table (`residual`), because
# on a sheet with a column per sensor, one moment gives a conflict row for each
# column.
#' @noRd
.tcs_two_sensor_ids <- function(residual, rows_per_rdi) {
  if (is.null(rows_per_rdi) || !nrow(rows_per_rdi) || is.null(residual) || !nrow(residual))
    return(character(0))
  u <- unique(as.data.frame(residual)[, c("rdi", "stamp")])
  nc <- table(u$rdi)
  rows <- rows_per_rdi$rows[match(names(nc), rows_per_rdi$rdi)]
  names(nc)[!is.na(rows) & as.integer(nc) >= 0.25 * rows]
}

# The values are compared as they are, whatever the size of the difference. A
# measurement recorded twice is identical and shows no measurement noise, while
# two real sensors side by side give nearly the same values, so a limit allowing
# for a sensor's accuracy cannot tell a duplicate record from two sensors, and
# would invite dropping a real second sensor. Every conflict needs the file
# fixed anyway; the examples let the submitter see which it is. The accuracy
# rule (GUM / ISO 13528, datasheets, Sensor_accuracy) is archived under the git
# tag ts-conflict-gum-archive.
#
# The cases the advice names: "two_sensors", the moments of the identifiers that
# look like two sensors, all of them, and "differ", every other moment. A moment
# of an identifier is in one case only. Each case: its residual rows, its
# moments, its identifiers and the rows quoted as its examples: "two_sensors" its
# widest difference; "differ" its smallest and its largest, at two moments (a
# sheet with a column per sensor has a row per column at one moment), or the
# largest alone when it has one moment. Only the cases found.
#' @noRd
.tcs_cases <- function(residual, two) {
  r <- as.data.frame(residual)
  rest <- !(r$rdi %in% two)
  pick <- list(two_sensors = which(!rest), differ = which(rest))
  pick <- pick[lengths(pick) > 0L]
  moment <- paste(r$rdi, r$stamp, sep = "\r")
  lapply(stats::setNames(names(pick), names(pick)), function(nm) {
    ix <- pick[[nm]]
    widest <- ix[which.max(r$spread[ix])]
    example <- if (nm == "two_sensors") widest else {
      smallest <- ix[which.min(r$spread[ix])]
      elsewhere <- ix[moment[ix] != moment[smallest]]
      if (length(elsewhere)) c(smallest, elsewhere[which.max(r$spread[elsewhere])]) else widest
    }
    list(rows = ix,
         moments = length(unique(moment[ix])),
         ids = unique(as.character(r$rdi[ix])),
         example = example)
  })
}

# The finding's advice: one line for each case found, with examples taken from
# the measurements, followed by the closing line about the raw data. The opening
# line saying how many kinds of problem were found, and the numbers, are added
# only when both cases are found, because the description already says what is
# wrong. The other findings that list their cases do the same (.advice_lines).
# When a case's line is the only one, it is kept whole: the name of its kind of
# problem carries the identifiers or the number of timestamps counted, so it is
# not a prefix that can be dropped.
#' @noRd
.tcs_case_advice <- function(residual, two) {
  cs <- .tcs_cases(residual, two)
  if (!length(cs)) return(NA_character_)
  r <- as.data.frame(residual)
  big <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
  and_list <- function(x) {
    x <- as.character(x)
    if (length(x) > 5L) return(sprintf("%s and %d more", paste(x[1:5], collapse = ", "), length(x) - 5L))
    if (length(x) <= 1L) x else paste(paste(x[-length(x)], collapse = ", "), "and", x[length(x)])
  }
  when <- function(stamp) {
    p <- strsplit(as.character(stamp), "|", fixed = TRUE)[[1]]
    if (length(p) < 3L) return(paste("at", paste(p, collapse = " ")))
    n <- suppressWarnings(as.integer(p[1:3]))
    d <- if (!anyNA(n)) sprintf("%04d-%02d-%02d", n[1], n[2], n[3]) else paste(p[1:3], collapse = "-")
    if (length(p) >= 4L && !is.na(p[4]) && nzchar(p[4])) sprintf("on %s at %s", d, p[4]) else sprintf("on %s", d)
  }
  values <- function(sample) {
    v <- if (is.na(sample) || !nzchar(sample)) character(0) else trimws(strsplit(sample, ",", fixed = TRUE)[[1]])
    if (length(v) == 2L) sprintf("both %s and %s", v[1], v[2])
    else if (length(v) > 2L) sprintf("the values %s", and_list(v))
    else "two different values"
  }
  # "For example, A has both 1 and 2 on ..., and B has both 3 and 4 on ...".
  example <- function(c) {
    e <- r[c$example, , drop = FALSE]
    sprintf("For example, %s.", paste(sprintf("%s has %s %s", e$rdi,
      vapply(e$sample, values, character(1), USE.NAMES = FALSE),
      vapply(e$stamp, when, character(1), USE.NAMES = FALSE)), collapse = ", and "))
  }
  # The identifiers in the "two sensors" line of the advice are listed in
  # natural order, with a number in a name read as a number (e.g., L2 before
  # L10; see .tcs_natural_sort), as the description of the same finding does
  # (rdi_list in .tcs_build_flag). Otherwise, the advice would list them in the
  # order they come in `residual` (the table of conflicts), and one finding
  # could give the same sensors in two different orders.
  text <- list(
    two_sensors = function(c) sprintf(paste("Two sensors stored under one identifier: %s. %s Keep both: give each",
                                            "sensor its own identifier, with its own Metadata row."),
                                      and_list(.tcs_natural_sort(c$ids)), example(c)),
    differ = function(c) sprintf(paste("Different values at one moment (%s timestamp%s). %s Check which value is",
                                       "right: if it is the same measurement written twice (for example with a",
                                       "different number of decimals), keep one; if two sensors are stored under",
                                       "one identifier, give each its own identifier, with its own Metadata row;",
                                       "if one value is wrong, correct or remove it."),
                                 big(c$moments), if (c$moments == 1L) "" else "s", example(c)))
  # The closing line ends at "data rows", like the glossary's longer version,
  # and does not send the submitter to the MDB team.
  .advice_lines(vapply(names(cs), function(k) text[[k]](cs[[k]]), character(1), USE.NAMES = FALSE),
                prefix = NA_character_, about = "measurements",
                closing = paste("It may well be that the original raw data the submission was built from is",
                                "needed to resolve this. If it is no longer available, you may need to remove",
                                "the corresponding data rows."))
}

# Sorts names in natural order, reading each number in a name as a number: L2
# before L10, S9 before S10. Each run of digits is padded to one width for the
# comparison only, and ties fall back to the names as given.
#' @noRd
.tcs_natural_sort <- function(x) {
  x <- as.character(x)
  if (length(x) < 2L) return(x)
  key <- ifelse(is.na(x), "", x)
  m <- gregexpr("[0-9]+", key)
  regmatches(key, m) <- lapply(regmatches(key, m), function(d)
    paste0(strrep("0", pmax(0L, 20L - nchar(d))), d))
  x[order(key, x)]
}

.tcs_build_flag <- function(residual, severity, rdi_logger = NULL, rows_per_rdi = NULL) {
  if (is.null(residual) || !nrow(residual) || is.na(severity))
    return(if (exists(".TS_EMPTY_FLAGS")) .TS_EMPTY_FLAGS else
           make_flag(character(0), character(0), character(0), character(0), character(0))[0, ])
  s <- .ts_conflict_summary(as.data.frame(residual))
  # The date in full, zero padded (2021-05-20, never 2021-5-20), as the advice
  # writes it.
  fmt_stamp <- function(x) vapply(strsplit(x, "|", fixed = TRUE), function(p) {
    if (length(p) < 4L) return(paste(p, collapse = " "))
    n <- suppressWarnings(as.integer(p[1:3]))
    d <- if (!anyNA(n)) sprintf("%04d-%02d-%02d", n[1], n[2], n[3]) else paste(p[1:3], collapse = "-")
    sprintf("%s %s", d, p[4])
  }, character(1))
  ex <- residual[which.max(residual$spread), ]
  ex_str <- sprintf("%s at %s has %s", ex$rdi, fmt_stamp(ex$stamp), ex$sample)
  rdi_list <- function(rdis) {
    rdis <- .tcs_natural_sort(rdis)
    shown <- paste(utils::head(rdis, 5L), collapse = ", ")
    if (length(rdis) > 5L) sprintf("%s and %d more", shown, length(rdis) - 5L) else shown
  }
  # When the map has loggers for these sensors, the sensors are listed under
  # their logger, so a logger with four sensors reads as one event. Otherwise,
  # when there is no map or none of these sensors has a logger in Metadata, the
  # sensors are listed flat. Loggers come in natural order (L2 before L10) and
  # sensors without a logger come last, as "no logger in Metadata (X, Y)". A
  # logger whose only sensor has the same name is written once, never as "L1
  # (L1)".
  affected_clause <- function(rdis) {
    lg <- if (is.null(rdi_logger) || !length(rdi_logger)) rep(NA_character_, length(rdis))
          else unname(rdi_logger[rdis])
    none <- is.na(lg) | !nzchar(lg)
    if (all(none)) return(sprintf("on these sensors: %s", rdi_list(rdis)))
    byl <- split(rdis[!none], lg[!none])
    byl <- byl[.tcs_natural_sort(names(byl))]
    items <- vapply(names(byl), function(L) {
      ids <- .tcs_natural_sort(byl[[L]])
      if (length(ids) == 1L && identical(ids, L)) L
      else sprintf("%s (%s)", L, paste(utils::head(ids, 4L), collapse = ", "))
    }, character(1), USE.NAMES = FALSE)
    if (any(none))
      items <- c(items, sprintf("no logger in Metadata (%s)",
                                paste(utils::head(.tcs_natural_sort(rdis[none]), 4L), collapse = ", ")))
    extra <- if (length(items) > 5L) sprintf(" and %d more", length(items) - 5L) else ""
    sprintf("on these loggers: %s%s", paste(utils::head(items, 5L), collapse = "; "), extra)
  }
  # The count, the number of conflict rows (one per RDI, timestamp and value
  # column), is written with a thousands separator, as in the advice, and the
  # verb agrees with it (e.g., "1 timestamp carries", "2 timestamps carry").
  big <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
  by_n <- function(k, one, many) if (identical(as.integer(k), 1L)) one else many
  lead <- sprintf(paste0(
    "A sensor can only record one value at a given moment, so each ",
    "Raw_data_identifier should have a single measurement per date and time. ",
    "Here, %s %s more than one value for the same sensor, after ",
    "setting aside repeats caused by a missing or unreadable time of day."),
    big(s$n), by_n(s$n, "timestamp carries", "timestamps carry"))
  two <- .tcs_two_sensor_ids(residual, rows_per_rdi)
  two_txt <- if (length(two))
    sprintf(paste0("Many moments of %s have two different values: this looks like two sensors stored ",
                   "under one identifier. Give each sensor its own identifier, with its own Metadata row."),
            rdi_list(two))
  # For every other moment, the values are compared as they are. Where the
  # values come from is for the submitter to say, from the examples in the
  # advice, so the description only names the loggers.
  rest <- setdiff(s$rdis, two)
  rest_txt <- if (length(rest))
    sprintf(if (length(two)) "At the other moments the values differ, %s." else "They have different values, %s.",
            affected_clause(rest))
  desc <- paste(c(lead, two_txt, rest_txt, sprintf("Example: %s.", ex_str)), collapse = " ")
  # The advice for the cases found in this file, shown in place of the
  # glossary's general one (.OWN_FIX_FLAGS).
  sugg <- .tcs_case_advice(residual, two)
  make_flag(severity, "TS_VALUE_CONFLICT", "RAW_DATA_IDENTIFIER", desc, sugg)
}

# =============================================================================
# LOSSLESS GARBAGE-SENTINEL RESOLUTION (placement-aware, alias-corrected)
# =============================================================================
# A temperature conflict between a real measurement and a sensor-failure value
# (e.g., 21.4 and -9999) is not a genuine disagreement. The failure value's cell
# is set to NA, which loses no real measurement and is safer than dropping the
# row, which in wide format would also discard the row's other columns. This is
# done only when one other distinct value is left at that timestamp and it is
# within the plausible range for the sensor's placement, or when every value at
# the timestamp is a failure value. The ranges are those of validate_temperature
# for air, surface soil and buried soil, in polar or temperate regions, never
# one global range. Only temperature columns are touched, so a raw soil-moisture
# value of 999 is never mistaken for a failure value.

# Rewrites MICROCLIMATE_MEASUREMENT to "TEMPERATURE" in the Metadata rows whose
# value is an alias for temperature (e.g., "Soil temperature", "Air
# temperature"). The pipeline's own alias rewrite runs in phase_validate, after
# this step in phase_clean. Without this function, a sensor described as "Soil
# temperature" would not be found as a temperature sensor here (.temp_find_rdis
# looks for TEMPERATURE), so its failure values would never be replaced by NA.
.tcs_normalise_temp_meta <- function(metadata_df) {
  if (is.null(metadata_df) || !is.data.frame(metadata_df) || !nrow(metadata_df))
    return(metadata_df)
  mc_col <- grep("^MICROCLIMATE_MEASUREMENT$", names(metadata_df),
                 ignore.case = TRUE, value = TRUE)[1]
  if (is.na(mc_col) || !exists(".mc_match_temp_alias", mode = "function"))
    return(metadata_df)
  vals <- as.character(metadata_df[[mc_col]])
  aliased <- vapply(vals, function(v) isTRUE(.mc_match_temp_alias(v)$matched),
                    logical(1))
  vals[aliased] <- "TEMPERATURE"
  metadata_df[[mc_col]] <- vals
  metadata_df
}

.tcs_metadata_sheet <- function(sheets) {
  nm <- names(sheets)
  i  <- which(grepl("^metadata$", nm, ignore.case = TRUE))[1]
  if (is.na(i)) NULL else sheets[[i]]
}

# Collects the temperature information that the corrections need for one
# dataset. It gives which RDIs are temperature sensors, the plausible range for
# each one's placement (band_lo and band_hi), and a lookup of the measurement of
# each (RDI, value column), so that a non-temperature column on a wide sheet is
# left out. If the temperature functions are not available, the result lists no
# temperature sensors and the correction of failure values does nothing, so it
# can never be wrong.
.tcs_temp_context <- function(sheets) {
  none <- list(temp_rdis = character(0), band_lo = setNames(numeric(0), character(0)),
               band_hi = setNames(numeric(0), character(0)),
               col_measure = function(rdi, vc) NA_character_)
  meta <- .tcs_normalise_temp_meta(.tcs_metadata_sheet(sheets))
  if (is.null(meta) || !exists(".temp_find_rdis", mode = "function") ||
      !exists(".TEMP_RANGE_BOUNDS")) return(none)
  fr <- .temp_find_rdis(meta)
  if (!length(fr$rdis)) return(none)
  polar <- if (exists(".temp_polar_per_rdi", mode = "function"))
             .temp_polar_per_rdi(meta, fr$rdis) else setNames(rep(FALSE, length(fr$rdis)), fr$rdis)
  key <- paste0(fr$domain[fr$rdis], "_", ifelse(polar[fr$rdis], "polar", "temperate"))
  bounds <- lapply(key, function(k) .TEMP_RANGE_BOUNDS[[k]] %||% .TEMP_RANGE_BOUNDS$air_temperate)
  lo <- setNames(vapply(bounds, `[[`, numeric(1), 1L), fr$rdis)
  hi <- setNames(vapply(bounds, `[[`, numeric(1), 2L), fr$rdis)
  lookup <- if (exists(".temp_sensor_measurement_lookup", mode = "function"))
              .temp_sensor_measurement_lookup(meta) else function(rdi, vc) NA_character_
  list(temp_rdis = fr$rdis, band_lo = lo, band_hi = hi, col_measure = lookup)
}

# TRUE for values within tolerance of any temperature failure sentinel.
.tcs_is_sentinel <- function(v) {
  if (!exists(".TEMP_FAILURE_SENTINELS")) return(rep(FALSE, length(v)))
  tol <- if (exists(".TEMP_FAILURE_SENTINEL_TOL")) .TEMP_FAILURE_SENTINEL_TOL else 0.01
  out <- rep(FALSE, length(v))
  for (s in .TEMP_FAILURE_SENTINELS) out <- out | (abs(v - s) <= tol)
  out & !is.na(v)
}

# Whether `v` could contain a sentinel (a sensor-failure value such as -9999) at
# all, judged from its range alone. This takes two C-level passes (minimum and
# maximum) instead of one full-length pass per sentinel value, and it runs
# before any data.table is built.
#
# The answer is deliberately permissive: it can be TRUE when no sentinel is
# present, but is never FALSE when one is. Every sentinel (-9999, -9998, 9999,
# -999, 999, -100) lies far outside plausible temperatures, so for ordinary data
# the range excludes all of them and the caller can skip the column entirely.
#' @noRd
.tcs_sentinel_possible <- function(v) {
  if (!exists(".TEMP_FAILURE_SENTINELS")) return(FALSE)
  tol <- if (exists(".TEMP_FAILURE_SENTINEL_TOL")) .TEMP_FAILURE_SENTINEL_TOL else 0.01
  # na.rm rather than subsetting: v[!is.na(v)] would copy the whole column.
  vmin <- suppressWarnings(min(v, na.rm = TRUE))
  vmax <- suppressWarnings(max(v, na.rm = TRUE))
  if (!is.finite(vmin) || !is.finite(vmax)) return(FALSE)   # all-NA / empty
  any(vmin <= .TEMP_FAILURE_SENTINELS + tol &
      vmax >= .TEMP_FAILURE_SENTINELS - tol)
}

# Returns those of `rdis` for which the value column `vc` holds temperature, so
# that the corrections that overwrite cells may touch it. A column counts as
# temperature when the Metadata lookup gives TEMPERATURE as its measurement.
# When the lookup gives no answer, it counts only if it is the sheet's single
# value column (long format, where a temperature sensor's one value column is
# its measurement). On a wide sheet with several value columns, an unanswered
# lookup is not taken as temperature, so a neighbouring soil-moisture column is
# never overwritten.
.tcs_temp_scoped_rdis <- function(rdis, vc, temp_ctx, single_vc) {
  rdis <- unique(rdis)
  if (!length(rdis)) return(rdis)
  ok <- vapply(rdis, function(r) {
    m <- temp_ctx$col_measure(r, vc)
    if (!is.na(m)) return(toupper(m) == "TEMPERATURE")
    isTRUE(single_vc)
  }, logical(1))
  rdis[ok]
}

# Blank temperature failure-sentinel cells to NA where doing so leaves a single
# in-range survivor (or where the whole stamp is garbage). Returns the mutated
# sheets + a per-cell manifest + the count of stamps resolved.
.tcs_sentinel_to_na <- function(sheets, temp_ctx) {
  none <- list(sheets = sheets, manifest = data.table(
    rdi = character(0), stamp = character(0), value_col = character(0),
    old_value = numeric(0)), n_cells = 0L, n_stamps = 0L)
  if (!length(temp_ctx$temp_rdis)) return(none)
  ts_names <- if (exists("find_ts_sheets", mode = "function")) find_ts_sheets(sheets)
              else names(sheets)
  man <- list(); n_cells <- 0L; n_stamps <- 0L
  for (nm in ts_names) {
    df <- sheets[[nm]]
    if (is.null(df) || !is.data.frame(df) || !nrow(df)) next
    rci <- if (exists("find_rdi_col", mode = "function")) find_rdi_col(df)
           else grep("raw[_. ]data[_. ]ident", names(df), ignore.case = TRUE, value = TRUE)[1]
    if (is.na(rci)) next
    nmu <- toupper(names(df))
    yi <- which(nmu == "YEAR")[1]; mi <- which(nmu == "MONTH")[1]
    di <- which(nmu == "DAY")[1];  ti <- which(.cad_is_time_col(nmu))[1]
    vcs <- if (exists(".temp_value_cols", mode = "function")) .temp_value_cols(df)
           else names(df)[!(nmu %in% c("RAW_DATA_IDENTIFIER","YEAR","MONTH","DAY") |
                            .cad_is_time_col(nmu))]
    vcs <- setdiff(vcs, names(df)[rci == names(df)])
    rdi <- as.character(df[[rci]])
    yv <- if (!is.na(yi)) as.character(df[[yi]]) else rep("", nrow(df))
    mv <- if (!is.na(mi)) as.character(df[[mi]]) else rep("", nrow(df))
    dv <- if (!is.na(di)) as.character(df[[di]]) else rep("", nrow(df))
    tv <- if (!is.na(ti)) as.character(df[[ti]]) else rep("", nrow(df))

    for (vc in vcs) {
      val <- suppressWarnings(as.numeric(df[[vc]]))
      # First check, on the column's range, before anything is allocated. A
      # timestamp can only be resolved here if it holds a failure value
      # (`resolvable` below requires n_sent >= 1L), so a column without any
      # cannot produce a single resolution, and everything after this line would
      # be wasted, including building a 7-column data.table over the whole sheet
      # and grouping more than 40 million rows.
      #
      # This is not a corner case: screening all 72 submissions under 40 MB
      # found none that resolves a failure value, while this function took 1062
      # s on one file of 41.9 million rows, about 45% of that run, and blanked
      # nothing.
      #
      # This check is valid here but not in .tcs_na_collapse, which acts on two
      # plausible values that are not failure values; requiring a failure value
      # there would disable it.
      if (!.tcs_sentinel_possible(val)) next
      d <- data.table(ri = seq_len(nrow(df)), rdi = rdi, y = yv, m = mv, d = dv,
                      tm = tv, val = val)
      # Keep only temperature: the sensor must be a temperature sensor and this
      # column must hold temperature for it. This is the guard that keeps
      # soil-moisture columns on wide sheets out (see the helper that collects
      # the temperature context).
      d <- d[!is.na(rdi) & !is.na(val) & rdi %in% temp_ctx$temp_rdis]
      if (!nrow(d)) next
      keep_rdi <- .tcs_temp_scoped_rdis(d$rdi, vc, temp_ctx, length(vcs) == 1L)
      d <- d[rdi %in% keep_rdi]
      if (!nrow(d)) next
      d[, is_sent := .tcs_is_sentinel(val)]
      # Second check, exact, on the temperature rows only. The first check uses
      # the column's range and is permissive, so it can pass a column whose
      # failure-like values all belong to non-temperature sensors. Again,
      # without a failure value nothing can be resolved.
      if (!any(d$is_sent)) next
      # The range limits are looked up only after the two checks, on purpose.
      # band_lo and band_hi are vectors named by RDI. These two lines therefore
      # look up every row by name and allocate two full-length numeric columns
      # (about 670 MB on a file of 41.9 million rows), only for the aggregation
      # below to use the first value of each group. After the checks they run
      # only when a resolution is possible.
      d[, lo := temp_ctx$band_lo[rdi]]
      d[, hi := temp_ctx$band_hi[rdi]]
      g <- d[, .(nd = uniqueN(val), n_nonsent = uniqueN(val[!is_sent]),
                 n_sent = sum(is_sent),
                 survivor = if (uniqueN(val[!is_sent]) == 1L) val[!is_sent][1] else NA_real_,
                 lo = lo[1], hi = hi[1]),
             by = .(rdi, y, m, d, tm)]
      # Resolvable: a genuine collision (nd>=2) with >=1 sentinel, where either a
      # single in-range non-sentinel survives, or the whole stamp is garbage.
      g[, resolvable := nd >= 2L & n_sent >= 1L &
          ((n_nonsent == 1L & survivor >= lo & survivor <= hi) | n_nonsent == 0L)]
      rz <- g[resolvable == TRUE]
      if (!nrow(rz)) next
      # Cells to blank: the sentinel-valued rows at resolvable stamps.
      hit <- d[rz[, .(rdi, y, m, d, tm)], on = c("rdi","y","m","d","tm"), nomatch = NULL]
      hit <- hit[is_sent == TRUE]
      if (!nrow(hit)) next
      df[[vc]][hit$ri] <- NA
      n_cells <- n_cells + nrow(hit)
      n_stamps <- n_stamps + nrow(rz)
      man[[length(man) + 1L]] <- data.table(
        rdi = hit$rdi, stamp = paste(hit$y, hit$m, hit$d, hit$tm, sep = "|"),
        value_col = vc, old_value = hit$val)
    }
    sheets[[nm]] <- df
  }
  list(sheets = sheets,
       manifest = if (length(man)) rbindlist(man) else none$manifest,
       n_cells = n_cells, n_stamps = n_stamps)
}

# =============================================================================
# EXPORT-CLEANUP NA-COLLAPSE (post-freeze, MAJOR-only, positive-gated)
# =============================================================================
# A MAJOR dataset PASSES, but a residual (rdi, timestamp) still carrying two
# different values cannot be exported (the downstream database holds one value
# per sensor+timestamp). Where the conflict is genuinely ambiguous and small, we
# blank BOTH values to a single NA so the dataset is exportable - a deliberate,
# logged loss of an un-decidable pair, never a guessed winner. Gated on a POSITIVE
# per-timestamp property (never on the severity word):
#   - exactly 2 distinct in-range non-sentinel values (temperature-scoped: the
#     in-range check needs a placement band)
#   - exactly the 2 rows at that stamp (original multiplicity < 3)
#   - a single logger for the RDI (not a reused/Class-A identifier)
#   - the RDI is NOT itself cadence-CRITICAL (time-artifact or interval)
# Runs POST-freeze, so it can never change the verdict.

# Counts the loggers of each RDI in the Metadata sheet: the number of distinct
# SENSOR_CODE values, with the number of rows as the fallback. An RDI that is
# reused for several sensors has more than one, and a clean single-sensor RDI
# has exactly 1.
.tcs_meta_logger_counts <- function(meta) {
  if (is.null(meta) || !is.data.frame(meta) || !nrow(meta))
    return(setNames(integer(0), character(0)))
  rci <- grep("^RAW_DATA_IDENTIFIER$", names(meta), ignore.case = TRUE, value = TRUE)[1]
  if (is.na(rci)) return(setNames(integer(0), character(0)))
  scc <- grep("^SENSOR_CODE$", names(meta), ignore.case = TRUE, value = TRUE)[1]
  d <- data.table(rdi = as.character(meta[[rci]]),
                  sc = if (!is.na(scc)) toupper(trimws(as.character(meta[[scc]])))
                       else NA_character_)
  d <- d[!is.na(rdi) & nzchar(rdi)]
  if (!nrow(d)) return(setNames(integer(0), character(0)))
  g <- d[, .(n = if (all(is.na(sc))) .N else uniqueN(sc)), by = rdi]
  setNames(g$n, g$rdi)
}

# The RDIs that are themselves Critical on their time cadence, because of an
# unusable time or a coarse interval. They must be excluded from the
# NA-collapse. A stale or hand-built rdi_stats that lacks either column simply
# adds nothing, and no error is raised. NA in a column counts as not Critical.
.tcs_cadence_critical_rdis <- function(rdi_stats) {
  if (is.null(rdi_stats) || !nrow(rdi_stats)) return(character(0))
  bad <- rep(FALSE, nrow(rdi_stats))
  if ("is_time_artifact"  %in% names(rdi_stats)) bad <- bad | rdi_stats$is_time_artifact  %in% TRUE
  if ("interval_too_long" %in% names(rdi_stats)) bad <- bad | rdi_stats$interval_too_long %in% TRUE
  rdi_stats$rdi[bad]
}

.tcs_na_collapse <- function(sheets, residual, rdi_stats, temp_ctx, meta) {
  none <- list(sheets = sheets, n_stamps = 0L, manifest = data.table(
    rdi = character(0), stamp = character(0), value_col = character(0)))
  if (is.null(residual) || !nrow(residual) || !length(temp_ctx$temp_rdis)) return(none)
  cadence_bad <- .tcs_cadence_critical_rdis(rdi_stats)
  logger_n  <- .tcs_meta_logger_counts(meta)
  # The residual timestamps are split once into year, month, day and time, so
  # each sheet is joined on the RDI and these columns, never on a pasted full
  # row (40M rows on the Major path).
  resid_key <- unique(residual[, .(rdi, stamp)])
  rkf <- .tcs_stamp_fields(resid_key$stamp)
  resid_key[, `:=`(y = rkf$cy, m = rkf$cm, d = rkf$cd, tm = rkf$ctm)]

  ts_names <- if (exists("find_ts_sheets", mode = "function")) find_ts_sheets(sheets)
              else names(sheets)
  man <- list(); n_stamps <- 0L
  for (nm in ts_names) {
    df <- sheets[[nm]]
    if (is.null(df) || !is.data.frame(df) || !nrow(df)) next
    rci <- if (exists("find_rdi_col", mode = "function")) find_rdi_col(df)
           else grep("raw[_. ]data[_. ]ident", names(df), ignore.case = TRUE, value = TRUE)[1]
    if (is.na(rci)) next
    nmu <- toupper(names(df))
    yi <- which(nmu == "YEAR")[1]; mi <- which(nmu == "MONTH")[1]
    di <- which(nmu == "DAY")[1];  ti <- which(.cad_is_time_col(nmu))[1]
    vcs <- if (exists(".temp_value_cols", mode = "function")) .temp_value_cols(df)
           else names(df)[!(nmu %in% c("RAW_DATA_IDENTIFIER","YEAR","MONTH","DAY") |
                            .cad_is_time_col(nmu))]
    rdi <- as.character(df[[rci]])
    yv <- if (!is.na(yi)) as.character(df[[yi]]) else rep("", nrow(df))
    mv <- if (!is.na(mi)) as.character(df[[mi]]) else rep("", nrow(df))
    dv <- if (!is.na(di)) as.character(df[[di]]) else rep("", nrow(df))
    tv <- if (!is.na(ti)) as.character(df[[ti]]) else rep("", nrow(df))

    for (vc in vcs) {
      val <- suppressWarnings(as.numeric(df[[vc]]))
      d <- data.table(ri = seq_len(nrow(df)), rdi = rdi, y = yv, m = mv, d = dv,
                      tm = tv, val = val)
      ln <- logger_n[d$rdi]; ln[is.na(ln)] <- 1L
      d <- d[!is.na(rdi) & !is.na(val) & rdi %in% temp_ctx$temp_rdis &
             !(rdi %in% cadence_bad) & ln == 1L]
      if (!nrow(d)) next
      keep_rdi <- .tcs_temp_scoped_rdis(d$rdi, vc, temp_ctx, length(vcs) == 1L)
      d <- d[rdi %in% keep_rdi]
      if (!nrow(d)) next
      # Restrict to the residual (genuine) conflict stamps, keyed on components.
      d[, keep := FALSE]
      d[resid_key, keep := TRUE, on = c("rdi", "y", "m", "d", "tm")]
      d <- d[keep == TRUE]
      if (!nrow(d)) next
      d[, is_sent := .tcs_is_sentinel(val)]
      d[, lo := temp_ctx$band_lo[rdi]]; d[, hi := temp_ctx$band_hi[rdi]]
      g <- d[, .(nrows = .N, nd = uniqueN(val),
                 all_in = all(val >= lo & val <= hi), any_sent = any(is_sent)),
             by = .(rdi, y, m, d, tm)]
      good <- g[nd == 2L & nrows < 3L & all_in == TRUE & any_sent == FALSE]
      if (!nrow(good)) next
      hit <- d[good[, .(rdi, y, m, d, tm)], on = c("rdi","y","m","d","tm"), nomatch = NULL]
      df[[vc]][hit$ri] <- NA
      n_stamps <- n_stamps + nrow(good)
      man[[length(man) + 1L]] <- data.table(
        rdi = good$rdi, stamp = paste(good$y, good$m, good$d, good$tm, sep = "|"),
        value_col = vc)
    }
    sheets[[nm]] <- df
  }
  list(sheets = sheets, n_stamps = n_stamps,
       manifest = if (length(man)) rbindlist(man) else none$manifest)
}

# ---- the conflict step, one dataset (detect -> exclude -> freeze) -------------
#' @param sheets    post-collapse sheets for one dataset.
#' @param rdi_stats the cadence probe's per-RDI table (for the time-artifact
#'                  exclusion); with NULL, blank times and unreadable dates are still excluded, but not 00:00 placeholders.
#' @return list(severity, flag, sheets, residual, row_totals, and the step
#'   accounting).
#' @noRd
ts_conflict_step_dataset <- function(sheets, rdi_stats = NULL, id = "unknown") {
  empty_flag <- if (exists(".TS_EMPTY_FLAGS")) .TS_EMPTY_FLAGS else
                make_flag(character(0), character(0), character(0),
                          character(0), character(0))[0, ]
  none <- list(severity = NA_character_, flag = empty_flag, sheets = sheets,
               residual = data.table(), row_totals = NULL,
               n_conflict_raw = 0L, n_excluded_artifact = 0L, n_residual = 0L,
               n_sentinel_resolved = 0L,
               sentinel_manifest = data.table(rdi = character(0), stamp = character(0),
                 value_col = character(0), old_value = numeric(0)),
               n_na_collapsed = 0L,
               na_manifest = data.table(rdi = character(0), stamp = character(0),
                 value_col = character(0)),
               dataset_frac = 0, sensor_fracs = data.table())
  if (is.data.frame(sheets)) sheets <- list(Data = sheets)
  if (is.null(sheets) || !length(sheets)) return(none)

  scan <- function(sh) tryCatch(as.data.table(.ts_value_conflicts(sh)),
                                error = function(e) {
                                  .note_check_error("ts_conflict_scan", id, e)
                                  warning(sprintf("[%s] conflict scan errored: %s", id,
                                                  conditionMessage(e)))
                                  NULL
                                })
  conf <- scan(sheets)
  if (is.null(conf)) {
    # If the scan fails, the dataset is frozen as Critical, so that an error can
    # never let a dataset with possible conflicts pass unnoticed. The batch
    # wrapper adds a second layer around the whole call, for errors that this
    # function cannot reach.
    fc <- make_flag("CRITICAL", "TS_VALUE_CONFLICT", "RAW_DATA_IDENTIFIER",
      paste0("The check for two different values at one timestamp could not be ",
             "completed for this dataset, so it is held for review rather than ",
             "passed automatically."),
      "Please share the dataset with the MDB-team so the check can be run by hand.")
    # The result is built field by field instead of with modifyList(), which
    # recurses into data frames (they are lists) and would mangle the flag. The
    # comment on .update_state in phases.R describes the same problem.
    fc_ret <- none
    fc_ret$severity <- "CRITICAL"; fc_ret$flag <- fc; fc_ret$error <- TRUE
    return(fc_ret)
  }
  n_conflict_raw <- nrow(unique(conf[, .(rdi, stamp)]))
  if (!nrow(conf)) return(none)

  # The temperature context (bands and alias) is built once and used by both the
  # failure-value correction and the export cleanup. It reads only the Metadata
  # sheet, which neither of them changes, so it stays valid across both.
  temp_ctx <- .tcs_temp_context(sheets)

  # Lossless correction: temperature failure values are blanked before the
  # severity is frozen. The conflicts are then detected again on the corrected
  # sheets, where the resolved timestamps should be gone and no new conflict
  # should have appeared. A failure of that second scan freezes the dataset as
  # Critical, like the first.
  gd <- .tcs_sentinel_to_na(sheets, temp_ctx)
  sheets <- gd$sheets
  if (gd$n_cells > 0L) {
    conf2 <- scan(sheets)
    if (is.null(conf2)) {
      fc <- make_flag("CRITICAL", "TS_VALUE_CONFLICT", "RAW_DATA_IDENTIFIER",
        paste0("The check for two different values at one timestamp could not be ",
               "re-run after cleaning sensor-failure values, so this dataset is ",
               "held for review rather than passed automatically."),
        "Please share the dataset with the MDB-team so the check can be run by hand.")
      fc_ret <- none
      fc_ret$severity <- "CRITICAL"; fc_ret$flag <- fc; fc_ret$sheets <- sheets
      fc_ret$n_conflict_raw <- n_conflict_raw
      fc_ret$n_sentinel_resolved <- gd$n_stamps; fc_ret$sentinel_manifest <- gd$manifest
      fc_ret$error <- TRUE
      return(fc_ret)
    }
    conf <- conf2
  }

  ex  <- .tcs_exclude_time_artifacts(conf, rdi_stats)
  rt  <- .tcs_row_totals(sheets)
  fr  <- .tcs_freeze_severity(ex$residual, rt)
  rdi_logger <- .tcs_rdi_logger_map(.tcs_metadata_sheet(sheets))
  # The scan leaves `sample` NA: it is shown for the rows quoted (the largest
  # spread, and one example per case of the advice), which are only known now,
  # after time-artifact stamps have been excluded above. Filled for those rows
  # alone - see .tcs_sample_for_row().
  ex$residual <- .tcs_fill_example_sample(ex$residual, sheets, rt$per_rdi)
  flag <- .tcs_build_flag(ex$residual, fr$severity, rdi_logger, rt$per_rdi)

  # Export cleanup: genuinely ambiguous conflicts of two values are collapsed to
  # NA, only on a Major dataset and only where the positive property holds. This
  # happens after the freeze, so it cannot change the verdict; it only makes a
  # dataset that already passes exportable.
  na_out <- if (identical(fr$severity, "MAJOR"))
    .tcs_na_collapse(sheets, ex$residual, rdi_stats, temp_ctx, .tcs_metadata_sheet(sheets))
    else list(sheets = sheets, n_stamps = 0L,
              manifest = data.table(rdi = character(0), stamp = character(0),
                                    value_col = character(0)))
  sheets <- na_out$sheets

  list(
    severity            = fr$severity,
    flag                = flag,
    sheets              = sheets,
    residual            = ex$residual,
    row_totals          = rt,
    n_conflict_raw      = n_conflict_raw,
    n_excluded_artifact = ex$n_excluded_stamps,
    n_residual          = fr$n_residual_stamps,
    n_sentinel_resolved = gd$n_stamps,
    sentinel_manifest   = gd$manifest,
    n_na_collapsed      = na_out$n_stamps,
    na_manifest         = na_out$manifest,
    dataset_frac        = fr$dataset_frac,
    sensor_fracs        = fr$sensor_fracs)
}

# " (0.4% of the dataset's 30,452 timeseries rows)": how much of the dataset a
# correction touched, so its size can be judged. The rows are the timeseries rows
# the step counted (.tcs_row_totals), each one sensor at one time. "" when there is
# no total to compare with.
#' @noRd
.tcs_share_txt <- function(n, total) {
  if (!length(total) || is.na(total) || total < 1L || !length(n) || is.na(n)) return("")
  p <- 100 * n / total
  sprintf(" (%s of the dataset's %s timeseries rows)",
          if (p < 0.1) "less than 0.1%" else sprintf("%.1f%%", min(p, 100)),
          format(total, big.mark = ",", scientific = FALSE))
}

# ---- advisory flags recording the auto-corrections (emitted in phase_validate)
# Built from the number of timestamps each correction changed
# (res$n_sentinel_resolved and res$n_na_collapsed), so that what was cleaned is
# visible. Both codes are listed in .FLAG_ADVISORY_KINDS and have the severity
# Adjusted, like every automatic correction.
ts_conflict_advisory_flags <- function(res) {
  base <- if (exists(".TS_EMPTY_FLAGS")) .TS_EMPTY_FLAGS else
          make_flag(character(0), character(0), character(0), character(0), character(0))[0, ]
  if (is.null(res)) return(base)
  out <- base
  total <- res$row_totals$dataset %||% 0L
  if ((res$n_sentinel_resolved %||% 0L) > 0L)
    out <- rbind(out, make_flag("ADJUSTED", "TS_CONFLICT_SENTINEL_DROPPED",
      "RAW_DATA_IDENTIFIER",
      sprintf(paste0("At %d timestamp(s)%s a sensor recorded a sensor-failure value ",
        "(for example -9999) alongside a real temperature. The failure value was ",
        "replaced by NA so the real measurement stands. No real measurement was lost."),
        res$n_sentinel_resolved, .tcs_share_txt(res$n_sentinel_resolved, total)),
      "You can confirm the values replaced by NA were failure markers in the Transformations sheet of the review workbook."))
  if ((res$n_na_collapsed %||% 0L) > 0L)
    out <- rbind(out, make_flag("ADJUSTED", "TS_CONFLICT_NA_COLLAPSED",
      "RAW_DATA_IDENTIFIER",
      sprintf(paste0("At %d timestamp(s)%s a sensor recorded two different, plausible ",
        "temperatures with no way to tell which is correct. Both were replaced by NA ",
        "so the dataset can still be used."), res$n_na_collapsed,
        .tcs_share_txt(res$n_na_collapsed, total)),
      paste("If you can tell which measurement is correct, correct the value in your file",
            "and upload it again. Otherwise no action is needed.")))
  out
}

# Writes the transformations log records for the two automatic corrections of
# this step: replacing sensor-failure values by NA, and, after the freeze,
# replacing both values of an undecidable pair by NA.
# TS_CONFLICT_SENTINEL_DROPPED tells the submitter to confirm the replaced
# values in the Transformations sheet of the review workbook, so these records
# have to exist. They are written in phase_clean, like the other records made
# while cleaning, and so reach the PDF report and the review workbook. Nothing
# is written when record_transformation() is not available (when this file is
# sourced on its own) or when a correction changed nothing. That is the case
# when the first scan fails or the batch wrapper catches an error. When the scan
# after the sentinel correction fails, the sentinel records are still written,
# because those cells were changed and the changed sheets are kept.
.tcs_record_transformations <- function(id, res) {
  if (!exists("record_transformation", mode = "function")) return(invisible(NULL))
  fmt_sample <- function(man, with_old) {
    rows <- seq_len(min(3L, nrow(man)))
    out <- if (with_old && "old_value" %in% names(man))
             sprintf("%s @ %s: %s -> NA", man$rdi[rows], man$stamp[rows],
                     format(man$old_value[rows]))
           else
             sprintf("%s @ %s -> NA", man$rdi[rows], man$stamp[rows])
    paste(out, collapse = "; ")
  }
  sm <- res$sentinel_manifest
  if ((res$n_sentinel_resolved %||% 0L) > 0L && !is.null(sm) && nrow(sm) > 0L) {
    record_transformation(
      identifier = id, stage = "ts_conflict_step", kind = "coerce_value",
      sheet = "TIMESERIES",
      column = paste(unique(as.character(sm$value_col)), collapse = ", "),
      original = paste(unique(format(sm$old_value)), collapse = ", "),
      canonical = "NA (was a failure marker)",
      n_affected = res$n_sentinel_resolved,
      sample = fmt_sample(sm, with_old = TRUE),
      note = sprintf(paste0(
        "Replaced a sensor-failure marker (for example -9999) with NA where it collided ",
        "with a real temperature at the same timestamp; the real measurement was kept, so no ",
        "real measurement was lost. %d timestamp(s), %d cell(s)."),
        res$n_sentinel_resolved, nrow(sm)))
  }
  nm <- res$na_manifest
  if ((res$n_na_collapsed %||% 0L) > 0L && !is.null(nm) && nrow(nm) > 0L) {
    record_transformation(
      identifier = id, stage = "ts_conflict_step", kind = "coerce_value",
      sheet = "TIMESERIES",
      column = paste(unique(as.character(nm$value_col)), collapse = ", "),
      original = "two conflicting measurements",
      canonical = "NA (both measurements replaced)",
      n_affected = res$n_na_collapsed,
      sample = fmt_sample(nm, with_old = FALSE),
      note = sprintf(paste0(
        "Two different, plausible temperatures at the same timestamp with no way ",
        "to tell which is correct; both were replaced by NA so the dataset stays ",
        "exportable. A deliberate, logged loss of an undecidable pair. %d timestamp(s)."),
        res$n_na_collapsed))
  }
  invisible(NULL)
}

# ---- batch -------------------------------------------------------------------
#' @param norm_data  named list of per-dataset sheet-lists (post-collapse). Accepts
#'                   a normalised_data object too (its $data is used).
#' @param cadence    output of cadence_probe_batch() (for per-dataset rdi_stats);
#'                   with NULL, blank times and unreadable dates are still excluded, but not 00:00 placeholders.
#' @return list(norm_data = <sheets, with garbage-sentinels blanked and, on
#'   Major datasets, ambiguous pairs set to NA>, results =
#'   per-dataset frozen severity/flag/manifest for datasets that had a conflict or
#'   a mutation). phase_clean commits norm_data and threads results as frozen state.
#' @noRd
ts_conflict_step_batch <- function(norm_data, cadence = NULL, verbose = TRUE) {
  is_norm <- !is.null(norm_data$data)
  data_list <- if (is_norm) norm_data$data else norm_data
  results <- list()
  for (id in names(data_list)) {
    rs <- if (!is.null(cadence) && !is.null(cadence[[id]])) cadence[[id]]$rdi_stats else NULL
    # Second safety layer: an error in the correction steps, which the tryCatch
    # around the scan does not cover, freezes the dataset as Critical on the
    # original sheets. A half-corrected dataset never goes on, and a failure
    # never passes silently.
    res <- tryCatch(
      ts_conflict_step_dataset(data_list[[id]], rdi_stats = rs, id = id),
      error = function(e) {
        .note_check_error("ts_conflict_step", id, e)
        warning(sprintf("ts_conflict_step [%s] fail-closed: %s", id, conditionMessage(e)))
        list(severity = "CRITICAL", sheets = data_list[[id]],
             flag = make_flag("CRITICAL", "TS_VALUE_CONFLICT", "RAW_DATA_IDENTIFIER",
               paste0("The value-conflict check could not be completed for this ",
                      "dataset, so it is held for review rather than passed ",
                      "automatically."),
               "Please share the dataset with the MDB-team so it can be checked by hand."),
             n_conflict_raw = 0L, n_excluded_artifact = 0L, n_residual = 0L,
             n_sentinel_resolved = 0L, n_na_collapsed = 0L, dataset_frac = 0,
             sentinel_manifest = data.table(), na_manifest = data.table(),
             error = TRUE)
      })
    # Always commit the (possibly sentinel-cleaned or NA-collapsed) sheets back.
    data_list[[id]] <- res$sheets
    # Keep the flag's promise: log the blanked cells to the Transformations sheet of the review workbook.
    .tcs_record_transformations(id, res)
    # Record a result whenever there is something to freeze OR report.
    if (!is.na(res$severity) || res$n_sentinel_resolved > 0L) results[[id]] <- res
    if (verbose && !is.na(res$severity))
      message(sprintf("  [ts-conflict] %-40s %s  (raw %d, sentinel-resolved %d, excl %d, residual %d, ds_frac %.3f%%)",
                      id, res$severity, res$n_conflict_raw, res$n_sentinel_resolved,
                      res$n_excluded_artifact, res$n_residual, 100 * res$dataset_frac))
  }
  out_norm <- if (is_norm) { norm_data$data <- data_list; norm_data } else data_list
  list(norm_data = out_norm, results = results)
}
