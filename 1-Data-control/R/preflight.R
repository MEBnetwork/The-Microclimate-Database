# =============================================================================
# preflight.R: a cheap estimate of how much memory an uploaded submission needs,
# made before the submission is run. The app can use it to warn about (or block)
# a submission that will not fit on the server, instead of finding out through
# an out-of-memory kill 10 minutes into the run.
#
# The estimate has two parts:
#   1. The number of timeseries rows, read as cheaply as the format allows. A
#      parquet file stores it in its footer. An xlsx file has no such shortcut,
#      so its timeseries sheets are recognised from their column headers
#      (.looks_like_timeseries, the same detector the pipeline uses), then one
#      column of each is read and the rows are summed. A CSV file is recognised
#      from its header and its data lines are counted.
#   2. An upper bound on the peak memory for that row count: a step function
#      fitted to measured runs, multiplied by a safety factor
#      (.PREFLIGHT_SAFETY). Each format has its own function, because peak
#      memory does not grow with the rows in the same way in every format: an
#      xlsx also pays for parsing the workbook, which a parquet does not.
# The result is a deliberately conservative upper bound, not a prediction. When
# each measured file was predicted from all the others (leave-one-out), the step
# function alone was too low 34% of the time. It only stays above the real peak
# for the files it was fitted on. The safety factor raises the leave-one-out
# coverage to ~96% (xlsx) and ~92% (parquet), at the cost of over-estimating, so
# read the number as "provide at least this much memory", not "it will use
# exactly this". Above the largest measured file the result is "beyond measured
# range" instead of an extrapolation. The measurements are few (71 files for
# parquet and xlsx, almost all with a single value column), so a tighter model
# needs more and broader runs.
# =============================================================================

# Monotone per-format step bound for peak memory, in GiB, keyed on the number of
# timeseries rows. Each `rows` entry is an upper row threshold. The bounds never
# go down as the row count rises, and each `bound` is at least the highest peak
# measured among the files of that format with that many rows or fewer. The last
# `rows` entry is the row count of the largest file measured (the ceiling);
# above it, the estimate reports beyond_measured.
#
# The parquet and xlsx numbers come from sweep-summary.csv, the results of the
# benchmark run (the "sweep") that measured 77 files. That file and the script
# sweep-envelope2.R are not part of the package. The tables use the 71 with both
# a row count and a peak: 14 parquet, 57 xlsx. Regenerate them when the sweep is
# re-run: the derivation sorts the files by rows and takes the running maximum
# of their peaks (cummax), as sweep-envelope2.R does.
#
# The parquet row count is what pre-flight can read without running the
# pipeline: the raw row count from the file footer (`src_rows` in the sweep),
# the same number `.preflight_ts_rows` reads. The sweep's post-clean `ts_rows`
# is usually less than 2% lower, because the clean phase drops duplicate rows
# and the rows with no date whose identifier starts with "NA_" and is not in
# Metadata (drop_na_ghost_rows). Keying on the raw count keeps the file that set
# the ceiling from being reported as beyond it. The xlsx table uses the
# post-clean count, while pre-flight adds up the raw rows of the timeseries
# sheets, so an xlsx just below the ceiling can be reported as beyond_measured.
#
# A known coarse spot: the parquet step from 8.15M rows (4.91 GiB) to 40.9M rows
# (23.35 GiB). Its bound is set by the 40.9M-row file, and the only parquet
# measured in between has 8.23M rows (2.48 GiB), so a mid-range parquet (say 20M
# rows) is bounded at 23 GiB, which is on the safe side but loose.
#
# CSV (added in v0.9.95): the timeseries file of a split upload (e.g.,
# TIMESERIES_<id>.csv), keyed on its number of data lines. The sweep had no CSV
# timeseries, so the CSV steps were measured the same way (the whole run, from
# load to report, read from the container's cgroup memory.peak) at an 8 GB
# memory cap with the v0.9.95 code. Four steps come from CSV splits of the four
# parquets behind the first four parquet steps, with every value kept, and three
# smaller steps (132,868, 332,170 and 631,123 rows) are cuts of the smallest of
# them by whole sensors. Run the same way, those parquets peaked at 1.60 / 2.28
# / 4.62 / 5.20 GiB, and the CSV runs were about 3 to 10% below them. The CSV
# ceiling is 8.15M rows, and the 100 MB upload limit holds about 2.5M of them.
#
# TODO: Measure parquet files between 8.15M and 40.9M rows, to close the coarse
# parquet step described above.
.PREFLIGHT_ENVELOPE <- list(
  parquet = list(rows  = c(1328722, 2460641, 5990825, 8148372, 40886409, 41894502),
                 bound = c(1.39,    2.40,    4.12,    4.91,    23.35,    28.25)),
  xlsx    = list(rows  = c(100000, 500000, 1025000),
                 bound = c(0.78,   2.08,   3.11)),
  csv     = list(rows  = c(132868, 332170, 631123, 1328680, 2460572, 5990672, 8148184),
                 bound = c(0.88,   0.97,   1.04,   1.45,    2.15,    4.48,    5.02))
)

# Per-format safety factor, multiplied with the measured step bound. The step
# bound alone (the largest peak measured among files with at most N rows) is not
# safe for a file that was not measured. Predicting each measured file from all
# the others (leave-one-out) gave a bound below the real peak 34% of the time
# overall. This is because peak memory varies a lot at a given row count (two
# files of similar size differ by up to ~35%), and a new file often peaks higher
# than every smaller measured one. These factors restore a conservative upper
# bound: with them, the leave-one-out coverage is ~96% (xlsx) and ~92%
# (parquet). Re-derive them together with .PREFLIGHT_ENVELOPE when the
# measurements are redone.
#
# Parquet cannot reach 95% with any usable factor. The range from 8M to 41M rows
# rests on only two files, so a submission in that gap can peak about 5 times
# above the point just below it. Covering that would need a factor of 4.76,
# which would make the estimate useless, while 1.7 covers ~92%. The gap is
# missing data, not a wrong factor: it needs measured files of intermediate
# size. Treat parquet estimates between 8M and 41M rows as rough.
#
# CSV uses the parquet factor. Its seven points come from four datasets, too few
# for a leave-one-out test of its own. On those points the bare step bound never
# under-estimates, but four of the points are one dataset cut down. A CSV run
# peaks just below the parquet run of the same data, so the spread between
# parquet files is the best guide there is, and the parquet factor is larger
# than the xlsx one.
.PREFLIGHT_SAFETY <- c(parquet = 1.7, xlsx = 1.15, csv = 1.7)

#' Look up the peak-memory step bound for a format and a timeseries row count,
#' and multiply it by the format's safety factor. The result is a conservative
#' upper bound, not a point prediction (see .PREFLIGHT_SAFETY).
#' @return list(est_peak_gib, beyond_measured). NA/NA when the format has no
#'   envelope or the row count is unknown.
#' @keywords internal
#' @noRd
.preflight_step_bound <- function(format, ts_rows) {
  env <- .PREFLIGHT_ENVELOPE[[format]]
  if (is.null(env) || length(ts_rows) != 1L || is.na(ts_rows))
    return(list(est_peak_gib = NA_real_, beyond_measured = NA))
  ceiling_rows <- env$rows[length(env$rows)]
  if (ts_rows > ceiling_rows)
    return(list(est_peak_gib = NA_real_, beyond_measured = TRUE))
  i   <- which(ts_rows <= env$rows)[1]   # smallest threshold at or above the count
  fac <- .PREFLIGHT_SAFETY[[format]]
  if (is.null(fac) || is.na(fac)) fac <- 1
  list(est_peak_gib = env$bound[i] * fac, beyond_measured = FALSE)
}

#' Timeseries row count for one submission file, read as cheaply as the format
#' allows. See the file header for the parquet-vs-xlsx reasoning.
#' @return list(format, ts_sheets, ts_rows). ts_rows is NA when the timeseries
#'   cannot be located (e.g. an xlsx with no shape-detectable TS sheet).
#' @param name  Filename the format is read from. Separate from `path` because
#'   an upload is stored under a temporary path that need not carry the original
#'   extension, and the format decides which reader is used.
#' @keywords internal
#' @noRd
.preflight_ts_rows <- function(path, name = path) {
  fmt <- tolower(tools::file_ext(name))

  if (fmt == "parquet") {
    if (!requireNamespace("arrow", quietly = TRUE))
      return(list(format = fmt, ts_sheets = NA_character_, ts_rows = NA_real_))
    n <- tryCatch(arrow::open_dataset(path)$num_rows, error = function(e) NA_real_)
    return(list(format = fmt, ts_sheets = NA_character_, ts_rows = as.numeric(n)))
  }

  if (fmt %in% c("xlsx", "xls")) {
    if (!requireNamespace("readxl", quietly = TRUE))
      return(list(format = "xlsx", ts_sheets = character(0), ts_rows = NA_real_))
    sheets <- tryCatch(readxl::excel_sheets(path), error = function(e) character(0))
    ts <- Filter(function(s) {
      h <- tryCatch(suppressMessages(readxl::read_excel(path, sheet = s, n_max = 0)),
                    error = function(e) NULL)
      !is.null(h) && isTRUE(.looks_like_timeseries(h, s))
    }, sheets)
    if (!length(ts))
      return(list(format = "xlsx", ts_sheets = character(0), ts_rows = NA_real_))
    rows <- sum(vapply(ts, function(s)
      tryCatch(nrow(readxl::read_excel(path, sheet = s, range = readxl::cell_cols(1))),
               error = function(e) NA_real_), numeric(1)))
    return(list(format = "xlsx", ts_sheets = ts, ts_rows = rows))
  }

  if (fmt %in% c("csv", "txt", "tsv")) {
    # The timeseries file of an upload that comes in several files (e.g.,
    # TIMESERIES_<id>.csv). Its header shows whether it holds a timeseries: the
    # shape test is the same as for an xlsx sheet, with the first part of the
    # file name (e.g., TIMESERIES) in place of the sheet name. The rows are
    # counted with fread(), the reader the run itself uses, with the delimiter
    # found by sniff_delim(), and only the first column is read: 0.4 s for a
    # file of 95 MB and 2.5M rows. An earlier version asked Arrow for the
    # num_rows of a CSV dataset instead, which gave no estimate the bound could
    # use, so a large CSV split was never warned about.
    stem <- tools::file_path_sans_ext(basename(name))
    role <- sub("^([^_]+)_.+$", "\\1", stem)
    sep  <- tryCatch(suppressMessages(sniff_delim(path))$sep, error = function(e) NULL)
    h <- if (!is.null(sep)) tryCatch(
      as.data.frame(data.table::fread(path, sep = sep, nrows = 0L)),
      error = function(e) NULL)
    if (is.null(h) || !isTRUE(.looks_like_timeseries(h, role)))
      return(list(format = "csv", ts_sheets = character(0), ts_rows = NA_real_))
    n <- tryCatch(as.numeric(nrow(data.table::fread(
      path, sep = sep, select = 1L, colClasses = "character", header = TRUE,
      showProgress = FALSE))), error = function(e) NA_real_)
    return(list(format = "csv", ts_sheets = NA_character_, ts_rows = n))
  }

  list(format = fmt, ts_sheets = NA_character_, ts_rows = NA_real_)
}

# The verdict for a row count and its bound, judged against a budget. A row
# count with no bound to look up (a format that was never measured) is
# "unknown", the same as a row count that could not be read. This prevents an NA
# bound from reaching the comparison and raising an error, which the app took
# for "no estimate". The function is separate so that the app can judge a
# finished estimate against another budget without reading the file again (see
# app_peek.R).
#' @noRd
.preflight_decision <- function(ts_rows, est_peak_gib, beyond_measured, budget_gib) {
  if (is.na(ts_rows)) "unknown"
  else if (isTRUE(beyond_measured)) "beyond_measured"
  else if (is.na(est_peak_gib)) "unknown"
  else if (is.na(budget_gib)) "estimate_only"
  else if (est_peak_gib > 0.8 * budget_gib) "warn"
  else "ok"
}

#' Estimate an uploaded submission's memory need before running it.
#'
#' Reads the number of timeseries rows as cheaply as the format allows. A
#' parquet footer holds it; for an xlsx, the timeseries sheets are recognised
#' from their headers and one column of each is read and summed; a CSV has its
#' lines counted. It then looks the count up in a measured per-format
#' peak-memory bound. Intended for a pre-flight check in the app, to warn about
#' or block a submission that will not fit the server.
#'
#' @param path        Path to a single submission file (`.xlsx`, `.parquet`,
#'                    or the `.csv` timeseries of a split upload).
#' @param budget_gib  Memory budget to judge the estimate against, in GiB.
#'                    Defaults to `getOption("mebr.preflight_budget_gib", 32)` -
#'                    32 GiB is the measured deployment floor (the largest
#'                    submission we tested needs about 28 GiB and fills a 32 GiB
#'                    server to about 90%). Override
#'                    per call, or globally via the option. Pass `NA` to skip the
#'                    ok/warn gate entirely (`decision` becomes `"estimate_only"`).
#' @param name        Filename the format is read from, when that differs from
#'                    `path`. An upload is stored under a temporary path that
#'                    need not carry the original extension, and the format
#'                    decides which reader is used. Defaults to `path`.
#' @return An `mdb_preflight` list: `format`, `ts_sheets`, `ts_rows`,
#'   `est_peak_gib` (a deliberately CONSERVATIVE upper bound - leave-one-out
#'   coverage ~96% xlsx / ~92% parquet - not a point prediction; NA if beyond
#'   measured range), `beyond_measured`, `budget_gib`, and `decision`
#'   (`"ok"` / `"warn"` / `"beyond_measured"` / `"estimate_only"` / `"unknown"`).
#' @examples
#' \dontrun{
#'   options(mebr.preflight_budget_gib = 32)
#'   mdb_preflight_estimate("submission.xlsx")
#' }
#' @export
mdb_preflight_estimate <- function(path,
                                   budget_gib = getOption("mebr.preflight_budget_gib",
                                                          32),
                                   name = path) {
  if (!is.character(path) || length(path) != 1L || is.na(path))
    stop("mdb_preflight_estimate: `path` must be a single file path")
  if (!file.exists(path)) stop("mdb_preflight_estimate: file not found: ", path)
  if (!is.character(name) || length(name) != 1L || is.na(name)) name <- path

  det <- .preflight_ts_rows(path, name)
  bnd <- .preflight_step_bound(det$format, det$ts_rows)

  decision <- .preflight_decision(det$ts_rows, bnd$est_peak_gib,
                                  bnd$beyond_measured, budget_gib)

  out <- list(
    path            = path,
    file_mb         = round(as.numeric(file.size(path)) / 1048576, 1),
    format          = det$format,
    ts_sheets       = det$ts_sheets,
    n_ts_sheets     = sum(!is.na(det$ts_sheets)),
    ts_rows         = det$ts_rows,
    est_peak_gib    = bnd$est_peak_gib,
    beyond_measured = bnd$beyond_measured,
    budget_gib      = budget_gib,
    decision        = decision)
  class(out) <- "mdb_preflight"
  out
}

#' @export
print.mdb_preflight <- function(x, ...) {
  cat(sprintf("Pre-flight estimate: %s (%.1f MB, %s)\n",
              basename(x$path), x$file_mb, x$format))
  cat(sprintf("  timeseries rows : %s%s\n",
              if (is.na(x$ts_rows)) "unknown" else format(x$ts_rows, big.mark = ","),
              if (isTRUE(x$n_ts_sheets > 1L)) sprintf("  (%d sheets)", x$n_ts_sheets) else ""))
  cat(sprintf("  est. peak memory: %s\n",
              if (is.na(x$est_peak_gib)) "unknown"
              else sprintf("<= ~%.1f GiB (conservative bound, not a prediction)",
                           x$est_peak_gib)))
  msg <- switch(x$decision,
    ok              = sprintf("fits the %g GiB budget", x$budget_gib),
    warn            = sprintf("may approach the %g GiB budget - allow headroom or a larger box",
                              x$budget_gib),
    beyond_measured = "larger than anything measured - cannot estimate; run on a large box or split the upload",
    estimate_only   = "no budget set (options(mebr.preflight_budget_gib=)) - estimate only",
    unknown         = "could not locate the timeseries - check the file")
  cat(sprintf("  verdict         : %s  [%s]\n", x$decision, msg))
  invisible(x)
}
