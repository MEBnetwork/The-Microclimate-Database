# =============================================================================
# app_backend.R
#
# Helpers for the Shiny app that do not need a running session, kept out of
# app_server.R so they can be unit-tested. They cover the run log and its
# progress labels, file sizes and the download, upload checks, the roles of the
# files of a split upload, sheets given twice, the coordinate tables and maps,
# and the error report.
# =============================================================================

# The last n lines of a log file, with server paths removed, or character(0)
# when the file is missing or cannot be read. The log is written by a subprocess
# that is still running, so a read error now and then is normal and just means
# there is no update at this poll.
#' @noRd
.app_tail_log <- function(path, n = 200) {
  if (is.null(path) || !file.exists(path)) return(character(0))
  ln <- tryCatch(readLines(path, warn = FALSE), error = function(e) character(0))
  .app_strip_paths(utils::tail(ln, n))
}

# Remove absolute server paths from anything shown in the UI, so a deployment
# does not leak the host's username or temp layout. Everything up to and
# including the per-session app directory ("mebr_app_<hex>/") is dropped, leaving
# only the harmless run-relative tail. Works for Windows and POSIX paths.
#' @noRd
.app_strip_paths <- function(x) {
  if (!length(x)) return(x)
  gsub("[^[:space:]]*mebr_app_[0-9a-f]+[\\\\/]", "", x)
}

# The most recent validation sub-step marker in the log, as a short label. Only
# the VALIDATE stage surfaces a sub-step in the UI, so only its markers are
# matched (the coarse stage comes from the "PHASE:" markers via .app_stage_index).
#' @noRd
.app_current_step <- function(log_lines) {
  if (!length(log_lines)) return(NULL)
  hits <- grep("\\[validate\\]", log_lines, value = TRUE)
  if (!length(hits)) return(NULL)
  trimws(utils::tail(hits, 1L))
}

#' @noRd
.app_fmt_mb <- function(bytes) {
  sprintf("%.1f MB", bytes / 1024^2)
}

# A file size as a submitter reads it: kilobytes below a megabyte, so a small
# report does not read "0.0 MB". Binary units, as browsers show a download. NA
# when there is no size to give.
#' @noRd
.app_fmt_size <- function(bytes) {
  if (length(bytes) != 1L || is.na(bytes) || !is.finite(bytes) || bytes <= 0)
    return(NA_character_)
  kb <- round(bytes / 1024)
  if (kb < 1000) sprintf("%d KB", as.integer(max(1, kb))) else .app_fmt_mb(bytes)
}

# Creates the download once, when the build finishes: it zips the files the
# build left in `dir` into `zipfile`, keeping their folders. `names` is a
# listing of `dir`, in which csv is a folder. The zip is made then rather than
# when the button is pressed, so the banner can give the size of the file the
# submitter actually gets and the button can serve it at once. zip::zip includes
# the files inside csv/ by itself, while the external zip needs -r for that,
# otherwise the CSV files are silently left out. Returns `zipfile`.
#' @noRd
.app_zip_download <- function(dir, names, zipfile) {
  zipfile <- normalizePath(zipfile, mustWork = FALSE)
  if (requireNamespace("zip", quietly = TRUE)) {
    zip::zip(zipfile = zipfile, files = names, root = dir)
  } else {
    old <- setwd(dir); on.exit(setwd(old), add = TRUE)
    st <- utils::zip(zipfile = zipfile, files = names, flags = "-qr")
    if (!identical(as.integer(st), 0L))
      stop("Could not create the download archive on this server.")
  }
  zipfile
}

# What a submission package holds, in the order the banner names it. Shared by
# the build button's note (before the build, from what a package always holds)
# and the download's note (after it, from the files themselves), so the two
# lists cannot drift apart. `n_sources` is how many source files are copied in:
# a split upload's package holds each of its files.
#' @noRd
.app_package_parts <- function(report = TRUE, workbook = TRUE, archive = TRUE,
                               csv = TRUE, n_sources = 1L) {
  c(if (report) "PDF report", if (workbook) "review workbook",
    if (archive) "encrypted archive", if (csv) "your data as CSV files",
    if (n_sources == 1L) "your source file"
    else if (n_sources > 1L) "your source files")
}

# How many files the package holds from the submitter's upload for the result on
# screen. Each uploaded file is copied into the package, except a file holding
# the copy of a sheet given twice that the submitter chose not to use
# (rv$input_unused). One when not known.
#' @noRd
.app_n_sources <- function(rv) {
  ii <- rv$input_info
  if (!is.data.frame(ii) || !nrow(ii)) return(1L)
  max(1L, nrow(ii) - length(rv$input_unused %||% character(0)))
}

# The same list, worked out from the files of a built package. rv$dl_names is
# the top level of the folder that is zipped, where csv is the folder of CSV
# files.
#' @noRd
.app_dl_parts <- function(names) {
  nm <- names %||% character(0)
  report   <- grepl("(-report|_REJECTED)[.]pdf$", nm)
  workbook <- grepl("_for_review[.]xlsx$", nm)
  archive  <- grepl("-BEXIS[.]zip$", nm)
  csv      <- nm == "csv"
  # The source copies are <id>-source.<ext> and <id>-source-<TYPE>.<ext>; the
  # other kinds are set aside first, so a name such as "Open-source" cannot
  # count its own report as a source file.
  source   <- !(report | workbook | archive | csv) &
    grepl("-source([-][^.]+)?[.][A-Za-z0-9]+$", nm)
  .app_package_parts(report = any(report), workbook = any(workbook),
                     archive = any(archive), csv = any(csv),
                     n_sources = sum(source))
}

# File types the app accepts, matching the SoilTemp template scheme (plus parquet
# as a bonus the engine also reads). A submission is one file, or several files
# for a split submission (e.g. a metadata workbook + a separate timeseries file).
#' @noRd
.APP_ACCEPTED_EXT <- c("xlsx", "ods", "csv", "txt", "parquet")

# A plain-language reason why the upload cannot be checked, or NULL when it is
# acceptable. It is kept here, not in the server, so that these rules can be
# unit-tested without a session. `file` is Shiny's fileInput value. With
# multiple = TRUE it is a data frame with one row per file (name, size,
# datapath), so every check covers all rows; a single upload is just the one-row
# case.
#' @noRd
.app_upload_problem <- function(file, max_bytes = Inf) {
  nm <- file$name %||% character(0)
  sz <- file$size %||% numeric(0)
  if (is.null(file) || !length(nm)) return("Please choose a file to check.")
  if (any(is.na(sz)) || any(sz <= 0)) {
    return("One of the files you chose is empty. Please choose a file with your data in it.")
  }
  if (is.finite(max_bytes) && sum(sz) > max_bytes) {
    return(sprintf(paste("The upload is larger than the %s limit. For very",
                         "large datasets, contact the MDB team (%s)."),
                   .app_fmt_mb(max_bytes), .mdb_contact()))
  }
  bad <- setdiff(tolower(tools::file_ext(nm)), .APP_ACCEPTED_EXT)
  if (length(bad)) {
    return(sprintf("Unsupported file type: .%s. Please upload %s files.",
                   bad[1], ".xlsx, .ods, .csv, .txt, or .parquet"))
  }
  NULL
}

# The message for a file that the browser refused to send because it is over the
# upload limit. Shiny itself refuses such a file before the app sees it, so
# .app_upload_problem()'s message for a file that is too big would never be
# shown for it. Instead the page reports the names and sizes of the refused
# files and the limit it knows, and the message uses the same words as
# .app_upload_problem()'s. The smaller of the page's limit and the server's
# limit is used, so the message always names a limit the file is over. NULL when
# the report cannot be read.
#' @noRd
.app_refused_message <- function(x, max_bytes = Inf) {
  nm <- as.character(unlist(x$names))
  sz <- suppressWarnings(as.numeric(unlist(x$sizes)))
  if (!length(nm) || length(nm) != length(sz) || anyNA(sz)) return(NULL)
  lim <- suppressWarnings(as.numeric(unlist(x$limit))[1])
  cap <- if (length(lim) == 1L && is.finite(lim) && lim > 0) min(max_bytes, lim)
         else max_bytes
  .app_upload_problem(data.frame(name = nm, size = sz, stringsAsFactors = FALSE), cap)
}

# What the submitter is told when an upload failed or stopped moving: Shiny's
# progress bar showed an error (a refused or failed transfer), or the transfer
# made no progress for 60 seconds. The page's watcher (R/app_ui.R) only fires
# after 60 seconds in which the progress bar did not move at all, so a slow
# upload that is still moving is never cut.
# The advice about cloud folders is there because a file that exists only online
# (e.g., in OneDrive) is fetched when it is first read, which is one of the
# likeliest reasons a first try fails and a second works. The team can only look
# at the server side, where the browser and the time find the attempt in the
# access log, so the message first asks the submitter to try another browser or
# network, and then to say which browser they used, when they tried and how
# large the file is.
#' @noRd
.app_upload_failed_message <- function() {
  sprintf(paste("We could not receive your file. Please try again. If the file is",
                "in a cloud folder (for example OneDrive), please copy it to a folder",
                "on your computer first. If it still fails, please try another",
                "browser or another network (for example without a VPN). If none of",
                "that helps, please contact the MDB team (%s) and tell us which",
                "browser you used, when you tried and how large your file is."),
          .mdb_contact())
}

# TRUE when the "Receiving your file..." state of an upload has run out. It is
# tied to the page's 60-second stall watcher, so that the label stays while the
# transfer moves. `watch` is what the page said about its watcher for this
# upload:
# - "live": the watcher is on. It ends the state itself, through
#   input$upload_failed, when the upload fails or stalls, so a clock must not.
# - "done": the watcher saw "Upload complete", so the file is expected within
#   `done_cap_sec` of `done_at`.
# - "none": the watcher never started (e.g., there was no progress bar to
#   watch). Only the long safety cap `cap_sec`, counted from `started_at`, then
#   stands between a file that never arrives and a button that never comes back.
# Times are POSIXct.
#' @noRd
.app_upload_pending_lapsed <- function(watch, started_at, done_at = NULL, now = Sys.time(),
                                       cap_sec = 2 * 60 * 60, done_cap_sec = 15 * 60) {
  if (identical(watch, "live")) return(FALSE)
  secs <- function(t) as.numeric(difftime(now, t, units = "secs"))
  if (identical(watch, "done") && !is.null(done_at)) return(secs(done_at) > done_cap_sec)
  secs(started_at) > cap_sec
}

# --- Capacity, before the run rather than after the crash --------------------
# A check that needs more memory than the server has does not fail quickly: it
# fills the memory cap, stalls for most of an hour, and is then killed. The
# run-time watchdog (the limit on how long a run may take) cannot stop it,
# because the watchdog is starved along with everything else, so the only help
# is knowing beforehand.
#
# This turns an mdb_preflight_estimate() result into a sentence for the
# submitter, or NULL when there is nothing worth saying. It deliberately does
# not refuse: "beyond_measured" means that the estimator has no comparable file
# to reason from, not that the run will fail, and refusing on it would turn away
# submissions that run perfectly well. The submitter is told and decides.
#' @noRd
.app_capacity_note <- function(pf) {
  if (is.null(pf) || is.null(pf$decision)) return(NULL)
  if (!pf$decision %in% c("warn", "beyond_measured")) return(NULL)
  # Both decisions get the same text. The memory figures would not help a
  # submitter, who needs to know that the check may not finish and why it would
  # be stopped.
  limit <- getOption("mebr.app_max_run_min", 45)
  stop_after <- if (is.numeric(limit) && is.finite(limit))
    sprintf(" A check that runs longer than %d minutes is also stopped.",
            as.integer(limit)) else ""
  sprintf(paste0("Your file may be too big for the MDB submission check to process.",
                 " You can go ahead, but a check this size can take a long time,",
                 " and it may be stopped part way if it runs out of memory.%s",
                 " If that happens, or if you would rather not wait, get in touch",
                 " with the MDB team (%s)."), stop_after, .mdb_contact())
}

# Worst decision across the files of one submission, worst first. The engine
# merges a split submission into a single dataset, so the whole has to fit; the
# worst part is the closest a per-file estimator gets to that.
#' @noRd
.APP_CAPACITY_ORDER <- c("beyond_measured", "warn", "unknown", "estimate_only",
                         "ok")

#' @noRd
.app_capacity_worst <- function(estimates) {
  estimates <- Filter(function(e) !is.null(e) && !is.null(e$decision), estimates)
  if (!length(estimates)) return(NULL)
  rank <- match(vapply(estimates, function(e) e$decision, character(1)),
                .APP_CAPACITY_ORDER)
  rank[is.na(rank)] <- length(.APP_CAPACITY_ORDER) + 1L
  worst <- estimates[[which.min(rank)]]
  # Report the total timeseries size across the split, which is what the run
  # actually loads, while keeping the worst file's decision and bound.
  rows <- vapply(estimates, function(e) {
    r <- e$ts_rows
    if (is.null(r) || length(r) != 1L || is.na(r)) 0 else as.numeric(r)
  }, numeric(1))
  worst$ts_rows_total <- if (all(rows == 0)) NA_real_ else sum(rows)
  worst$n_files <- length(estimates)
  worst
}

# --- Split-submission role mapping -----------------------------------------
# The engine merges a multi-file submission only when the files are named
# {TOKEN}_{Identifier}. A multi-sheet metadata workbook keeps its plain name
# <id>.<ext>. Each single-role file is named <TOKEN>_<id>.<ext>, and its TOKEN
# becomes a sheet name the check recognises. A hyphen does not split a name into
# TOKEN and identifier.
# These helpers detect each file's role, guess a shared identifier from the file
# names, and write the files under the names that make the engine merge them.
# None needs a running session, so they can be unit-tested.

# The roles a file can have, by the app's role key: the label shown to the
# submitter and the sheet TOKEN the engine expects in the file name. A token of
# NA means the file is left unprefixed: this is the multi-sheet metadata
# workbook, whose file name is the shared identifier.
#' @noRd
.APP_ROLES <- list(
  workbook   = list(label = "Metadata file (all sheets)", token = NA_character_),
  metadata   = list(label = "Metadata",            token = "METADATA"),
  timeseries = list(label = "Timeseries",          token = "TIMESERIES"),
  people     = list(label = "People",              token = "PEOPLE"),
  veg_data   = list(label = "Vegetation data",     token = "VEGETATION DATA"),
  veg_meta   = list(label = "Vegetation metadata", token = "VEGETATION METADATA"),
  species    = list(label = "Species details",     token = "SPECIES DETAILS")
)

# TRUE when a table's column names are those of a timeseries: a
# Raw_data_identifier column plus a date or time column (Year, Month, Day, or a
# name starting with "time"), and no meta_id column. The Metadata sheet also has
# Raw_data_identifier and time-like columns (Timezone, Time_difference), so a
# table with a meta_id column is never the timeseries.
#' @noRd
.app_is_timeseries_cols <- function(cols) {
  # Strip the SoilTemp template's "required" asterisk (e.g. "Raw_data_identifier*")
  # and trim, matching how the engine normalises headers - otherwise a timeseries
  # sheet reads as "no timeseries".
  cols <- tolower(trimws(gsub("*", "", cols, fixed = TRUE)))
  !("meta_id" %in% cols) && ("raw_data_identifier" %in% cols) &&
    (any(c("year", "month", "day") %in% cols) || any(grepl("^time", cols)))
}

# The maximum number of sheet headers that the quick look at an uploaded file
# (.app_peek_file) reads. Real submissions (the core sheets plus one timeseries
# sheet per logger) sit well under this. The cap only stops a workbook with
# thousands of sheets from turning one upload into thousands of header reads, in
# the upload's own process or, when mebr.app_async_peek is FALSE, in the main
# Shiny process, which all connected submitters share.
.APP_PEEK_MAX_SHEETS <- 256L

# The sheets a check cannot do without, as the check itself finds them
# (classify_sheets and build_rejection_diagnostic): Metadata and People by their
# sheet name, the timeseries by its columns. A file missing any of them is
# REJECTED, so the upload panel names what is missing instead of "everything we
# need".
.APP_REQUIRED_PARTS <- c(metadata = "Metadata sheet", people = "People sheet",
                         timeseries = "timeseries")

# The sheet names (upper-cased) that the check reads as a role by the name
# alone, as in classify_sheets, and the names of sheets that never hold a
# timeseries. The second group is the template's own scaffolding
# (.SHEETS_SKIPPED_BY_NAME) and the DOI sheet that one parquet carries.
.APP_SHEET_NAME_ROLES <- c(METADATA = "metadata", PEOPLE = "people",
                           "VEGETATION DATA" = "veg_data",
                           "VEGETATION METADATA" = "veg_meta",
                           "SPECIES DETAILS" = "species")
.APP_NOT_TIMESERIES_SHEETS <- c("README", "DOI", "APP HABITAT TYPES",
                                "PEATLAND METADATA", "GROUNDWATER AND PEAT DATA")

# The distinct values of a parquet's SheetName column: the sheets it holds. A
# SheetName parquet is a parquet file that holds several sheets in one table,
# told apart by this column. Each row group is read as a dictionary, so only the
# few distinct names come into R and not one string per row. On the files
# measured this took 0.05 to 0.9 s and at most about 125 MB, against 2.5 s or
# 1.1 GB for the same answer from a dataset scan. It runs in the upload's own
# process, or in the main Shiny process when mebr.app_async_peek is FALSE, where
# that difference affects every connected user. The names are trimmed, as the
# loader trims them (.load_parquet_projected).
#' @noRd
.app_parquet_sheet_names <- function(path) {
  r0  <- arrow::ParquetFileReader$create(path)
  idx <- match("SheetName", names(r0$GetSchema())) - 1L
  if (is.na(idx)) return(character(0))
  props <- arrow::ParquetArrowReaderProperties$create()
  props$set_read_dictionary(idx, TRUE)
  r <- arrow::ParquetFileReader$create(path, props = props)
  out <- character(0)
  for (g in seq_len(r$num_row_groups) - 1L) {
    col <- r$ReadRowGroup(g, column_indices = idx)$SheetName
    for (k in seq_len(col$num_chunks) - 1L) {
      ch <- col$chunk(k)
      vals <- if (inherits(ch, "DictionaryArray")) {
        used <- as.vector(arrow::call_function("unique", ch$indices()))
        as.character(as.vector(ch$dictionary()))[used[!is.na(used)] + 1L]
      } else as.character(as.vector(arrow::call_function("unique", ch)))
      out <- union(out, vals)
    }
  }
  out <- trimws(out[!is.na(out)])
  unique(out[nzchar(out)])
}

# Names are upper-cased to match the names the app looks for, and invalid UTF-8
# ones are left out.
#
# Without this, toupper() would stop on a mangled name (e.g., "\xc3.\xc2.add"),
# and the quick look at the uploaded file (.app_peek_file) could not list the
# sheets of a workbook or SheetName parquet. Dropping a name loses nothing the
# app looks for, except in a SheetName parquet (one table for all sheets): a
# sheet with an unknown name may be the timeseries, so the panel would find
# none.
#' @noRd
.app_upper_names <- function(x) {
  x <- as.character(x %||% character(0))
  x <- x[!is.na(x) & validUTF8(x)]
  toupper(x)
}

# The roles that a file's sheet names give, as the check reads them: the
# Metadata, People, vegetation and species sheets are recognised by name alone.
# `cols` holds the column names of a SheetName parquet, all its sheets together.
# When it is given, any sheet with another name counts as the timeseries if
# those columns include an identifier and a time column. This uses the columns
# of all sheets together, because the sheets of a parquet cannot be told apart
# by their own columns without reading the whole file.
#' @noRd
.app_roles_by_sheet_name <- function(sheets, cols = NULL) {
  up <- .app_upper_names(sheets)
  roles <- unname(.APP_SHEET_NAME_ROLES[up[up %in% names(.APP_SHEET_NAME_ROLES)]])
  if (!is.null(cols)) {
    other <- up[!up %in% c(names(.APP_SHEET_NAME_ROLES), .APP_NOT_TIMESERIES_SHEETS)]
    cu <- gsub("[*]$", "", trimws(.app_upper_names(cols)))
    ts_cols <- (any(grepl("^RAW_DATA_IDENTIFIER", cu)) || any(cu %in% .RDI_SYNONYMS)) &&
      any(grepl(.TIME_COL_PATTERN, cu))
    if (length(other) && ts_cols) roles <- c(roles, "timeseries")
  }
  unique(roles)
}

# Which of the parts a check needs (.APP_REQUIRED_PARTS) a multi-sheet file
# lacks, given its sheet names and whether a sheet has the timeseries' columns.
#' @noRd
.app_missing_parts <- function(sheets, has_timeseries) {
  up <- .app_upper_names(sheets)
  have <- c(metadata = "METADATA" %in% up, people = "PEOPLE" %in% up,
            timeseries = isTRUE(has_timeseries))
  names(have)[!have]
}

# The upload panel's note for one multi-sheet file that lacks some of what a
# check needs (`missing`, from .app_missing_parts). NA when the sheets could not
# be read at all.
#
# Every missing part can come as a separate file of the same upload: the loader
# joins a timeseries to its workbook, and since v0.9.96 a People or Metadata
# file too when the workbook has no sheet of that name (normalise_structure).
# So the note offers the separate file for those sheets as well.
#' @noRd
.app_missing_parts_note <- function(missing) {
  if (length(missing) == 1L && is.na(missing))
    return(paste("We could not read which sheets this file holds. You can still",
                 "check it, and the check will say if anything is missing."))
  ts_hint <- "If your timeseries is a separate file, add it before checking."
  if (identical(missing, "timeseries"))
    return(paste("This file has your metadata but no timeseries.", ts_hint))
  parts <- unname(.APP_REQUIRED_PARTS[missing])
  n <- length(parts)
  listed <- if (n == 1L) parts
            else paste(paste(parts[-n], collapse = ", no "), "and no", parts[n])
  sheets <- intersect(c("metadata", "people"), missing)
  add <- if (!"timeseries" %in% missing) {
    if (length(sheets) == 1L) "Add it to your file or as a separate file before checking."
    else "Add them to your file or as separate files before checking."
  } else {
    paste(if (length(sheets) == 1L)
            sprintf("Add the %s to your file or as a separate file.",
                    .APP_REQUIRED_PARTS[[sheets]])
          else "Add the Metadata and People sheets to your file or as separate files.",
          ts_hint)
  }
  sprintf("This file has no %s. %s", listed, add)
}

# A quick look at an uploaded file for the upload panel, run in its own process
# (unless mebr.app_async_peek is FALSE) as readxl parses a whole .xlsx sheet for
# its header. It never brings a big file's rows into R, fails or rejects a file.
#
# It returns the first table's column names, whether the file is multi-sheet,
# its sheet names, `missing` (which of Metadata, People and a timeseries it
# lacks) and `complete` (TRUE for a multi-sheet file lacking none). `missing` is
# filled for multi-sheet files only, and is NA if a later read failed or the
# process crashed or timed out. An unopenable file reads like a single table.
#' @noRd
.app_peek_file <- function(name, path) {
  ext <- tolower(tools::file_ext(name))
  cols <- character(0); multi <- FALSE; has_ts <- FALSE
  sheets <- NULL                 # the sheet names, once read
  roles_inside <- character(0)   # roles a multi-sheet file already contains
  besides_ts <- character(0)     # a timeseries workbook's other sheets with content
  sheet_cols <- list()           # each peeked sheet's column names, by sheet
  empty_optional <- character(0) # optional sheets with no data, left out by the check
  try({
    if (ext %in% c("xlsx", "ods")) {
      sh  <- if (ext == "xlsx") readxl::excel_sheets(path) else readODS::list_ods_sheets(path)
      hdr <- function(s) if (ext == "xlsx") {
        names(readxl::read_excel(path, sheet = s, n_max = 0))
      } else {
        names(readODS::read_ods(path, sheet = s, range = "A1:AZ1"))
      }
      multi    <- length(sh) > 1
      # Limit the number of header reads. They run in the upload's own process,
      # or in the main Shiny process when mebr.app_async_peek is FALSE. A
      # crafted workbook with thousands of sheets would otherwise cost one
      # header read per sheet and hold that process, which in the main process
      # blocks every connected user. Real submissions, including per-logger
      # timeseries splits (e.g., 18 sheets), sit far below this cap. Beyond it
      # only the first sheets are read, and the worker still checks the whole
      # file, so this softens the upload hint and does not reject anything.
      sh_peek  <- utils::head(sh, .APP_PEEK_MAX_SHEETS)
      hdrs     <- lapply(sh_peek, hdr)           # read each header once (capped)
      # The optional sheets that hold nothing, which the check leaves out
      # (.empty_sheets_dropped), so the panel can name them. Only those sheets
      # are read past their header, five rows each.
      opt <- which(toupper(trimws(sh_peek)) %in% .OPTIONAL_ROLE_SHEETS)
      empty_optional <- trimws(sh_peek[opt][vapply(opt, function(i)
        (ext == "xlsx" && !length(hdrs[[i]])) || .app_sheet_is_empty(path, ext, sh_peek[i]),
        logical(1))])
      # An .xlsx sheet with no cells at all (e.g., Excel's empty Sheet2 and
      # Sheet3) is left out when working out what the file is. The loader drops
      # such a sheet too, so ignoring it cannot lose data. Without this, a
      # timeseries workbook carrying one would read as a second metadata
      # workbook. readxl gives an empty sheet no column names, while any cell
      # with content gives it one, wherever the cell is. A sheet with content is
      # therefore never ignored. An .ods header is read from the first row only,
      # so an .ods sheet cannot be told empty here.
      if (ext == "xlsx") {
        filled <- lengths(hdrs) > 0L
        if (any(filled) && !all(filled)) {
          sh      <- c(sh_peek[filled], sh[-seq_along(sh_peek)])
          sh_peek <- sh_peek[filled]
          hdrs    <- hdrs[filled]
          multi   <- length(sh) > 1
        }
      }
      cols     <- hdrs[[1]]
      sheet_cols <- stats::setNames(hdrs, sh_peek)
      # A sheet counts as the timeseries by its shape. Whether it also has value
      # columns can only be decided after cleaning (a combined Date column
      # becomes Year, Month and Day), so a file without value columns is
      # rejected by the check (.reject_unassemblable_verdicts) and not guessed
      # from the headers here.
      ts_flags <- vapply(hdrs, .app_is_timeseries_cols, logical(1))
      has_ts   <- any(ts_flags)
      if (multi) {
        r <- vapply(hdrs, function(h) .app_detect_role(list(multi = FALSE, cols = h)),
                    character(1))
        roles_inside <- unique(c(r[r %in% names(.APP_ROLES)],
                                 .app_roles_by_sheet_name(sh)))
        besides_ts   <- .app_sheets_besides_timeseries(sh_peek, ts_flags)
      }
      # Set last: if anything above fails, the sheets count as unread (the panel
      # says it could not read them) rather than as read and lacking a part.
      sheets   <- sh
    } else if (ext == "parquet") {
      cols     <- names(arrow::open_dataset(path)$schema)
      multi    <- "SheetName" %in% cols          # a SheetName parquet emulates sheets
      # A SheetName parquet holds all sheets in one table. Metadata and People
      # are found by sheet name, the timeseries by columns: an unknown sheet
      # (not a role sheet or known non-timeseries one) plus RAW_DATA_IDENTIFIER
      # (or synonym) and TIME (or TIME_1) columns, from the whole table. This
      # stops "everything we need" for a parquet with no People sheet.
      if (multi) {
        sh           <- .app_parquet_sheet_names(path)
        roles_inside <- .app_roles_by_sheet_name(sh, cols)
        has_ts       <- "timeseries" %in% roles_inside
        sheets       <- sh                       # set last, as above
      }
    } else {                                     # csv / txt
      cols <- names(data.table::fread(path, nrows = 0L))
    }
  }, silent = TRUE)
  multi <- isTRUE(multi)
  missing <- if (!multi) character(0)
             else if (is.null(sheets)) NA_character_
             else .app_missing_parts(sheets, has_ts)
  list(ext = ext, cols = cols, multi = multi,
       complete = multi && !anyNA(missing) && !length(missing),
       missing = missing, sheets = sheets, roles_inside = roles_inside,
       besides_ts = if (multi) besides_ts else character(0),
       sheet_cols = sheet_cols, empty_optional = empty_optional)
}

# TRUE when a sheet holds no data as the loader reads it (clean_ghosts gives
# NULL), judged from its first five rows. FALSE when it cannot be read: a sheet
# is never called empty on a guess.
#' @noRd
.app_sheet_is_empty <- function(path, ext, sheet) {
  tryCatch(suppressMessages({
    df <- if (ext == "xlsx") readxl::read_excel(path, sheet = sheet, n_max = 5, na = .na_strings)
          else readODS::read_ods(path, sheet = sheet, range = "A1:AZ6")
    is.null(clean_ghosts(as.data.frame(df)))
  }), error = function(e) FALSE)
}

# The upload panel's line naming the empty optional sheets the check leaves out.
# NULL when there are none.
#' @noRd
.app_empty_sheets_note <- function(sheets, class = "small text-muted mt-n2 mb-2") {
  if (!length(sheets)) return(NULL)
  shiny::div(class = class,
    sprintf("Empty %s we'll leave out: %s", if (length(sheets) == 1L) "sheet" else "sheets",
            paste(sheets, collapse = ", ")))
}

# The sheets other than the timeseries sheets in a workbook that has a
# timeseries but no sheet named for a role (Metadata, People, or the vegetation
# and species sheets), e.g., the Notes sheet of a timeseries .xlsx. Empty when
# no sheet has the shape of a timeseries, or when a sheet is named for a role
# (the file is then a metadata workbook). `ts_flags` has one entry per element
# of `sheets`.
#' @noRd
.app_sheets_besides_timeseries <- function(sheets, ts_flags) {
  if (!any(ts_flags)) return(character(0))
  if (any(.app_upper_names(sheets) %in% names(.APP_SHEET_NAME_ROLES))) return(character(0))
  sheets[!ts_flags]
}

# A split upload with more than one multi-sheet file cannot be put together,
# because the app treats each such file as the metadata workbook. One of these
# files may be a timeseries with another sheet that has content (e.g., a notes
# sheet). The split is still refused then, since reading that sheet as notes
# would be a guess that could lose data, but the refusal names the sheet. `info`
# is the per-file list from detected() (name, multi, besides_ts). NULL when
# there is nothing to name; the role check (.app_roles_problem) then gives its
# usual message for two workbooks.
#' @noRd
.app_split_sheets_problem <- function(info) {
  multi <- Filter(function(i) isTRUE(i$multi), info)
  if (length(multi) < 2L) return(NULL)
  notes <- unlist(lapply(multi, function(i) {
    x <- i$besides_ts %||% character(0)
    if (!length(x)) return(NULL)
    q <- sprintf("'%s'", x)
    n <- length(q)
    listed <- if (n == 1L) q else paste(paste(q[-n], collapse = ", "), "and", q[n])
    sprintf(paste("%s has %s besides your timeseries: %s. Remove %s from the file,",
                  "or upload your timeseries as a file on its own."),
            i$name, if (n == 1L) "another sheet" else "other sheets", listed,
            if (n == 1L) "that sheet" else "those sheets")
  }))
  if (!length(notes)) return(NULL)
  paste(notes, collapse = " ")
}

# Best-guess role for one peeked file: "workbook" for anything multi-sheet,
# otherwise by the single table's signature columns; "unknown" if nothing fits.
#' @noRd
.app_detect_role <- function(peek) {
  if (isTRUE(peek$multi)) return("workbook")
  cols  <- tolower(trimws(gsub("*", "", peek$cols, fixed = TRUE)))
  has   <- function(...) any(c(...) %in% cols)
  if (.app_is_timeseries_cols(peek$cols))                         return("timeseries")
  if (has("meta_id")) {                                    # metadata-family sheet
    if (has("email", "lastname", "firstname")) return("people")
    return("metadata")
  }
  if (has("species_name") && has("cover", "presence", "biomass")) return("veg_data")
  if (has("survey_id") && any(grepl("survey_method", cols)))      return("veg_meta")
  if (has("species_trait"))                                       return("species")
  "unknown"
}

# Plain-language structural signal behind a confident role detection, for warning
# a submitter who assigns a role that disagrees with what the file looks like.
#' @noRd
.ROLE_SIGNAL <- c(
  metadata   = "a Metadata sheet (it has a meta_id column)",
  timeseries = "a Time-series sheet (it has a Raw_data_identifier and a time column)",
  people     = "a People sheet (it has contact columns)",
  veg_data   = "a Vegetation-data sheet",
  veg_meta   = "a Vegetation-metadata sheet",
  species    = "a Species-details sheet")

# A soft note when the role a submitter assigned to a file disagrees with the
# role its columns point to (a likely mislabel); NULL when they agree, the file
# is unrecognised, or no role is set yet.
#' @noRd
.app_role_mismatch_note <- function(filename, det_role, assigned) {
  if (is.null(det_role) || is.na(det_role) || !(det_role %in% names(.ROLE_SIGNAL))) {
    return(NULL)
  }
  if (is.null(assigned) || !nzchar(assigned) || identical(assigned, det_role)) {
    return(NULL)
  }
  lab <- .APP_ROLES[[assigned]]$label %||% assigned
  sprintf("%s looks like %s, but you set it to %s.",
          filename, .ROLE_SIGNAL[[det_role]], lab)
}

# The yellow note shown before the check for the one overlap that the "which
# copy?" question does not ask about: a workbook sheet that looks like a role by
# its columns but is not named for it (e.g., 'Sheet1' with People columns),
# beside a separate file given that role. The loader finds the role sheets by
# name, so the separate file is used and 'Sheet1' is left out of the package, as
# the check says.
#
# Before v0.9.97 this note was shown for every role that a workbook held and a
# separate file was also given, and said "Only one will be used, which may not
# be the newer copy". That is no longer true: a second copy is now the
# submitter's choice (the question, .app_copy_questions), a workbook sheet with
# no rows is filled by the file, and a timeseries of another logger joins.
# `info` is the per-file list from detected() (name, multi, sheets, sheet_cols);
# `roles` are the assigned roles.
#' @noRd
.app_container_overlap_notes <- function(info, roles) {
  n <- length(info)
  if (n < 2L) return(character(0))
  notes <- character(0)
  for (i in seq_len(n)) {
    if (!isTRUE(info[[i]]$multi)) next
    sc <- info[[i]]$sheet_cols %||% list()
    named <- toupper(trimws(names(sc)))
    for (j in seq_len(n)) {
      rj <- roles[j]
      if (j == i || is.null(rj) || is.na(rj) || !nzchar(rj) ||
          rj %in% c("workbook", "unknown", "timeseries")) next
      tok <- .APP_ROLES[[rj]]$token
      # A sheet named for the role is the question's (or the file fills it).
      if (tok %in% named) next
      looks <- names(sc)[vapply(sc, function(h)
        identical(.app_detect_role(list(multi = FALSE, cols = h)), rj), logical(1))]
      if (!length(looks)) next
      lab <- .APP_ROLES[[rj]]$label %||% rj
      notes <- c(notes, sprintf(paste(
        "%s has a sheet that looks like a %s sheet (%s), and you also uploaded %s",
        "as %s. We use %s as your %s sheet."),
        info[[i]]$name, lab, paste(sprintf("'%s'", looks), collapse = ", "),
        info[[j]]$name, lab, info[[j]]$name, lab))
    }
  }
  notes
}


# ---- A sheet given twice (v0.9.97) -------------------------------------------
# The upload panel asks which copy to use, before the check, whenever the upload
# holds one sheet twice. This is so when the sheet is in the workbook and as a
# separate file, in two separate files, or in two timeseries sheets of the
# workbook. Neither copy is ticked in advance, and Check waits for the answer.
# What counts as a copy is the loader's own rule (.is_second_copy in
# sheet_copies.R). Two copies count when both have rows, for Metadata, People or
# an optional sheet. Two timeseries count when they share an identifier. The
# answer is kept in rv$sheet_copies (rv holds the session's state) and reaches
# the worker as mdb_config(sheet_copies=). A separate file that was not picked
# is never set up as an input, and a workbook sheet that was not picked is left
# out by the loader.
#
# Everything here reads the upload's files, but only where a sheet can be given
# twice: a role that two places of the upload hold. Most uploads read nothing.

# Every place in the upload that holds a sheet of a role, as the loader will see
# it: a workbook sheet named for a role, a workbook sheet with the timeseries'
# columns, and each separate file with the role it was given. `info` is
# detected()$info, `paths` the uploaded files' paths, `roles` their roles.
#' @noRd
.app_copy_members <- function(info, paths, roles) {
  out <- list()
  add <- function(i, role, kind, sheet = NA_character_) {
    nm <- info[[i]]$name
    out[[length(out) + 1L]] <<- list(
      key = if (kind == "sheet") sprintf("sheet:%d:%s", i, sheet) else sprintf("file:%d", i),
      i = i, name = nm, path = paths[i], ext = tolower(tools::file_ext(nm)),
      size = suppressWarnings(file.size(paths[i])),
      role = role, kind = kind, sheet = sheet,
      # The header was already read by the quick look at the uploaded file
      # (.app_peek_file), so it is not read a second time.
      cols = if (kind == "sheet") info[[i]]$sheet_cols[[sheet]] else NULL,
      label = if (kind == "sheet") .copy_label(nm, sheet, TRUE) else nm)
  }
  for (i in seq_along(info)) {
    fi <- info[[i]]
    if (isTRUE(fi$multi)) {
      sh <- fi$sheets %||% character(0)
      ok <- validUTF8(sh)
      up <- ifelse(ok, toupper(trimws(sh)), "")
      sc <- fi$sheet_cols %||% list()
      pq_ts <- tolower(tools::file_ext(fi$name)) == "parquet" &&
        "timeseries" %in% (fi$roles_inside %||% character(0))
      for (k in seq_along(sh)) {
        if (up[k] %in% .ROLE_SHEETS_BY_NAME) { add(i, up[k], "sheet", sh[k]); next }
        is_ts <- if (!is.null(sc[[sh[k]]])) .app_is_timeseries_cols(sc[[sh[k]]])
                 else pq_ts && nzchar(up[k]) && !up[k] %in% .APP_NOT_TIMESERIES_SHEETS
        if (isTRUE(is_ts)) add(i, "TIMESERIES", "sheet", sh[k])
      }
    } else {
      r <- roles[i]
      if (is.na(r) || !nzchar(r) || r %in% c("workbook", "unknown")) next
      tok <- .APP_ROLES[[r]]$token
      if (!is.null(tok) && !is.na(tok)) add(i, tok, "file")
    }
  }
  out
}

# The column that holds a timeseries' identifiers, by name ("Raw_data_identifier",
# with or without the template's asterisk, or a synonym such as Logger), or NA.
#' @noRd
.app_rdi_col <- function(cols) {
  up <- toupper(gsub("[*]$", "", trimws(as.character(cols))))
  j <- which(grepl("^RAW_DATA_IDENTIFIER", up))
  if (!length(j)) j <- which(up %in% .RDI_SYNONYMS)
  if (length(j)) as.character(cols)[j[1]] else NA_character_
}

# The rows of one sheet of a SheetName parquet (its name trimmed, as the loader
# reads it), only the columns in `cols` when given. Arrow filters it, so only
# that sheet's rows come into R.
#' @noRd
.app_parquet_sheet <- function(path, sheet, cols = NULL) {
  ds <- arrow::open_dataset(path)
  raw <- unique(as.character(dplyr::pull(dplyr::collect(
    dplyr::distinct(dplyr::select(ds, "SheetName"))), "SheetName")))
  hit <- raw[!is.na(raw) & trimws(raw) == sheet]
  q <- dplyr::filter(ds, SheetName %in% hit)
  if (length(cols)) q <- dplyr::select(q, dplyr::all_of(cols))
  df <- as.data.frame(dplyr::collect(q))
  df[, setdiff(names(df), "SheetName"), drop = FALSE]
}

# What a copy holds, read the way the loader reads it: its data rows, and for a
# timeseries its identifiers (from an .xlsx sheet, a parquet or a csv/txt file
# only the identifier column is read, so a large timeseries costs one column; an
# .ods sheet and a separate .xlsx or .ods file are read whole). The template's
# own rows do not count, as the loader leaves them out (.sheet_data_rows,
# template_rows.R): a timeseries that carries one of the template's identifiers
# (Plot3_1, ...) is read whole, when small enough, to tell its example rows from
# data. NULL when it cannot be read, or when an .xlsx or parquet timeseries
# sheet has no identifier column; the panel then asks rather than guesses.
#' @noRd
.app_copy_evidence <- function(m) {
  ts <- identical(m$role, "TIMESERIES")
  # The whole copy, as the loader reads it.
  read_full <- function() {
    if (m$kind == "sheet" && m$ext == "xlsx")
      clean_ghosts(as.data.frame(readxl::read_excel(m$path, sheet = m$sheet, na = .na_strings,
                                                    guess_max = .XLSX_GUESS_MAX)))
    else if (m$kind == "sheet" && m$ext == "ods")
      clean_ghosts(as.data.frame(readODS::read_ods(m$path, sheet = m$sheet)))
    else if (m$kind == "sheet" && m$ext == "parquet")
      clean_ghosts(.app_parquet_sheet(m$path, m$sheet))
    else if (m$ext %in% c("xlsx", "ods")) {
      sh <- read_all_sheets(m$path, format = m$ext)
      if (length(sh)) sh[[1]] else NULL
    } else if (m$ext == "parquet")
      clean_ghosts(as.data.frame(arrow::read_parquet(m$path)))
    else {                                       # csv / txt
      p <- sniff_delim(m$path)
      clean_ghosts(data.table::fread(m$path, sep = p$sep, dec = p$dec, header = TRUE,
                                     na.strings = .na_strings, encoding = "unknown",
                                     data.table = FALSE))
    }
  }
  # The loader's readers say what they found as they go; here that is noise.
  suppressMessages(tryCatch({
    if (!ts) return(list(rows = .sheet_data_rows(read_full()), ids = character(0)))
    if (m$kind == "sheet" && m$ext == "xlsx") {
      hdr <- m$cols %||% names(readxl::read_excel(m$path, sheet = m$sheet, n_max = 0))
      col <- .app_rdi_col(hdr)
      if (is.na(col)) return(NULL)
      # Every other column is skipped, aligned with the header as read. readxl
      # refuses that on a sheet with a header and no rows (e.g., the template's
      # empty timeseries sheet), so that sheet is read as text instead.
      ct <- ifelse(seq_along(hdr) == match(col, hdr), "text", "skip")
      v <- tryCatch(readxl::read_excel(m$path, sheet = m$sheet, col_types = ct)[[1]],
                    error = function(e) {
                      d <- readxl::read_excel(m$path, sheet = m$sheet, col_types = "text")
                      if (nrow(d) && col %in% names(d)) d[[col]] else character(0)
                    })
      df <- stats::setNames(data.frame(v, stringsAsFactors = FALSE), col)
    } else if (m$kind == "sheet" && m$ext == "ods") {
      df <- read_full()
    } else if (m$kind == "sheet" && m$ext == "parquet") {
      col <- .app_rdi_col(names(arrow::open_dataset(m$path)$schema))
      if (is.na(col)) return(NULL)
      df <- .app_parquet_sheet(m$path, m$sheet, col)
    } else if (m$ext %in% c("xlsx", "ods")) {
      df <- read_full()
    } else if (m$ext == "parquet") {
      col <- .app_rdi_col(names(arrow::open_dataset(m$path)$schema))
      df <- as.data.frame(if (!is.na(col))
        arrow::read_parquet(m$path, col_select = dplyr::all_of(col))
        else arrow::read_parquet(m$path))
    } else {                                     # csv / txt
      p <- sniff_delim(m$path)
      hdr <- names(data.table::fread(m$path, sep = p$sep, nrows = 0L))
      col <- .app_rdi_col(hdr)
      df <- data.table::fread(m$path, sep = p$sep, dec = p$dec, header = TRUE,
                              na.strings = .na_strings, encoding = "unknown",
                              data.table = FALSE,
                              select = if (!is.na(col)) col else NULL,
                              colClasses = if (!is.na(col)) "character" else NULL)
    }
    ts_ids <- function(d) {
      j <- if (is.data.frame(d) && ncol(d)) {
        k <- match(.app_rdi_col(names(d)), names(d)); if (is.na(k)) 1L else k
      } else NA_integer_
      v <- if (!is.na(j)) trimws(as.character(d[[j]])) else character(0)
      v[!is.na(v) & nzchar(v)]
    }
    v <- ts_ids(df)
    # The loader leaves out the template's example rows (e.g., Plot3_1), so they
    # do not count as a copy. The copy is read whole to find them.
    tpl_ids <- toupper(.tpl_reference()$anchors[["RAWDATAIDENTIFIER"]] %||% character(0))
    if (any(toupper(v) %in% tpl_ids) &&
        isTRUE(m$size <= .APP_COPY_SAME_FILE_MAX_BYTES)) {
      full <- read_full()
      if (is.data.frame(full) && nrow(full))
        v <- ts_ids(full[!.template_example_mask(full), , drop = FALSE])
    }
    list(rows = length(v), ids = unique(toupper(v)))
  }, error = function(e) NULL))
}

# The size limit (5 MB) for reading a file again before the check. Two
# timeseries sheets of one workbook are compared only in a file this small
# (.app_copy_questions). A timeseries copy is read whole, to tell the template's
# example rows from data, only when it is this small (.app_copy_evidence). A
# template-sized workbook reads in well under a second, while multi-logger
# workbooks can be over 100 MB.
.APP_COPY_SAME_FILE_MAX_BYTES <- 5 * 1024^2

# The "which copy?" questions for an upload: one per group of copies of a sheet,
# for the copies that are second copies of each other (.is_second_copy).
# `members` from .app_copy_members, `evidence(m)` returns .app_copy_evidence for
# a member (the server caches it), `gen` the upload generation that namespaces
# the question's key and input id. A copy that could not be read counts as one,
# so the submitter is asked rather than a copy guessed at.
#' @noRd
.app_copy_questions <- function(members, evidence, gen = 0L) {
  if (length(members) < 2L) return(list())
  roles <- unique(vapply(members, `[[`, character(1), "role"))
  out <- list()
  for (role in roles) {
    ms <- Filter(function(m) identical(m$role, role), members)
    if (length(ms) < 2L) next
    # The workbook's sheets first, then the files as uploaded, so the question
    # reads the same whatever order the files were chosen in. (Two sheets of
    # one workbook can be copies only as timeseries: a workbook cannot hold two
    # sheets with one name.)
    ms <- ms[order(vapply(ms, function(m) m$kind != "sheet", logical(1)),
                   vapply(ms, `[[`, integer(1), "i"))]
    n <- length(ms)
    # Read a copy only when a pair needs it, once.
    ev <- vector("list", n); read <- rep(FALSE, n)
    ev_of <- function(k) {
      if (!read[k]) { ev[[k]] <<- evidence(ms[[k]]); read[k] <<- TRUE }
      ev[[k]]
    }
    # Union-find over the pairs that are second copies of each other.
    parent <- seq_len(n)
    find <- function(x) { while (parent[x] != x) x <- parent[x]; x }
    for (a in seq_len(n - 1L)) for (b in seq(a + 1L, n)) {
      # Two timeseries sheets of one workbook are compared only when the
      # workbook is small enough to read again quickly
      # (.APP_COPY_SAME_FILE_MAX_BYTES). Each sheet is one more read of the
      # whole workbook in the app's main process. A large per-logger workbook
      # (up to 18 timeseries sheets and over 100 MB) would therefore wait tens
      # of seconds for a question it does not need, because no two of its sheets
      # share an identifier. A larger workbook is left to the check, whose value
      # checks cover all its timeseries sheets.
      if (ms[[a]]$i == ms[[b]]$i &&
          isTRUE(ms[[a]]$size > .APP_COPY_SAME_FILE_MAX_BYTES)) next
      ea <- ev_of(a); eb <- ev_of(b)
      copy <- if (is.null(ea) || is.null(eb)) TRUE
              else .is_second_copy(role, ea$rows, eb$rows, ea$ids, eb$ids)
      if (isTRUE(copy)) parent[find(b)] <- find(a)
    }
    groups <- split(seq_len(n), vapply(seq_len(n), find, integer(1)))
    for (g in groups) {
      if (length(g) < 2L) next
      gm <- ms[g]; ge <- ev[g]
      key <- sprintf("%d|%s|%s", gen, role,
                     paste(sort(vapply(gm, `[[`, character(1), "key")), collapse = "+"))
      out[[length(out) + 1L]] <- list(
        key = key, role = role,
        input_id = sprintf("copy_%d_%d", gen, length(out) + 1L),
        text = .app_copy_question_text(role, gm, ge),
        members = gm, evidence = ge,
        options = lapply(gm, function(m) list(value = m$key,
                                              label = .copy_cap(m$label))))
    }
  }
  out
}

# The question, naming each copy with its rows, e.g., "Your workbook Alps.xlsx
# has a People sheet (4 rows), and you also uploaded people.csv (5 rows). Which
# should we use?" For a timeseries it adds that the copies hold measurements of
# the same sensors and, when there are two copies, says how many sensors only
# one of them has.
#' @noRd
.app_copy_question_text <- function(role, members, evidence) {
  ts <- identical(role, "TIMESERIES")
  lab <- .COPY_ROLE_LABELS[[role]]
  rows <- function(k) .copy_rows_txt(evidence[[k]]$rows %||% NA_integer_)
  kinds <- vapply(members, `[[`, character(1), "kind")
  n <- length(members)
  same <- if (ts) ", with measurements of the same sensors" else ""
  # A SheetName parquet holds sheets too, but nobody calls it a workbook.
  your <- function(m) if (identical(m$ext, "parquet")) "Your file" else "Your workbook"
  lead <- if (n == 2L && all(kinds == c("sheet", "file"))) {
    if (ts) sprintf(paste("%s %s has a timeseries sheet, '%s'%s, and you also",
                          "uploaded %s%s%s."),
                    your(members[[1]]), members[[1]]$name, members[[1]]$sheet, rows(1),
                    members[[2]]$name, rows(2), same)
    else sprintf("%s %s has a %s sheet%s, and you also uploaded %s%s.",
                 your(members[[1]]), members[[1]]$name, lab, rows(1),
                 members[[2]]$name, rows(2))
  } else if (n == 2L && all(kinds == "file")) {
    sprintf("You uploaded two %s files%s: %s%s and %s%s.",
            if (ts) "timeseries" else lab, same,
            members[[1]]$name, rows(1), members[[2]]$name, rows(2))
  } else if (n == 2L && all(kinds == "sheet")) {
    sprintf("%s %s has two timeseries sheets%s: '%s'%s and '%s'%s.",
            your(members[[1]]), members[[1]]$name, same, members[[1]]$sheet, rows(1),
            members[[2]]$sheet, rows(2))
  } else {
    each <- vapply(seq_len(n), function(k) paste0(members[[k]]$label, rows(k)),
                   character(1))
    sprintf("Your upload gives the %s %d times%s: %s and %s.",
            if (ts) "timeseries" else paste(lab, "sheet"), n, same,
            paste(each[-n], collapse = ", "), each[n])
  }
  only <- character(0)
  if (ts && n == 2L && !is.null(evidence[[1]]) && !is.null(evidence[[2]])) {
    for (k in 1:2) {
      extra <- length(setdiff(evidence[[k]]$ids, evidence[[3L - k]]$ids))
      if (extra) only <- c(only, sprintf(
        "%s also has measurements of %d sensor%s that %s does not.",
        .copy_cap(members[[k]]$label), extra, if (extra == 1L) "" else "s",
        members[[3L - k]]$label))
    }
  }
  paste(c(lead, only, "Which should we use?"), collapse = " ")
}

# Turns the submitter's answers into the choices passed to the run
# (mdb_config(sheet_copies=)), the uploaded files not to hand to the run, and
# one record line per question. `answers` is rv$sheet_copies, which maps each
# question key to the key of the copy picked (rv holds the session's state).
# `id` is the submission name. NULL while a question is still open.
#' @noRd
.app_copy_plan <- function(questions, answers, id) {
  entries <- list(); unstaged <- integer(0); record <- list()
  for (q in questions) {
    a <- answers[[q$key]]
    keys <- vapply(q$members, `[[`, character(1), "key")
    if (is.null(a) || !a %in% keys) return(NULL)
    k <- match(a, keys)
    keep <- q$members[[k]]
    side <- function(m, e, kind) list(kind = kind,
      sheet = if (m$kind == "sheet") m$sheet else NULL,
      label = m$label, rows = e$rows %||% NA_integer_)
    dropped <- character(0)
    for (j in setdiff(seq_along(keys), k)) {
      d <- q$members[[j]]
      entries[[length(entries) + 1L]] <- list(
        id = id, role = q$role,
        keep = side(keep, q$evidence[[k]], keep$kind),
        drop = side(d, q$evidence[[j]], if (d$kind == "sheet") "sheet" else "unstaged"))
      if (d$kind == "file") unstaged <- c(unstaged, d$i)
      dropped <- c(dropped, d$label)
    }
    record[[length(record) + 1L]] <- list(role = q$role, question = q$text,
                                          kept = keep$label, dropped = dropped)
  }
  list(entries = entries, unstaged = sort(unique(unstaged)), record = record)
}

# Turns each answer to a "which copy?" question into one entry of the record of
# what the submitter chose, in the shape that add() in
# .app_submitter_confirmations produces. It records the submitter's choice of
# which of their data is used. The stage "choose_sheet_copy" lets the report say
# that the choice was applied.
#' @noRd
.app_copy_record_entries <- function(record) {
  lapply(record %||% list(), function(r) {
    ts <- identical(r$role, "TIMESERIES")
    lab <- .COPY_ROLE_LABELS[[r$role]]
    what <- if (ts) "timeseries" else sprintf("%s sheet", lab)
    n <- length(r$dropped)
    not_used <- if (n == 1L) sprintf("%s is not used.", .copy_cap(r$dropped))
                else sprintf("%s and %s are not used.",
                             .copy_cap(paste(r$dropped[-n], collapse = ", ")), r$dropped[n])
    list(class = "changed_on_request", topic = "Sheets given twice",
         subject = if (ts) "Timeseries" else lab, question = r$question,
         answer = .copy_cap(r$kept),
         asked = sprintf("Use %s as your %s. %s", r$kept, what, not_used),
         stage = "choose_sheet_copy")
  })
}

# The entries of the record of the submitter's answers for an upload of several
# files: one per file that has a role dropdown, in the shape of add() in
# .app_submitter_confirmations. The entry says "You confirmed" where the
# submitter kept the app's guess and "You chose" where they changed it, naming
# the role as the dropdown does (.APP_ROLES). Two kinds of file get no entry. A
# workbook with all the sheets has its role shown, not chosen. An unused copy of
# a sheet given twice (`unstaged`) is covered by the copy question's own entry.
# `info` is the upload's detection (detected()$info), `roles` the roles the
# check used, `names` the file names. Each file has one slot (`key`), so a later
# answer replaces the earlier one, and its line is shown on its own, without the
# heading above it (`lead = FALSE`).
#' @noRd
.app_role_record_entries <- function(info, roles, names, unstaged = integer(0)) {
  if (length(info) < 2L) return(list())
  label <- function(r) .APP_ROLES[[r]]$label %||% NA_character_
  out <- list()
  for (i in seq_along(info)) {
    if (isTRUE(info[[i]]$multi) || i %in% unstaged) next
    r <- as.character(roles[i] %||% "")
    if (!nzchar(r) || is.na(label(r))) next
    f <- as.character(names[i] %||% info[[i]]$name %||% "")
    guess <- as.character(info[[i]]$role %||% "")
    asked <- if (identical(guess, r))
      sprintf("You confirmed that %s is your %s sheet.", f, label(r))
    else if (!nzchar(guess) || is.na(label(guess)) || identical(guess, "workbook"))
      # No guess to name: the dropdown asked them to choose.
      sprintf("You chose %s as your %s sheet.", f, label(r))
    else sprintf("You chose %s as your %s sheet (we had guessed %s).", f, label(r),
                 label(guess))
    out[[length(out) + 1L]] <- list(
      class = "changed_on_request", topic = "Files", subject = "",
      question = paste("Several files. We guessed what each one is; please confirm, then",
                       "give the submission a name."),
      answer = label(r), asked = asked, stage = NA_character_,
      key = f, lead = FALSE, one_answer = TRUE)
  }
  out
}

# A shared submission identifier guessed from the file names, or "" when the
# names do not give one clear answer (the app then asks the submitter). The
# extension and a leading TOKEN_ prefix are removed from each name, and the
# remainder is returned if it is the same for all files.
#' @noRd
.app_guess_submission_id <- function(names) {
  tokens <- Filter(nzchar, vapply(.APP_ROLES, function(r) r$token %||% "", character(1)))
  stem <- function(n) {
    s <- tools::file_path_sans_ext(n)
    for (t in tokens) {
      pre <- paste0(t, "_")
      if (toupper(substr(s, 1, nchar(pre))) == pre) {
        return(substr(s, nchar(pre) + 1L, nchar(s)))
      }
    }
    s
  }
  u <- unique(vapply(names, stem, character(1)))
  if (length(u) == 1L && nzchar(u)) u else ""
}

# The engine-merge filename for a role + shared id + extension. A workbook or an
# unrecognised single file is left unprefixed (<id>.<ext>); a known single-role
# file gets its <TOKEN>_<id>.<ext> name.
#' @noRd
.app_role_filename <- function(role, id, ext) {
  tok <- .APP_ROLES[[role]]$token
  if (is.null(tok) || is.na(tok)) sprintf("%s.%s", id, ext)
  else sprintf("%s_%s.%s", tok, id, ext)
}

# Copy uploaded files into dest under the names that make the engine merge them
# into one dataset <id>. `names`/`paths`/`roles` are aligned vectors; returns the
# written paths.
#' @noRd
.app_assemble_inputs <- function(names, paths, roles, id, dest) {
  dir.create(dest, recursive = TRUE, showWarnings = FALSE)
  vapply(seq_along(names), function(i) {
    ext <- tolower(tools::file_ext(names[i]))
    dst <- file.path(dest, .app_role_filename(roles[i], id, ext))
    file.copy(paths[i], dst, overwrite = TRUE)
    dst
  }, character(1))
}

# Make a submitter-typed submission name safe as a filename stem and dataset
# identifier: trim, collapse runs of anything but letters/digits/._- to a single
# "_", drop leading/trailing separators, and cap at 64 characters.
#' @noRd
.app_sanitize_id <- function(id) {
  s <- gsub("[^A-Za-z0-9._-]+", "_", trimws(id %||% ""))
  s <- gsub("^[._-]+|[._-]+$", "", s)
  substr(s, 1L, 64L)
}

# A (sanitised) submission name is valid when it starts with a letter or digit
# and is 1-64 of letters/digits/._-.
#' @noRd
.app_valid_id <- function(id) grepl("^[A-Za-z0-9][A-Za-z0-9._-]{0,63}$", id)

# The message for an invalid submission name, or NULL. The name is asked for
# with every upload. `id` is the sanitised name and `raw_name` the typed text,
# which tells "typed nothing" from "typed only punctuation".
#' @noRd
.app_name_problem <- function(id, raw_name = id) {
  if (.app_valid_id(id)) return(NULL)
  if (nzchar(trimws(raw_name))) {
    paste("The submission name can use letters, numbers, hyphen and underscore,",
          "and must start with a letter or number.")
  } else {
    "Please enter a submission name."
  }
}

# The message for the role assignment of a split upload (each role a single
# file, none left unknown), or NULL. Two files with the same role are ambiguous.
# Several timeseries files are an advanced case that is not supported yet.
# TODO: Improve this feature to allow several timeseries files in one split
# upload.
#' @noRd
.app_roles_problem <- function(roles) {
  if (any(roles %in% c("", "unknown"))) return("Please choose a role for every file.")
  if (anyDuplicated(roles)) {
    dup <- roles[duplicated(roles)][1]
    return(sprintf(paste("Two files are marked as \"%s\". Each role should be a",
                         "single file. Please change one of them."),
                   .APP_ROLES[[dup]]$label))
  }
  NULL
}

# A split upload needs a valid name and roles without problems.
#' @noRd
.app_split_problem <- function(names, roles, id, raw_name = id) {
  .app_name_problem(id, raw_name) %||% .app_roles_problem(roles)
}

# A small DT::datatable for the collapsed data-table previews (5 rows per page,
# horizontal scroll). Cells longer than 60 characters are cut off in the display
# and show the full text on hover, so one long free-text column does not make
# the rows very tall. NULL is returned as NULL, so an absent table renders
# nothing.
#' @noRd
.simple_dt <- function(df) {
  if (is.null(df)) return(NULL)
  DT::datatable(df, rownames = FALSE,
                options = list(pageLength = 5, scrollX = TRUE,
                  columnDefs = list(list(targets = "_all", render = DT::JS(
                    "function(data, type, row, meta){",
                    "if(type==='display' && typeof data==='string' && data.length>60){",
                    "return '<span title=\"'+String(data).replace(/\"/g,'&quot;')+",
                    "'\">'+data.substr(0,60)+'...</span>';}",
                    "return data;}")))))
}

# The largest number of rows that are shown transposed (field names down the
# side, one value column per row). A single Metadata row is far easier to read
# this way, and a handful of near-identical rows (a few meta_ids) also read
# better as columns than as one very wide strip. Beyond this number the
# transposed view itself gets too wide, so callers fall back to the plain,
# truncated table.
.APP_KV_MAX_COLS <- 8L

# The metadata identifier column (META_ID / SURVEY_ID) name, or NA when neither
# is present. Used to label the transposed columns and to drive the meta_id
# picker.
#' @noRd
.app_metadata_id_col <- function(df) {
  if (is.null(df) || !ncol(df)) return(NA_character_)
  names(df)[toupper(names(df)) %in% c("META_ID", "SURVEY_ID")][1]
}

# A wide table shown transposed: field names down the left, one value column per
# original row. Returns NULL when there are zero rows or more than
# .APP_KV_MAX_COLS of them (callers fall back to .simple_dt). Long values are
# truncated in the display with the full text on hover, same as .simple_dt.
#' @noRd
.app_kv_dt <- function(df, max_cols = .APP_KV_MAX_COLS) {
  if (is.null(df)) return(NULL)
  n <- nrow(df)
  if (n < 1L || n > max_cols) return(NULL)
  cell <- function(x) { v <- as.character(x); if (length(v) && !is.na(v)) v else "" }
  vals <- lapply(seq_len(n), function(i)
    vapply(df[i, ], cell, character(1), USE.NAMES = FALSE))
  # Column headers: the META_ID / SURVEY_ID value when present, else a row
  # number, so multiple rows stay distinguishable.
  idcol <- .app_metadata_id_col(df)
  headers <- if (n == 1L) "Value"
             else if (!is.na(idcol)) paste0(idcol, " ", as.character(df[[idcol]]))
             else paste("Row", seq_len(n))
  kv <- data.frame(Field = names(df), stringsAsFactors = FALSE)
  for (i in seq_len(n)) kv[[headers[i]]] <- vals[[i]]
  DT::datatable(kv, rownames = FALSE,
                options = list(pageLength = 25, scrollX = n > 1L, dom = "tp",
                  columnDefs = list(list(targets = "_all", render = DT::JS(
                    "function(data, type, row, meta){",
                    "if(type==='display' && typeof data==='string' && data.length>60){",
                    "return '<span title=\"'+String(data).replace(/\"/g,'&quot;')+",
                    "'\">'+data.substr(0,60)+'...</span>';}",
                    "return data;}")))))
}

# A PNG file as a self-contained data: URI (so figures render without exposing a
# file path via addResourcePath). NA when the file is missing.
#' @noRd
.app_img_datauri <- function(path) {
  if (is.null(path) || is.na(path) || !file.exists(path)) return(NA_character_)
  paste0("data:image/png;base64,", base64enc::base64encode(path))
}

# The pipeline stages, in order, each with a user-facing label and a one-line
# description. The keys match the pipeline's "PHASE: <KEY>" progress markers.
# Each stage carries a present-tense label ("doing", shown while that step is the
# current/pending one) and a past-tense label ("done", shown once it completes),
# so a step reads "Loading" with the spinner and only becomes "Loaded" once the
# next step has started.
.APP_STAGES <- list(
  list(key = "LOAD",     short = "Load",     doing = "Loading",     done = "Loaded",     desc = "Reading your file"),
  list(key = "CLEAN",    short = "Clean",    doing = "Cleaning",    done = "Cleaned",    desc = "Standardising values and formats"),
  list(key = "VALIDATE", short = "Check",    doing = "Checking",    done = "Checked",    desc = "Running the checks"),
  list(key = "ASSEMBLE", short = "Assemble", doing = "Assembling",  done = "Assembled",  desc = "Building the submission structure"),
  list(key = "EXPORT",   short = "Export",   doing = "Exporting",   done = "Exported",   desc = "Packaging and encrypting your data"),
  list(key = "REPORT",   short = "Report",   doing = "Generating plots & report", done = "Plots & report generated", desc = "Rendering the figures, then the report")
)

# Bytes -> a short human size ("512 B", "16 KB", "4.2 MB").
#' @noRd
.app_fmt_bytes <- function(b) {
  b <- suppressWarnings(as.numeric(b))
  if (length(b) != 1L || is.na(b)) return("")
  if (b < 1024)      sprintf("%d B", round(b))
  else if (b < 1024^2) sprintf("%.0f KB", b / 1024)
  else               sprintf("%.1f MB", b / 1024^2)
}

# Assembles the downloadable error report (a plain-text character vector, one
# line per element). It holds only the environment, the shape of the input and
# the run log, never the submitted data. `error` and `log` must already have
# their paths stripped by the caller.
#' @noRd
.app_build_error_report <- function(reference, mebr_version, generated,
                                    env_info = NULL, input_info = NULL,
                                    sub_id = NULL, roles = NULL, mode = NULL,
                                    error = NULL, log = character(0),
                                    memory = NULL, timings = character(0),
                                    contact = .mdb_contact()) {
  section <- function(title, body) {
    if (!length(body)) body <- "(none)"
    c(paste0("== ", title, " =="), body, "")
  }
  file_lines <- if (!is.null(input_info) && nrow(input_info)) {
    vapply(seq_len(nrow(input_info)), function(i)
      sprintf("  %s (%s)", input_info$name[i], .app_fmt_bytes(input_info$size[i])),
      character(1))
  } else "(no files recorded)"
  split_lines <- function(x) if (length(x)) strsplit(paste(x, collapse = "\n"), "\n")[[1]] else character(0)
  c(
    "MDB submission check - error report",
    paste0("Reference: ", reference %||% "(none)"),
    paste0("Generated: ", generated),
    "",
    sprintf("Please email this file to the MDB team (%s) so we can look into the failure.",
            contact),
    "It contains no measurement data: only file names and sizes, your R setup,",
    "and the run log.",
    "",
    section("Versions", paste0("mebr: ", mebr_version)),
    section("R and system", split_lines(env_info %||% "(not captured)")),
    section("Submission", c(
      paste0("Submission name: ", sub_id %||% "(none)"),
      paste0("Mode: ", mode %||% "(none)"),
      if (length(roles)) paste0("Roles: ", paste(roles, collapse = ", ")),
      "Files:", file_lines)),
    section("Memory", memory %||% "(not measured)"),
    section("Timing", if (length(timings)) timings else "(not captured)"),
    section("What happened", split_lines(error %||% "(no error message)")),
    section("Run log", if (length(log)) log else "(empty)")
  )
}

# A mailto: link target with a pre-filled subject and body. Each field is
# percent-encoded on its own, as RFC 6068 asks: a space becomes %20 (a "+" would
# reach the mail as a literal plus sign), a line break %0D%0A, and an "&", "="
# or "?" in the text can no longer end the field early. `repeated = TRUE`
# because URLencode otherwise returns any text already holding a "%xx"
# sequence untouched.
#' @noRd
.app_mailto <- function(to, subject = NULL, body = NULL) {
  enc <- function(x) utils::URLencode(enc2utf8(x), reserved = TRUE, repeated = TRUE)
  fields <- c(
    if (length(subject) && nzchar(subject)) paste0("subject=", enc(subject)),
    if (length(body) && nzchar(body))
      paste0("body=", enc(gsub("\r?\n", "\r\n", body))))
  paste0("mailto:", to,
         if (length(fields)) paste0("?", paste(fields, collapse = "&")))
}

# The "email us about this error" link on the error banner. The mail arrives
# already carrying what we need to find the run (the reference, which is also in
# the container log, and the app version) and nothing from the submission.
#' @noRd
.app_error_mailto <- function(contact, reference = NULL,
                              version = as.character(utils::packageVersion("mebr"))) {
  has_ref <- length(reference) == 1L && !is.na(reference) && nzchar(reference)
  .app_mailto(contact,
    subject = paste0("MDB submission check error",
                     if (has_ref) paste0(" ", reference)),
    body = paste(c(
      paste0("Reference: ", if (has_ref) reference else "(none)"),
      paste0("App version: ", version),
      "",
      paste("Please attach the error report (the \"Download error report\"",
            "button on the page) and tell us anything else that might help."),
      ""), collapse = "\n"))
}

# Current resident memory (bytes) of the worker r_session's process, or NA when
# ps is unavailable / the process is gone. Cheap enough to sample each poll tick.
#' @noRd
.app_worker_rss <- function(rs) {
  if (is.null(rs) || !requireNamespace("ps", quietly = TRUE)) return(NA_real_)
  tryCatch(as.numeric(ps::ps_memory_info(ps::ps_handle(rs$get_pid()))[["rss"]]),
           error = function(e) NA_real_)
}

# Total physical RAM (bytes) on this machine, or NA when ps is unavailable.
#' @noRd
.app_total_ram <- function() {
  if (!requireNamespace("ps", quietly = TRUE)) return(NA_real_)
  tryCatch(as.numeric(ps::ps_system_memory()[["total"]]), error = function(e) NA_real_)
}

# Bytes -> "14.2 GB"; NA-in gives NA-out so callers can drop an unknown value.
#' @noRd
.app_fmt_gb <- function(bytes) {
  if (is.null(bytes) || length(bytes) != 1L || is.na(bytes)) return(NA_character_)
  sprintf("%.1f GB", as.numeric(bytes) / 1024^3)
}

# Watchdog verdict: a user-facing message when a run has exceeded its safety
# ceiling, or NULL while it is still within the limit. Kept pure so it is
# testable; the caller does the killing and surfaces the message + error report.
#' @noRd
.app_watchdog_message <- function(elapsed_secs, max_run_minutes) {
  if (is.null(max_run_minutes) || !is.finite(max_run_minutes)) return(NULL)
  if (is.na(elapsed_secs) || elapsed_secs <= max_run_minutes * 60) return(NULL)
  sprintf(paste(
    "The run was stopped after %d minutes without finishing (the app's safety",
    "limit). A very large submission can genuinely take this long. If yours is",
    "not that large, the run may have stalled. Please send us the error report",
    "below so we can look into it."), as.integer(max_run_minutes))
}

# The lead sentence of the error banner, for a run that ended without a result.
# `msg` is the raw (path-stripped) error and is never quoted here: it belongs in
# the "Show technical details" disclosure, where the banner puts it.
#
# Two kinds of failure, told apart because they ask different things of the
# submitter:
#   - The worker died (killed, out of memory, crashed), or the run ran out of
#     memory. That is the server's limit, not a fault in the file, and the lead
#     says so rather than sending them off to change a file that may be fine.
#     The message patterns stay as a fallback for a memory error raised inside a
#     worker that survived it.
#   - Anything else: the pipeline stopped on something in the file it could not
#     handle.
# `preflight` is the size estimate made before the run, when there was one.
#' @noRd
.app_error_lead <- function(msg, died = FALSE, preflight = NULL) {
  ours <- isTRUE(died) ||
    grepl("crash|was killed|out of memory|cannot allocate|memory|non-zero",
          paste(msg, collapse = "\n"), ignore.case = TRUE)
  if (!ours)
    return(paste("The file could not be checked. Please make sure it is a valid",
                 "submission and try again."))
  # When the submission was sized before the run, say what was expected. A crash
  # that follows a warning is explained; one that follows an "ok" estimate is
  # worth knowing about too, since it means the bound was wrong.
  pf <- preflight
  sized <- if (!is.null(pf) && !is.null(pf$est_peak_gib) &&
               !is.na(pf$est_peak_gib)) {
    sprintf(paste(" Before the run we estimated it would need up to about",
                  "%.0f GB%s."), pf$est_peak_gib,
            if (is.null(pf$budget_gib) || is.na(pf$budget_gib)) ""
            else sprintf(", against the %.0f GB this app has", pf$budget_gib))
  } else if (!is.null(pf) && identical(pf$decision, "beyond_measured")) {
    paste(" This submission was bigger than anything we have measured, so we",
          "could not work out beforehand how much memory it needed.")
  } else ""
  paste0("The run stopped before it finished. The part of our server that does ",
         "the work ran out of memory or stopped unexpectedly, so this is a limit ",
         "on our side, not a problem with your file.", sized)
}

# One line per run for the container log (the app's stderr), so a reference a
# user quotes can be looked up, and the memory a run really used can be set
# against what was estimated before it. Deliberately data-free: no file, sheet
# or submission name (a file name often carries a person's name) and no values,
# only what the app itself decided. key=value fields, so the log greps cleanly.
#
# `reference` is the upload's reference (run_reference.R), the same on every
# [mebr-peek], [mebr-check] and [mebr-run] line of the attempt, and `fingerprint`
# the 12 characters of the file's SHA-256 (fp=); "-" when there is none.
# `outcome` is the worst verdict (PASS / FAIL / REJECTED), NONE when the file
# held no dataset, or ERROR / STOPPED (the watchdog) / CANCELLED / ABANDONED (the
# page closed, a new file or Start over while it ran). `peak_bytes`
# is the worker's resident memory sampled on every poll, twice a second, so a
# spike shorter than that can be missed, and the worker's own child processes
# (pandoc, LaTeX) are not counted. `est_gib` is the estimate made before the
# check, when there was one. `checks_failed` is how many checks stopped with an
# error in this run and were skipped (one "[mebr-check]" line each, written just
# before this one; check_errors.R), NA for a run that ended without a result.
#' @noRd
.app_run_log_line <- function(mode, outcome, reference = NULL, fingerprint = NULL,
                              peak_bytes = NA_real_, est_gib = NA_real_,
                              secs = NA_real_,
                              checks_failed = NA_real_,
                              version = as.character(utils::packageVersion("mebr")),
                              time = Sys.time()) {
  one <- function(x) if (length(x) == 1L && !is.na(x)) as.numeric(x) else NA_real_
  gb  <- function(x) if (is.na(x)) "NA" else sprintf("%.1fGB", x)
  s <- one(secs)
  cf <- one(checks_failed)
  paste0("[mebr-run]",
         " time=", format(time, "%Y-%m-%dT%H:%M:%S%z"),
         " ref=", .mdb_log_ref_token(reference),
         " fp=", .mdb_log_fp_token(fingerprint),
         " run=", switch(mode %||% "", validate = "check", generate = "build",
                         "unknown"),
         " verdict=", outcome,
         " peak_mem=", gb(one(peak_bytes) / 1024^3),
         " est_mem=", gb(one(est_gib)),
         " secs=", if (is.na(s)) "NA" else as.character(round(s)),
         " checks_failed=", if (is.na(cf)) "NA" else as.character(round(cf)),
         " version=", version)
}

# Write that line to stderr, which is what the container log keeps, and to the
# log file when one is named (app_logfile.R). Never lets a logging failure reach
# the session.
#' @noRd
.app_log_run <- function(...) {
  line <- tryCatch(.app_run_log_line(...), error = function(e) NULL)
  if (!is.null(line)) .app_log_write(line)
  invisible(line)
}

# One "[mebr-plot]" line per check that drew the time series previews
# (ts_previews.R), or that skipped them because the file may not fit, beside the
# "[mebr-run]" line, in the same style and with the same reference (ref=) and
# file fingerprint (fp=). The plots are an extra, so their trouble has a line of
# its own and is never counted in checks_failed= of the "[mebr-run]" line.
# `stats` is the worker's, or for a skipped check the server's own (all counts
# 0, cache "skipped"): flagged and copied (how many plots are shown), reused (of
# those, kept from an earlier check), failed (plots that could not be drawn, NA
# when the whole step stopped), secs, cache ("hit", "miss", "partial", "none" or
# "skipped") and error (the first message, already scrubbed, or NA). secs= is
# the time the drawing took inside the check, which "[mebr-run]" secs= includes.
# No file, sensor or submission name and no value: only counts and the scrubbed
# message.
#' @noRd
.app_plot_log_line <- function(stats, reference = NULL, fingerprint = NULL,
                               version = as.character(utils::packageVersion("mebr")),
                               time = Sys.time()) {
  n <- function(x) if (length(x) == 1L && !is.na(x)) as.character(round(as.numeric(x))) else "NA"
  s <- suppressWarnings(as.numeric(stats$secs))
  err <- stats$error
  paste0("[mebr-plot]",
         " time=", format(time, "%Y-%m-%dT%H:%M:%S%z"),
         " ref=", .mdb_log_ref_token(reference),
         " fp=", .mdb_log_fp_token(fingerprint),
         " flagged=", n(stats$flagged),
         " copied=", n(stats$copied),
         " reused=", n(stats$reused),
         " failed=", n(stats$failed),
         " secs=", if (length(s) != 1L || is.na(s)) "NA" else format(round(s, 1), nsmall = 1),
         " cache=", .check_log_token(stats$cache, 20L),
         if (length(err) == 1L && !is.na(err) && nzchar(err))
           paste0(" error=", .scrub_check_message(err)),
         " version=", version)
}

# Write that line to the same places as the others. Never lets a logging failure
# reach the session; nothing is written when `stats` is NULL (the switch is off,
# or the file was too big to try; for the latter the server then passes its own
# stats with cache "skipped").
#' @noRd
.app_log_plots <- function(stats, ...) {
  if (is.null(stats)) return(invisible(NULL))
  line <- tryCatch(.app_plot_log_line(stats, ...), error = function(e) NULL)
  if (!is.null(line)) .app_log_write(line)
  invisible(line)
}

# One "[mebr-check]" line per check that stopped with an error in a run, to the
# same places, just before that run's "[mebr-run]" line (check_errors.R). The
# worker hands the errors back with its result; this is where they reach the
# container log, which outlives the worker's own per-session log. The lines hold
# the run's reference, the file's fingerprint, the check's name and the error's
# first line, scrubbed of anything that looks like an e-mail address, a long run
# of digits or a file path; see .scrub_check_message. They hold no dataset id: in
# the app that is the submission's name, often a person's. Never lets a logging
# failure reach the session.
#' @noRd
.app_log_check_errors <- function(errors, reference = NULL, fingerprint = NULL) {
  lines <- character(0)
  for (r in errors) {
    ln <- tryCatch(.check_error_log_line(r, reference = reference,
                                         fingerprint = fingerprint),
                   error = function(e) NULL)
    if (is.null(ln)) next
    .app_log_write(ln)
    lines <- c(lines, ln)
  }
  invisible(lines)
}

# The "peak memory" line for the error report, or NULL when nothing was measured.
#' @noRd
.app_memory_line <- function(peak_bytes, total_bytes = NA_real_) {
  peak <- .app_fmt_gb(peak_bytes)
  if (is.na(peak)) return(NULL)
  tot <- .app_fmt_gb(total_bytes)
  if (is.na(tot)) sprintf("Peak worker memory: %s", peak)
  else sprintf("Peak worker memory: %s of %s system RAM", peak, tot)
}

# The time each stage took, for the error report. `stage_starts` is a list named
# by stage number ("1" to "6"), giving the time in epoch seconds at which the
# stage was first entered. `run_ends` is a list named by mode ("validate" for
# the check, "generate" for the build), giving the time in epoch seconds at
# which that run ended. A stage ends when the next stage starts within the same
# run, or else when the run ends. Returns lines such as "  Load:    33s", or
# nothing when no times were captured.
#' @noRd
.app_stage_timings_lines <- function(stage_starts, run_ends) {
  if (is.null(stage_starts) || !length(stage_starts)) return(character(0))
  mode_of <- function(i) if (i <= 3L) "validate" else "generate"
  num <- function(x) if (is.null(x) || length(x) != 1L) NA_real_ else as.numeric(x)
  out <- character(0)
  for (i in seq_along(.APP_STAGES)) {
    st <- num(stage_starts[[as.character(i)]])
    if (is.na(st)) next
    nxt <- num(stage_starts[[as.character(i + 1L)]])
    end <- if (!is.na(nxt) && mode_of(i + 1L) == mode_of(i)) nxt
           else num((run_ends %||% list())[[mode_of(i)]])
    if (is.na(end) || end < st) next
    d <- .app_fmt_secs(end - st)
    if (!is.null(d)) out <- c(out, sprintf("  %-10s %s",
                                           paste0(.APP_STAGES[[i]]$short, ":"), d))
  }
  out
}

# Seconds -> a short human duration ("8s", "1m 48s"); NULL when unknown.
#' @noRd
.app_fmt_secs <- function(s) {
  if (is.null(s) || is.na(s)) return(NULL)
  s <- round(as.numeric(s))
  if (s < 60) sprintf("%ds", s) else sprintf("%dm %02ds", s %/% 60L, s %% 60L)
}

# Index (1-6) of the latest stage reached in the log, from the last
# "PHASE: <KEY>" marker; 0 if none yet.
#' @noRd
.app_stage_index <- function(log_lines) {
  if (!length(log_lines)) return(0L)
  m <- regmatches(log_lines, regexpr("PHASE: [A-Z]+", log_lines))
  m <- m[nzchar(m)]
  if (!length(m)) return(0L)
  keys <- vapply(.APP_STAGES, `[[`, character(1), "key")
  idx <- match(sub("PHASE: ", "", m[length(m)]), keys)
  if (is.na(idx)) 0L else idx
}

#' @noRd
# The coordinates of the Metadata rows as WGS84 longitude and latitude,
# reprojected from the declared EPSG when that is a projected CRS (values in
# metres, not degrees). Without this, a web map would plot the projected numbers
# as if they were degrees, far from the real location. (The canonical output
# keeps the submitter's CRS by design, and the PDF report reprojects the same
# way.) Returns a list with lat, lon, reprojected, epsg, n_out_of_range,
# swap_fixes_range and looks_like_degrees, or NULL when the coordinates are
# absent. The raw values are returned unchanged when the EPSG is missing or
# 4326, when the values already look like degrees, or when sf is unavailable or
# the transform fails.
#' @noRd
.app_wgs84_coords <- function(md) {
  if (is.null(md) || !all(c("LATITUDE", "LONGITUDE") %in% names(md))) return(NULL)
  lat  <- suppressWarnings(as.numeric(as.character(md$LATITUDE)))
  lon  <- suppressWarnings(as.numeric(as.character(md$LONGITUDE)))
  epsg <- if ("EPSG" %in% names(md))
    suppressWarnings(as.integer(as.character(md$EPSG))) else NA_integer_
  epsg1  <- epsg[which(!is.na(epsg))][1]
  reproj <- FALSE
  ok <- is.finite(lat) & is.finite(lon)
  # Reproject only when the values are as large as projected coordinates. If
  # they already look like degrees (latitude within 90, longitude within 180),
  # the declared projected EPSG is almost certainly wrong. This is the
  # GEO_CRS_MISMATCH "may already be WGS84" case. Reprojecting valid degrees
  # from a projected CRS would move them to nonsense. This mirrors the check,
  # which reprojects only when the values are consistent with the declared
  # projected CRS.
  looks_like_degrees <- any(ok) &&
    all(abs(lat[ok]) <= 90) && all(abs(lon[ok]) <= 180)
  if (!is.na(epsg1) && epsg1 > 0L && epsg1 != 4326L && !looks_like_degrees &&
      requireNamespace("sf", quietly = TRUE)) {
    if (any(ok)) {
      rp <- tryCatch({
        # Column convention: LATITUDE holds the northing (Y), LONGITUDE the
        # easting (X) - matches the validator, which reprojects the same way and
        # found these points inside the declared country.
        pts <- sf::st_transform(
          sf::st_as_sf(data.frame(x = lon[ok], y = lat[ok]),
                       coords = c("x", "y"), crs = epsg1), 4326L)
        sf::st_coordinates(pts)
      }, error = function(e) NULL)
      if (!is.null(rp)) { lon[ok] <- rp[, 1]; lat[ok] <- rp[, 2]; reproj <- TRUE }
    }
  }
  # Diagnostics for the swap comparison (the geo tab shows an "as submitted vs
  # swapped" comparison rather than silently plotting a bad point): how many
  # finite points are impossible as given (a latitude beyond +/-90 or longitude
  # beyond +/-180), and whether swapping latitude and longitude would bring every
  # finite point into range. Only meaningful for a non-reprojected set - a
  # reprojected set already has correct axes.
  in_range <- function(la, lo) abs(la) <= 90 & abs(lo) <= 180
  okf <- is.finite(lat) & is.finite(lon)
  n_oor <- sum(okf & !in_range(lat, lon))
  swap_fixes_range <- !reproj && n_oor > 0L && any(okf) &&
    all(in_range(lon[okf], lat[okf]))
  list(lat = lat, lon = lon, reprojected = reproj, epsg = epsg1,
       n_out_of_range = n_oor, swap_fixes_range = swap_fixes_range,
       looks_like_degrees = looks_like_degrees)
}

# The submitted coordinates reprojected from the declared (projected) EPSG to
# WGS84: what the sites look like if the declared metre-based system is taken at
# face value. When the values are already in the degree range (the CRS "may
# already be WGS84" case), this puts them in the wrong place (degrees read as
# metres), which is the contrast the two-map comparison for the CRS shows. NULL
# when there is no usable projected EPSG, when sf is unavailable, or when the
# transform fails.
#' @noRd
.app_crs_projected_coords <- function(md) {
  if (is.null(md) || !all(c("LATITUDE", "LONGITUDE") %in% names(md))) return(NULL)
  lat <- suppressWarnings(as.numeric(as.character(md$LATITUDE)))
  lon <- suppressWarnings(as.numeric(as.character(md$LONGITUDE)))
  epsg <- if ("EPSG" %in% names(md))
    suppressWarnings(as.integer(as.character(md$EPSG))) else NA_integer_
  epsg1 <- epsg[which(!is.na(epsg))][1]
  ok <- is.finite(lat) & is.finite(lon)
  if (is.na(epsg1) || epsg1 <= 0L || epsg1 == 4326L || !any(ok) ||
      !requireNamespace("sf", quietly = TRUE)) return(NULL)
  rp <- tryCatch({
    pts <- sf::st_transform(
      sf::st_as_sf(data.frame(x = lon[ok], y = lat[ok]),
                   coords = c("x", "y"), crs = epsg1), 4326L)
    sf::st_coordinates(pts)
  }, error = function(e) NULL)
  if (is.null(rp)) return(NULL)
  lon[ok] <- rp[, 1]; lat[ok] <- rp[, 2]
  list(lat = lat, lon = lon)
}

# The submitted coordinates with latitude and longitude swapped, in the same
# list format as .app_wgs84_coords, for the "with latitude and longitude
# swapped" map and table. The swap is applied to what .app_wgs84_coords returns,
# which is the submitted values unless that function reprojected them.
#' @noRd
.app_swapped_coords <- function(md) {
  wc <- .app_wgs84_coords(md)
  if (is.null(wc)) return(NULL)
  list(lat = wc$lon, lon = wc$lat, reprojected = FALSE, epsg = wc$epsg,
       n_out_of_range = NA_integer_, swap_fixes_range = FALSE)
}

# Like .simple_dt but with a per-column search box (filter = "top"), so the
# identifier cross-reference is a live lookup: type an RDI / logger / meta_id and
# the matching rows filter in.
#' @noRd
.app_searchable_dt <- function(df) {
  if (is.null(df)) return(NULL)
  DT::datatable(df, rownames = FALSE, filter = "top",
                options = list(pageLength = 8, scrollX = TRUE,
                  columnDefs = list(list(targets = "_all", render = DT::JS(
                    "function(data, type, row, meta){",
                    "if(type==='display' && typeof data==='string' && data.length>60){",
                    "return '<span title=\"'+String(data).replace(/\"/g,'&quot;')+",
                    "'\">'+data.substr(0,60)+'...</span>';}",
                    "return data;}")))))
}

# A cross-reference of the identity columns - META_ID, logger code, raw data
# identifier, sensor code, and measurement - one row per distinct combination, so
# a submitter can look up which RDI or logger belongs to which meta_id. NULL when
# the metadata lacks the identifier columns.
#' @noRd
.app_identifier_map <- function(csv_dir) {
  md <- .read_app_table(csv_dir, "metadata")
  if (is.null(md)) return(NULL)
  want <- c("META_ID", "LOGGER_CODE", "RAW_DATA_IDENTIFIER", "SENSOR_CODE",
            "MICROCLIMATE_MEASUREMENT")
  cols <- want[want %in% names(md)]
  if (!("RAW_DATA_IDENTIFIER" %in% cols) || length(cols) < 2L) return(NULL)
  out <- unique(md[, cols, drop = FALSE])
  if (nrow(out) == 0L) return(NULL)
  out
}

# Country names by their ISO 3166-1 code, alpha-2 and alpha-3, for the site
# tables: from Natural Earth through rnaturalearth, which the package already
# uses for the country check, so no new dependency. The medium scale, as the
# small one leaves out the small countries. Natural Earth marks a few countries
# "-99" in iso_a2 and iso_a3 (France, Norway, Kosovo, as .iso2_to_name_map meets
# them) and gives the code in iso_a2_eh and iso_a3_eh: those are used.
# NULL when the data cannot be loaded, and then tried again on the next call.
# Cached for the life of the R process, so all sessions share it.
#' @noRd
.app_country_names <- local({
  cache <- NULL
  function() {
    if (!is.null(cache)) return(cache)
    if (!requireNamespace("rnaturalearth", quietly = TRUE)) return(NULL)
    w <- tryCatch(rnaturalearth::ne_countries(scale = "medium", returnclass = "sf"),
                  error = function(e) NULL)
    if (is.null(w) || !all(c("name_long", "iso_a2", "iso_a3") %in% names(w)))
      return(NULL)
    pick <- function(a, b) {
      a <- as.character(a)
      b <- if (is.null(b)) rep(NA_character_, length(a)) else as.character(b)
      ifelse(is.na(a) | a == "-99", b, a)
    }
    nm <- as.character(w$name_long)
    keyed <- function(k) {
      ok <- !is.na(k) & nzchar(k) & k != "-99" & !is.na(nm) & nzchar(nm) & !duplicated(k)
      stats::setNames(nm[ok], k[ok])
    }
    cache <<- list(a2 = keyed(pick(w$iso_a2, w[["iso_a2_eh"]])),
                   a3 = keyed(pick(w$iso_a3, w[["iso_a3_eh"]])))
    cache
  }
})

# The label for a site's country in the site tables: the code as submitted, then
# the country name, for an alpha-2 code ("AR (Argentina)") and an alpha-3 code
# ("ARG (Argentina)") alike. A code with no known name, or a blank, stays as it
# is.
#' @noRd
.app_country_label <- function(cc) {
  cc <- as.character(cc)
  code <- toupper(trimws(cc))
  ok <- !is.na(cc) & nzchar(code)
  names_by_code <- .app_country_names()
  nm2 <- rep(NA_character_, length(cc))
  nm3 <- rep(NA_character_, length(cc))
  if (is.null(names_by_code)) {
    x <- iso2_to_name(code)
    nm2 <- ifelse(ok & nchar(code) == 2L & !is.na(x) & x != code, x, NA_character_)
  } else {
    nm2[ok & nchar(code) == 2L] <- unname(names_by_code$a2[code[ok & nchar(code) == 2L]])
    nm3[ok & nchar(code) == 3L] <- unname(names_by_code$a3[code[ok & nchar(code) == 3L]])
  }
  out <- cc
  two <- !is.na(nm2)
  three <- !is.na(nm3)
  out[two] <- sprintf("%s (%s)", trimws(cc[two]), nm2[two])
  out[three] <- sprintf("%s (%s)", trimws(cc[three]), nm3[three])
  out
}

# A compact per-site coordinate table for beneath the map: identifier, the
# submitted coordinates + EPSG, the WGS84 equivalent when the declared CRS is
# projected, and country. One row per distinct site so a submitter can eyeball a
# mis-placed logger. Takes the metadata frame (from the validated state pre-build
# or the canonical CSV post-build). NULL when coordinates are absent.
#' @noRd
.app_site_coords <- function(md, reproject = TRUE) {
  wc <- .app_wgs84_coords(md)
  if (is.null(wc)) return(NULL)
  id_col <- intersect(c("SITE_ID", "META_ID"), names(md))[1]
  out <- data.frame(check.names = FALSE, stringsAsFactors = FALSE,
                    .row = seq_len(nrow(md)))
  if (!is.na(id_col)) out[[id_col]] <- md[[id_col]]
  out$Latitude  <- suppressWarnings(as.numeric(as.character(md$LATITUDE)))
  out$Longitude <- suppressWarnings(as.numeric(as.character(md$LONGITUDE)))
  if ("EPSG" %in% names(md)) out$EPSG <- md$EPSG
  # Show the WGS84 equivalent when the declared CRS is projected and we converted
  # for display. (A lat/lon swap gets its own side-by-side comparison table.)
  # Suppressed (reproject = FALSE) for the "too large to reproject" case, where the
  # reprojection is the very thing that fails and would fill the column with blanks
  # or nonsense - there we show the coordinates exactly as submitted instead.
  if (isTRUE(reproject) && isTRUE(wc$reprojected)) {
    out[["Latitude (WGS84)"]]  <- round(wc$lat, 5)
    out[["Longitude (WGS84)"]] <- round(wc$lon, 5)
  }
  if ("COUNTRY_CODE" %in% names(md)) out$Country <- .app_country_label(md$COUNTRY_CODE)
  # The country the point falls in, for the sites the country check found outside
  # their declared country (.app_add_detected_country), blank for the rest. Not
  # beside coordinates shown as submitted and not placed on the map (reproject =
  # FALSE): the check did not read those.
  if ("DETECTED_COUNTRY" %in% names(md) && isTRUE(reproject) &&
      any(!is.na(md$DETECTED_COUNTRY)))
    out[["Point falls in"]] <- .app_detected_label(md$DETECTED_COUNTRY)
  out$.row <- NULL
  out <- unique(out)
  if (nrow(out) == 0L) return(NULL)
  out
}

# Adds a DETECTED_COUNTRY column to the site preview: the country the point
# falls in, for each Metadata row that the country match check found outside its
# declared country. `gr` is the dataset's validate_geo() result. Which rows
# count comes from the check's own verdict (outside_rows, which allows its 5 km
# margin and reads alpha-3 codes), not from a comparison made again here. So a
# coastal site the check passed is not called "at sea". The column is only added
# when the check read the Metadata sheet, because per_row_detected is keyed by
# that sheet's row numbers and the preview is made from its rows. Otherwise `md`
# is returned unchanged.
#' @noRd
.app_add_detected_country <- function(md, gr) {
  if (!is.data.frame(md) || !nrow(md) || !is.list(gr)) return(md)
  sh <- attr(gr, "data_sheet")
  if (length(sh) != 1L || !identical(toupper(gsub("[^A-Za-z0-9]+", "_", sh)), "METADATA"))
    return(md)
  cm  <- gr$country_match
  pr  <- if (is.list(cm)) cm$per_row_detected else NULL
  out <- if (is.list(cm)) suppressWarnings(as.integer(cm$outside_rows)) else integer(0)
  out <- out[!is.na(out) & out >= 1L & out <= nrow(md)]
  if (!length(pr) || !length(out)) return(md)
  r    <- suppressWarnings(as.integer(names(pr)))
  keep <- !is.na(r) & r %in% out
  det  <- rep(NA_character_, nrow(md))
  det[r[keep]] <- as.character(unname(pr))[keep]
  md$DETECTED_COUNTRY <- det
  md
}

# "Chile (CL)", or "No country (at sea, or between the outlines)" for a point in
# no country's outline; a row the check did not read stays empty.
#' @noRd
.app_detected_label <- function(x) {
  x <- as.character(x)
  out <- .app_country_label(x)
  out[!is.na(x) & x == "(no polygon match)"] <- "No country (at sea, or between the outlines)"
  out[is.na(x)] <- ""
  out
}

# Side-by-side coordinate table for the swap comparison: the submitted latitude /
# longitude next to the same values with latitude and longitude swapped, so a
# submitter can see exactly what the suggested swap changes. NULL when
# coordinates are absent.
#' @noRd
.app_swap_table <- function(md) {
  if (is.null(md) || !all(c("LATITUDE", "LONGITUDE") %in% names(md))) return(NULL)
  lat <- suppressWarnings(as.numeric(as.character(md$LATITUDE)))
  lon <- suppressWarnings(as.numeric(as.character(md$LONGITUDE)))
  id_col <- intersect(c("SITE_ID", "META_ID"), names(md))[1]
  out <- data.frame(check.names = FALSE, stringsAsFactors = FALSE,
                    .row = seq_len(nrow(md)))
  if (!is.na(id_col)) out[[id_col]] <- md[[id_col]]
  out[["Latitude (as submitted)"]]  <- lat
  out[["Longitude (as submitted)"]] <- lon
  out[["Latitude (swapped)"]]  <- lon
  out[["Longitude (swapped)"]] <- lat
  if ("COUNTRY_CODE" %in% names(md)) out$Country <- .app_country_label(md$COUNTRY_CODE)
  out$.row <- NULL
  out <- unique(out)
  if (nrow(out) == 0L) return(NULL)
  out
}

# Which choice about the coordinates the banner should offer for the build,
# given the flags and the metadata. The result drives both the UI
# (.banner_action) and the build decision (apply_swap in launch_run). So the
# submitter's choice decides which coordinates are exported and which flags and
# verdict apply.
#
#   * "swap_impossible" (Case A): a latitude is impossible as submitted and only the swap brings it into range. The only buildable outcome is the swapped coordinates, so only that build is offered. The geo tab also has a contact option.
#   * "swap_optional" (Case B): the sites line up with the declared country only when swapped, but the submitted coordinates are in range and can be built. The submitter chooses: build swapped, or build as submitted.
#   * "decimal_restore": the declared CRS is projected and the values are too large to reproject. The decimal restoration can repair that (.app_decimal_restore_preview).
#   * "crs_wgs84": the declared CRS is projected but the values are already in degrees, so the build can use WGS84 (EPSG 4326).
#   * "mismatch_only": a country or CRS mismatch with no swap on offer. Building changes nothing about the coordinates, so only build as submitted is offered.
#   * "none": no Major geolocation flag; the banner uses its plain build button.
#' @noRd
.app_geo_build_case <- function(fl, md) {
  wc <- .app_wgs84_coords(md)
  # A projected declaration whose values are too large to reproject (a lost
  # decimal separator, e.g., a northing of 530000000 for 5300000). Its flag is
  # CRITICAL, so it blocks a batch run, which cannot ask the submitter. In the
  # app it can be resolved: the Locations tab shows two maps, as submitted and
  # restored, and a button to use the restored coordinates.
  #
  # So this is checked before the major-geo gate, which counts only Major flags
  # and would hide that offer. The preview runs only with a GEO_CRS_MISMATCH and
  # coordinates that do not look like degrees, because it loads the country
  # outline and reprojects with sf.
  if (.app_flag_has(fl, "GEO_CRS_MISMATCH") && !is.null(wc) &&
      !isTRUE(wc$looks_like_degrees) &&
      !is.null(.app_decimal_restore_preview(md)))
    return("decimal_restore")
  if (!.app_has_major_geo_flags(fl)) return("none")
  has_swap <- .app_flag_has(fl, "GEO_LATLON_SWAP")
  impossible <- !is.null(wc) && isTRUE(wc$n_out_of_range > 0) &&
    isTRUE(wc$swap_fixes_range)
  if (has_swap && impossible) return("swap_impossible")
  if (has_swap)               return("swap_optional")
  # CRS declared as a projected system, but the values are already in degree
  # range: a confident, reversible fix - offer to build as WGS84 (EPSG 4326).
  # A GEO_CRS_MISMATCH with degree-range values can only be this case (the other,
  # too-large-for-degrees, has non-degree values), so looks_like_degrees is a
  # sufficient discriminator without re-asking PROJ in the app.
  if (.app_flag_has(fl, "GEO_CRS_MISMATCH") && !is.null(wc) &&
      isTRUE(wc$looks_like_degrees) && !is.na(wc$epsg) && wc$epsg != 4326L)
    return("crs_wgs84")
  "mismatch_only"
}

# A preview of restoring a dropped decimal separator in projected coordinates,
# site by site (e.g., a northing of 530000000 for 5300000). The app shows it on
# the confirmation map and uses it to decide whether to offer the restoration.
#
# The declared EPSG is trusted, so nothing guesses whether the values are metres
# or degrees (.restore_projected_decimals). Each easting and northing is divided
# by 1, 10, 100 and so on, and kept when it falls inside the declared country's
# range in metres. A site is restored only if both have one such result.
#
# It returns the restored coordinates in WGS84 and a summary. It returns NULL
# when the case does not apply or when fewer than min_frac (half) of all sites
# land inside the country outline: the app then offers no restoration and the
# mismatch stays a flag.
#' @noRd
.app_decimal_restore_preview <- function(md, buffer_m = 5000, min_frac = 0.5) {
  if (is.null(md) || !all(c("LATITUDE", "LONGITUDE") %in% names(md))) return(NULL)
  if (!requireNamespace("sf", quietly = TRUE)) return(NULL)
  north <- suppressWarnings(as.numeric(as.character(md$LATITUDE)))   # Y
  east  <- suppressWarnings(as.numeric(as.character(md$LONGITUDE)))  # X
  epsg <- if ("EPSG" %in% names(md))
    suppressWarnings(as.integer(as.character(md$EPSG))[1]) else NA_integer_
  cc <- if ("COUNTRY_CODE" %in% names(md))
    toupper(trimws(as.character(md$COUNTRY_CODE)))[1] else NA_character_
  if (!any(is.finite(north) & is.finite(east)) || is.na(epsg) || epsg <= 0L ||
      is.na(cc) || nchar(cc) != 2L) return(NULL)
  is_longlat <- isTRUE(tryCatch(sf::st_is_longlat(sf::st_crs(epsg)),
                                error = function(e) NA))
  if (!isFALSE(is_longlat)) return(NULL)                 # projected CRS only
  poly <- tryCatch(get_country_sf_buffered(cc, buffer_m), error = function(e) NULL)
  if (is.null(poly)) return(NULL)
  rec <- .restore_projected_decimals(east, north, epsg, poly)
  if (!any(rec$resolved)) return(NULL)
  ok <- rec$resolved
  pts <- sf::st_as_sf(data.frame(lon = rec$lon[ok], lat = rec$lat[ok]),
                      coords = c("lon", "lat"), crs = 4326)
  inside <- suppressMessages(sf::st_within(pts, poly, sparse = FALSE))
  n_in <- sum(rowSums(inside) > 0)          # restored points inside the country
  frac_in <- n_in / length(east)
  if (frac_in < min_frac) return(NULL)   # does not cleanly resolve -> not offered
  # A concrete before -> after example from the first restored site (the northing,
  # in the Latitude column), so the submitter sees exactly what the fix does.
  ex_i <- which(rec$resolved)[1]
  list(lat = rec$lat[ok], lon = rec$lon[ok],
       n_restored = sum(rec$resolved), n_unresolved = sum(!rec$resolved),
       n_in = n_in, n_total = length(east), frac_in = frac_in,
       country = cc, country_name = iso2_to_name(cc), epsg = epsg,
       ex_from = north[ex_i], ex_to = rec$north[ex_i])
}

#' @noRd
.app_leaflet_map <- function(md, swap = FALSE, raw = FALSE, coords = NULL) {
  # Builds an interactive leaflet map of the submission's sites, with a popup
  # per site, or NULL when there are no usable coordinates. `coords` is an
  # explicit list(lat, lon) to plot, used for the CRS "as metres"
  # interpretation. `raw = TRUE` plots the submitted values exactly as given,
  # with no reprojection or normalisation, so an "as submitted" map shows what
  # those coordinates actually produce. `swap = TRUE` plots the swapped
  # coordinates (.app_swapped_coords).
  wc <- if (!is.null(coords)) coords
  else if (isTRUE(raw))
    list(lat = suppressWarnings(as.numeric(as.character(md$LATITUDE))),
         lon = suppressWarnings(as.numeric(as.character(md$LONGITUDE))))
  else if (isTRUE(swap)) .app_swapped_coords(md) else .app_wgs84_coords(md)
  if (is.null(wc)) return(NULL)
  lat <- wc$lat; lon <- wc$lon
  ok  <- is.finite(lat) & is.finite(lon)
  if (!any(ok)) return(NULL)
  lat <- lat[ok]; lon <- lon[ok]
  popup <- if ("SITE_ID" %in% names(md)) {
    paste0("Site: ", md$SITE_ID[ok], "<br>", round(lat, 4), ", ", round(lon, 4))
  } else {
    paste0(round(lat, 4), ", ", round(lon, 4))
  }
  m <- leaflet::addTiles(leaflet::leaflet())
  leaflet::addCircleMarkers(m, lng = lon, lat = lat, popup = popup,
                            radius = 6, color = "#0471DB",
                            fillOpacity = 0.7, stroke = FALSE)
}

# Takes the coordinate and identity columns out of a normalised-data list for
# one dataset, with the column names upper-cased to the form the app helpers
# expect. The worker uses it for both the cleaned coordinates (norm$data) and
# the submitted ones (norm_orig). NULL when there is no Metadata sheet.
#' @noRd
.extract_meta_coords <- function(nd, id) {
  if (is.null(nd) || !length(nd)) return(NULL)
  sheets <- if (!is.na(id) && id %in% names(nd)) nd[[id]] else nd[[1]]
  if (is.null(sheets) || !length(sheets)) return(NULL)
  cano <- toupper(gsub("[^A-Za-z0-9]+", "_", names(sheets)))
  mnm  <- which(cano == "METADATA")[1]
  if (is.na(mnm)) return(NULL)
  md <- sheets[[mnm]]
  nm <- toupper(gsub("[^A-Za-z0-9]+", "_", trimws(names(md))))
  names(md) <- gsub("^_+|_+$", "", nm)
  keep <- intersect(c("META_ID", "SITE_ID", "LOGGER_CODE", "RAW_DATA_IDENTIFIER",
    "SENSOR_CODE", "MICROCLIMATE_MEASUREMENT", "LATITUDE", "LONGITUDE", "EPSG",
    "COUNTRY_CODE"), names(md))
  if (length(keep)) md[, keep, drop = FALSE] else NULL
}

# Side-by-side table for a coordinate repair: the submitted latitude/longitude
# next to what the pipeline read them as, so the submitter sees exactly what
# changed. One row per distinct site. NULL when coordinates are absent.
#' @noRd
.app_change_table <- function(md_submitted, md_cleaned) {
  if (is.null(md_submitted) || is.null(md_cleaned)) return(NULL)
  if (!all(c("LATITUDE", "LONGITUDE") %in% names(md_submitted))) return(NULL)
  n <- min(nrow(md_submitted), nrow(md_cleaned))
  if (n == 0L) return(NULL)
  num <- function(x) suppressWarnings(as.numeric(as.character(x)))
  out <- data.frame(check.names = FALSE, stringsAsFactors = FALSE, .row = seq_len(n))
  id_col <- intersect(c("SITE_ID", "META_ID"), names(md_cleaned))[1]
  if (!is.na(id_col)) out[[id_col]] <- md_cleaned[[id_col]][seq_len(n)]
  lat_sub <- num(md_submitted$LATITUDE)[seq_len(n)]
  lon_sub <- num(md_submitted$LONGITUDE)[seq_len(n)]
  lat_prc <- round(num(md_cleaned$LATITUDE)[seq_len(n)], 5)
  lon_prc <- round(num(md_cleaned$LONGITUDE)[seq_len(n)], 5)
  # Tag only the column that actually changed as [adjusted]: a longitude wrap
  # leaves latitude untouched, so tagging both would mislead. Compare on the
  # 5-dp rounded values so display precision alone never reads as a change.
  changed  <- function(a, b) any(abs(round(a, 5) - b) > 5e-6, na.rm = TRUE)
  lat_lab  <- if (changed(lat_sub, lat_prc)) "Latitude [adjusted]"  else "Latitude (as processed)"
  lon_lab  <- if (changed(lon_sub, lon_prc)) "Longitude [adjusted]" else "Longitude (as processed)"
  out[["Latitude (as submitted)"]]  <- lat_sub
  out[["Longitude (as submitted)"]] <- lon_sub
  out[[lat_lab]] <- lat_prc
  out[[lon_lab]] <- lon_prc
  # What else the file says about where the site is, so the choice can be made
  # here rather than in the file. As submitted, like the coordinates beside
  # them; the other coordinate tables show the same.
  for (col in c("EPSG", "COUNTRY_CODE")) {
    src <- if (col %in% names(md_submitted)) md_submitted else md_cleaned
    if (col %in% names(src))
      out[[if (col == "COUNTRY_CODE") "Country" else col]] <-
        if (col == "COUNTRY_CODE") .app_country_label(src[[col]][seq_len(n)])
        else src[[col]][seq_len(n)]
  }
  out$.row <- NULL
  out <- unique(out)
  if (nrow(out) == 0L) return(NULL)
  out
}

# Read one canonical CSV (`<id>-<suffix>.csv`) from a run's data/csv folder,
# optionally capped to the first n rows (the timeseries table can be huge).
# NULL when the folder or file is absent.
#' @noRd
.read_app_table <- function(csv_dir, suffix, n = Inf) {
  if (is.null(csv_dir) || is.na(csv_dir) || !dir.exists(csv_dir)) return(NULL)
  f <- list.files(csv_dir, paste0("-", suffix, "[.]csv$"), full.names = TRUE)
  if (!length(f)) return(NULL)
  utils::read.csv(f[[1]], nrows = if (is.finite(n)) n else -1L,
                  check.names = FALSE, stringsAsFactors = FALSE)
}
