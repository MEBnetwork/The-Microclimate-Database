# =============================================================================
# ingest.R
#
# Load phase: read raw files, strip template instruction rows, then unify into a
# nested `norm$data[[id]][[sheet]]` structure.
#
# Three concerns co-located:
#
#   SECTION 1 - LOADERS. Auto-detect file format (xlsx / ods / parquet /
#               csv-tsv-txt) and read into memory. Clean ghost cells +
#               phantom columns on the way in.
#   SECTION 2 - NORMALISE STRUCTURE. Group loader output by identifier;
#               detect collisions when two files resolve to the same id;
#               provide interactive tools to review and resolve them.
#   SECTION 3 - STRIP INSTRUCTION ROWS. Detect and drop template help text in row 1 (plus sparse-prose commentary rows and the template's own example rows).
#
# Entry points:
#   load_files(paths, ...)            - batch loader
#   load_files_parallel(paths, ...)   - same, non-CSV files read in parallel
#   normalise_structure(raw, paths)   - produces the `norm` S3 object
#   strip_instruction_rows(norm)      - returns the data without those rows;
#                                       attribute "stripped" lists them
# =============================================================================


# =============================================================================
# SECTION 1 - LOADERS
# =============================================================================

# =============================================================================
# DEPENDENCIES
# =============================================================================
# Loader deps (readxl, readODS, arrow, data.table, tools, dplyr) are declared
# in DESCRIPTION Imports.


# =============================================================================
# CONSTANTS
# =============================================================================

#' Standard NA strings used by the xlsx and text loaders (readxl, fread);
#' read_ods and the parquet readers do not use them. Kept in one place so
#' changes propagate to readxl, fread, and any future readers.
#' @noRd
# NB: the bare token "NA" is deliberately NOT in this reader-level list. "NA" is
# the ISO 3166-1 alpha-2 country code for Namibia, and readxl / fread apply
# na.strings COLUMN-BLIND, so treating "NA" as missing here would silently
# destroy a Namibian COUNTRY_CODE at read time (before any validator, lost from
# geo + export + title). "NA" is instead handled downstream by
# normalise_na_sentinels_batch() (clean_text.R), which is column-AWARE: it
# converts "NA" to real NA everywhere EXCEPT COUNTRY_CODE, where "NA" is kept as
# Namibia.
# The remaining tokens never collide with a real country code, so they stay:
# "N/A", lowercase "na" (ISO codes are uppercase), "" (blank), "-".
.na_strings <- c("N/A", "na", "", "-")


# =============================================================================
# SHARED HELPERS
# =============================================================================

#' Extract the data list from either a normalised_data object or a raw
#' nested list.  Used by all batch functions to accept both input types.
#'
#' @param norm  A \code{normalised_data} object or a raw named list.
#' @return A named list of datasets.
#' @noRd
extract_data_list <- function(norm) {
  if (inherits(norm, "normalised_data")) norm$data else norm
}


# =============================================================================
# UTILITIES
# =============================================================================

# ---- ghost cell cleanup -----------------------------------------------------
#' Remove phantom rows, columns, and unnamed ghost columns that spreadsheet
#' editors (Excel, LibreOffice) leave behind in the used range.
#'
#' @param df  A data.frame.
#' @return    A cleaned data.frame, or NULL if nothing remains.
#' @noRd
clean_ghosts <- function(df) {
  if (is.null(df) || nrow(df) == 0) return(NULL)

  # Identify unnamed phantom columns (e.g. "...5", "X__2")
  ghost_named <- grepl("^\\.{3}\\d+$|^X__\\d+$", names(df))

  # The all-NA columns are found one column at a time with vapply, so no `nrow x
  # ncol` logical matrix is built. The `colSums(!is.na(df))` form allocated ~384
  # MB on the largest timeseries sheets (8M rows). Each column needs only one
  # logical vector of length nrow.
  all_na_cols <- vapply(df, function(x) all(is.na(x)), logical(1))

  # Non-empty ghost-named columns indicate the submitter has data in an
  # unnamed column - keep them but warn so downstream validation can flag it.
  nonempty_ghosts <- ghost_named & !all_na_cols
  if (any(nonempty_ghosts)) {
    message("  [ghosts] Unnamed column(s) contain data: ",
            paste(names(df)[nonempty_ghosts], collapse = ", "),
            " - keeping (needs header fix in source)")
  }

  # Drop only fully-NA columns. Ghost-named columns are dropped only via the
  # all-NA path, never on the strength of their name.
  df <- df[, !all_na_cols, drop = FALSE]

  # Rows that are NA in every column are found the same way, without an
  # `is.na(df)` matrix: `Reduce` combines the per-column `is.na()` vectors into
  # a single logical vector of length nrow(df).
  if (ncol(df) > 0) {
    all_na_rows <- Reduce(`&`, lapply(df, is.na))
    df <- df[!all_na_rows, , drop = FALSE]
  }

  if (ncol(df) == 0 || nrow(df) == 0) return(NULL)
  df
}


# ---- delimiter & decimal sniffing -------------------------------------------
#' Read the first n lines of a text file and guess the column separator and
#' decimal mark.
#'
#' Strategy:
#'   1. Count how often each candidate separator (tab, semicolon, comma, pipe)
#'      occurs on each non-empty line after the first (the header).
#'   2. A good separator appears the same number of times on every line.
#'   3. Among consistent candidates pick the one with the highest count. If
#'      none is consistent, pick the one with the most occurrences in total.
#'   4. The decimal mark is a period if the separator is a comma. Otherwise
#'      it is a comma if some line holds a number written like 12,5, and a
#'      period if none does.
#'   With fewer than 2 non-empty lines, it falls back to tab and period.
#'
#' @param path  Path to the text file.
#' @param n     Number of lines to sample (default 50).
#' @return A named list: list(sep = ..., dec = ...)
#' @noRd
sniff_delim <- function(path, n = 50) {
  
  lines <- readLines(path, n = n, warn = FALSE, encoding = "UTF-8")
  lines <- lines[nzchar(trimws(lines))]
  if (length(lines) < 2) {
    message("  [sniff] Very few lines -- falling back to tab / period.")
    return(list(sep = "\t", dec = "."))
  }
  
  body <- if (length(lines) > 1) lines[-1] else lines
  
  candidates <- c("\t", ";", ",", "|")
  names(candidates) <- c("tab", "semicolon", "comma", "pipe")
  
  score <- vapply(candidates, function(d) {
    counts <- vapply(body, function(l) {
      m <- gregexpr(d, l, fixed = TRUE)[[1]]
      sum(m > 0)  # -1 means no match; count only real positions
    }, integer(1))
    if (all(counts >= 1) && length(unique(counts)) == 1) counts[1] else 0L
  }, integer(1))
  
  if (all(score == 0)) {
    freq <- vapply(candidates, function(d) {
      sum(vapply(body, function(l) {
        m <- gregexpr(d, l, fixed = TRUE)[[1]]
        sum(m > 0)
      }, integer(1)))
    }, integer(1))
    best <- names(which.max(freq))
    sep  <- candidates[best]
    message("  [sniff] No perfectly consistent delimiter; best guess: ", best)
  } else {
    best <- names(which.max(score))
    sep  <- candidates[best]
    message("  [sniff] Detected delimiter: ", best)
  }
  
  if (sep == ",") {
    dec <- "."
  } else {
    europe_pattern <- "\\b\\d+,\\d+\\b"
    has_decimal_comma <- any(grepl(europe_pattern, body))
    dec <- if (has_decimal_comma) "," else "."
  }
  message("  [sniff] Decimal mark: '", dec, "'")
  list(sep = sep, dec = dec)
}


# ---- CSV name parser --------------------------------------------------------
#' Parse a CSV filename into its group identifier and sheet type.
#' Assumes pattern: {Type}_{Identifier}.csv
#'
#' @param path  File path.
#' @return A named list: list(group = ..., sheet = ...)
#' @noRd
parse_csv_name <- function(path) {
  base  <- tools::file_path_sans_ext(basename(path))
  parts <- sub("^([^_]+)_(.+)$", "\\1\n\\2", base)
  parts <- strsplit(parts, "\n")[[1]]
  
  if (length(parts) == 2) {
    list(sheet = parts[1], group = parts[2])
  } else {
    list(sheet = base, group = base)
  }
}


# =============================================================================
# LOADERS
# =============================================================================

# How many data rows readxl looks at to decide the type of a column: here, every
# row. readxl's default is 1,000, and a column whose first 1,000 cells are blank
# is then read as logical, which loses every value below them. This setting
# prevents a time series whose value column starts with 1,000 blank cells (e.g.,
# a logger switched on before the sensor was) from being read as having no
# values at all, and a file that otherwise passes from being rejected.
#
# Reading every row also keeps a text cell far down a numeric column instead of
# making it NA. On large workbooks it cost no measurable time or memory.
# readxl caps guess_max at 21,474,836 rows and warns on every read when it is
# given more (such as Inf), so the value here is that cap, as it covers every
# row without the warning.
.XLSX_GUESS_MAX <- 21474836L

# ---- read all sheets from a spreadsheet ------------------------------------
#' Read every sheet from an Excel or ODS file, clean each one, and return a
#' named list of data.frames. Empty sheets are left out, and their names are
#' kept in the attribute "empty_sheets". If every sheet is empty, it returns
#' NULL, with no attribute.
#'
#' @param path    File path.
#' @param format  Either "xlsx" or "ods".
#' @param ...     Extra arguments forwarded to the reader.
#' @param guess_max  xlsx only: how many data rows readxl looks at to decide the type
#'   of a column (`.XLSX_GUESS_MAX`: all of them).
#' @return A named list of data.frames (one per non-empty sheet).
#' @noRd
read_all_sheets <- function(path, format = c("xlsx", "ods"), ...,
                            guess_max = .XLSX_GUESS_MAX) {

  format <- match.arg(format)

  if (format == "xlsx") {
    sheets <- readxl::excel_sheets(path)
    out <- lapply(sheets, function(s) {
      df <- readxl::read_excel(path, sheet = s, na = .na_strings,
                               guess_max = guess_max, ...)
      clean_ghosts(df)
    })
  } else {
    sheets <- readODS::list_ods_sheets(path)
    out <- lapply(sheets, function(s) {
      df <- readODS::read_ods(path, sheet = s, ...)
      clean_ghosts(df)
    })
  }
  
  names(out) <- sheets
  # The sheets dropped as empty, by name, so the check can say where they went
  # (phase_load, .empty_sheets_dropped). Kept as an attribute.
  empty <- trimws(sheets[vapply(out, is.null, logical(1))])
  out <- Filter(Negate(is.null), out)
  attr(out, "empty_sheets") <- empty

  if (length(out) == 0) {
    message("  [sheets] All sheets empty in: ", basename(path))
    return(NULL)
  }
  
  message("  [sheets] Loaded ", length(out), " non-empty sheet(s): ",
          paste(names(out), collapse = ", "))
  out
}


# ---- single-file loader -----------------------------------------------------
# ---- UTF-8 sanitisation (run-safety) ----------------------------------------
# A single invalid UTF-8 byte in a dataset (typically a Latin-1 degree sign or
# accented character that was not decoded) can stop the whole batch. Without
# this, the normalise step after loading calls trimws(), whose internal sub(...,
# perl = TRUE) fails with "input string N is invalid UTF-8". That step runs over
# all datasets at once, outside the isolation that protects each dataset from
# the errors of the others. So every loaded character column is converted to
# valid UTF-8 as soon as it is loaded, and no later string operation can fail on
# it. A validUTF8() scan keeps the path for clean data cheap (no iconv): only
# the invalid elements are re-decoded from Latin-1, which always gives valid
# UTF-8.
.sanitize_utf8 <- function(x) {
  if (!is.character(x) || !length(x)) return(x)
  bad <- !validUTF8(x)
  bad[is.na(x)] <- FALSE
  if (any(bad)) x[bad] <- iconv(x[bad], "latin1", "UTF-8")
  x
}

#' Coerce every character column (and the column names) of a loaded sheet-list
#' or single data.frame to valid UTF-8. NULL / non-data inputs pass through.
#' @noRd
.sanitize_loaded <- function(x) {
  if (is.null(x)) return(x)
  .san_df <- function(d) {
    if (!is.data.frame(d) || !nrow(d)) return(d)
    for (j in seq_along(d)) if (is.character(d[[j]])) d[[j]] <- .sanitize_utf8(d[[j]])
    names(d) <- .sanitize_utf8(names(d))
    d
  }
  if (is.data.frame(x)) return(.san_df(x))
  if (is.list(x)) { for (k in seq_along(x)) x[[k]] <- .san_df(x[[k]]); return(x) }
  x
}

#' Load one file, dispatching on extension.
#'
#' For .xlsx, .ods and a .parquet with a SheetName column this returns a named
#' list of data.frames (one per sheet). For any other .parquet and for text
#' files it returns a single data.frame.
#'
#' @param path  File path.
#' @param ...   Extra arguments forwarded to the underlying reader.
#' @return A data.frame, named list of data.frames, or NULL for a missing file,
#'   an unsupported extension or nothing left after cleaning. A read error is
#'   not caught here.
#' @noRd
# ---- parquet readers ---------------------------------------------------------
#
# A stacked parquet file is one flat table that holds every sheet, with a
# SheetName column saying which sheet a row belongs to. Its columns are the
# union of the columns of all sheets, so on a timeseries row the ~54 metadata
# columns are all NULL. Measured on real files: 60 columns, of which 7 hold
# values on the timeseries sheet, and 107 columns on the largest.
#
# That union is what makes the legacy reader expensive. It builds every column
# for every row in R and only then discards the columns that are entirely NA, so
# a file with 40.9M rows and 107 columns builds about 32 GB of NA vectors just
# to throw them away. Two such files cannot be validated on any machine we could
# rent. Profiling put about 75% of the peak memory in this one step.
#
# .load_parquet_projected() asks Arrow which columns of a sheet hold any value
# before collecting, and reads only those. Parquet is columnar, so the columns
# it does not read cost nothing. The legacy reader is kept next to it instead of
# being rewritten, because the two must give a provably identical result. With
# MEBR_PARQUET_PROJECTED=false the original code runs unchanged, so the legacy
# reader is the reference implementation, not dead code.
#
# Measured on the two largest files (41.9M x 70 and 40.9M x 107 columns):
#
#                              legacy        projected
#   load, R heap            29.0 / 39.9 GB   4.5 / 4.4 GB
#   load, wall               126s / 253s      68s / 83s
#   whole pipeline, peak    OOM at 80 GiB      23.3 GiB
#
# The legacy reader cannot run either file end to end on any machine we have.
# That is what made the change of default necessary rather than merely
# worthwhile.

#' Is the column-projected parquet reader switched on?
#'
#' It is on by default since 0.9.48. `options(mebr.parquet_projected = FALSE)`,
#' or `MEBR_PARQUET_PROJECTED=false` in the environment, switches to
#' [.load_parquet_legacy()] instead, which restores the original behaviour
#' exactly.
#'
#' The default was changed because the legacy reader cannot process the largest
#' files at all: it builds every column of the union schema for every row, which
#' on a file with 40.9M rows and 107 columns is about 33 GB of R vectors before
#' any work happens. It loads that file only with more than 48 GiB, and it is
#' OOM-killed running the whole pipeline at 80 GiB. The projected reader
#' completes the same file in 23.3 GiB.
#'
#' Before the change, equivalence was checked from both ends. The loader output
#' was identical at full size on both 41M-row files (every column compared on
#' type, class, length, NA and NaN counts, string encoding, attributes and an
#' order-sensitive content hash). The whole pipeline gave identical verdicts,
#' flags and canonical data on the complete 107-column schema at 8M rows.
#' @noRd
.parquet_projected_enabled <- function() {
  opt <- getOption("mebr.parquet_projected", NULL)
  if (!is.null(opt)) return(isTRUE(opt))

  # Falsy values must be recognised explicitly. While the reader was opt-in, any
  # value that was not truthy fell through to FALSE and the legacy reader ran.
  # Now that the reader is the default, the same fall-through would ignore
  # MEBR_PARQUET_PROJECTED=false and silently run the projected reader, so the
  # legacy reader could no longer be selected this way.
  env <- tolower(trimws(Sys.getenv("MEBR_PARQUET_PROJECTED", "")))
  if (env %in% c("0", "false", "no", "off")) return(FALSE)
  if (env %in% c("1", "true", "yes", "on"))  return(TRUE)

  # An unset or unrecognised value gives the default (the projected reader). A
  # typo deliberately does not switch the reader off, because that would
  # silently select the legacy reader, which cannot load the largest files.
  TRUE
}

#' A plain data frame for a table read from parquet. A parquet written from R's
#' data.table carries that class in its metadata, and Arrow puts it back on read.
#' The pipeline indexes a loaded sheet as a data frame (df[cols], df[, cols, drop
#' = FALSE], df[rows, ]), which on a data.table is a join or another meaning, and
#' a check that indexed one stopped with an error (the copied-series check).
#' setDF() takes the class off in place, with no copy of the table, which matters
#' at 40M rows. A data frame or a tibble is returned as it is.
#' @noRd
.plain_frame <- function(x) {
  if (inherits(x, "data.table")) data.table::setDF(x)
  x
}

#' Read a parquet submission by materialising the whole table (original path).
#' @noRd
.load_parquet_legacy <- function(path, ...) {
  tbl <- arrow::read_parquet(path, as_data_frame = FALSE)  # Arrow table, not R df

  if ("SheetName" %in% names(tbl)) {
    sheet_names <- as.character(dplyr::pull(dplyr::distinct(tbl, SheetName), SheetName, as_vector = TRUE))

    out <- lapply(sheet_names, function(sn) {
      s <- tbl |>
        dplyr::filter(SheetName == sn) |>
        dplyr::select(-SheetName) |>
        dplyr::collect() |>
        .plain_frame()
      # Drop columns that are entirely NA within this sheet
      all_na <- colSums(!is.na(s)) == 0
      s <- s[, !all_na, drop = FALSE]
      clean_ghosts(s)
    })
    names(out) <- trimws(sheet_names)
    out <- Filter(Negate(is.null), out)

  } else {
    .plain_frame(dplyr::collect(tbl, ...))
  }
}

#' Columns that hold at least one non-null value for one sheet.
#'
#' Arrow does the sheet filter and the count itself, so no column is read into R
#' to answer the question.
#'
#' The answer only decides which columns are read, not which are kept:
#' `clean_ghosts()` still decides which columns to drop, on the data collected
#' in R. This is safe even where Arrow's notion of null and R's `is.na()` differ
#' (NaN is the case that matters), because Arrow can only keep more columns than
#' R would, never fewer.
#'
#' If Arrow cannot do the count, all columns are returned. That is as slow as
#' the legacy reader, but the result is still correct.
#' @noRd
.parquet_live_cols <- function(ds, sn) {
  all_cols <- names(ds)
  tryCatch({
    counts <- ds |>
      dplyr::filter(SheetName == sn) |>
      dplyr::summarise(dplyr::across(dplyr::everything(), ~ sum(!is.na(.x)))) |>
      dplyr::collect()
    live <- names(counts)[!is.na(as.numeric(counts[1, ])) & as.numeric(counts[1, ]) > 0]
    # Keep schema order; an empty result means the sheet is entirely NA.
    intersect(all_cols, live)
  }, error = function(e) {
    message("  [parquet] null-count pushdown unavailable (", conditionMessage(e),
            "); reading all columns for sheet '", sn, "'.")
    all_cols
  })
}

#' Read a parquet submission, collecting only the columns a sheet actually uses.
#'
#' Produces the same named list of data.frames as [.load_parquet_legacy()]:
#' same sheets, same order, same columns in schema order, same types.
#' @noRd
.load_parquet_projected <- function(path, ...) {
  # The rows must come back in file order, but Arrow does not guarantee that:
  # open_dataset() scans fragments in parallel, so rows can come back
  # interleaved. The same rows come back, but the pipeline depends on the
  # submitted row order in the duplicate collapse, the timeseries conflict
  # resolution and the review workbook, and the legacy reader returns file
  # order. So the scan runs single-threaded, which restores the exact file
  # order. This prevents rows from being reordered, as happened in the first
  # version of this function with 2 million rows of a test file, whose verdicts
  # and flags stayed identical.
  #
  # Two settings are needed. options(arrow.use_threads) only governs the
  # conversion in collect(). The scan itself runs on Arrow's CPU thread pool,
  # which that option does not touch. With only the option set, the row order
  # was wrong in some runs and right in others, even for the same file.
  #
  # The I/O thread pool is deliberately left alone. Pinning it to 1 as well
  # deadlocks the async dataset scanner: a run on a 1.6 MB file hung for over 25
  # minutes with no output. The CPU pool governs the order, and the I/O pool
  # only feeds it.
  old_opt <- options(arrow.use_threads = FALSE)
  old_cpu <- arrow::cpu_count()
  arrow::set_cpu_count(1L)
  on.exit({
    options(old_opt)
    arrow::set_cpu_count(old_cpu)
  }, add = TRUE)

  ds <- arrow::open_dataset(path)

  if (!("SheetName" %in% names(ds))) {
    return(.plain_frame(dplyr::collect(ds, ...)))
  }

  # The sheet names are read from the SheetName column in file order and reduced
  # with unique(), not with dplyr::distinct() on the Arrow dataset. distinct()
  # on a dataset is a hash aggregate: it returns the names in an arbitrary order
  # that varies between runs. unique() on the collected column keeps the order
  # of first appearance, which is the order the legacy reader gives. This
  # prevents the sheets from being listed in a different order than with the
  # legacy reader, and from two runs on the same file disagreeing.
  #
  # Collecting that one low-cardinality column costs ~330 MB on the largest
  # file, which is small next to the tens of GB this reader avoids, and it is
  # released immediately.
  sheet_names <- unique(as.character(
    dplyr::pull(dplyr::collect(dplyr::select(ds, SheetName)), SheetName)))

  out <- lapply(sheet_names, function(sn) {
    live <- .parquet_live_cols(ds, sn)
    if (!length(live)) return(NULL)   # sheet is entirely NA; legacy also drops it

    s <- ds |>
      dplyr::filter(SheetName == sn) |>
      dplyr::select(dplyr::all_of(live)) |>
      dplyr::collect() |>
      .plain_frame()

    # SheetName is always among the live columns, because it is filled on every
    # row of the sheet, but it is not part of the sheet. This matches
    # select(-SheetName) in the legacy reader.
    keep <- setdiff(names(s), "SheetName")
    s <- s[, keep, drop = FALSE]

    # The all-NA decision is left to clean_ghosts(), which applies the identical
    # test the legacy path applied, memory-safely and per column.
    clean_ghosts(s)
  })
  names(out) <- trimws(sheet_names)
  Filter(Negate(is.null), out)
}


load_one <- function(path, ...) {

  if (!file.exists(path)) {
    warning("File not found: ", path)
    return(NULL)
  }
  
  ext <- tolower(tools::file_ext(path))
  message("Loading [", ext, "] ", basename(path))
  
  loaded <- switch(ext,

         xlsx = {
           read_all_sheets(path, format = "xlsx", ...)
         },
         
         ods = {
           read_all_sheets(path, format = "ods", ...)
         },
         
         parquet = {
           # The two readers give the same result, checked at full size on both
           # 41M-row files. See .load_parquet_legacy() and
           # .load_parquet_projected(). The projected reader is the default
           # since 0.9.48. The legacy reader is kept unchanged as the reference,
           # and MEBR_PARQUET_PROJECTED=false selects it.
           if (.parquet_projected_enabled()) {
             .load_parquet_projected(path, ...)
           } else {
             .load_parquet_legacy(path, ...)
           }
         },
         
         txt = , csv = , tsv = {
           params <- sniff_delim(path)
           # encoding = "unknown" leaves the text as it is in the file, with no
           # declared encoding. The accented characters of a Latin-1 file are
           # re-decoded afterwards by .sanitize_loaded(), which makes all loaded
           # text valid UTF-8. The structural data (coordinates, measurements,
           # dates) is ASCII and is not affected either way.
           df <- data.table::fread(
             path,
             sep        = params$sep,
             dec        = params$dec,
             header     = TRUE,
             na.strings = .na_strings,
             encoding   = "unknown",
             data.table = FALSE,
             ...
           )
           clean_ghosts(df)
         },
         
         {
           warning("Unsupported extension '.", ext, "' for file: ", path)
           NULL
         }
  )
  .sanitize_loaded(loaded)
}


# ---- CSV group loader -------------------------------------------------------
#' Load a group of related files as a named list of data.frames, mimicking the
#' multi-sheet structure from xlsx/ods files. The members are the CSVs of one
#' {Type}_{Identifier} group, plus any spreadsheet named for a role
#' (`.joins_by_name()`): a spreadsheet with one sheet becomes the sheet `Type`,
#' as a CSV does; one with several keeps its own sheet names.
#'
#' @param paths  Character vector of paths belonging to the same group.
#' @param ...    Extra args forwarded to the reader (fread, or read_excel /
#'               read_ods as load_one forwards them).
#' @return A named list of data.frames, keyed by sheet type.
#' @noRd
load_csv_group <- function(paths, ...) {

  out <- list()
  # The file each sheet came from, so a sheet given twice can be named by its
  # file (normalise_structure, sheet_copies.R). Kept as an attribute.
  files <- character(0)
  empty <- character(0)   # sheets dropped as empty, as read_all_sheets keeps them

  for (p in paths) {
    info   <- parse_csv_name(p)
    ext    <- tolower(tools::file_ext(p))

    if (ext %in% c("xlsx", "ods")) {
      sheets <- read_all_sheets(p, format = ext, ...)
      empty <- c(empty, if (is.null(sheets)) info$sheet else attr(sheets, "empty_sheets"))
      if (length(sheets) == 1L) {
        out[[info$sheet]] <- sheets[[1L]]
        files[[info$sheet]] <- basename(p)
      } else {
        for (s in names(sheets)) {
          nm <- if (s %in% names(out)) paste(info$sheet, s, sep = " - ") else s
          out[[nm]] <- sheets[[s]]
          files[[nm]] <- basename(p)
        }
      }
      next
    }

    params <- sniff_delim(p)

    df <- data.table::fread(
      p,
      sep        = params$sep,
      dec        = params$dec,
      header     = TRUE,
      na.strings = .na_strings,
      encoding   = "unknown",
      data.table = FALSE,
      ...
    )
    df <- clean_ghosts(df)
    if (!is.null(df)) {
      out[[info$sheet]] <- df
      files[[info$sheet]] <- basename(p)
    } else empty <- c(empty, info$sheet)
  }

  if (length(out) == 0) return(NULL)

  message("  [csv group] Loaded ", length(out), " file(s): ",
          paste(names(out), collapse = ", "))
  out <- .sanitize_loaded(out)
  attr(out, "files") <- files[names(out)]
  attr(out, "empty_sheets") <- unique(trimws(empty))
  out
}


# ---- role-named files -------------------------------------------------------
# The sheet names a single-table file can be named for, as {ROLE}_{Identifier}
# (e.g., PEOPLE_site1.csv). They are the template's sheet names. The app writes
# the same tokens when it saves the files of a split upload, i.e., sheets
# uploaded as separate files. .APP_ROLES in app_backend.R lists them there, and
# test-split-upload.R checks that the two lists agree.
.ROLE_FILE_TOKENS <- c("METADATA", "TIMESERIES", "PEOPLE", "VEGETATION DATA",
                       "VEGETATION METADATA", "SPECIES DETAILS")

#' Decides which paths are files that join the group of their Identifier by
#' name, instead of being a dataset of their own. A file named
#' {Type}_{Identifier} (split at the first underscore) can join. It returns one
#' logical value per path.
#' - Every CSV, TXT or TSV file joins, whatever its Type.
#' - An .xlsx or .ods file joins only when its Type is one of the template's
#'   sheet names (.ROLE_FILE_TOKENS, e.g., TIMESERIES) and another file in
#'   `paths` can end up under its Identifier, so there is a group to join.
#' - Any other file is FALSE here. A spreadsheet that does not join is its own
#'   dataset, named after the file ("Alps_2023.xlsx" stays one dataset). A
#'   parquet is FALSE too: normalise_structure() groups a single-table parquet
#'   later.
#'
#' Joining prevents a split upload whose timeseries is an .xlsx
#' (TIMESERIES_<id>.xlsx beside <id>.xlsx) from becoming two rejected datasets.
#' The other file is required because the app saves an uploaded workbook under
#' the submission's name (<id>.xlsx), which can start with a sheet name. For a
#' submission named "People_Alps", the workbook People_Alps.xlsx reads as Type
#' People and Identifier Alps. Without that condition, it would form a dataset
#' "Alps" apart from TIMESERIES_People_Alps.csv, and both would be rejected. A
#' lone "Metadata_Alps.xlsx" would be renamed "Alps".
#'
#' To find a group to join, each other file counts under every name it can end
#' up under:
#' - a CSV, TXT or TSV file counts under its Identifier;
#' - a spreadsheet not named for a sheet counts under its file name;
#' - a parquet counts under both, because which applies is known only once it is
#'   read: a single-table parquet is grouped by its Identifier, a parquet with a
#'   SheetName column is a dataset under its whole file name;
#' - a spreadsheet named for a sheet counts under both, because whether it joins
#'   is what this function is deciding.
#'
#' E.g., "Demo_Site.parquet" (with a SheetName column) is the dataset Demo_Site,
#' but its own Identifier is Site. People_Demo_Site.xlsx has the Identifier
#' Demo_Site. If the parquet counted only under Site, that xlsx would find no
#' group to join and would become a dataset of its own (two rejected datasets).
#' Likewise, TIMESERIES_People_Alps.xlsx joins People_Alps.xlsx only because
#' that one also counts under its file name.
#' @noRd
.joins_by_name <- function(paths) {
  if (!length(paths)) return(logical(0))
  ext  <- tolower(tools::file_ext(paths))
  base <- tools::file_path_sans_ext(basename(paths))
  info <- lapply(paths, parse_csv_name)
  type <- vapply(info, function(x) x$sheet, character(1))
  grp  <- vapply(info, function(x) x$group, character(1))
  flat <- ext %in% c("csv", "txt", "tsv")
  cand <- ext %in% c("xlsx", "ods") & type != grp & toupper(type) %in% .ROLE_FILE_TOKENS
  # The identifiers each file can be loaded under (see above).
  ids <- lapply(seq_along(paths), function(j)
    if (flat[j]) grp[j]
    else if (cand[j] || ext[j] == "parquet") unique(c(grp[j], base[j]))
    else base[j])
  partner <- vapply(seq_along(paths), function(i)
    cand[i] && grp[i] %in% unlist(ids[-i]), logical(1))
  flat | partner
}


# ---- path grouper -----------------------------------------------------------
#' Separate the paths grouped by identifier (CSVs, and spreadsheets named for a
#' role: `.joins_by_name()`) from the other files, each its own dataset.
#'
#' @param paths  Character vector of all file paths.
#' @return A list with $csv_groups (named list of path vectors) and $other.
#' @noRd
group_paths <- function(paths) {

  is_csv <- .joins_by_name(paths)

  csv_paths   <- paths[is_csv]
  other_paths <- paths[!is_csv]
  
  csv_groups <- list()
  for (p in csv_paths) {
    info  <- parse_csv_name(p)
    csv_groups[[info$group]] <- c(csv_groups[[info$group]], p)
  }
  
  list(csv_groups = csv_groups, other = other_paths)
}


# ---- batch loader ------------------------------------------------------------
#' Load a mixed list of files.  CSVs (and spreadsheets named for a role,
#' .joins_by_name()) are grouped by their shared {Type}_{Identifier} naming
#' convention; spreadsheets read all sheets; parquet files are loaded as-is.
#'
#' @param paths  Character vector of file paths.
#' @param ...    Extra args forwarded to the underlying readers.
#' @return A named list.  Each entry is either a data.frame (a single-table
#'   parquet) or a named list of data.frames (xlsx/ods sheets, a parquet with a
#'   SheetName column, csv groups).
#' @noRd
load_files <- function(paths, ...) {
  
  grouped <- group_paths(paths)
  out     <- list()
  
  # Non-CSV files. Each file is loaded under its own tryCatch: a single
  # corrupt / locked / unreadable spreadsheet returns NULL and is skipped
  # rather than aborting load_files() and taking the whole batch down with it
  # (this loop is the earliest point a bad submission is touched).
  for (p in grouped$other) {
    result <- tryCatch(
      load_one(p, ...),
      error = function(e) {
        # The file's name stands in for the dataset, which is not known yet.
        .note_check_error("load_file", tools::file_path_sans_ext(basename(p)), e)
        warning(sprintf("Failed to load '%s': %s (file skipped)",
                        basename(p), conditionMessage(e)))
        NULL
      }
    )
    if (!is.null(result)) {
      key <- basename(p)
      if (key %in% names(out)) {
        warning("Basename collision: '", key,
                "' already loaded - overwriting with '", p, "'")
      }
      out[[key]] <- result
    }
  }
  
  # CSV groups
  for (gname in names(grouped$csv_groups)) {
    message("Loading [csv group] ", gname)
    result <- tryCatch(
      load_csv_group(grouped$csv_groups[[gname]], ...),
      error = function(e) {
        .note_check_error("load_csv_group", gname, e)
        warning(sprintf("Failed to load csv group '%s': %s (group skipped)",
                        gname, conditionMessage(e)))
        NULL
      }
    )
    if (!is.null(result)) out[[gname]] <- result
  }
  
  out
}


# ---- batch loader (parallel) ------------------------------------------------
#' Load non-CSV files in parallel via future.apply, then load CSV groups
#' sequentially (grouping logic doesn't parallelise cleanly).
#'
#' @param paths    Character vector of file paths.
#' @param workers  Number of workers (default: availableCores() - 1).
#' @param ...      Extra args forwarded to each reader.
#' @return A named list (same structure as load_files).
#' @noRd
load_files_parallel <- function(paths, workers = NULL, ...) {
  
  if (!requireNamespace("future.apply", quietly = TRUE) ||
      !requireNamespace("future", quietly = TRUE)) {
    stop("Install 'future' and 'future.apply' for parallel loading.")
  }
  
  if (is.null(workers)) workers <- max(1L, future::availableCores() - 1L)
  
  grouped <- group_paths(paths)
  out     <- list()
  
  # Parallel: non-CSV files
  if (length(grouped$other) > 0) {
    oplan <- future::plan(future::multisession, workers = workers)
    on.exit(future::plan(oplan), add = TRUE)
    
    par_results <- future.apply::future_lapply(grouped$other, load_one, ...,
                                               future.seed = NULL)
    par_names <- basename(grouped$other)
    dup_names <- par_names[duplicated(par_names)]
    if (length(dup_names) > 0) {
      warning("Basename collision(s) in parallel load: ",
              paste(unique(dup_names), collapse = ", "),
              " - later files overwrite earlier ones")
    }
    names(par_results) <- par_names
    par_results <- Filter(Negate(is.null), par_results)
    out <- c(out, par_results)
  }
  
  # Sequential: CSV groups
  for (gname in names(grouped$csv_groups)) {
    message("Loading [csv group] ", gname)
    result <- load_csv_group(grouped$csv_groups[[gname]], ...)
    if (!is.null(result)) out[[gname]] <- result
  }
  
  out
}


# =============================================================================
# SECTION 2 - NORMALISE STRUCTURE
# =============================================================================

# Post-processing step after load_files() / load_files_parallel().
#
# Ensures every element in all_data is a named list of data.frames (the
# "virtual multi-sheet" convention), regardless of source file type:
#
#   all_data[["identifier"]][["sheet_or_type"]] -> data.frame
#
# Three cases:
#   1. Spreadsheets (.xlsx, .ods) and parquet files with a SheetName column - already a named list of sheets. Kept as-is.
#   2. Parquet files of one table - bare data.frame. One named {Type}_{Identifier} is grouped by Identifier as list(Type = df); any other is wrapped as list(Data = df).
#   3. CSVs / TSVs / TXT with {Type}_{Identifier}.ext naming - grouped by Identifier into list(Type1 = df1, Type2 = df2, ...), already by load_files(). A file that doesn't match the pattern becomes list(<file name> = df).
#
# When two files resolve to the same identifier (e.g. name.xlsx + name.parquet),
# the collision is analysed and reported. Use resolve_collisions() to decide
# which version to keep.
# =============================================================================


# ---- Fuzzy data.frame comparison ---------------------------------------------
#' Compare two data.frames to determine whether they contain the same data.
#'
#' Handles common cross-format differences: column type mismatches (e.g.
#' integer vs double), minor floating-point discrepancies, and factor vs
#' character columns.
#'
#' @param df_a, df_b   Data frames to compare.
#' @param tol           Numeric tolerance for floating-point comparison
#'                      (default 1e-9).
#' @return One of:
#'   "identical"  - same columns and values (within tolerance)
#'   "different"  - different data
#' @noRd
compare_df <- function(df_a, df_b, tol = 1e-9) {
  
  # Quick exits: dimensions and column names
  if (!identical(dim(df_a), dim(df_b)))              return("different")
  
  cols_a <- sort(names(df_a))
  cols_b <- sort(names(df_b))
  if (!identical(cols_a, cols_b))                     return("different")
  
  # Compare column by column (in the same order)
  for (col in cols_a) {
    a <- df_a[[col]]
    b <- df_b[[col]]
    
    # Coerce factors to character for comparison
    if (is.factor(a)) a <- as.character(a)
    if (is.factor(b)) b <- as.character(b)
    
    # Both numeric? -> use tolerance
    if (is.numeric(a) && is.numeric(b)) {
      if (!identical(is.na(a), is.na(b))) return("different")
      ok <- !is.na(a)
      if (any(abs(a[ok] - b[ok]) > tol))  return("different")
    } else {
      if (!identical(is.na(a), is.na(b))) return("different")
      ok <- !is.na(a)
      if (!all(as.character(a[ok]) == as.character(b[ok]))) return("different")
    }
  }
  
  "identical"
}


# ---- Collision analysis (per sheet) -----------------------------------------
#' Analyse the relationship between one spreadsheet sheet and a colliding flat
#' file (e.g. a parquet that resolves to the same identifier).
#'
#' Produces a diagnostic report covering:
#'   - Column overlap between this sheet and the flat file
#'   - Key alignment: do the ID values in the sheet exist in the flat file?
#'   - Whether the flat file looks like a denormalised (wide) join of this sheet
#'   - File modification timestamps (when paths are supplied)
#'
#' @param sheet_df      A single data.frame (one sheet from the spreadsheet).
#' @param sheet_name    Name of the sheet.
#' @param new_df        The colliding data.frame (e.g. from parquet).
#' @param new_filename  Original filename of the colliding file.
#' @param sheet_path    Optional path to the spreadsheet file (for timestamp).
#' @param new_path      Optional path to the flat file (for timestamp).
#' @return A list with diagnostic info.
#' @noRd
analyse_collision <- function(sheet_df, sheet_name, new_df, new_filename,
                              sheet_path = NULL, new_path = NULL,
                              content_match = TRUE, max_unique = 50000L,
                              n_sample_diff = 5L) {
  
  sheet_cols <- names(sheet_df)
  new_cols   <- names(new_df)
  new_rows   <- nrow(new_df)
  
  # Column overlap
  shared_cols   <- intersect(sheet_cols, new_cols)
  only_in_sheet <- setdiff(sheet_cols, new_cols)
  only_in_new   <- setdiff(new_cols, sheet_cols)
  
  # Coverage: fraction of this sheet's columns present in the flat file
  coverage <- length(shared_cols) / max(length(sheet_cols), 1)
  
  # Denormalised pattern: the flat file covers all or almost all of the sheet's
  # columns, is wider than the sheet and has at least as many rows.
  is_superset   <- length(only_in_sheet) <= 2
  is_wider      <- length(new_cols) > length(sheet_cols)
  is_longer     <- new_rows >= nrow(sheet_df)
  likely_denorm <- is_superset && is_wider && is_longer && coverage > 0.8
  
  # Relationship description
  relationship <- if (length(shared_cols) == 0) {
    "no column overlap - sheet likely contains unique information not in flat file"
  } else if (likely_denorm) {
    "likely denormalised join (flat file = wide version of sheet)"
  } else {
    sprintf(
      "partial overlap (%d shared, %d only in sheet, %d only in flat file)",
      length(shared_cols), length(only_in_sheet), length(only_in_new)
    )
  }
  
  # Key candidates: ID-pattern columns in the shared set; fall back to first 3
  id_pattern  <- "(?i)(^id$|_id$)"
  likely_keys <- shared_cols[grepl(id_pattern, shared_cols, perl = TRUE)]
  if (length(likely_keys) == 0) {
    likely_keys <- shared_cols[seq_len(min(3, length(shared_cols)))]
  }
  
  # Key alignment: what fraction of this sheet's key values appear in flat file?
  key_alignment <- lapply(likely_keys, function(k) {
    sheet_vals <- unique(na.omit(sheet_df[[k]]))
    new_vals   <- unique(na.omit(new_df[[k]]))
    found      <- sum(sheet_vals %in% new_vals)
    list(
      key      = k,
      n_sheet  = length(sheet_vals),
      n_found  = found,
      coverage = if (length(sheet_vals) > 0)
        round(found / length(sheet_vals), 3) else NA_real_
    )
  })
  
  # Content match: per shared column, compare unique values.
  # Answers: does the sheet have data not present in the new file?
  content_diffs <- NULL
  if (content_match && length(shared_cols) > 0) {
    content_diffs <- lapply(shared_cols, function(col) {
      s_vals <- unique(sheet_df[[col]])
      n_vals <- unique(new_df[[col]])
      
      # Skip columns with too many unique values (performance guard)
      if (length(n_vals) > max_unique || length(s_vals) > max_unique) {
        return(list(
          column         = col,
          skipped        = TRUE,
          reason         = sprintf("too many unique values (sheet: %d, new: %d)",
                                   length(s_vals), length(n_vals)),
          n_unique_sheet = length(s_vals),
          n_unique_new   = length(n_vals)
        ))
      }
      
      # Coerce to character for cross-type comparison (numeric 1 vs character "1")
      s_char <- as.character(s_vals[!is.na(s_vals)])
      n_char <- as.character(n_vals[!is.na(n_vals)])
      
      only_in_s <- setdiff(s_char, n_char)
      only_in_n <- setdiff(n_char, s_char)
      
      # NA comparison: does one side have NAs the other doesn't?
      s_has_na <- any(is.na(s_vals))
      n_has_na <- any(is.na(n_vals))
      
      sample_only_sheet <- head(only_in_s, n_sample_diff)
      sample_only_new   <- head(only_in_n, n_sample_diff)
      
      list(
        column           = col,
        skipped          = FALSE,
        n_unique_sheet   = length(s_char),
        n_unique_new     = length(n_char),
        n_only_in_sheet  = length(only_in_s),
        n_only_in_new    = length(only_in_n),
        pct_sheet_covered = if (length(s_char) > 0)
          round(1 - length(only_in_s) / length(s_char), 3) else NA_real_,
        sample_only_sheet = sample_only_sheet,
        sample_only_new   = sample_only_new,
        na_mismatch       = s_has_na != n_has_na
      )
    })
    names(content_diffs) <- shared_cols
  }
  
  # File timestamps (NA when paths not supplied)
  get_mtime <- function(path) {
    if (!is.null(path) && !is.na(path) && file.exists(path))
      format(file.info(path)$mtime, "%Y-%m-%d %H:%M")
    else NA_character_
  }
  
  # Content verdict: quick programmatic summary for batch use
  content_verdict <- NA_character_
  if (!is.null(content_diffs)) {
    checked <- Filter(function(x) !x$skipped, content_diffs)
    if (length(checked) == 0) {
      content_verdict <- "skipped"
    } else {
      any_sheet_only <- any(vapply(checked, function(x) x$n_only_in_sheet > 0, logical(1)))
      any_new_only   <- any(vapply(checked, function(x) x$n_only_in_new > 0, logical(1)))
      if (!any_sheet_only && !any_new_only) {
        content_verdict <- "identical"
      } else if (any_sheet_only && !any_new_only) {
        content_verdict <- "sheet_has_extra"
      } else if (!any_sheet_only && any_new_only) {
        content_verdict <- "new_has_extra"
      } else {
        content_verdict <- "both_have_extra"
      }
    }
  }
  
  list(
    sheet_name      = sheet_name,
    new_file        = new_filename,
    relationship    = relationship,
    denormalised    = likely_denorm,
    sheet_rows      = nrow(sheet_df),
    sheet_cols      = length(sheet_cols),
    new_rows        = new_rows,
    new_cols        = length(new_cols),
    shared_cols     = shared_cols,
    only_in_sheet   = only_in_sheet,
    only_in_new     = only_in_new,
    likely_keys     = likely_keys,
    key_alignment   = key_alignment,
    column_coverage = round(coverage, 3),
    content_diffs   = content_diffs,
    content_verdict = content_verdict,
    sheet_mtime     = get_mtime(sheet_path),
    new_mtime       = get_mtime(new_path)
  )
}


# ---- Defensive extension stripping -------------------------------------------
#' Strip known data-file extensions iteratively.
#'
#' Handles double-extensions like "Name.xlsx.xlsx" that tools::file_path_sans_ext
#' only partially resolves.  Stops as soon as the remaining extension is not a
#' recognised data format.
#'
#' @param x  Character vector of filenames (with or without directory part).
#' @return Character vector with all known extensions removed.
#' @noRd
strip_ext <- function(x) {
  known <- c("xlsx", "xls", "ods", "parquet", "csv", "tsv", "txt")
  vapply(x, function(f) {
    repeat {
      ext <- tolower(tools::file_ext(f))
      if (!nzchar(ext) || !ext %in% known) break
      f <- tools::file_path_sans_ext(f)
    }
    f
  }, character(1), USE.NAMES = FALSE)
}


#' Is a colliding nested sheet safe to auto-append as a new timeseries sheet?
#'
#' A timeseries file can arrive under the same identifier as a metadata workbook
#' (e.g., `TIMESERIES_<id>.csv` beside `<id>.xlsx`). The two then land as
#' separate nested entries and trip the nested-collision check. A parquet sheet
#' already merges cleanly via the flat-grouping path; this lets a CSV sheet do
#' the same, but only after confirming that the sheet really is timeseries data,
#' so that a genuine conflict is still parked for review.
#'
#' The test uses the detectors from assemble_bexis. A sheet passes if it has a
#' Raw_data_identifier column and a time column (`is_timeseries_sheet()`), or a
#' time column and a Sensor- or Logger-style identifier column that the
#' assembler can later match to the Metadata sheet. Separately,
#' normalise_structure() excludes a sheet that shares half or more of its
#' columns with an existing sheet, or that looks like a wide join of one, so
#' that it stays a collision.
#' @keywords internal
#' @noRd
.is_appendable_timeseries <- function(df) {
  if (is_timeseries_sheet(df)) return(TRUE)
  .has_time_column(df) && length(.find_rdi_synonym_cols(df)) > 0L
}


#' Does a candidate timeseries belong to the metadata already under this id?
#'
#' The grouping by file name decides which timeseries are candidates for being
#' appended automatically to a dataset, but the dataset's Metadata sheet decides
#' which ones really belong to it. Before a colliding timeseries is attached, we
#' confirm that its RAW_DATA_IDENTIFIER values (or those of a synonym column)
#' are in the Raw_data_identifier column of a sheet already under this id, in
#' practice the Metadata sheet. Otherwise, a timeseries that landed under the
#' wrong identifier would be silently bundled into the wrong dataset instead of
#' being parked for review.
#'
#' Returns TRUE when a sufficient fraction of the sheet's identifiers are in the
#' metadata, and FALSE for a clear mismatch (likely a different dataset).
#' Returns NA when this cannot be decided: there are no metadata identifiers to
#' compare with, or the sheet has no identifier column or no value in it. NA
#' defers to the file name grouping (append), since there is nothing to
#' contradict it.
#' @keywords internal
#' @noRd
.timeseries_belongs_to <- function(new_df, existing_sheets, min_frac = 0.5) {
  meta_ids <- unique(unlist(lapply(existing_sheets, .metadata_rdi_values),
                            use.names = FALSE))
  if (length(meta_ids) == 0L) return(NA)

  nms <- toupper(gsub("\\*$", "", trimws(names(new_df))))
  idx <- which(grepl("^RAW_DATA_IDENTIFIER", nms))
  if (length(idx) == 0L) idx <- .find_rdi_synonym_cols(new_df)
  if (length(idx) == 0L) return(NA)

  vals <- unique(toupper(trimws(as.character(new_df[[idx[1]]]))))
  vals <- vals[!is.na(vals) & nzchar(vals)]
  if (length(vals) == 0L) return(NA)

  mean(vals %in% meta_ids) >= min_frac
}


#' The sheets that classify_sheets() recognises by their name (upper-cased) and
#' that a separate file named for its role can supply in a split upload. These
#' are all the role tokens except TIMESERIES, which is recognised by its columns
#' (.is_appendable_timeseries) and joins in its own way.
#' @noRd
.ROLE_SHEETS_BY_NAME <- setdiff(.ROLE_FILE_TOKENS, "TIMESERIES")

#' Does a sheet from a separate role-named file fill a sheet the dataset lacks?
#'
#' In a split upload the app saves a People or Metadata file (or a vegetation or
#' species file) as {ROLE}_{Identifier}.<ext>. It loads as a file group whose
#' sheet is named for the role, beside the workbook under the same identifier.
#' Such a sheet is added when the dataset has no sheet by that name, matched as
#' classify_sheets() matches it (upper-cased, so "People" and "PEOPLE" are the
#' same sheet). normalise_structure() does not call this helper: its
#' place_role_sheet() makes the test itself and also counts a sheet of that name
#' with no data rows as missing. Before v0.9.96, only a timeseries from such a
#' group was added and the rest was parked as a collision, so a People file
#' beside a workbook without People was silently left out. A second copy of a
#' sheet the dataset already has is a sheet given twice: since v0.9.97 the
#' submitter chooses which copy is used, and normalise_structure() resolves and
#' records the choice (see sheet_copies.R).
#'
#' @param sheet_name  The new sheet's name (the role token from the file name).
#' @param have        Names of the sheets the dataset already holds.
#' @noRd
.fills_missing_role_sheet <- function(sheet_name, have) {
  role <- toupper(sheet_name)
  role %in% .ROLE_SHEETS_BY_NAME && !role %in% toupper(have)
}

#' The dataset that an entry of the load_files() output becomes in
#' normalise_structure(), by the same rules. A workbook, a parquet of sheets or
#' a file group gives the dataset its name without the extension. A single table
#' named {Type}_{Identifier} joins the dataset of its Identifier, and any other
#' single table is a dataset of its own name. It links the records kept per
#' load_files() entry to the dataset they belong to: the sheets left out as
#' empty, and the sheets that lost the template's rows.
#' @noRd
.dataset_id_of_entry <- function(key, entry, sep = "_") {
  nested <- is.list(entry) && !is.data.frame(entry)
  if (nested) return(unname(strip_ext(key)))
  base <- unname(strip_ext(key))
  pos <- regexpr(sep, base, fixed = TRUE)
  if (pos > 1L && pos < nchar(base)) substring(base, pos + nchar(sep)) else base
}

# The sheets a submission is whole without. An empty one is left out with a
# note, never reported missing.
.OPTIONAL_ROLE_SHEETS <- c("VEGETATION DATA", "VEGETATION METADATA", "SPECIES DETAILS")

#' The optional sheets the loader dropped as empty, one list(id, sheet) each.
#' `empty` is each load_files() entry's "empty_sheets" attribute, by entry
#' name; `data` is normalise_structure()'s datasets. A sheet that a separate
#' file of the same dataset fills (a split upload) was not left out, so it is
#' not listed. Before v0.9.98 these sheets went without a word.
#' @noRd
.empty_sheets_dropped <- function(empty, raw, data) {
  out <- list()
  for (key in names(empty)) {
    sh <- empty[[key]]
    sh <- unique(sh[toupper(sh) %in% .OPTIONAL_ROLE_SHEETS])
    if (!length(sh)) next
    id <- .dataset_id_of_entry(key, raw[[key]] %||% list())
    if (!id %in% names(data)) next
    have <- toupper(trimws(names(data[[id]])))
    for (s in sh[!toupper(sh) %in% have])
      out[[length(out) + 1L]] <- list(id = id, sheet = s)
  }
  out
}

#' The note about an empty optional sheet that was left out, as shown in the
#' Transformations sheet of the review workbook. `at_load` is FALSE for a sheet
#' that was emptied after loading, in practice one that held only the template's
#' own rows, which were left out before.
#' @noRd
.empty_sheet_note <- function(sheet, at_load = TRUE) {
  sprintf(paste(if (at_load) "Your '%s' sheet is empty, so we left it out."
                else "Your '%s' sheet holds no data of your own, so we left it out.",
                "It is optional, so nothing is missing. If it should hold data,",
                "fill it in and upload your file again."), sheet)
}

#' Record an empty optional sheet left out: at load (.record_empty_sheets) or
#' at assembly, for a sheet emptied by the steps between (assemble_bexis).
#' @noRd
.record_empty_optional_sheet <- function(identifier, sheet, n_rows = 0L, at_load = TRUE) {
  record_transformation(identifier, stage = "omit_empty_optional", kind = "drop_sheet",
    sheet = sheet, original = sprintf("<sheet: %s, %d row(s)>", sheet, as.integer(n_rows)),
    n_affected = 1L, note = .empty_sheet_note(sheet, at_load))
}

#' Record the empty optional sheets the loader left out (.empty_sheets_dropped).
#' They are written in phase_clean, because the loader runs before phase_clean
#' resets the transformations log.
#' @noRd
.record_empty_sheets <- function(dropped) {
  for (e in dropped) .record_empty_optional_sheet(e$id, e$sheet)
  invisible(NULL)
}


#' Normalise the flat output of load_files() into a uniform nested structure.
#'
#' @param raw_data  Named list returned by load_files() or
#'   load_files_parallel(). Names are basenames (a file group: its identifier);
#'   values are data.frames or lists of data.frames (for spreadsheets, parquet
#'   files with a SheetName column and file groups).
#' @param sep       Separator between Type and Identifier in CSV filenames
#'                  (default "_"). Only the *first* occurrence is used as the
#'                  split point, so identifiers can contain underscores.
#' @param paths     Optional character vector of the original file paths passed
#'                  to load_files(). When supplied, file modification timestamps
#'                  are included in collision reports.
#' @param copies    The choices for sheets given twice (mdb_config(sheet_copies=),
#'                  checked by .mdb_check_sheet_copies). NULL: a sheet given
#'                  twice keeps the copy read first, recorded as no choice made.
#' @return An object of class \code{normalised_data} with elements:
#'   \item{data}{Named list of named lists of data.frames.}
#'   \item{collisions}{Named list of collision entries (empty if none).
#'         Each entry has \code{$reports} (one per sheet) and \code{$new_df}.
#'         Use \code{resolve_collisions()} to handle them.}
#'   \item{copies}{One entry per sheet given twice: which copy was used, which
#'         was not, and who chose (.copy_used_entry; recorded by phase_clean).}
#'   \item{unused_files}{Basenames of the input files whose copy was not used.}
#' @noRd
normalise_structure <- function(raw_data, sep = "_", paths = NULL, copies = NULL) {

  copies <- .mdb_check_sheet_copies(copies)
  used <- list()                   # the copies resolved (.copy_used_entry)
  unused_files <- character(0)     # input files whose copy was not used
  choice_done <- rep(FALSE, length(copies))
  # The file each sheet of a dataset came from, and whether that file has
  # several sheets, i.e., is a workbook. This lets a copy be named the way the
  # submitter knows it: a workbook sheet by its sheet and file, any other copy
  # by its file.
  src <- list()
  set_src <- function(id, sheet, file, multi) {
    if (is.null(src[[id]])) src[[id]] <<- list()
    src[[id]][[sheet]] <<- list(file = file, multi = multi)
  }
  label_of <- function(id, sheet) {
    s <- src[[id]][[sheet]]
    if (is.null(s)) sheet else .copy_label(s$file, sheet, s$multi)
  }
  # The choice about which copy of this sheet to use, made by the submitter in
  # the app or set with mdb_config(sheet_copies =) in a batch run.
  choice_for <- function(id, role) {
    k <- which(vapply(copies, function(ch)
      identical(ch$role, role) && (is.na(ch$id) || identical(ch$id, id)), logical(1)))
    if (length(k)) k[1] else integer(0)
  }
  # The label or row count of a copy comes from the choice, or from the loader
  # when the choice gave none. A choice set with mdb_config() may leave them
  # out.
  ch_label <- function(side, fallback) if (is.na(side$label)) fallback else side$label
  ch_rows  <- function(side, fallback) if (is.na(side$rows)) fallback else side$rows
  # Leave out a sheet that a choice says not to use when the dataset's first
  # file is read. The copy that was chosen then fills its place.
  drop_chosen_sheets <- function(id, sheets, fn) {
    for (k in seq_along(copies)) {
      ch <- copies[[k]]
      if (choice_done[k] || !identical(ch$drop$kind, "sheet") ||
          !(is.na(ch$id) || identical(ch$id, id))) next
      hit <- names(sheets)[trimws(names(sheets)) == trimws(ch$drop$sheet)]
      if (!length(hit)) next
      n <- .sheet_data_rows(sheets[[hit[1]]])
      sheets[[hit[1]]] <- NULL
      choice_done[k] <<- TRUE
      used[[length(used) + 1L]] <<- .copy_used_entry(id, ch$role,
        ch_label(ch$keep, "the other copy"), ch_rows(ch$keep, NA_integer_),
        ch_label(ch$drop, .copy_label(fn, hit[1], length(sheets) > 0L)),
        ch_rows(ch$drop, n), by = "submitter")
      message("  [normalise] '", id, "' / '", hit[1], "' - not used: the submitter ",
              "chose the other copy of this sheet.")
    }
    sheets
  }
  # Places a sheet from a separate file named for its role (a file group, or a
  # parquet of one table) into a dataset that already has sheets. Returns TRUE
  # when the sheet is placed: joined as another timeseries sheet, filling a
  # sheet the dataset lacks, or resolved as a sheet given twice. Returns FALSE
  # when it is left to the collision analysis below, as before v0.9.97.
  place_role_sheet <- function(id, new_sn, new_df, file) {
    role <- .copy_role(new_sn, new_df)
    if (is.na(role)) return(FALSE)
    lab <- .COPY_ROLE_LABELS[[role]]
    k <- choice_for(id, role)
    # Counted only for the record of a copy: a timeseries can be millions of rows.
    new_rows <- function() .sheet_data_rows(new_df)
    # The other copy was picked: this file is left out.
    if (length(k) && identical(copies[[k]]$drop$kind, "file")) {
      ch <- copies[[k]]
      unused_files <<- c(unused_files, file)
      if (!choice_done[k]) {
        choice_done[k] <<- TRUE
        used[[length(used) + 1L]] <<- .copy_used_entry(id, role,
          ch_label(ch$keep, "the other copy"), ch_rows(ch$keep, NA_integer_),
          ch_label(ch$drop, file), ch_rows(ch$drop, new_rows()), by = "submitter",
          dropped_file = file)
      }
      message("  [normalise] '", file, "' - not used: the submitter chose the ",
              "other copy of the ", lab, " sheet.")
      return(TRUE)
    }
    existing <- out[[id]]
    keep_file <- length(k) && identical(copies[[k]]$keep$kind, "file")
    if (role == "TIMESERIES") {
      ts_have <- names(existing)[vapply(names(existing), function(s)
        identical(.copy_role(s, existing[[s]]), "TIMESERIES"), logical(1))]
      new_ids <- if (length(ts_have)) .ts_identifier_set(new_df) else character(0)
      shared <- vapply(ts_have, function(s)
        length(intersect(new_ids, .ts_identifier_set(existing[[s]]))), integer(1))
      pair <- ts_have[shared > 0L]
      if (!length(pair)) {
        # Another logger: it joins as another timeseries sheet, the way one
        # workbook or one parquet holds several loggers, when its identifiers
        # are in the metadata or there is nothing to check them against.
        belongs <- .timeseries_belongs_to(new_df, existing)
        if (isFALSE(belongs)) {
          message("  [normalise] '", file, "' / '", new_sn,
                  "' is timeseries-shaped but its identifiers do not match '",
                  id, "' metadata - parking as collision for review.")
          return(FALSE)
        }
        nm <- .unique_sheet_name(new_sn, names(out[[id]]))
        out[[id]][[nm]] <<- new_df
        set_src(id, nm, file, FALSE)
        message("  [normalise] '", file, "' / '", new_sn,
                "' - new timeseries sheet, appended to '", id, "'",
                if (length(ts_have)) " (no identifier is on its other timeseries sheets)."
                else if (isTRUE(belongs)) " (identifiers cross-referenced to metadata)."
                else " (no metadata identifiers to cross-reference).")
        return(TRUE)
      }
      pair <- pair[1]
    } else {
      same <- names(existing)[toupper(trimws(names(existing))) == role]
      full <- same[vapply(existing[same], .sheet_data_rows, integer(1)) > 0L]
      if (!length(full)) {
        # The dataset has no such sheet with rows, so this one fills it. An
        # existing sheet with no rows (only a header, or only the template's
        # instruction row) does not count as a copy and is replaced.
        for (s in same) out[[id]][[s]] <<- NULL
        out[[id]][[new_sn]] <<- new_df
        set_src(id, new_sn, file, FALSE)
        message("  [normalise] '", file, "' / '", new_sn, "' - '", id,
                "' has no ", lab, " sheet with rows; appended.")
        return(TRUE)
      }
      pair <- full[1]
    }
    # A sheet given twice.
    pair_rows <- .sheet_data_rows(existing[[pair]])
    if (keep_file) {
      ch <- copies[[k]]
      out[[id]][[pair]] <<- NULL
      nm <- .unique_sheet_name(new_sn, names(out[[id]]))
      out[[id]][[nm]] <<- new_df
      set_src(id, nm, file, FALSE)
      if (!choice_done[k]) {
        choice_done[k] <<- TRUE
        used[[length(used) + 1L]] <<- .copy_used_entry(id, role,
          ch_label(ch$keep, file), ch_rows(ch$keep, new_rows()),
          ch_label(ch$drop, label_of(id, pair)), ch_rows(ch$drop, pair_rows),
          by = "submitter")
      }
      message("  [normalise] '", id, "' / '", pair, "' - not used: the submitter ",
              "chose '", file, "'.")
      return(TRUE)
    }
    same_data <- identical(compare_df(new_df, existing[[pair]]), "identical")
    unused_files <<- c(unused_files, file)
    used[[length(used) + 1L]] <<- .copy_used_entry(id, role,
      label_of(id, pair), pair_rows, file, new_rows(), by = "default",
      identical = same_data, dropped_file = file)
    message("  [normalise] '", id, "': the ", lab, " sheet is given twice ('",
            pair, "' and '", file, "'); no choice was made, so the copy read ",
            "first is used and '", file, "' is not (mdb_config(sheet_copies =) ",
            "sets the choice).")
    TRUE
  }
  
  # --- Classify each entry ----------------------------------------------------
  is_nested <- function(x) {
    is.list(x) && !is.data.frame(x) &&
      length(x) > 0 &&
      all(vapply(x, is.data.frame, logical(1)))
  }
  
  nested_names <- names(raw_data)[vapply(raw_data, is_nested, logical(1))]
  flat_names   <- setdiff(names(raw_data), nested_names)
  
  out        <- list()
  collisions <- list()
  
  # --- Deduplicate nested entries by base identifier ---------------------------
  # Both .xlsx and .parquet can arrive as nested lists, so we strip extensions
  # to detect collisions between them. This also feeds the flat-vs-nested
  # collision check downstream, which compares extension-stripped flat IDs
  # against names(out).
  
  # Helper: find original file path for timestamp in collision reports
  find_path <- function(filename) {
    if (is.null(paths)) return(NULL)
    candidate <- paths[basename(paths) == filename]
    if (length(candidate) > 0) candidate[1] else NULL
  }
  
  nested_base_ids <- strip_ext(nested_names)
  id_source       <- character(0)  # tracks: base_id -> original filename
  
  for (i in seq_along(nested_names)) {
    fn  <- nested_names[i]
    id  <- nested_base_ids[i]
    
    if (id %in% names(out)) {
      # Another nested file has already claimed this identifier. Each new sheet
      # is handled in one of five ways. A sheet from a separate role-named file
      # that is a second copy of a sheet the dataset has is resolved by the
      # choice in `copies`, or the copy read first is kept (sheet_copies.R). An
      # exact duplicate of an existing sheet is skipped. A sheet named for a
      # role the dataset lacks, from a separate role-named file, is appended
      # automatically (e.g., a People file beside a workbook). A new timeseries
      # sheet is appended automatically (e.g., a CSV timeseries beside a
      # metadata workbook). Any other sheet is a real conflict and is parked for
      # resolve_collisions().
      new_sheets <- raw_data[[fn]]
      existing   <- out[[id]]
      # A file group (CSVs, or a spreadsheet named for a role) is keyed by its
      # bare identifier; a spreadsheet or parquet of its own keeps its
      # extension. Only a group's sheets are named for the role in their file
      # name, so only they can fill a missing sheet: a second full workbook
      # under the same identifier is never mixed into the first.
      from_role_group <- identical(fn, id)
      group_files <- attr(raw_data[[fn]], "files")

      sheet_reports <- list()

      for (new_sn in names(new_sheets)) {
        new_df <- new_sheets[[new_sn]]

        # A sheet from a separate file named for its role: a People or
        # Metadata file (or another sheet the template names) fills the sheet
        # the dataset lacks, a timeseries of another logger joins, and a
        # second copy of a sheet the dataset has is resolved as the submitter
        # chose, or recorded as no choice made (sheet_copies.R).
        if (from_role_group) {
          file <- if (!is.null(group_files) && !is.na(group_files[new_sn]))
                    unname(group_files[new_sn]) else fn
          if (place_role_sheet(id, new_sn, new_df, file)) next
        }

        # Exact-duplicate check against all existing sheets
        is_exact_dup <- FALSE
        for (ex_sn in names(existing)) {
          if (compare_df(new_df, existing[[ex_sn]]) == "identical") {
            message("  [normalise] '", fn, "' / '", new_sn,
                    "' is identical to '", id, "' / '", ex_sn,
                    "' - skipping duplicate sheet.")
            is_exact_dup <- TRUE
            break
          }
        }
        if (is_exact_dup) next

        # Not an exact dup - analyse against every existing sheet.
        reports <- lapply(names(existing), function(ex_sn) {
          analyse_collision(
            sheet_df     = existing[[ex_sn]],
            sheet_name   = ex_sn,
            new_df       = new_df,
            new_filename = fn,
            sheet_path   = find_path(id_source[[id]]),
            new_path     = find_path(fn)
          )
        })
        names(reports) <- names(existing)

        # Append the new sheet when it is verifiably a timeseries and not a
        # variant of any existing sheet. A timeseries legitimately shares at
        # most a key column or two (e.g., Raw_data_identifier) with the metadata
        # it refers to. If half or more of its own columns also appear in an
        # existing sheet, or it is a wide join of one, it may be a duplicate and
        # stays a collision for resolve_collisions(). This lets a CSV timeseries
        # behave like a parquet one, instead of being blocked by a false
        # collision with the metadata workbook.
        is_variant <- function(r) {
          isTRUE(r$denormalised) ||
            length(r$shared_cols) / max(ncol(new_df), 1L) >= 0.5
        }
        # The metadata decides which timeseries belong to the dataset: only
        # append a timeseries whose identifiers are in the metadata already
        # present, or when there is nothing to check against (belongs is NA).
        belongs <- .timeseries_belongs_to(new_df, existing)
        if (.is_appendable_timeseries(new_df) &&
            !any(vapply(reports, is_variant, logical(1))) &&
            !isFALSE(belongs)) {
          out[[id]][[new_sn]] <- new_df
          message("  [normalise] '", fn, "' / '", new_sn,
                  "' - new timeseries sheet, appended to '", id, "'",
                  if (isTRUE(belongs)) " (identifiers cross-referenced to metadata)."
                  else " (no metadata identifiers to cross-reference).")
          next
        }
        if (isFALSE(belongs)) {
          message("  [normalise] '", fn, "' / '", new_sn,
                  "' is timeseries-shaped but its identifiers do not match '",
                  id, "' metadata - parking as collision for review.")
        }

        # Genuine conflict - record every comparison and park below.
        for (ex_sn in names(existing)) {
          sheet_reports[[paste0(ex_sn, " vs ", new_sn)]] <- reports[[ex_sn]]
          message("  [normalise] COLLISION (nested): '", fn, "' / '", new_sn,
                  "' vs existing '", id, "' / '", ex_sn,
                  "' - ", reports[[ex_sn]]$relationship)
        }
      }

      if (length(sheet_reports) > 0) {
        # Park collision.  new_df = the entire new nested list (all sheets).
        collisions[[id]] <- list(
          reports  = sheet_reports,
          new_df   = new_sheets,    # full nested list, not a single df
          new_file = fn,
          nested   = TRUE           # flag: collision is nested-vs-nested
        )
      }
    } else {
      sheets <- drop_chosen_sheets(id, raw_data[[fn]], fn)
      out[[id]] <- sheets
      id_source[[id]] <- fn
      gf <- attr(raw_data[[fn]], "files")
      for (s in names(sheets))
        set_src(id, s, if (!is.null(gf) && !is.na(gf[s])) unname(gf[s]) else fn,
                multi = !identical(fn, id))
    }
  }

  # --- Group flat files (csv/tsv/txt/parquet) ---------------------------------
  parse_type_id <- function(filename, sep) {
    base <- strip_ext(filename)
    pos <- regexpr(sep, base, fixed = TRUE)
    if (pos > 0) {
      type <- substring(base, 1, pos - 1)
      id   <- substring(base, pos + nchar(sep))
      if (nzchar(type) && nzchar(id)) {
        return(list(type = type, id = id))
      }
    }
    return(list(type = NULL, id = base))
  }
  
  parsed <- lapply(flat_names, parse_type_id, sep = sep)
  names(parsed) <- flat_names
  
  has_type <- vapply(parsed, function(p) !is.null(p$type), logical(1))
  
  # -- Groupable CSVs: collect by Identifier ----------------------------------
  if (any(has_type)) {
    groupable <- parsed[has_type]
    ids <- unique(vapply(groupable, `[[`, character(1), "id"))
    
    for (id in ids) {
      members <- names(which(
        vapply(groupable, function(p) p$id == id, logical(1))
      ))
      group <- lapply(members, function(fn) raw_data[[fn]])
      names(group) <- vapply(
        members, function(fn) groupable[[fn]]$type, character(1)
      )
      
      if (id %in% names(out)) {
        # A parquet of one table named for its role (TIMESERIES_<id>.parquet) is
        # placed like any other separate role file. This prevents a timeseries
        # or People sheet given twice from being packaged, or checked, twice
        # (before v0.9.97, it was added without looking at what the dataset
        # already held).
        message("  [normalise] Identifier '", id,
                "' already exists (from a spreadsheet) - adding the files named for it.")
        for (j in seq_along(group)) {
          if (place_role_sheet(id, names(group)[j], group[[j]], members[j])) next
          out[[id]] <- c(out[[id]], group[j])
          set_src(id, names(group)[j], members[j], FALSE)
        }
      } else {
        out[[id]] <- group
        for (j in seq_along(group)) set_src(id, names(group)[j], members[j], FALSE)
      }
    }
  }
  
  # -- Ungroupable flat files: wrap or flag collision --------------------------
  ungroupable_names <- flat_names[!has_type]
  n_collisions <- 0L
  
  for (fn in ungroupable_names) {
    id <- strip_ext(fn)
    if (is.null(raw_data[[fn]])) next
    
    if (id %in% names(out)) {
      new_df <- raw_data[[fn]]
      
      # Quick check: exact duplicate of any single sheet?
      is_exact_dup <- FALSE
      for (sheet_nm in names(out[[id]])) {
        if (compare_df(new_df, out[[id]][[sheet_nm]]) == "identical") {
          message("  [normalise] '", fn,
                  "' is identical to '", id, "' / '", sheet_nm,
                  "' - skipping duplicate.")
          is_exact_dup <- TRUE
          break
        }
      }
      if (is_exact_dup) next
      
      # Not exact dup - analyse per sheet and park for user decision
      new_path_val <- find_path(fn)
      
      sheet_reports <- list()
      for (sheet_nm in names(out[[id]])) {
        # Find the spreadsheet path: base name without extension matches id
        sheet_path_val <- NULL
        if (!is.null(paths)) {
          candidate <- paths[strip_ext(basename(paths)) == id]
          if (length(candidate) > 0) sheet_path_val <- candidate[1]
        }
        report <- analyse_collision(
          sheet_df    = out[[id]][[sheet_nm]],
          sheet_name  = sheet_nm,
          new_df      = new_df,
          new_filename = fn,
          sheet_path  = sheet_path_val,
          new_path    = new_path_val
        )
        sheet_reports[[sheet_nm]] <- report
        message("  [normalise] COLLISION: '", fn, "' / sheet '", sheet_nm,
                "' - ", report$relationship)
      }
      collisions[[id]] <- list(reports = sheet_reports, new_df = new_df)
      n_collisions <- n_collisions + 1L
      next
    }
    
    out[[id]] <- list(Data = raw_data[[fn]])
  }
  
  n_grouped <- if (any(has_type)) {
    length(unique(vapply(parsed[has_type], `[[`, character(1), "id")))
  } else {
    0L
  }
  
  n_nested_collisions <- sum(vapply(collisions, function(c) isTRUE(c$nested), logical(1)))
  n_total_collisions  <- n_collisions + n_nested_collisions
  n_nested_kept       <- length(nested_names) - n_nested_collisions
  
  message(sprintf(
    "[normalise] %d dataset(s): %d from nested files, %d grouped from CSVs, %d standalone.",
    length(out), n_nested_kept, n_grouped,
    length(ungroupable_names) - n_collisions
  ))
  if (n_total_collisions > 0) {
    message(sprintf(
      "[normalise] %d collision(s) need resolution (%d nested, %d flat). Run resolve_collisions() to inspect and decide.",
      n_total_collisions, n_nested_collisions, n_collisions
    ))
  }

  # --- The choices not met while reading ---------------------------------------
  # A choice can name a sheet to leave out that reached the dataset some other
  # way than through its first file, or a copy that was never given to the check
  # (the app saves only the copy the submitter picked). Both are handled here,
  # so that the list of sheets given twice (`used`) still says which copy was
  # used.
  for (k in which(!choice_done)) {
    ch <- copies[[k]]
    ids <- if (!is.na(ch$id)) intersect(ch$id, names(out))
           else if (length(out) == 1L) names(out) else character(0)
    for (id in ids) {
      if (identical(ch$drop$kind, "sheet")) {
        hit <- names(out[[id]])[trimws(names(out[[id]])) == trimws(ch$drop$sheet)]
        if (!length(hit)) next
        n <- .sheet_data_rows(out[[id]][[hit[1]]])
        lab <- label_of(id, hit[1])
        out[[id]][[hit[1]]] <- NULL
      } else if (identical(ch$drop$kind, "unstaged")) {
        n <- NA_integer_; lab <- "the other copy"
      } else next
      choice_done[k] <- TRUE
      used[[length(used) + 1L]] <- .copy_used_entry(id, ch$role,
        ch_label(ch$keep, "the other copy"), ch_rows(ch$keep, NA_integer_),
        ch_label(ch$drop, lab), ch_rows(ch$drop, n), by = "submitter")
    }
  }
  # A choice that gave no label for the copy it keeps, e.g., one set with
  # mdb_config(sheet_copies =) in a batch run, gets the label of the copy the
  # dataset now holds.
  for (j in seq_along(used)) {
    u <- used[[j]]
    if (!identical(u$kept, "the other copy") || is.null(out[[u$id]])) next
    sh <- out[[u$id]]
    hit <- names(sh)[vapply(names(sh), function(s)
      identical(.copy_role(s, sh[[s]]), u$role), logical(1))]
    if (!length(hit)) next
    used[[j]]$kept <- label_of(u$id, hit[1])
    if (is.na(u$kept_rows)) used[[j]]$kept_rows <- .sheet_data_rows(sh[[hit[1]]])
  }
  if (length(used))
    message(sprintf("[normalise] %d sheet(s) given twice: %s", length(used),
                    paste(vapply(used, function(u) sprintf(
                      "%s in '%s' (used %s, not %s; %s)",
                      .COPY_ROLE_LABELS[[u$role]], u$id, u$kept, u$dropped,
                      if (identical(u$by, "submitter")) "the submitter's choice"
                      else "no choice made"), character(1)), collapse = "; ")))

  structure(
    list(data = out, collisions = collisions, copies = used,
         unused_files = unique(unused_files)),
    class = "normalised_data"
  )
}

#' A sheet name not yet taken in `have`: `name`, or "name (2)", "name (3)", ...
#' @noRd
.unique_sheet_name <- function(name, have) {
  if (!name %in% have) return(name)
  k <- 2L
  while (sprintf("%s (%d)", name, k) %in% have) k <- k + 1L
  sprintf("%s (%d)", name, k)
}


# ---- Print method ------------------------------------------------------------
#' @noRd
print.normalised_data <- function(x, ...) {
  cat(sprintf("Normalised dataset: %d identifiers\n", length(x$data)))
  if (length(x$collisions) > 0) {
    # Count total sheets involved across all collisions
    n_sheets <- sum(vapply(x$collisions, function(e) length(e$reports), integer(1)))
    cat(sprintf("  %d unresolved collision(s) (%d sheet(s) total): %s\n",
                length(x$collisions), n_sheets,
                paste(names(x$collisions), collapse = ", ")))
    cat("  Run resolve_collisions() to inspect and decide.\n")
  } else {
    cat("  No collisions.\n")
  }
  invisible(x)
}


# =============================================================================
# SECTION 3 - STRIP INSTRUCTION ROWS
# =============================================================================

# Detect and remove template instruction rows from normalised data.
#
# Some submitters leave the template help text in row 1 of their sheets.
# This module detects those rows by matching against a known set of 74
# instruction strings extracted from the official SoilTemp 2.0 templates,
# and strips them per-sheet. It also removes the template's own example rows
# (an exact match only, template_rows.R) and free-text note rows.
#
# Since v0.9.97 this runs in the load phase, on the output of load_files() and
# before normalise_structure(). A sheet that holds only template content then
# counts as absent when normalise_structure() decides whether a separate file
# fills it or is a second copy of it. Before v0.9.97 it ran after
# normalise_structure().
#
# Usage:
#   raw <- strip_instruction_rows(raw)     # or a normalised_data object
#
# Detection rule (per sheet):
#   Strip row 1 if >= 3 of its non-NA values exactly match a known
#   instruction string, OR >= 1 match is 20+ characters long.
#   This avoids false positives from short strings like "Name" or "m"
#   that could appear as real data.
# =============================================================================


# ---- Instruction strings from SoilTemp 2.0 templates -----------------------
# Extracted from:
#   SoilTemp2_0_datasubmission_template_long_multisensor_logger.xlsx
#   SoilTemp2_0_datasubmission_template_long_multisensor_logger_separatedtimeseries.xlsx
#   SoilTemp2_0_datasubmission_template_long_unique_sensor_separatedtimeseries.xlsx
# Sheets: Metadata, People, Vegetation metadata, Vegetation data, Species details
.instruction_strings <- c(
  "a name that matches EXACTLY with the name in the metadata file (see next sheet). Preferably, the LOGGER CODE.\no When several sensors measure in parallel at one location (e.g. for TMS-loggers), data for each logger can then be submitted as 4 columns with the same LOGGER CODE, with columns labelled with the SENSOR CODE (e.g. T1, T2, T3 and Soil Moisture according to the TMS-definition). This is the example given here.",
  "a name that matches EXACTLY with the name given for the raw data sheets. Preferably, the LOGGER CODE.\no When several sensors measure in parallel at one location (e.g. for TMS-loggers), data for each logger can then be submitted as 4 columns with the same LOGGER CODE, with columns labelled with the SENSOR CODE (e.g. T1, T2, T3 and Soil Moisture according to the TMS-definition). This is the example given here.",
  "Report the timeseries identificators from the 'Metadata' sheet with which a person is associated. If a person has different affiliations for different parts of the dataset (e.g. data owner for some time series, acknowledgements for others, add an extra row for that person).",
  "Habitat defined following https://www.iucnredlist.org/resources/habitat-classification-scheme. See last sheet for the list of habitat types. A rough habitat classification (at least e.g. forest vs open terrain) is VERY IMPORTANT for the usefulness of sensor data!",
  "Centimeter above/below the soil surface (negative values for soil temp, positive values for measurements above the soil surface; for sensors spanning a range of heights, take average, and fill out sensor length in the next column).",
  "Creative Commons license for your data. Open Acces: CC0, Open Acces with credit to the authors CC-BY, access after validation by the authors C) - https://en.wikipedia.org/wiki/Creative_Commons_license\n\nIf in doubt, choose CC-BY",
  "Elevation of the site (in meter above sea level) when available. For most applications, we will use DEM-derived and standardized elevation values, but it is practical for a quick look to have user-provided elevation values.",
  "If data or project are published, provide the main URL relevant for the data (e.g. of the dataset if it got a separate DOI from the paper).\n\nIf the project has no DOI yet, a link to a project website could be provided.",
  "Name of the plot where the logger is installed. Note that coordinates are provided at the logger level (column R and S). For recurring submissions: please keep location codes for the same location constant over time!",
  "Serial number of the logger. Ideally, this is the same as the 'Logger_code' column, but if you don't have the serial number, you leave this column empty, and give your logger another unique code (e.g. the plotcode)",
  "Was any climate variable manipulated (e.g. temperature, precipitation, wind ... )? Any set-up that artificially changes microclimate from surrounding conditions (e.g. also vegetation removal) should answer 'Yes'",
  "Decimal_degrees. The exact latitude and longitude of the logger location (either WGS84, in decimal degrees, with a minus for southern/western hemisphere, or with your local coordinate system)",
  "Decimal_degrees. The exact latitude and longitudeof the logger location (either WGS84, in decimal degrees, with a minus for southern/western hemisphere, or with your local coordinate system)",
  "Providing more information on the vegetation (e.g., vegetation height) and soil (e.g., bulk density) at your site is HIGHLY recommended! This can be done in the 'vegetation metadata'-file",
  "If other variables are measured at plot level, they can be added here and their units defined can be defined accordingly in 'Other unit'. Feel free to add more 'other'-columns",
  "Should match exactly with the 'Site_id' in the time series metadata and - if vegetation surveys are available - with the 'Site_id' in the 'vegetation data'",
  "The A2 (ISO) country codes for the country where the sensor is installed: https://www.worldatlas.com/aatlas/ctycodes.htm) (e.g. SE for Sweden)",
  "The first and last full day of in-situ temperature measurements, with a separate column for year, month and day (to reduce date-time errors).",
  "The EPSG-code of the measurement location. Defaults to 4326 for WGS84, which is the one per default used by GPSses, Google Maps, etc.",
  "Is a radiation shield in place for that specific sensor (e.g., top shield of TOMST TMS4 only valid for air temp sensor)?",
  "Name for a set of sensors belonging together. For ease of processing, submit different experiments in different folders",
  "Description of the experimental design in long text (e.g. methods section), all info needed to understand the design",
  "(e.g. identifier of specific sensors on the logger, this code should match a column name in \"Raw time series data\")",
  "Vegetation manipulation (growth chambers, disturbance, management treatments, etc.): yes, Purely observational: no",
  "Only to fill out if your 'authorship name' is different from what is provided in the previous three columns",
  "Habitat subtype defined following https://www.iucnredlist.org/resources/habitat-classification-scheme.",
  "Report the survey identificators from the 'Species metadata' sheet with which a person is associated.",
  "Following EVA standards: 1: tree, 4: shrub, 6: herb, 7: juveniles of trees or shrubs, 9: moss/lichen",
  "a name that matches EXACTLY with the name given to the raw data sheets. Preferably, the LOGGER CODE.",
  "Exactly the same Site_id as in the time series metadata and the vegetation metadata!",
  "In situ monitoring or experiments: yes, Experiments in pots, ecotrons, mesocosms: no",
  "Length of sensors measuring across a range of depths (e.g. TMS moisture sensor)",
  "Where several canopy layer recorded (e.g. understory, tree ...)? Yes or NO",
  "Long description of the sampling as it appears in the M&M section",
  "Year of first utilisation of the sensors (or approximation)",
  "Spatial resolution of the location measurement in meters",
  "In the sensor unit, company-provided accuracy, if known",
  "Do you want to receive email updates from the network?",
  "Important, especially for soil moisture measurements!",
  "Taxonomical reference used to identify the species",
  "Homemade: Yes\nCompany-provided: No\nNo shield: NA",
  "Temperature / Soil_moisture / Relative_humidity\u2026",
  "Number of vascular plant species in the plot",
  "Serial number and/or nickname of the logger",
  "Short description of the sampling method",
  "DOI of the vegetation data, if available",
  "Exactly the same as in the other tables!",
  "Is species trait data available: Yes/No",
  "Is species comp. data available: Yes/No",
  "Owner, Co-author, Contact, Acknowledge",
  "Was the sensor installed by citizens?",
  "Minutes (between each measurement)",
  "Add a unique number for each row",
  "Without author identification",
  "Functional trait measured",
  "Initials (or middlename)",
  "Comments when necessary",
  "Functional trait value",
  "Recovery email address",
  "Functional trait unit",
  "Stable email address",
  "+/- relative to UTC",
  "Preferably in kg/m\u00b2",
  "Name of the species",
  "Preferably g/cm\u00b3",
  "Preferably m\u00b2/m\u00b2",
  "Preferably in m",
  "Preferably a %",
  "UTC/Local",
  "4 digits",
  "in m\u00b2",
  "Type",
  "Name",
  "m"
)


# ---- Detection helper -------------------------------------------------------
#' Check whether row 1 of a data.frame is a template instruction row.
#'
#' @param df  A data.frame.
#' @return A list with $is_instruction (logical), $n_matches (integer),
#'   $n_nona (integer), $matched_values (character vector).
#' @keywords internal
#' @noRd
detect_instruction_row <- function(df) {

  if (is.null(df) || nrow(df) == 0) {
    return(list(is_instruction = FALSE, n_matches = 0L,
                n_nona = 0L, matched_values = character(0)))
  }

  row1 <- as.character(df[1, ])
  row1 <- trimws(row1[!is.na(row1) & nzchar(row1)])

  if (length(row1) == 0) {
    return(list(is_instruction = FALSE, n_matches = 0L,
                n_nona = 0L, matched_values = character(0)))
  }

  matches      <- row1[row1 %in% .instruction_strings]
  n_matches    <- length(matches)
  long_matches <- matches[nchar(matches) >= 20L]

  list(
    is_instruction = n_matches >= 3L || length(long_matches) >= 1L,
    n_matches      = n_matches,
    n_nona         = length(row1),
    matched_values = matches
  )
}


# ---- Commentary-row detector (free-form submitter notes) -------------------
#' Detect prose-commentary rows anywhere in a sheet.
#'
#' The row-1 detector above matches the 74 template instruction strings.
#' Submitters sometimes add their own free-form help text at the bottom of a
#' sheet (e.g., a Metadata footer reading "IMPORTANT GENERAL INFORMATION [REMOVE
#' WHEN SUBMITTING]"). That text is not in the fixed set, so the exact-match
#' detector misses it. Without this detector, the text would end up in the PDF
#' report (e.g., in section 8.1 Location).
#'
#' A row counts as commentary when it is significantly sparser than the sheet's
#' typical row and holds long text:
#'   - sparse: the number of filled cells is at most max(5, m / 4), where m is
#'     the median number of filled cells in the top half of the rows
#'   - prose: at least one filled cell has 40 or more characters
#'
#' It is only applied when the result can be trusted:
#'   - The sheet has 5 to 200 rows. Timeseries sheets are far larger, with
#'     hundreds of thousands to millions of rows. Sheets with 2 or 3 rows,
#'     e.g., some People sheets, do not give a reliable median.
#'   - The median m comes from the top half of the rows only, so that
#'     commentary at the bottom cannot lower it.
#'   - A sheet whose median m is below 3 is skipped, because it is too sparse
#'     for the heuristic to be reliable.
#'
#' @param df  A data.frame.
#' @return A logical vector of length \code{nrow(df)}; TRUE = commentary.
#' @keywords internal
#' @noRd
detect_commentary_rows <- function(df) {
  n <- nrow(df)
  out <- rep(FALSE, n)
  if (is.null(df) || n < 5L || n > 200L) return(out)

  mat <- as.matrix(df)
  filled <- !is.na(mat) & nzchar(trimws(mat))
  fill_count <- rowSums(filled)

  top_half <- fill_count[seq_len(max(1L, n %/% 2L))]
  ref <- stats::median(top_half)
  if (!is.finite(ref) || ref < 3L) return(out)

  sparse_threshold <- max(5L, as.integer(ref %/% 4L))

  for (r in seq_len(n)) {
    if (fill_count[r] > sparse_threshold) next
    vals <- mat[r, ][filled[r, ]]
    if (length(vals) == 0L) next
    if (any(nchar(vals) >= 40L)) out[r] <- TRUE
  }
  out
}


# ---- Main function -----------------------------------------------------------
#' Strip template instruction rows from a normalised_data object.
#'
#' Pass 1 checks row 1 of each sheet. If it matches the instruction pattern (>=
#' 3 exact matches against the template string set, or >= 1 match that is 20+
#' characters), row 1 is removed from that sheet.
#'
#' It works per sheet, not per dataset: if a submitter removed instructions from
#' some sheets but not others, only the affected sheets are stripped.
#'
#' Pass 2 removes commentary rows, using detect_commentary_rows(). Pass 3
#' removes the template's own example rows, i.e., rows equal cell for cell to a
#' row of the submission template (see .template_example_mask in
#' template_rows.R). Every sheet that goes through this function gets the
#' attribute "mebr_template_stripped", so .sheet_data_rows() counts its rows as
#' they are instead of looking for template rows again.
#'
#' @param norm    A normalised_data object (with $data slot), or a raw
#'                nested list (load_files() output: one entry per file or
#'                file group).
#' @param verbose Logical; print what was stripped (default TRUE).
#' @return The input object with instruction rows removed. Has an attribute
#'   "stripped" - a data.frame listing what was stripped. For the template's
#'   own rows (kind "template_example") it also gives how many of them are the
#'   template's notes rather than its example (`n_notes`), the file the sheet
#'   came from, whether that file has several sheets, whether the sheet is a
#'   timeseries, and what the example rows were (`detail`, .template_rows_label()).
#' @noRd
strip_instruction_rows <- function(norm, verbose = TRUE) {

  # Accept either normalised_data or raw nested list
  is_norm <- inherits(norm, "normalised_data")
  data_list <- if (is_norm) norm$data else norm

  stripped_rows <- list()
  # One summary row; the example-row pass fills the last five.
  srow <- function(id, sname, kind, n, n_matches = NA_integer_, n_nona = NA_integer_,
                   n_notes = NA_integer_, file = NA_character_, multi = NA, is_ts = NA,
                   detail = NA_character_) {
    data.frame(identifier = id, sheet = sname, kind = kind, n_rows_removed = as.integer(n),
               n_matches = n_matches, n_nona = n_nona, n_notes = as.integer(n_notes),
               file = file, multi = multi, is_ts = is_ts, detail = detail,
               stringsAsFactors = FALSE)
  }

  for (id in names(data_list)) {
    sheets <- data_list[[id]]
    if (is.data.frame(sheets)) {
      sheets <- list(Data = sheets)
      was_bare <- TRUE
    } else {
      was_bare <- FALSE
    }
    # The file each sheet came from (a file group says it; otherwise the entry
    # is one file), and whether that file has several sheets.
    group_files <- attr(data_list[[id]], "files")

    for (sname in names(sheets)) {
      df <- sheets[[sname]]
      if (!is.data.frame(df)) next

      # --- Pass 1: row-1 canonical instruction-string match -----------------
      result <- detect_instruction_row(df)
      if (result$is_instruction) {
        # Row 1 is removed and the row names are reset, so downstream code sees
        # 1-based indices. Row numbers in the flags of the schema check
        # (validate_schema, in its detail tables) therefore refer to the data
        # without the instruction row: they are off by 1 compared with the
        # source file for sheets where instructions were removed. The "stripped"
        # attribute records which sheets were affected.
        df <- df[-1, , drop = FALSE]
        rownames(df) <- NULL

        stripped_rows[[length(stripped_rows) + 1]] <- srow(id, sname, "row1_match", 1L,
          n_matches = result$n_matches, n_nona = result$n_nona)

        if (verbose) {
          message(sprintf("  [strip] %s / %s - removed row-1 instructions (%d/%d values matched)",
                          id, sname, result$n_matches, result$n_nona))
        }
      }

      # --- Pass 2: sparse prose-commentary anywhere in the sheet ------------
      # Removes rows of notes or help text left anywhere in the sheet that match
      # no string in .instruction_strings, e.g., a footer reading "IMPORTANT
      # GENERAL INFORMATION [REMOVE WHEN SUBMITTING]...". Pass 1 only looks at
      # row 1. detect_commentary_rows() holds the rule: a row goes when it fills
      # far fewer cells than a typical row (the median over the top half of the
      # rows) and has a cell of 40 characters or more.
      #
      # The pass only runs on a sheet with 5 to 200 rows. The upper limit keeps
      # it off time series sheets, which can have hundreds of thousands of rows.
      # Below 5 rows the median is unreliable.
      #
      # It runs after Pass 1, so a removed instruction row is not counted, and
      # before Pass 3, which removes the template's example rows. Removing them
      # first would change the row count and the typical fill, so a note under
      # them could be missed (e.g., on a vegetation sheet).
      commentary_mask <- detect_commentary_rows(df)
      if (any(commentary_mask)) {
        n_removed <- sum(commentary_mask)
        df <- df[!commentary_mask, , drop = FALSE]
        rownames(df) <- NULL

        stripped_rows[[length(stripped_rows) + 1]] <- srow(id, sname, "commentary", n_removed)

        if (verbose) {
          message(sprintf("  [strip] %s / %s - removed %d commentary row(s) (sparse + long-text)",
                          id, sname, n_removed))
        }
      }

      # --- Pass 3: the template's own rows, exact matches only ----------------
      # These are the template's example rows, the "..." rows under them and its
      # notes (template_rows.R). A row is removed only when every cell equals
      # the template's. phase_clean records each sheet that lost rows, and the
      # submitter is told about the example rows by the finding
      # TEMPLATE_EXAMPLE_ROWS_REMOVED.
      ex_mask <- .template_example_mask(df)
      if (any(ex_mask)) {
        n_removed <- sum(ex_mask)
        # The template's notes are counted separately; the submitter is told
        # about the template's example rows. The rows are named by the example
        # rows themselves, not by the "..." placeholders.
        kinds <- .tpl_reference()$kind[attr(ex_mask, "match")]
        n_notes <- sum(kinds == "note")
        detail <- .template_rows_label(df[which(ex_mask)[kinds == "example"], , drop = FALSE])
        df <- df[!ex_mask, , drop = FALSE]
        rownames(df) <- NULL
        file <- if (!is.null(group_files) && !is.na(group_files[sname]))
                  unname(group_files[sname]) else id
        multi <- if (!is.null(group_files)) sum(group_files == file, na.rm = TRUE) > 1L
                 else !was_bare && length(sheets) > 1L
        stripped_rows[[length(stripped_rows) + 1]] <- srow(id, sname, "template_example",
          n_removed, n_notes = n_notes, file = file, multi = multi,
          is_ts = isTRUE(.is_appendable_timeseries(df)), detail = detail)
        if (verbose) {
          message(sprintf("  [strip] %s / %s - removed %d row(s) that are the template's own (%d note(s); %s)",
                          id, sname, n_removed, n_notes, detail))
        }
      }

      attr(df, "mebr_template_stripped") <- TRUE
      sheets[[sname]] <- df
      # A sheet that held only the template's example rows is left out, as an
      # empty sheet is at load, when it is not one of the sheets the template
      # names. A timeseries sheet is an example: it is found by its columns, not
      # its name. This prevents the template's 'Raw time series' sheet, left
      # beside a logger file, from adding an empty timeseries sheet. A sheet
      # named for its role stays, with no rows, as a sheet holding only the
      # instruction row always has. The last sheet of a file or file group
      # stays, so it still makes its dataset.
      if (!nrow(df) && any(ex_mask) && !was_bare && length(sheets) > 1L &&
          !toupper(trimws(sname)) %in% .ROLE_SHEETS_BY_NAME) {
        sheets[[sname]] <- NULL
        if (verbose)
          message(sprintf("  [strip] %s / %s - nothing left but the template's rows; sheet left out",
                          id, sname))
      }
    }

    # Write back
    if (was_bare) {
      data_list[[id]] <- sheets[[1]]
    } else {
      data_list[[id]] <- sheets
    }
  }

  # Update the object
  if (is_norm) {
    norm$data <- data_list
  } else {
    norm <- data_list
  }

  # Build summary
  stripped_df <- if (length(stripped_rows) > 0) {
    do.call(rbind, stripped_rows)
  } else {
    srow(character(0), character(0), character(0), integer(0),
         n_matches = integer(0), n_nona = integer(0), n_notes = integer(0),
         file = character(0), multi = logical(0), is_ts = logical(0),
         detail = character(0))
  }
  rownames(stripped_df) <- NULL

  if (verbose) {
    n <- nrow(stripped_df)
    n_ids <- length(unique(stripped_df$identifier))
    if (n == 0) {
      message("  [strip] No instruction rows detected.")
    } else {
      message(sprintf("  [strip] Done: %d sheet(s) across %d dataset(s) stripped.",
                      n, n_ids))
    }
  }

  attr(norm, "stripped") <- stripped_df
  norm
}
