# =============================================================================
# run_info.R
#
# Writes a `_RUN_INFO.txt` stamp into a run's output folder: the mebr version, a
# timestamp, the input and output paths, and a table with the verdict and the
# BEXIS export outcome of each dataset. This records where the output came from:
# given an output folder, a curator can see which version produced it and what
# is still pending, without re-running anything. There is one stamp per batch
# output folder.
#
# An encrypted archive cannot be written above about 2 GB (the long-vector limit
# of openssl's aes_cbc_encrypt). That case is shown as export = "PENDING(>2GB
# encryption)" instead of as a failure, so the stamp tells a dataset that was
# fully processed and only owes its encrypted archive apart from a genuine
# error. The PENDING rows are the ones to export again.
#
# =============================================================================


# The version comes first from the installed package's DESCRIPTION, via
# packageVersion("mebr"). The git-describe logic below is only a fallback for
# running from an uninstalled working tree, and only there is "-dirty" appended.
# Uncommitted changes to a file named run_pipeline.R do not mark a run as
# "-dirty". This was meant for a per-machine entry point, but the match is on
# the base name, so in this package it covers R/run_pipeline.R, the source of
# run_pipeline().
.PIPELINE_LOCAL_CONFIG <- c("run_pipeline.R")

#' Turn the verdict looked up for a dataset id into a display string: a missing,
#' empty or NA verdict becomes "UNKNOWN". write_run_info() and
#' write_validate_summary() both use it, so the verdicts read the same in both.
#' @keywords internal
#' @noRd
.verdict_of <- function(verdicts, id) {
  v <- verdicts[[id]]
  if (is.null(v) || length(v) == 0L || is.na(v)) "UNKNOWN" else as.character(v)
}

#' Version of a copy with no git history: a released snapshot contains a
#' `VERSION` file with the version it was made from.
#'
#' This cannot detect local edits the way git's `-dirty` can, so it is only a
#' fallback: a real git checkout answers from git and keeps that check.
#' @keywords internal
#' @noRd
.version_from_file <- function(repo_dir = ".") {
  f <- file.path(repo_dir, "VERSION")
  if (!file.exists(f)) return("unknown")
  v <- tryCatch(trimws(readLines(f, warn = FALSE)), error = function(e) character(0))
  v <- v[nzchar(v)]
  if (!length(v)) "unknown" else v[1L]
}

#' TRUE only when `repo_dir` is itself the root of a git repository.
#'
#' `git describe` also searches the parent folders, so a copy without git
#' history that sits inside another repository (e.g., a recipient who put the
#' pipeline into their own project) would describe that other repository and
#' stamp its version instead of ours. Checking that `git rev-parse
#' --show-toplevel` equals `repo_dir` means git is trusted only when `repo_dir`
#' really is our checkout; otherwise the `VERSION` file is used. Both paths go
#' through normalizePath so that differences in separators or casing do not
#' cause a false mismatch.
#' @keywords internal
#' @noRd
.git_root_is <- function(repo_dir) {
  top <- tryCatch(
    suppressWarnings(system2("git", c("-C", shQuote(repo_dir),
                                      "rev-parse", "--show-toplevel"),
                             stdout = TRUE, stderr = FALSE)),
    error = function(e) character(0))
  if (!(length(top) >= 1L && nzchar(top[1L]))) return(FALSE)
  norm <- function(p) tryCatch(normalizePath(p, winslash = "/", mustWork = FALSE),
                               error = function(e) NA_character_)
  identical(norm(top[1L]), norm(repo_dir))
}

#' Pipeline version string: the installed package's version, or else from git
#' (e.g., "v0.5.0-19-g1517ed5").
#'
#' In the git-describe fallback, "-dirty" is appended only when there are
#' uncommitted changes to files other than .PIPELINE_LOCAL_CONFIG. A version
#' without "-dirty" therefore means exactly the committed code, and "-dirty"
#' means the run used uncommitted code that the hash does not capture (not just
#' a local entry point that differs per machine).
#'
#' @param repo_dir  Path to the pipeline git repo. Defaults to ".", the working
#'                  directory.
#' @return Single-element character. Falls back to a shipped `VERSION` file and
#'         then to "unknown" when repo_dir is not itself a git repo (git absent,
#'         no .git, or only an ANCESTOR is a repo - e.g. a packaged copy dropped
#'         into someone else's project), so the stamp degrades gracefully and
#'         never reports a neighbouring repo's version as ours.
#' @noRd
.pipeline_version <- function(repo_dir = ".") {
  # Installed package: the DESCRIPTION version is authoritative and avoids any
  # dependence on a git checkout being present.
  pv <- tryCatch(as.character(utils::packageVersion("mebr")), error = function(e) NA_character_)
  if (!is.na(pv)) return(pv)
  if (!.git_root_is(repo_dir)) return(.version_from_file(repo_dir))

  git <- function(args) tryCatch(
    suppressWarnings(system2("git", c("-C", shQuote(repo_dir), args),
                             stdout = TRUE, stderr = FALSE)),
    error = function(e) character(0))

  v <- git(c("describe", "--tags", "--always"))   # no --dirty here
  if (!(length(v) >= 1L && nzchar(v[1L]))) return(.version_from_file(repo_dir))
  v <- v[1L]

  # Checkout fallback only: append -dirty for uncommitted code, ignoring the
  # local-config files.
  status <- git(c("status", "--porcelain"))
  if (length(status)) {
    paths <- trimws(substring(status, 4L))      # strip the 2-char XY + space
    paths <- paths[nzchar(paths)]
    if (any(!(basename(paths) %in% .PIPELINE_LOCAL_CONFIG))) {
      v <- paste0(v, "-dirty")
    }
  }
  v
}


#' Nearest git tag, for a clean run-folder label.
#'
#' Uses `git describe --tags --abbrev=0`, so the result is just the tag (e.g.,
#' "v0.7.6"), without `-dirty` or an `-N-gHASH` suffix, which would make untidy
#' folder names that keep changing. `_RUN_INFO.txt` gets its version from
#' `.pipeline_version()`: the installed package version, or, in an uninstalled
#' checkout, the exact git version (with `-dirty` or the commit count). The tag
#' here is read from git even when the package is installed. Returns "" when
#' there is no tag, or git or the repository is unavailable, and the folder name
#' is then just the date.
#'
#' @param repo_dir  Repo dir (default "."; see .pipeline_version).
#' @noRd
.pipeline_tag <- function(repo_dir = ".") {
  # Same ancestor-repo guard as .pipeline_version: a git-less copy inside another
  # repo must fall back to a date-only folder, not name it after that repo's tag.
  if (!.git_root_is(repo_dir)) return("")
  v <- tryCatch(
    suppressWarnings(system2("git", c("-C", shQuote(repo_dir),
                                      "describe", "--tags", "--abbrev=0"),
                             stdout = TRUE, stderr = FALSE)),
    error = function(e) character(0))
  if (length(v) >= 1L && nzchar(v[1L])) v[1L] else ""
}

#' Run-folder basename: `"<date>_<tag>"` (or just `"<date>"` when there is no
#' tag). Date first so folders sort chronologically and the existing
#' date-prefix run-finder (`latest_run_dirs`) keeps working unchanged.
#' @noRd
.run_tag <- function(date = format(Sys.time(), "%Y-%m-%d"),
                     tag  = .pipeline_tag()) {
  if (nzchar(tag)) paste0(date, "_", tag) else date
}

#' Resolve one run-folder name that is free in every directory of `batch_dirs`,
#' adding `-2`, `-3`, ... until it is, so that every batch of a `run_batches()`
#' or `run_dirs()` call lands in an identically named folder. This prevents each
#' batch from resolving its own suffix, which gave mismatched suffixes within
#' one run.
#'
#' @param batch_dirs  The per-batch output roots (e.g. .../output/<batch>).
#' @param base_name   The desired run-folder basename (default `.run_tag()`).
#' @noRd
.resolve_shared_run_tag <- function(batch_dirs, base_name = .run_tag()) {
  free_all <- function(name) all(vapply(batch_dirs, function(bd) {
    p <- file.path(bd, name)
    !dir.exists(p) || length(list.files(p, all.files = TRUE, no.. = TRUE)) == 0L
  }, logical(1)))
  if (free_all(base_name)) return(base_name)
  i <- 2L
  repeat { n <- sprintf("%s-%d", base_name, i); if (free_all(n)) return(n); i <- i + 1L }
}

#' Per-run output sub-folder: `<base>/<date>_<tag>`.
#'
#' Each run lands in its own folder, so a re-run never merges into the results
#' of an earlier run. The date and version in the name mark the run for a human
#' reader, alongside the _RUN_INFO.txt stamp inside the folder, and archiving a
#' run is just moving one folder.
#'
#' When `run_batches()` or `run_dirs()` has already chosen one shared run tag
#' for the whole call, it passes the tag as `run_tag`, through `mdb_config()`.
#' This function uses it as it is, so every batch gets the same folder name.
#' Otherwise, in a standalone run, it builds `<date>_<tag>` itself and adds the
#' next free `-2`, `-3`, ... suffix if that folder already has content. It does
#' not create the directory; the caller does. No environment variable is read.
#'
#' @param base     The batch output root (e.g. .../output/5_Ready).
#' @param run_tag  Optional caller-supplied folder name (see above); `NULL`
#'   builds the dated name.
#' @return Path to the run's output folder.
#' @noRd
.dated_output_dir <- function(base, run_tag = NULL) {
  is_free <- function(p) {
    !dir.exists(p) ||
      length(list.files(p, all.files = TRUE, no.. = TRUE)) == 0L
  }
  if (!is.null(run_tag) && nzchar(run_tag)) {
    return(file.path(base, run_tag))  # one tag for the whole run, passed in
  }
  base_name <- .run_tag()
  d <- file.path(base, base_name)
  if (is_free(d)) return(d)
  i <- 2L
  repeat {
    d2 <- file.path(base, sprintf("%s-%d", base_name, i))
    if (is_free(d2)) return(d2)
    i <- i + 1L
  }
}


#' Render the per-dataset export outcome for the stamp.
#' @keywords internal
#' @noRd
.run_info_export_status <- function(ex) {
  if (is.null(ex)) return("--")
  if (isTRUE(ex$success)) return("OK")
  err <- if (!is.null(ex$error)) as.character(ex$error)[1L] else "unknown"
  # The encryption ceiling (above about 2 GB) is a known, separate state: the
  # data is processed and only the encrypted archive is owed. It is flagged as
  # PENDING, not FAIL.
  #
  # The pattern below depends on the messages in export_bexis.R. "encryption
  # ceiling" is the fixed phrase in the oversize stop() of the
  # compress-then-encrypt step. "long vector", "serialize" and "too large" are
  # for the earlier saveRDS() step, where a very large object can fail before
  # the ceiling check. Keep the pattern in sync if either message changes.
  # Otherwise PENDING can silently become FAIL, as when the old pattern looked
  # for a formatted "2 GB" number, which the reworded message contains only when
  # the size happens to round to a number ending in "2 GB".
  if (grepl("too large|long vector|serialize|encryption ceiling|aes_cbc",
            err, ignore.case = TRUE)) {
    return("PENDING(>2GB encryption)")
  }
  paste0("FAIL: ", substr(err, 1L, 50L))
}


#' Write an early "STARTED" stamp into `output_dir`, before any data is touched.
#'
#' It records the version and the start time when a run begins. If the run
#' crashes before write_run_info() can write the full stamp, the output folder
#' still says which version was running. write_run_info() overwrites it with the
#' full "COMPLETE" stamp, including the per-dataset table, when the run
#' finishes. A leftover file with STATUS: STARTED therefore means the run did
#' not finish.
#'
#' @param output_dir  Run output directory (where the stamp is written).
#' @param data_dir    Input DATA_DIR, recorded for provenance.
#' @param version     Pipeline version; resolved by .pipeline_version() when
#'   NULL (installed package version first, git as a fallback).
#' @param repo_dir    Repo dir for version resolution (see .pipeline_version).
#' @return The path written (invisibly).
#' @noRd
write_run_info_start <- function(output_dir, data_dir = NA_character_,
                                 version = NULL, repo_dir = ".") {
  if (is.null(version)) version <- .pipeline_version(repo_dir)
  lines <- c(
    "MDB run info",
    strrep("=", 64),
    "STATUS            : STARTED  (run did NOT finish if this is the only content)",
    sprintf("Started           : %s", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
    sprintf("mebr version      : %s", version),
    sprintf("Input  (DATA_DIR) : %s", data_dir),
    sprintf("Output            : %s",
            tryCatch(normalizePath(output_dir, mustWork = FALSE),
                     error = function(e) output_dir))
  )
  path <- file.path(output_dir, "_RUN_INFO.txt")
  writeLines(lines, path)
  message(sprintf("  [run-info] %s  (version %s, STARTED)", path, version))
  invisible(path)
}


#' Write `_RUN_INFO.txt` into `output_dir`.
#'
#' @param output_dir  Run output directory (where the stamp is written).
#' @param ids         Full dataset id set. Defaults to the union of the
#'                    `verdicts` / `exports` names (pass `names(assembled)` to
#'                    include datasets rejected before export).
#' @param verdicts    Named character vector id -> PASS / FAIL / REJECTED / UNKNOWN.
#' @param exports     Named list id -> list(success, error) (from export_bexis).
#' @param data_dir    Input DATA_DIR, recorded for provenance.
#' @param version     Pipeline version; resolved by .pipeline_version() when
#'   NULL (installed package version first, git as a fallback).
#' @param repo_dir    Repo dir for version resolution (see .pipeline_version).
#' @return The path written (invisibly).
#' @noRd
write_run_info <- function(output_dir, ids = NULL, verdicts = NULL,
                           exports = NULL, data_dir = NA_character_,
                           version = NULL, repo_dir = ".") {
  if (is.null(version)) version <- .pipeline_version(repo_dir)
  if (is.null(ids)) ids <- unique(c(names(verdicts), names(exports)))
  ids <- ids[!is.na(ids) & nzchar(ids)]
  ids <- sort(ids)

  status <- data.frame(
    dataset = ids,
    verdict = vapply(ids, function(id) .verdict_of(verdicts, id), character(1)),
    export  = vapply(ids, function(id) .run_info_export_status(exports[[id]]),
                     character(1)),
    stringsAsFactors = FALSE, row.names = NULL
  )

  n_pending <- sum(grepl("PENDING", status$export))

  # Wall time: the run's start time is read from the STARTED stamp that
  # write_run_info_start() wrote and that this write is about to overwrite, and
  # the elapsed time is reported. It is wall-clock time, so it includes any time
  # the machine was asleep or hibernating during the run. Without a STARTED
  # stamp, the Started line shows "(not recorded)" and the Wall time line is
  # left out.
  now       <- Sys.time()
  completed <- format(now, "%Y-%m-%d %H:%M:%S")
  started   <- NA_character_
  prior     <- file.path(output_dir, "_RUN_INFO.txt")
  if (file.exists(prior)) {
    sl <- grep("^Started\\s*:", readLines(prior, warn = FALSE), value = TRUE)
    if (length(sl)) started <- trimws(sub("^Started\\s*:", "", sl[1]))
  }
  st <- if (!is.na(started))
    suppressWarnings(as.POSIXct(started, format = "%Y-%m-%d %H:%M:%S")) else NA
  wall_line <- NULL
  if (!is.na(st)) {
    mins <- as.numeric(difftime(now, st, units = "mins"))
    wall_line <- if (mins >= 60)
      sprintf("Wall time         : %.1f min (%.2f h)", mins, mins / 60)
    else
      sprintf("Wall time         : %.1f min", mins)
  }

  # The stamp travels with the data, so it says what made it. "Packaged" only
  # when an archive was built: a validate-only run has no exports, and a build
  # of the report and workbook only, or one where nothing passed, has exports
  # that were all skipped.
  packaged <- length(exports) > 0L &&
    any(vapply(exports, function(e) isTRUE(e$success), logical(1)))
  header <- c(
    "MDB run info",
    strrep("=", 64),
    sprintf("%s with mebr %s",
            if (packaged) "Checked and packaged" else "Checked", version),
    "STATUS            : COMPLETE",
    sprintf("Started           : %s",
            if (is.na(started)) "(not recorded)" else started),
    sprintf("Generated         : %s", completed),
    wall_line,
    sprintf("mebr version      : %s", version),
    sprintf("Input  (DATA_DIR) : %s", data_dir),
    sprintf("Output            : %s",
            tryCatch(normalizePath(output_dir, mustWork = FALSE),
                     error = function(e) output_dir)),
    sprintf("Datasets          : %d", nrow(status)),
    if (n_pending > 0L)
      sprintf("Encryption pending: %d dataset(s) over the 2GB encrypted-zip ceiling",
              n_pending) else NULL,
    "",
    "Per-dataset (export=PENDING => data processed, encrypted BEXIS zip not yet written):",
    strrep("-", 64)
  )
  tbl <- utils::capture.output(print(status, row.names = FALSE, right = FALSE))

  path <- file.path(output_dir, "_RUN_INFO.txt")
  writeLines(c(header, tbl), path)
  message(sprintf("  [run-info] %s  (version %s)", path, version))
  invisible(path)
}
