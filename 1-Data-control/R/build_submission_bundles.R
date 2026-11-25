# =============================================================================
# build_submission_bundles.R
#
# For each PASS dataset in an export, create a `submission/` subfolder holding
# copies of the curator-facing files a submitter actually needs:
#     <id>-report.pdf        the validation report
#     <id>_for_review.xlsx   the annotated as-submitted workbook
#     <id>-BEXIS.zip         the encrypted archive BEXIS ingests
#     <id>-source.<ext>      the input file the pipeline consumed, when
#                            `source_paths` is supplied. BEXIS publishes this
#                            next to the report, so the bundle carries the data
#                            the report was computed from. It is the input as
#                            handed to the pipeline, which may include curator
#                            edits - not necessarily the submitter's original.
#     <id>-source-<TYPE>.<ext>
#                            a dataset split across several input files gets one
#                            copy per file (see .source_files_for_id).
#     csv/<id>-<sheet>.csv   the canonical per-sheet CSVs. BEXIS publishes these
#                            for direct download, so the processed data is
#                            readable without decrypting the BEXIS archive and
#                            without falling back to the unprocessed source.
#
# The full export (the RDS, the transformations log, the figures) is left
# untouched, and running this code again overwrites the copies it made before.
# The zip is a compressed, then encrypted RDS, so it stays small. The CSVs are
# not small for a big timeseries: they are copies of the assembled data, so the
# bundle roughly doubles that dataset's size on disk.
#
# Usage:
# The functions are internal: load mebr with devtools::load_all() or call them
# as mebr:::name. Sourcing this file alone is enough when no source_paths are
# given.
#   build_submission_bundles(pass_dir)                       # one .../PASS folder
#   build_submission_bundles(pass_dir, source_paths = paths) # + the input files
#   build_submission_tree(export_root)          # every .../PASS under a tree
# or from a shell, in a source checkout:
#   Rscript R/build_submission_bundles.R <pass_dir_or_export_root>
# =============================================================================

#' The input files that belong to one dataset id, grouped by the same rules the
#' loader uses.
#'
#' Mirrors `normalise_structure()`. A spreadsheet is a dataset of its own, named
#' by its file name without extension. A flat file (parquet, csv, tsv or txt)
#' named `<Type>_<Identifier>.<ext>` is loaded as sheet `Type` of dataset
#' `Identifier`, and so is a spreadsheet named for a role, e.g.,
#' `TIMESERIES_<id>.xlsx` (see `.joins_by_name()` in ingest.R). Matching only
#' the file name would miss these companion files. A dataset whose measurements
#' are in a separate TIMESERIES file would then get a bundle with only its
#' metadata, and nothing would show it, because the file named after the id
#' still matches.
#'
#' @return A data.frame(path, type) - `type` is NA for the basename match.
#' @keywords internal
#' @noRd
.source_files_for_id <- function(source_paths, id) {
  if (!length(source_paths)) return(data.frame(path = character(0), type = character(0)))
  base <- tools::file_path_sans_ext(basename(source_paths))
  ext  <- tolower(tools::file_ext(source_paths))
  # The loader reads a spreadsheet as a set of nested sheets. Only flat files
  # (parquet, csv, tsv, txt) and a spreadsheet named for a role follow the
  # <Type>_<Identifier> naming.
  flat <- ext == "parquet" | .joins_by_name(source_paths)
  type <- rep(NA_character_, length(source_paths))
  keep <- base == id
  for (i in which(flat & !keep)) {
    pos <- regexpr("_", base[i], fixed = TRUE)      # split at the first "_", as the loader does
    if (pos <= 0L) next
    t <- substring(base[i], 1L, pos - 1L)
    d <- substring(base[i], pos + 1L)
    if (nzchar(t) && identical(d, id)) { keep[i] <- TRUE; type[i] <- t }
  }
  data.frame(path = source_paths[keep], type = type[keep], stringsAsFactors = FALSE)
}

#' The names build_submission_bundle() gives the copied input files:
#' `<id>-source.<ext>` for the input named after the dataset id, and
#' `<id>-source-<TYPE>.<ext>` for a companion file. The report's abstract also
#' calls this function, so that it names exactly these files; a second copy of
#' the naming rule could silently drift out of step.
#' @param hit  A `.source_files_for_id()` result (data.frame(path, type)).
#' @keywords internal
#' @noRd
.bundled_source_names <- function(hit, id) {
  if (!nrow(hit)) return(character(0))
  vapply(seq_len(nrow(hit)), function(i) {
    stem <- if (is.na(hit$type[i])) paste0(id, "-source")
            else paste0(id, "-source-", hit$type[i])
    paste0(stem, ".", tools::file_ext(hit$path[i]))
  }, character(1))
}

#' Build the submission/ bundle for a single dataset folder.
#' @param dataset_dir   A .../PASS/<id> directory.
#' @param source_paths  Optional character vector of the pipeline's INPUT file
#'                      paths (e.g. `state$paths`). Every input file the dataset
#'                      is built from is copied in (see .source_files_for_id):
#'                      the id-named one as `<id>-source.<ext>`, any companion
#'                      as `<id>-source-<TYPE>.<ext>`. This is the input as
#'                      given to the pipeline, which BEXIS publishes alongside
#'                      the report; not necessarily the submitter's untouched
#'                      original.
#' @return list(id, copied = character, missing = character)
#' @noRd
build_submission_bundle <- function(dataset_dir, source_paths = character(0)) {
  id  <- basename(dataset_dir)
  src <- c(
    pdf  = file.path(dataset_dir, paste0(id, "-report.pdf")),
    xlsx = file.path(dataset_dir, paste0(id, "_for_review.xlsx")),
    zip  = file.path(dataset_dir, "data", paste0(id, "-BEXIS.zip")))
  sub <- file.path(dataset_dir, "submission")
  dir.create(sub, showWarnings = FALSE, recursive = TRUE)
  copied <- character(0); missing <- character(0)
  for (nm in names(src)) {
    f <- src[[nm]]
    if (file.exists(f)) {
      if (file.copy(f, file.path(sub, basename(f)), overwrite = TRUE))
        copied <- c(copied, basename(f))
      else missing <- c(missing, paste0(nm, " (copy failed)"))
    } else {
      missing <- c(missing, nm)
    }
  }
  # The canonical per-sheet CSVs are copied to submission/csv/. BEXIS publishes
  # them for direct download, so the processed data can be read without
  # decrypting the BEXIS archive or turning to the unprocessed source file. They
  # go in a folder of their own, so the top level of the bundle keeps only the
  # curator-facing files. The _README.txt in the data/ folder is not copied: its
  # paths describe the data/ layout and would point to the wrong places from
  # here.
  csv_src <- file.path(dataset_dir, "data", "csv")
  if (dir.exists(csv_src)) {
    csv_files <- list.files(csv_src, pattern = "[.]csv$", full.names = TRUE)
    if (length(csv_files)) {
      csv_dest <- file.path(sub, "csv")
      dir.create(csv_dest, showWarnings = FALSE, recursive = TRUE)
      for (f in csv_files) {
        if (file.copy(f, file.path(csv_dest, basename(f)), overwrite = TRUE))
          copied <- c(copied, file.path("csv", basename(f)))
        else missing <- c(missing, paste0("csv/", basename(f), " (copy failed)"))
      }
    } else {
      missing <- c(missing, "csv (no CSV files to copy)")
    }
  } else {
    missing <- c(missing, "csv (no data/csv folder)")
  }
  # Copy every input file the dataset was built from, including the companion
  # files of a dataset split across several files, so the bundle carries the
  # data the report was computed from.
  if (length(source_paths)) {
    hit <- .source_files_for_id(source_paths, id)
    if (nrow(hit)) {
      dest_names <- .bundled_source_names(hit, id)
      for (i in seq_len(nrow(hit))) {
        dest <- file.path(sub, dest_names[i])
        if (file.copy(hit$path[i], dest, overwrite = TRUE))
          copied <- c(copied, basename(dest))
        else missing <- c(missing, "source (copy failed)")
      }
    } else {
      missing <- c(missing, "source (no input file matched the id)")
    }
  }
  list(id = id, copied = copied, missing = missing)
}

#' A dataset folder is one that carries a `-report.pdf` or a `data/` subdir.
#' @keywords internal
#' @noRd
.is_dataset_dir <- function(d) {
  length(list.files(d, pattern = "-report[.]pdf$")) > 0L ||
    dir.exists(file.path(d, "data"))
}

#' Build submission/ bundles for every dataset under one PASS folder.
#' @param source_paths  See build_submission_bundle(); passed through.
#' @noRd
build_submission_bundles <- function(pass_dir, source_paths = character(0),
                                     verbose = TRUE) {
  ds <- list.dirs(pass_dir, recursive = FALSE, full.names = TRUE)
  ds <- ds[basename(ds) != "submission"]
  ds <- ds[vapply(ds, .is_dataset_dir, logical(1))]
  res <- lapply(ds, build_submission_bundle, source_paths = source_paths)
  if (verbose) {
    for (r in res)
      cat(sprintf("  %-30s copied %d file(s)%s\n", r$id, length(r$copied),
                  if (length(r$missing)) sprintf("  MISSING: %s",
                    paste(r$missing, collapse = ", ")) else ""))
  }
  invisible(res)
}

#' Walk an export root and build bundles under every `.../PASS` folder found.
#' @param source_paths  See build_submission_bundle(); passed through.
#' @noRd
build_submission_tree <- function(export_root, source_paths = character(0),
                                  verbose = TRUE) {
  pass_dirs <- list.dirs(export_root, recursive = TRUE, full.names = TRUE)
  pass_dirs <- pass_dirs[basename(pass_dirs) == "PASS"]
  if (!length(pass_dirs)) {
    if (verbose) cat("No PASS folders found under", export_root, "\n")
    return(invisible(list()))
  }
  out <- list()
  for (p in pass_dirs) {
    if (verbose) cat("PASS:", p, "\n")
    out[[p]] <- build_submission_bundles(p, source_paths = source_paths,
                                         verbose = verbose)
  }
  invisible(out)
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  if (!length(args)) stop("Usage: Rscript build_submission_bundles.R <pass_dir_or_export_root>")
  root <- args[[1]]
  if (basename(root) == "PASS") build_submission_bundles(root) else build_submission_tree(root)
}
