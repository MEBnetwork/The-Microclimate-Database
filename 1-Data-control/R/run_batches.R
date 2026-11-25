# =============================================================================
# run_batches.R
#
# Convenience drivers for running one or several submission folders through the
# pipeline. Each batch reads <root>/input/<name> and writes to
# <root>/output/<name>/<run-tag>/. The shared run-folder tag is threaded
# explicitly through mdb_config(run_tag=), so all batches in one invocation
# share a folder name with no environment variable involved.
# =============================================================================

#' Run one submission batch by folder name
#'
#' @param name Folder name under `<root>/input` (and `<root>/output`).
#' @param root Root of the per-batch input/output tree. Defaults to the
#'   `MDB_ROOT` environment variable, or the current working directory.
#' @param validate_only,reference_year,run_tag Passed through to [mdb_config()].
#' @return The pipeline `state`, invisibly, or `NULL` if the input folder is
#'   missing.
#' @export
run_batch <- function(name,
                      root = Sys.getenv("MDB_ROOT", unset = getwd()),
                      validate_only = FALSE,
                      reference_year = NULL,
                      run_tag = NULL) {
  inp <- file.path(root, "input",  name)
  out <- file.path(root, "output", name)
  if (!dir.exists(inp)) {
    message(sprintf("  [skip] input folder not found: %s", inp))
    return(invisible(NULL))
  }
  message("\n", strrep("#", 70))
  message("## BATCH: ", name)
  message(strrep("#", 70))
  cfg <- mdb_config(data_dir = inp, output_dir = out,
                    validate_only = validate_only, reference_year = reference_year,
                    run_tag = run_tag)
  invisible(run_pipeline(cfg))
}

#' Run several batches in sequence
#'
#' A failing batch is reported and skipped so the rest still run. All batches
#' share one run-folder tag and one reference year, so a run that crosses
#' midnight still lands every batch in an identically-named folder with the same
#' YEAR bound.
#'
#' @param names Character vector of batch folder names under `<root>/input`.
#' @param root Root of the input/output tree (see [run_batch()]).
#' @param validate_only Passed through to [mdb_config()].
#' @param reference_year Integer YEAR bound; `NULL` pins the calendar year now.
#' @param summarise If `TRUE` (default), build the cross-batch summary workbook
#'   after all batches finish.
#' @param summary_dir Directory for the summary workbook (default `root`).
#' @return `invisible(TRUE)`.
#' @export
run_batches <- function(names,
                        root = Sys.getenv("MDB_ROOT", unset = getwd()),
                        validate_only = FALSE,
                        reference_year = NULL,
                        summarise = TRUE,
                        summary_dir = root) {
  if (missing(names) || !length(names)) {
    stop("Provide `names`: one or more batch folder names under <root>/input.",
         call. = FALSE)
  }
  # One run-folder tag is chosen for the whole call and passed explicitly to
  # each batch, in mdb_config$run_tag, not through an environment variable, so
  # that every batch lands in a folder with the same name.
  run_tag <- .resolve_shared_run_tag(file.path(root, "output", names))
  message("Run folder (shared across batches): <batch>/", run_tag)

  # Pin one reference year for the whole invocation.
  if (is.null(reference_year)) {
    reference_year <- as.integer(format(Sys.Date(), "%Y"))
  }

  for (nm in names) {
    tryCatch(
      run_batch(nm, root = root, validate_only = validate_only,
                reference_year = reference_year, run_tag = run_tag),
      error = function(e)
        message(sprintf("\n## BATCH '%s' FAILED: %s\n", nm, conditionMessage(e)))
    )
  }
  message("\n", strrep("=", 70))
  message("All batches done.")
  message(strrep("=", 70))

  if (isTRUE(summarise)) {
    rds <- latest_run_dirs(names, root)
    if (length(rds)) {
      message("\nBuilding cross-batch summary ...")
      tryCatch(summarise_batches(rds, out_dir = summary_dir),
               error = function(e) message("  [summary] failed: ", conditionMessage(e)))
    }
  }
  invisible(TRUE)
}

#' Run several submission folders given by explicit path
#'
#' Like [run_batches()] but takes explicit folder (or single-file) paths
#' anywhere on disk, rather than names under a fixed `<root>/input`. Each input's
#' results go to `<output_dir>/<basename>/<run-tag>/`. All inputs share one
#' run-tag and one reference year; a failing input is reported and skipped.
#'
#' @param dirs Character vector of submission folder paths (each a folder of
#'   files, or a single file - see [mdb_config()]).
#' @param output_dir Parent output directory; each input gets its own sub-folder.
#' @param validate_only,reference_year Passed through to [mdb_config()].
#' @param summarise If `TRUE` (default), build the cross-batch summary after all
#'   inputs finish.
#' @param summary_dir Directory for the summary workbook (default `output_dir`).
#' @return `invisible(TRUE)`.
#' @export
run_dirs <- function(dirs,
                     output_dir,
                     validate_only = FALSE,
                     reference_year = NULL,
                     summarise = TRUE,
                     summary_dir = output_dir) {
  if (missing(dirs) || !length(dirs)) {
    stop("Provide `dirs`: one or more submission folder (or file) paths.",
         call. = FALSE)
  }
  if (missing(output_dir) || !is.character(output_dir) || length(output_dir) != 1 ||
      !nzchar(output_dir)) {
    stop("`output_dir` must be a single parent output directory.", call. = FALSE)
  }

  # make.unique disambiguates inputs that share a basename (e.g. two "data"
  # folders from different parents) so their outputs never collide.
  out_roots <- file.path(output_dir, make.unique(basename(dirs)))
  run_tag   <- .resolve_shared_run_tag(out_roots)
  message("Run folder (shared across inputs): <name>/", run_tag)

  if (is.null(reference_year)) {
    reference_year <- as.integer(format(Sys.Date(), "%Y"))
  }

  for (i in seq_along(dirs)) {
    tryCatch({
      message("\n", strrep("#", 70))
      message("## INPUT: ", dirs[i])
      message(strrep("#", 70))
      cfg <- mdb_config(data_dir = dirs[i], output_dir = out_roots[i],
                        validate_only = validate_only, reference_year = reference_year,
                        run_tag = run_tag)
      run_pipeline(cfg)
    }, error = function(e)
      message(sprintf("\n## INPUT '%s' FAILED: %s\n", dirs[i], conditionMessage(e))))
  }
  message("\n", strrep("=", 70))
  message("All inputs done.")
  message(strrep("=", 70))

  if (isTRUE(summarise)) {
    rds <- file.path(out_roots, run_tag)
    rds <- rds[dir.exists(rds)]
    if (length(rds)) {
      message("\nBuilding cross-batch summary ...")
      tryCatch(summarise_batches(rds, out_dir = summary_dir),
               error = function(e) message("  [summary] failed: ", conditionMessage(e)))
    }
  }
  invisible(TRUE)
}
