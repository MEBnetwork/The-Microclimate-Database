# =============================================================================
# render_report.R
#
# Renders the BEXIS PDF report from assembled data + validation results.
# Decoupled from Shiny: uses pre-generated PNGs from report_plots.R (so PNGs
# always exist even if the user hasn't visited every tab).
#
# Dependencies: rmarkdown, knitr
#
# Pipeline position:
#   ... → translate_errors.R → assemble_bexis.R → export_bexis.R →
#   report_plots.R → render_report.R
# =============================================================================

# Report-rendering deps (rmarkdown, knitr, kableExtra) are declared in
# DESCRIPTION Imports.


# =============================================================================
# Pandoc discovery
# =============================================================================
# When R is launched from RStudio, RSTUDIO_PANDOC is set automatically and
# rmarkdown::pandoc_available() finds pandoc. When R is launched from a shell or
# a scheduler (e.g., Rscript), the variable is absent. Pandoc is often not on
# the PATH either, so every render fails with "pandoc version 1.12.3 or higher
# is required and was not found".
#
# This function looks for pandoc on the PATH and in the usual install locations,
# and sets RSTUDIO_PANDOC to the first folder that has it. It does nothing when
# pandoc is already found.
.ensure_pandoc_env <- function() {
  if (nzchar(Sys.getenv("RSTUDIO_PANDOC"))) return(invisible())
  if (isTRUE(rmarkdown::pandoc_available())) return(invisible())
  # pandoc on PATH (the usual Linux / headless Shiny-server case): use its dir.
  on_path <- Sys.which("pandoc")
  if (nzchar(on_path)) {
    Sys.setenv(RSTUDIO_PANDOC = dirname(on_path))
    return(invisible())
  }
  candidates <- c(
    "C:/Program Files/RStudio/resources/app/bin/quarto/bin/tools",  # Windows RStudio
    "C:/Program Files/RStudio/bin/pandoc",
    "/opt/homebrew/bin",                                            # macOS
    "/usr/local/bin", "/usr/bin",                                   # Linux system
    "/usr/lib/rstudio-server/bin/quarto/bin/tools",                 # RStudio/Posit Server
    "/usr/lib/rstudio-server/bin/pandoc",
    "/usr/lib/rstudio/bin/quarto/bin/tools",
    "/usr/lib/rstudio/bin/pandoc"
  )
  for (dir in candidates) {
    exe <- if (.Platform$OS.type == "windows") {
      file.path(dir, "pandoc.exe")
    } else {
      file.path(dir, "pandoc")
    }
    if (file.exists(exe)) {
      Sys.setenv(RSTUDIO_PANDOC = dir)
      return(invisible())
    }
  }
  # Last resort: leave env untouched; pandoc_available() will still
  # return FALSE and the render will error-out with a clear message.
  invisible()
}
# This is called from .onLoad() (see mebr-package.R) rather than when the
# package is built, so that building the package has no side effects and
# parallel render workers that load mebr also find pandoc; loading the package
# may set RSTUDIO_PANDOC.


# -----------------------------------------------------------------------------
# Shared rendering helper (private)
# -----------------------------------------------------------------------------

#' Copy an Rmd template into work_dir and render it to pdf_path.
#'
#' This holds the steps that render_report() and render_rejection_report()
#' share. render_report() knits in plot_dir, next to the PNGs, and
#' render_rejection_report() knits in a temporary directory. The shared steps
#' are the check for a locked PDF on Windows, the TeX sandbox, the
#' rmarkdown::render() call and the check that the PDF exists afterwards.
#'
#' The caller creates work_dir and, for a temporary directory, removes it
#' afterwards. This function only removes the copy of the Rmd that it puts in
#' work_dir.
#'
#' @param rmd_path      Source path of the .Rmd template.
#' @param work_dir      Knit working directory. Must already exist.
#' @param pdf_path      Final PDF output path (already normalised).
#' @param params        Named list of params for rmarkdown::render.
#' @param output_format rmarkdown output_format object (allows callers to
#'                      pass dev = "png" for the report path, defaults plain).
#' @param quiet         Suppress rmarkdown output.
#' @return Invisible NULL on success; throws on any failure.
#' @noRd
.render_rmd_safely <- function(rmd_path, work_dir, pdf_path, params,
                               output_format = NULL, quiet = TRUE) {

  if (!file.exists(rmd_path)) {
    stop(sprintf("Rmd template not found: %s", rmd_path))
  }
  if (!dir.exists(work_dir)) {
    stop(sprintf("Work directory does not exist: %s", work_dir))
  }

  # Copy the Rmd into work_dir (knit_root_dir); clean up on exit. The template's
  # helper functions come from the package namespace (injected into the knit
  # environment below), so nothing needs to be staged next to the Rmd.
  rmd_dest <- file.path(work_dir, basename(rmd_path))
  if (!file.copy(rmd_path, rmd_dest, overwrite = TRUE)) {
    stop(sprintf("Failed to copy Rmd template to '%s' - check write permissions",
                 work_dir))
  }
  on.exit(unlink(rmd_dest), add = TRUE)

  # On Windows, a PDF that is open in a viewer is locked exclusively. Without
  # this check, xdvipdfmx finishes compiling but cannot write the file, and
  # gives a misleading fatal error that does not say why. Opening the file with
  # "r+b" before the render detects the lock.
  if (file.exists(pdf_path)) {
    test_con <- tryCatch(file(pdf_path, open = "r+b"), error = function(e) NULL)
    if (is.null(test_con)) {
      stop(sprintf("Output PDF is locked (close your PDF viewer): %s",
                   pdf_path))
    }
    close(test_con)
  }

  if (is.null(output_format)) {
    output_format <- rmarkdown::pdf_document(latex_engine = "xelatex")
  }
  # Evaluate the template in an environment that has every pipeline function in
  # scope: parent = globalenv() so attached packages (ggplot2, kableExtra, ...)
  # resolve as usual on the search path, then inject the package namespace so the
  # template's internal helpers (any_critical_error, build_error_table, ...)
  # resolve too - without staging source files next to the template.
  knit_env <- new.env(parent = globalenv())
  .ns <- topenv(environment())
  if (isNamespace(.ns)) list2env(as.list(.ns, all.names = TRUE), envir = knit_env)

  # This sandboxes the TeX engine for the duration of the render. Submitter text
  # (e.g., author names, sheet names) reaches xelatex through the template, and
  # a plain \input{...} or \write18{...} in that text would otherwise let a
  # crafted submission read arbitrary files or run shell commands on the host.
  # The variable openin_any=p limits TeX file reads to the working tree,
  # openout_any=p does the same for writes, and shell_escape=f disables \write18
  # entirely. These are kpathsea variables that TeX reads from the environment,
  # so they apply whatever latex_engine is set in output_format.
  #
  # TEXMFOUTPUT has to be set together with openin_any=p. In that mode TeX
  # refuses to read any absolute path outside TEXMFOUTPUT, and rmarkdown gives
  # xelatex the absolute path of the generated .tex file. Without TEXMFOUTPUT,
  # every render failed with "Not reading from <...>.tex (openin_any = p)",
  # which left a .tex file and no PDF. Because the pipeline deliberately
  # continues after a failed render, the run still reported success although no
  # report had been written. TEXMFOUTPUT names only our own render tree, so the
  # confinement still applies everywhere else.
  .tex_out <- tryCatch(normalizePath(dirname(pdf_path), mustWork = FALSE),
                       error = function(e) dirname(pdf_path))
  .tex_guard <- c(openin_any = "p", openout_any = "p", shell_escape = "f",
                  TEXMFOUTPUT = .tex_out)
  .tex_prev  <- Sys.getenv(names(.tex_guard), names = TRUE, unset = NA)
  do.call(Sys.setenv, as.list(.tex_guard))
  on.exit({
    set <- .tex_prev[!is.na(.tex_prev)]
    if (length(set)) do.call(Sys.setenv, as.list(set))
    unset <- names(.tex_prev)[is.na(.tex_prev)]
    if (length(unset)) Sys.unsetenv(unset)
  }, add = TRUE)

  rmarkdown::render(
    input         = rmd_dest,
    output_file   = pdf_path,
    output_format = output_format,
    params        = params,
    envir         = knit_env,
    knit_root_dir = normalizePath(work_dir),
    quiet         = quiet
  )

  # rmarkdown::render() does not always error on xelatex failure; verify
  # explicitly so the result$success flag is reliable.
  if (!file.exists(pdf_path)) {
    stop("rmarkdown::render completed but PDF not found at expected path")
  }
  invisible(NULL)
}


#' Render the PDF report for a single dataset.
#'
#' Copies the Rmd template into the plot directory (where PNGs live),
#' renders it with the assembled data and validation results, and writes
#' the PDF to \code{output_dir}.
#'
#' @param data_list   Assembled data from \code{assemble_bexis()} (one dataset).
#' @param identifier  Dataset identifier (for filename and messages).
#' @param plot_dir    Directory containing the PNGs from \code{generate_report_plots()}.
#' @param report      Report object from \code{translate_errors()$report}.
#' @param errors      L.ERRORS object from \code{translate_errors()$L.ERRORS}.
#' @param hash        SHA-256 hash string from \code{export_bexis()$hash}.
#' @param geo_notes   Character vector of geolocation advisory notes, as
#'                    returned by \code{translate_errors()$notes}. If NULL or
#'                    empty, the PDF's "Geolocation advisories" section is
#'                    omitted.
#' @param transformations  Optional data.frame of per-dataset transformation
#'                    records (Section 5). Default: empty data.frame.
#' @param export_failed_reason  Optional character scalar. When non-NULL and
#'                    non-empty, the PDF renders a first-page red banner
#'                    explaining that the BEXIS intake zip could not be
#'                    produced (e.g. serialize ceiling hit, encryption
#'                    failure). Validation content renders normally below.
#'                    Default NULL = banner omitted.
#' @param geo_status  Whether the location checks ran ("ran", "error", "none",
#'                    "partial"; see \code{.geo_check_status()}). Section 7 says
#'                    the coordinates passed every location check only when they
#'                    ran. Default NA = not known, worded as before.
#' @param geo_not_run The location checks that could not be run
#'                    (\code{.geo_checks_not_run()}), which section 7 names
#'                    when \code{geo_status} is "partial".
#' @param package_built FALSE when no submission package was asked for with
#'                    this report, so a passing report does not tell its reader
#'                    to send the folder. Default NA = not known.
#' @param contact     The MDB team's address the report points to. Default
#'                    \code{.mdb_contact()}, evaluated in the calling process;
#'                    a parallel batch resolves it before dispatch instead (see
#'                    render_report_batch), since its workers never see the
#'                    caller's options.
#' @param in_app      TRUE when the submission app built this report: it then
#'                    describes the app's download (the report, the workbook
#'                    and, for a package, the rest of it) rather than a run's
#'                    output folder, and does not call itself a report made
#'                    outside the app. Default FALSE (see .mdb_submitter_app()).
#' @param output_dir  Directory for the output PDF. Defaults to \code{plot_dir}.
#' @param rmd_path    Path to the Rmd template. Default: \code{"pipeline_report.Rmd"}
#'                    (looked up relative to the working directory).
#' @param quiet       Suppress rmarkdown output (default TRUE).
#'
#' @return A list with:
#'   \item{identifier}{Dataset identifier.}
#'   \item{pdf_path}{Path to the rendered PDF, or NA on failure.}
#'   \item{success}{Logical.}
#'   \item{error}{Error message if failed, NULL otherwise.}
#' @noRd
render_report <- function(data_list,
                          identifier,
                          plot_dir,
                          report,
                          errors,
                          hash,
                          geo_notes            = NULL,
                          transformations      = NULL,
                          export_failed_reason = NULL,
                          source_files         = NULL,
                          submitter_confirmations = NULL,
                          geo_status           = NA_character_,
                          geo_not_run          = character(0),
                          package_built        = NA,
                          contact              = .mdb_contact(),
                          in_app               = FALSE,
                          output_dir           = plot_dir,
                          rmd_path             = "pipeline_report.Rmd",
                          quiet                = TRUE) {
  
  result <- list(
    identifier = identifier,
    pdf_path   = NA_character_,
    success    = FALSE,
    error      = NULL
  )
  
  tryCatch({
    if (!dir.exists(plot_dir)) {
      stop(sprintf("Plot directory does not exist: %s", plot_dir))
    }
    if (!dir.exists(output_dir) && !dir.create(output_dir, recursive = TRUE)) {
      stop(sprintf("Failed to create output directory: %s", output_dir))
    }

    pdf_path <- normalizePath(
      file.path(output_dir, paste0(identifier, "-report.pdf")),
      mustWork = FALSE
    )

    # The number of timeseries is the number of distinct RAW_DATA_IDENTIFIER
    # values (one per sensor stream). It is counted here, while the TIMESERIES
    # sheet is still present, because that sheet is dropped from the params
    # below. The abstract receives the count instead of re-reading a sheet that
    # can be several GB.
    n_timeseries <- if (is.list(data_list) &&
                        !is.null(data_list$TIMESERIES) &&
                        "RAW_DATA_IDENTIFIER" %in% names(data_list$TIMESERIES)) {
      length(unique(data_list$TIMESERIES$RAW_DATA_IDENTIFIER))
    } else NA_integer_

    .render_rmd_safely(
      rmd_path = rmd_path,
      work_dir = plot_dir,                     # knit alongside PNGs
      pdf_path = pdf_path,
      params = list(
        # The TIMESERIES sheet (several GB for the largest datasets) is left out
        # of the params given to knitr. The report template and its helpers
        # (build_dataset_title, build_abstract_tail, .detect_aux_data) only read
        # the METADATA and PEOPLE sheets and the small vegetation and species
        # sheets, never the timeseries measurements, because the plots are
        # already rendered as PNGs. Passing a sheet of 40 to 83 million rows
        # into the knit environment took minutes per dataset and caused the
        # render failures for data above 2 GB. The report is identical either
        # way.
        DF                   = if (is.list(data_list))
                                 data_list[setdiff(names(data_list), "TIMESERIES")]
                               else data_list,
        n_timeseries         = n_timeseries,
        source_files         = if (is.null(source_files)) character(0)
                                else as.character(source_files),
        hash                 = hash,
        ERRORS               = errors,
        report               = report,
        identifier           = identifier,
        geo_notes            = if (is.null(geo_notes)) character(0) else geo_notes,
        transformations      = if (is.null(transformations)) data.frame()
                                else transformations,
        export_failed_reason = if (is.null(export_failed_reason)) NA_character_
                                else as.character(export_failed_reason),
        submitter_confirmations = if (is.null(submitter_confirmations)) list()
                                else submitter_confirmations,
        geo_status           = if (length(geo_status) == 1L) as.character(geo_status)
                               else NA_character_,
        geo_not_run          = as.character(geo_not_run %||% character(0)),
        package_built       = if (length(package_built) == 1L) as.logical(package_built)
                               else NA,
        contact              = if (.mdb_contact_ok(contact)) contact
                               else .mdb_contact(),
        in_app               = isTRUE(in_app)
      ),
      output_format = rmarkdown::pdf_document(
        latex_engine = "xelatex",   # Unicode (e.g. Lithuanian chars)
        dev          = "png"
      ),
      quiet = quiet
    )

    result$pdf_path <- pdf_path
    result$success  <- TRUE

  }, error = function(e) {
    result$error <<- conditionMessage(e)
    warning(sprintf("render_report [%s]: %s", identifier, result$error))
  })

  result
}


# =============================================================================
# REJECTION RENDERING
# =============================================================================

# The entries of the app's record of answers that the PDF of a rejected file
# prints. These are the answers the submitter gave on the upload panel before
# the check. One is which copy of a sheet given twice was used (stage
# "choose_sheet_copy", .app_copy_record_entries). The other is what each file of
# an upload of several files is (topic "Files", .app_role_record_entries). A
# role chosen there can be what got the file rejected, e.g., people.csv chosen
# as the Species details sheet, then "Your file has no People sheet". Printing
# these entries keeps an answer from being in the app's record but missing from
# the PDF. No answer given after the check can reach a rejected file, because it
# is asked no question until it can be read.
#' @noRd
.rejection_record_entries <- function(confs) {
  Filter(function(e) is.list(e) && (identical(e[["stage"]], "choose_sheet_copy") ||
                                      identical(e[["topic"]], "Files")),
         confs %||% list())
}

#' Render a rejection PDF for a dataset that failed assembly.
#'
#' Mirrors \code{render_report()} in shape and return contract, but uses the
#' simpler \code{rejection_report.Rmd} template and works without a plot
#' directory or pre-rendered PNGs (the rejection PDF has no figures).
#'
#' Pipeline position: called from \code{render_report_batch()} when
#' \code{assembled[[id]]} is NULL and a \code{norm} argument was supplied.
#'
#' @param diagnostic  Output of \code{build_rejection_diagnostic()}: a list
#'                    with $identifier, $reason_codes, $reasons_curator,
#'                    $reasons_submitter, $sheets_present, etc.
#' @param output_dir  Directory for the output PDF. Created if it doesn't exist.
#' @param rmd_path    Path to the rejection Rmd template
#'                    (default: "rejection_report.Rmd").
#' @param quiet       Suppress rmarkdown output (default TRUE).
#' @param contact     The MDB team's address the report points to (default
#'                    \code{.mdb_contact()}).
#' @param in_app      TRUE when the submission app built it: the report then
#'                    speaks to the submitter (what stopped the file, what to
#'                    do, whom to contact) instead of carrying curator notes
#'                    and an email for a curator to forward. Default FALSE.
#' @param submitter_confirmations The app's record of answers, or NULL. Only
#'                    what a rejected file can carry is printed: which copy of
#'                    a sheet given twice was used, and what each file of an
#'                    upload of several files is (.rejection_record_entries).
#'
#' @return A list with the same shape as \code{render_report()}:
#'   \item{identifier}{Dataset identifier.}
#'   \item{pdf_path}{Path to the rendered PDF, or NA on failure.}
#'   \item{success}{Logical.}
#'   \item{error}{Error message if failed, NULL otherwise.}
#'   \item{rejected}{Always TRUE - flags this result as a rejection PDF, so
#'                   downstream summarisers can distinguish it from a normal
#'                   successful render.}
#'   \item{reason_codes}{Character vector of rejection reason codes copied
#'                       from the diagnostic (e.g.
#'                       c("missing_metadata", "missing_people")). Lets
#'                       downstream summarisers and the rejections manifest
#'                       report \emph{why} a dataset was rejected without
#'                       reopening the PDF.}
#' @noRd
render_rejection_report <- function(diagnostic,
                                    output_dir,
                                    rmd_path = "rejection_report.Rmd",
                                    quiet    = TRUE,
                                    contact  = .mdb_contact(),
                                    in_app   = FALSE,
                                    submitter_confirmations = NULL) {

  result <- list(
    identifier   = diagnostic$identifier,
    pdf_path     = NA_character_,
    success      = FALSE,
    error        = NULL,
    rejected     = TRUE,
    reason_codes = diagnostic$reason_codes
  )

  tryCatch({
    if (!dir.exists(output_dir) && !dir.create(output_dir, recursive = TRUE)) {
      stop(sprintf("Failed to create output directory: %s", output_dir))
    }

    # Rejection PDFs have no plots, so a tempdir is enough as the knit root.
    work_dir <- tempfile(pattern = paste0("rejection_", diagnostic$identifier, "_"))
    if (!dir.create(work_dir)) {
      stop(sprintf("Failed to create temp work dir: %s", work_dir))
    }
    on.exit(unlink(work_dir, recursive = TRUE), add = TRUE)

    pdf_path <- normalizePath(
      file.path(output_dir, paste0(diagnostic$identifier, "_REJECTED.pdf")),
      mustWork = FALSE
    )

    .render_rmd_safely(
      rmd_path = rmd_path,
      work_dir = work_dir,
      pdf_path = pdf_path,
      params   = list(diagnostic = diagnostic,
                      contact    = if (.mdb_contact_ok(contact)) contact
                                   else .mdb_contact(),
                      in_app     = isTRUE(in_app),
                      submitter_confirmations =
                        .rejection_record_entries(submitter_confirmations)),
      quiet    = quiet
    )

    result$pdf_path <- pdf_path
    result$success  <- TRUE

  }, error = function(e) {
    result$error <<- conditionMessage(e)
    warning(sprintf("render_rejection_report [%s]: %s",
                    diagnostic$identifier, result$error))
  })

  result
}


# =============================================================================
# PARALLEL RENDER DISPATCH (opt-in, base `parallel` PSOCK)
# =============================================================================
# Rendering the PDF of a dataset (rmarkdown, then xelatex) is the most expensive
# step per dataset. When MDB_PARALLEL_WORKERS is above 1, these renders (and the
# plot generation) are spread over PSOCK worker processes. A dataset with more
# than MDB_PARALLEL_MAX_ROWS timeseries rows (default 5,000,000) always runs in
# the main process, one at a time, so peak memory stays within about the number
# of workers times one small dataset. The default of one worker runs everything
# sequentially.

#' Resolve the report-parallel config from env (defaults: 1 worker = sequential).
#' @keywords internal
#' @noRd
.report_parallel_config <- function(workers = NULL, max_rows = NULL) {
  if (is.null(workers))
    workers <- suppressWarnings(as.integer(Sys.getenv("MDB_PARALLEL_WORKERS", "1")))
  if (is.null(max_rows))
    max_rows <- suppressWarnings(as.numeric(Sys.getenv("MDB_PARALLEL_MAX_ROWS", "5000000")))
  if (is.na(workers)  || workers  < 1L) workers  <- 1L
  if (is.na(max_rows) || max_rows < 0)  max_rows <- Inf
  cap <- tryCatch(parallel::detectCores() - 1L, error = function(e) 1L)
  if (is.na(cap) || cap < 1L) cap <- 1L
  list(workers = min(workers, cap), max_rows = max_rows)
}

#' Number of rows in the TIMESERIES sheet of one assembled dataset. The row
#' count drives memory use, so the size gate uses it.
#' @keywords internal
#' @noRd
.assembled_ts_rows <- function(data_list) {
  if (!is.list(data_list)) return(0)
  i <- grep("^TIMESERIES$", names(data_list), ignore.case = TRUE)
  if (!length(i)) return(0)
  ts <- data_list[[i[1]]]
  if (is.data.frame(ts)) nrow(ts) else 0
}

#' Start a PSOCK cluster whose workers have the package and pandoc ready.
#' Each worker loads the package namespace, so the job functions sent to it can
#' call the package's internal functions, and .onLoad() makes pandoc findable.
#' Stops with an error if a worker cannot load the package; the caller then
#' falls back to running sequentially.
#' @keywords internal
#' @noRd
.make_report_cluster <- function(n, wd = getwd(), log = "") {
  cl <- parallel::makeCluster(n, type = "PSOCK", outfile = log)
  ok <- tryCatch({
    pkg  <- utils::packageName(environment())   # this package's name
    libs <- .libPaths()                          # so workers find it wherever installed
    parallel::clusterExport(cl, c("pkg", "libs"), envir = environment())
    parallel::clusterEvalQ(cl, {
      .libPaths(libs)
      suppressMessages(suppressWarnings(loadNamespace(pkg)))
      exists("render_report", envir = asNamespace(pkg), mode = "function")
    })
  }, error = function(e) FALSE)
  if (!all(vapply(ok, isTRUE, logical(1)))) {
    parallel::stopCluster(cl)
    stop("PSOCK workers failed to load the package")
  }
  cl
}

#' Render one job. Runs in a worker or in the main process.
#' @keywords internal
#' @noRd
.render_one_job <- function(job, rmd_path, quiet) {
  render_report(
    data_list            = job$data_list,
    identifier           = job$identifier,
    plot_dir             = job$plot_dir,
    report               = job$report,
    errors               = job$errors,
    hash                 = job$hash,
    geo_notes            = job$geo_notes,
    transformations      = job$transformations,
    export_failed_reason = job$export_failed_reason,
    source_files         = job$source_files,
    submitter_confirmations = job$submitter_confirmations,
    geo_status           = job$geo_status %||% NA_character_,
    geo_not_run          = job$geo_not_run %||% character(0),
    package_built        = job$package_built %||% NA,
    contact              = job$contact,
    in_app               = isTRUE(job$in_app),
    output_dir           = job$output_dir,
    rmd_path             = rmd_path,
    quiet                = quiet)
}

#' Generate the plots for one dataset. Runs in a worker or in the main process.
#' @keywords internal
#' @noRd
.plot_one_job <- function(job) {
  generate_report_plots(job$data_list, job$plot_dir, job$identifier,
                        flags = job$flags)
}

#' Run a list of jobs with a size gate, in parallel where that is allowed. Used
#' by both the plot step and the render step.
#' A job whose TIMESERIES has more than max_rows rows runs in the main process,
#' one at a time, so that peak memory stays bounded. The other jobs go to a pool
#' of PSOCK workers when workers > 1. If the pool cannot be started or fails,
#' they run sequentially instead, so the batch always completes.
#' `run_fn(job, <run_args>)` does the work for one job, and every job must carry
#' $data_list, from which the size gate reads the row count. Returns the results
#' keyed by job id.
#' @keywords internal
#' @noRd
.dispatch_jobs <- function(jobs, run_fn, run_args, workers, max_rows, log_dir,
                           log_name = "_workers.log", label = "task") {
  out <- setNames(vector("list", length(jobs)), names(jobs))
  if (!length(jobs)) return(out)
  call_one <- function(j) do.call(run_fn, c(list(j), run_args))

  ts_rows   <- vapply(jobs, function(j) .assembled_ts_rows(j$data_list), numeric(1))
  large_ids <- names(jobs)[ts_rows >  max_rows]
  small_ids <- names(jobs)[ts_rows <= max_rows]

  for (id in large_ids) out[[id]] <- call_one(jobs[[id]])

  use_parallel <- workers > 1L && length(small_ids) > 1L &&
                  requireNamespace("parallel", quietly = TRUE)
  if (use_parallel) {
    nw  <- min(workers, length(small_ids))
    log <- file.path(log_dir, log_name)
    message(sprintf("  [parallel] %s: %d across %d worker(s)%s ...",
                    label, length(small_ids), nw,
                    if (length(large_ids))
                      sprintf("  (%d giant(s) sequential)", length(large_ids)) else ""))
    cl <- tryCatch(.make_report_cluster(nw, log = log), error = function(e) {
      warning(sprintf("cluster setup failed (%s) - sequential fallback",
                      conditionMessage(e))); NULL })
    if (is.null(cl)) {
      for (id in small_ids) out[[id]] <- call_one(jobs[[id]])
    } else {
      # Guarantee the cluster is torn down even if the dispatch (or its
      # sequential fallback) raises - otherwise worker processes leak.
      on.exit(try(parallel::stopCluster(cl), silent = TRUE), add = TRUE)
      # do.call passes run_args (e.g., rmd_path and quiet) on to parLapplyLB's
      # `...`. run_fn is a top-level function with a small environment, so the
      # large job list is not sent to the workers a second time through a
      # closure environment.
      res <- tryCatch(
        do.call(parallel::parLapplyLB,
                c(list(cl = cl, X = jobs[small_ids], fun = run_fn), run_args)),
        error = function(e) {
          warning(sprintf("parallel %s failed (%s) - sequential fallback",
                          label, conditionMessage(e)))
          lapply(jobs[small_ids], call_one)
        })
      names(res) <- small_ids
      for (id in small_ids) out[[id]] <- res[[id]]
    }
  } else {
    for (id in small_ids) out[[id]] <- call_one(jobs[[id]])
  }
  out
}

#' Render-job dispatch (thin wrapper over .dispatch_jobs).
#' @keywords internal
#' @noRd
.dispatch_renders <- function(jobs, rmd_path, quiet, workers, max_rows, log_dir) {
  .dispatch_jobs(jobs, .render_one_job, list(rmd_path = rmd_path, quiet = quiet),
                 workers, max_rows, log_dir,
                 log_name = "_render_workers.log", label = "render")
}


# =============================================================================
# BATCH RENDERING
# =============================================================================

#' TRUE when export_bexis_batch() left out a dataset's archive on purpose, as
#' opposed to failing to build it. That happens when the verdict is not PASS, or
#' when the build is of the report and the workbook only. The exporter sets
#' `skipped = TRUE` for these. An older result without that marker still counts
#' as skipped when its reason says "Skipped:".
#' @noRd
.export_skipped <- function(exp) {
  if (is.null(exp) || isTRUE(exp$success)) return(FALSE)
  if (isTRUE(exp$skipped)) return(TRUE)
  err <- tryCatch(as.character(exp$error), error = function(e) character(0))
  length(err) == 1L && !is.na(err) && startsWith(err, "Skipped:")
}

#' Whether the location checks ran on one dataset, judged from the results of
#' validate_geo_batch(). The value is "error" when the checks stopped with an
#' error, and validate_geo_batch() keeps only the message. It is "none" when no
#' sheet had both coordinate columns, so validate_geo() returns no checks. It is
#' "partial" when some checks could not be run: a check against a country
#' outline stopped with an error, and .geo_checks_not_run() lists which ones.
#' Otherwise it is "ran". NA when there is no result to go by.
#' @noRd
.geo_check_status <- function(geo_results, id) {
  if (is.null(geo_results) || is.null(id) || !id %in% names(geo_results))
    return(NA_character_)
  gr <- geo_results[[id]]
  if (is.list(gr) && !is.null(gr$error)) return("error")
  if (!length(gr)) return("none")
  if (length(.geo_checks_not_run(gr))) return("partial")
  "ran"
}

#' Render PDF reports for all datasets.
#'
#' Orchestrates \code{render_report()} across all assembled datasets,
#' pulling the matching report, errors, and hash for each.
#'
#' @param assembled       Named list from \code{assemble_bexis_batch()}.
#' @param plot_dirs       Named list of plot directories (one per identifier),
#'                        as returned by a batch \code{generate_report_plots()}
#'                        wrapper. Each directory must contain the PNGs.
#' @param batch_tr        Output of \code{translate_errors_batch()}.
#' @param export_results  Output of \code{export_bexis_batch()} (for hashes).
#' @param norm            Optional named list of per-dataset sheets (the same
#'                        object passed to \code{assemble_bexis_batch()}).
#'                        When supplied, datasets whose assembly returned NULL
#'                        get a per-dataset rejection PDF written via
#'                        \code{render_rejection_report()} instead of being
#'                        silently skipped. Required to enable rejection PDFs;
#'                        if NULL, NULL assemblies fall back to the legacy
#'                        "SKIP (no assembly)" no-op.
#' @param output_dir      Base directory for the rejection PDFs (written to
#'                        \code{<output_dir>/REJECTED/<id>/}), the log of the
#'                        parallel workers and the manifests. If NULL (default),
#'                        a temporary directory is used. The PDF of an assembled
#'                        dataset is not written here: it goes to the folder
#'                        that holds its plot directory.
#' @param rmd_path        Path to the Rmd template (success path).
#' @param rejection_rmd_path  Path to the rejection Rmd template (rejection
#'                        path; default \code{"rejection_report.Rmd"}).
#' @param quiet           Suppress rmarkdown output per-dataset.
#' @param geo_results     Optional output of \code{validate_geo_batch()}, so
#'                        section 7 can tell checks that ran from checks that
#'                        stopped with an error. NULL = not known.
#'
#' @return A named list of render results (one per identifier). Each element
#'   has \code{$identifier}, \code{$pdf_path}, \code{$success}, \code{$error}.
#'   Rejection results additionally carry \code{$rejected = TRUE} and
#'   \code{$reason_codes}.
#'
#'   Side effects: writes a rejection manifest, \code{_REJECTIONS.csv}, to \code{output_dir} (to a temporary directory when \code{output_dir} is NULL), summarising every rejected dataset. The manifest is overwritten on every batch and is empty (header only) when no rejection PDF was written. Use \code{list_rejections()} (defined in rejection_diagnostic.R) to read the manifest later without needing the live R session.
#' @noRd
render_report_batch <- function(assembled,
                                plot_dirs,
                                batch_tr,
                                export_results,
                                norm = NULL,
                                output_dir = NULL,
                                rmd_path = "pipeline_report.Rmd",
                                rejection_rmd_path = "rejection_report.Rmd",
                                quiet    = TRUE,
                                source_paths = character(0),
                                submitter_confirmations = NULL,
                                parallel_workers  = NULL,
                                parallel_max_rows = NULL,
                                geo_results       = NULL) {

  if (!is.null(output_dir) && !dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE)
    message("Created output directory: ", output_dir)
  }

  # Pre-extract per-dataset sheets once for the rejection path.
  norm_data <- if (!is.null(norm)) extract_data_list(norm) else NULL

  ids     <- names(assembled)
  results <- setNames(vector("list", length(ids)), ids)

  # This warns when .transform_env (the in-memory transformation records, see
  # transformation_log.R) is empty but a _TRANSFORMATIONS.csv with content
  # exists in output_dir (output/reports when output_dir is NULL). That almost
  # always means the reports are being re-rendered without first calling
  # load_transformations_from_manifest(). Section 5 (Transformations) of every
  # report then renders empty although the records exist on disk; the warning
  # says so during the run, so the curator does not find the empty section only
  # afterwards.
  if (exists(".transform_env", mode = "environment") &&
      exists("get_transformations", mode = "function")) {
    has_records <- length(.transform_env$records) > 0L
    manifest_path <- file.path(
      if (!is.null(output_dir)) output_dir else "output/reports",
      "_TRANSFORMATIONS.csv"
    )
    manifest_exists <- file.exists(manifest_path)
    if (!has_records && manifest_exists) {
      manifest_size <- tryCatch(file.info(manifest_path)$size,
                                 error = function(e) 0L)
      if (manifest_size > 200L) {  # > header bytes alone
        message(sprintf(
          "  [render] WARNING: .transform_env is empty but %s exists with content.\n  [render]          Section 5 (Transformations) will render empty for every dataset.\n  [render]          Call load_transformations_from_manifest() before render_report_batch() to rehydrate.",
          manifest_path))
      }
    }
  }

  pcfg        <- .report_parallel_config(parallel_workers, parallel_max_rows)
  render_jobs <- list()   # render candidates, dispatched (seq/parallel) below
  # Whether the submission app is building these reports, resolved here like
  # the contact address: a parallel render's workers never see this process's
  # options.
  in_app <- .mdb_submitter_app()

  for (id in ids) {

    # --- Rejection path: assembly returned NULL ---
    # When norm is supplied, build a structured diagnostic and render a
    # rejection PDF. Otherwise fall back to the legacy silent-skip behaviour
    # (preserves backwards compatibility for callers that don't pass norm).
    if (is.null(assembled[[id]])) {
      if (!is.null(norm_data) && id %in% names(norm_data)) {
        diag <- build_rejection_diagnostic(norm_data[[id]], id)
        # Rejected datasets always live under the REJECTED/ bucket in the
        # verdict-split layout. Every dataset gets its own
        # per-dataset subdir - even rejections, so the folder-per-dataset
        # convention is consistent across PASS / FAIL / REJECTED.
        rej_root <- if (!is.null(output_dir)) output_dir else tempdir()
        rej_out  <- file.path(rej_root, "REJECTED", id)
        if (!dir.exists(rej_out)) dir.create(rej_out, recursive = TRUE)
        # The answers a rejected file can carry: which copy of a sheet given
        # twice was used, and what each file of an upload of several files is
        # (see .rejection_record_entries). They are attached only for a batch of
        # one dataset, as for the report below, because the answers belong to
        # one submission.
        rej_conf <- if (length(ids) == 1L)
          .rejection_record_entries(submitter_confirmations)
        rej_res <- render_rejection_report(
          diagnostic = diag,
          output_dir = rej_out,
          rmd_path   = rejection_rmd_path,
          quiet      = quiet,
          in_app     = in_app,
          submitter_confirmations = rej_conf
        )
        results[[id]] <- rej_res
        message(sprintf("  [render] %-40s %s", id,
                if (rej_res$success) "REJECTED (PDF written)"
                else paste("REJECT-FAIL:", rej_res$error)))
      } else {
        results[[id]] <- list(identifier = id, pdf_path = NA_character_,
                              success = FALSE,
                              error = "Skipped: assembly was NULL")
        message(sprintf("  [render] %-40s SKIP (no assembly)", id))
      }
      next
    }

    # A failed export does not stop the render. When the BEXIS export failed for
    # a dataset (serializing over the 2 GB ceiling, an encryption error or a
    # disk-write failure), the PDF is still rendered, with a prominent banner at
    # the top that explains the export outcome, and the validation content below
    # it renders normally. Otherwise the curator would have no way to see the
    # validation results of exactly the datasets that most need attention.
    exp <- export_results[[id]]
    export_ok <- !is.null(exp) && isTRUE(exp$success)
    # An archive left out on purpose is not a failure: export_bexis_batch()
    # builds none for a verdict other than PASS, or for a build of the report
    # and workbook only. This prevents the banner from opening every such PDF
    # and sending the submitter to the curator about a package nobody asked for.
    export_skipped <- .export_skipped(exp)
    export_failed_reason <- if (!export_ok && !export_skipped) {
      # Surface the specific error so curators know why the zip is
      # missing (vs. a generic "something went wrong"). Fall back to
      # a generic message when the export-results shape is unfamiliar.
      raw_err <- tryCatch(exp$error, error = function(e) NULL)
      if (is.null(raw_err) || !nzchar(raw_err)) {
        "The encrypted archive could not be produced for this dataset."
      } else {
        raw_err
      }
    } else NULL

    # --- Resolve components ---
    pd <- plot_dirs[[id]]
    if (is.null(pd) || !dir.exists(pd)) {
      results[[id]] <- list(identifier = id, pdf_path = NA_character_,
                            success = FALSE,
                            error = sprintf("Plot directory missing: %s",
                                            if (is.null(pd)) "<NULL>" else pd))
      message(sprintf("  [render] %-40s SKIP (no plot dir)", id))
      next
    }

    rpt   <- batch_tr$report[[id]]
    errs  <- batch_tr$errors[[id]]
    notes <- batch_tr$notes[[id]]
    # The hash comes from the export. It is NULL when no archive was built;
    # after a failed export the banner takes its place in the PDF header.
    hash  <- if (export_ok) exp$hash else NULL

    # Use empty placeholders if translation failed
    if (is.null(rpt)) {
      empty <- list(MISSING = character(0), ERRORS = list())
      rpt   <- list(METADATA = list(Critical = empty, Major = empty, Minor = empty),
                     PEOPLE   = list(Critical = empty, Major = empty, Minor = empty))
    }
    if (is.null(errs)) errs <- list()

    # --- Transformations log: get the records of this dataset, which are passed
    # to the report. The CSV of the records is written, and the records are
    # cleared, after the render (below). The exists() check keeps this file
    # usable by callers that have not loaded transformation_log.R.
    tx <- if (exists("get_transformations", mode = "function")) {
      get_transformations(id)
    } else data.frame()

    # --- Defer the render. Compiling the PDF (rmarkdown, then xelatex) is the
    # expensive step per dataset. So the inputs of each dataset are collected
    # into a self-contained job, and all jobs are run below, in parallel when
    # MDB_PARALLEL_WORKERS > 1 and one at a time for large datasets. The
    # transformation records (tx) are read here, in the main process, because
    # get_transformations() reads the session's .transform_env, which the worker
    # processes do not share. ---
    #
    # The names of the source files, as the submission package will write them
    # (<id>-source.<ext> or <id>-source-<TYPE>.<ext>), are also worked out here
    # so that the abstract of the report can name the same files. If
    # build_submission_bundles.R is not loaded, or a path is malformed, this
    # falls back to the generic wording "accompanying source file".
    src_files <- tryCatch(
      if (length(source_paths) && exists(".source_files_for_id", mode = "function")) {
        .bundled_source_names(.source_files_for_id(source_paths, id), id)
      } else character(0),
      error = function(e) character(0))

    render_jobs[[id]] <- list(
      identifier           = id,
      data_list            = assembled[[id]],
      plot_dir             = pd,
      report               = rpt,
      errors               = errs,
      hash                 = hash,
      geo_notes            = notes,
      transformations      = tx,
      export_failed_reason = export_failed_reason,
      source_files         = src_files,
      # Resolved here, like tx above: a parallel render runs in PSOCK workers
      # that never saw this process's options, so they would print the default
      # address instead of the one this run was given.
      contact              = .mdb_contact(),
      in_app               = in_app,
      output_dir           = dirname(pd),
      export_ok            = export_ok,
      export_skipped       = export_skipped,
      # FALSE only for a package nobody asked for; a failed one is NA, since
      # its banner already says what to do.
      package_built        = if (export_ok) TRUE else if (export_skipped) FALSE else NA,
      geo_status           = .geo_check_status(geo_results, id),
      geo_not_run          = if (!is.null(geo_results) && id %in% names(geo_results))
                               .geo_checks_not_run(geo_results[[id]]) else character(0))
  }

  # The submitter's confirmations belong to a single submission, so they are
  # attached only when this batch rendered exactly one dataset, which is always
  # the case for an app run. A batch of several datasets, as run from the
  # command line, has no single submitter, and printing one submitter's answers
  # in another dataset's report would be a false record.
  if (!is.null(submitter_confirmations) && length(submitter_confirmations)) {
    if (length(render_jobs) == 1L) {
      render_jobs[[1]]$submitter_confirmations <- submitter_confirmations
    } else if (length(render_jobs) > 1L) {
      warning(sprintf(paste("submitter_confirmations supplied for a %d-dataset batch;",
                            "dropped (they belong to a single submission)."),
                      length(render_jobs)), call. = FALSE)
    }
  }

  # --- Dispatch all render jobs (size-gated; parallel when the toggle is on) --
  log_dir <- if (!is.null(output_dir) && dir.exists(output_dir)) output_dir else tempdir()
  render_outcomes <- .dispatch_renders(render_jobs, rmd_path, quiet,
                                       pcfg$workers, pcfg$max_rows, log_dir)

  # --- Finalize each render outcome: export flags, transformations CSV, log ---
  for (id in names(render_jobs)) {
    job <- render_jobs[[id]]
    res <- render_outcomes[[id]]
    if (is.null(res))
      res <- list(identifier = id, pdf_path = NA_character_,
                  success = FALSE, error = "render returned NULL")
    # Mark the result so the batch summary can tally export-failures
    # separately from render-successes and curators can filter later.
    # An archive skipped on purpose is not counted as a failure.
    res$export_failed        <- !job$export_ok && !isTRUE(job$export_skipped)
    res$export_failed_reason <- job$export_failed_reason

    # Write the transformations CSV of this dataset into the data/ subfolder of
    # the dataset (next to the RDS file and the BEXIS.zip; the review workbook
    # sits one level up, next to the PDF). It is written here, in the main
    # process, where .transform_env is intact. The manifest at the end of the
    # batch is built from the same in-memory records, not from these files.
    if (isTRUE(res$success) &&
        exists("write_transformations_tsv", mode = "function")) {
      tx_dir <- file.path(dirname(res$pdf_path), "data")
      if (!dir.exists(tx_dir)) dir.create(tx_dir, recursive = TRUE)
      tx_path <- file.path(tx_dir, paste0(id, "-transformations.csv"))
      tryCatch(
        write_transformations_tsv(id, tx_path),
        error = function(e) {
          warning(sprintf("Failed to write transformations CSV for %s: %s",
                          id, conditionMessage(e)))
        }
      )
    }

    results[[id]] <- res
    message(sprintf("  [render] %-40s%s", id,
      if (res$success) {
        if (isTRUE(res$export_failed)) " OK (export failed; PDF rendered anyway)"
        else " OK"
      } else paste(" FAIL:", res$error)))
  }

  # --- Summary ---
  # Every dataset ends in exactly one of five outcomes, so the counts add up to
  # length(ids).
  #   is_ok_render   = success, not rejected, not export_failed. The PDF was
  #                    rendered, and the encrypted archive was written or left
  #                    out on purpose.
  #   is_export_only = success, not rejected, export_failed. The PDF was rendered
  #                    with the banner, and the encrypted archive could not be built.
  #   is_rejected_ok = success and rejected. This is a rejection PDF.
  #   is_reject_fail = not success, rejected. The rejection PDF failed.
  #   is_failed      = not success, not rejected. The render failed or was skipped.
  # The outcomes must not overlap. Counting a failed rejection as both rejected
  # and failed would double-count it, and give summary lines such as "70
  # rendered, 1 REJECTED, 3 failed" that do not add up to the total.
  is_success      <- vapply(results, function(r) isTRUE(r$success),       logical(1))
  is_rejected     <- vapply(results, function(r) isTRUE(r$rejected),      logical(1))
  is_export_fail  <- vapply(results, function(r) isTRUE(r$export_failed), logical(1))
  is_ok_render    <- is_success  & !is_rejected & !is_export_fail
  is_export_only  <- is_success  & !is_rejected &  is_export_fail
  is_rejected_ok  <- is_success  &  is_rejected
  is_reject_fail  <- !is_success &  is_rejected
  is_failed       <- !is_success & !is_rejected

  n_ok           <- sum(is_ok_render)
  n_export_fail  <- sum(is_export_only)
  n_rej          <- sum(is_rejected_ok)
  n_reject_fail  <- sum(is_reject_fail)
  n_fail         <- sum(is_failed)
  loc <- if (!is.null(output_dir)) output_dir else "per-dataset plot directories"

  message(sprintf(
    paste0("\nrender_report_batch: %d rendered, %d EXPORT-FAIL (PDF only), ",
           "%d REJECTED, %d REJECT-FAIL, %d failed/skipped out of %d \u2192 %s"),
    n_ok, n_export_fail, n_rej, n_reject_fail, n_fail,
    length(ids), loc))

  if (n_export_fail > 0L) {
    ef_ids <- ids[is_export_only]
    ef_summary <- vapply(ef_ids, function(id) {
      r <- results[[id]]$export_failed_reason
      if (is.null(r) || !nzchar(r)) id
      else sprintf("%s (%s)", id, substr(r, 1, 80))
    }, character(1))
    message("  EXPORT-FAIL: ", paste(ef_summary, collapse = "; "))
  }

  if (n_rej > 0L) {
    rej_ids <- ids[is_rejected_ok]
    rej_summary <- vapply(rej_ids, function(id) {
      rc <- results[[id]]$reason_codes
      if (is.null(rc) || length(rc) == 0L) id
      else sprintf("%s (%s)", id, paste(rc, collapse = ", "))
    }, character(1))
    message("  REJECTED: ", paste(rej_summary, collapse = "; "))
  }
  if (n_reject_fail > 0L) {
    rf_ids <- ids[is_reject_fail]
    rf_summary <- vapply(rf_ids, function(id) {
      err <- results[[id]]$error
      if (is.null(err) || !nzchar(err)) id
      else sprintf("%s (%s)", id, err)
    }, character(1))
    message("  REJECT-FAIL: ", paste(rf_summary, collapse = "; "))
  }
  if (n_fail > 0L) {
    failed <- ids[is_failed]
    message("  Failed/skipped: ", paste(failed, collapse = ", "))
  }

  # --- Rejection manifest (_REJECTIONS.csv): always written, with only a header
  # when n_rej is 0. It is written in output_dir (a temporary directory when
  # output_dir is NULL), beside the REJECTED folder that holds the rejection
  # PDFs. The leading underscore sorts the file to the top of a folder listing.
  # It is overwritten on every batch run, so it describes the latest run, not
  # earlier rejections.
  manifest_dir <- if (!is.null(output_dir)) output_dir else tempdir()
  if (!dir.exists(manifest_dir)) {
    dir.create(manifest_dir, recursive = TRUE)
  }
  manifest_path <- file.path(manifest_dir, "_REJECTIONS.csv")

  manifest <- if (n_rej == 0L) {
    data.frame(identifier = character(0), reason_codes = character(0),
               pdf_path = character(0), generated_at = character(0),
               stringsAsFactors = FALSE)
  } else {
    rej_ids <- ids[is_rejected]
    data.frame(
      identifier   = rej_ids,
      reason_codes = vapply(rej_ids, function(id) {
        rc <- results[[id]]$reason_codes
        if (is.null(rc) || length(rc) == 0L) NA_character_
        else paste(rc, collapse = "; ")
      }, character(1)),
      pdf_path     = vapply(rej_ids, function(id) {
        p <- results[[id]]$pdf_path
        if (is.null(p) || is.na(p)) NA_character_ else p
      }, character(1)),
      generated_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
      stringsAsFactors = FALSE
    )
  }
  tryCatch(
    {
      if (requireNamespace("readr", quietly = TRUE)) {
        readr::write_excel_csv(manifest, manifest_path, na = "")
      } else {
        utils::write.csv(manifest, manifest_path, row.names = FALSE, na = "")
      }
    },
    error = function(e) {
      warning(sprintf("Failed to write rejection manifest at %s: %s",
                      manifest_path, conditionMessage(e)))
    }
  )

  # --- Transformations batch manifest (aggregates every dataset's records) -
  # Writes _TRANSFORMATIONS.csv alongside _REJECTIONS.csv, header-only when
  # no dataset recorded any transformations. After writing, flush each
  # dataset's slot so repeated batch runs in the same R session don't leak
  # records across runs.
  if (exists("write_transformations_manifest", mode = "function")) {
    tryCatch(
      write_transformations_manifest(manifest_dir, identifiers = ids),
      error = function(e) {
        warning(sprintf("Failed to write transformations manifest: %s",
                        conditionMessage(e)))
      }
    )
    if (exists("flush_transformations", mode = "function")) {
      for (id in ids) flush_transformations(id)
    }
  }

  results
}
