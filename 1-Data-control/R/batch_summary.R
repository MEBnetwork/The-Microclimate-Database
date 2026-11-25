# =============================================================================
# batch_summary.R
#
# Besides the validate-only mode and diff_flag_runs(), this file holds two
# things that qa_digest.R does not do:
#   1. write_flag_manifest() saves each dataset's flag codes to _FLAGS.csv,
#      because they are not otherwise written to disk, so that a later
#      cross-batch summary can read them. It runs at the end of each run, while
#      the findings of every dataset in the run (batch_tr$report) are still in
#      memory.
#   2. summarise_batches() combines the _FLAGS.csv and _QA_DIGEST.csv of
#      several runs into one workbook that collaborators use to triage. The
#      workbook has a matrix of datasets by Critical flag code and a ranking of
#      how many datasets each flag blocks. It also has a sheet with one row per
#      occurrence of a flag, with its reason and example values, filterable by
#      flag code, and a combined QA table.
#
# Usage:
# The functions are internal, so load mebr with devtools::load_all() or call
# them as mebr:::name. print_run_summary() in qa_digest.R calls
# write_flag_manifest(), so nothing needs doing per run.
#   summarise_batches(latest_run_dirs(c("<batch1>", "<batch2>")))
#   summarise_batches(c(".../output/5_Ready/<date>",
#                        ".../output/<batch>/<date>"))
# =============================================================================


#' An empty long-format data frame with the seven columns of _FLAGS.csv, shared
#' by the two places that build it empty: write_flag_manifest() and the fallback
#' in summarise_batches(). The cross-batch summary adds its own `batch` column
#' to it.
#' @keywords internal
#' @noRd
.empty_flags_df <- function() {
  data.frame(identifier = character(0), sheet = character(0),
             severity = character(0), kind = character(0),
             flag_code = character(0),
             column = character(0), detail = character(0),
             stringsAsFactors = FALSE)
}

#' Write the flag manifest, _FLAGS.csv, into output_dir.
#'
#' It has one row per combination of dataset identifier, sheet, severity, flag
#' code, column and detail. The rows come from batch_tr$report through
#' build_error_table(), the same function the PDF report uses, so the codes
#' match. `detail` is the Issue text: the reason plus examples of the offending
#' values. All severities are kept; the cross-batch matrix filters to Critical.
#' The manifest is written at the end of the run, while batch_tr$report is in
#' memory, because the flag codes are not otherwise saved in a form a program
#' can read.
#'
#' @return Path written (invisibly).
#' @noRd
write_flag_manifest <- function(output_dir, batch_tr) {
  empty <- .empty_flags_df()
  report <- if (is.list(batch_tr)) batch_tr$report else NULL

  rows <- empty
  if (!is.null(report) && length(report) > 0L &&
      exists("build_error_table", mode = "function")) {
    parts <- lapply(names(report), function(id) {
      et <- tryCatch(build_error_table(report[[id]]), error = function(e) NULL)
      if (is.null(et) || nrow(et) == 0L) return(NULL)
      # Issue holds the reason and example values, the same text the review
      # workbook shows. It is saved here so that summarise_batches() can list
      # every occurrence of a flag without re-running the pipeline.
      data.frame(identifier = id, sheet = et$Sheet, severity = et$Severity,
                 kind = et$Kind, flag_code = et$Flag, column = et$Column,
                 detail = et$Issue, stringsAsFactors = FALSE)
    })
    parts <- parts[!vapply(parts, is.null, logical(1))]
    if (length(parts)) rows <- do.call(rbind, parts)
  }

  path <- file.path(output_dir, "_FLAGS.csv")
  # Curators open this manifest in Excel, so cells that Excel could read as a
  # formula are made harmless (.csv_defuse_df). The detail, column and sheet
  # fields can hold text taken from the submitter's file.
  rows <- .csv_defuse_df(rows)
  utils::write.csv(rows, path, row.names = FALSE, na = "")
  message(sprintf("  [flags] %s  (%d flag row(s), %d dataset(s) with flags)",
                  path, nrow(rows), length(unique(rows$identifier))))
  invisible(path)
}


# =============================================================================
# VALIDATE-ONLY FAST MODE
# =============================================================================

#' Whether the pipeline is running in validate-only mode (no export is built).
#'
#' It is on when the environment variable MDB_VALIDATE_ONLY is 1, true, yes or
#' on, in any capitalisation; anything else, including unset, is off. A
#' validate-only run loads, cleans and validates the datasets, and skips the
#' slow assemble, export and report phases. It still writes the manifests a full
#' run writes after validation (_FLAGS.csv, _QA_DIGEST.csv, _RUN_INFO.txt) and
#' prints a console digest of the verdicts and blockers. Use it for quick checks
#' of the verdict and what blocks it while changing validators, and run the full
#' pipeline before releasing a change.
#' @noRd
mdb_validate_only <- function() {
  v <- tolower(trimws(Sys.getenv("MDB_VALIDATE_ONLY", unset = "")))
  v %in% c("1", "true", "yes", "on")
}


#' Write the manifests of a validate-only run and print a console digest.
#'
#' It writes the same manifests a full run writes after validation:
#'   * _FLAGS.csv      - every flag, from write_flag_manifest(), which uses the
#'                       same function as the PDF report, so the codes match.
#'   * _QA_DIGEST.csv  - one row per dataset, with the same columns as the full
#'                       qa_digest(), so that summarise_batches() can combine a
#'                       validate-only run with full runs without failing on a
#'                       column mismatch. Only `identifier` and `verdict` are
#'                       filled. The columns about files on disk (pdf, plots,
#'                       transformations) stay NA or empty, because a
#'                       validate-only run writes no per-dataset folders.
#'   * _RUN_INFO.txt   - the COMPLETE stamp; with exports = NULL, its export
#'                       column shows "--".
#'
#' The console digest shows the verdict tally and every FAIL dataset with its
#' Critical blocker codes. It also ranks the "sole blockers": the Critical codes
#' that are the only thing between a dataset and a PASS. A code that alone
#' blocks many datasets is the most valuable one to fix.
#'
#' The verdict is the validation verdict (any_critical_error). Assembly is not
#' run, so a dataset that the assembly gate would reject still shows its PASS or
#' FAIL validation verdict. Run the full pipeline for the assemble and export
#' state.
#'
#' @param output_dir  Dated run output dir (manifests are written here).
#' @param batch_tr    translate_errors_batch() output ($report + $bexis_eval).
#' @param verdicts    Named id -> "PASS"/"FAIL"/"UNKNOWN" (state$verdicts).
#' @param data_dir    Input DATA_DIR, recorded in _RUN_INFO.txt.
#' @param print_table Logical; print the console digest.
#' @return Invisibly, list(verdicts, blockers, sole_blockers).
#' @noRd
write_validate_summary <- function(output_dir, batch_tr, verdicts,
                                   data_dir = NA_character_,
                                   print_table = TRUE) {
  ids <- names(verdicts)
  if (is.null(ids)) ids <- character(0)

  # --- _FLAGS.csv (all severities) - same extractor the full run uses --------
  if (exists("write_flag_manifest", mode = "function")) {
    write_flag_manifest(output_dir, batch_tr)
  }

  # --- _QA_DIGEST.csv - full qa_digest schema, only verdict populated --------
  # Matching the column set of a full run prevents summarise_batches() from
  # failing on a column mismatch when it combines (rbind) validate-only and full
  # runs. Every column is built with rep() to the length of `ids`, so an empty
  # batch (no datasets) gives a data frame with 0 rows instead of a recycling
  # error from combining a length-1 value with length 0.
  n <- length(ids)
  digest <- data.frame(
    identifier        = ids,
    has_pdf           = rep(NA, n),
    pdf_pages         = rep(NA_integer_, n),
    pdf_kb            = rep(NA_integer_, n),
    plots_ok          = rep(NA_character_, n),
    plot_failures     = rep("", n),
    n_transformations = rep(NA_integer_, n),
    ts_severity       = rep("", n),
    ts_summary        = rep("", n),
    rejection_reason  = rep("", n),
    verdict           = vapply(ids, function(id) .verdict_of(verdicts, id), character(1)),
    stringsAsFactors  = FALSE, row.names = NULL
  )
  utils::write.csv(digest, file.path(output_dir, "_QA_DIGEST.csv"),
                   row.names = FALSE, na = "")

  # --- _RUN_INFO.txt - COMPLETE stamp (no exports in validate-only) ----------
  if (exists("write_run_info", mode = "function")) {
    write_run_info(output_dir, ids = ids, verdicts = verdicts,
                   exports = NULL, data_dir = data_dir)
  }

  # --- per-dataset CRITICAL blocker codes (from the same report tree) --------
  report <- if (is.list(batch_tr)) batch_tr$report else NULL
  crit_codes <- function(id) {
    if (is.null(report) || is.null(report[[id]]) ||
        !exists("build_error_table", mode = "function")) return(character(0))
    et <- tryCatch(build_error_table(report[[id]]), error = function(e) NULL)
    if (is.null(et) || !nrow(et)) return(character(0))
    sort(unique(et$Flag[et$Severity == "Critical"]))
  }
  blockers <- setNames(lapply(ids, crit_codes), ids)

  # Sole blockers: for the datasets that have exactly one Critical code, count
  # the datasets per code. Fixing that code turns each of these datasets into a
  # PASS.
  sole <- vapply(blockers, function(cs) if (length(cs) == 1L) cs else NA_character_,
                 character(1))
  sole_tab <- sort(table(sole[!is.na(sole)]), decreasing = TRUE)

  if (isTRUE(print_table)) {
    .print_validate_digest(digest, blockers, sole_tab, output_dir)
  }
  invisible(list(verdicts = digest, blockers = blockers, sole_blockers = sole_tab))
}


#' @keywords internal
#' @noRd
.print_validate_digest <- function(digest, blockers, sole_tab, output_dir) {
  n <- nrow(digest)
  v_tab <- table(factor(digest$verdict, levels = c("PASS", "FAIL", "UNKNOWN")))
  cat("\n", strrep("=", 78), "\n", sep = "")
  cat("VALIDATE-ONLY digest - ", n, " dataset(s)\n", sep = "")
  cat("  (load -> clean -> validate; assemble/export/report skipped)\n")
  cat("  manifests: _FLAGS.csv  _QA_DIGEST.csv  _RUN_INFO.txt  ->  ", output_dir, "\n", sep = "")
  cat(strrep("=", 78), "\n\n", sep = "")

  cat("Verdict tally:\n")
  for (v in names(v_tab)) cat(sprintf("  %-9s %d\n", v, v_tab[[v]]))

  fail_ids <- digest$identifier[digest$verdict == "FAIL"]
  if (length(fail_ids)) {
    cat(sprintf("\nFAIL datasets and their CRITICAL blockers (%d):\n", length(fail_ids)))
    for (id in fail_ids) {
      cs <- blockers[[id]]
      cat(sprintf("  %-30s %s\n", substr(id, 1, 30),
                  if (length(cs)) paste(cs, collapse = ", ")
                  else "(FAIL with no critical code surfaced)"))
    }
  }

  if (length(sole_tab)) {
    cat("\nSole blockers (this is the ONLY critical code -> fixing it flips the\n")
    cat("dataset to PASS); count = datasets it solely blocks:\n")
    for (code in names(sole_tab))
      cat(sprintf("  %3d  %s\n", sole_tab[[code]], code))
  }
  cat("\n")
}


#' Find the most recent dated run folder of each batch.
#'
#' For each batch name in `batches`, it looks in <root>/output/<batch>/. Among
#' the sub-folders named `YYYY-MM-DD[-N]` it returns the last one by name.
#' `batches` is empty by default, which returns nothing. `root` defaults to the
#' MDB_ROOT environment variable, or the working directory when that is not set.
#' @noRd
latest_run_dirs <- function(batches = NULL, root = NULL) {
  if (is.null(root))    root    <- Sys.getenv("MDB_ROOT", unset = getwd())
  if (is.null(batches)) batches <- character(0)
  out <- character(0)
  for (b in batches) {
    od <- file.path(root, "output", b)
    if (!dir.exists(od)) next
    dated <- list.dirs(od, recursive = FALSE)
    dated <- dated[grepl("^\\d{4}-\\d{2}-\\d{2}", basename(dated))]
    if (!length(dated)) next
    out <- c(out, sort(dated, decreasing = TRUE)[1L])
  }
  out
}


#' Read one `<field> : value` line out of a run's `_RUN_INFO.txt`.
#' @keywords internal
#' @noRd
.read_run_info_field <- function(run_dir, field) {
  p <- file.path(run_dir, "_RUN_INFO.txt")
  if (!file.exists(p)) return(NA_character_)
  lines <- tryCatch(readLines(p, warn = FALSE), error = function(e) character(0))
  hit <- grep(sprintf("^\\s*%s\\s*:", field), lines, value = TRUE)
  if (!length(hit)) return(NA_character_)
  trimws(sub(sprintf("^\\s*%s\\s*:\\s*", field), "", hit[1L]))
}


#' Combine several runs into a cross-batch summary workbook.
#'
#' @param run_dirs  Dated run folders (each holding _FLAGS.csv + _QA_DIGEST.csv).
#' @param out_dir   Where to write the summary (default: current dir).
#' @param out_name  Base filename (".xlsx" / "_*.csv" appended).
#' @param severity  Severity to build the matrix from (default "Critical").
#' @return Invisibly, a list(run_info, matrix, frequency, detail, qa).
#' @noRd
summarise_batches <- function(run_dirs, out_dir = ".",
                              out_name = "BATCH_SUMMARY",
                              severity = "Critical") {
  run_dirs <- run_dirs[dir.exists(run_dirs)]
  if (!length(run_dirs)) stop("No existing run_dirs given.")

  # The Flag detail sheet uses the glossary's description and advice for runs
  # whose _FLAGS.csv has no `detail` column. That needs .flag_glossary_lookup()
  # from flags.R, which is always available inside the package.

  rd_csv <- function(p) tryCatch(
    utils::read.csv(p, stringsAsFactors = FALSE, na.strings = c("", "NA")),
    error = function(e) NULL)

  flag_parts <- list(); qa_parts <- list(); info_parts <- list()
  for (rd in run_dirs) {
    batch <- basename(dirname(rd))            # run folder is output/<batch>/<date>; this takes <batch>
    f <- rd_csv(file.path(rd, "_FLAGS.csv"))
    if (!is.null(f) && nrow(f)) {
      if (is.null(f$detail)) f$detail <- NA_character_   # older runs predate it
      if (is.null(f$kind))   f$kind   <- NA_character_   # older runs predate it
      f$batch <- batch; flag_parts[[length(flag_parts) + 1L]] <- f
    }
    q <- rd_csv(file.path(rd, "_QA_DIGEST.csv"))
    if (!is.null(q) && nrow(q)) { q$batch <- batch; qa_parts[[length(qa_parts) + 1L]] <- q }
    gen <- .read_run_info_field(rd, "Generated")
    if (is.na(gen)) gen <- .read_run_info_field(rd, "Started")
    # The stamp says "mebr version"; stamps written by older versions say
    # "Pipeline version".
    ver <- .read_run_info_field(rd, "mebr version")
    if (is.na(ver)) ver <- .read_run_info_field(rd, "Pipeline version")
    info_parts[[length(info_parts) + 1L]] <- data.frame(
      batch    = batch,
      version  = ver,
      status   = sub("\\s.*$", "", .read_run_info_field(rd, "STATUS")),  # COMPLETE / STARTED
      run_time = gen,
      run_dir  = rd,
      stringsAsFactors = FALSE)
  }
  run_info <- do.call(rbind, info_parts)
  flags <- if (length(flag_parts)) do.call(rbind, flag_parts) else
    cbind(.empty_flags_df(), batch = character(0))
  qa <- if (length(qa_parts)) do.call(rbind, qa_parts) else data.frame()

  # ---- critical-flag presence matrix: datasets x flag codes -----------------
  crit <- flags[!is.na(flags$severity) & flags$severity == severity, , drop = FALSE]
  ds <- sort(unique(crit$identifier))
  fl <- sort(unique(crit$flag_code))
  mat <- matrix(0L, nrow = length(ds), ncol = length(fl),
                dimnames = list(ds, fl))
  if (nrow(crit)) {
    for (i in seq_len(nrow(crit))) mat[crit$identifier[i], crit$flag_code[i]] <- 1L
  }
  disp <- ifelse(mat == 1L, "1", "")          # blank = absent, easier to scan
  matrix_df <- data.frame(
    dataset = ds,
    batch   = crit$batch[match(ds, crit$identifier)],
    stringsAsFactors = FALSE
  )
  if (length(fl)) matrix_df <- cbind(matrix_df, as.data.frame(disp, check.names = FALSE))
  matrix_df$n_critical_flags <- as.integer(rowSums(mat))
  rownames(matrix_df) <- NULL

  # ---- flag frequency: how many datasets each critical flag blocks ----------
  frequency <- data.frame(
    flag_code  = fl,
    n_datasets = as.integer(colSums(mat)),
    stringsAsFactors = FALSE
  )
  frequency <- frequency[order(-frequency$n_datasets, frequency$flag_code), , drop = FALSE]
  rownames(frequency) <- NULL

  # ---- per-occurrence flag detail: the "why" behind each matrix cell --------
  # Long format, sorted by flag code so that all rows of a flag sit together. An
  # Excel filter on flag_code then lists every dataset that flag blocks, and
  # why. `detail` is the Issue text from build_error_table(): the reason plus
  # example offending values. Rows without a `detail` (runs whose _FLAGS.csv
  # predates that column) get the glossary's description and advice for the flag
  # code instead, so the sheet is useful without re-running the pipeline.
  keep <- c("flag_code", "identifier", "batch", "sheet", "column", "detail")
  detail_df <- crit[, keep[keep %in% names(crit)], drop = FALSE]
  names(detail_df)[names(detail_df) == "identifier"] <- "dataset"
  if (!"detail" %in% names(detail_df)) detail_df$detail <- NA_character_
  if (exists(".flag_glossary_lookup", mode = "function") && nrow(detail_df)) {
    need <- is.na(detail_df$detail) | !nzchar(detail_df$detail)
    if (any(need)) {
      detail_df$detail[need] <- vapply(detail_df$flag_code[need], function(fc) {
        gl <- .flag_glossary_lookup(fc, severity)
        if (is.null(gl) || is.null(gl$description)) return(NA_character_)
        fix <- if (!is.null(gl$suggestion) && !is.na(gl$suggestion) &&
                   nzchar(gl$suggestion)) paste0(" Fix: ", gl$suggestion) else ""
        paste0(gl$description, fix)
      }, character(1))
    }
  }
  # Per-code "cause" (the glossary description), distinct from the per-occurrence
  # `detail` which carries the specific example offending values. Gives curators
  # a clean "what does this flag mean" column next to the concrete instances.
  detail_df$cause <- NA_character_
  if (exists(".flag_glossary_lookup", mode = "function") && nrow(detail_df)) {
    # All rows have the severity being summarised, so a general line given for
    # that severity applies to every row.
    detail_df$cause <- vapply(detail_df$flag_code, function(fc) {
      gl <- .flag_glossary_lookup(fc, severity)
      if (is.null(gl) || is.null(gl$description)) return(NA_character_)
      gsub("\\s+", " ", gl$description)
    }, character(1))
  }
  col_order <- c("flag_code", "dataset", "batch", "sheet", "column",
                 "cause", "detail")
  detail_df <- detail_df[, col_order[col_order %in% names(detail_df)], drop = FALSE]

  detail_df <- detail_df[order(detail_df$flag_code, detail_df$dataset), , drop = FALSE]
  rownames(detail_df) <- NULL

  # ---- write workbook (+ CSV fallbacks) -------------------------------------
  if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  xlsx_path <- file.path(out_dir, paste0(out_name, ".xlsx"))
  sheets <- list("Run info"             = run_info,
                 "Critical flag matrix" = matrix_df,
                 "Flag frequency"       = frequency,
                 "Flag detail"          = detail_df,
                 "QA combined"          = qa)
  if (requireNamespace("openxlsx", quietly = TRUE)) {
    tryCatch(openxlsx::write.xlsx(sheets, file = xlsx_path, overwrite = TRUE),
             error = function(e)
               warning(sprintf("xlsx write failed (%s); CSVs still written.",
                               conditionMessage(e))))
  }
  utils::write.csv(matrix_df, file.path(out_dir, paste0(out_name, "_matrix.csv")),
                   row.names = FALSE, na = "")
  utils::write.csv(frequency, file.path(out_dir, paste0(out_name, "_frequency.csv")),
                   row.names = FALSE, na = "")
  utils::write.csv(detail_df, file.path(out_dir, paste0(out_name, "_detail.csv")),
                   row.names = FALSE, na = "")
  utils::write.csv(run_info, file.path(out_dir, paste0(out_name, "_runinfo.csv")),
                   row.names = FALSE, na = "")
  if (nrow(qa)) utils::write.csv(qa, file.path(out_dir, paste0(out_name, "_qa.csv")),
                                 row.names = FALSE, na = "")

  message(sprintf("\n[batch-summary] %d batch(es), %d dataset(s) with %s flags, %d distinct flag code(s)",
                  length(run_dirs), length(ds), tolower(severity), length(fl)))

  # Show the version(s) the batches were run with, and warn when they differ
  # (the flag counts then mix versions) or when a batch did not finish.
  vers <- unique(run_info$version[!is.na(run_info$version)])
  if (length(vers) > 1L) {
    message("[batch-summary] WARNING: batches ran on DIFFERENT pipeline versions ",
            "(flag counts mix versions -- interpret with care):")
    for (i in seq_len(nrow(run_info))) {
      v <- run_info$version[i]; if (is.na(v)) v <- "?"
      message(sprintf("    %-40s %s", run_info$batch[i], v))
    }
  } else if (length(vers) == 1L) {
    message(sprintf("[batch-summary] pipeline version: %s", vers))
  }
  unfinished <- run_info$batch[!is.na(run_info$status) & run_info$status != "COMPLETE"]
  if (length(unfinished)) {
    message("[batch-summary] WARNING: batch(es) did NOT complete (status != COMPLETE): ",
            paste(unfinished, collapse = ", "))
  }
  message(sprintf("[batch-summary] wrote %s (+ _matrix/_frequency/_detail/_qa/_runinfo .csv)", xlsx_path))
  if (nrow(frequency)) {
    message("[batch-summary] top blocking flags:")
    for (i in seq_len(min(8L, nrow(frequency))))
      message(sprintf("    %3d  %s", frequency$n_datasets[i], frequency$flag_code[i]))
  }
  invisible(list(run_info = run_info, matrix = matrix_df,
                 frequency = frequency, detail = detail_df, qa = qa))
}


#' Compare the verdicts and flags of two runs, before and after a code change.
#'
#' It answers the question "did anything other than the intended thing change?".
#' It reads _QA_DIGEST.csv (verdicts) and _FLAGS.csv (flags) from each run
#' folder and reports, per dataset, every verdict change and every flag added or
#' removed. A well-scoped change shows only the intended differences, and any
#' other difference needs a look. Flags are matched by sheet, flag code and
#' column, so a change in severity or detail text alone is not reported.
#'
#' @param before_dir,after_dir  Dated run folders to compare.
#' @param out_csv  Optional path to write the per-flag change table.
#' @return Invisibly, list(verdicts, flags, only_before, only_after): the
#'   changes, plus the datasets found in only one of the two runs.
#' @noRd
diff_flag_runs <- function(before_dir, after_dir, out_csv = NULL) {
  rd <- function(p) tryCatch(
    utils::read.csv(p, stringsAsFactors = FALSE, na.strings = c("", "NA")),
    error = function(e) NULL)

  qb <- rd(file.path(before_dir, "_QA_DIGEST.csv"))
  qa <- rd(file.path(after_dir,  "_QA_DIGEST.csv"))
  fb <- rd(file.path(before_dir, "_FLAGS.csv"))
  fa <- rd(file.path(after_dir,  "_FLAGS.csv"))

  # Only datasets present in both runs are compared, so that re-running a subset
  # gives a clean diff. A dataset in only one run is not counted as a change,
  # because it was just not run in the other. It is still reported prominently:
  # a dataset missing from the after-run (e.g., because it now errors) is a
  # regression worth seeing.
  id_of <- function(q, f) unique(c(if (!is.null(q)) q$identifier,
                                   if (!is.null(f)) f$identifier))
  idb <- id_of(qb, fb); ida <- id_of(qa, fa)
  common <- intersect(idb, ida)
  only_before <- setdiff(idb, ida); only_after <- setdiff(ida, idb)

  # ---- verdict changes ------------------------------------------------------
  vchg <- data.frame(identifier = character(0), before = character(0),
                     after = character(0), stringsAsFactors = FALSE)
  if (!is.null(qb) && !is.null(qa) &&
      all(c("identifier","verdict") %in% names(qb)) &&
      all(c("identifier","verdict") %in% names(qa))) {
    ids <- common
    vb <- setNames(qb$verdict, qb$identifier)[ids]
    va <- setNames(qa$verdict, qa$identifier)[ids]
    chg <- which((vb != va) | (is.na(vb) != is.na(va)))
    if (length(chg))
      vchg <- data.frame(identifier = ids[chg], before = unname(vb[chg]),
                         after = unname(va[chg]), stringsAsFactors = FALSE)
  }

  # ---- flag changes (keyed identifier|sheet|flag_code|column) ----------------
  if (!is.null(fb)) fb <- fb[fb$identifier %in% common, , drop = FALSE]
  if (!is.null(fa)) fa <- fa[fa$identifier %in% common, , drop = FALSE]
  fkey <- function(df) if (is.null(df) || !nrow(df)) character(0) else
    paste(df$identifier, df$sheet, df$flag_code, df$column, sep = "|")
  kb <- fkey(fb); ka <- fkey(fa)
  mk <- function(keys, src, change) {
    if (!length(keys)) return(NULL)
    sub <- src[fkey(src) %in% keys,
               c("identifier","sheet","severity","flag_code","column"), drop = FALSE]
    sub <- sub[!duplicated(fkey(sub)), , drop = FALSE]
    if (!nrow(sub)) return(NULL)
    sub$change <- change; sub
  }
  fchg <- do.call(rbind, list(mk(setdiff(kb, ka), fb, "removed"),
                              mk(setdiff(ka, kb), fa, "added")))
  if (is.null(fchg))
    fchg <- data.frame(identifier = character(0), sheet = character(0),
                       severity = character(0), flag_code = character(0),
                       column = character(0), change = character(0),
                       stringsAsFactors = FALSE)
  fchg <- fchg[order(fchg$identifier, fchg$flag_code), , drop = FALSE]
  rownames(fchg) <- NULL

  # ---- report ---------------------------------------------------------------
  message(sprintf("\n[diff] %d dataset(s) compared; %d verdict change(s); %d flag change(s)  (+%d / -%d)",
                  length(common), nrow(vchg), nrow(fchg),
                  sum(fchg$change == "added"), sum(fchg$change == "removed")))
  if (length(only_before) || length(only_after)) {
    message(sprintf("  coverage differs: %d only in BEFORE, %d only in AFTER (not compared)",
                    length(only_before), length(only_after)))
    if (length(only_before)) message("    only in before: ", paste(utils::head(only_before, 12), collapse = ", "))
    if (length(only_after))  message("    only in after:  ", paste(utils::head(only_after, 12), collapse = ", "))
  }
  if (nrow(vchg)) {
    message("  verdict changes:")
    for (i in seq_len(nrow(vchg)))
      message(sprintf("    %-28s %s -> %s", vchg$identifier[i],
                      vchg$before[i], vchg$after[i]))
  }
  if (nrow(fchg)) {
    message("  flag changes by code (+added / -removed):")
    codes <- sort(unique(fchg$flag_code))
    for (fc in codes) {
      sub <- fchg[fchg$flag_code == fc, ]
      message(sprintf("    %-32s +%d / -%d", fc,
                      sum(sub$change == "added"), sum(sub$change == "removed")))
    }
  }
  if (!is.null(out_csv)) utils::write.csv(fchg, out_csv, row.names = FALSE, na = "")
  invisible(list(verdicts = vchg, flags = fchg,
                 only_before = only_before, only_after = only_after))
}
