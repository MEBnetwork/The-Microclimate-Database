# =============================================================================
# qa_digest.R
#
# End-of-run reporting. Two things live here:
#
#   qa_digest()          A quality check of a finished batch. It walks the run's
#                        output folder and builds one row per dataset: plot
#                        success, the severity found by the timeseries check,
#                        the number of transformations, the PDF page count and
#                        the verdict. The table is written to `_QA_DIGEST.csv`
#                        and printed to the console. Apart from that file it
#                        only reads, so it never changes the pipeline state.
#   print_run_summary()  The per-dataset stage matrix printed when a batch
#                        finishes. It also writes the flag manifest and then
#                        calls qa_digest(). See the bottom of the file.
#
# The digest makes a batch with many PDFs quick to scan. It points out problems
# that are easy to miss at that scale: failed plots, PDFs with many pages and
# missing files. It also lists each verdict next to the severity found by the
# timeseries check.
#
# Usage:
#   qa_digest(reports_dir = "<output>/<date>", batch_tr = batch_tr)
#
# `batch_tr` is optional: the in-memory output of translate_errors_batch(). When
# supplied, the verdict column comes from `batch_tr$bexis_eval`. Without it the
# verdict column stays blank, except for a dataset with a rejection reason in
# `_REJECTIONS.csv`, which is marked REJECTED either way.
# =============================================================================


.PLOT_NAMES <- c("map", "biomes", "type", "height", "ts")  # 5 PNG plots
                                                            # (map.html is HTML,
                                                            # not counted here)


# Reader helper: readr when present (tolerates RFC 4180 quoting of embedded
# commas / quotes / newlines in submitter notes), else base read.csv.
# Empty + "NA" strings both map to NA to match the writer's convention.
.read_csv_quiet <- function(path) {
  if (requireNamespace("readr", quietly = TRUE)) {
    suppressMessages(
      as.data.frame(readr::read_csv(path, show_col_types = FALSE,
                                     na = c("", "NA")))
    )
  } else {
    utils::read.csv(path, stringsAsFactors = FALSE, na.strings = c("", "NA"))
  }
}

.MAX_REASON_CHARS <- 120L     # truncate long failure reasons in the digest
.OUTLIER_PAGES    <- 30L      # flag PDFs above this many pages
.OUTLIER_TX       <- 500L     # flag datasets with >N transformation records


# ---- Per-dataset row builder -----------------------------------------------
# Gathers everything it needs from disk for one dataset folder, and changes
# nothing.
# @keywords internal
.qa_row_for_dataset <- function(id, dataset_dir, ts_manifest, rej_manifest,
                                bexis_eval) {

  # Plot status: OK when the PNG is present, failed (with the reason) when a
  # .error.txt is present. The plots are in <dataset_dir>/figures/, and the
  # timeseries plot is split into ts_NN_<slug>.png files. figures/ is searched
  # first, then dataset_dir for older outputs. The "ts" plot is found with a
  # prefix glob.
  fig_dir <- file.path(dataset_dir, "figures")
  .plot_file <- function(name, ext) {
    for (d in c(fig_dir, dataset_dir)) {
      fn <- file.path(d, paste0(name, ext))
      if (file.exists(fn)) return(fn)
    }
    NA_character_
  }
  .ts_any_png <- function() {
    for (d in c(fig_dir, dataset_dir)) {
      if (!dir.exists(d)) next
      hits <- list.files(d, pattern = "^ts_.*\\.png$")
      if (length(hits) > 0L) return(file.path(d, hits[1L]))
    }
    NA_character_
  }
  plot_status <- vapply(.PLOT_NAMES, function(p) {
    png_path <- if (p == "ts") {
      first <- .plot_file("ts", ".png")
      if (is.na(first)) .ts_any_png() else first
    } else {
      .plot_file(p, ".png")
    }
    if (!is.na(png_path)) return("ok")
    err_path <- .plot_file(p, ".error.txt")
    if (!is.na(err_path)) return("fail")
    "absent"
  }, character(1))
  n_ok   <- sum(plot_status == "ok")
  n_tot  <- length(.PLOT_NAMES)
  fail_names <- names(plot_status)[plot_status == "fail"]
  plot_failures <- if (length(fail_names) == 0L) {
    ""
  } else {
    msgs <- vapply(fail_names, function(p) {
      err_path <- .plot_file(p, ".error.txt")
      txt <- tryCatch(
        paste(readLines(err_path, warn = FALSE), collapse = " "),
        error = function(e) "<unreadable>"
      )
      if (nchar(txt) > .MAX_REASON_CHARS) {
        txt <- paste0(substr(txt, 1, .MAX_REASON_CHARS - 3), "...")
      }
      sprintf("%s: %s", p, txt)
    }, character(1))
    paste(msgs, collapse = " | ")
  }

  # PDF presence + page count + size. Two naming conventions:
  #   1. `<id>-report.pdf` - regular validation report (assembly succeeded)
  #   2. `<id>_REJECTED.pdf` - rejection report (assembly returned NULL,
  #      produced by the rejection-PDF pathway; lives under REJECTED/<id>/)
  # Try both so rejected datasets don't false-report as MISSING in the
  # digest when they actually produced a rejection PDF.
  pdf_path <- file.path(dataset_dir, paste0(id, "-report.pdf"))
  if (!file.exists(pdf_path)) {
    rej_pdf <- file.path(dataset_dir, paste0(id, "_REJECTED.pdf"))
    if (file.exists(rej_pdf)) pdf_path <- rej_pdf
  }
  has_pdf  <- file.exists(pdf_path)
  pdf_pages <- NA_integer_
  pdf_kb    <- NA_integer_
  if (has_pdf) {
    pdf_kb <- as.integer(round(file.info(pdf_path)$size / 1024))
    if (requireNamespace("pdftools", quietly = TRUE)) {
      pdf_pages <- tryCatch(
        as.integer(pdftools::pdf_length(pdf_path)),
        error = function(e) NA_integer_
      )
    }
  }

  # Transformations CSV row count. The current layout keeps it in a `data/`
  # subdir; fall back to the flat path so re-running qa_digest against
  # archived outputs still works.
  tx_path <- file.path(dataset_dir, "data",
                        paste0(id, "-transformations.csv"))
  if (!file.exists(tx_path)) {
    tx_path <- file.path(dataset_dir, paste0(id, "-transformations.csv"))
  }
  n_tx <- NA_integer_
  if (file.exists(tx_path)) {
    n_tx <- tryCatch(
      nrow(.read_csv_quiet(tx_path)),
      error = function(e) NA_integer_
    )
  }

  # Severity of the dataset's first TS finding (CRITICAL / MAJOR / MINOR / ""),
  # not necessarily the highest, + first 100 chars of its description
  ts_sev <- ""
  ts_msg <- ""
  if (!is.null(ts_manifest) && nrow(ts_manifest) > 0L) {
    hit <- ts_manifest[ts_manifest$identifier == id, , drop = FALSE]
    if (nrow(hit) > 0L) {
      ts_sev <- hit$severity[1]
      ts_msg <- substr(hit$description[1], 1, 100)
    }
  }

  # Rejection reason (if this dataset was rejected at the assembly gate)
  rej_reason <- ""
  if (!is.null(rej_manifest) && nrow(rej_manifest) > 0L) {
    hit <- rej_manifest[rej_manifest$identifier == id, , drop = FALSE]
    if (nrow(hit) > 0L) rej_reason <- hit$reason_codes[1]
  }

  # The verdict. REJECTED takes precedence, because a rejected dataset never
  # reaches the BEXIS evaluation: assembly returned NULL, so there is no report
  # to evaluate. Otherwise the verdict is PASS or FAIL from batch_tr$bexis_eval,
  # or ERR when translate_errors() itself errored. This prevents a rejected
  # dataset from being reported as FAIL in the verdict column, which means
  # something else: FAIL means BEXIS rejected the validated dataset, while
  # REJECTED means the dataset could not be assembled in the first place.
  verdict <- ""
  if (nzchar(rej_reason)) {
    verdict <- "REJECTED"
  } else if (!is.null(bexis_eval) && id %in% names(bexis_eval)) {
    v <- bexis_eval[[id]]
    verdict <- if (is.na(v)) "ERR" else if (isTRUE(v)) "FAIL" else "PASS"
  }

  data.frame(
    identifier        = id,
    has_pdf           = has_pdf,
    pdf_pages         = pdf_pages,
    pdf_kb            = pdf_kb,
    plots_ok          = sprintf("%d/%d", n_ok, n_tot),
    plot_failures     = plot_failures,
    n_transformations = n_tx,
    ts_severity       = ts_sev,
    ts_summary        = ts_msg,
    rejection_reason  = rej_reason,
    verdict           = verdict,
    stringsAsFactors  = FALSE
  )
}


# ---- Main aggregator -------------------------------------------------------

#' Build a one-row-per-dataset QA digest from the on-disk batch artefacts.
#'
#' @param reports_dir Directory holding the per-dataset subfolders (in PASS/,
#'                    FAIL/ and REJECTED/, or directly in it) and the
#'                    `_TS_VALIDATION.csv` and `_REJECTIONS.csv` manifests. It
#'                    has no default: pass the run's output folder.
#' @param batch_tr    Optional output of `translate_errors_batch()`.
#'                    When supplied, the `verdict` column is populated
#'                    from `batch_tr$bexis_eval`.
#' @param print_table Logical; print the digest as a console table.
#' @return            Invisibly, the digest data.frame.
#' @noRd
qa_digest <- function(reports_dir,
                      batch_tr    = NULL,
                      print_table = TRUE) {

  if (!dir.exists(reports_dir)) {
    stop(sprintf("Reports directory not found: %s", reports_dir))
  }

  # Read the manifests once
  read_tsv_safe <- function(p) {
    if (!file.exists(p)) return(NULL)
    tryCatch(
      .read_csv_quiet(p),
      error = function(e) NULL
    )
  }
  ts_manifest  <- read_tsv_safe(file.path(reports_dir, "_TS_VALIDATION.csv"))
  rej_manifest <- read_tsv_safe(file.path(reports_dir, "_REJECTIONS.csv"))
  bexis_eval   <- if (!is.null(batch_tr)) batch_tr$bexis_eval else NULL

  # Each dataset has its own folder inside one of three folders directly under
  # reports_dir: PASS/, FAIL/ and REJECTED/. These three are walked to list the
  # datasets. Older outputs have the dataset folders directly under reports_dir,
  # which the fallback below handles. ds_pairs keeps each dataset's id together
  # with its folder, so the per-dataset step knows where to look.
  .BUCKETS <- c("PASS", "FAIL", "REJECTED")
  ds_pairs <- list()
  for (b in .BUCKETS) {
    bdir <- file.path(reports_dir, b)
    if (!dir.exists(bdir)) next
    ids_in_bucket <- list.files(bdir, full.names = FALSE)
    ids_in_bucket <- ids_in_bucket[dir.exists(file.path(bdir, ids_in_bucket))]
    for (id in ids_in_bucket) {
      ds_pairs[[length(ds_pairs) + 1L]] <-
        list(id = id, dir = file.path(bdir, id), bucket = b)
    }
  }
  # Fallback: flat layout (no PASS/FAIL/REJECTED buckets). Treat every
  # non-underscore subdir as a dataset.
  if (length(ds_pairs) == 0L) {
    entries <- list.files(reports_dir, full.names = FALSE)
    entries <- entries[!startsWith(entries, "_")]
    ds_names <- entries[dir.exists(file.path(reports_dir, entries))]
    for (id in ds_names) {
      ds_pairs[[length(ds_pairs) + 1L]] <-
        list(id = id, dir = file.path(reports_dir, id), bucket = NA_character_)
    }
  }

  if (length(ds_pairs) == 0L) {
    warning(sprintf("No dataset subdirectories found under %s", reports_dir))
    return(invisible(data.frame()))
  }

  ds_pairs <- ds_pairs[order(vapply(ds_pairs, `[[`, character(1), "id"))]
  rows <- lapply(ds_pairs, function(p) {
    .qa_row_for_dataset(p$id,
                        dataset_dir = p$dir,
                        ts_manifest = ts_manifest,
                        rej_manifest = rej_manifest,
                        bexis_eval = bexis_eval)
  })
  digest <- do.call(rbind, rows)
  rownames(digest) <- NULL

  # Write the CSV alongside the other manifests
  out_path <- file.path(reports_dir, "_QA_DIGEST.csv")
  tryCatch(
    {
      if (requireNamespace("readr", quietly = TRUE)) {
        readr::write_excel_csv(digest, out_path, na = "")
      } else {
        utils::write.csv(digest, out_path, row.names = FALSE, na = "")
      }
    },
    error = function(e) {
      warning(sprintf("Failed to write QA digest to %s: %s",
                      out_path, conditionMessage(e)))
    }
  )

  if (isTRUE(print_table)) {
    .qa_print_console(digest, reports_dir)
  }

  invisible(digest)
}


# ---- Console pretty-printer ------------------------------------------------
# Two parts: compact per-dataset table + outlier section at the bottom.
# Console output uses fixed widths (no kableExtra dependency) so it
# works in plain R sessions.
# @keywords internal
.qa_print_console <- function(digest, reports_dir) {

  cat("\n", strrep("=", 78), "\n", sep = "")
  cat("QA digest - ", nrow(digest), " datasets, written to ",
      file.path(reports_dir, "_QA_DIGEST.csv"), "\n", sep = "")
  cat(strrep("=", 78), "\n\n", sep = "")

  # Compact per-dataset table: pick a few high-signal columns
  short <- data.frame(
    identifier = substr(digest$identifier, 1, 30),
    pdf        = ifelse(digest$has_pdf,
                        sprintf("%dp / %dKB", digest$pdf_pages %||% NA,
                                digest$pdf_kb %||% NA),
                        "MISSING"),
    plots      = digest$plots_ok,
    tx         = digest$n_transformations,
    ts         = ifelse(nzchar(digest$ts_severity),
                        digest$ts_severity, "-"),
    verdict    = ifelse(nzchar(digest$verdict), digest$verdict,
                        ifelse(nzchar(digest$rejection_reason),
                               "REJECT", "-")),
    stringsAsFactors = FALSE
  )
  print(short, row.names = FALSE)

  # Outlier flags
  cat("\n", strrep("-", 78), "\n", sep = "")
  cat("Outliers and patterns\n")
  cat(strrep("-", 78), "\n", sep = "")

  # Page-count outliers
  if (any(!is.na(digest$pdf_pages))) {
    big <- digest[!is.na(digest$pdf_pages) &
                    digest$pdf_pages > .OUTLIER_PAGES,
                  c("identifier", "pdf_pages")]
    if (nrow(big) > 0L) {
      cat(sprintf("\nPDFs with > %d pages (possible bloat):\n",
                  .OUTLIER_PAGES))
      for (i in seq_len(nrow(big))) {
        cat(sprintf("  %-40s %d pages\n",
                    big$identifier[i], big$pdf_pages[i]))
      }
    } else {
      cat(sprintf("\nNo PDFs above %d pages.\n", .OUTLIER_PAGES))
    }
  }

  # Transformation-count outliers
  if (any(!is.na(digest$n_transformations))) {
    big <- digest[!is.na(digest$n_transformations) &
                    digest$n_transformations > .OUTLIER_TX,
                  c("identifier", "n_transformations")]
    if (nrow(big) > 0L) {
      cat(sprintf("\nDatasets with > %d transformation records:\n",
                  .OUTLIER_TX))
      for (i in seq_len(nrow(big))) {
        cat(sprintf("  %-40s %d records\n",
                    big$identifier[i], big$n_transformations[i]))
      }
    } else {
      cat(sprintf("\nNo datasets above %d transformation records.\n",
                  .OUTLIER_TX))
    }
  }

  # Plot failure patterns: group by failure reason (after "<plotname>: ")
  fail_rows <- digest[nzchar(digest$plot_failures), , drop = FALSE]
  if (nrow(fail_rows) > 0L) {
    cat(sprintf("\nDatasets with plot failures (%d):\n", nrow(fail_rows)))
    for (i in seq_len(nrow(fail_rows))) {
      cat(sprintf("  %-40s %s\n",
                  fail_rows$identifier[i],
                  fail_rows$plot_failures[i]))
    }

    # Group by reason text (strip the "<plotname>: " prefix and use the
    # rest as the grouping key) so common failure modes pop out.
    fail_strs <- unlist(strsplit(fail_rows$plot_failures, " | ", fixed = TRUE))
    reasons <- sub("^[a-z_]+: ", "", fail_strs)
    if (length(reasons) > 1L) {
      tab <- table(reasons)
      tab <- tab[tab > 1L]
      if (length(tab) > 0L) {
        cat("\nFailure-reason patterns (>1 dataset):\n")
        for (r in names(tab)) {
          cat(sprintf("  [%dx] %s\n", tab[[r]],
                      substr(r, 1, 70)))
        }
      }
    }
  } else {
    cat("\nNo plot failures across the batch.\n")
  }

  # PASS/FAIL/REJECT/empty verdict tally
  if (any(nzchar(digest$verdict)) || any(nzchar(digest$rejection_reason))) {
    v_tab <- table(short$verdict)
    cat("\nVerdict tally:\n")
    for (v in names(v_tab)) {
      cat(sprintf("  %-10s %d\n", v, v_tab[[v]]))
    }
  }
  cat("\n")
}


# ---- End-of-run console summary ---------------------------------------------
# The per-dataset stage matrix that run_pipeline() prints when a batch finishes.
# It lives here rather than in run_pipeline.R, so that run_pipeline.R stays
# short: configure, run the six phases, report.

#' Condense one dataset's plot results into a single status string.
#' @keywords internal
#' @noRd
.summary_plot_status <- function(r) {
  if (is.null(r)) return("SKIP")
  outcomes <- !is.na(unlist(r))
  if (all(outcomes)) return("complete")
  failed <- names(unlist(r))[is.na(unlist(r))]
  sprintf("%d/%d (failed: %s)", sum(outcomes), length(outcomes),
          paste(failed, collapse = ", "))
}

#' @keywords internal
#' @noRd
.summary_truncate <- function(x, max = 40) {
  ifelse(nchar(x) > max, paste0(substr(x, 1, max - 3), "..."), x)
}

#' Classify one dataset's export outcome for the `export` column of the stage
#' matrix: SKIP, OK, FAIL(2GB) or FAIL(<message>). It is the counterpart of
#' .run_info_export_status in run_info.R.
#'
#' The messages it matches come from export_bexis.R. "encryption ceiling" is the
#' stable phrase in the error raised when the compressed dataset is too large to
#' encrypt; "too large", "serialize" and "long vector" match the errors of the
#' earlier saveRDS() step. Both export classifiers have to stay in sync with
#' those messages: if a message is reworded without updating the pattern, an
#' oversize dataset prints a truncated raw error instead of FAIL(2GB).
#' @keywords internal
#' @noRd
.digest_export_status <- function(ex) {
  if (is.null(ex))        return("SKIP")
  if (isTRUE(ex$success)) return("OK")
  err <- if (!is.null(ex$error)) ex$error else "unknown"
  if (grepl("too large|serialize|long vector|encryption ceiling",
            err, ignore.case = TRUE)) return("FAIL(2GB)")
  paste0("FAIL(", .summary_truncate(err, 25), ")")
}

.build_dataset_status <- function(state) {
  all_ids   <- names(state$assembled)
  assembled <- state$assembled
  exports   <- state$exports
  render_res <- state$render_results
  batch_tr  <- state$batch_tr
  plot_detail <- vapply(state$plot_results, .summary_plot_status, character(1))

  data.frame(
    dataset   = all_ids,
    load      = "OK",
    normalise = ifelse(all_ids %in% names(state$norm$data), "OK", "FAIL"),
    assemble  = vapply(all_ids, function(id) {
      if (is.null(assembled[[id]])) "FAIL" else "OK"
    }, character(1)),
    export = vapply(all_ids, function(id) .digest_export_status(exports[[id]]),
                    character(1)),
    plots = vapply(all_ids, function(id) {
      pd <- plot_detail[id]
      if (is.na(pd))        return("SKIP")
      if (pd == "complete") return("OK")
      if (pd == "SKIP")     return("SKIP")
      pd
    }, character(1)),
    render = vapply(all_ids, function(id) {
      rr <- render_res[[id]]
      if (is.null(rr))        return("SKIP")
      if (isTRUE(rr$success)) return("OK")
      err <- if (!is.null(rr$error)) rr$error else "unknown"
      if (grepl("export", err, ignore.case = TRUE))   return("SKIP(export)")
      if (grepl("assembly", err, ignore.case = TRUE)) return("SKIP(assembly)")
      paste0("FAIL(", .summary_truncate(err, 25), ")")
    }, character(1)),
    bexis = vapply(all_ids, function(id) {
      ev <- batch_tr$bexis_eval[id]
      if (is.na(ev)) return("--")
      if (ev)        return("FAIL")
      "PASS"
    }, character(1)),
    stringsAsFactors = FALSE
  )
}

#' Print the end-of-run summary: the stage matrix, the wall time, and (on a full
#' run) the QA digest. Validate-only runs get the validation manifests instead,
#' since there is nothing assembled, exported or rendered to summarise.
#'
#' @param state          The pipeline state after the final phase.
#' @param data_dir       DATA_DIR, echoed when nothing was processed.
#' @param output_dir     The run's output folder.
#' @param started_at     Run start time, for the wall-clock line.
#' @param validate_only  TRUE when the run stopped after validation.
#' @param file_filter    The active subset filter, or NULL.
#' @return Invisibly, the stage matrix (NULL on a validate-only or empty run).
#' @noRd
print_run_summary <- function(state, data_dir, output_dir, started_at,
                              validate_only = FALSE, file_filter = NULL) {
  mins <- function() as.numeric(difftime(Sys.time(), started_at, units = "mins"))

  message("\n", strrep("=", 60))
  message(if (validate_only) "VALIDATE-ONLY COMPLETE" else "PIPELINE COMPLETE")
  if (!is.null(file_filter)) {
    message("  (SUBSET RUN: ", paste(file_filter, collapse = ", "), ")")
  }
  message(strrep("=", 60))

  if (validate_only) {
    write_validate_summary(output_dir, state$batch_tr, state$verdicts,
                           data_dir = data_dir)
    message(sprintf("\nTotal wall time: %.1f minutes", mins()))
    message("\nDone (validate-only).\n")
    return(invisible(NULL))
  }

  all_ids <- names(state$assembled)
  if (length(all_ids) == 0L) {
    message("\nNo datasets were processed - check that DATA_DIR points at a ",
            "folder containing data files:")
    message("  DATA_DIR = ", data_dir, "\n")
    return(invisible(NULL))
  }

  status     <- .build_dataset_status(state)
  ok_values  <- c("OK", "PASS")
  stage_cols <- setdiff(names(status), "dataset")
  has_issue  <- vapply(stage_cols, function(col) !all(status[[col]] %in% ok_values),
                       logical(1))

  # Only print the columns with something to look at; list the clean ones.
  message("\nPer-dataset results:\n")
  if (any(has_issue)) {
    print(status[, c("dataset", stage_cols[has_issue]), drop = FALSE],
          row.names = FALSE, right = FALSE)
  } else {
    message("All datasets passed all stages.")
  }
  clean_stages <- stage_cols[!has_issue]
  if (length(clean_stages)) message("\nAll OK: ", paste(clean_stages, collapse = ", "))

  n_full_pass <- sum(status$export == "OK" & status$plots == "OK" &
                     status$render == "OK" & status$bexis == "PASS")
  message(sprintf("\nFull pipeline pass: %d / %d", n_full_pass, length(all_ids)))
  message(sprintf("Total wall time: %.1f minutes", mins()))
  message("\nDone.\n")

  # Persist this run's per-dataset flag codes so a later cross-batch summary
  # can read them - they aren't otherwise saved to disk.
  if (exists("write_flag_manifest", mode = "function")) {
    write_flag_manifest(output_dir, state$batch_tr)
  }
  # reports_dir has no default, so the run's output folder is passed explicitly:
  # the manifests are read from it and _QA_DIGEST.csv is written to it.
  qa_digest(reports_dir = output_dir, batch_tr = state$batch_tr)

  invisible(status)
}
