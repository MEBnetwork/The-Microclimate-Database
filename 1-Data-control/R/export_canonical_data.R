# =============================================================================
# export_canonical_data.R
#
# Writes two human-readable views of the post-canonicalisation assembled DATA to
# `<output_dir>/<VERDICT>/<id>/data/` (`<output_dir>/<id>/data/` when no
# verdicts are given):
#
#   1. csv/<id>-<sheet>.csv     - one CSV per DATA element, INCLUDING
#                                  timeseries. UTF-8 with BOM, RFC 4180.
#                                  Handles Excel's 1,048,576-row per-sheet
#                                  ceiling cleanly (CSV has no row limit).
#   2. _README.txt              - short note: what to do with the package,
#                                  and the layout.
#
# These are companions to `<id>-dataset.rds` (R archive) and
# `<id>-BEXIS.zip` (encrypted intake format). All four artefacts sit in
# `<id>/data/`.
#
# CSV is the only output format, and Excel users can open the CSVs directly. An
# `<id>-metadata.xlsx` bundle of the non-timeseries sheets would only add
# browsing several sheets in one file, which is not worth the extra complexity
# of two formats.
#
# CSV standardisation notes
# -------------------------
# Uses `readr::write_excel_csv()` which guarantees:
#   * UTF-8 with BOM (0xEF 0xBB 0xBF) - Excel on Windows auto-detects
#   * RFC 4180 quoting (embedded commas/newlines/quotes handled cleanly)
#   * Comma separator, `\n` line endings, header row included
#   * NA -> the text NA (readr's default; no `na` is passed, so Excel reads it as text)
#   * Dates as ISO 8601, numbers plain, logicals as TRUE/FALSE
# Standard parsers (read.csv, readr::read_csv, data.table::fread, pandas,
# SQL COPY FROM) consume these without configuration.
# =============================================================================

# readr (RFC 4180-compliant CSV writes) is declared in DESCRIPTION Imports.

# Sanitise a DATA element name (e.g. "VEGETATION.METADATA") into a safe
# lowercase filename stem ("vegetation_metadata").
.canon_sheet_slug <- function(nm) {
  s <- gsub("[^A-Za-z0-9]+", "_", nm)
  s <- gsub("^_+|_+$", "", s)
  tolower(s)
}


# The README's "What to do next" section: what to do with the submission
# package, in the three cases the PDF's "What to do next" box has
# (.render_next_steps in pipeline_report.Rmd). The instruction itself comes from
# .mdb_send_it() in config.R, which lists every place that gives it. `verdict`
# is the dataset's verdict (NULL when not known). `built` is whether its archive
# was built: TRUE, FALSE when none was asked for (a non-PASS, or the report and
# workbook only), or NA when not known. `export_failed` is TRUE when the archive
# was asked for and could not be built. There is then no package to send, and
# the README says what the PDF's banner says (.render_export_failed_banner in
# pipeline_report.Rmd). Lines are at most 72 characters.
#' @noRd
.canon_readme_next_step <- function(verdict = NULL, built = NA,
                                    contact = .mdb_contact(),
                                    export_failed = FALSE) {
  v <- if (length(verdict) == 1L && !is.na(verdict)) toupper(as.character(verdict))
       else NA_character_
  text <- if (is.na(v)) {
    paste0("When the check reads PASS, ",
           .mdb_send_it("the submission package", at = contact), ".")
  } else if (!identical(v, "PASS")) {
    paste0("This dataset did not pass the check, so there is no submission ",
           "package yet. Correct your file and upload it again. Do not ",
           .mdb_send_it("the dataset"), " until the check reads PASS.")
  } else if (isTRUE(export_failed)) {
    paste0("The submission package could not be built: the check findings ",
           "are complete, only the encrypted data archive is missing. Please ",
           "contact the MDB team at ", contact, " to resolve this.")
  } else if (identical(built, FALSE)) {
    paste0("There is nothing to send yet: this run built the report and ",
           "workbook without a submission package. Build the submission ",
           "package when your data is ready, and ",
           .mdb_send_it(at = contact), ".")
  } else {
    paste0("The submission package is the submission/ folder next to this ",
           "one (../submission/). ", .mdb_send_it(at = contact, capital = TRUE), ".")
  }
  c("What to do next", "---------------", strwrap(text, width = 72))
}

#' Write the canonical-data artefacts (per-sheet CSVs + README) for one
#' assembled dataset.
#'
#' @param data_list  Named list from `assemble_bexis()` - expected to carry
#'                   at least METADATA; may also carry PEOPLE, TIMESERIES,
#'                   VEGETATION.METADATA, VEGETATION.DATA, SPECIES.DETAILS.
#' @param identifier Dataset identifier, used as the filename prefix.
#' @param output_dir Destination directory (`<ds_dir>/data`). Created if
#'                   missing.
#' @param version    The mebr version named in the README ("Checked and
#'                   packaged with mebr <version>"); resolved when NULL.
#' @param verdict,built,export_failed What the README says to do with the
#'                   package (.canon_readme_next_step): the dataset's verdict,
#'                   whether its archive was built, and whether building it
#'                   was tried and failed.
#' @return Invisibly a character vector of the paths actually written.
#' @noRd
export_canonical_data_one <- function(data_list, identifier, output_dir,
                                      version = NULL, verdict = NULL,
                                      built = NA, export_failed = FALSE) {
  if (is.null(version)) version <- .pipeline_version()

  if (is.null(data_list) || length(data_list) == 0L) {
    return(invisible(character(0)))
  }
  if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)
  csv_dir <- file.path(output_dir, "csv")
  if (!dir.exists(csv_dir)) dir.create(csv_dir, recursive = TRUE)

  written <- character(0)

  # ---- 1. Per-sheet CSVs (all DATA elements, including TIMESERIES) -------
  # readr::write_excel_csv() writes UTF-8 with a BOM and follows RFC 4180, so
  # the files open in Excel, R, Python and SQL without configuration.
  for (nm in names(data_list)) {
    df <- data_list[[nm]]
    if (is.null(df) || !is.data.frame(df)) next
    csv_path <- file.path(csv_dir,
                           sprintf("%s-%s.csv",
                                    identifier,
                                    .canon_sheet_slug(nm)))
    tryCatch({
      readr::write_excel_csv(df, csv_path)
      written <- c(written, csv_path)
    }, error = function(e) {
      warning(sprintf("[%s] CSV write failed for %s: %s",
                      identifier, nm, conditionMessage(e)))
    })
  }

  # Single-format CSV output: remove any stale `<id>-metadata.xlsx` bundle
  # left over from earlier runs so the folder listing doesn't misrepresent
  # what the pipeline produces.
  legacy_xlsx <- file.path(output_dir,
                            sprintf("%s-metadata.xlsx", identifier))
  if (file.exists(legacy_xlsx)) unlink(legacy_xlsx)

  # ---- 2. _README.txt ----------------------------------------------------
  # This README is written for whoever uses the data: which files there are,
  # which files duplicate which, and how to open them. It travels with the data,
  # so it names the mebr version that made it ("Checked and packaged with mebr
  # <version>").
  readme_path <- file.path(output_dir, "_README.txt")
  readme_lines <- c(
    sprintf("Dataset: %s", identifier),
    sprintf("Generated: %s", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")),
    sprintf("Checked and packaged with mebr %s", version),
    "",
    "This folder contains the standardised assembled data.",
    "",
    .canon_readme_next_step(verdict, built, export_failed = export_failed),
    "",
    "Two views of the same submission",
    "--------------------------------",
    "",
    "(a) STANDARDISED (ingest-ready):",
    sprintf("    %s, %s, csv/",
            paste0(identifier, "-BEXIS.zip"),
            paste0(identifier, "-dataset.rds")),
    "    The data after all standardisation, repair, and derivation",
    "    steps. Values and column names have been normalised to the",
    "    BEXIS schema.",
    "",
    "(b) AS-SUBMITTED (the review workbook):",
    sprintf("    ../%s",
            paste0(identifier, "_for_review.xlsx")),
    "    (One level up, alongside the PDF report. Shows the submitted",
    "    file in its original form, with only the submission template's",
    "    own instruction and example rows removed. Values and column names are preserved",
    "    verbatim. Each cell is marked with the findings of the check, so",
    "    you can see where each one is, correct your file and upload it",
    "    again. Includes a 'Glossary' tab that explains every code in",
    "    this submission, colour-coded by severity.)",
    "",
    sprintf("    %s  logs every (a)-vs-(b) difference",
            paste0(identifier, "-transformations.csv")),
    "    (standardisation of values, mojibake repairs, NA sentinels",
    "    coerced, date components derived, etc.) with before/after",
    "    samples.",
    "",
    "Files in this folder",
    "--------------------",
    sprintf("  %-34s  AES-encrypted R archive - BEXIS intake format.",
            paste0(identifier, "-BEXIS.zip")),
    sprintf("  %-34s  Unencrypted R archive (FULL.OUTPUT = DATA + REPORT + ERRORS).",
            paste0(identifier, "-dataset.rds")),
    sprintf("  %-34s  Per-sheet CSVs (UTF-8 with BOM, RFC 4180) - includes TIMESERIES.",
            "csv/"),
    sprintf("  %-34s  Log of every standardisation / derivation applied to the data.",
            paste0(identifier, "-transformations.csv")),
    "",
    "Files at the parent level (../)",
    "-------------------------------",
    sprintf("  %-34s  PDF report - verdict, findings, plots.",
            paste0(identifier, "-report.pdf")),
    sprintf("  %-34s  The review workbook: the submitted file marked with the findings (AS SUBMITTED).",
            paste0(identifier, "_for_review.xlsx")),
    sprintf("  %-34s  Plots embedded in the PDF (map, biomes, type, height, ts, plus geo when the report raised location findings).",
            "figures/"),
    "",
    "Opening the CSVs",
    "----------------",
    "CSVs are UTF-8 with BOM, comma-separated, RFC 4180 quoted.",
    "On European Excel locales the default separator may be semicolon -",
    "use File -> Import Data (not double-click) to load with the correct",
    "comma separator. R / Python / SQL ingest these without configuration.",
    ""
  )
  writeLines(readme_lines, readme_path, useBytes = TRUE)
  written <- c(written, readme_path)

  invisible(written)
}


#' Batch wrapper - iterates an `assembled` list and writes each dataset's
#' canonical data into `<output_dir>/<VERDICT>/<id>/data/`, or
#' `<output_dir>/<id>/data/` when `verdicts` does not name it.
#'
#' @param assembled  Named list from `assemble_bexis_batch()`. NULL
#'                   entries are skipped silently (rejected datasets).
#' @param output_dir Export root - per-dataset files land at
#'   `<output_dir>/<VERDICT>/<id>/data/` (without a verdict,
#'   `<output_dir>/<id>/data/`).
#' @param verbose    Logical; print one progress line per dataset.
#' @param exports    export_bexis_batch()'s results, so the README says whether
#'                   a package was built (as the PDF's .render_next_steps does);
#'                   NULL when not known.
#' @return Named list; each element is a character vector of paths
#'         written (or empty character() on skip/failure).
#' @noRd
export_canonical_data_batch <- function(assembled, output_dir,
                                         verbose = TRUE,
                                         verdicts = NULL,
                                         exports = NULL) {
  ids <- names(assembled)
  out <- setNames(vector("list", length(ids)), ids)
  n_ok <- 0L
  for (id in ids) {
    if (is.null(assembled[[id]])) {
      out[[id]] <- character(0); next
    }
    # Verdict-prefixed per-dataset path when verdicts supplied.
    ds_data <- if (!is.null(verdicts) && id %in% names(verdicts))
                 file.path(output_dir, toupper(verdicts[[id]]), id, "data")
               else file.path(output_dir, id, "data")
    # built is TRUE when the archive was built, FALSE when it was skipped on
    # purpose, and NA when that is not known or the build failed.
    # render_report.R reads the export result the same way for the PDF
    # (package_built).
    exp <- if (!is.null(exports)) exports[[id]] else NULL
    built <- if (is.null(exp)) NA
             else if (isTRUE(exp$success)) TRUE
             else if (.export_skipped(exp)) FALSE
             else NA
    # failed is set the way render_report reads it for the PDF's banner: export
    # results were given, and this dataset's archive was neither built nor
    # skipped.
    failed <- !is.null(exports) && !isTRUE(exp$success) && !.export_skipped(exp)
    w <- tryCatch(
      export_canonical_data_one(assembled[[id]], id, ds_data,
                                verdict = if (!is.null(verdicts) && id %in% names(verdicts))
                                            verdicts[[id]] else NULL,
                                built = built, export_failed = failed),
      error = function(e) {
        warning(sprintf("export_canonical_data [%s]: %s",
                        id, conditionMessage(e)))
        character(0)
      }
    )
    out[[id]] <- w
    if (length(w) > 0L) n_ok <- n_ok + 1L
    if (verbose) {
      msg <- if (length(w) == 0L) "SKIP/FAIL"
             else sprintf("OK (%d files)", length(w))
      message(sprintf("  [canonical] %-40s %s", id, msg))
    }
  }
  if (verbose) {
    message(sprintf(
      "\nexport_canonical_data_batch: %d written, %d skipped/failed out of %d",
      n_ok, length(ids) - n_ok, length(ids)
    ))
  }
  out
}
