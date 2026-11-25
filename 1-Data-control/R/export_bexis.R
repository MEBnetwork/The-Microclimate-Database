# =============================================================================
# export_bexis.R
#
# Step 2 of BEXIS export: encrypt, package, and hash assembled datasets.
#
# The steps are serialize, encrypt, saveRDS(), zip and hash, in that order. This
# needs no Shiny and can run in batch.
#
#   - Uses digest::digest() directly rather than
#     trustedtimestamping::create_hashFile, which is a trivial wrapper and a
#     misleading dependency.
#   - The hash is computed on the same zip that the user receives, so it can be
#     checked against the zip they hold.
#   - Batch mode: exports the PASS datasets from assemble_bexis_batch() output; the others, and every dataset in a review-only run, are skipped.
#
# Dependencies: openssl, digest
#
# Pipeline position (simplified):
#   ingest.R → validate_schema.R → validate_geo.R → validate_crossref.R →
#   translate_errors.R → assemble_bexis.R → export_bexis.R
# =============================================================================

# BEXIS export deps (openssl, digest) are declared in DESCRIPTION Imports.


# -----------------------------------------------------------------------------
# ENCRYPTION KEY
# -----------------------------------------------------------------------------

#' Derive the AES-256-CBC encryption key.
#'
#' The passphrase is resolved, in order, from the `passphrase` argument, the
#' `MEBR_BEXIS_PASSPHRASE` environment variable, the `mebr.bexis_passphrase`
#' option, then a non-secret placeholder. The real BEXIS passphrase is never
#' stored in the package. Set it in your .Renviron, or supply it with
#' `mdb_config(bexis_passphrase = ...)`, so that the archives work with the
#' BEXIS ingestion tooling.
#'
#' @param passphrase Optional passphrase string; `NULL` resolves as above.
#' @return  A 32-byte raw vector (SHA-256 of the passphrase).
#' @noRd
bexis_key <- function(passphrase = NULL) {
  openssl::sha256(charToRaw(.mebr_bexis_passphrase(passphrase)))
}

# Placeholder passphrase that is part of the source code. It is not the real
# BEXIS passphrase.
.MEBR_BEXIS_PLACEHOLDER <- "mebr placeholder passphrase (set MEBR_BEXIS_PASSPHRASE)"

.mebr_bexis_passphrase <- function(passphrase = NULL) {
  if (!is.null(passphrase) && nzchar(passphrase)) return(passphrase)
  env <- Sys.getenv("MEBR_BEXIS_PASSPHRASE", unset = "")
  if (nzchar(env)) return(env)
  getOption("mebr.bexis_passphrase", default = .MEBR_BEXIS_PLACEHOLDER)
}

# Warns only once when the encryption step falls back to the placeholder
# passphrase, so that an operator never produces, without notice, archives the
# BEXIS tooling cannot decrypt.
.mebr_warn_placeholder_once <- local({
  warned <- FALSE
  function() {
    if (!warned && identical(.mebr_bexis_passphrase(), .MEBR_BEXIS_PLACEHOLDER)) {
      warning("mebr is using the PLACEHOLDER BEXIS passphrase - encrypted ",
              "archives will NOT be decryptable by the BEXIS tooling. Set the ",
              "real passphrase via MEBR_BEXIS_PASSPHRASE (.Renviron) or ",
              "options(mebr.bexis_passphrase = ).", call. = FALSE)
      warned <<- TRUE
    }
    invisible()
  }
})


# -----------------------------------------------------------------------------
# SINGLE-DATASET EXPORT
# -----------------------------------------------------------------------------

#' Export a single assembled dataset to encrypted zip.
#'
#' DATA, REPORT and ERRORS are bundled into one list, FULL.OUTPUT, the structure
#' BEXIS reads. The list is saved as an RDS file, encrypted with AES-256-CBC,
#' saved again as an RDS file inside a zip, and a SHA-256 hash of the zip is
#' computed.
#'
#' @param data_list   Named list from assemble_bexis() (METADATA, PEOPLE,
#'                    TIMESERIES, and optionally vegetation tables).
#' @param identifier  Dataset identifier (used for filenames).
#' @param output_dir  Directory to write outputs into.
#' @param report      Report object (critical/major/minor per sheet) from
#'                    translate_errors_batch().
#' @param errors      L.ERRORS-style list from translate_errors_batch().
#' @param key         Raw encryption key (default: bexis_key()).
#'
#' @return  A list with:
#'   \item{identifier}{Dataset identifier.}
#'   \item{rds_path}{Path to unencrypted RDS (FULL.OUTPUT).}
#'   \item{zip_path}{Path to encrypted zip (for BEXIS upload).}
#'   \item{hash}{SHA-256 hash of the zip file.}
#'   \item{success}{Logical.}
#'   \item{error}{Error message if failed, NULL otherwise.}
#' @noRd
export_bexis <- function(data_list,
                         identifier,
                         output_dir,
                         report = NULL,
                         errors = NULL,
                         key    = bexis_key()) {

  result <- list(
    identifier = identifier,
    rds_path   = NA_character_,
    zip_path   = NA_character_,
    hash       = NA_character_,
    success    = FALSE,
    error      = NULL
  )

  tryCatch({

    # --- Bundle into the FULL.OUTPUT structure BEXIS reads ---
    FULL.OUTPUT <- list(
      DATA   = data_list,
      REPORT = report,
      ERRORS = errors
    )

    # --- File paths ---
    # The path is made absolute because the zip below runs from inside a
    # temporary directory. utils::zip only runs path.expand() on its zipfile, so
    # it would resolve a relative path against tmp_dir, write nothing, and
    # return without raising an R error. The caller may pass a relative
    # output_dir. export_bexis_batch() has already created the directory, so
    # normalizePath() can resolve it.
    out_dir_abs  <- normalizePath(output_dir, winslash = "/", mustWork = FALSE)
    rds_filename <- paste0(identifier, "-dataset.rds")
    zip_filename <- paste0(identifier, "-BEXIS.zip")
    rds_path     <- file.path(out_dir_abs, rds_filename)
    zip_path     <- file.path(out_dir_abs, zip_filename)

    # --- Unencrypted RDS ---
    saveRDS(FULL.OUTPUT, rds_path)

    # --- Encrypt ---
    # Encrypt the gzipped .rds bytes, not the raw serialization: aes_cbc_encrypt
    # caps a raw vector at 2^31-1 bytes (~2.15 GB), which the largest datasets
    # exceed uncompressed. decrypt_bexis() mirrors the round-trip
    # (aes_cbc_decrypt -> writeBin -> readRDS).
    .ENCRYPT_LIMIT <- 2^31 - 1          # openssl::aes_cbc_encrypt raw-vector ceiling
    compressed_bytes <- readBin(rds_path, what = "raw", n = file.size(rds_path))
    if (length(compressed_bytes) > .ENCRYPT_LIMIT) {
      stop(sprintf(
        paste0("Compressed dataset still exceeds the encryption ceiling ",
               "(%.2f GB > %.2f GB); unencrypted RDS saved at '%s', encrypted ",
               "zip skipped."),
        length(compressed_bytes) / 1024^3, .ENCRYPT_LIMIT / 1024^3, rds_path))
    }
    encrypted_x <- openssl::aes_cbc_encrypt(compressed_bytes, key = key)

    # --- Encrypted RDS → zip ---
    #   Zip from inside a temp dir so absolute paths don't leak into the
    #   zip's internal file listing.
    tmp_dir <- tempfile(pattern = "bexis_")
    dir.create(tmp_dir)
    on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

    tmp_rds <- file.path(tmp_dir, "dataset.rds")
    saveRDS(encrypted_x, tmp_rds)

    old_wd <- setwd(tmp_dir)
    # The working directory must be restored before tmp_dir is deleted, because
    # on Windows unlink fails while the process is still inside tmp_dir. after =
    # FALSE puts this handler ahead of the unlink handler.
    on.exit(setwd(old_wd), add = TRUE, after = FALSE)
    # -qq makes zip quiet. It suppresses the per-file message that utils::zip
    # prints from the system zip binary, e.g., "adding: dataset.rds (deflated
    # 0%)". These flags work with both the zip bundled with Rtools on Windows
    # and the system zip on Linux and macOS.
    zip_rc <- zip(zipfile = zip_path, files = "dataset.rds", flags = "-qq9X")
    # Restore wd immediately so on.exit(unlink) can succeed on the normal path.
    setwd(old_wd)

    # utils::zip does not raise an error when the zip binary fails: it only
    # returns the exit status. This check stops with that status and the path.
    # Otherwise, the first error would come from digest() on a file that was
    # never written, a confusing message far from the cause.
    if (!identical(as.integer(zip_rc), 0L) || !file.exists(zip_path)) {
      stop(sprintf("zip failed (exit status %s) writing '%s'. Is a zip binary available (R_ZIPCMD)?",
                   as.character(zip_rc), zip_path))
    }

    # --- Hash the zip that was actually written ---
    hash <- digest::digest(zip_path, algo = "sha256", file = TRUE)

    # --- Populate result ---
    result$rds_path <- rds_path
    result$zip_path <- zip_path
    result$hash     <- hash
    result$success  <- TRUE

  }, error = function(e) {
    .note_check_error("export_bexis", identifier, e)
    result$error <<- conditionMessage(e)
    warning(sprintf("export_bexis [%s]: %s", identifier, result$error))
  })

  result
}


# -----------------------------------------------------------------------------
# BATCH EXPORT
# -----------------------------------------------------------------------------

#' Export the assembled PASS datasets to encrypted zips. A dataset whose verdict
#' is not PASS, and every dataset in a review-only run, is skipped (skipped =
#' TRUE, no archive).
#'
#' @param assembled  Named list from assemble_bexis_batch().
#'                   NULL entries (failed assemblies) are skipped.
#' @param output_dir Directory for outputs. Created if it doesn't exist.
#' @param report     Named list of per-identifier reports (or NULL).
#' @param errors     Named list of per-identifier error lists (or NULL).
#'
#' @return  A named list of export results (one per identifier).
#' @noRd
export_bexis_batch <- function(assembled,
                               output_dir,
                               report = NULL,
                               errors = NULL,
                               subdir = "data",
                               verdicts = NULL) {

  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE)
    message("Created output directory: ", output_dir)
  }

  key <- bexis_key()
  .mebr_warn_placeholder_once()
  ids <- names(assembled)
  n_total <- length(ids)
  results <- setNames(vector("list", n_total), ids)

  for (i in seq_along(ids)) {
    id <- ids[[i]]

    # Per-dataset progress line.
    message(sprintf("  [export] %-40s (%d/%d)", id, i, n_total),
            appendLF = FALSE)

    if (is.null(assembled[[id]])) {
      results[[id]] <- list(
        identifier = id,
        rds_path   = NA_character_,
        zip_path   = NA_character_,
        hash       = NA_character_,
        success    = FALSE,
        error      = "Skipped: assembly was NULL"
      )
      message(" SKIP (no assembly)")
      next
    }

    # A dataset with the verdict FAIL or REJECTED can never be submitted, so its
    # encrypted BEXIS archive would never be used. Skipping the serialization
    # and encryption saves work that can be expensive for a large timeseries.
    # The review files (canonical CSV files, PDF report, review workbook and
    # plots) are produced downstream and do not depend on this export, so the
    # submitter still gets everything needed to fix the file and run the check
    # again. Only a PASS builds the submittable archive.
    vd <- if (!is.null(verdicts) && id %in% names(verdicts))
      toupper(as.character(verdicts[[id]])) else "PASS"
    # A review-only build writes the report and workbook for looking over, never
    # a submittable archive, so the encryption is skipped even for a PASS. Two
    # options ask for it. mebr.review_only, set with mdb_config(review_only =
    # TRUE), builds with the submitter's applied answers.
    # mebr.geo_review_as_submitted also leaves the coordinates as sent.
    review_only <- isTRUE(getOption("mebr.geo_review_as_submitted", FALSE)) ||
      isTRUE(getOption("mebr.review_only", FALSE))
    if (!identical(vd, "PASS") || review_only) {
      results[[id]] <- list(
        identifier = id,
        rds_path   = NA_character_,
        zip_path   = NA_character_,
        hash       = NA_character_,
        success    = FALSE,
        # Skipped on purpose, not failed: the report then carries no
        # "could not be built" banner (see .export_skipped in render_report.R).
        skipped    = TRUE,
        error      = if (review_only)
          "Skipped: review-only run (report + workbook, no submittable archive)"
        else sprintf("Skipped: %s (no submittable archive is built for a non-PASS)", vd)
      )
      message(if (review_only) " SKIP (review-only - no submittable archive)"
              else sprintf(" SKIP (%s - no submittable archive)", vd))
      next
    }

    # Per-dataset output dir. With a verdicts map, route each dataset into
    #   <output_dir>/<VERDICT>/<id>/<subdir>/
    # so curators can tell PASS from FAIL at a glance; without it, fall back to
    # a flat <output_dir>/<id>/<subdir>/ structure.
    ds_root <- if (!is.null(verdicts) && id %in% names(verdicts))
                 file.path(output_dir, toupper(verdicts[[id]]), id)
               else file.path(output_dir, id)
    ds_out <- if (is.null(subdir)) ds_root
              else file.path(ds_root, subdir)
    if (!dir.exists(ds_out)) dir.create(ds_out, recursive = TRUE)

    results[[id]] <- export_bexis(
      data_list  = assembled[[id]],
      identifier = id,
      output_dir = ds_out,
      report     = if (!is.null(report)) report[[id]] else NULL,
      errors     = if (!is.null(errors)) errors[[id]] else NULL,
      key        = key
    )
    err_msg <- if (!is.null(results[[id]]$error)) results[[id]]$error else "unknown"
    message(if (isTRUE(results[[id]]$success)) " OK"
            else paste(" FAIL:", err_msg))
  }

  # --- Summary ---
  ok   <- sum(vapply(results, `[[`, logical(1), "success"))
  fail <- length(ids) - ok
  message(sprintf("\nexport_bexis_batch: %d exported, %d failed/skipped out of %d",
                  ok, fail, length(ids)))
  if (fail > 0) {
    failed <- ids[!vapply(results, `[[`, logical(1), "success")]
    message("  Failed/skipped: ", paste(failed, collapse = ", "))
  }

  results
}


# -----------------------------------------------------------------------------
# ROUNDTRIP VERIFICATION
# -----------------------------------------------------------------------------

#' Decrypt and deserialize an encrypted BEXIS RDS.
#'
#' Useful for verifying that export_bexis() produces valid output:
#'   original <- list(DATA = ..., REPORT = ..., ERRORS = ...)
#'   recovered <- decrypt_bexis("path/to/dataset.rds")
#'   identical(original, recovered)
#'
#' @param rds_path  Path to the encrypted RDS file, i.e., the dataset.rds inside
#'   the zip that export_bexis() writes (unzip it first).
#' @param key       Raw encryption key (default: bexis_key()).
#'
#' @return  The decrypted, deserialized FULL.OUTPUT list.
#' @export
decrypt_bexis <- function(rds_path, key = bexis_key()) {
  encrypted_x      <- readRDS(rds_path)
  compressed_bytes <- openssl::aes_cbc_decrypt(encrypted_x, key = key)
  # compressed_bytes is the gzip-compressed .rds file that the exporter
  # encrypted (it compresses first and encrypts afterwards). Writing it out and
  # reading it back recovers FULL.OUTPUT losslessly.
  tmp <- tempfile(fileext = ".rds")
  on.exit(unlink(tmp), add = TRUE)
  writeBin(compressed_bytes, tmp)
  readRDS(tmp)
}
